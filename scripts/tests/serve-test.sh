#!/bin/sh
# The `serve` command of the built executable under real signals (Phase 1
# plan, WP10: ADR 0007 AC 13, 48, 49, 51, 52 and 53; ADR 0015, the listener,
# and the request-thread half of AC 8). `make check-serve` runs this, inside
# the container, after it built the executable. The in-image tests hold what
# needs a raw connection: ADR 0007 AC 44, ADR 0015 AC 10 to 12. A full gate
# (ADR 0007 AC 43) is in runtime-test.sh, case 14.
#
#   serve-test.sh EXECUTABLE
#
# Each case has a database and a port of its own. The executable's standard
# input stays open on a fifo, so a process that stopped at a prompt would
# wait and be seen. Requests are made by apps/konbini/tests/process/
# http-request.lisp over a raw socket (decision 15).
. "$(dirname -- "$0")/serve-lib.sh"

### 1. Start, answer, refuse a second process, stop on SIGINT.
new_case
serve a KONBINI_SPINE_STORE_DATABASE_POOL_SIZE=1 KONBINI_SPINE_STORE_TEST_HOLD_CONNECTION_MS=4000
check "serve: ready within 30 seconds" wait_code /health/ready 200 30
get /health
check "serve: GET /health is 200" [ "$code" = 200 ]
check "serve: GET /health says live" grep -q '^{"status":"live"}$' "$dir/reply"
check "serve: GET /health is not cached" grep -qi '^cache-control: no-store$' "$dir/reply"

get /openapi.json
check "serve: GET /openapi.json is 200" [ "$code" = 200 ]
# The body, after the blank line, is what `make openapi` wrote: check-serve
# runs it first, and default configuration changes nothing the document holds.
# The reply may be chunked; the document holds no line end, so the lines of a
# chunked body are a size and then its data, in turn.
awk 'body { if (!chunked || ++line % 2 == 0) printf "%s", $0; next }
     tolower($0) == "transfer-encoding: chunked" { chunked = 1 }
     $0 == "" { body = 1 }' "$dir/reply" >"$dir/served.json"
check "serve: the served document is the one make openapi writes" \
  cmp -s "$dir/served.json" "$root/build/openapi/openapi.json"
check "serve: the document says the build's version" grep -q '"version":"0.0.0-dev"' "$dir/reply"
check "serve: the document has the spine paths" grep -q '"/api/v1/spine-echo/ping"' "$dir/reply"
# The digest of the served octets is made by sha256sum, not read from the file
# `make openapi` wrote: that one comes from the function that makes the tag.
check "serve: the document's strong ETag is its digest" [ \
  "$(sed -n 's/^[Ee][Tt][Aa][Gg]: //p' "$dir/reply")" = \
  "\"sha256:$(sha256sum <"$dir/served.json" | cut -d' ' -f1)\"" ]
check "serve: the connection is not kept" grep -qi '^connection: close$' "$dir/reply"
get /health/ready
check "serve: GET /health/ready says ready" grep -q '^{"status":"ready"}$' "$dir/reply"
get /api/v1/spine-echo/ping
check "serve: the echo's route answers" [ "$code" = 200 ]
check "serve: the echo's route says pong" grep -q '^pong$' "$dir/reply"
get /api/v1/spine-echo/nothing
check "serve: an unknown route is 404" [ "$code" = 404 ]

# ADR 0007 AC 48: the request pool saturated by a request.
get_to "$dir/held-connection" /api/v1/spine-store/hold-connection 20
check "saturated pool: GET /health/ready is 503" wait_code /health/ready 503 3
check "saturated pool: it says not_ready" grep -q '^{"status":"not_ready"}$' "$dir/reply"
get /health 3
check "saturated pool: GET /health is 200" [ "$code" = 200 ]
check "saturated pool: the request finishes" wait_file "$dir/held-connection" 20
check "saturated pool: the request is 200" grep -q '^HTTP/1.1 200' "$dir/held-connection"
check "saturated pool: ready again afterwards" wait_code /health/ready 200 10

# ADR 0005: a second process on the same database (and another port).
first=$pid
port=$((port + 8))
serve b
wait_exit "$pid" 30
show b
check "second process: it ends by itself" [ "$status" != running ]
check "second process: the exit status is 1" [ "$status" = 1 ]
check "second process: it names the held lock" last_has "$dir/b.out" 'database_lock_held'
# ADR 0015, "Release": the build is the first thing `serve` reports.
check "the first line reports the build" sh -c 'head -1 "$1" | grep -q "\"event\":\"application_starting\".*\"profile\":\"spine\".*\"revision\":\"unknown\""' sh "$dir/b.out"
check "second process: only events on standard output" only_json "$dir/b.out"
port=$((port - 8))
get /health
check "second process: the first still answers" [ "$code" = 200 ]

kill -INT "$first"
wait_exit "$first" 30
show a
check "SIGINT: the process exits 0" [ "$status" = 0 ]
check "SIGINT: the last event is application_stopped" last_has "$dir/a.out" '"event":"application_stopped"'
check "SIGINT: the report is complete" last_has "$dir/a.out" '"complete":true'
check "SIGINT: only events on standard output" only_json "$dir/a.out"
check "SIGINT: nothing on standard error" no test -s "$dir/a.err"
get /health 3
check "SIGINT: the port is closed afterwards" [ "$code" = refused ]

### 2. SIGTERM with requests in flight and a worker, then a second signal.
new_case
serve a KONBINI_SPINE_ECHO_TEST_HOLD_MS=6000 KONBINI_SPINE_STORE_TEST_HOLD_CONNECTION_MS=6000 \
  KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT=2
check "drain: ready" wait_code /health/ready 200 30
get_to "$dir/held" /api/v1/spine-echo/hold 30
get_to "$dir/held-connection" /api/v1/spine-store/hold-connection 30
# Both are admitted when the gate of two is full: a third request is refused.
check "drain: both requests are in flight" wait_held 20 \
  "$dir/held" /api/v1/spine-echo/hold "$dir/held-connection" /api/v1/spine-store/hold-connection
kill -TERM "$pid"
check "drain: GET /health/ready is 503" wait_code /health/ready 503 3
check "drain: the shutdown began" wait_event a shutdown_started 3
get /health 3
check "drain: GET /health is 200" [ "$code" = 200 ]
get /api/v1/spine-echo/ping 3
check "drain: a new request is 503" [ "$code" = 503 ]
check "drain: with Retry-After" grep -qi '^retry-after: 1$' "$dir/reply"
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "drain: the process exits 0" [ "$status" = 0 ]
check "drain: the held request finished" grep -q '^HTTP/1.1 200' "$dir/held"
check "drain: the held request got its answer" grep -q '^held$' "$dir/held"
check "drain: the request holding a connection finished" grep -q '^HTTP/1.1 200' "$dir/held-connection"
check "drain: the report is complete" last_has "$dir/a.out" '"complete":true'
check "drain: both signals are counted" last_has "$dir/a.out" '"stop_requests":2'
check "drain: shutdown_started is logged once" [ "$(grep -c '"event":"shutdown_started"' "$dir/a.out")" = 1 ]
check "drain: only events on standard output" only_json "$dir/a.out"

### 3. A request held past the grace: an incomplete report and a nonzero exit.
new_case
# The request heeds neither the cancellation nor an interrupt, so an exit
# that unwound or waited for its thread would be late.
serve a KONBINI_SPINE_ECHO_TEST_HOLD_MS=60000 KONBINI_SPINE_ECHO_TEST_HOLD_HEEDS_CANCEL=false \
  KONBINI_APPLICATION_SHUTDOWN_GRACE_MS=2000 KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS=500 \
  KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT=1
check "past the grace: ready" wait_code /health/ready 200 30
get_to "$dir/held" /api/v1/spine-echo/hold 30
check "past the grace: the request is in flight" wait_held 20 "$dir/held" /api/v1/spine-echo/hold
began=$(date +%s)
kill -TERM "$pid"
wait_exit "$pid" 20
ended=$(date +%s)
show a
check "past the grace: the process ends by itself" [ "$status" != running ]
check "past the grace: the exit status is 1" [ "$status" = 1 ]
check "past the grace: it ends within 10 seconds of the signal" [ $((ended - began)) -le 10 ]
check "past the grace: the report is incomplete" last_has "$dir/a.out" '"complete":false'
check "past the grace: the report names the requests" last_has "$dir/a.out" '"unreleased":"application:requests'
check "past the grace: the deadline is the failure" last_has "$dir/a.out" 'shutdown_deadline_exceeded'
check "past the grace: only events on standard output" only_json "$dir/a.out"
check "past the grace: no debugger prompt" no_prompt "$dir/a.err"

### 4. SIGTERM during startup (ADR 0007 AC 13).
new_case
serve a KONBINI_SPINE_STORE_TEST_HOLD_START_MS=20000
# Nothing outside the process shows that its handlers are installed; two
# seconds is many times what the executable needs to reach the held start.
sleep 2
get /health 3
check "startup: nothing listens before the start is over" [ "$code" = refused ]
kill -TERM "$pid"
wait_exit "$pid" 15
show a
check "startup: the process ends without waiting for the start" [ "$status" != running ]
check "startup: the exit status is 0" [ "$status" = 0 ]
check "startup: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "startup: the abort is reported" last_has "$dir/a.out" '"aborts":"[^"]'
check "startup: nothing failed" last_has "$dir/a.out" '"failures":""'
check "startup: the cleanup is complete" last_has "$dir/a.out" '"complete":true'

### 5. A port in use.
new_case
serve a
check "bind: the first is ready" wait_code /health/ready 200 30
first=$pid
taken=$port
new_case
port=$taken
serve b
wait_exit "$pid" 30
show b
check "bind: the second ends by itself" [ "$status" != running ]
check "bind: the exit status is 1" [ "$status" = 1 ]
check "bind: it names the failure" last_has "$dir/b.out" 'application:listener_bind_failed'
check "bind: its cleanup is complete" last_has "$dir/b.out" '"complete":true'
check "bind: only events on standard output" only_json "$dir/b.out"
get /health 3
check "bind: the first still answers" [ "$code" = 200 ]
kill -TERM "$first"
wait_exit "$first" 30
check "bind: the first exits 0" [ "$status" = 0 ]

### 6. An invalid configuration.
new_case
serve a KONBINI_NO_SUCH_KEY=sekret-value
wait_exit "$pid" 30
show a
check "configuration: the exit status is 1" [ "$status" = 1 ]
check "configuration: the variable is named" grep -q '"class":"unknown-variable","names":"KONBINI_NO_SUCH_KEY"' "$dir/a.out"
check "configuration: its value is not logged" no grep -rq 'sekret-value' "$dir/a.out" "$dir/a.err"
check "configuration: only events on standard output" only_json "$dir/a.out"

### 7. A storage condition in a request thread (ADR 0015 AC 8).
new_case
serve a
check "storage: ready" wait_code /health/ready 200 30
get_to "$dir/exhaust" /api/v1/spine-echo/exhaust 30
wait_exit "$pid" 60
show a
check "storage: the process ends by itself" [ "$status" != running ]
check "storage: the exit status is nonzero" [ "$status" != 0 ]
check "storage: one line names it" \
  grep -q '"event":"process_failed","condition":"CONTROL-STACK-EXHAUSTED"' "$dir/a.err"
check "storage: no debugger prompt" no_prompt "$dir/a.err"
check "storage: standard output holds only events" only_json "$dir/a.out"

### 8. A start refused for a damaged database leaves the log beside it, which may
### hold the only copy of the last commits (FL-APP-19).
new_case
leave_log "$db" "INSERT INTO notes (body) VALUES ('only in the log')"
damage "$db"
check "damaged: there is a log" test -s "$db-wal"
before=$(files_of "$db")
serve a
wait_exit "$pid" 30
show a
check "damaged: the exit status is 1" [ "$status" = 1 ]
check "damaged: the start is refused" last_has "$dir/a.out" 'spine-store:preflight_failed'
check "damaged: the main file and the log are unchanged" [ "$before" = "$(files_of "$db")" ]
check "damaged: the log is there" test -s "$db-wal"

printf 'serve-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
