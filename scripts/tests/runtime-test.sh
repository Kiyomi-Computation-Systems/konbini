#!/bin/sh
# The runtime safety of the built executable (Phase 1 plan, WP11a: ADR 0015,
# "Heap size", "Garbage collection", "Failing safely" and "Randomness and
# encoding", AC 7, 8, 13 (the request identifiers), 14 and 15; ADR 0007
# AC 16, generation half, and AC 24).
# `make check-runtime` runs this, inside the container, after it built the
# executable.
#
#   runtime-test.sh EXECUTABLE
PORT_BASE=22000
. "$(dirname -- "$0")/serve-lib.sh"

# The random part of the request identifier of the last reply: what follows
# the timestamp of the UUIDv7 (ADR 0015 AC 13).
random_of() { sed -n 's/^[Xx]-[Rr]equest-[Ii][Dd]: //p' "$dir/reply" | cut -c15-; }
generation_of() { sed -n 's/.*"event":"application_running".*"generation":"\([0-9a-f]*\)".*/\1/p' "$1"; }
failed_line()   { grep "\"event\":\"$2\"" "$1" | head -1; }

### 1. A heap of another size than the configured one (ADR 0015 AC 7).
new_case
serve a KONBINI_APPLICATION_RUNTIME_HEAP_MB=512
wait_exit "$pid" 30
show a
check "heap check: the process ends by itself" [ "$status" != running ]
check "heap check: the exit status is 1" [ "$status" = 1 ]
check "heap check: it says why" last_has "$dir/a.out" '"event":"heap_mismatch","configured_mb":512,"running_mb":1024'
check "heap check: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "heap check: only events on standard output" only_json "$dir/a.out"
check "heap check: nothing on standard error" no test -s "$dir/a.err"

### 2. The same size given both ways, no locale, a killed first process and
### a second start (ADR 0015 AC 14; ADR 0007 AC 16 and AC 24).
new_case
exe_args='--dynamic-space-size 512'
snowman=$(printf 'KONBINI_SPINE_\303\211CHO_\342\230\203')
env_options='-u LANG -u LC_ALL -u LC_CTYPE'
serve a KONBINI_APPLICATION_RUNTIME_HEAP_MB=512
check "heap given both ways: ready" wait_code /health/ready 200 30
check "heap given both ways: it says it runs" wait_event a application_running 5
first_generation=$(generation_of "$dir/a.out")
check "generation: the first start names one" [ ${#first_generation} = 32 ]
get /health 10
first_random=$(random_of)
check "request identifier: the first start gives one" [ ${#first_random} = 22 ]
kill -9 "$pid"
wait_exit "$pid" 10
serve b KONBINI_APPLICATION_RUNTIME_HEAP_MB=512
check "after a kill: the next start is ready" wait_code /health/ready 200 30
check "after a kill: it says it runs" wait_event b application_running 5
second_generation=$(generation_of "$dir/b.out")
check "generation: the second start names one" [ ${#second_generation} = 32 ]
check "generation: the two differ" [ "$first_generation" != "$second_generation" ]
get /health 10
second_random=$(random_of)
check "request identifier: the second start gives one" [ ${#second_random} = 22 ]
check "request identifier: their random bits differ" [ "$first_random" != "$second_random" ]
kill -TERM "$pid"
wait_exit "$pid" 30
show b
check "after a kill: the second exits 0" [ "$status" = 0 ]
exe_args=
serve c "$snowman=1"
wait_exit "$pid" 30
show c
check "no locale: the exit status is 1" [ "$status" = 1 ]
check "no locale: the variable is named as UTF-8" \
  grep -q "\"names\":\"$snowman\"" "$dir/c.out"
check "no locale: only events on standard output" only_json "$dir/c.out"
env_options=

### 3. Heap exhaustion in a request thread (ADR 0015 AC 8).
new_case
exe_args='--dynamic-space-size 256'
serve a KONBINI_APPLICATION_RUNTIME_HEAP_MB=256
check "heap, request: ready" wait_code /health/ready 200 30
get_to "$dir/exhaust" /api/v1/spine-echo/exhaust-heap 60
wait_exit "$pid" 60
show a
check "heap, request: the process ends by itself" [ "$status" != running ]
check "heap, request: the exit status is 1" [ "$status" = 1 ]
check "heap, request: one line says so" \
  grep -q '^{"time":"[^"]*","level":"error","event":"process_failed","condition":"HEAP-EXHAUSTED-ERROR","thread":"[^"]*","frames":""}$' "$dir/a.err"
check "heap, request: no debugger prompt" no_prompt "$dir/a.err"
check "heap, request: no backtrace" no grep -q '^Backtrace\|^[0-9]*: (' "$dir/a.err"
check "heap, request: standard output holds only events" only_json "$dir/a.out"

# One cons at a time: almost nothing is free when the heap is exhausted, so
# the line may not be written. The process must still end, with no prompt.
new_case
serve a KONBINI_APPLICATION_RUNTIME_HEAP_MB=256
check "heap, slowly: ready" wait_code /health/ready 200 30
get_to "$dir/exhaust" /api/v1/spine-echo/exhaust-heap-slowly 60
wait_exit "$pid" 60
show a
check "heap, slowly: the process ends by itself" [ "$status" != running ]
check "heap, slowly: the exit status is nonzero" [ "$status" != 0 ]
check "heap, slowly: no debugger prompt on standard error" no_prompt "$dir/a.err"
check "heap, slowly: no debugger on standard output" no grep -q 'debugger invoked' "$dir/a.out"
check "heap, slowly: no backtrace" no grep -q '^Backtrace\|^[0-9]*: (' "$dir/a.err"

### 4. Heap exhaustion in a worker thread (ADR 0015 AC 8).
new_case
serve a KONBINI_APPLICATION_RUNTIME_HEAP_MB=256 KONBINI_SPINE_STORE_TEST_WORKER_FAULT=heap
wait_exit "$pid" 60
show a
check "heap, worker: the process ends by itself" [ "$status" != running ]
check "heap, worker: the exit status is 1" [ "$status" = 1 ]
check "heap, worker: one line names the condition and the worker's thread" \
  grep -q '"event":"process_failed","condition":"HEAP-EXHAUSTED-ERROR","thread":"konbini worker note-keeper generation 1"' "$dir/a.err"
check "heap, worker: no debugger prompt" no_prompt "$dir/a.err"
# The worker fails while the application starts: there may be no event yet.
check "heap, worker: standard output holds nothing but events" no grep -qv '^{".*}$' "$dir/a.out"
exe_args=

### 5. Control stack exhaustion in a worker thread, in the executable.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=storage
wait_exit "$pid" 60
show a
check "stack, worker: the process ends by itself" [ "$status" != running ]
check "stack, worker: the exit status is 1" [ "$status" = 1 ]
check "stack, worker: one line names the condition and the worker's thread" \
  grep -q '"event":"process_failed","condition":"CONTROL-STACK-EXHAUSTED","thread":"konbini worker note-keeper generation 1"' "$dir/a.err"
check "stack, worker: no debugger prompt" no_prompt "$dir/a.err"

### 6. An ERROR in a thread that is nobody's boundary: a coordinated
### shutdown and a nonzero exit (owner decision of 2026-12-22, FL-APP-04).
new_case
serve a
check "thread error: ready" wait_code /health/ready 200 30
# The answer may lose a race with the shutdown it causes: it is not checked.
get /api/v1/spine-echo/spawn-error 10
wait_exit "$pid" 30
show a
check "thread error: the process ends by itself" [ "$status" != running ]
check "thread error: the exit status is 1" [ "$status" = 1 ]
line=$(failed_line "$dir/a.err" thread_failed)
check "thread error: one line names the condition and the thread" \
  sh -c 'printf "%s\n" "$1" | grep -q "\"condition\":\"SPINE-ECHO-FAULT\",\"thread\":\"spine-echo failing thread\",\"frames\":\"[^\"]"' sh "$line"
check "thread error: standard error holds that line only" [ "$(wc -l <"$dir/a.err")" = 1 ]
check "thread error: the shutdown names its cause" grep -q '"event":"shutdown_started","cause":"thread_failed"' "$dir/a.out"
check "thread error: the report names the failure" last_has "$dir/a.out" '"failures":"application:thread_failed"'
check "thread error: the shutdown is complete" last_has "$dir/a.out" '"complete":true'
check "thread error: the failure is counted" last_has "$dir/a.out" '"thread_failures":1'
check "thread error: only events on standard output" only_json "$dir/a.out"

### 7. An ERROR in a supervisor's tick: the same.
new_case
# The worker's fault waits for /arm-worker-fault, so it cannot make the start
# fail. The report fault is live from the start: any event of the supervisor
# before the arming (a stall, under a heavy load) would fire it early.
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=error-after-report \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false KONBINI_SPINE_STORE_TEST_REPORT_FAULT=true
check "tick error: ready" wait_code /health/ready 200 30
get /api/v1/spine-store/arm-worker-fault 10
check "tick error: the fault is armed" [ "$code" = 200 ]
wait_exit "$pid" 60
show a
check "tick error: the process ends by itself" [ "$status" != running ]
check "tick error: the exit status is 1" [ "$status" = 1 ]
check "tick error: one line names the ticking thread" \
  grep -q '"event":"thread_failed","condition":"SPINE-STORE-FAULT","thread":"konbini supervisor ticker"' "$dir/a.err"
check "tick error: the shutdown names its cause" grep -q '"event":"shutdown_started","cause":"thread_failed"' "$dir/a.out"
check "tick error: the report names the failure" last_has "$dir/a.out" 'application:thread_failed'
check "tick error: only events on standard output" only_json "$dir/a.out"

### 8. A long collection is one event (ADR 0015 AC 15).
new_case
serve a
check "collection: ready" wait_code /health/ready 200 30
get /api/v1/spine-echo/collect 60
check "collection: the route answers" [ "$code" = 200 ]
check "collection: the event is logged" wait_event a gc_pause 10
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "collection: the process exits 0" [ "$status" = 0 ]
check "collection: the event has its fields" grep -q '"event":"gc_pause","pause_ms":[0-9]*,"heap_bytes":[0-9]*}' "$dir/a.out"
check "collection: the last event holds the observations" \
  last_has "$dir/a.out" '"thread_failures":0,"dropped_lines":0,"gc_time_ms":[0-9]*,"heap_bytes":[0-9]*}'
check "collection: only events on standard output" only_json "$dir/a.out"

### 9. Clack reads SERVER_STARTER_PORT by itself and refuses to listen: an
### ordinary failed start.
new_case
serve a SERVER_STARTER_PORT=1
wait_exit "$pid" 30
show a
check "server starter: the process ends by itself" [ "$status" != running ]
check "server starter: the exit status is 1" [ "$status" = 1 ]
check "server starter: the report is the last event" last_has "$dir/a.out" '"event":"application_stopped"'
check "server starter: its cleanup is complete" last_has "$dir/a.out" '"complete":true'
check "server starter: nothing on standard error" no test -s "$dir/a.err"

### 10. A critical worker that exhausts its restart budget while the
### application runs: a coordinated shutdown and a nonzero exit (ADR 0015 AC 9,
### second sentence; ADR 0007 AC 35 is the :starting half). The smallest
### budget is one restart; the window must exceed restart-max times the stall
### threshold (2), the cancel wait (1) and 60. The fault waits for the arming,
### so the worker cannot fail before the application is ready and make the
### start fail instead.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=error-after-report \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_RESTART_MAX=1 KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS=70 \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=1000
check "budget: ready" wait_code /health/ready 200 30
check "budget: the application says it runs" wait_event a application_running 5
check "budget: it has not begun to shut down" no grep -q '"event":"shutdown_started"' "$dir/a.out"
get /api/v1/spine-store/arm-worker-fault 10
check "budget: the fault is armed" [ "$code" = 200 ]
wait_exit "$pid" 60
show a
check "budget: the process ends by itself" [ "$status" != running ]
check "budget: the exit status is 1" [ "$status" = 1 ]
check "budget: the application ran before it ended" \
  [ "$(grep -n '"event":"application_running"' "$dir/a.out" | head -1 | cut -d: -f1)" -lt \
    "$(grep -n '"event":"shutdown_started"' "$dir/a.out" | head -1 | cut -d: -f1)" ]
check "budget: the shutdown starts once" [ "$(grep -c '"event":"shutdown_started"' "$dir/a.out")" = 1 ]
check "budget: its cause is the worker's terminal condition" \
  grep -q '"event":"shutdown_started","cause":"worker_terminal"' "$dir/a.out"
check "budget: the last event is the report" last_has "$dir/a.out" '"event":"application_stopped"'
check "budget: the report names the failure" \
  last_has "$dir/a.out" '"failures":"spine-store:worker_restart_budget_exhausted"'
check "budget: the shutdown is complete" last_has "$dir/a.out" '"complete":true'
check "budget: no debugger prompt" no_prompt "$dir/a.err"
check "budget: no backtrace" no grep -q '^Backtrace\|^[0-9]*: (' "$dir/a.err"
check "budget: no debugger on standard output" no grep -q 'debugger invoked' "$dir/a.out"
check "budget: only events on standard output" only_json "$dir/a.out"

### 11. effective-config (ADR 0009, "Secret handling and inspection"). No key
### of the spine profile takes a secret, so a secret reference can only be
### given where it is refused; the redaction of a resolved secret is shown by
### the application's tests.
new_case
payload_name=EFFECTIVE_PAYLOAD_51c9
payload_value=effective-secret-value-b27e
# inspect NAME [VARIABLE=VALUE ...]: run the command with the secret's variable
# set; $status is its exit status.
inspect() {
  name=$1; shift
  env "$payload_name=$payload_value" "$@" "$exe" effective-config \
    <"$tmp/stdin" >"$dir/$name.out" 2>"$dir/$name.err"
  status=$?
}
silent() {
  no grep -q "$payload_name\|$payload_value" "$dir/$1.out" "$dir/$1.err"
}
shows() {
  grep -q "\"event\":\"configuration_key\",\"key\":\"$2\",.*$3" "$dir/$1.out"
}
inspect a KONBINI_SPINE_STORE_DATABASE_PATH="$dir/absent/app.db" \
  KONBINI_APPLICATION_LISTENER_PORT="$port"
show a
check "effective-config: the exit status is 0" [ "$status" = 0 ]
check "effective-config: only events on standard output" only_json "$dir/a.out"
check "effective-config: nothing on standard error" no test -s "$dir/a.err"
check "effective-config: nothing of the secret's variable" silent a
missing=
for key in $(sed -n 's/^| =KONBINI_[A-Z_]*= *| =\([^=]*\)=.*/\1/p' "$root/README.org") \
  application.capability.spine-store.mount application.capability.spine-echo.mount \
  application.service.spine-echo.enabled spine-store.database.path \
  spine-store.test.worker-fault spine-echo.test.hold-ms; do
  shows a "$key" '' || missing="$missing $key"
done
check "effective-config: every declared key is there (missing:$missing)" [ -z "$missing" ]
check "effective-config: a key that was set comes from the environment" \
  shows a application.listener.port "\"origin\":\"environment\",\"value\":\"$port\""
check "effective-config: another has its default" \
  shows a application.log.level '"origin":"default","value":"info"'
check "effective-config: no database is made" no test -e "$dir/absent"
inspect b KONBINI_SPINE_STORE_DATABASE_PATH="$db" \
  KONBINI_APPLICATION_LISTENER_PORT="env:$payload_name"
show b
check "effective-config, refused: the exit status is 1" [ "$status" = 1 ]
check "effective-config, refused: the key and the class are named" \
  grep -q '"class":"malformed","names":"application.listener.port"' "$dir/b.out"
check "effective-config, refused: no key is reported" \
  no grep -q '"event":"configuration_key"' "$dir/b.out"
check "effective-config, refused: nothing of the reference or its value" silent b
"$exe" effective-config extra <"$tmp/stdin" >"$dir/c.out" 2>"$dir/c.err"
status=$?
check "effective-config: an argument is a usage error" [ "$status" = 2 ]
check "effective-config: a usage error prints nothing on standard output" no test -s "$dir/c.out"

### 12. The request boundary of the executable (ADR 0003, "Canonical path
### grammar", "Request identifier" and "Problem Details").
new_case
serve a
check "boundary: ready" wait_code /health/ready 200 30
check "boundary: it says it runs" wait_event a application_running 5
check "boundary: the start logs no failed write" \
  no grep -q '"event":"response_write_failed"' "$dir/a.out"
# problem_with STATUS NAME: the reply in $dir/reply is that Problem, with one
# identifier in header and body.
problem_with() {
  identifier=$(sed -n 's/^[Xx]-[Rr]equest-[Ii][Dd]: //p' "$dir/reply")
  [ "$code" = "$1" ] \
    && grep -qi '^content-type: application/problem+json$' "$dir/reply" \
    && [ -n "$identifier" ] \
    && grep -q "\"request_id\":\"$identifier\"" "$dir/reply" \
    && no grep -qi '^server:\|<html' "$dir/reply"
}
get /api/v1/spine-store/a%2Fb 10
check "boundary: an encoded separator is 400, one identifier in header and body" \
  problem_with 400
# A length the process could not allocate, with a Content-Type the server
# cannot read.
(cd "$root" && "$sealed" --non-interactive --load "$client" --end-toplevel-options \
  "$port" /health 10 'Content-Type:' 'Content-Length: 3000000000') \
  </dev/null 2>/dev/null | tr -d '\r' >"$dir/reply"
code=$(sed -n '1s/^HTTP\/[0-9.]* \([0-9][0-9][0-9]\).*/\1/p' "$dir/reply")
check "boundary: an unreadable Content-Type is a Problem" problem_with 400
get /health 10
check "boundary: the process still answers" [ "$code" = 200 ]
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "boundary: the process exits 0" [ "$status" = 0 ]
check "boundary: nothing on standard error" no test -s "$dir/a.err"

# request FILE LINE ... : write a request of the request line and header lines
# given, and the empty line, into FILE. What follows the head is appended by
# the caller.
request() {
  file=$1; shift
  printf '%s\r\n' "$@" '' >"$file"
}

# send FILE [TIMEOUT]: send the octets of FILE; the reply is in $dir/reply and
# $code, as get leaves them.
send() { get "@$1" "${2:-10}"; }

# problem STATUS CODE: the reply is the Problem CODE with STATUS.
problem() { problem_with "$1" && grep -q "\"code\":\"$2\"" "$dir/reply"; }

### 13. Without the permission for plain HTTP the defaults refuse every /api/v1
### request (ADR 0014), and the health routes still answer.
new_case
serve a KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=false
check "transport: ready" wait_code /health/ready 200 30
get /api/v1/spine-echo/ping
check "transport: plain HTTP is 403 insecure_transport" problem 403 insecure_transport
get /health
check "transport: GET /health is 200" [ "$code" = 200 ]
check "transport: no warning that plain HTTP is allowed" \
  no grep -q '"event":"insecure_transport_allowed"' "$dir/a.out"
kill -TERM "$pid"
wait_exit "$pid" 30

### 14. The order of the refusals (ADR 0018; ADR 0003, "Request limits"): one
### request that breaks every rule at once, mended one rule at a time.
new_case
serve a KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=false \
  KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES=127.0.0.1 \
  KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT=1 \
  KONBINI_APPLICATION_REQUEST_MAX_BODY_BYTES=1024 \
  KONBINI_SPINE_ECHO_TEST_HOLD_MS=8000
check "order: ready" wait_code /health/ready 200 30
line='POST /api/v1/spine-echo/private HTTP/1.1'
client_address='X-Forwarded-For: 203.0.113.9'
secure='X-Forwarded-Proto: https'
request "$dir/worst" "$line" 'Host: h' 'Content-Type: text/plain' 'Content-Length: 2000'
request "$dir/held-request" 'GET /api/v1/spine-echo/hold HTTP/1.1' 'Host: h' \
  "$client_address" "$secure"
get_to "$dir/held" "@$dir/held-request" 30
tries=0
while [ "$tries" -lt 20 ]; do
  send "$dir/worst" 5
  [ "$code" = 503 ] && break
  # the held request lost the race for the one slot: send it again
  if grep -q '^HTTP/1.1 503' "$dir/held" 2>/dev/null; then
    get_to "$dir/held" "@$dir/held-request" 30
  fi
  sleep 0.25; tries=$((tries + 1))
done
check "order: the gate first, with every other rule broken: 503" problem 503 service_unavailable
check "order: the 503 says when to come back" grep -qi '^retry-after: 1$' "$dir/reply"
check "order: the held request finishes" wait_file "$dir/held" 20
check "order: the held request is 200" grep -q '^HTTP/1.1 200' "$dir/held"
send "$dir/worst"
check "order: then the forwarded headers: 400" problem 400 malformed_request
request "$dir/r" "$line" 'Host: h' 'Content-Type: text/plain' 'Content-Length: 2000' \
  "$client_address"
send "$dir/r"
check "order: then the scheme: 403" problem 403 insecure_transport
request "$dir/r" 'POST /api/v1/spine-echo/nothing HTTP/1.1' 'Host: h' \
  'Content-Type: text/plain' 'Content-Length: 2000' "$client_address" "$secure"
send "$dir/r"
check "order: then the route: 404" problem 404 not_found
request "$dir/r" 'GET /api/v1/spine-echo/private HTTP/1.1' 'Host: h' "$client_address" "$secure"
send "$dir/r"
check "order: and its method: 405" problem 405 method_not_allowed
request "$dir/r" "$line" 'Host: h' 'Content-Type: text/plain' 'Content-Length: 2000' \
  "$client_address" "$secure"
send "$dir/r"
check "order: then the declared length: 413" problem 413 payload_too_large
request "$dir/r" "$line" 'Host: h' 'Content-Type: text/plain' 'Content-Length: 2' \
  "$client_address" "$secure"
send "$dir/r"
check "order: then the media type, before any credential: 415" problem 415 unsupported_media_type
request "$dir/r" "$line" 'Host: h' 'Content-Type: application/json' 'Content-Length: 2' \
  "$client_address" "$secure"
send "$dir/r"
check "order: then the credential: 401" problem 401 unauthorized
check "order: the 401 has its challenge" grep -qi '^www-authenticate: Bearer$' "$dir/reply"
kill -TERM "$pid"
wait_exit "$pid" 30

### 15. A chunked body over the limit is refused while it streams (ADR 0015,
### follow-up): no last chunk is ever sent, and the answer comes all the same.
new_case
serve a KONBINI_APPLICATION_REQUEST_MAX_BODY_BYTES=1024
check "chunked: ready" wait_code /health/ready 200 30
chunked() {
  request "$dir/r" 'POST /api/v1/spine-echo/submit HTTP/1.1' 'Host: h' \
    'Content-Type: application/json' 'Transfer-Encoding: chunked'
}
chunked
printf '2\r\n{}\r\n0\r\n\r\n' >>"$dir/r"
send "$dir/r"
check "chunked: a body within the limit is read" [ "$code" = 200 ]
check "chunked: and handled" grep -q '^submitted' "$dir/reply"
chunked
printf '7d0\r\n%2000s\r\n' '' >>"$dir/r"
send "$dir/r" 8
check "chunked: over the limit and unfinished: 413" problem 413 payload_too_large
chunked
printf 'FFFFFFFF\r\n%2000s' '' >>"$dir/r"
send "$dir/r" 8
check "chunked: a chunk of 4 GiB is not allocated: 413" problem 413 payload_too_large
get /health
check "chunked: the process still answers" [ "$code" = 200 ]
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "chunked: the process exits 0" [ "$status" = 0 ]
check "chunked: nothing on standard error" no test -s "$dir/a.err"

printf 'runtime-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
