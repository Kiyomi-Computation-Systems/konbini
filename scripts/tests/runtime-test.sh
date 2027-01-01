#!/bin/sh
# The runtime safety of the built executable (Phase 1 plan, WP11a: ADR 0015,
# "Heap size", "Garbage collection", "Failing safely" and "Randomness and
# encoding", AC 7, 8, 13 (the request identifiers), 14 and 15; ADR 0007
# AC 16, generation half, and AC 24; Phase 2 plan, WP21b: ADR 0007's startup
# deadline, stalls and degraded readiness, CD-24).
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
# problem STATUS CODE: the reply is the Problem CODE with STATUS.
problem() { problem_with "$1" && grep -q "\"code\":\"$2\"" "$dir/reply"; }

# ADR 0003, "Canonical path grammar": refused as a malformed request before
# routing. An encoded separator, NUL, a malformed escape, invalid UTF-8 and a
# control character.
for path in a%2Fb a%00b a%zzb a%FFb a%0Ab; do
  get "/api/v1/spine-store/$path" 10
  check "boundary: $path is 400 malformed_request, one identifier in header and body" \
    problem 400 malformed_request
done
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
# The head is bounded too, at 16384 octets (ADR 0003, "Request limits").
# padded_head N: a whole request for /health in $dir/r, its head N octets long.
padded_head() {
  request "$dir/r" 'GET /health HTTP/1.1' 'Host: h' 'X-Pad: '
  request "$dir/r" 'GET /health HTTP/1.1' 'Host: h' \
    "X-Pad: $(printf "%$(($1 - $(wc -c <"$dir/r")))s" '' | tr ' ' a)"
}
padded_head 16384
send "$dir/r"
check "head: 16384 octets are served" [ "$code" = 200 ]
padded_head 16385
check "head: the next case is one octet over" [ "$(wc -c <"$dir/r")" = 16385 ]
send "$dir/r"
check "head: 16385 octets are 431" problem 431 request_header_fields_too_large
check "head: with a request identifier" [ "$(random_of | wc -c)" = 23 ]
get /health
check "chunked: the process still answers" [ "$code" = 200 ]
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "chunked: the process exits 0" [ "$status" = 0 ]
check "chunked: nothing on standard error" no test -s "$dir/a.err"

# What the cases below share. now_ms: the wall clock in milliseconds, the clock
# of the events' "time". event_ms NAME EVENT N: the time of the Nth line of
# EVENT in NAME's output. body_is TEXT: a line of the last reply is TEXT.
now_ms()   { echo $(($(date +%s%N) / 1000000)); }
event_ms() {
  time=$(grep "\"event\":\"$2\"" "$dir/$1.out" | sed -n "$3p" | sed 's/^{"time":"\([^"]*\)".*/\1/')
  [ -n "$time" ] && echo $(($(date -d "$time" +%s%N) / 1000000))
}
events()   { grep -c "\"event\":\"$2\"" "$dir/$1.out"; }
body_is()  { grep -qxF "$1" "$dir/reply"; }
ready_body='{"status":"ready"}'
degraded_body='{"status":"ready","degraded":true}'
# The waits below are long beside what a healthy machine needs, so that a
# loaded one does not fail them; each ends as soon as what it awaits is there.
# wait_body TEXT LIMIT: true when /health/ready answers 200 with the body TEXT
# within LIMIT seconds.
wait_body() {
  body_deadline=$(($(date +%s) + $2))
  while kill -0 "$pid" 2>/dev/null; do
    get /health/ready 5
    [ "$code" = 200 ] && body_is "$1" && return 0
    [ "$(date +%s)" -gt "$body_deadline" ] && break
    sleep 0.1
  done
  return 1
}

### 16. The startup deadline (ADR 0007, APP-06 and "Startup and partial-failure
### ordering"; AC 21's deadline half; CD-24). The store's start holds for longer
### than application.startup.deadline-ms, which it observes.
new_case
began=$(now_ms)
# 6 s: the start must reach the store's start, which holds, before the deadline.
serve a KONBINI_APPLICATION_STARTUP_DEADLINE_MS=6000 \
  KONBINI_SPINE_STORE_TEST_HOLD_START_MS=60000
# Every 50 ms until the process ends: does it hold a listening socket?
listened=no
tries=0
while kill -0 "$pid" 2>/dev/null && [ "$tries" -lt 600 ]; do
  listens "$pid" "$port" && listened=yes
  sleep 0.05; tries=$((tries + 1))
done
wait_exit "$pid" 10
elapsed=$(($(now_ms) - began))
show a
check "startup deadline: the process ends by itself" [ "$status" != running ]
check "startup deadline: the exit status is 1" [ "$status" = 1 ]
check "startup deadline: not before the deadline ($elapsed ms)" [ "$elapsed" -ge 6000 ]
# A start that does not heed the deadline ends when the 60 s hold does.
check "startup deadline: long before the hold ends ($elapsed ms)" [ "$elapsed" -lt 30000 ]
check "startup deadline: no listener at any moment" [ "$listened" = no ]
check "startup deadline: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "startup deadline: the service and the application say so" last_has "$dir/a.out" \
  '"failures":"spine-store:deadline_exceeded,application:startup_deadline_exceeded"'
check "startup deadline: what was opened is released" last_has "$dir/a.out" '"complete":true.*"unreleased":""'
check "startup deadline: only events on standard output" only_json "$dir/a.out"
check "startup deadline: nothing on standard error" no test -s "$dir/a.err"
serve b
check "startup deadline: a second start on the same database is ready" wait_code /health/ready 200 30
kill -TERM "$pid"
wait_exit "$pid" 30
show b
check "startup deadline: the second start exits 0" [ "$status" = 0 ]

# A start that ends inside the deadline serves, and the deadline no longer
# applies once it runs. The case takes 16 s: it must see the deadline pass, and
# a loaded machine needs most of those 15 s to start.
new_case
began=$(now_ms)
serve a KONBINI_APPLICATION_STARTUP_DEADLINE_MS=15000 \
  KONBINI_SPINE_STORE_TEST_HOLD_START_MS=3500
check "inside the deadline: ready" wait_code /health/ready 200 30
check "inside the deadline: it says it runs" wait_event a application_running 30
while [ $(($(now_ms) - began)) -lt 16000 ]; do sleep 0.1; done
get /health/ready 5
check "inside the deadline: still ready after the deadline has passed" [ "$code" = 200 ]
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "inside the deadline: the exit status is 0" [ "$status" = 0 ]

### 17. A critical worker that stalls and heeds its cancellation (ADR 0007,
### "Workers and supervision"; CD-24): unready, restarted under the budget, and
### the budget spent ends the process (APP-10). The store's stall threshold is
### 2 s; the window must exceed restart-max (2) times 2 + 1 + 60. Two restarts,
### so that the second backoff, 2 to 4 s, is long enough to be seen unready by
### a loaded machine.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=stall \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_RESTART_MAX=2 KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS=130 \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=1000
check "stall: ready" wait_code /health/ready 200 30
check "stall: it says it runs" wait_event a application_running 30
armed=$(now_ms)
get /api/v1/spine-store/arm-worker-fault 10
check "stall: the fault is armed" [ "$code" = 200 ]
# 2 s to the stall, then the backoff: the answer is 503 for that long.
check "stall: unready while the worker is stalled" wait_code /health/ready 503 30
check "stall: the body names nothing" body_is '{"status":"not_ready"}'
check "stall: the application has not begun to shut down" no grep -q '"event":"shutdown_started"' "$dir/a.out"
# Three stalls of 2 s and backoffs of 1 to 2 and 2 to 4 s: about 10 s.
wait_exit "$pid" 60
show a
check "stall: the process ends by itself" [ "$status" != running ]
check "stall: the exit status is 1" [ "$status" = 1 ]
check "stall: three failures, one for each generation" [ "$(events a worker_failure)" = 3 ]
check "stall: then one terminal condition" [ "$(events a worker_terminal)" = 1 ]
first=$(event_ms a worker_failure 1)
second=$(event_ms a worker_failure 2)
check "stall: not found before the threshold ($((${first:-0} - armed)) ms)" \
  [ $((${first:-0} - armed)) -ge 2000 ]
third=$(event_ms a worker_failure 3)
# From one stall found to the next: the backoff, at least 1 s and then 2 s, the
# start, and 2 s without a heartbeat. Load only adds to it; the 100 ms are for
# the two clocks (the events' wall clock, the supervisor's monotonic one).
check "stall: the next generation started after the backoff and stalled ($((${second:-0} - ${first:-0})) ms)" \
  [ $((${second:-0} - ${first:-0})) -ge 2900 ]
check "stall: the backoff grew ($((${third:-0} - ${second:-0})) ms)" \
  [ $((${third:-0} - ${second:-0})) -ge 3900 ]
check "stall: the shutdown's cause is the worker's terminal condition" \
  grep -q '"event":"shutdown_started","cause":"worker_terminal"' "$dir/a.out"
check "stall: the report names the failure" \
  last_has "$dir/a.out" '"failures":"spine-store:worker_restart_budget_exhausted"'
check "stall: the shutdown is complete" last_has "$dir/a.out" '"complete":true'
check "stall: only events on standard output" only_json "$dir/a.out"

### 18. A critical worker that stalls and ignores its cancellation: no
### replacement, and once application.worker.cancel-wait-ms has passed the
### same end. Its thread never ends, so the stop runs to the grace period.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=stall-ignoring-cancel \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=10000 \
  KONBINI_APPLICATION_SHUTDOWN_GRACE_MS=2000 \
  KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS=500
check "stuck: ready" wait_code /health/ready 200 30
check "stuck: it says it runs" wait_event a application_running 30
get /api/v1/spine-store/arm-worker-fault 10
check "stuck: the fault is armed" [ "$code" = 200 ]
check "stuck: unready while the cancellation is awaited" wait_code /health/ready 503 30
check "stuck: no shutdown during the cancel wait" no grep -q '"event":"shutdown_started"' "$dir/a.out"
# 2 s to the stall, 10 s of cancel wait, which leaves a loaded machine the
# time to be answered before the shutdown, and 2 s of grace.
wait_exit "$pid" 60
show a
check "stuck: the process ends by itself" [ "$status" != running ]
check "stuck: the exit status is 1" [ "$status" = 1 ]
check "stuck: one failure and no second generation's" [ "$(events a worker_failure)" = 1 ]
check "stuck: one terminal condition" [ "$(events a worker_terminal)" = 1 ]
found=$(event_ms a worker_failure 1)
given_up=$(event_ms a worker_terminal 1)
check "stuck: not given up before the cancel wait ($((${given_up:-0} - ${found:-0})) ms)" \
  [ $((${given_up:-0} - ${found:-0})) -ge 9900 ]
ended=$(event_ms a application_stopped 1)
# The default grace period is 30 s; the one given here is 2 s.
check "stuck: ended at the grace period given ($((${ended:-0} - ${given_up:-0})) ms)" \
  [ $((${ended:-0} - ${given_up:-0})) -lt 25000 ]
check "stuck: the report is incomplete" last_has "$dir/a.out" '"complete":false'
check "stuck: it lists the worker as not released" last_has "$dir/a.out" '"unreleased":"spine-store:[^"]*worker'
check "stuck: it names the budget" last_has "$dir/a.out" 'spine-store:worker_restart_budget_exhausted'
check "stuck: it names the grace period" last_has "$dir/a.out" 'application:shutdown_deadline_exceeded'
check "stuck: only events on standard output" only_json "$dir/a.out"

### 19. A noncritical worker that fails: ready and degraded, and ready again
### when its replacement runs (ADR 0007, "Liveness, readiness, and
### degradation"; CD-24). Three faulty generations: 7 to 14 s of backoff, so that
### a loaded machine is answered within it.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_CRITICAL=false \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT=error-after-report \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_GENERATIONS=3 \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false
check "degraded: ready" wait_code /health/ready 200 30
check "degraded: plain ready first" body_is "$ready_body"
get /api/v1/spine-store/arm-worker-fault 10
check "degraded: the fault is armed" [ "$code" = 200 ]
check "degraded: /health/ready is 200, ready and degraded" wait_body "$degraded_body" 30
check "degraded: the event names the service and the worker" grep -q \
  '"level":"warn","event":"worker_failure","service":"spine-store","worker":"note-keeper","critical":false' \
  "$dir/a.out"
# Three backoffs, 14 s at most.
check "degraded: plain ready again" wait_body "$ready_body" 45
check "degraded: three generations failed" [ "$(events a worker_failure)" = 3 ]
check "degraded: no terminal condition and no shutdown" \
  no grep -q '"event":"worker_terminal"\|"event":"shutdown_started"' "$dir/a.out"
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "degraded: the exit status is 0" [ "$status" = 0 ]

# A noncritical worker given up: the service stays degraded and nothing exits.
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_CRITICAL=false \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT=stall-ignoring-cancel \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=1000
check "noncritical given up: ready" wait_code /health/ready 200 30
get /api/v1/spine-store/arm-worker-fault 10
# 2 s to the stall and 1 s of cancel wait.
check "noncritical given up: the terminal condition is logged" wait_event a worker_terminal 30
get /health/ready 5
check "noncritical given up: still 200, ready and degraded" [ "$code" = 200 ]
check "noncritical given up: the body says degraded" body_is "$degraded_body"
check "noncritical given up: no shutdown" no grep -q '"event":"shutdown_started"' "$dir/a.out"
# Its thread never ends: a stop would only wait out the grace period.
kill -9 "$pid"
wait_exit "$pid" 10

### 20. A noncritical worker that exhausts its restart budget: the service stays
### degraded and nothing exits (ADR 0007, "Workers and supervision").
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_CRITICAL=false \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT=error-after-report \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_RESTART_MAX=1 KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS=70 \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=1000
check "noncritical budget: ready" wait_code /health/ready 200 30
get /api/v1/spine-store/arm-worker-fault 10
check "noncritical budget: the terminal condition is logged" wait_event a worker_terminal 30
check "noncritical budget: it names the worker as noncritical" grep -q \
  '"event":"worker_terminal","service":"spine-store","worker":"note-keeper","critical":false' "$dir/a.out"
get /health/ready 5
check "noncritical budget: still 200" [ "$code" = 200 ]
check "noncritical budget: ready and degraded" body_is "$degraded_body"
check "noncritical budget: no shutdown" no grep -q '"event":"shutdown_started"' "$dir/a.out"
kill -TERM "$pid"
wait_exit "$pid" 30
show a
check "noncritical budget: SIGTERM then gives 0" [ "$status" = 0 ]
check "noncritical budget: the report is complete" last_has "$dir/a.out" '"complete":true'

### 21. A terminal condition during the shutdown (APP-18): recorded, the
### teardown goes on, and the exit status is nonzero. A held request keeps the
### application draining its requests, its workers still supervised, while the
### worker spends its budget: two restarts, 3 to 6 s of backoff.
# connected: a connection to the case's port is established.
connected() {
  awk -v port=":$(printf '%04X' "$port")" \
    '$4 == "01" && substr($2, length($2) - 4) == port { found = 1 } END { exit !found }' /proc/net/tcp
}
new_case
serve a KONBINI_SPINE_STORE_TEST_WORKER_FAULT=error-after-report \
  KONBINI_SPINE_STORE_TEST_WORKER_FAULT_ARMED=false \
  KONBINI_APPLICATION_WORKER_RESTART_MAX=2 KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS=130 \
  KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS=1000 KONBINI_SPINE_ECHO_TEST_HOLD_MS=10000
check "during shutdown: ready" wait_code /health/ready 200 30
get_to "$dir/held" /api/v1/spine-echo/hold 60
tries=0
while ! connected && [ "$tries" -lt 600 ]; do sleep 0.05; tries=$((tries + 1)); done
# from connected to admitted
sleep 1
get_to "$dir/armed" /api/v1/spine-store/arm-worker-fault 30
check "during shutdown: the fault is armed" wait_file "$dir/armed" 30
kill -TERM "$pid"
wait_exit "$pid" 60
show a
check "during shutdown: the held request is answered" \
  eval 'wait_file "$dir/held" 10 && grep -q "^HTTP/1.1 200" "$dir/held"'
check "during shutdown: the exit status is 1" [ "$status" = 1 ]
check "during shutdown: the signal began it" \
  grep -q '"event":"shutdown_started","cause":"stop_request"' "$dir/a.out"
check "during shutdown: the terminal condition came after" \
  [ "$(grep -n '"event":"shutdown_started"' "$dir/a.out" | head -1 | cut -d: -f1)" -lt \
    "$(grep -n '"event":"worker_terminal"' "$dir/a.out" | head -1 | cut -d: -f1)" ]
check "during shutdown: the report names the failure" \
  last_has "$dir/a.out" '"failures":"spine-store:worker_restart_budget_exhausted"'
check "during shutdown: the teardown went on to the end" \
  last_has "$dir/a.out" '"complete":true.*"unreleased":""'

printf 'runtime-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
