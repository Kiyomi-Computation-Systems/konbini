#!/bin/sh
# The `serve` command of the built executable under real signals (Phase 1
# plan, WP10: ADR 0007 AC 13, 48, 49, 51, 52 and 53; ADR 0015, the listener,
# and the request-thread half of AC 8). `make check-serve` runs this, inside
# the container, after it built the executable. The in-image tests hold what
# needs a raw connection or a full gate: ADR 0007 AC 43 and 44, ADR 0015 AC
# 10 to 12.
#
#   serve-test.sh EXECUTABLE
#
# Each case has a database and a port of its own. The executable's standard
# input stays open on a fifo, so a process that stopped at a prompt would
# wait and be seen. Requests are made by apps/konbini/tests/process/
# http-request.lisp over a raw socket (decision 15).
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
sealed=${SEALED:-scripts/sbcl-sealed.sh}
exe=${1:?usage: serve-test.sh EXECUTABLE}
case $exe in /*) ;; *) exe=$root/$exe ;; esac
client=apps/konbini/tests/process/http-request.lisp
migrate=apps/konbini/tests/process/migrate-spine.lisp
tmp=$(mktemp -d)
holder=
pids=
# Whatever ends this script, nothing it started is left running or on disk.
cleanup() {
  for pid in $pids; do kill -9 "$pid" 2>/dev/null; done
  [ -n "$holder" ] && kill "$holder" 2>/dev/null
  rm -rf "$tmp"
}
trap cleanup EXIT
trap 'exit 130' INT TERM
pass=0
fail=0
case=0
# Ports of this run: sixteen from a base that differs between runs, below
# the range the kernel gives to outgoing connections (32768 and up).
base=$((12000 + ($$ % 1200) * 16))

ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2
          for file in "$dir/out" "$dir/err"; do
            [ -f "$file" ] && sed 's/^/     /' "$file" | tail -8 >&2
          done; }
check() { name=$1; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }
no()    { ! "$@"; }

mkfifo "$tmp/stdin"
sleep 3600 >"$tmp/stdin" &
holder=$!

# new_case: a fresh directory, migrated database and port in $dir, $db, $port.
new_case() {
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir"
  db=$dir/app.db
  port=$((base + case))
  (cd "$root" && "$sealed" --non-interactive --load "$migrate" --end-toplevel-options "$db") \
    >"$dir/migrate" 2>&1 </dev/null || { cat "$dir/migrate" >&2; echo "serve-test: cannot migrate" >&2; exit 1; }
}

# serve NAME [VARIABLE=VALUE ...]: start the executable in the background
# with the case's database and port and the variables given; its output goes
# to $dir/NAME.out and $dir/NAME.err, and $pid is its process id.
serve() {
  name=$1; shift
  env KONBINI_SPINE_STORE_DATABASE_PATH="$db" KONBINI_APPLICATION_LISTENER_PORT="$port" "$@" \
    "$exe" serve <"$tmp/stdin" >"$dir/$name.out" 2>"$dir/$name.err" &
  pid=$!
  pids="$pids $pid"
  cp /dev/null "$dir/out"; cp /dev/null "$dir/err"
}

# get PATH [TIMEOUT] [PORT]: one request; the reply is in $dir/reply, without
# carriage returns, and $code is its status code, "refused" or "none".
get() {
  (cd "$root" && "$sealed" --non-interactive --load "$client" \
     --end-toplevel-options "${3:-$port}" "$1" "${2:-10}") </dev/null >"$dir/reply.raw" 2>/dev/null
  client_status=$?
  tr -d '\r' <"$dir/reply.raw" >"$dir/reply"
  code=$(sed -n '1s/^HTTP\/[0-9.]* \([0-9][0-9][0-9]\).*/\1/p' "$dir/reply")
  if [ -z "$code" ]; then
    if [ "$client_status" = 3 ]; then code=refused; else code=none; fi
  fi
}

# get_to FILE PATH TIMEOUT: the same in the background, the reply in FILE.
get_to() {
  (cd "$root" && "$sealed" --non-interactive --load "$client" \
     --end-toplevel-options "$port" "$2" "$3" </dev/null 2>/dev/null | tr -d '\r' >"$1") &
  pids="$pids $!"
}

# wait_code PATH CODE LIMIT: true when PATH answers CODE within LIMIT seconds.
wait_code() {
  tries=0
  while [ "$tries" -lt $(($3 * 4)) ]; do
    get "$1" 5
    [ "$code" = "$2" ] && return 0
    sleep 0.25; tries=$((tries + 1))
  done
  return 1
}

# wait_held LIMIT FILE PATH [FILE PATH ...]: true when a request to the
# echo's /ping is refused within LIMIT seconds, which is when the held
# requests fill the gate. A held request can arrive while a /ping is being
# answered and be refused in its place; one that was is sent again.
wait_held() {
  held_limit=$1; shift
  held_tries=0
  while [ "$held_tries" -lt $((held_limit * 4)) ]; do
    get /api/spine-echo/ping 5
    [ "$code" = 503 ] && return 0
    held_count=$#
    while [ "$held_count" -gt 0 ]; do
      if grep -q '^HTTP/1.1 503' "$1" 2>/dev/null; then get_to "$1" "$2" 30; fi
      set -- "$@" "$1" "$2"; shift 2
      held_count=$((held_count - 2))
    done
    sleep 0.25; held_tries=$((held_tries + 1))
  done
  return 1
}

# wait_exit PID LIMIT: wait at most LIMIT seconds; $status is the exit status
# or "running" when the process had to be killed.
wait_exit() {
  waited=0
  while kill -0 "$1" 2>/dev/null && [ "$waited" -lt $(($2 * 10)) ]; do
    sleep 0.1; waited=$((waited + 1))
  done
  if kill -0 "$1" 2>/dev/null; then
    kill -9 "$1" 2>/dev/null; wait "$1" 2>/dev/null; status=running
  else
    wait "$1"; status=$?
  fi
}

# wait_file FILE LIMIT: true when FILE is not empty within LIMIT seconds.
wait_file() {
  waited=0
  while [ ! -s "$1" ] && [ "$waited" -lt $(($2 * 10)) ]; do sleep 0.1; waited=$((waited + 1)); done
  [ -s "$1" ]
}

# wait_event NAME EVENT LIMIT: true when NAME's output holds EVENT in time.
wait_event() {
  waited=0
  while [ "$waited" -lt $(($3 * 10)) ]; do
    grep -q "\"event\":\"$2\"" "$dir/$1.out" 2>/dev/null && return 0
    sleep 0.1; waited=$((waited + 1))
  done
  return 1
}

# show NAME: make NAME's output what a failing check prints.
show() { cp "$dir/$1.out" "$dir/out"; cp "$dir/$1.err" "$dir/err"; }

only_json() { [ -s "$1" ] && no grep -qv '^{".*}$' "$1"; }
last_has()  { tail -1 "$1" | grep -q "$2"; }
no_prompt() { no grep -Eq '^[0-9]+\] |^ldb> |^\* $|not at the foreground' "$1"; }

### 1. Start, answer, refuse a second process, stop on SIGINT.
new_case
serve a KONBINI_SPINE_STORE_DATABASE_POOL_SIZE=1 KONBINI_SPINE_STORE_TEST_HOLD_CONNECTION_MS=4000
check "serve: ready within 30 seconds" wait_code /health/ready 200 30
get /health
check "serve: GET /health is 200" [ "$code" = 200 ]
check "serve: GET /health says live" grep -q '^{"status":"live"}$' "$dir/reply"
check "serve: GET /health is not cached" grep -qi '^cache-control: no-store$' "$dir/reply"
check "serve: the connection is not kept" grep -qi '^connection: close$' "$dir/reply"
get /health/ready
check "serve: GET /health/ready says ready" grep -q '^{"status":"ready"}$' "$dir/reply"
get /api/spine-echo/ping
check "serve: the echo's route answers" [ "$code" = 200 ]
check "serve: the echo's route says pong" grep -q '^pong$' "$dir/reply"
get /api/spine-echo/nothing
check "serve: an unknown route is 404" [ "$code" = 404 ]
get /openapi.json
check "serve: no /openapi.json in this phase" [ "$code" = 404 ]

# ADR 0007 AC 48: the request pool saturated by a request.
get_to "$dir/held-connection" /api/spine-store/hold-connection 20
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
get_to "$dir/held" /api/spine-echo/hold 30
get_to "$dir/held-connection" /api/spine-store/hold-connection 30
# Both are admitted when the gate of two is full: a third request is refused.
check "drain: both requests are in flight" wait_held 20 \
  "$dir/held" /api/spine-echo/hold "$dir/held-connection" /api/spine-store/hold-connection
kill -TERM "$pid"
check "drain: GET /health/ready is 503" wait_code /health/ready 503 3
check "drain: the shutdown began" wait_event a shutdown_started 3
get /health 3
check "drain: GET /health is 200" [ "$code" = 200 ]
get /api/spine-echo/ping 3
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
get_to "$dir/held" /api/spine-echo/hold 30
check "past the grace: the request is in flight" wait_held 20 "$dir/held" /api/spine-echo/hold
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
get_to "$dir/exhaust" /api/spine-echo/exhaust 30
wait_exit "$pid" 60
show a
check "storage: the process ends by itself" [ "$status" != running ]
check "storage: the exit status is nonzero" [ "$status" != 0 ]
check "storage: it is named" grep -qi 'control stack exhausted' "$dir/a.err"
check "storage: no debugger prompt" no_prompt "$dir/a.err"
check "storage: standard output holds only events" only_json "$dir/a.out"

printf 'serve-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
