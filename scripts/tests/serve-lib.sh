# Helpers of the process tests of the built executable's `serve` command:
# serve-test.sh and runtime-test.sh source this file.
#
#   . scripts/tests/serve-lib.sh      with $1 the executable
#
# Each case has a database and a port of its own. The executable's standard
# input stays open on a fifo, so a process that stopped at a prompt would
# wait and be seen. Requests are made by apps/konbini/tests/process/
# http-request.lisp over a raw socket (decision 15).
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
sealed=${SEALED:-scripts/sbcl-sealed.sh}
exe=${1:?usage: SCRIPT EXECUTABLE}
case $exe in /*) ;; *) exe=$root/$exe ;; esac
client=apps/konbini/tests/process/http-request.lisp
# An earlier build's history, for the upgrade case of operator-test.sh.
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
# Runtime options that go before `serve`, for one case: unquoted on purpose.
exe_args=
# Options of env(1) for one case, such as -u LANG: unquoted on purpose.
env_options=
# Ports of this run: sixteen from a base that differs between runs, below
# the range the kernel gives to outgoing connections (32768 and up).
base=$((${PORT_BASE:-12000} + ($$ % 600) * 16))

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

# new_case: a fresh directory, a database migrated by the executable's own
# `migrate spine-store`, and port in $dir, $db, $port.
new_case() {
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir"
  db=$dir/app.db
  port=$((base + case))
  KONBINI_SPINE_STORE_DATABASE_PATH="$db" "$exe" migrate spine-store \
    >"$dir/migrate" 2>&1 </dev/null || { cat "$dir/migrate" >&2; echo "serve-lib: cannot migrate" >&2; exit 1; }
}

# serve NAME [VARIABLE=VALUE ...]: start the executable in the background
# with the case's database and port and the variables given; its output goes
# to $dir/NAME.out and $dir/NAME.err, and $pid is its process id. No proxy
# stands in front, so plain HTTP is allowed (ADR 0014) unless a VARIABLE says
# otherwise.
serve() {
  name=$1; shift
  env ${env_options:-} KONBINI_SPINE_STORE_DATABASE_PATH="$db" KONBINI_APPLICATION_LISTENER_PORT="$port" \
    KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true "$@" \
    "$exe" ${exe_args:-} serve <"$tmp/stdin" >"$dir/$name.out" 2>"$dir/$name.err" &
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
    get /api/v1/spine-echo/ping 5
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
