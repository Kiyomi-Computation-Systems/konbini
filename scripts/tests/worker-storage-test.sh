#!/bin/sh
# A storage condition in a worker thread ends the process (ADR 0007, "Workers
# and supervision": a worker boundary handles ERROR only; ADR 0015, "Failing
# safely"). `make check-worker-storage` runs this, inside the container.
#
# Each case starts a child SBCL through the sealed wrapper in production
# mode, with the debugger disabled, on a standard input that stays open, so
# a process that stopped at a prompt would wait and be seen. The same test
# against the built executable is added with the runtime-safety work (WP11a).
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
sealed=${SEALED:-scripts/sbcl-sealed.sh}
probe=apps/konbini/tests/process/worker-probe.lisp
tmp=$(mktemp -d)
holder=
child=
# Whatever ends this script, nothing it started is left running or on disk.
cleanup() {
  [ -n "$child" ] && kill -9 "$child" 2>/dev/null
  [ -n "$holder" ] && kill "$holder" 2>/dev/null
  rm -rf "$tmp"
}
trap cleanup EXIT
trap 'exit 130' INT TERM
pass=0
fail=0

ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; sed 's/^/     /' "$tmp/out" | tail -15 >&2; }
check() { name=$1; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }

# run_probe FAULT WAIT LIMIT: start the probe with standard input on an open
# fifo and wait at most LIMIT seconds. Sets $status to its exit status, or
# to "running" when it had to be stopped.
run_probe() {
  rm -f "$tmp/stdin"; mkfifo "$tmp/stdin"
  sleep 600 >"$tmp/stdin" &
  holder=$!
  # The child's temporary directory is ours: a child that dies leaves its
  # database behind, and the cleanup removes it.
  (cd "$root" && TMPDIR="$tmp" KONBINI_TEST_WORKER_FAULT=$1 KONBINI_TEST_WAIT_SECONDS=$2 \
     exec "$sealed" --production --non-interactive --load "$probe") \
     <"$tmp/stdin" >"$tmp/out" 2>&1 &
  child=$!
  waited=0
  while kill -0 "$child" 2>/dev/null && [ "$waited" -lt $(($3 * 10)) ]; do
    sleep 0.1; waited=$((waited + 1))
  done
  if kill -0 "$child" 2>/dev/null; then
    kill -9 "$child" 2>/dev/null; wait "$child" 2>/dev/null; status=running
  else
    wait "$child"; status=$?
  fi
  kill "$holder" 2>/dev/null; wait "$holder" 2>/dev/null
}

# The control: with no fault the probe starts the application, stops it and
# exits 0, so a nonzero status below comes from the fault.
run_probe none 1 120
check "no fault: the probe exits 0" [ "$status" = 0 ]
check "no fault: the application ran" grep -q '^probe: start running$' "$tmp/out"
check "no fault: the process outlived the wait" grep -q '^probe: alive after the wait$' "$tmp/out"

# An ERROR at the worker's boundary is handled: the process lives.
run_probe error-after-report 1 120
check "an error in the worker: the process outlived the wait" \
  grep -q '^probe: alive after the wait$' "$tmp/out"

# A storage condition is not: the process ends by itself, nonzero.
run_probe storage 20 120
check "a storage condition in the worker: the process ended by itself" [ "$status" != running ]
check "a storage condition in the worker: the exit status is nonzero" \
  [ "$status" != 0 ] 
check "a storage condition in the worker: the process did not outlive it" \
  sh -c '! grep -q "^probe: alive after the wait$" "$1"' sh "$tmp/out"
check "a storage condition in the worker: it is named in the output" \
  grep -qi 'control stack exhausted' "$tmp/out"
check "a storage condition in the worker: it happened in the worker's thread" \
  grep -Eq 'in thread #<SB-THREAD:THREAD (tid=[0-9]+ )?"konbini worker note-keeper generation 1"' "$tmp/out"
check "a storage condition in the worker: no debugger prompt" \
  sh -c '! grep -Eq "^[0-9]+\] |^ldb> |^\* $|not at the foreground" "$1"' sh "$tmp/out"

printf 'worker-storage-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
