#!/bin/sh
# The operator commands of the built executable (Phase 1 plan, WP11b: ADR 0005
# AC 5, 7, 8 and 16): migrate, verify-db, backup and restore, beside a running
# `serve`, against each other, and under a signal. `make check-operator` runs
# this, inside the container, after it built the executable.
#
#   operator-test.sh EXECUTABLE
PORT_BASE=24000
. "$(dirname -- "$0")/serve-lib.sh"

fill=apps/konbini/tests/process/fill-notes.lisp
# The standard output of every command run here: each must hold only events.
outs=$tmp/outs
: >"$outs"

# fresh_case: like new_case, but the database does not exist yet.
fresh_case() {
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir"
  db=$dir/app.db
  port=$((base + case))
}

# run NAME ARGUMENT...: the executable with the case's database, in the
# foreground; its output is $dir/NAME.out and $dir/NAME.err, $status its exit
# status, $seconds the time it took, and a failing check prints it.
run() {
  name=$1; shift
  started=$(date +%s)
  env KONBINI_SPINE_STORE_DATABASE_PATH="$db" "$exe" "$@" \
    </dev/null >"$dir/$name.out" 2>"$dir/$name.err"
  status=$?
  seconds=$(($(date +%s) - started))
  show "$name"
  printf '%s\n' "$dir/$name.out" >>"$outs"
}

# run_usage NAME ARGUMENT...: the same for a command that must be refused as a
# usage error; its standard output is empty, so it is not in the list.
run_usage() {
  name=$1; shift
  env KONBINI_SPINE_STORE_DATABASE_PATH="$db" "$exe" "$@" \
    </dev/null >"$dir/$name.out" 2>"$dir/$name.err"
  status=$?
  show "$name"
}

# start NAME ARGUMENT...: the same in the background; $pid is its process id.
start() {
  name=$1; shift
  env KONBINI_SPINE_STORE_DATABASE_PATH="$db" "$exe" "$@" \
    </dev/null >"$dir/$name.out" 2>"$dir/$name.err" &
  pid=$!
  pids="$pids $pid"
  printf '%s\n' "$dir/$name.out" >>"$outs"
}

has()      { grep -q -F "$2" "$dir/$1.out"; }
lines_of() { [ "$(wc -l <"$dir/$1.out")" = "$2" ]; }
quiet()    { [ ! -s "$dir/$1.err" ]; }
exists()   { [ -e "$1" ]; }
size_is()  { [ "$(wc -c <"$1")" = "$2" ]; }
none_left() { for leftover in "$dir/$1"*; do [ -e "$leftover" ] && return 1; done; return 0; }
either_zero() { [ "$1" = 0 ] || [ "$2" = 0 ]; }
within()   { [ "$seconds" -le "$1" ]; }

# same_but_time A B: the two files are equal once the "time" field is dropped.
same_but_time() {
  [ "$(sed 's/"time":"[^"]*"//' "$1")" = "$(sed 's/"time":"[^"]*"//' "$2")" ]
}

# wait_lock_verdict FILE LIMIT: true when FILE holds a line, held or refused,
# within LIMIT seconds.
wait_lock_verdict() {
  waited=0
  while [ "$waited" -lt $(($2 * 10)) ]; do
    grep -qx -e held -e refused "$1" 2>/dev/null && return 0
    sleep 0.1; waited=$((waited + 1))
  done
  return 1
}

### A. Usage errors: exit 2, nothing on standard output, the help on standard error.
fresh_case
run_usage a migrate
check "usage, no service: exit 2" [ "$status" = 2 ]
check "usage, no service: stdout empty" no test -s "$dir/a.out"
check "usage, no service: help on stderr" grep -q 'Usage: konbini COMMAND' "$dir/a.err"
run_usage b backup spine-store relative.db
check "usage, relative path: exit 2" [ "$status" = 2 ]
check "usage, relative path: stdout empty" no test -s "$dir/b.out"
check "usage, relative path: help on stderr" grep -q 'Usage: konbini COMMAND' "$dir/b.err"
run_usage c restore spine-store /x
check "usage, no --backup: exit 2" [ "$status" = 2 ]
check "usage, no --backup: stdout empty" no test -s "$dir/c.out"
check "usage, no --backup: help on stderr" grep -q 'Usage: konbini COMMAND' "$dir/c.err"
run_usage d verify-db spine-store --confirm
check "usage, stray option: exit 2" [ "$status" = 2 ]
check "usage, stray option: stdout empty" no test -s "$dir/d.out"
check "usage, stray option: help on stderr" grep -q 'Usage: konbini COMMAND' "$dir/d.err"
run_usage e --help
check "help: lists migrate" grep -q 'migrate' "$dir/e.out" "$dir/e.err"
check "help: lists verify-db" grep -q 'verify-db' "$dir/e.out" "$dir/e.err"
check "help: lists backup" grep -q 'backup' "$dir/e.out" "$dir/e.err"
check "help: lists restore" grep -q 'restore' "$dir/e.out" "$dir/e.err"
# The commands of services (ADR 0014) are the profile's, and spine has none.
check "help: lists no command of a service" [ "$(sed -n 's/^  \([a-z][a-z-]*\).*/\1/p' "$dir/e.out" | tr '\n' ' ')" = \
  "serve migrate verify-db backup restore purge-unknown-subjects effective-config " ]
run_usage f add-account --login-name ada --password-ref env:HOME
check "a command of a service the build has not: exit 2" [ "$status" = 2 ]
check "a command of a service the build has not: stdout empty" no test -s "$dir/f.out"
check "a command of a service the build has not: unknown" \
  grep -qx 'konbini: unknown command: add-account' "$dir/f.err"

### B and C. migrate on a fresh database, twice; verify-db.
fresh_case
run a migrate spine-store
check "migrate fresh: exit 0" [ "$status" = 0 ]
check "migrate fresh: one line" lines_of a 1
check "migrate fresh: migration_completed" has a '"event":"migration_completed"'
check "migrate fresh: applied both" has a '"applied":"0001-notes,0002-tags"'
check "migrate fresh: no backup" has a '"backup":false'
check "migrate fresh: nothing on stderr" quiet a
run b migrate spine-store
check "migrate again: exit 0" [ "$status" = 0 ]
check "migrate again: nothing applied" has b '"applied":""'
check "migrate again: nothing on stderr" quiet b
run c verify-db spine-store
check "verify-db: exit 0" [ "$status" = 0 ]
check "verify-db: database_verified" has c '"event":"database_verified"'
check "verify-db: sound" has c '"sound":true'
check "verify-db: current" has c '"history":"current"'
check "verify-db: nothing on stderr" quiet c

### D, E and F. Beside a running serve, then after it.
new_case
serve s
check "serve: ready" wait_code /health/ready 200 30
run a verify-db spine-store
check "beside serve, verify-db: exit 0" [ "$status" = 0 ]
check "beside serve, verify-db: sound" has a '"sound":true'
run b backup spine-store "$dir/b1.db"
check "beside serve, backup: exit 0" [ "$status" = 0 ]
check "beside serve, backup: completed" has b '"event":"backup_completed"'
check "beside serve, backup: fingerprint" has b '"fingerprint":"sha256:'
check "beside serve, backup: the file" exists "$dir/b1.db"
check "beside serve, backup: the manifest" exists "$dir/b1.db.manifest.json"
check "beside serve, backup: no lock of its own" no exists "$dir/b1.db.lock"
check "beside serve, backup: two files and no more" [ "$(ls "$dir" | grep -c '^b1\.db')" = 2 ]
check "database lock file exists" exists "$db.lock"
check "database lock file is empty" size_is "$db.lock" 0
run c migrate spine-store --backup "$dir/m.db"
check "serve holds the lock, migrate: exit 1" [ "$status" = 1 ]
check "serve holds the lock, migrate: reason" has c '"reason":"operator_lock_held"'
check "serve holds the lock, migrate: event" has c '"event":"command_failed"'
check "serve holds the lock, migrate: service" has c '"service":"spine-store"'
check "serve holds the lock, migrate: never waits" within 5
check "serve holds the lock, migrate: no backup file" no exists "$dir/m.db"
run d restore spine-store "$dir/b1.db" --backup "$dir/r.db" --confirm
check "serve holds the lock, restore: exit 1" [ "$status" = 1 ]
check "serve holds the lock, restore: reason" has d '"reason":"operator_lock_held"'
check "serve holds the lock, restore: no backup file" no exists "$dir/r.db"
check "serve is still ready" wait_code /health/ready 200 10
kill -TERM "$pid"
wait_exit "$pid" 30
show s
check "serve stops with SIGTERM: exit 0" [ "$status" = 0 ]
run e restore spine-store "$dir/b1.db" --backup "$dir/r.db" --confirm
check "after serve, restore: exit 0" [ "$status" = 0 ]
check "after serve, restore: restore_completed" has e '"event":"restore_completed"'
check "after serve, restore: previous backup" has e '"previous_backup":true'
check "after serve, restore: the backup file" exists "$dir/r.db"
check "after serve, restore: nothing on stderr" quiet e
run f verify-db spine-store
check "after restore, verify-db: exit 0" [ "$status" = 0 ]
check "after restore, verify-db: sound" has f '"sound":true'
check "lock file still exists" exists "$db.lock"
check "lock file still empty" size_is "$db.lock" 0

### G. restore without --confirm changes nothing.
new_case
run a backup spine-store "$dir/src.db"
check "plan: the source backup" [ "$status" = 0 ]
before=$(sha256sum "$db")
run b restore spine-store "$dir/src.db" --backup "$dir/r.db"
after=$(sha256sum "$db")
check "plan: exit 0" [ "$status" = 0 ]
check "plan: restore_planned" has b '"event":"restore_planned"'
check "plan: not confirmed" has b '"confirmed":false'
check "plan: the database is unchanged" [ "$before" = "$after" ]
check "plan: no backup file" no exists "$dir/r.db"

### H. Upgrade from an earlier build's history (ADR 0005 AC 16).
fresh_case
(cd "$root" && "$sealed" --non-interactive --load "$migrate" --end-toplevel-options "$db" 1) \
  >"$dir/earlier" 2>&1 </dev/null || { cat "$dir/earlier" >&2; echo "operator-test: cannot make the earlier database" >&2; exit 1; }
run a verify-db spine-store
check "upgrade: verify-db exit 0" [ "$status" = 0 ]
check "upgrade: history pending" has a '"history":"pending"'
run b migrate spine-store
check "upgrade, no backup: exit 1" [ "$status" = 1 ]
check "upgrade, no backup: reason" has b '"reason":"backup_required"'
run c verify-db spine-store
check "upgrade, no backup: still pending" has c '"history":"pending"'
run d migrate spine-store --backup "$dir/pre.db"
check "upgrade, backup: exit 0" [ "$status" = 0 ]
check "upgrade, backup: applied the new one" has d '"applied":"0002-tags"'
check "upgrade, backup: says it backed up" has d '"backup":true'
check "upgrade, backup: the file" exists "$dir/pre.db"
check "upgrade, backup: the manifest" exists "$dir/pre.db.manifest.json"
check "upgrade, backup: the manifest holds the earlier history" \
  grep -q -F '"migration_history":["0001-notes"]' "$dir/pre.db.manifest.json"
run e verify-db spine-store
check "upgrade: verify-db says current" has e '"history":"current"'
serve s
check "upgrade: serve is ready" wait_code /health/ready 200 30
kill -TERM "$pid"
wait_exit "$pid" 30
check "upgrade: serve stops with exit 0" [ "$status" = 0 ]

### I. backup to a destination that exists.
new_case
printf 'keep me\n' >"$dir/there.db"
run a backup spine-store "$dir/there.db"
check "existing destination: exit 1" [ "$status" = 1 ]
check "existing destination: reason" has a '"reason":"backup_destination_exists"'
check "existing destination: unchanged" [ "$(cat "$dir/there.db")" = "keep me" ]

### J. Two competing migrates (ADR 0005 AC 5), five times.
round=0
while [ "$round" -lt 5 ]; do
  round=$((round + 1))
  fresh_case
  start m1 migrate spine-store
  first=$pid
  start m2 migrate spine-store
  second=$pid
  wait "$first"; s1=$?
  wait "$second"; s2=$?
  check "race $round: at least one exits 0" either_zero "$s1" "$s2"
  for result in "$s1:m1" "$s2:m2"; do
    code_of=${result%%:*}; which=${result##*:}
    if [ "$code_of" != 0 ]; then
      check "race $round: $which refused with exit 1" [ "$code_of" = 1 ]
      check "race $round: $which says the lock is held" has "$which" '"reason":"operator_lock_held"'
    fi
  done
  run v verify-db spine-store
  check "race $round: current" has v '"history":"current"'
  check "race $round: sound" has v '"sound":true'
done

### J2. A migrate while another process holds the operator lock (ADR 0005 AC 5),
### deterministically: the race above may let both succeed, this cannot.
fresh_case
run before verify-db spine-store
before_status=$status
cp "$dir/before.out" "$dir/before.saved"
# A separate sealed SBCL takes the database's lock, prints "held" and waits for
# a line on its standard input, a fifo. This script holds the fifo open for
# reading and writing on descriptor 3, so neither side waits for the other to
# open it, and the release below cannot block when the child has died.
mkfifo "$dir/lock.in"
exec 3<>"$dir/lock.in"
(cd "$root" && "$sealed" --non-interactive --load libraries/sqlite/tests/lock-child.lisp \
   --end-toplevel-options "$db") <"$dir/lock.in" >"$dir/lock.out" 2>&1 3>&- &
lock_child=$!
pids="$pids $lock_child"
check "lock held: the child reports a verdict" wait_lock_verdict "$dir/lock.out" 60
check "lock held: the child holds the lock" grep -qx held "$dir/lock.out"
run a migrate spine-store
check "lock held: migrate exit 1" [ "$status" = 1 ]
check "lock held: migrate reason" has a '"reason":"operator_lock_held"'
check "lock held: no migration applied" no has a '"event":"migration_completed"'
run after verify-db spine-store
check "lock held: verify-db status unchanged" [ "$status" = "$before_status" ]
check "lock held: verify-db output unchanged" same_but_time "$dir/before.saved" "$dir/after.out"
check "lock held: no migration in the database" no has after '"history":"current"'
# Release: the child reads its line and exits.
echo release >&3
wait_exit "$lock_child" 30
check "lock released: the child exits 0" [ "$status" = 0 ]
exec 3>&-
run b migrate spine-store
check "lock released: migrate exit 0" [ "$status" = 0 ]
check "lock released: migration_completed" has b '"event":"migration_completed"'
run c verify-db spine-store
check "lock released: current" has c '"history":"current"'

### K. A signal during a backup: unwound, reported, nothing left behind.
fresh_case
run a migrate spine-store
count=${FILL_COUNT:-300}
width=${FILL_SIZE:-1000000}
(cd "$root" && "$sealed" --non-interactive --load "$fill" --end-toplevel-options "$db" "$count" "$width") \
  >"$dir/fill" 2>&1 </dev/null || { cat "$dir/fill" >&2; echo "operator-test: cannot fill the database" >&2; exit 1; }
start big backup spine-store "$dir/big.db"
tries=0
while [ ! -e "$dir/big.db" ] && kill -0 "$pid" 2>/dev/null && [ "$tries" -lt 3000 ]; do
  sleep 0.01; tries=$((tries + 1))
done
kill -TERM "$pid" 2>/dev/null
wait_exit "$pid" 60
show big
check "signal: exit 143" [ "$status" = 143 ]
check "signal: command_interrupted" has big '"event":"command_interrupted"'
check "signal: the signal is 15" has big '"signal":15'
check "signal: no backup file" no exists "$dir/big.db"
check "signal: no manifest" no exists "$dir/big.db.manifest.json"
check "signal: nothing named big.db is left" none_left big.db
check "signal: no debugger" no grep -q 'debugger' "$dir/big.err"
check "signal: no backtrace" no grep -q 'Backtrace' "$dir/big.err"

# The same with SIGINT, three times over at once: the first one interrupts,
# and the others must not cut its cleanup short.
start int backup spine-store "$dir/int.db"
tries=0
while [ ! -e "$dir/int.db" ] && kill -0 "$pid" 2>/dev/null && [ "$tries" -lt 3000 ]; do
  sleep 0.01; tries=$((tries + 1))
done
kill -INT "$pid" 2>/dev/null
kill -INT "$pid" 2>/dev/null
kill -INT "$pid" 2>/dev/null
wait_exit "$pid" 60
show int
check "interrupt: exit 130" [ "$status" = 130 ]
check "interrupt: command_interrupted" has int '"event":"command_interrupted"'
check "interrupt: the signal is 2" has int '"signal":2'
check "interrupt: nothing named int.db is left" none_left int.db
check "interrupt: nothing on standard error" quiet int

### K2. A log left beside the database outlives verify-db, and a restore that is
### refused (FL-APP-19): of a sound database, of a damaged one and of an empty file.
new_case
leave_log "$db" "INSERT INTO notes (body) VALUES ('only in the log')"
check "log: there is one" test -s "$db-wal"
before=$(files_of "$db")
run a verify-db spine-store
check "log, sound: verify-db exit 0" [ "$status" = 0 ]
check "log, sound: the files are unchanged" [ "$before" = "$(files_of "$db")" ]
for state in damaged empty; do
  new_case
  run src backup spine-store "$dir/src.db"
  check "log, $state: the source backup" [ "$status" = 0 ]
  leave_log "$db" "INSERT INTO notes (body) VALUES ('only in the log')"
  check "log, $state: there is one" test -s "$db-wal"
  if [ "$state" = damaged ]; then
    damage "$db"
    reason='"reason":"database_unavailable","detail":"not_a_database"'
  else
    : >"$db"
    reason='"reason":"database_setting_rejected","detail":"journal_mode"'
  fi
  before=$(files_of "$db")
  run "v-$state" verify-db spine-store
  check "log, $state: verify-db exit 1" [ "$status" = 1 ]
  check "log, $state: verify-db reason" has "v-$state" "$reason"
  check "log, $state: verify-db leaves the files" [ "$before" = "$(files_of "$db")" ]
  run "r-$state" restore spine-store "$dir/src.db" --backup "$dir/r.db" --confirm
  check "log, $state: restore exit 1" [ "$status" = 1 ]
  check "log, $state: restore reason" has "r-$state" "$reason"
  check "log, $state: restore leaves the files" [ "$before" = "$(files_of "$db")" ]
  check "log, $state: the log is there" test -s "$db-wal"
done

### L. Every command's standard output holds only events.
while read -r file; do
  check "only events: ${file#"$tmp"/}" only_json "$file"
done <"$outs"

printf 'operator-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
