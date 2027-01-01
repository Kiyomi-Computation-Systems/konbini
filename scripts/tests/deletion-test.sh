#!/bin/sh
# The deletion of an account by the built `full` executable, over the end of its process (Phase 3 plan, WP34
# to WP38; ADR 0012, "Execution protocol", "Leases, retries, and blocking" and "Tombstone authority and
# reconciliation"; DEL-02, DEL-07 to DEL-09, KAC-08, KAC-09, KAC-11, REC-01, REC-03, REC-05).
# `make check-full` runs it after full-test.sh, inside the container:
#
#   deletion-test.sh build/konbini-full
#
# The executable runs alone in an empty directory, as in full-test.sh. The fixture archives is the one
# participant. A purge is in progress for as long as another process holds the write lock of its database.
#
# What no test here waits for: a lease ends 60 seconds after its claim at the soonest (ADR 0012). Where a
# killed process left one, age-lease.lisp sets its end to a moment that is over, while no process runs.
PORT_BASE=18000
. "$(dirname -- "$0")/serve-lib.sh"

if [ ! -x "$exe" ]; then
  echo "deletion-test: no executable at $exe (make build PROFILE=full)" >&2
  exit 1
fi
cp "$exe" "$tmp/konbini"
exe=$tmp/konbini
mkdir "$tmp/empty"

### The helpers of full-test.sh that this needs.
secrets=$tmp/secrets
mkdir "$secrets"
secret_patterns() {
  patterns=$1
  shift
  (umask 077 && printf '%s\n' "$@" >"$patterns")
}
random_hex() { od -An -N"$1" -tx1 /dev/urandom | tr -d ' \n'; }
password=pw-canary-$(random_hex 12)
printf '%s' "$(random_hex 32)" >"$secrets/session-key"
printf '%s' "$(random_hex 32)" >"$secrets/token-key"
printf 'blocklisted-canary\n' >"$secrets/blocklist"
printf '%s\n' "$password" >"$secrets/password"
# The person who is deleted: each text is in no other word of a database or a log.
login=rencanaryq
display='Ren Canaryq'
title=canaryq-item
secret_patterns "$tmp/person" "$login" "$display" "$title" "$password"

full_case() {
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir"
  koseki=$dir/koseki.db
  akaibu=$dir/akaibu.db
  port=$((base + case))
}
# settings: more variables for one case, with no space in a value, or nothing.
settings=
in_empty() {
  cd "$tmp/empty" || exit 99
  # shellcheck disable=SC2086 # a word for each variable
  exec env -i "LD_LIBRARY_PATH=${LD_LIBRARY_PATH:-}" \
    KONBINI_APPLICATION_PUBLIC_ORIGIN="$KONBINI_APPLICATION_PUBLIC_ORIGIN" \
    KONBINI_APPLICATION_LISTENER_PORT="$port" \
    KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true \
    KONBINI_KOSEKI_DATABASE_PATH="$koseki" KONBINI_FAKE_AKAIBU_DATABASE_PATH="$akaibu" \
    KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF="file:$secrets/session-key" \
    KONBINI_KOSEKI_SESSION_VERIFIER_KEY_LABEL=s1 \
    KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF="file:$secrets/token-key" \
    KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL=t1 \
    KONBINI_KOSEKI_PASSWORD_BLOCKLIST_REF="file:$secrets/blocklist" \
    KONBINI_KOSEKI_DELETION_RETRY_BASE_SECONDS=1 \
    $settings "$exe" "$@"
}
run() {
  name=$1; shift
  (in_empty "$@") </dev/null >"$dir/$name.out" 2>"$dir/$name.err"
  status=$?
  show "$name"
}
# launch NAME: `serve` in the background, whatever becomes of it. serve NAME: the same, and it gets ready.
launch() {
  name=$1
  (in_empty serve) <"$tmp/stdin" >"$dir/$name.out" 2>"$dir/$name.err" &
  pid=$!
  pids="$pids $pid"
  server=$pid
  server_port=$port
  cp /dev/null "$dir/out"; cp /dev/null "$dir/err"
}
serve() {
  launch "$1"
  check "$case, $1: ready" wait_code /health/ready 200 30
}
stop() {
  kill -TERM "$pid"
  wait_exit "$pid" 30
  show "$1"
  check "$case, $1: SIGTERM ends with status 0 (was $status)" [ "$status" = 0 ]
  check "$case, $1: only events on standard output" only_json "$dir/$1.out"
}
request() {
  method=$1; path=$2; body=$3; shift 3
  { printf '%s %s HTTP/1.1\r\nHost: h\r\n' "$method" "$path"
    for header in "$@"; do printf '%s\r\n' "$header"; done
    [ -z "$body" ] ||
      printf 'Content-Type: application/json\r\nContent-Length: %s\r\n' "${#body}"
    printf '\r\n%s' "$body"; } >"$dir/ask"
  get "@$dir/ask"
}
send() {
  expected=$1; method=$2; path=$3; body=$4; shift 4
  request "$method" "$path" "$body" "$@"
  check "$case: $method $path is $expected (was $code)" [ "$code" = "$expected" ]
}
member() { sed -n "s/.*\"$1\":\"\\([^\"]*\\)\".*/\\1/p" "$dir/reply" | head -1; }
origin="Origin: $KONBINI_APPLICATION_PUBLIC_ORIGIN"
# sign_in NAME CODE: a 201 sets $cookie and $csrf, two header lines.
sign_in() {
  send "$2" POST /api/v1/accounts/sessions "{\"login_name\":\"$1\",\"password\":\"$password\"}"
  [ "$code" = 201 ] || return 0
  cookie="Cookie: __Host-konbini_session=$(sed -n 's/^[Ss]et-[Cc]ookie: __Host-konbini_session=\([^;]*\);.*/\1/p' "$dir/reply")"
  csrf="X-CSRF-Token: $(member csrf_token)"
}
copy_database() {
  for suffix in '' -wal; do
    [ -e "$1$suffix" ] && cp "$1$suffix" "$2$suffix"
  done
  return 0
}

# put_back COPY DATABASE: the database is that of COPY, while no process runs.
put_back() {
  rm -f "$2" "$2-wal" "$2-shm"
  copy_database "$1" "$2"
}

### What a deletion leaves.
# tool FILE PROGRAM ARGUMENT...: a program of the process tests; its output in FILE.
tool() {
  output=$1; program=$2; shift 2
  (cd "$root" && "$sealed" --non-interactive --load "apps/konbini/tests/process/$program.lisp" \
     --end-toplevel-options "$@") </dev/null >"$output" 2>"$dir/tool.err"
}
# counted TABLE DATABASE: the number of the rows of TABLE.
counted() {
  tool "$dir/rows" count-rows "$2"
  sed -n "s/^count $1 //p" "$dir/rows"
}
# row [age]: $row is "STATE ATTEMPTS RECOVERIES" of the one operation, its lease aged first.
row() {
  tool "$dir/row" age-lease "$koseki" "$@"
  row=$(sed -n "s/^deletion //p" "$dir/row")
}
# nothing_of_ren: no value of a row of the two databases is of the person, and no octet of a log beside one.
# The octets of the main files are not searched: a deleted text can rarely stand in their unused space, which
# no SQL reaches (about 1 in 1,200 deletions; failure ledger FL-APP-26). The log is emptied after a deletion,
# and gone with the last connection.
nothing_of_ren() {
  for database in "$koseki" "$akaibu"; do
    name=$(basename "$database")
    check "$case: the rows of $name are read" tool "$dir/dump" dump-rows "$database"
    check "$case: $name has rows to search" [ -s "$dir/dump" ]
    check "$case: $name holds no name, password or item of the person" \
      no grep -q -a -i -F -f "$tmp/person" "$dir/dump"
    [ ! -e "$database-wal" ] ||
      check "$case: the log of $name holds nothing of the person" \
        no grep -q -a -i -F -f "$tmp/person" "$database-wal"
  done
}
# finished NAME [TIMES]: what is true once the server NAME, stopped now, has completed the deletion, which
# was completed once in this case, or TIMES times.
finished() {
  check "$case, $1: ${2:-1} deletion_completed event" \
    [ "$(cat "$dir"/*.out | grep -c '"event":"deletion_completed"')" = "${2:-1}" ]
  check "$case: one tombstone" [ "$(counted tombstones "$koseki")" = 1 ]
  check "$case: one account is left" [ "$(counted accounts "$koseki")" = 1 ]
  check "$case: no item is left" [ "$(counted items "$akaibu")" = 0 ]
  check "$case: one receipt" [ "$(counted deletion_receipts "$akaibu")" = 1 ]
  nothing_of_ren
  check "$case: no output holds a text of the person" \
    no grep -q -i -F -f "$tmp/person" "$dir"/*.out "$dir"/*.err
  run audit audit
  check "$case: the audit finds nothing (was $status)" [ "$status" = 0 ]
  check "$case: and no warning" no grep -q '"event":"invariant_' "$dir/audit.out"
}
# operation STATE LIMIT: true when the operation $operation is in STATE within LIMIT seconds, as ada reads it.
operation() {
  deadline=$(($(date +%s) + $2))
  while :; do
    request GET "/api/v1/admin/accounts/deletion-operations/$operation" '' "$ada_cookie"
    [ "$(member state)" = "$1" ] && return 0
    [ "$(date +%s)" -gt "$deadline" ] && return 1
    sleep 0.1
  done
}
# hold, release: the write lock of the archives, from another process.
hold() {
  mkfifo "$dir/held-open-$1"
  (cd "$root" && exec "$sealed" --non-interactive --load apps/konbini/tests/process/hold-database.lisp \
     --end-toplevel-options "$akaibu") <"$dir/held-open-$1" >"$dir/held-$1" 2>"$dir/held.err" &
  keeper=$!
  pids="$pids $keeper"
  exec 7>"$dir/held-open-$1"
  check "$case: the archives are held" wait_file "$dir/held-$1" 30
}
release() { exec 7>&-; wait "$keeper"; }

# refused_like_any_other: the person's sign-in and that of a name that never was get one answer.
refused_like_any_other() {
  sign_in "$login" 401
  sed -n '/^$/,$p' "$dir/reply" | sed 's/"request_id":"[^"]*"//; s/"instance":"[^"]*"//' >"$dir/deleted"
  sign_in nobodyatall 401
  sed -n '/^$/,$p' "$dir/reply" | sed 's/"request_id":"[^"]*"//; s/"instance":"[^"]*"//' >"$dir/unknown"
  check "$case: the sign-in of the deleted account fails like any other" cmp -s "$dir/deleted" "$dir/unknown"
}

### 1. The seed: ada, the administrator, and the person, who signed in and has an item.
full_case
run migrate-koseki migrate koseki
check "seed: koseki migrates" [ "$status" = 0 ]
run migrate-akaibu migrate fake-akaibu
check "seed: the archives migrate" [ "$status" = 0 ]
run admin create-admin --login-name ada --password-ref "file:$secrets/password"
check "seed: create-admin exits 0 (was $status)" [ "$status" = 0 ]
# Koseki as it was before the person had an account
copy_database "$koseki" "$dir/before.db"
serve a
sign_in ada 201
ada_cookie=$cookie
ada_csrf=$csrf
# case 7 signs ada in to another database
seed_cookie=$cookie
seed_csrf=$csrf
send 201 POST /api/v1/admin/accounts/subjects \
  "{\"login_name\":\"$login\",\"display_name\":\"$display\",\"permissions\":[]}" \
  "$ada_cookie" "$ada_csrf" "$origin"
person=$(member id)
send 201 POST "/api/v1/admin/accounts/subjects/$person/password-setups" '' \
  "$ada_cookie" "$ada_csrf" "$origin"
send 204 POST /api/v1/accounts/password-setups/redemption \
  "{\"token\":\"$(member token)\",\"new_password\":\"$password\"}"
sign_in "$login" 201
ren_cookie=$cookie
ren_csrf=$csrf
send 201 POST /api/v1/archives/items "{\"title\":\"$title\"}" "$ren_cookie" "$ren_csrf" "$origin"
stop a
for database in "$koseki" "$akaibu"; do
  # or the searches after a deletion would show nothing
  tool "$dir/dump" dump-rows "$database"
  check "seed: the search finds the person in the rows of $(basename "$database")" \
    grep -q -a -i -F -f "$tmp/person" "$dir/dump"
done
check "seed: there is one item" [ "$(counted items "$akaibu")" = 1 ]
template=$dir
seeded_case() {
  full_case
  copy_database "$template/koseki.db" "$koseki"
  copy_database "$template/akaibu.db" "$akaibu"
}
# ren_asks: the person asks for the deletion of the account; $operation is its identifier.
ren_asks() {
  send 202 POST /api/v1/accounts/me/deletion "{\"current_password\":\"$password\"}" \
    "$ren_cookie" "$ren_csrf" "$origin"
  operation=$(member operation_id)
  check "$case: the operation is named" [ -n "$operation" ]
}

### 2. An owner's deletion, from the request to the tombstone, in one process.
seeded_case
serve a
ren_asks
send 401 GET /api/v1/accounts/me '' "$ren_cookie"
check "$case: the deletion is completed" operation completed 30
refused_like_any_other
stop a
finished a

### 3. SIGTERM while the deletion is pending: its purge waits for the archives. The stopped process leaves no
### lease, so the next one goes on without waiting for its end. The held purge mostly fails before the worker
### sees the stop, so this does not show that a drain gives a lease back: deletion-worker-tests.lisp does.
seeded_case
serve a
hold 1
ren_asks
check "$case: the worker has it" operation leased 10
stop a
row
check "$case: the deletion is not completed and not leased (was $row)" \
  [ "${row%% *}" = retry ]
check "$case: the account is still there" [ "$(counted accounts "$koseki")" = 2 ]
release
serve b
check "$case: the next process completes the deletion" operation completed 30
refused_like_any_other
stop b
check "$case: no lease was recovered" no grep -q '"event":"deletion_recovered"' "$dir/b.out"
finished b

### 4. kill -9 in the purge. The operation stays leased by a process that is gone, and the next one goes on
### when that lease has ended. WATCHED: an executable that recovers no lease.
seeded_case
tries=0
row=
while [ "${row%% *}" != leased ] && [ "$tries" -lt 5 ]; do
  tries=$((tries + 1))
  # The first time the request needs the archives free until the server is up. Later the deletion is already
  # waiting, and a server that found them free could complete it: they are held before it starts.
  if [ "$tries" = 1 ]; then
    serve "a$tries"
    hold "a$tries"
    ren_asks
  else
    hold "a$tries"
    serve "a$tries"
  fi
  operation leased 30
  kill -9 "$pid"
  wait "$pid" 2>/dev/null
  # a purge that gave up on the held archives before the kill is a failure and no lease: once more
  row
  release
done
check "$case: the killed process left its lease (was $row)" [ "${row%% *}" = leased ]
check "$case: the purge was undone" [ "$(counted items "$akaibu")" = 1 ]
serve b
operation leased 1
check "$case: nothing is done before the lease has ended" [ "$(member state)" = leased ]
stop b
row age
serve c
check "$case: the next process completes the deletion" operation completed 30
check "$case: it recovered the lease once" \
  [ "$(grep -c '"event":"deletion_recovered"' "$dir/c.out")" = 1 ]
refused_like_any_other
stop c
finished c

# deleted NAME: a whole deletion in the process NAME.
deleted() {
  serve "$1"
  ren_asks
  check "$case: the deletion is completed" operation completed 30
  stop "$1"
}

# repaired NAME ACTION OPERATION: the start NAME logged one repair, that one, and one line of the numbers.
repaired() {
  check "$case, $1: one repair is logged, $2, with its operation" \
    [ "$(grep '"event":"deletion_repaired"' "$dir/$1.out" |
           grep -c "\"action\":\"$2\",\"operation_id\":\"$3\"")" = 1 ]
  check "$case, $1: and no other" [ "$(grep -c '"event":"deletion_repaired"' "$dir/$1.out")" = 1 ]
  check "$case, $1: and the numbers once" [ "$(grep -c '"event":"deletions_reconciled"' "$dir/$1.out")" = 1 ]
}

### 5. The archives are put back from before the deletion: the next start purges the person there again, and
### the process is ready only then (REC-03; ADR 0005, restore case 1).
seeded_case
deleted a
tool "$dir/koseki-before" dump-rows "$koseki"
check "$case: Koseki names the person by identifier" grep -q -a -F "$person" "$dir/koseki-before"
put_back "$template/akaibu.db" "$akaibu"
check "$case: the item came back" [ "$(counted items "$akaibu")" = 1 ]
serve b
check "$case: the item is gone when the process is ready" [ "$(counted items "$akaibu")" = 0 ]
stop b
tool "$dir/koseki-after" dump-rows "$koseki"
check "$case: the tombstone and every other row of Koseki are as they were" \
  cmp -s "$dir/koseki-before" "$dir/koseki-after"
repaired b purged "$operation"
check "$case: the start before had nothing to repair" no grep -q '"event":"deletion_repaired"' "$dir/a.out"
finished b

### 6. Koseki is put back from before the deletion: the receipt proves that the person was deleted, and the
### next start deletes the account again (KAC-11, REC-01; ADR 0005, restore case 2).
seeded_case
deleted a
first_operation=$operation
put_back "$template/koseki.db" "$koseki"
check "$case: the account came back" [ "$(counted accounts "$koseki")" = 2 ]
check "$case: and no tombstone is there" [ "$(counted tombstones "$koseki")" = 0 ]
serve b
send 401 GET /api/v1/accounts/me '' "$ren_cookie"
refused_like_any_other
send 200 GET /api/v1/admin/accounts/deletion-operations '' "$ada_cookie"
# the first "id" of the reply: MEMBER finds the last, which is a participant's
operation=$(grep -o '"id":"[^"]*"' "$dir/reply" | head -1 | cut -d '"' -f 4)
check "$case: there is a deletion, and it is a new one" \
  [ -n "$operation" -a "$operation" != "$first_operation" ]
check "$case: it is completed" operation completed 30
stop b
repaired b readmitted "$first_operation"
finished b 2

### 7. Koseki is put back from before the person's account, so nobody knows whose item that is. A start counts
### it and leaves it. The command purges it with --confirm alone, and never beside a server (REC-05; ADR 0012,
### "Limits after restoring Koseki"; ADR 0005, "Operator command lock").
# digests: of every file of the two databases.
digests() { (cd "$dir" && sha256sum koseki.db* akaibu.db*); }
# subjects EVENT FILE: the field "subjects" of the one line EVENT.
subjects() { sed -n "s/.*\"event\":\"$1\".*\"subjects\":\([0-9]*\).*/\1/p" "$dir/$2"; }
full_case
copy_database "$template/before.db" "$koseki"
copy_database "$template/akaibu.db" "$akaibu"
serve a
sign_in ada 201
ada_cookie=$cookie
ada_csrf=$csrf
send 201 POST /api/v1/archives/items '{"title":"kept-item"}' "$ada_cookie" "$ada_csrf" "$origin"
for confirm in '' --confirm; do
  # shellcheck disable=SC2086 # no word when it is empty
  run "beside$confirm" purge-unknown-subjects $confirm
  check "$case: refused beside a server${confirm:+ with $confirm} (was $status)" [ "$status" = 1 ]
  check "$case: for the lock of Koseki" \
    grep -q '"event":"command_failed".*"reason":"operator_lock_held".*"service":"koseki"' \
      "$dir/beside$confirm.out"
done
stop a
check "$case: the start counted the unknown person" \
  [ "$(grep -c '"event":"unknown_subject_data"' "$dir/a.out")" = 1 ]
# before any other program opens a database: the last to close one removes its empty log
digests >"$dir/digests-before"
run planned purge-unknown-subjects
digests >"$dir/digests"
check "$case: without --confirm the command exits 0 (was $status)" [ "$status" = 0 ]
check "$case: it counts one person" [ "$(subjects purge_planned planned.out)" = 1 ]
check "$case: and changes no file" cmp -s "$dir/digests-before" "$dir/digests"
check "$case: both items are there" [ "$(counted items "$akaibu")" = 2 ]
run purged purge-unknown-subjects --confirm
check "$case: with --confirm the command exits 0 (was $status)" [ "$status" = 0 ]
check "$case: it purged one person" [ "$(subjects purge_completed purged.out)" = 1 ]
check "$case: one item is left" [ "$(counted items "$akaibu")" = 1 ]
check "$case: one receipt" [ "$(counted deletion_receipts "$akaibu")" = 1 ]
check "$case: one tombstone" [ "$(counted tombstones "$koseki")" = 1 ]
check "$case: ada's account is left" [ "$(counted accounts "$koseki")" = 1 ]
check "$case: no line names the person" no grep -q -F "$person" "$dir/planned.out" "$dir/purged.out"
nothing_of_ren
serve b
send 200 GET /api/v1/archives/items '' "$ada_cookie"
check "$case: ada still has the item" grep -q '"title":"kept-item"' "$dir/reply"
stop b
check "$case: this start counts nobody" no grep -q '"event":"unknown_subject_data"' "$dir/b.out"

### 8. The same command after kill -9, and beside a server that has the archives alone. Without --confirm it
### reads the log that the killed server left and leaves both files as they are (ADR 0005, "Operator command
### lock"). WATCHED: an executable whose command opens the participants' databases as a worker does.
full_case
copy_database "$template/before.db" "$koseki"
copy_database "$template/akaibu.db" "$akaibu"
serve a
sign_in ada 201
send 201 POST /api/v1/archives/items '{"title":"logged-item"}' "$cookie" "$csrf" "$origin"
kill -9 "$pid"
wait "$pid" 2>/dev/null
check "$case: the killed server left a log beside the archives" [ -s "$akaibu-wal" ]
left() { (cd "$dir" && sha256sum koseki.db akaibu.db akaibu.db-wal); }
left >"$dir/left-before"
run planned purge-unknown-subjects
left >"$dir/left"
check "$case: without --confirm the command exits 0 (was $status)" [ "$status" = 0 ]
check "$case: it counts one person" [ "$(subjects purge_planned planned.out)" = 1 ]
check "$case: and changes no database file, and not the log" cmp -s "$dir/left-before" "$dir/left"
accounts=$koseki
koseki=$dir/other.db
copy_database "$template/before.db" "$koseki"
serve b
koseki=$accounts
for confirm in '' --confirm; do
  # shellcheck disable=SC2086 # no word when it is empty
  run "beside$confirm" purge-unknown-subjects $confirm
  check "$case: refused beside a server of the archives${confirm:+ with $confirm} (was $status)" \
    [ "$status" = 1 ]
  check "$case: for the lock of the archives" \
    grep -q '"event":"command_failed".*"reason":"operator_lock_held".*"service":"fake-akaibu"' \
      "$dir/beside$confirm.out"
done
stop b
check "$case: nothing is purged" [ "$(counted items "$akaibu")" = 2 ]

### 9. A start that the reconciliation itself refuses (ADR 0012, "Tombstone authority and reconciliation";
### ADR 0007, "Deletion reconciliation at startup"; MD-LIF-129): a receipt of the archives that is none, as
### damage leaves one. The one line names the service to mend and why, and nothing of the row; no account is
### touched; and once the row is gone the next start runs. WATCHED: an executable that leaves such a receipt
### out instead.
seeded_case
leave_log "$akaibu" "INSERT INTO deletion_receipts VALUES ('no-subject-at-all', 'no-operation-at-all')"
launch a
wait_code /health 200 30 2>/dev/null
answered=$?
wait_exit "$pid" 30
show a
check "$case: the start fails with status 1 (was $status)" [ "$status" = 1 ]
check "$case: one line refuses it" [ "$(grep -c '"event":"startup_refused"' "$dir/a.out")" = 1 ]
check "$case: the line names the database to mend, and why" \
  grep -q '"event":"startup_refused","component":"fake-akaibu","reason":"deletion_reconciliation_failed",.*"participant":"[a-z-]*","detail":"receipt_invalid"' \
    "$dir/a.out"
check "$case: no line shows the row" no grep -q -e no-subject -e no-operation "$dir/a.out" "$dir/a.err"
check "$case: only events on standard output" only_json "$dir/a.out"
check "$case: nothing on standard error" no test -s "$dir/a.err"
check "$case: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "$case: and was never answered" [ "$answered" != 0 ]
get /health 3
check "$case: nothing listens afterwards (was $code)" [ "$code" = refused ]
check "$case: both accounts are there" [ "$(counted accounts "$koseki")" = 2 ]
check "$case: and no tombstone" [ "$(counted tombstones "$koseki")" = 0 ]
leave_log "$akaibu" "DELETE FROM deletion_receipts WHERE subject = 'no-subject-at-all'"
serve b
send 200 GET /api/v1/accounts/me '' "$ren_cookie"
stop b

### 10. "a request of a purged subject over the rate limit gets 401" (ADR 0003, EV 36, the second half): the
### person asks until the limit refuses, and is deleted by ada. WATCHED: an executable that takes the slot
### before it authenticates.
#
# A 401 after the window of the limit says nothing, since that executable answers it then too. The person
# cannot be brought over the limit again once deleted, so the whole case is run again unless every 401 was
# certainly answered inside the window: fewer seconds than its Retry-After less two after the 429 was asked.
now_s() { sed 's/[. ].*//' /proc/uptime; }
# past_the_limit: the person's requests until one is refused, and one more: $retry_after is its Retry-After
# and $asked_at a second before it. The flood ends after 240 seconds, or 6000 requests.
past_the_limit() {
  flood_at=$(now_s)
  if ! tool "$dir/answers" http-repeat "$port" "$dir/again" 6000 429 240; then
    printf 'deletion-test: the limit was never reached: %s requests sent in %s seconds\n' \
      "$(awk '$1 == "count" { sent += $3 } END { print sent + 0 }' "$dir/answers")" \
      "$(($(now_s) - flood_at))" >&2
    return 1
  fi
  asked_at=$(now_s)
  tool "$dir/answers" http-repeat "$port" "$dir/again" 1 429 || return 1
  retry_after=$(tr -d '\r' <"$dir/answers" | sed -n 's/^[Rr]etry-[Aa]fter: \([0-9]*\)$/\1/p')
  [ -n "$retry_after" ]
}
judged=
attempts=0
while [ "$judged" != yes ] && [ "$attempts" -lt 3 ]; do
  attempts=$((attempts + 1))
  seeded_case
  settings=KONBINI_APPLICATION_RATE_LIMIT_REQUESTS_PER_MINUTE=60
  serve a
  settings=
  printf '%s\r\n' 'GET /api/v1/accounts/me HTTP/1.1' 'Host: h' "$ren_cookie" '' >"$dir/again"
  limit_reached=
  past_the_limit && limit_reached=yes
  check "$case: the person's requests pass the limit" [ "$limit_reached" = yes ]
  [ "$limit_reached" = yes ] || { stop a; break; }
  send 202 POST "/api/v1/admin/accounts/subjects/$person/deletion" '' "$seed_cookie" "$seed_csrf" "$origin"
  request GET /api/v1/accounts/me '' "$ren_cookie"
  at_once=$code
  check "$case: the deletion is completed" wait_event a deletion_completed 30
  request GET /api/v1/accounts/me '' "$ren_cookie"
  afterwards=$code
  request GET /api/v1/archives/items '' "$ren_cookie"
  of_the_archives=$code
  [ $(($(now_s) - asked_at)) -lt $((retry_after - 2)) ] && judged=yes
  stop a
  finished a
done
check "$case: the three requests were answered inside the window of the limit" [ "$judged" = yes ]
check "$case: over the limit the deleted person gets 401 (was ${at_once:-}, ${afterwards:-}, ${of_the_archives:-})" \
  [ "${at_once:-}" = 401 -a "${afterwards:-}" = 401 -a "${of_the_archives:-}" = 401 ]

### 11. SIGTERM in a purge that outlasts the grace of the shutdown (ADR 0007 AC 20; ADR 0012 AC 24). The process
### ends by itself before the purge can, says that the shutdown was not complete, and leaves the lease to the
### next one. The grace is a second, and a purge waits for the held archives for five. A purge that has written
### and not committed is in exit-start-tests.lisp. WATCHED: an executable that exits with 0 after such a stop.
seeded_case
# her session of the seed: case 7 signed her in to another database
ada_cookie=$seed_cookie
settings='KONBINI_APPLICATION_SHUTDOWN_GRACE_MS=1000 KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS=0'
tries=0
row=
while [ "${row%% *}" != leased ] && [ "$tries" -lt 5 ]; do
  tries=$((tries + 1))
  # as in case 4
  if [ "$tries" = 1 ]; then
    serve "a$tries"
    hold "a$tries"
    ren_asks
  else
    hold "a$tries"
    serve "a$tries"
  fi
  check "$case, a$tries: the worker has it" operation leased 30
  kill -TERM "$pid"
  wait_exit "$pid" 30
  show "a$tries"
  # a purge that gave up on the held archives before the grace ran out is a failure and no lease: once more
  row
  release
done
settings=
check "$case: the stopped process left its lease (was $row)" [ "${row%% *}" = leased ]
check "$case: it ended with status 1 (was $status)" [ "$status" = 1 ]
check "$case: the report is incomplete" last_has "$dir/a$tries.out" '"complete":false'
check "$case: for the deadline" last_has "$dir/a$tries.out" 'application:shutdown_deadline_exceeded'
check "$case: it names the purge" last_has "$dir/a$tries.out" '"unreleased":"[^"]*fake-akaibu:[^",]*deletion-opening'
check "$case: only events on standard output" only_json "$dir/a$tries.out"
check "$case: no debugger prompt" no_prompt "$dir/a$tries.err"
check "$case: the purge was not committed" [ "$(counted items "$akaibu")" = 1 ]
check "$case: and left no receipt" [ "$(counted deletion_receipts "$akaibu")" = 0 ]
row age
serve b
check "$case: the next process completes the deletion" operation completed 30
check "$case: it recovered the lease once" \
  [ "$(grep -c '"event":"deletion_recovered"' "$dir/b.out")" = 1 ]
refused_like_any_other
stop b
finished b

printf 'deletion-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
