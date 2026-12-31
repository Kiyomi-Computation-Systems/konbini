#!/bin/sh
# The process tests of the built `full` executable (Phase 2 plan, WP21; ADR
# 0002, "Standalone checks" and AC 8; ADR 0003, "Initial default mounts" and AC
# 14; ADR 0007 AC 2; CD-06, CD-61). `make check-full` builds the executable,
# writes the profile's document with `make openapi` and runs this file, inside
# the container:
#
#   full-test.sh build/konbini-full
#
# The executable is copied alone to an empty directory and run from there, with
# an environment of its own that holds nothing but the loader's path to the
# native libraries. The repository stays readable by absolute path, so this
# does not show that the executable reads nothing of it: standalone-test.sh
# does, for both profiles.
PORT_BASE=14000
. "$(dirname -- "$0")/serve-lib.sh"

if [ ! -x "$exe" ]; then
  echo "full-test: no executable at $exe (make build PROFILE=full)" >&2
  exit 1
fi
cp "$exe" "$tmp/konbini"
exe=$tmp/konbini
mkdir "$tmp/empty"

# Koseki's secrets, by reference: two random verifier keys, a blocklist and the password of the
# one administrator. Each is written by a builtin, so no command line holds one.
secrets=$tmp/secrets
mkdir "$secrets"
# secret_patterns FILE VALUE...: the values, one a line, into FILE of mode 600, for grep -f: a
# secret is no argument of grep.
secret_patterns() {
  patterns=$1
  shift
  (umask 077 && printf '%s\n' "$@" >"$patterns")
}
# random_hex N: N random octets as hexadecimal text.
random_hex() { od -An -N"$1" -tx1 /dev/urandom | tr -d ' \n'; }
session_key=$(random_hex 32)
token_key=$(random_hex 32)
password=pw-canary-$(random_hex 12)
printf '%s' "$session_key" >"$secrets/session-key"
printf '%s' "$token_key" >"$secrets/token-key"
printf 'blocklisted-canary\n' >"$secrets/blocklist"
printf '%s\n' "$password" >"$secrets/password"
printf '%s\n' "$(random_hex 32)" >"$secrets/other-key"

# full_case: a fresh directory and a port; the two database paths, not yet
# migrated.
full_case() {
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir"
  koseki=$dir/koseki.db
  akaibu=$dir/akaibu.db
  port=$((base + case))
}

# in_empty [VARIABLE=VALUE ...] -- ARGUMENT...: replace this shell with the
# executable, in the empty directory, with the case's two database paths and
# Koseki's references.
in_empty() {
  cd "$tmp/empty" || exit 99
  variables=
  while [ "$1" != -- ]; do variables="$variables $1"; shift; done
  shift
  # unquoted on purpose: no value here holds a space
  exec env -i "LD_LIBRARY_PATH=${LD_LIBRARY_PATH:-}" \
    KONBINI_APPLICATION_PUBLIC_ORIGIN="$KONBINI_APPLICATION_PUBLIC_ORIGIN" \
    KONBINI_KOSEKI_DATABASE_PATH="$koseki" KONBINI_FAKE_AKAIBU_DATABASE_PATH="$akaibu" \
    KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF="file:$secrets/session-key" \
    KONBINI_KOSEKI_SESSION_VERIFIER_KEY_LABEL=s1 \
    KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF="file:$secrets/token-key" \
    KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL=t1 \
    KONBINI_KOSEKI_PASSWORD_BLOCKLIST_REF="file:$secrets/blocklist" \
    $variables "$exe" "$@"
}

# run NAME ARGUMENT...: one command in the foreground; its output is
# $dir/NAME.out and $dir/NAME.err and $status its exit status.
run() {
  name=$1; shift
  (in_empty -- "$@") </dev/null >"$dir/$name.out" 2>"$dir/$name.err"
  status=$?
  show "$name"
}

migrate_both() {
  run migrate-koseki migrate koseki
  [ "$status" = 0 ] || { bad "cannot migrate koseki"; return 1; }
  run migrate-akaibu migrate fake-akaibu
  [ "$status" = 0 ] || { bad "cannot migrate fake-akaibu"; return 1; }
}

# serve NAME [VARIABLE=VALUE ...]: `serve` in the background; $pid its id.
serve() {
  name=$1; shift
  (in_empty KONBINI_APPLICATION_LISTENER_PORT="$port" \
     KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true "$@" -- serve) \
    <"$tmp/stdin" >"$dir/$name.out" 2>"$dir/$name.err" &
  pid=$!
  pids="$pids $pid"
  server=$pid
  server_port=$port
  cp /dev/null "$dir/out"; cp /dev/null "$dir/err"
}

stop() {
  kill -TERM "$pid"
  wait_exit "$pid" 30
  show "$1"
}

# document_of FILE: the body of $dir/reply, a chunked body joined: the document
# holds no line end, so a chunked body's lines are sizes and data in turn.
document_of() {
  awk 'body { if (!chunked || ++line % 2 == 0) printf "%s", $0; next }
       tolower($0) == "transfer-encoding: chunked" { chunked = 1 }
       $0 == "" { body = 1 }' "$dir/reply" >"$1"
}

document_has() { grep -q -F "\"$1\"" "$dir/served.json"; }
# opened PATH: the process $pid holds an open descriptor on PATH or a file
# beside it that begins with its name.
opened() { ls -l "/proc/$pid/fd" 2>/dev/null | grep -q -F -- "-> $1"; }
# opened_lock_only PATH: of PATH and the files beside it, the process $pid holds the
# lock file alone.
opened_lock_only() {
  [ "$(ls -l "/proc/$pid/fd" 2>/dev/null | sed -n 's/.* -> //p' | grep -F -- "$1")" = "$1.lock" ]
}
# lock_only_at PATH: beside PATH there is its lock file, which is empty, and nothing else.
lock_only_at() { [ "$(echo "$1"*)" = "$1.lock" ] && [ ! -s "$1.lock" ]; }
nothing_at() { for leftover in "$1"*; do [ -e "$leftover" ] && return 1; done; return 0; }
status_of() { # PATH CODE
  get "$1"
  check "GET $1 is $2 (was $code)" [ "$code" = "$2" ]
}

# request METHOD PATH BODY [HEADER ...]: one request of the headers and, unless
# BODY is empty, of a JSON body; $code and $dir/reply as for get.
request() {
  method=$1; path=$2; body=$3; shift 3
  { printf '%s %s HTTP/1.1\r\nHost: h\r\n' "$method" "$path"
    for header in "$@"; do printf '%s\r\n' "$header"; done
    [ -z "$body" ] ||
      printf 'Content-Type: application/json\r\nContent-Length: %s\r\n' "${#body}"
    printf '\r\n%s' "$body"; } >"$dir/ask"
  get "@$dir/ask"
}
# ask CODE METHOD PATH [HEADER ...]: one request with the headers.
ask() {
  expected=$1; method=$2; path=$3; shift 3
  request "$method" "$path" '' "$@"
  check "$method $path with $# headers is $expected (was $code)" [ "$code" = "$expected" ]
}
# send CODE METHOD PATH BODY [HEADER ...]: ask, with a JSON body.
send() {
  expected=$1; method=$2; path=$3; body=$4; shift 4
  request "$method" "$path" "$body" "$@"
  check "$method $path with a body and $# headers is $expected (was $code)" [ "$code" = "$expected" ]
}
# member NAME: the value of the string member NAME of the reply's body.
member() { sed -n "s/.*\"$1\":\"\\([^\"]*\\)\".*/\\1/p" "$dir/reply" | head -1; }
origin="Origin: $KONBINI_APPLICATION_PUBLIC_ORIGIN"
# sign_in NAME CODE: sign NAME in with the password. A 201 sets $cookie, $csrf
# (header lines) and $session_text, the cookie's value.
sign_in() {
  send "$2" POST /api/v1/accounts/sessions \
    "{\"login_name\":\"$1\",\"password\":\"$password\"}"
  [ "$code" = 201 ] || return 0
  session_text=$(sed -n 's/^[Ss]et-[Cc]ookie: __Host-konbini_session=\([^;]*\);.*/\1/p' "$dir/reply")
  cookie="Cookie: __Host-konbini_session=$session_text"
  csrf_text=$(member csrf_token)
  csrf="X-CSRF-Token: $csrf_text"
  check "sign-in: a cookie and a CSRF token are issued" [ -n "$session_text" -a -n "$csrf_text" ]
}
# mint PERMISSIONS: an API token of the signed-in account that holds the JSON
# array PERMISSIONS; $token_text is its secret.
mint() {
  send 201 POST /api/v1/accounts/api-tokens "{\"label\":\"t\",\"permissions\":$1}" \
    "$cookie" "$csrf" "$origin"
  token_text=$(member token)
  check "a token is issued" [ -n "$token_text" ]
}
# rows FILE DATABASE: the number of rows of each table of DATABASE, into FILE.
rows() {
  (cd "$root" && "$sealed" --non-interactive --load apps/konbini/tests/process/count-rows.lisp \
     --end-toplevel-options "$2") </dev/null 2>"$dir/rows.err" | grep '^count ' >"$1"
  check "the rows of $2 are counted" [ -s "$1" ]
}
# counted FILE TABLE: the count that FILE has for TABLE.
counted() { sed -n "s/^count $2 //p" "$1"; }
# copy_database FROM TO: a database that no process holds, with its log.
copy_database() {
  for suffix in '' -wal; do
    [ -e "$1$suffix" ] && cp "$1$suffix" "$2$suffix"
  done
  return 0
}

### 0. The facts of the artifact.
full_case
run version --version
check "version: exit 0" [ "$status" = 0 ]
check "version: the profile is full" grep -qx 'profile: full' "$dir/version.out"
check "version: the version is a development one" \
  sh -c 'head -1 "$1" | grep -Eq "^konbini [0-9]+\.[0-9]+\.[0-9]+-dev$"' sh "$dir/version.out"
check "version: nothing on stderr" no test -s "$dir/version.err"

### The one administrator, its session and its tokens. A database that has served once is made
### here, with one hash for create-admin and one for the sign-in; later cases take a copy of it, so
### the same session and tokens are good in them.
full_case
migrate_both
run admin create-admin --login-name ada --password-ref "file:$secrets/password"
check "setup: create-admin exits 0 (was $status)" [ "$status" = 0 ]
serve a
check "setup: ready" wait_code /health/ready 200 30
sign_in ada 201
cp "$dir/reply" "$tmp/signed-in"
admin_session=$session_text
admin_cookie=$cookie
admin_csrf=$csrf
admin_csrf_text=$csrf_text
ask 200 GET /api/v1/accounts/me "$cookie"
subject=$(member id)
check "setup: me names the account" [ -n "$subject" -a "$(member login_name)" = ada ]
mint '["admin"]'
admin_token=$token_text
bearer="Authorization: Bearer $token_text"
mint '[]'
plain_token=$token_text
plain="Authorization: Bearer $token_text"
stop a
check "setup: SIGTERM ends with status 0" [ "$status" = 0 ]
template=$koseki
# seeded_case: full_case, with koseki's database as the setup left it.
seeded_case() {
  full_case
  copy_database "$template" "$koseki"
}

### 1. The default activation: four capabilities at their default mounts.
seeded_case
migrate_both
serve a
check "ready within 30 seconds" wait_code /health/ready 200 30
# The first failing test of WP21.
ask 200 GET /api/v1/archives/items "$bearer"
status_of /api/v1/archives/items 401
status_of /api/v1/accounts/me 401
status_of /api/v1/accounts/sessions/current 401
status_of /api/v1/admin/accounts/audit-events 401
ask 200 GET /api/v1/accounts/me "$admin_cookie"
check "me names the account to its session" [ "$(member login_name)" = ada ]
ask 200 GET /api/v1/accounts/me "$bearer"
status_of /api/v1/reader/feeds 200
status_of '/api/v1/weather/current?latitude=35.6&longitude=139.7' 200
# The mounts are the capabilities' names, never a provider's identifier.
for path in /api/v1/fake-akaibu /api/v1/fake-akaibu/items /api/v1/koseki/me \
  /api/v1/fake-shimbun/feeds '/api/v1/fake-tenki/current?latitude=1&longitude=2'; do
  status_of "$path" 404
done
status_of /openapi.json 200
document_of "$dir/served.json"
check "the served document is the one make openapi PROFILE=full writes" \
  cmp -s "$dir/served.json" "$root/build/openapi/openapi.json"
check "the served document's strong ETag is its digest" [ \
  "$(sed -n 's/^[Ee][Tt][Aa][Gg]: //p' "$dir/reply")" = \
  "\"sha256:$(sha256sum <"$dir/served.json" | cut -d' ' -f1)\"" ]
for path in /api/v1/accounts/me /api/v1/accounts/sessions/current /api/v1/accounts/sessions \
  /api/v1/accounts/api-tokens /api/v1/admin/accounts/subjects \
  '/api/v1/admin/accounts/subjects/{subject_id}/state' /api/v1/admin/accounts/audit-events \
  /api/v1/archives/items \
  '/api/v1/archives/items/{item_id}' /api/v1/reader/feeds /api/v1/weather/current \
  '/api/v1/admin/accounts/subjects/{subject_id}' \
  /api/v1/admin/archives/item-count; do
  check "the document has $path" document_has "$path"
done
check "the document has no path under a provider's name" no grep -q '"/api/v1/fake-' "$dir/served.json"
# ADR 0003, "Enforcement and verification": no provider's name in what a client
# reads, neither in the document nor in the headers (or bodies) of answers.
names='akaibu|shimbun|koseki|tenki'
check "the served document holds no provider's name" no grep -qiE "$names" "$dir/served.json"
for path in /health /health/ready /openapi.json /api/v1/accounts/me /api/v1/archives/items \
  /api/v1/reader/feeds '/api/v1/weather/current?latitude=35.6&longitude=139.7' /api/v1/nothing; do
  get "$path"
  check "GET $path was answered (was $code)" grep -q '^HTTP/' "$dir/reply"
  check "GET $path: no provider's name in the answer" no grep -qiE "$names" "$dir/reply"
done
ask 200 GET /api/v1/archives/items "$bearer"
check "a list of items: no provider's name in the answer" no grep -qiE "$names" "$dir/reply"
check "the sign-in's answer: no provider's name" no grep -qiE "$names" "$tmp/signed-in"
for path in /api/v1/accounts/me /api/v1/accounts/sessions/current /api/v1/accounts/sessions \
  /api/v1/accounts/api-tokens /api/v1/admin/accounts/subjects /api/v1/admin/accounts/audit-events; do
  ask 200 GET "$path" "$admin_cookie"
  check "GET $path: no provider's name in the answer" no grep -qiE "$names" "$dir/reply"
done
check "the executable has the koseki database open" opened "$koseki"
check "the executable has the akaibu database open" opened "$akaibu"
stop a
check "SIGTERM: exit 0" [ "$status" = 0 ]
check "SIGTERM: the report is complete" last_has "$dir/a.out" '"complete":true'
check "only events on standard output" only_json "$dir/a.out"
check "the build reports the profile" \
  sh -c 'head -1 "$1" | grep -q "\"event\":\"application_starting\".*\"profile\":\"full\""' sh "$dir/a.out"
check "nothing was written in the working directory" [ -z "$(ls -A "$tmp/empty")" ]

### 2. A mount moved by configuration moves the routes and the document.
seeded_case
migrate_both
serve a KONBINI_APPLICATION_CAPABILITY_ARCHIVES_MOUNT=/api/v1/library
check "moved: ready" wait_code /health/ready 200 30
ask 200 GET /api/v1/library/items "$bearer"
ask 404 GET /api/v1/archives/items "$bearer"
status_of /openapi.json 200
document_of "$dir/served.json"
check "moved: the document has the new mount" document_has /api/v1/library/items
check "moved: the document has not the old mount" no grep -q '"/api/v1/archives' "$dir/served.json"
stop a

### 3. CD-06: a disabled optional service that owns a database. Its path is
### given, as ADR 0009 has it apply while disabled, and nothing is at it. The
### service is a deletion participant, so its lock is taken and its lock file
### made (ADR 0005, "Who takes the lock", AC 8).
seeded_case
run migrate-koseki migrate koseki
check "disabled: koseki migrates" [ "$status" = 0 ]
serve a KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false
check "disabled: ready without the archives" wait_code /health/ready 200 30
status_of /api/v1/archives/items 404
ask 200 GET /api/v1/accounts/me "$bearer"
status_of /api/v1/reader/feeds 200
status_of /openapi.json 200
document_of "$dir/served.json"
check "disabled: the document has the accounts" document_has /api/v1/accounts/me
check "disabled: the document has no archives operation" \
  no grep -q -e '"/api/v1/archives' -e '"/api/v1/admin/archives' -e '"archives\.' \
  "$dir/served.json"
check "disabled: the document has the administration of accounts" \
  document_has /api/v1/admin/accounts/subjects
check "disabled: the koseki database is open" opened "$koseki"
check "disabled: the akaibu database is locked and not open" opened_lock_only "$akaibu"
check "disabled: the lock file alone was made" lock_only_at "$akaibu"
stop a
check "disabled: exit 0" [ "$status" = 0 ]
check "disabled: the lock file alone after the stop" lock_only_at "$akaibu"

# The same when the disabled service's database is there already: the file and
# what is beside it keep their bytes and their times.
seeded_case
migrate_both
# snapshot PATH: the name, size, time and digest of PATH and each file beside
# it whose name begins with its own.
snapshot() { stat -c '%n %s %y' "$1"*; sha256sum "$1"*; }
snapshot "$akaibu" >"$dir/before"
serve a KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false
check "disabled, database present: ready" wait_code /health/ready 200 30
status_of /api/v1/archives/items 404
check "disabled, database present: it is locked and not open" opened_lock_only "$akaibu"
stop a
snapshot "$akaibu" >"$dir/after"
check "disabled, database present: it is unchanged" cmp -s "$dir/before" "$dir/after"

# The lock keeps every other writer out of the database of a disabled
# participant: a second `serve`, whose own required database is another, and an
# operator command (ADR 0005 AC 6 and 7).
serve holder KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false
holder=$pid
check "disabled, locked: ready" wait_code /health/ready 200 30
run beside migrate fake-akaibu
check "disabled, locked: a command that writes is refused (was $status)" [ "$status" = 1 ]
check "disabled, locked: with operator_lock_held" \
  grep -q '"reason":"operator_lock_held"' "$dir/beside.out"
first_koseki=$koseki
koseki=$dir/second-koseki.db
run migrate-second migrate koseki
check "disabled, locked: the second required database migrates" [ "$status" = 0 ]
first_port=$port
port=$((port + 200))
for enabled in false true; do
  serve second KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=$enabled
  wait_exit "$pid" 30
  show second
  check "disabled, locked: a second serve, archives enabled $enabled, ends with status 1" \
    [ "$status" = 1 ]
  check "disabled, locked: it names the service whose database is locked" \
    grep -q '"failures":"fake-akaibu:database_lock_held"' "$dir/second.out"
  check "disabled, locked: it never ran" \
    no grep -q '"event":"application_running"' "$dir/second.out"
done
koseki=$first_koseki
port=$first_port
pid=$holder
server=$pid
server_port=$port
stop holder

# A disabled participant whose directory is not there does not stop the start,
# and nothing is made; an enabled one does.
full_case
run migrate-koseki migrate koseki
akaibu=$dir/absent/akaibu.db
serve a KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false
check "disabled, no directory: ready" wait_code /health/ready 200 30
stop a
check "disabled, no directory: none is made" no test -e "$dir/absent"
serve b
wait_exit "$pid" 30
show b
check "enabled, no directory: the start fails with status 1" [ "$status" = 1 ]
check "enabled, no directory: for a storage reason, not a held lock" \
  sh -c 'grep -q database_lock_unavailable "$1" && ! grep -q database_lock_held "$1"' \
  sh "$dir/b.out"

# Every legal enablement serves the document composed for it.
(cd "$root" && "$sealed" --non-interactive --load scripts/tests/composed-digests.lisp) \
  </dev/null >"$tmp/digests" 2>"$tmp/digests.err" || cat "$tmp/digests.err" >&2
check "there are eight enablements" [ "$(grep -c ' sha256:' "$tmp/digests")" = 8 ]
seeded_case
migrate_both
while read -r with_akaibu with_shimbun with_tenki digest; do
  which="akaibu=$with_akaibu shimbun=$with_shimbun tenki=$with_tenki"
  serve a KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED="$with_akaibu" \
    KONBINI_APPLICATION_SERVICE_FAKE_SHIMBUN_ENABLED="$with_shimbun" \
    KONBINI_APPLICATION_SERVICE_FAKE_TENKI_ENABLED="$with_tenki"
  check "$which: ready" wait_code /health/ready 200 30
  get /openapi.json
  document_of "$dir/served.json"
  check "$which: the served document is the composed one" \
    [ "sha256:$(sha256sum <"$dir/served.json" | cut -d' ' -f1)" = "$digest" ]
  stop a
done <"$tmp/digests"

### 4. The required service cannot be disabled.
full_case
migrate_both
serve a KONBINI_APPLICATION_SERVICE_KOSEKI_ENABLED=false
wait_exit "$pid" 30
show a
check "required: the start fails with status 1" [ "$status" = 1 ]
check "required: the enable key is named" \
  grep -q 'application.service.koseki.enabled' "$dir/a.out"
check "required: only events" only_json "$dir/a.out"
get /health 3
check "required: nothing listens" [ "$code" = refused ]

### 5. ADR 0007 AC 2: two capabilities at one mount prevent admission. The
### databases are migrated, so that the mounts are all that stops the start, and
### the refused start leaves them and what is beside them as they were.
# refused_start NAME VARIABLE=VALUE: a `serve` that must end by itself, with
# the databases migrated; $status is its exit status and $answered is 0 when
# it listened before it ended.
refused_start() {
  full_case
  migrate_both
  { snapshot "$koseki"; snapshot "$akaibu"; } >"$dir/before"
  serve "$1" "$2"
  wait_code /health 200 30 2>/dev/null
  answered=$?
  wait_exit "$pid" 30
  { snapshot "$koseki"; snapshot "$akaibu"; } >"$dir/after"
  show "$1"
}
refused_start a KONBINI_APPLICATION_CAPABILITY_READER_MOUNT=/api/v1/weather
check "collision: the start fails with status 1" [ "$status" = 1 ]
check "collision: the reason is mounts_invalid" grep -q '"reason":"mounts_invalid"' "$dir/a.out"
check "collision: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "collision: the databases are unchanged" cmp -s "$dir/before" "$dir/after"
check "collision: nothing listened" [ "$answered" != 0 ]

# ADR 0008, acceptance criteria: a configuration whose document cannot compose
# exits nonzero before public request admission. The mount is legal, and puts a
# provider's name into the composed document, which the composer refuses.
refused_start a KONBINI_APPLICATION_CAPABILITY_ARCHIVES_MOUNT=/api/v1/akaibu
check "composition: the start fails with status 1" [ "$status" = 1 ]
check "composition: the start is refused as openapi_invalid" grep -q \
  '"event":"startup_refused","component":"fake-akaibu","reason":"openapi_invalid","report":"service-name ' \
  "$dir/a.out"
check "composition: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
check "composition: the databases are unchanged" cmp -s "$dir/before" "$dir/after"
check "composition: only events" only_json "$dir/a.out"
check "composition: nothing listened" [ "$answered" != 0 ]

### 6. CD-61: two database owners, each migrated, verified, backed up and
### restored.
seeded_case
for service in koseki fake-akaibu; do
  run "migrate-$service" migrate "$service"
  check "$service: migrate exits 0" [ "$status" = 0 ]
  check "$service: migration_completed" \
    grep -q "\"event\":\"migration_completed\".*\"service\":\"$service\"" "$dir/migrate-$service.out"
  run "verify-$service" verify-db "$service"
  check "$service: verify-db exits 0" [ "$status" = 0 ]
  check "$service: sound and current" \
    sh -c 'grep -q "\"sound\":true" "$1" && grep -q "\"history\":\"current\"" "$1"' sh "$dir/verify-$service.out"
  run "backup-$service" backup "$service" "$dir/$service.backup"
  check "$service: backup exits 0" [ "$status" = 0 ]
  check "$service: backup_completed" grep -q '"event":"backup_completed"' "$dir/backup-$service.out"
  check "$service: the backup and its manifest" \
    test -s "$dir/$service.backup" -a -s "$dir/$service.backup.manifest.json"
done
check "the two databases are two files" no cmp -s "$koseki" "$akaibu"
check "the two backups are two files" \
  no cmp -s "$dir/koseki.backup" "$dir/fake-akaibu.backup"
for service in koseki fake-akaibu; do
  case $service in koseki) other=$akaibu ;; *) other=$koseki ;; esac
  other_before=$(sha256sum "$other")
  run "restore-$service" restore "$service" "$dir/$service.backup" \
    --backup "$dir/$service.previous" --confirm
  check "$service: restore exits 0" [ "$status" = 0 ]
  check "$service: restore_completed" \
    grep -q '"event":"restore_completed"' "$dir/restore-$service.out"
  check "$service: the previous database is kept" test -s "$dir/$service.previous"
  check "$service: restore leaves the other database alone" \
    [ "$(sha256sum "$other")" = "$other_before" ]
  run "restored-$service" verify-db "$service"
  check "$service: sound after the restore" \
    grep -q '"sound":true' "$dir/restored-$service.out"
done
# The restored accounts database answers: the account signs in on it.
serve a
check "restored koseki: ready" wait_code /health/ready 200 30
sign_in ada 201
stop a
check "restored koseki: exit 0" [ "$status" = 0 ]
run migrate-unknown migrate fake-shimbun
check "a service without a database has no operator command" [ "$status" = 1 ]

### 7. Koseki's authenticator, which reads its own database, answers for every service.
seeded_case
migrate_both
serve a
check "authentication: ready" wait_code /health/ready 200 30
cookie=$admin_cookie
csrf=$admin_csrf
ask 200 GET /api/v1/archives/caller "$cookie"
check "authentication: another service names the session's subject" \
  grep -q -F "{\"subject_id\":\"$subject\",\"principal_kind\":\"session\"}" "$dir/reply"
secret_patterns "$tmp/csrf-pattern" "$admin_csrf_text"
check "authentication: and shows no CSRF token" no grep -q -F -f "$tmp/csrf-pattern" "$dir/reply"
ask 200 GET /api/v1/archives/caller "$bearer"
ask 401 GET /api/v1/archives/caller "Authorization: Bearer nobody"
ask 401 GET /api/v1/archives/caller "Authorization: Bearer nobody" "$cookie"
ask 200 GET /api/v1/accounts/sessions/current "$cookie"
secret_patterns "$tmp/csrf-member" "\"csrf_token\":\"$admin_csrf_text\""
check "authentication: the authenticating service shows the CSRF token" \
  grep -q -F -f "$tmp/csrf-member" "$dir/reply"
# the principal and the policy
ask 403 GET /api/v1/accounts/sessions/current "$bearer"
ask 403 GET /api/v1/admin/accounts/audit-events "$plain"
ask 200 GET /api/v1/admin/accounts/audit-events "$bearer"
# the administration capability: a group of each of two services (WP10)
ask 200 GET /api/v1/admin/archives/item-count "$bearer"
check "administration: the count is the archives'" grep -q -F '{"item_count":0}' "$dir/reply"
ask 403 GET /api/v1/admin/archives/item-count "$plain"
ask 401 GET /api/v1/admin/archives/item-count
send 201 POST /api/v1/admin/accounts/subjects \
  '{"login_name":"bea","display_name":"Bea","permissions":[]}' "$bearer"
send 403 POST /api/v1/admin/accounts/subjects \
  '{"login_name":"cy","display_name":"Cy","permissions":[]}' "$plain"
ask 404 GET /api/v1/admin "$bearer"
# the CSRF token and the Origin of an unsafe request
send 201 POST /api/v1/archives/items '{"title":"by-cookie"}' "$cookie" "$csrf" "$origin"
send 403 POST /api/v1/archives/items '{"title":"no-csrf"}' "$cookie" "$origin"
send 403 POST /api/v1/archives/items '{"title":"no-origin"}' "$cookie" "$csrf"
send 403 POST /api/v1/archives/items '{"title":"evil"}' "$cookie" "$csrf" \
  "Origin: https://evil.example"
send 201 POST /api/v1/archives/items '{"title":"by-bearer"}' "$bearer"
# a session of an account that is no administrator: ada, whose membership goes while the server runs.
# A second account would need a password hash and a sign-in
ask 200 GET /api/v1/admin/accounts/subjects "$cookie"
leave_log "$koseki" "DELETE FROM account_permissions"
ask 403 GET /api/v1/admin/accounts/subjects "$cookie"
ask 403 GET /api/v1/admin/archives/item-count "$cookie"
ask 200 GET /api/v1/accounts/me "$cookie"
stop a
check "authentication: exit 0" [ "$status" = 0 ]
check "authentication: only events" only_json "$dir/a.out"
check "authentication: two Origins were refused" \
  [ "$(grep -c '"event":"origin_refused","service":"fake-akaibu"' "$dir/a.out")" = 2 ]
secret_patterns "$tmp/credentials" "$admin_session" "$admin_csrf_text" "$admin_token" "$plain_token"
check "authentication: no credential is logged" \
  no grep -q -F -f "$tmp/credentials" -e evil.example "$dir/a.out" "$dir/a.err"

### A cursor key given by reference (WP4): a cursor outlives the process, and
### the secret is in nothing the executable writes.
canary=c0ffee5ec4e7c0ffee5ec4e7c0ffee5ec4e7c0ffee5ec4e7c0ffee5ec4e7c0ff
keyed="FULL_CURSOR_CANARY=$canary
  KONBINI_APPLICATION_CURSOR_KEY_REF=env:FULL_CURSOR_CANARY"
# post TITLE: create an item of the archives.
post() {
  body="{\"title\":\"$1\"}"
  printf 'POST /api/v1/archives/items HTTP/1.1\r\nHost: h\r\n%s\r\nContent-Type: application/json\r\nContent-Length: %s\r\n\r\n%s' \
    "$bearer" "${#body}" "$body" >"$dir/post"
  get "@$dir/post"
  check "cursor key: item $1 is created (was $code)" [ "$code" = 201 ]
}
secret_patterns "$tmp/cursor-pattern" "$canary"
canary_nowhere() { no grep -q -F -f "$tmp/cursor-pattern" "$dir/$1.out" "$dir/$1.err"; }
seeded_case
migrate_both
# unquoted on purpose: two variables, and neither holds a space
serve a $keyed
check "cursor key: ready" wait_code /health/ready 200 30
post one
post two
ask 200 GET '/api/v1/archives/items?limit=1' "$bearer"
cursor=$(sed -n 's/.*"next_cursor":"\([^"]*\)".*/\1/p' "$dir/reply")
check "cursor key: the list issues a cursor" [ -n "$cursor" ]
stop a
serve b $keyed
check "cursor key: ready again" wait_code /health/ready 200 30
ask 200 GET "/api/v1/archives/items?limit=1&cursor=$cursor" "$bearer"
stop b
check "cursor key: the first start writes no secret" canary_nowhere a
check "cursor key: the second start writes no secret" canary_nowhere b
(in_empty $keyed -- effective-config) </dev/null >"$dir/c.out" 2>"$dir/c.err"
check "cursor key: effective-config reports the key as redacted" \
  grep -q '"key":"application.cursor-key-ref",.*"value":"<redacted>"' "$dir/c.out"
check "cursor key: effective-config writes no secret" canary_nowhere c
# A secret of the wrong length refuses the start and is not written either.
serve d FULL_CURSOR_CANARY="${canary}0" \
  KONBINI_APPLICATION_CURSOR_KEY_REF=env:FULL_CURSOR_CANARY
wait_exit "$pid" 30
show d
check "cursor key: a secret one digit too long ends the start with status 1" [ "$status" = 1 ]
check "cursor key: it is named" \
  grep -q '"class":"invalid-secret","names":"application.cursor-key-ref"' "$dir/d.out"
check "cursor key: it is not written" canary_nowhere d
check "cursor key: only events" only_json "$dir/d.out"

### 8. The operator commands of the services (Phase 3, WP11; ADR 0014, "First
### administrator"; ADR 0005 AC 7).
full_case
migrate_both
# failed NAME REASON: the command NAME ended with status 1 and one event.
failed() {
  check "$1: exit 1 (was $status)" [ "$status" = 1 ]
  check "$1: one event" [ "$(wc -l <"$dir/$1.out")" = 1 ]
  check "$1: command_failed, $2" \
    grep -q "\"event\":\"command_failed\".*\"reason\":\"$2\"" "$dir/$1.out"
  check "$1: nothing on stderr" no test -s "$dir/$1.err"
}
run help --help
check "command: the help lists the one that writes" \
  grep -q '^  create-admin --login-name NAME --password-ref REFERENCE' "$dir/help.out"
check "command: the help lists the audit" grep -qx '  audit' "$dir/help.out"
check "command: the help lists the one that reads" grep -qx '  count-items' "$dir/help.out"
run add create-admin --login-name ada --password-ref "file:$secrets/password"
check "command: exit 0 (was $status)" [ "$status" = 0 ]
check "command: its event names the service" \
  grep -q '"event":"admin_created","service":"koseki"' "$dir/add.out"
check "command: one line" [ "$(wc -l <"$dir/add.out")" = 1 ]
check "command: nothing on stderr" no test -s "$dir/add.err"
run again create-admin --login-name ada --password-ref "file:$secrets/password"
failed again login_name_conflict
literal=literal-canary-60d3
run usage create-admin --login-name eve --password-ref "$literal"
check "command, a literal secret: exit 2" [ "$status" = 2 ]
check "command, a literal secret: nothing on stdout" no test -s "$dir/usage.out"
check "command, a literal secret: the help on stderr" \
  grep -q 'Usage: konbini COMMAND' "$dir/usage.err"
check "command, a literal secret: it is not echoed" no grep -q -F "$literal" "$dir/usage.err"
(in_empty KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false -- count-items) \
  </dev/null >"$dir/disabled.out" 2>"$dir/disabled.err"
status=$?
failed disabled service_disabled
# Beside `serve` (ADR 0014, ADR 0005): the writer is refused by the lock and writes
# nothing; the readers run. The reader is given the port that `serve` holds, and
# would fail if it listened. The rows are counted with the server stopped.
serve first
check "command: a first serve is ready" wait_code /health/ready 200 30
stop first
rows "$dir/before-rows" "$koseki"
check "command: the one account is there" [ "$(counted "$dir/before-rows" accounts)" = 1 ]
serve a
check "command: serve is ready" wait_code /health/ready 200 30
run held create-admin --login-name eve --password-ref "file:$secrets/password"
failed held operator_lock_held
sign_in eve 401
(in_empty KONBINI_APPLICATION_LISTENER_PORT="$port" -- count-items) \
  </dev/null >"$dir/beside.out" 2>"$dir/beside.err"
status=$?
check "command, beside serve: a reader exits 0 (was $status)" [ "$status" = 0 ]
check "command, beside serve: it counted" \
  grep -q '"event":"items_counted","service":"fake-akaibu","item_count":0' "$dir/beside.out"
run audit-beside audit
check "command, beside serve: audit exits 0 (was $status)" [ "$status" = 0 ]
check "command, beside serve: audit completes" \
  grep -q '"event":"audit_completed","service":"koseki"' "$dir/audit-beside.out"
status_of /health/ready 200
stop a
rows "$dir/after-rows" "$koseki"
check "command, beside serve: nothing was written" cmp -s "$dir/before-rows" "$dir/after-rows"
run after create-admin --login-name eve --password-ref "file:$secrets/password"
check "command, after the stop: the same command succeeds (was $status)" [ "$status" = 0 ]
rows "$dir/later-rows" "$koseki"
check "command, after the stop: eve is there" [ "$(counted "$dir/later-rows" accounts)" = 2 ]
secret_patterns "$tmp/password-pattern" "$password"
check "command: no output holds the password or the login name" \
  no grep -qw -F -f "$tmp/password-pattern" -e ada -e eve "$dir/add.out" "$dir/again.out" "$dir/usage.err" \
  "$dir/held.out" "$dir/after.out" "$dir/audit-beside.out" "$dir/a.out"
# A database that is not migrated is refused and not made.
full_case
run fresh create-admin --login-name ada --password-ref "file:$secrets/password"
failed fresh database_not_migrated
check "command, not migrated: no database is made" no test -e "$koseki"
check "command: nothing of the other service's database is made" nothing_at "$akaibu"
# A log left beside a damaged database outlives a command of a service, one that
# writes and one that reads (FL-APP-19).
full_case
migrate_both
leave_log "$koseki" "INSERT INTO accounts VALUES ('logged', 'logged', 'Logged', 'active', 1, 1, 1)"
leave_log "$akaibu" \
  "INSERT INTO items (id, subject, title, revision, created_at) VALUES ('1', 's', 'logged', 1, 't')"
before=$(files_of "$akaibu")
run logged count-items
check "command, log: a reader counts what is in the log" grep -q '"item_count":1' "$dir/logged.out"
check "command, log: a reader leaves the files" [ "$before" = "$(files_of "$akaibu")" ]
damage "$koseki"
damage "$akaibu"
before=$(files_of "$koseki"; files_of "$akaibu")
run writer create-admin --login-name ada --password-ref "file:$secrets/password"
failed writer database_unavailable
run reader count-items
failed reader database_unavailable
run damaged-audit audit
failed damaged-audit database_unavailable
check "command, damaged: the files are unchanged" \
  [ "$before" = "$(files_of "$koseki"; files_of "$akaibu")" ]
check "command, damaged: the logs are there" test -s "$koseki-wal" -a -s "$akaibu-wal"

### 9. `audit` finds a violation and changes nothing: an audit event of a kind that is none.
seeded_case
run audit-clean audit
check "audit: a sound database exits 0 (was $status)" [ "$status" = 0 ]
check "audit: it completes" grep -q '"event":"audit_completed"' "$dir/audit-clean.out"
leave_log "$koseki" "INSERT INTO audit_events VALUES ('0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d', 'no-such-kind', 'succeeded', '$subject', NULL, NULL, NULL, 1)"
before=$(files_of "$koseki")
run audit-bad audit
failed_events() { grep -q "\"event\":\"command_failed\".*\"reason\":\"$1\"" "$2"; }
check "audit: a violation exits 1 (was $status)" [ "$status" = 1 ]
check "audit: invariant_violated" grep -q '"event":"invariant_violated"' "$dir/audit-bad.out"
check "audit: the outcome is invariants_violated" failed_events invariants_violated "$dir/audit-bad.out"
check "audit: the files are unchanged" [ "$before" = "$(files_of "$koseki")" ]

### 10. A token key removed while tokens depend on it refuses the start (ADR 0012 AC 51).
seeded_case
migrate_both
serve a KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF="file:$secrets/other-key" \
  KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL=t2
wait_code /health 200 30 2>/dev/null
answered=$?
wait_exit "$pid" 30
show a
check "premature retirement: the start fails with status 1 (was $status)" [ "$status" = 1 ]
check "premature retirement: it is named" \
  grep -q '"event":"verifier_generation_in_use".*"generation":"t1"' "$dir/a.out"
check "premature retirement: nothing listened" [ "$answered" != 0 ]
check "premature retirement: it never ran" no grep -q '"event":"application_running"' "$dir/a.out"
secret_patterns "$tmp/key-pattern" "$token_key"
check "premature retirement: no reference and no key is written" \
  no grep -q -F -f "$tmp/key-pattern" -e "file:" -e "$secrets" "$dir/a.out" "$dir/a.err"

# Nothing the run wrote holds the password, a verifier key or a credential.
secret_patterns "$tmp/canaries" "$password" "$session_key" "$token_key" "$admin_session" \
  "$admin_csrf_text" "$admin_token" "$plain_token"
check "no output of the executable holds a secret" \
  no grep -q -F -f "$tmp/canaries" "$tmp"/case*/*.out "$tmp"/case*/*.err

printf 'full-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
