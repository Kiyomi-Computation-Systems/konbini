#!/bin/sh
# The container image under a real Docker (Phase 1 plan, WP12: ADR 0015, "Image
# rules" and "Heap size", and the acceptance criteria that name the image).
# `make docker-smoke` builds the image and runs this.
#
#   docker-smoke.sh PROFILE IMAGE [REVISION]
#
# The image of `spine` has every check. That of `full`, which is not released
# (Phase 3 plan, decision 29), has the checks of an image's files, user and
# configuration, and of a run what only it can show: libargon2 in the final
# stage, which one sign-in needs.
#
# With REVISION, the binary and the image label must both report it
# (scripts/docker-image.sh revision prints what the build used).
#
# It needs docker, curl, tar and POSIX tools on the host, and nothing else: no
# SBCL, no Guix container. Every container and volume it creates is named
# konbini-smoke-PID-... and is the only thing it removes, in a trap. Every wait
# is a bounded poll; a timeout is a failed check, shown with the container's
# logs. Exit status: 0 when every check passed, 1 when one failed, 2 when
# the image does not exist or the usage is wrong.
set -u

profile=${1:-}
image=${2:-}
revision_arg=${3:-}
if [ -z "$image" ] || [ $# -gt 3 ]; then
  echo "usage: docker-smoke.sh PROFILE IMAGE [REVISION]" >&2
  exit 2
fi
sh "$(dirname -- "$0")/../checked-name.sh" image-profile "$profile" || exit 2
if ! docker image inspect "$image" >/dev/null 2>&1; then
  echo "docker-smoke: no image named $image" >&2
  exit 2
fi

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
dockerfile=${DOCKERFILE:-$root/Dockerfile}
sqlite_version=$(sed -n 's/^SQLITE_VERSION[[:space:]]*:\{0,1\}=[[:space:]]*//p' "$root/Makefile" | head -1)
if [ -z "$sqlite_version" ]; then
  echo "docker-smoke: no SQLITE_VERSION in the Makefile" >&2
  exit 2
fi

tmp=$(mktemp -d)
containers=
volumes=
count=0
# Whatever ends this script, nothing it created is left in Docker or on disk.
cleanup() {
  for name in $containers; do docker rm -f "$name" >/dev/null 2>&1; done
  for name in $volumes; do docker volume rm -f "$name" >/dev/null 2>&1; done
  rm -rf "$tmp"
}
trap cleanup EXIT
trap 'exit 130' INT TERM

pass=0
fail=0
# The container whose logs a failing check shows, and the one it is about.
ctx=
ready_wait=60
health_wait=90
stop_wait=30
dbvar=KONBINI_SPINE_STORE_DATABASE_PATH=/app/data/spine-store.db
# Of the profile: the native libraries its image holds, the services that own
# a database, and the `-e` options of a run (used unquoted: no value holds a
# space). Koseki's secrets are files of the volume, named here and written by
# put_secret.
case $profile in
  spine)
    libraries=libsqlite3.so.0
    owners=spine-store
    settings="-e $dbvar" ;;
  full)
    libraries='libargon2.so.1 libsqlite3.so.0'
    owners='koseki fake-akaibu'
    settings="-e KONBINI_KOSEKI_DATABASE_PATH=/app/data/koseki.db
      -e KONBINI_FAKE_AKAIBU_DATABASE_PATH=/app/data/fake-akaibu.db
      -e KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF=file:/app/data/session-key
      -e KONBINI_KOSEKI_SESSION_VERIFIER_KEY_LABEL=s1
      -e KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF=file:/app/data/token-key
      -e KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL=t1
      -e KONBINI_KOSEKI_PASSWORD_BLOCKLIST_REF=file:/app/data/blocklist
      -e KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true" ;;
esac
# Every configuration names its public origin (ADR 0014): given to every run.
originvar=KONBINI_APPLICATION_PUBLIC_ORIGIN=https://konbini.example

ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2
          [ -s "$tmp/out" ] && sed 's/^/     /' "$tmp/out" | tail -12 >&2
          if [ -n "$ctx" ]; then
            echo "     -- logs of $ctx (last 12 lines) --" >&2
            docker logs --tail 12 "$ctx" 2>&1 | sed 's/^/     /' >&2
            docker inspect -f '     state={{.State.Status}} exit={{.State.ExitCode}} health={{if .State.Health}}{{.State.Health.Status}}{{end}}' "$ctx" >&2 2>/dev/null
          fi; }
# check NAME COMMAND...: the command's output is the evidence of a failure.
check() { name=$1; shift; : >"$tmp/out"
          if "$@" >"$tmp/out" 2>&1; then ok "$name"; else bad "$name"; fi; }
no()    { ! "$@"; }

# new_name LABEL: $cname, a container name of this run.
new_name() { cname=konbini-smoke-$$-$1; containers="$containers $cname"; }

volume=konbini-smoke-$$-data
docker volume create "$volume" >/dev/null
volumes="$volume"

# run_to LABEL ARGUMENT...: `docker run` in the foreground with standard input
# at /dev/null; $cname is the container, $status its exit status, and its
# output is $tmp/LABEL.out and $tmp/LABEL.err.
run_to() {
  label=$1; shift
  new_name "$label"
  docker run --name "$cname" -e "$originvar" "$@" </dev/null >"$tmp/$label.out" 2>"$tmp/$label.err"
  status=$?
  ctx=$cname
}

# start LABEL ARGUMENT...: `docker run` detached; $cname is the container.
start() {
  label=$1; shift
  new_name "$label"
  docker run -d --name "$cname" -e "$originvar" "$@" >"$tmp/$label.id" 2>"$tmp/$label.err" </dev/null
  ctx=$cname
}

running() { [ "$(docker inspect -f '{{.State.Running}}' "$1" 2>/dev/null)" = true ]; }

# host_port CONTAINER PORT: the host port Docker chose for the container's.
host_port() { docker port "$1" "$2/tcp" 2>/dev/null | sed -n '1s/.*://p'; }

# http_code PORT PATH: the status code from the host, or 000.
http_code() { curl -s -o /dev/null -w '%{http_code}' --max-time 3 "http://127.0.0.1:$1$2" 2>/dev/null; }

# wait_code CONTAINER CONTAINER-PORT PATH CODE LIMIT: true when the path
# answers CODE from the host within LIMIT seconds while the container runs.
wait_code() {
  wc_port=$(host_port "$1" "$2")
  tries=0
  while [ "$tries" -lt "$5" ]; do
    running "$1" || { echo "the container stopped before it answered $4 on $3"; return 1; }
    [ -z "$wc_port" ] && wc_port=$(host_port "$1" "$2")
    if [ -n "$wc_port" ] && [ "$(http_code "$wc_port" "$3")" = "$4" ]; then return 0; fi
    sleep 1; tries=$((tries + 1))
  done
  echo "no $4 on $3 within $5 seconds (host port ${wc_port:-none})"
  return 1
}

# wait_health CONTAINER STATUS LIMIT: true when Docker's health status is STATUS.
wait_health() {
  tries=0
  while [ "$tries" -lt "$3" ]; do
    [ "$(docker inspect -f '{{if .State.Health}}{{.State.Health.Status}}{{end}}' "$1" 2>/dev/null)" = "$2" ] && return 0
    running "$1" || { echo "the container stopped before it was $2"; return 1; }
    sleep 1; tries=$((tries + 1))
  done
  echo "not $2 within $3 seconds"
  docker inspect -f '{{json .State.Health}}' "$1" 2>&1 | tail -c 1500
  return 1
}

# wait_exit CONTAINER LIMIT: true when the container has stopped; $exit_code.
wait_exit() {
  tries=0
  while running "$1" && [ "$tries" -lt "$2" ]; do sleep 1; tries=$((tries + 1)); done
  exit_code=$(docker inspect -f '{{.State.ExitCode}}' "$1" 2>/dev/null)
  if running "$1"; then echo "still running after $2 seconds"; return 1; fi
}

# stop_and_wait CONTAINER: SIGTERM with the stop timeout; $stop_seconds.
stop_and_wait() {
  running "$1" || { stopped_before=1; exit_code=; stop_seconds=$stop_wait; return; }
  stopped_before=0
  stop_begin=$(date +%s)
  docker stop -t "$stop_wait" "$1" >/dev/null 2>&1
  stop_seconds=$(($(date +%s) - stop_begin))
  exit_code=$(docker inspect -f '{{.State.ExitCode}}' "$1" 2>/dev/null)
}

# logs_of CONTAINER: standard output only (the application's events).
logs_of() { docker logs "$1" 2>/dev/null; }
only_json() { logs_of "$1" >"$tmp/stdout"; [ -s "$tmp/stdout" ] && ! grep -qv '^{".*}$' "$tmp/stdout"; }
# no_crash CONTAINER: there is output, and none of it is a runtime crash.
no_crash() { docker logs "$1" >"$tmp/all" 2>&1; [ -s "$tmp/all" ] && ! grep -E -i "debugger|backtrace|fatal error|unhandled|ldb>" "$tmp/all"; }
logs_have() { docker logs "$1" 2>&1 | grep -q -F -- "$2"; }

### 1. The Dockerfile text.
# Every FROM that names an external image carries a tag and a digest. A stage
# name is not an external image. A variable (FROM ${TOOLCHAIN}) passes only
# when the global `ARG TOOLCHAIN=default` (before the first FROM) has a
# default that is the name of a stage defined in the file: a default that
# names an image would let an unpinned image in through the variable.
from_lines() {
  [ -f "$dockerfile" ] || { echo "no Dockerfile at $dockerfile"; return 1; }
  awk '
    toupper($1) == "ARG" && !from_seen {
      arg = $2; name = arg; sub(/=.*/, "", name)
      value = ""; if (arg ~ /=/) { value = arg; sub(/^[^=]*=/, "", value); gsub(/["\047]/, "", value) }
      defaults[name] = value
    }
    toupper($1) == "FROM" {
      from_seen = 1
      i = 2
      while ($i ~ /^--/) i++
      ref = $i
      if (toupper($(i + 1)) == "AS") newstage = tolower($(i + 2)); else newstage = ""
      if (ref ~ /^\$/) {
        var = ref; gsub(/[${}]/, "", var)
        if (!(var in defaults) || defaults[var] == "") { print "FROM " ref ": no global ARG " var " with a default"; wrong++ }
        else if (!(tolower(defaults[var]) in stages)) { print "FROM " ref ": the default " defaults[var] " of ARG " var " is not a stage defined above it"; wrong++ }
        if (newstage != "") stages[newstage] = 1
        next
      }
      if (newstage != "") stages[newstage] = 1
      if (tolower(ref) in stages || ref == "scratch") next
      external++
      split(ref, parts, "@")
      name = parts[1]; digest = parts[2]
      last = name; sub(/^.*\//, "", last)
      problem = ""
      if (last !~ /:/) problem = problem " no-tag"
      if (digest !~ /^sha256:[0-9a-f]+$/ || length(digest) != 71) problem = problem " no-sha256-digest"
      if (tolower(ref) ~ /latest/) problem = problem " latest"
      if (problem != "") { print "FROM " ref ":" problem; wrong++ }
    }
    END {
      if (external == 0) { print "no external FROM found"; exit 1 }
      exit wrong ? 1 : 0
    }' "$dockerfile"
}
check "Dockerfile: every external FROM has a tag and a sha256 digest, none is latest" from_lines

ctx=
### 2. No compiler, source or vendor tree in the image.
# The whole filesystem, without running the image.
new_name export
docker create --name "$cname" "$image" >/dev/null 2>"$tmp/export.err"
docker export "$cname" 2>"$tmp/export.err" | tar -t >"$tmp/files" 2>>"$tmp/export.err"
files_listed() { [ -s "$tmp/files" ] || { cat "$tmp/export.err"; echo "no file list"; return 1; }; }
check "image: the filesystem can be listed" files_listed

# The whole filesystem against the pinned base image (the Dockerfile's last
# FROM). The image may add exactly the paths below and lose none. The two
# *shadow- files are what `useradd` leaves behind (the base image has
# passwd- and group- already). Only paths are compared, so the pattern checks
# below still guard the names that matter.
base_ref=$(awk 'toupper($1) == "FROM" { i = 2; while ($i ~ /^--/) i++; ref = $i } END { print ref }' "$dockerfile" 2>/dev/null)
base_listed() {
  [ -n "$base_ref" ] || { echo "no FROM line in $dockerfile"; return 1; }
  docker image inspect "$base_ref" >/dev/null 2>&1 || docker pull -q "$base_ref" >/dev/null || { echo "cannot pull $base_ref"; return 1; }
  new_name base-export
  docker create --name "$cname" "$base_ref" >/dev/null 2>"$tmp/base.err" || { cat "$tmp/base.err"; return 1; }
  docker export "$cname" 2>"$tmp/base.err" | tar -t >"$tmp/basefiles" 2>>"$tmp/base.err"
  [ -s "$tmp/basefiles" ] || { cat "$tmp/base.err"; echo "no file list of $base_ref"; return 1; }
}
cat >"$tmp/expected-added" <<'LIST'
app/
app/bin/
app/bin/healthcheck
app/bin/konbini
app/data/
app/lib/
app/libexec/
app/libexec/konbini
etc/gshadow-
etc/shadow-
LIST
for library in $libraries; do echo "app/lib/$library" >>"$tmp/expected-added"; done
fs_adds_only_the_app() {
  base_listed || return 1
  LC_ALL=C sort -u "$tmp/files" >"$tmp/files.sorted"
  LC_ALL=C sort -u "$tmp/basefiles" >"$tmp/basefiles.sorted"
  LC_ALL=C sort -u "$tmp/expected-added" >"$tmp/expected.sorted"
  LC_ALL=C comm -13 "$tmp/basefiles.sorted" "$tmp/files.sorted" >"$tmp/added"
  LC_ALL=C comm -23 "$tmp/basefiles.sorted" "$tmp/files.sorted" >"$tmp/missing"
  fs_ok=0
  if ! diff "$tmp/expected.sorted" "$tmp/added" >"$tmp/added.diff"; then
    echo "paths added to the base image differ from the expected list (< expected only, > unexpected):"
    cat "$tmp/added.diff"; fs_ok=1
  fi
  if [ -s "$tmp/missing" ]; then
    echo "paths of the base image that are missing:"; head -5 "$tmp/missing"; fs_ok=1
  fi
  return "$fs_ok"
}
check "image: against the base image it adds exactly the app paths and loses none" fs_adds_only_the_app

# Patterns, each decided against debian:trixie-slim (which passes all of them):
#  - source files: Lisp source, system definitions and fasls.
#  - vendor and source trees: ocicl (the vendor tree and the tool), and the
#    repository's own directories apps, libraries, services, plus .plans and
#    .git. `scripts` and `src` also exist in Debian only as empty directories
#    (usr/src, usr/local/src) or not at all, so a path BELOW a directory named
#    src or scripts is what is forbidden, not the directory itself.
no_source_files() {
  grep -E '\.(lisp|asd|fasl)$' "$tmp/files" | head -5 | tee "$tmp/hits"
  [ ! -s "$tmp/hits" ]
}
no_vendor_trees() {
  grep -E '(^|/)(ocicl|apps|libraries|services|\.plans|\.git)(/|$)|(^|/)(src|scripts)/.' "$tmp/files" | head -5 | tee "$tmp/hits"
  [ ! -s "$tmp/hits" ]
}
# No compiler or build tool executable: a file of that name in a bin or sbin
# directory (a version suffix is allowed: gcc-14).
no_tools() {
  grep -E '(^|/)s?bin/(sbcl|gcc|cc|make|git|curl|ocicl)(-[0-9.]+)?$' "$tmp/files" | head -5 | tee "$tmp/hits"
  [ ! -s "$tmp/hits" ]
}
# Everything the image adds is under /app: bin, libexec, lib and data.
app_has_only() {
  grep -E '^app/.' "$tmp/files" | grep -v -E '^app/(bin|libexec|lib|data)(/|$)' | head -5 | tee "$tmp/hits"
  [ ! -s "$tmp/hits" ]
}
check "image: no .lisp, .asd or .fasl file" no_source_files
check "image: no ocicl, apps, libraries, services or source tree" no_vendor_trees
check "image: no sbcl, gcc, cc, make, git, curl or ocicl executable" no_tools
check "image: /app holds only bin, libexec, lib and data" app_has_only
for path in app/libexec/konbini app/bin/konbini app/bin/healthcheck; do
  check "image: /$path exists" grep -q -x "$path" "$tmp/files"
done
for library in $libraries; do
  check "image: /app/lib/$library exists" grep -q -x "app/lib/$library" "$tmp/files"
done

### 3. Not root.
ctx=
inspect() { docker image inspect -f "$1" "$image"; }
equals() { [ "$1" = "$2" ] || { echo "got:      $1"; echo "expected: $2"; return 1; }; }
check "non-root: the configured user is 10001:10001" sh -c '[ "$(docker image inspect -f "{{.Config.User}}" "$1")" = 10001:10001 ]' _ "$image"
run_to id-u --entrypoint id "$image" -u
check "non-root: id -u in a container prints 10001" sh -c '[ "$(cat "$1")" = 10001 ] && [ "$2" = 0 ]' _ "$tmp/id-u.out" "$status"
run_to id-g --entrypoint id "$image" -g
check "non-root: id -g in a container prints 10001" sh -c '[ "$(cat "$1")" = 10001 ] && [ "$2" = 0 ]' _ "$tmp/id-g.out" "$status"
# Nothing outside /app/data and /tmp may be written; those two may be.
run_to writes --entrypoint sh "$image" -c '
  for path in /app/bin/x /app/lib/x /app/libexec/x /app/x /etc/x /usr/x /x; do
    touch "$path" 2>/dev/null && echo "writable: $path"
  done
  touch /app/data/x 2>/dev/null || echo "not writable: /app/data"
  touch /tmp/x 2>/dev/null || echo "not writable: /tmp"
  true'
writes_ok() { cat "$tmp/writes.out" "$tmp/writes.err"; [ "$status" = 0 ] && [ ! -s "$tmp/writes.out" ] && [ ! -s "$tmp/writes.err" ]; }
check "non-root: only /app/data and /tmp are writable" writes_ok

### 4. The image's configuration.
ctx=
inspect '{{range .Config.Env}}{{println .}}{{end}}' >"$tmp/env" 2>&1
check "config: LANG=C.UTF-8" grep -x 'LANG=C.UTF-8' "$tmp/env"
check "config: LD_LIBRARY_PATH=/app/lib" grep -x 'LD_LIBRARY_PATH=/app/lib' "$tmp/env"
check "config: no KONBINI_* or SERVER_STARTER_PORT variable is set" no grep -E '^(KONBINI_|SERVER_STARTER_PORT)' "$tmp/env"
check "config: a volume at /app/data" sh -c 'docker image inspect -f "{{json .Config.Volumes}}" "$1" | grep -q "\"/app/data\""' _ "$image"
check "config: port 5000 is exposed" sh -c 'docker image inspect -f "{{json .Config.ExposedPorts}}" "$1" | grep -q "\"5000/tcp\""' _ "$image"
check "config: the HEALTHCHECK runs /app/bin/healthcheck" sh -c 'docker image inspect -f "{{json .Config.Healthcheck.Test}}" "$1" | tee /dev/stderr | grep -q "/app/bin/healthcheck"' _ "$image"
check "config: the entrypoint is the launcher" sh -c '[ "$(docker image inspect -f "{{json .Config.Entrypoint}}" "$1")" = "[\"/app/bin/konbini\"]" ]' _ "$image"
check "config: the default command is serve" sh -c '[ "$(docker image inspect -f "{{json .Config.Cmd}}" "$1")" = "[\"serve\"]" ]' _ "$image"
label_set() {
  value=$(docker image inspect -f "{{index .Config.Labels \"$1\"}}" "$image" 2>&1)
  echo "$1=$value"
  [ -n "$value" ] && [ "$value" != "<no value>" ]
}
check "config: label org.opencontainers.image.revision is not empty" label_set org.opencontainers.image.revision
check "config: label org.opencontainers.image.version is not empty" label_set org.opencontainers.image.version
check "config: label org.opencontainers.image.created is not empty" label_set org.opencontainers.image.created

### 5. The launcher forwards --help and --version.
run_to help "$image" --help
check "launcher: --help exits 0" [ "$status" = 0 ]
check "launcher: --help prints Konbini's help" sh -c 'grep -q -i "konbini" "$1" && grep -q "serve" "$1" && grep -q "migrate" "$1"' _ "$tmp/help.out"
run_to version "$image" --version
check "launcher: --version exits 0 and prints something" sh -c '[ "$1" = 0 ] && [ -s "$2" ]' _ "$status" "$tmp/version.out"
check "version: the binary is of the profile $profile" grep -qx "profile: $profile" "$tmp/version.out"
label_value() { docker image inspect -f "{{index .Config.Labels \"$1\"}}" "$image" 2>&1; }
# The binary's revision: line is the revision the image's label names.
revision_matches_label() {
  from_binary=$(sed -n 's/^revision: //p' "$tmp/version.out")
  from_label=$(label_value org.opencontainers.image.revision)
  echo "binary: ${from_binary:-none}"; echo "label:  $from_label"
  [ -n "$from_binary" ] && [ "$from_binary" = "$from_label" ]
}
check "version: the binary's revision equals the image's revision label" revision_matches_label
version_matches_label() {
  from_binary=$(sed -n '1s/^konbini //p' "$tmp/version.out")
  from_label=$(label_value org.opencontainers.image.version)
  echo "binary: ${from_binary:-none}"; echo "label:  $from_label"
  [ -n "$from_binary" ] && [ "$from_binary" = "$from_label" ]
}
check "version: the binary's version equals the image's version label" version_matches_label
if [ -n "$revision_arg" ]; then
  revision_is_given() {
    from_binary=$(sed -n 's/^revision: //p' "$tmp/version.out")
    from_label=$(label_value org.opencontainers.image.revision)
    echo "given:  $revision_arg"; echo "binary: ${from_binary:-none}"; echo "label:  $from_label"
    [ "$from_binary" = "$revision_arg" ] && [ "$from_label" = "$revision_arg" ]
  }
  check "version: the binary and the label both report the given revision" revision_is_given
fi

### 6. A full run.
# random_hex N: N random octets as hexadecimal text.
random_hex() { od -An -N"$1" -tx1 /dev/urandom | tr -d ' \n'; }
# put_secret NAME: standard input into the file NAME of the volume, of mode 600 and of the image's user. A
# file of the host would be the host user's, and the application could not read it.
put_secret() {
  new_name "put-$1"
  docker run -i --name "$cname" -v "$volume:/app/data" --entrypoint sh "$image" \
    -c 'umask 077 && cat >"/app/data/$0"' "$1"
}
if [ "$profile" = full ]; then
  # Each is in no argument and no environment; on the host it is in a file of mode 600.
  umask_before=$(umask)
  umask 077
  random_hex 32 >"$tmp/session-key"
  random_hex 32 >"$tmp/token-key"
  echo blocklisted-password >"$tmp/blocklist"
  password=smoke-$(random_hex 16)
  printf '%s\n' "$password" >"$tmp/password"
  umask "$umask_before"
  for secret in session-key token-key blocklist password; do
    # eval, so that the redirection is of put_secret and not of check
    check "secrets: the file $secret is written" eval 'put_secret "$secret" <"$tmp/$secret"'
  done
fi
for owner in $owners; do
  run_to "migrate-$owner" -v "$volume:/app/data" $settings "$image" migrate "$owner"
  check "run: migrate $owner in a container succeeds" [ "$status" = 0 ]
done
if [ "$profile" = full ]; then
  # The first hash: libargon2 is found where the image has it, or this fails.
  run_to create-admin -v "$volume:/app/data" $settings "$image" \
    create-admin --login-name ada --password-ref file:/app/data/password
  create_admin_ok() { cat "$tmp/create-admin.out" "$tmp/create-admin.err"; [ "$status" = 0 ]; }
  check "run: create-admin in a container succeeds" create_admin_ok
  run_to remove-password -v "$volume:/app/data" --entrypoint sh "$image" -c \
    '[ "$(stat -c "%a %u" /app/data/password)" = "600 10001" ] && rm /app/data/password && [ ! -e /app/data/password ]'
  check "run: the password's file was of mode 600, and is removed" [ "$status" = 0 ]
fi
# -i: with the launcher's redirect missing, process 1 would read a pipe.
start main -i -v "$volume:/app/data" $settings -p 127.0.0.1::5000 \
  --health-interval 1s --health-timeout 3s --health-retries 3 "$image"
main=$cname
check "run: ready on /health/ready from the host" wait_code "$main" 5000 /health/ready 200 "$ready_wait"
check "run: GET /health is 200" wait_code "$main" 5000 /health 200 5
check "run: Docker's health status becomes healthy" wait_health "$main" healthy "$health_wait"
check "run: process 1 is the binary, not a shell" sh -c '[ "$(docker exec "$1" readlink /proc/1/exe)" = /app/libexec/konbini ]' _ "$main"
check "run: process 1 reads standard input from /dev/null" sh -c '[ "$(docker exec "$1" readlink /proc/1/fd/0)" = /dev/null ]' _ "$main"
check "run: standard output holds only JSON events" only_json "$main"
if [ "$profile" = spine ]; then
backup_beside() { docker exec "$main" /app/bin/konbini backup spine-store /app/data/b.db </dev/null; }
check "run: backup beside the running serve succeeds" backup_beside
manifest_names_sqlite() {
  docker exec "$main" cat /app/data/b.db.manifest.json | tee "$tmp/manifest"
  grep -q "\"sqlite_version\" *: *\"$sqlite_version\"" "$tmp/manifest"
}
check "run: the manifest names SQLite $sqlite_version" manifest_names_sqlite
else
# One sign-in, which is one hash, and one call that needs it. What is secret goes to curl in files.
main_url=http://127.0.0.1:$(host_port "$main" 5000)
printf '{"login_name":"ada","password":"%s"}' "$password" >"$tmp/sign-in"
sign_in() {
  got=$(curl -s -o "$tmp/session" -D "$tmp/session-headers" -w '%{http_code}' --max-time 30 \
          -H 'Content-Type: application/json' --data-binary "@$tmp/sign-in" \
          "$main_url/api/v1/accounts/sessions")
  echo "the sign-in answered $got"
  [ "$got" = 201 ]
}
check "run: the administrator signs in" sign_in
session=$(tr -d '\r' <"$tmp/session-headers" |
  sed -n 's/^[Ss]et-[Cc]ookie: __Host-konbini_session=\([^;]*\);.*/\1/p')
check "run: the sign-in gives a session" [ -n "$session" ]
printf 'Cookie: __Host-konbini_session=%s\n' "$session" >"$tmp/cookie"
# called CODE [CURL-OPTION ...]: GET /me answers CODE; its body is $tmp/me.
called() {
  wanted=$1; shift
  got=$(curl -s -o "$tmp/me" -w '%{http_code}' --max-time 30 "$@" "$main_url/api/v1/accounts/me")
  echo "GET /me answered $got"
  [ "$got" = "$wanted" ]
}
check "run: a protected call without the session is 401" called 401
check "run: a protected call with the session is 200" called 200 -H "@$tmp/cookie"
check "run: it names the administrator" grep -q '"login_name":"ada"' "$tmp/me"
maps_argon2() { docker exec "$main" cat /proc/1/maps | grep -F /app/lib/libargon2.so.1; }
check "run: the libargon2 in use is the image's" maps_argon2
printf '%s\n' "$password" "${session:-no-session}" >"$tmp/canaries"
no_secret_logged() { docker logs "$main" >"$tmp/logged" 2>&1; [ -s "$tmp/logged" ] && ! grep -q -F -f "$tmp/canaries" "$tmp/logged"; }
check "run: no secret is logged" no_secret_logged
check "run: still ready" wait_code "$main" 5000 /health/ready 200 5
fi
stop_and_wait "$main"
check "run: it was running when docker stop sent SIGTERM" [ "$stopped_before" = 0 ]
check "run: docker stop ends it within the stop timeout" [ "$stop_seconds" -lt "$stop_wait" ]
check "run: it exits 0 on SIGTERM" equals "$exit_code" 0
check "run: the log holds the stopped event" logs_have "$main" '"event":"application_stopped"'

# What follows is of the launcher and the probe, the same files in every image: spine's shows it.
if [ "$profile" = full ]; then
  ctx=
  printf 'docker-smoke: %s passed, %s failed\n' "$pass" "$fail"
  [ "$fail" = 0 ]
  exit
fi

### 7. The launcher passes the heap size.
start heap -v "$volume:/app/data" -e "$dbvar" -e KONBINI_APPLICATION_RUNTIME_HEAP_MB=512 -p 127.0.0.1::5000 "$image"
heap=$cname
check "heap: 512 through the launcher becomes ready" wait_code "$heap" 5000 /health/ready 200 "$ready_wait"
docker stop -t "$stop_wait" "$heap" >/dev/null 2>&1

start bypass -v "$volume:/app/data" -e "$dbvar" -e KONBINI_APPLICATION_RUNTIME_HEAP_MB=512 \
  --entrypoint /app/libexec/konbini "$image" serve
bypass=$cname
check "heap: bypassing the launcher ends by itself" wait_exit "$bypass" 30
check "heap: bypassing the launcher exits nonzero" sh -c '[ -n "$1" ] && [ "$1" != 0 ]' _ "$exit_code"
check "heap: bypassing the launcher logs heap_mismatch" logs_have "$bypass" '"event":"heap_mismatch"'

# configuration_invalid is the event of serve-test.sh's invalid configuration.
# 30 digits: a runtime would crash on it; 255 and 16385 are one outside the range.
for value in abc 100 123456789012345678901234567890 255 16385; do
  start "heap-$value" -v "$volume:/app/data" -e "$dbvar" -e KONBINI_APPLICATION_RUNTIME_HEAP_MB=$value "$image"
  bad_heap=$cname
  check "heap $value: the container ends by itself" wait_exit "$bad_heap" 30
  check "heap $value: it exits 1" equals "$exit_code" 1
  check "heap $value: it logs configuration_invalid" logs_have "$bad_heap" '"event":"configuration_invalid"'
  check "heap $value: no debugger, backtrace or crash on any output" no_crash "$bad_heap"
  check "heap $value: standard output holds only JSON events" only_json "$bad_heap"
done

### 7b. The health probe asks liveness, and only a 200 is healthy.
# (i) With the request pool saturated /health/ready is 503 but /health is 200,
# so the probe passes. serve-test.sh saturates the pool the same way.
start sat -v "$volume:/app/data" -e "$dbvar" -p 127.0.0.1::5000 \
  -e KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true \
  -e KONBINI_SPINE_STORE_DATABASE_POOL_SIZE=1 -e KONBINI_SPINE_STORE_TEST_HOLD_CONNECTION_MS=20000 "$image"
sat=$cname
check "probe: the saturating container becomes ready" wait_code "$sat" 5000 /health/ready 200 "$ready_wait"
sat_port=$(host_port "$sat" 5000)
curl -s -o /dev/null --max-time 30 "http://127.0.0.1:$sat_port/api/v1/spine-store/hold-connection" >/dev/null 2>&1 &
hold_pid=$!
check "probe: the held request makes /health/ready 503" wait_code "$sat" 5000 /health/ready 503 10
sat_probe() {
  docker exec "$sat" /app/bin/healthcheck </dev/null; rc=$?
  echo "healthcheck exit status: $rc; /health/ready is now $(http_code "$sat_port" /health/ready); /health is $(http_code "$sat_port" /health)"
  [ "$rc" = 0 ] && [ "$(http_code "$sat_port" /health/ready)" = 503 ]
}
check "probe: with /health/ready at 503 the probe still exits 0" sat_probe
kill "$hold_pid" 2>/dev/null; wait "$hold_pid" 2>/dev/null
docker stop -t "$stop_wait" "$sat" >/dev/null 2>&1

# (ii) Stub listeners on 127.0.0.1:5000 in a container of the image, written
# with the perl of the base image (perl-base has IO::Socket::INET). `timeout`
# bounds a probe that never gives up, and counts as a failure. A stub reads the
# whole request before it answers, so the probe's write cannot meet a closed socket.
stub_serves() {  # BODY: perl run for each accepted connection $c
  printf '%s' 'use IO::Socket::INET; $SIG{PIPE}="IGNORE";
    $s = IO::Socket::INET->new(Listen => 5, LocalAddr => "127.0.0.1", LocalPort => 5000, ReuseAddr => 1) or die "no listener: $!";
    while ($c = $s->accept) { $c->autoflush(1); while (defined($l = <$c>) && $l !~ /^\r?$/) {} '"$1"' }'
}
probe_against() {  # LABEL PERL-BODY: $tmp/LABEL.out holds "exit=N seconds=S"
  stub=$(stub_serves "$2")
  run_to "$1" --entrypoint bash -e STUB="$stub" "$image" -c '
    perl -e "$STUB" &
    n=0
    until (exec 3<>/dev/tcp/127.0.0.1/5000) 2>/dev/null; do
      n=$((n + 1)); [ "$n" -lt 100 ] || { echo "the stub never listened"; exit 3; }; sleep 0.1
    done
    begin=$(date +%s)
    timeout 15 /app/bin/healthcheck; rc=$?
    echo "exit=$rc seconds=$(($(date +%s) - begin))"'
}
# probe_is LABEL EXIT MAX-SECONDS
probe_is() {
  cat "$tmp/$1.out" "$tmp/$1.err"
  got_exit=$(sed -n 's/^exit=\([0-9]*\) .*/\1/p' "$tmp/$1.out")
  got_seconds=$(sed -n 's/^exit=[0-9]* seconds=\([0-9]*\)$/\1/p' "$tmp/$1.out")
  [ "$got_exit" = "$2" ] && [ -n "$got_seconds" ] && [ "$got_seconds" -le "$3" ]
}
probe_against stub-200 'print $c "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"; close $c;'
check "probe: a stub answering 200 makes it exit 0 (the stub works)" probe_is stub-200 0 5
probe_against stub-503 'print $c "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 0\r\n\r\n"; close $c;'
check "probe: a stub answering 503 makes it exit 1" probe_is stub-503 1 5
probe_against stub-mute 'push @held, $c;'
check "probe: a stub that never answers makes it exit 1 within 6 seconds" probe_is stub-mute 1 6

### 8. The health probe's port is fixed at 5000 (deliberate, documented).
start port -v "$volume:/app/data" -e "$dbvar" -e KONBINI_APPLICATION_LISTENER_PORT=5001 -p 127.0.0.1::5001 \
  --health-interval 1s --health-timeout 3s --health-retries 2 "$image"
port=$cname
check "port 5001: ready on 5001 from the host" wait_code "$port" 5001 /health/ready 200 "$ready_wait"
check "port 5001: Docker's health status becomes unhealthy (the probe asks 5000)" wait_health "$port" unhealthy "$health_wait"

ctx=
printf 'docker-smoke: %s passed, %s failed\n' "$pass" "$fail"
[ "$fail" = 0 ]
