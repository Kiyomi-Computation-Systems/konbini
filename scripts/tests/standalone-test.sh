#!/bin/sh
# "Standalone checks" of ADR 0002 for a built executable: it boots without the
# repository source or the ocicl/ tree, and boot does no ASDF discovery and
# compiles no Lisp source. `make check-standalone` runs this, inside the
# container, on the executables scripts/process-build.sh built, for every
# profile or for the profiles given:
#
#   standalone-test.sh [PROFILE...]
#
# The executables were built in build/standalone-tree, which is gone. Here that
# tree is made again of named pipes, one for every file it held, its fasl files
# included, and more stand where ASDF reads its configuration. A process that
# opens one of them for reading waits for a writer that never comes: so a load,
# a look for a system or an open of a source hangs it, also where the failure
# would be swallowed. Beside that, the process runs with an empty home and
# cache, in which no file may appear, has no child when looked at, and holds no
# source or fasl file open or mapped once it is ready. Its PATH holds only
# stand-ins for the programs a build or a discovery would call, which record
# that they ran.
#
# What this does not show. No tool here traces system calls (the container has
# no strace and no bwrap), so two things pass unseen: a form compiled in memory
# at start, (compile nil ...), which reads and writes no file; and a child that
# starts and ends between two looks, which are about 10 ms apart, unless it is
# a program looked up in PATH by one of the stand-ins' names. This
# repository itself stays readable by its absolute path, which the executables
# never recorded, and the system's own /etc/common-lisp is not covered.
PORT_BASE=16000
asked=$*
# serve-lib.sh reads its first argument as an executable; here the arguments
# are profiles.
set -- -
. "$(dirname -- "$0")/serve-lib.sh"
profiles=${asked:-$(sh "$root/scripts/profile-names.sh")}
[ -n "$profiles" ] || { echo "standalone-test: no profile" >&2; exit 2; }
tree=$root/build/standalone-tree
kept=$root/build/standalone-cache

check "the tree the executables were built in is gone" [ ! -e "$tree" ]
[ -e "$tree" ] && exit 1
[ -s "$kept/manifest" ] || { echo "standalone-test: no manifest of a build (make check-standalone)" >&2; exit 1; }
trap 'rm -rf "$tree"; cleanup' EXIT

# trap_paths: the paths of the files the tree held, one a line.
trap_paths() {
  sed -n "s|^[0-9a-f]*  \./|$tree/|p" "$kept/manifest"
  (cd "$kept/fasl" && find . -type f) | sed "s|^\./|$tree/build/cache/|"
}
trap_paths >"$tmp/traps"
sed 's|/[^/]*$||' "$tmp/traps" | sort -u | xargs -d '\n' mkdir -p || exit 1
xargs -d '\n' mkfifo <"$tmp/traps" || exit 1

# config_traps: named pipes wherever ASDF looks for its configuration under
# $dir/home and $dir/xdg.
config_traps() {
  for config in "$dir/home/.config/common-lisp" "$dir/xdg/common-lisp"; do
    mkdir -p "$config/source-registry.conf.d" "$config/asdf-output-translations.conf.d"
    mkfifo "$config/source-registry.conf" "$config/asdf-output-translations.conf" \
      "$config/source-registry.conf.d/trap.conf" \
      "$config/asdf-output-translations.conf.d/trap.conf"
  done
}

# path_traps: the stand-ins of $dir/path, each of which writes its name to
# $dir/ran.
path_traps() {
  mkdir "$dir/path"
  for name in sh bash env git sbcl ocicl cc gcc ld ldconfig uname hostname cat ls; do
    printf '#!/bin/sh\necho %s >>"%s"\n' "$name" "$dir/ran" >"$dir/path/$name"
    chmod +x "$dir/path/$name"
  done
}

# run PREFIX ARGUMENT...: replace this shell with the executable, under the
# command PREFIX, in an empty directory, with an empty home and cache and
# nothing of this environment but the loader's path to the native libraries.
run() {
  prefix=$1; shift
  cd "$dir/empty" || exit 99
  # a variable of another profile's service would be refused as unknown
  case $profile in
    spine) databases="KONBINI_SPINE_STORE_DATABASE_PATH=$dir/spine-store.db" ;;
    full) databases="KONBINI_KOSEKI_DATABASE_PATH=$dir/koseki.db
                     KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF=file:$dir/session-key
                     KONBINI_KOSEKI_SESSION_VERIFIER_KEY_LABEL=s1
                     KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF=file:$dir/token-key
                     KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL=t1
                     KONBINI_KOSEKI_PASSWORD_BLOCKLIST_REF=file:$dir/blocklist
                     KONBINI_FAKE_AKAIBU_DATABASE_PATH=$dir/akaibu.db" ;;
  esac
  # unquoted on purpose: no path here holds a space
  exec $prefix env -i PATH="$dir/path" "LD_LIBRARY_PATH=${LD_LIBRARY_PATH:-}" HOME="$dir/home" \
    XDG_CACHE_HOME="$dir/home/cache" XDG_CONFIG_DIRS="$dir/xdg" $databases \
    KONBINI_APPLICATION_LISTENER_PORT="$port" \
    KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true \
    KONBINI_APPLICATION_PUBLIC_ORIGIN="$KONBINI_APPLICATION_PUBLIC_ORIGIN" "$exe" "$@"
}
# command ARGUMENT...: one command to its end, within 30 seconds; status 124
# says it waited, as it does on one of the pipes.
command_of() {
  (run 'timeout -k 5 30' "$@") </dev/null >"$dir/out" 2>"$dir/err"
  status=$?
}
# holds TEXT: the executable holds TEXT, in one byte or four a character.
holds() { tr -d '\000' <"$exe" | LC_ALL=C grep -a -F -q -- "$1"; }
# watch_children: note every child $pid is seen with until $dir/ready is made.
watch_children() {
  while [ ! -e "$dir/ready" ] && kill -0 "$pid" 2>/dev/null; do
    cat /proc/"$pid"/task/*/children 2>/dev/null >>"$dir/children"
    sleep 0.01
  done
}
# source_files: the source and fasl files $pid holds open or mapped.
source_files() {
  { ls -l "/proc/$pid/fd" | sed -n 's/.* -> //p'
    awk 'NF > 5 { print $6 }' "/proc/$pid/maps"; } | grep -E '\.(lisp|asd|fasl)$'
}
# A process that has ended holds nothing and has no children: neither check
# may pass for it.
no_source_open() { kill -0 "$pid" 2>/dev/null && [ -z "$(source_files)" ]; }
no_children() {
  kill -0 "$pid" 2>/dev/null && [ ! -s "$dir/children" ] &&
    [ -z "$(cat /proc/"$pid"/task/*/children 2>/dev/null)" ]
}
no_files_in() { [ -z "$(find "$1" -type f)" ]; }

for profile in $profiles; do
  case $profile in
    spine) owners=spine-store ;;
    full) owners='koseki fake-akaibu' ;;
    *) bad "no case for the profile $profile"; continue ;;
  esac
  case=$((case + 1))
  dir=$tmp/case$case
  mkdir "$dir" "$dir/home" "$dir/empty"
  # Koseki's secrets, random, written by builtins: the case's references name them.
  printf '%s' "$(od -An -N32 -tx1 /dev/urandom | tr -d ' \n')" >"$dir/session-key"
  printf '%s' "$(od -An -N32 -tx1 /dev/urandom | tr -d ' \n')" >"$dir/token-key"
  printf 'blocklisted-canary\n' >"$dir/blocklist"
  : >"$dir/children"
  config_traps
  path_traps
  port=$((base + case))
  exe=$root/build/konbini-$profile
  check "$profile: built in the copy of the tree" holds "$tree/apps/"
  check "$profile: it records no source of the repository" no holds "$root/apps/"
  command_of --version
  check "$profile: --version exits 0 without the source (was $status)" [ "$status" = 0 ]
  check "$profile: --version names the profile" grep -qx "profile: $profile" "$dir/out"
  for service in $owners; do
    command_of migrate "$service"
    check "$profile: migrate $service exits 0 without the source (was $status)" [ "$status" = 0 ]
  done
  (run '' serve) <"$tmp/stdin" >"$dir/a.out" 2>"$dir/a.err" &
  pid=$!
  pids="$pids $pid"
  server=$pid
  server_port=$port
  watch_children &
  watcher=$!
  check "$profile: ready without the source" wait_code /health/ready 200 30
  : >"$dir/ready"
  wait "$watcher"
  show a
  check "$profile: no source or fasl file is open or mapped" no_source_open
  check "$profile: no child process is seen" no_children
  kill -TERM "$pid" 2>/dev/null
  wait_exit "$pid" 30
  show a
  check "$profile: it exits 0" [ "$status" = 0 ]
  check "$profile: only events on standard output" only_json "$dir/a.out"
  check "$profile: nothing on standard error" no test -s "$dir/a.err"
  check "$profile: no file was written in its home or cache" no_files_in "$dir/home"
  check "$profile: no file was written in its working directory" no_files_in "$dir/empty"
  check "$profile: no program of PATH was run" [ ! -e "$dir/ran" ]
done

printf 'standalone-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
