#!/bin/sh
# Host-side tests for scripts/docker-env. Nothing here runs Docker: every
# case sets DOCKER_ENV_DRY_RUN=1, under which the launcher prints the docker
# command it would exec, one argument per line. Checks name themselves, and
# the exit status is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
launcher=$root/scripts/docker-env
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
pass=0
fail=0

ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; }
check() { name=$1; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }
has()   { grep -Fxq -- "$1" "$tmp/out"; }
lacks() { ! grep -Fq -- "$1" "$tmp/out"; }
lines() { sed -n "$1" "$tmp/out" | tr '\n' '|'; }
tail_lines() { tail -n "$1" "$tmp/out" | tr '\n' '|'; }
# after FLAG: the line that follows the line FLAG.
after() { awk -v flag="$1" 'seen { print; exit } $0 == flag { seen = 1 }' "$tmp/out"; }

# The fake HOME holds the kinds of credential a developer's HOME does. The
# container must receive none of them.
home="$tmp/fake hôme"
mkdir -p "$home/.ssh" "$home/.docker"
: >"$home/.ssh/id_ed25519"

# run [VAR=value...] LAUNCHER [ARG...], from $cwd in a scrubbed environment.
cwd=$root
run() {
  status=999
  ( cd "$cwd" && env -i HOME="$home" PATH="$PATH" DOCKER_ENV_DRY_RUN=1 \
      SSH_AUTH_SOCK="$home/ssh-agent.sock" "$@" ) >"$tmp/out" 2>"$tmp/err" </dev/null
  status=$?
}

image=$(sh "$root/scripts/docker-image.sh" toolchain-tag)

# T1: no arguments means a bash in the toolchain image.
run "$launcher"
check "T1 no-args exits 0" [ "$status" -eq 0 ]
check "T1 runs docker run" [ "$(lines 1,2p)" = "docker|run|" ]
check "T1 the container is removed afterwards" has --rm
check "T1 the command is not process 1" has --init
check "T1 the image is the toolchain stage's, by its key" [ "$(tail_lines 2)" = "$image|bash|" ]

# T2: arguments pass through verbatim, spaces and dollars included.
run "$launcher" make "a b" '$HOME'
check "T2 args pass through verbatim" [ "$(tail_lines 4)" = "$image|make|a b|\$HOME|" ]

# T3: the checkout is the one thing mounted, and the work happens in it.
check "T3 the checkout is mounted at /work" [ "$(after --volume)" = "$root:/work" ]
check "T3 one mount" [ "$(grep -Fxc -- --volume "$tmp/out")" -eq 1 ]
check "T3 no --mount" lacks "--mount"
check "T3 the working directory is /work" [ "$(after --workdir)" = /work ]
check "T3 nothing from HOME" lacks "$home"
check "T3 no agent socket" lacks "SSH_AUTH_SOCK"
check "T3 not privileged" lacks "--privileged"
check "T3 no host network" lacks "host"

# T4: files belong to whoever ran it, and compiled files stay in the checkout.
check "T4 runs as the host's user" [ "$(after --user)" = "$(id -u):$(id -g)" ]
check "T4 HOME is inside the checkout" has HOME=/work/.docker-env/home
check "T4 the fasl cache is inside the checkout" has XDG_CACHE_HOME=/work/.docker-env/cache

# T5: IPv6 is on for the container's interface, or ::1 does not resolve.
check "T5 IPv6 on the interface" \
  [ "$(after --network)" = 'name=bridge,"driver-opt=com.docker.network.endpoint.sysctls=net.ipv6.conf.IFNAME.disable_ipv6=0"' ]

# T6: no terminal is passed on when there is none (a script must not block).
check "T6 no --tty without a terminal" lacks "--tty"

# T7: refuse inside the Guix container, which has no Docker.
run GUIX_ENVIRONMENT=/gnu/store/fake-profile "$launcher" make doctor
check "T7 in Guix: exit 2" [ "$status" -eq 2 ]
check "T7 in Guix: prints no command" [ ! -s "$tmp/out" ]

# T8: launched by relative path from a subdirectory, the checkout's root is
# still what is mounted.
cwd=$root/scripts
run ../scripts/docker-env make doctor
cwd=$root
check "T8 subdirectory: exits 0" [ "$status" -eq 0 ]
check "T8 subdirectory: mounts the root" [ "$(after --volume)" = "$root:/work" ]

# T9: the state directory is ignored by git and kept out of image builds.
check "T9 .docker-env is in .gitignore" grep -Fxq /.docker-env/ "$root/.gitignore"
check "T9 .docker-env is in .dockerignore" grep -Fxq .docker-env "$root/.dockerignore"

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
