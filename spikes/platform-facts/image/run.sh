#!/bin/sh
# Build the spike's image and observe the binary in it. Run on a host with
# Docker, from anywhere, after `make deps` has restored ocicl/:
#
#   sh spikes/platform-facts/image/run.sh
#
# Writes spikes/platform-facts/out/image.<machine>.txt.
set -u
root=$(CDPATH='' cd -- "$(dirname -- "$0")/../../.." && pwd)
cd "$root"
[ -d ocicl ] || { echo "run.sh: no ocicl/ directory; run make deps first" >&2; exit 2; }
image=konbini-spike-platform-facts
volume=konbini-spike-platform-facts-$$
case $(uname -m) in
  x86_64) machine=x86-64 ;;
  aarch64) machine=arm64 ;;
  *) machine=$(uname -m) ;;
esac
out=spikes/platform-facts/out/image.$machine.txt

docker build -q -t "$image" -f spikes/platform-facts/image/Dockerfile . >/dev/null || {
  echo "run.sh: docker build failed" >&2; exit 1; }
docker volume create "$volume" >/dev/null

show() {     # show COMMAND...: print the command, its output and its status
  printf '\n$ %s\n' "$*"
  "$@" 2>&1
  printf '[exit status %s]\n' "$?"
}

{
  echo "== The image ($(uname -m), Docker $(docker version --format '{{.Server.Version}}'))"
  show docker image inspect "$image" --format 'user {{.Config.User}}, size {{.Size}} bytes'
  show docker run --rm --entrypoint sh "$image" -c \
    'for tool in sbcl gcc cc make; do command -v $tool || echo "no $tool"; done; ls /app /app/bin; ls /src 2>&1'

  echo; echo "== The binary as the non-root user, with the volume at /app/data"
  show docker run --rm -v "$volume:/app/data" "$image" facts /app/data
  show docker run --rm --entrypoint sh "$image" -c 'ldd /app/bin/probe'

  echo; echo "== Runtime options (ADR 0015, Heap size)"
  show docker run --rm -v "$volume:/app/data" "$image" --dynamic-space-size 512 facts /app/data
  show docker run --rm "$image" --help
  show docker run --rm "$image" --version
  show docker run --rm "$image" --core /nonexistent facts
  show docker run --rm "$image" --eval '(print 1)'
  show docker run --rm "$image" facts --no-such-directory

  for kind in lockf flock; do
    echo; echo "== Advisory lock ($kind) across two containers sharing a volume"
    holder=$(docker run -d -v "$volume:/app/data" "$image" lock "/app/data/probe.db.$kind.lock" "$kind" 60)
    sleep 1
    show docker logs "$holder"
    show docker run --rm -v "$volume:/app/data" "$image" lock "/app/data/probe.db.$kind.lock" "$kind" 0
    printf '\n$ docker kill (SIGKILL) the holder\n'
    docker kill "$holder" >/dev/null; docker wait "$holder" 2>/dev/null; docker rm "$holder" >/dev/null
    show docker run --rm -v "$volume:/app/data" "$image" lock "/app/data/probe.db.$kind.lock" "$kind" 0
  done
  show docker run --rm -v "$volume:/app/data" --entrypoint sh "$image" -c 'ls -ln /app/data'
} >"$out" 2>&1

docker volume rm "$volume" >/dev/null
echo "run.sh: wrote $out"
