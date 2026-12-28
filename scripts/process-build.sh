#!/bin/sh
# Build an executable for the process tests where no source tree remains
# (ADR 0002, "Standalone checks"):
#
#   sh scripts/process-build.sh PROFILE          writes build/konbini-PROFILE
#   sh scripts/process-build.sh --run COMMAND... runs COMMAND in such a copy
#
# The repository is copied to build/standalone-tree, the work is done there
# and the copy is removed, so every source path the executable records names a
# file that is not there. `make build PROFILE=...` by itself builds in the
# tree, as before; the check-* targets that run an executable come here.
#
# The copy's fasl cache is kept in build/standalone-cache, at the same paths
# each time, so a second build compiles only what changed. It must never give
# an executable of older sources:
# - the copy is made anew from the tree each time, with the tree's times;
# - a manifest of digests says what the cache was compiled from. A Lisp source
#   under apps/, libraries/ or services/ that differs from it loses its fasl, so
#   that it is compiled whatever time it carries;
# - any other difference, a file added or removed included, discards the cache.
# So no fasl in the copy is of another content than the manifest of this copy
# names, and the cache is kept however the work ended.
set -eu

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
tree=$root/build/standalone-tree
kept=$root/build/standalone-cache

case ${1:-} in
  --run) shift; profile= ;;
  *) profile=${1:-}
     sh "$root/scripts/checked-name.sh" profile "$profile" ;;
esac

now=$tree/build/manifest
# keep: move the copy's cache aside, with the manifest of what it came from.
keep() {
  if [ -d "$tree/build/cache" ] && [ -s "$now" ]; then
    rm -rf "$kept"
    mkdir -p "$kept"
    mv "$tree/build/cache" "$kept/fasl"
    mv "$now" "$kept/manifest"
  fi
}
trap 'keep; rm -rf "$tree"' EXIT
trap 'exit 130' INT TERM
rm -rf "$tree"
mkdir -p "$tree/build/openapi"
[ -z "$profile" ] || rm -f "$root/build/konbini-$profile"
for entry in Makefile konbini.product.asd ocicl.csv scripts apps libraries services ocicl; do
  if [ -e "$root/$entry" ]; then cp -pR "$root/$entry" "$tree/"; fi
done
# The JSON `make openapi-sources` wrote, one directory for each place a source
# stands; not the composed documents beside them, which no system reads. The
# stamp is newer than the copied sources, so the copy does not make them again.
for directory in "$root"/build/openapi/*/; do
  if [ -d "$directory" ]; then cp -pR "${directory%/}" "$tree/build/openapi/"; fi
done
touch "$tree/build/openapi/.stamp"

(cd "$tree" && find . -type f ! -name '*.fasl' ! -path ./build/manifest ! -path ./build/openapi/.stamp -print0 |
   LC_ALL=C sort -z | xargs -0 sha256sum) >"$now"

if [ -d "$kept/fasl" ] && [ -f "$kept/manifest" ]; then
  # Print each Lisp source that changed, or "cold" for any other difference.
  awk 'function path() { return substr($0, 67) }
       NR == FNR { before[path()] = $1; next }
       { p = path()
         if (!(p in before)) print "cold"
         else if (before[p] != $1)
           print (p ~ /^\.\/(apps|libraries|services)\/.*\.lisp$/ ? p : "cold")
         delete before[p] }
       END { for (p in before) print "cold" }' "$kept/manifest" "$now" >"$tree/build/changed"
  if ! grep -qx cold "$tree/build/changed"; then
    mv "$kept/fasl" "$tree/build/cache"
    # A changed source has its fasl removed: a file's time holds whole seconds,
    # so a source written in the second its fasl was is not seen as newer.
    while IFS= read -r changed; do
      stem=${changed#./}
      find "$tree/build/cache" -type f -path "*$tree/${stem%.lisp}.fasl" -exec rm -f {} +
    done <"$tree/build/changed"
  fi
fi
if [ -n "$profile" ]; then
  PROFILE=$profile ${MAKE:-make} -C "$tree" --no-print-directory build </dev/null
  mv "$tree/build/konbini-$profile" "$root/build/konbini-$profile"
else
  (cd "$tree" && "$@")
fi
