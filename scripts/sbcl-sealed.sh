#!/bin/sh
# The one supported way into SBCL (ADR 0002, "Sealed source registry").
# Make, CI, container builds and scripts all start Lisp through this file.
#
#   scripts/sbcl-sealed.sh [SBCL toplevel option...]
#
# It starts SBCL without the system and user init files, and gives ASDF a
# source registry of five roots that ignores every inherited configuration:
#
#   ocicl/       the vendored libraries, recursively, first
#   ./           the repository root itself, for konbini.product.asd
#   apps/        recursively
#   services/    recursively
#   libraries/   recursively
#
# The registry is exported as CL_SOURCE_REGISTRY, so a child SBCL is sealed
# the same way. In that syntax a double slash means "recursively", and the
# absence of an empty entry means "inherit nothing". ASDF itself also
# searches SBCL's own directory, ahead of these five, for the contribs
# (sb-posix and the like); `make verify-sealed` allows those and nothing
# else from there.
#
# Compiled files go to ASDF's user cache and nowhere an inherited
# configuration names: ASDF_OUTPUT_TRANSLATIONS is replaced as well.
#
# It also sets the development and test compiler policy (AGENTS.md,
# "Compiler policy"). This is the one place the policy is set: no source
# file declaims one, and every fasl in the cache is compiled under it. It is
# an --eval and not a loaded file because LOAD restores the policy when the
# file ends. DEBUG stays at 2: above it SBCL stops merging tail calls.
# The tail-call tests of konbini.lib.test-support fail if the policy in
# force is not the one this file announces.
#
#   scripts/sbcl-sealed.sh --production [SBCL toplevel option...]
#
# With --production as the first argument, this is the build entry point of
# `make build`: it sets the production policy instead, (speed 3) (safety 1)
# (debug 0); it compiles into build/cache/<policy>/ and never into the user
# cache, so no fasl of one policy is loaded under another, a production
# policy that was since changed included; and it starts SBCL
# with a heap of 1024 MiB, which is the size a saved executable keeps
# (ADR 0015, "Heap size").
#
# In both modes it pushes :hunchentoot-no-ssl onto *features* before anything
# is loaded, so Hunchentoot is compiled without OpenSSL and CL+SSL is never
# loaded: the reverse proxy terminates TLS (ADR 0015, "HTTP server").
#
# SEALED_POLICY is exported as "development" or "production" for the child.
# Only test code reads it.
#
# SBCL names the binary to run; it defaults to the sbcl on PATH.
set -eu

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)

case $root in
  *:*) printf 'sbcl-sealed: the repository path contains a colon, which CL_SOURCE_REGISTRY cannot hold: %s\n' "$root" >&2
       exit 2 ;;
esac

CL_SOURCE_REGISTRY="$root/ocicl//:$root/:$root/apps//:$root/services//:$root/libraries//"
export CL_SOURCE_REGISTRY

if [ "${1:-}" = --production ]; then
  shift
  case $root in
    *[\"\\]*) printf 'sbcl-sealed: the repository path contains a quote or a backslash, which the build cache setting cannot hold: %s\n' "$root" >&2
              exit 2 ;;
  esac
  # The policy is written once: the cache directory is named after it.
  production_policy='(speed 3) (safety 1) (debug 0)'
  # The exception below is part of the name, so a fasl of Jzon compiled
  # before it existed is not reused.
  policy_name=$(printf '%s' "$production_policy" | tr -d '()' | tr ' ' '-')-jzon-speed-2
  # The one exception: Jzon is compiled at speed 2. SBCL 2.6.4 at speed 3
  # miscompiles its number reader (an inlined 64-bit multiply in
  # eisel-lemire.lisp), so that 0.1 is read as 0.0625; at speed 2 it is
  # right. T20 of scripts/tests/sbcl-sealed-test.sh and the JSON tests of
  # `make test-production` fail without it (FL-JSN-02). The other
  # qualities stay as the policy has them.
  jzon_exception='(defmethod asdf:perform :around ((operation asdf:compile-op) (component asdf:cl-source-file)) (if (string= "com.inuoe.jzon" (asdf:primary-system-name (asdf:component-system component))) (with-compilation-unit (:policy (quote (optimize (speed 2))))  (call-next-method)) (call-next-method)))'
  SEALED_POLICY=production
  ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t (\"$root/build/cache/$policy_name/\" :implementation)) :ignore-inherited-configuration)"
  export SEALED_POLICY ASDF_OUTPUT_TRANSLATIONS
  exec "${SBCL:-sbcl}" --dynamic-space-size 1024 --noinform --no-sysinit --no-userinit \
    --eval '(require "asdf")' \
    --eval '(asdf:initialize-source-registry)' \
    --eval '(asdf:initialize-output-translations)' \
    --eval '(pushnew :hunchentoot-no-ssl *features*)' \
    --eval "(proclaim (quote (optimize $production_policy)))" \
    --eval "$jzon_exception" \
    "$@"
fi

SEALED_POLICY=development
ASDF_OUTPUT_TRANSLATIONS='(:output-translations :enable-user-cache :ignore-inherited-configuration)'
export SEALED_POLICY ASDF_OUTPUT_TRANSLATIONS

exec "${SBCL:-sbcl}" --noinform --no-sysinit --no-userinit \
  --eval '(require "asdf")' \
  --eval '(asdf:initialize-source-registry)' \
  --eval '(asdf:initialize-output-translations)' \
  --eval '(pushnew :hunchentoot-no-ssl *features*)' \
  --eval '(proclaim (quote (optimize (safety 3) (debug 2) (speed 0))))' \
  "$@"
