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
# tests/tail-call-tests.lisp in konbini.lib.test-support fails if this is
# not the policy in force. A production build will need its own policy and
# its own cache; none exists yet.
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

ASDF_OUTPUT_TRANSLATIONS='(:output-translations :enable-user-cache :ignore-inherited-configuration)'
export ASDF_OUTPUT_TRANSLATIONS

exec "${SBCL:-sbcl}" --noinform --no-sysinit --no-userinit \
  --eval '(require "asdf")' \
  --eval '(asdf:initialize-source-registry)' \
  --eval '(asdf:initialize-output-translations)' \
  --eval '(proclaim (quote (optimize (safety 3) (debug 2) (speed 0))))' \
  "$@"
