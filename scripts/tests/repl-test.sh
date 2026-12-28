#!/bin/sh
# `make repl PROFILE=...` (ADR 0002, "Makefile"; CD-10): for every profile it
# starts a sealed REPL with the profile loaded, reads what it is given and
# ends with status 0 at the end of its input; a name that is no profile is
# refused before SBCL starts. `make check-repl` runs this, inside the
# container. Standard input is never a terminal.
#
#   MAKE=make sh scripts/tests/repl-test.sh
set -u

make=${MAKE:-make}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root" || exit 1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
fail=0
ok()    { printf 'ok   %s\n' "$1"; }
bad()   { fail=1; printf 'FAIL %s\n' "$1" >&2; tail -15 "$tmp/out" | sed 's/^/     /' >&2; echo >&2; }
check() { name=$1; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }

# The limit is for a REPL that waits for ever; a first compilation of the
# profile's systems fits in it many times over.
limit=${REPL_LIMIT_SECONDS:-300}

# A REPL that enters the debugger reads the rest of its input there and ends
# with status 0: the status alone says nothing.
no_debugger() { ! grep -q 'debugger invoked\|^Unhandled ' "$tmp/out"; }

profiles=$(sh scripts/profile-names.sh) || exit 1
for profile in $profiles; do
  package=KONBINI.APP.$(printf '%s' "$profile" | tr 'a-z' 'A-Z')
  # The first form asks the image what is loaded, the second that the REPL
  # still reads after it.
  printf '(format t "~&loaded: ~a ~a~%%" (asdf:component-loaded-p "konbini.app/%s") (package-name (find-package "%s")))\n(format t "~&read to the end~%%")\n' \
    "$profile" "$package" |
    PROFILE=$profile timeout -k 5 "$limit" "$make" --no-print-directory repl >"$tmp/out" 2>&1
  status=$?
  check "$profile: ends with status 0 at the end of input, never in the debugger (status $status)" \
    eval '[ "$status" = 0 ] && no_debugger'
  check "$profile: says it loaded the profile, and the image has it" eval \
    'grep -qx "repl: profile $profile loaded (konbini.app/$profile)" "$tmp/out" &&
     grep -q "loaded: T $package\$" "$tmp/out"'
  check "$profile: the REPL reads forms to the end of its input" grep -q 'read to the end$' "$tmp/out"
done

# What stands in for SBCL records that it was started. The documents are
# written already, so nothing else in the target starts it.
printf '#!/bin/sh\n: >"%s"\n' "$tmp/started" >"$tmp/sbcl"
chmod +x "$tmp/sbcl"
for bogus in nope 'spine; true' ''; do
  rm -f "$tmp/started"
  PROFILE=$bogus timeout -k 5 "$limit" "$make" --no-print-directory repl SBCL="$tmp/sbcl" \
    </dev/null >"$tmp/out" 2>&1
  status=$?
  check "'$bogus': refused" [ "$status" != 0 ]
  check "'$bogus': the refusal names the profiles" grep -q 'PROFILE must be one of: spine, full' "$tmp/out"
  check "'$bogus': SBCL was not started" [ ! -e "$tmp/started" ]
done

exit "$fail"
