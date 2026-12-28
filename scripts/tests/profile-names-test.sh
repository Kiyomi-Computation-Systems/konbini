#!/bin/sh
# The two allowlists of ADR 0002, "Profile selection", are one: the names of
# the profile table of scripts/profiles.lisp, as Lisp gives them, and the
# `profile)` arm of scripts/checked-name.sh, which must be exactly the text
# those names make. `make check-profile-names` runs this.
#
#   SEALED=scripts/sbcl-sealed.sh sh scripts/tests/profile-names-test.sh
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root" || exit 1
sealed=${SEALED:-scripts/sbcl-sealed.sh}

fail() { printf 'FAIL %s\n' "$1" >&2; exit 1; }

names=$("$sealed" --non-interactive --load scripts/check-openapi.lisp \
          --end-toplevel-options --profile-names </dev/null) ||
  fail "the profile table could not be read"
[ -n "$names" ] || fail "the profile table names no profile"
pattern=$(printf '%s\n' "$names" | tr '\n' '|' | sed 's/|$//')
listed=$(printf '%s\n' "$names" | tr '\n' ',' | sed 's/,$//; s/,/, /g')
first=$(printf '%s\n' "$names" | head -n 1)

expected="  profile)
    case \$value in
      $pattern) ;;
      *) refuse \"PROFILE must be one of: $listed (make build PROFILE=$first)\" ;;
    esac
    ;;"
[ "$(grep -c '^ *profile[ |)]' scripts/checked-name.sh)" = 1 ] ||
  fail "checked-name.sh does not hold exactly one profile) arm"
found=$(sed -n '/^  profile)$/,/^    ;;$/p' scripts/checked-name.sh | grep -v '^ *#')
if [ "$found" != "$expected" ]; then
  printf '%s\n' "the table's names make:" "$expected" "checked-name.sh has:" "$found" >&2
  fail "the profile allowlists differ"
fi
printf 'ok   the two profile allowlists are equal: %s\n' "$listed"
