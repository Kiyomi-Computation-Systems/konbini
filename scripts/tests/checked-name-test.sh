#!/bin/sh
# Tests for scripts/checked-name.sh, which stands between a Make variable
# and a recipe. Needs no SBCL. Checks name themselves, and the exit status
# is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
pass=0
fail=0
newline='
'

accepts() {
  if sh "$root/scripts/checked-name.sh" "$1" "$2" 2>/dev/null; then
    pass=$((pass + 1)); printf 'ok   %s accepts %s\n' "$1" "$2"
  else
    fail=$((fail + 1)); printf 'FAIL %s should accept %s\n' "$1" "$2" >&2
  fi
}
refuses() {
  sh "$root/scripts/checked-name.sh" "$1" "$2" 2>/dev/null
  if [ $? -eq 2 ]; then
    pass=$((pass + 1)); printf 'ok   %s refuses a bad value\n' "$1"
  else
    fail=$((fail + 1)); printf 'FAIL %s should refuse: %s\n' "$1" "$2" >&2
  fi
}

accepts profile spine
accepts profile full
refuses profile ''
refuses profile nope
refuses profile 'full spine'
refuses profile 'spine|full'
refuses profile Spine
refuses profile 'spine '
refuses profile "spine${newline}"
refuses profile "${newline}spine"
refuses profile 'spine"; touch pwned; echo "'
refuses profile 'konbini.app/spine'
refuses profile '../spine'

# Both profiles have an image, that of full unreleased (Phase 3 plan, decision
# 29): docker-smoke takes its profile through this kind.
accepts image-profile spine
accepts image-profile full
refuses image-profile ''
refuses image-profile nope
refuses image-profile 'spine|full'
refuses image-profile "full${newline}"
accepts revision ''
accepts revision unknown
accepts revision abcdef0
accepts revision 0123456789abcdef0123456789abcdef01234567
accepts revision aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
refuses revision abcdef
refuses revision ABCDEF0
refuses revision abcdefg
refuses revision 'abcdef0 '
refuses revision "abcdef0${newline}"
refuses revision aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
refuses revision 'abcdef0"; touch pwned; echo "'
refuses revision Unknown
accepts system konbini.product
accepts system konbini.lib.test-support
accepts system konbini.lib.test-support/tests
accepts system konbini.service.akaibu/http
refuses system ''
refuses system alexandria
refuses system konbini
refuses system Konbini.lib.config
refuses system konbini.lib.Config
refuses system 'konbini.lib.config" </dev/null; exit 0; "'
refuses system 'konbini.lib.config; touch pwned'
refuses system 'konbini.lib.$(touch pwned)'
refuses system 'konbini.lib.config extra'
refuses system konbini.lib.a/b/c
refuses system konbini.lib.a/
refuses system konbini./tests
refuses system "konbini.lib.config${newline}alexandria"
refuses system "alexandria${newline}konbini.lib.config"

accepts spike platform-facts
accepts spike lease-decisions
accepts spike 2-table-checker
refuses spike ''
refuses spike ../scripts
refuses spike a/b
refuses spike -n
refuses spike Platform
refuses spike 'x"; touch pwned; echo "'
refuses spike "platform-facts${newline}x"

refuses other konbini.product

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
