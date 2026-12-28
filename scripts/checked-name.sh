#!/bin/sh
# Refuse a value that is not a plain name, before a Makefile recipe uses it.
#
#   sh scripts/checked-name.sh system VALUE   a konbini.* ASDF system name
#   sh scripts/checked-name.sh spike VALUE    a directory name under spikes/
#   sh scripts/checked-name.sh profile VALUE  a build profile on the allowlist
#   sh scripts/checked-name.sh image-profile VALUE  a profile an image is built from
#
# Exit 0 when VALUE is acceptable; otherwise print why and exit 2. The whole
# value is matched, a newline included: `case` does not work line by line.
set -u

kind=${1:-}
value=${2:-}

refuse() {
  printf '%s\n' "$1" >&2
  exit 2
}

case $kind in
  system)
    # Lower-case letters, digits, dots and hyphens after konbini., with at
    # most one slash-qualified facet. TEST-COMMAND! applies the same rule.
    case $value in
      konbini.*) ;;
      *) refuse "test-system: SYSTEM must name a konbini.* system (make test-system SYSTEM=konbini.lib.test-support)" ;;
    esac
    case $value in
      *[!a-z0-9./-]*|*/*/*|*/|konbini./*)
        refuse "test-system: SYSTEM may hold only lower-case letters, digits, dots, hyphens and one slash" ;;
    esac
    ;;
  spike)
    case $value in
      ''|-*|*[!a-z0-9-]*)
        refuse "spike: NAME must be a spike's directory name: lower-case letters, digits and hyphens (make spike NAME=platform-facts)" ;;
    esac
    ;;
  profile)
    # The allowlist of ADR 0002, "Profile selection". scripts/profiles.lisp
    # holds the same names, and `make check-profile-names` holds the arm below
    # to them, letter for letter.
    case $value in
      spine|full) ;;
      *) refuse "PROFILE must be one of: spine, full (make build PROFILE=spine)" ;;
    esac
    ;;
  image-profile)
    # The profiles an image is built from: spine alone. `full` holds fakes
    # and has no image until it holds services (Phase 2 plan, decision 23).
    case $value in
      spine) ;;
      *) refuse "docker-smoke: PROFILE must be spine: no other profile has an image (make docker-smoke PROFILE=spine)" ;;
    esac
    ;;
  revision)
    # What the build may bake in as the source revision: empty (not told),
    # "unknown", or 7 to 64 lower-case hexadecimal digits.
    # KONBINI.APP:REVISION? applies the same rule to what is not empty.
    message="build: REVISION must be a commit id of 7 to 64 lower-case hexadecimal digits, or unknown"
    case $value in
      ''|unknown) ;;
      *[!0-9a-f]*) refuse "$message" ;;
      *) [ "${#value}" -ge 7 ] && [ "${#value}" -le 64 ] || refuse "$message" ;;
    esac
    ;;
  *)
    refuse "checked-name: unknown kind '$kind'"
    ;;
esac
