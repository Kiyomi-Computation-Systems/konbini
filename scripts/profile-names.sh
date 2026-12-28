#!/bin/sh
# Print the build profiles, one a line, for the scripts that must cover every
# one. They are the names of the `profile)` arm of scripts/checked-name.sh,
# which `make check-profile-names` holds equal to the table of
# scripts/profiles.lisp.
set -eu
names=$(sed -n '/^  profile)$/,/^    ;;$/s/^      \([a-z0-9|-]*\)) ;;$/\1/p' \
          "$(dirname -- "$0")/checked-name.sh" | tr '|' '\n')
[ -n "$names" ] || { echo "profile-names: no name found in checked-name.sh" >&2; exit 1; }
printf '%s\n' "$names"
