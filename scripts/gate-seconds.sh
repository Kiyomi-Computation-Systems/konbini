#!/bin/sh
# What make runs the recipe lines of the gates with, under `check`,
# `check-tests` and `check-processes`: /bin/sh, with the time each gate takes.
#
#   sh scripts/gate-seconds.sh TARGET -c COMMAND
#
# The Makefile names this script in those targets' .SHELLFLAGS, which their
# prerequisites inherit. The gates so stay prerequisites of one make, which
# runs a target once and builds each executable once, and no recipe changes.
#
# COMMAND keeps its output and its exit status. A gate can have several lines,
# so its seconds are printed when the next one starts. The line of one of the
# three targets themselves comes after their gates: the table is printed before
# it. That of a half holds the gates since the last table, that of `check` all
# of them. A gate that fails prints the table too, since make stops there.
set -u

target=$1
shift
record=build/gate-seconds

# A line of the record is a command's target, start and end, or `-` where a
# table was printed. Make runs one recipe at a time (.NOTPARALLEL), so lines of
# one target that follow each other are one gate.
# gates: each gate and its seconds, and the `-` lines.
gates() {
  [ -f "$record" ] || return 0
  awk 'function flush() { if (name != "") print name, end - start; name = "" }
       $1 == "-"  { flush(); print; next }
       $1 == name { end = $3; next }
                  { flush(); name = $1; start = $2; end = $3 }
       END        { flush() }' "$record"
}
# table SINCE: the gates since the last table, or `all`.
table() {
  gates | awk -v since="$1" '
    $1 == "-" { if (since != "all") n = 0; next }
    { n++; name[n] = $1; seconds[n] = $2 }
    END { printf "  %-28s %7s\n", "gate", "seconds"
          for (i = 1; i <= n; i++) { total += seconds[i]; printf "  %-28s %7d\n", name[i], seconds[i] }
          printf "  %-28s %7d\n", "total", total }'
}
note() { { printf '%s\n' "$1" >>"$record"; } 2>/dev/null; }

# Each of the three starts with the doctor: a new record.
if [ "$target" = doctor ]; then
  { mkdir -p build && printf '' >"$record"; } 2>/dev/null
fi
previous=$(gates | tail -n 1)
case ${previous%% *} in
  ''|-|"$target") ;;
  *) printf 'gate %s: %s s\n' "${previous%% *}" "${previous##* }" ;;
esac

case $target in
  check)                       table all ;;
  check-tests|check-processes) table last; note - ;;
  *)
    start=$(date +%s)
    /bin/sh "$@"
    status=$?
    note "$target $start $(date +%s)"
    if [ "$status" -ne 0 ]; then
      previous=$(gates | tail -n 1)
      printf 'gate %s: %s s, failed with status %s\n' "$target" "${previous##* }" "$status"
      table all
    fi
    exit "$status" ;;
esac
exec /bin/sh "$@"
