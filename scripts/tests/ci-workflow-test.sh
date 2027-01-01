#!/bin/sh
# The wiring of .github/workflows/ci.yml. The workflow cannot be run here: its
# `Decide whether the heavy jobs run` step, which is shell, is taken out of the
# file and run with a `gh` that answers from a list; everything else is held as
# text. Needs no SBCL. `make check-scripts` runs this.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
workflow=$root/.github/workflows/ci.yml
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
pass=0
fail=0
ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; }
check() { said=$1; shift; if "$@"; then ok "$said"; else bad "$said"; fi; }

### The decide step, run.
awk '/^      - name: Decide whether the heavy jobs run$/ { step = 1; next }
     step && /^        run: \|$/ { body = 1; next }
     body && !/^          / && !/^$/ { exit }
     body { sub(/^          /, ""); print }' "$workflow" >"$tmp/decide"
mkdir "$tmp/bin" "$tmp/scripts"
cat >"$tmp/bin/gh" <<'GH'
#!/bin/sh
printf '%s\n' "$*" >"$GH_ARGUMENTS"
[ -z "${GH_FAILS:-}" ] || exit 1
cat "$GH_PATHS"
GH
chmod +x "$tmp/bin/gh"

# decide EVENT RULE PATH...: run the step for EVENT with these changed paths
# and scripts/ci-paths.sh being RULE, "real" or an answer it always gives;
# $status is the step's status and $run what it wrote.
decide() {
  event=$1; rule=$2; shift 2
  if [ "$rule" = real ]; then cp "$root/scripts/ci-paths.sh" "$tmp/scripts/ci-paths.sh"
  else printf 'cat >/dev/null\necho %s\n' "$rule" >"$tmp/scripts/ci-paths.sh"; fi
  printf '%s\n' "$@" >"$tmp/paths"
  : >"$tmp/output"
  : >"$tmp/arguments"
  (cd "$tmp" && PATH="$tmp/bin:$PATH" EVENT="$event" REPOSITORY=o/r NUMBER=7 \
     GITHUB_OUTPUT="$tmp/output" GH_PATHS="$tmp/paths" GH_ARGUMENTS="$tmp/arguments" \
     GH_FAILS="${GH_FAILS:-}" sh "$tmp/decide") >/dev/null 2>&1
  status=$?
  run=$(sed -n 's/^run=//p' "$tmp/output")
}
decides() { # EXPECTED NAME EVENT RULE PATH...
  expected=$1; said=$2; shift 2
  decide "$@"
  check "$said" [ "$status:$run" = "0:$expected" ]
}

check "the decide step is found" [ -s "$tmp/decide" ]
decides false 'a pull request of documents needs no heavy job' pull_request real AGENTS.md .plans/a.org
decides true 'a pull request with a source file needs them' pull_request real AGENTS.md apps/a.lisp
decides true 'a push needs them' push false AGENTS.md
# A pull request that breaks the rule must not be judged by it alone.
for path in scripts/ci-paths.sh scripts/ci-gate.sh scripts/tests/ci-paths-test.sh \
  .github/workflows/ci.yml .github/notes.md; do
  decides true "a change to $path needs the heavy jobs whatever the rule says" \
    pull_request false AGENTS.md "$path"
done
decides false 'another script is left to the rule' pull_request false scripts/build.lisp
decides false 'a path that only holds .github further on is left to the rule' \
  pull_request false docs/.github/a
decide pull_request real AGENTS.md
check "every page of the changed files is read" \
  grep -q '^api repos/o/r/pulls/7/files --paginate ' "$tmp/arguments"
check "a renamed file counts under both of its names" \
  grep -qF -- '--jq .[] | .filename, (.previous_filename // empty)' "$tmp/arguments"
GH_FAILS=yes
decide pull_request real AGENTS.md
check "a list that cannot be read fails the step" [ "$status" != 0 ]
GH_FAILS=

### What is held as text.
# job NAME: the lines of the job NAME, comments and blank lines left out.
job() {
  awk -v name="  $1:" '$0 == name { on = 1; print; next }
    on && /^  [a-z]/ { exit } on && !/^ *#/ && !/^$/ { print }' "$workflow"
}
holds_line() { job "$1" | grep -qxF -- "$2"; }
for name in check docker-smoke; do
  check "$name waits for the decision" holds_line "$name" '    needs: changes'
  check "$name runs when the decision says so" \
    holds_line "$name" "    if: needs.changes.outputs.run == 'true'"
done
check "the decision is the output of the decide step" \
  holds_line changes '      run: ${{ steps.decide.outputs.run }}'
# The halves of `make check`, each on both architectures, with nothing taken
# out of the matrix, and a last step that runs the half on every one.
# scripts/tests/gates-test.sh holds the halves to the Makefile.
cat >"$tmp/matrix" <<'MATRIX'
    strategy:
      fail-fast: false
      matrix:
        target: [check-tests, check-processes]
        arch: [x86-64, arm64]
        include:
          - arch: x86-64
            runner: ubuntu-24.04
          - arch: arm64
            runner: ubuntu-24.04-arm
    runs-on: ${{ matrix.runner }}
MATRIX
job check | sed -n '/^    strategy:$/,/^    runs-on:/p' >"$tmp/matrix.found"
check "both halves of make check run on both architectures" cmp -s "$tmp/matrix" "$tmp/matrix.found"
cat >"$tmp/half" <<'HALF'
      - name: make ${{ matrix.target }}
        run: make ${{ matrix.target }}
HALF
job check | tail -n 2 >"$tmp/half.found"
check "the last step runs the half, under no condition" cmp -s "$tmp/half" "$tmp/half.found"
check "make docker-smoke is run" holds_line docker-smoke '        run: make docker-smoke'
# The image of `full` is smoked once, by a step of its own on one architecture
# (Phase 3 plan, decision 29).
cat >"$tmp/full" <<'FULL'
      - name: make docker-smoke PROFILE=full
        if: matrix.arch == 'x86-64'
        run: make docker-smoke PROFILE=full
FULL
job docker-smoke | grep -A2 -F -- '- name: make docker-smoke PROFILE=full' >"$tmp/full.found"
check "the image of full is smoked on x86-64 alone" cmp -s "$tmp/full" "$tmp/full.found"
check "no other step names that image" [ "$(grep -c 'run:.*PROFILE=' "$workflow")" = 1 ]
check "no failure is passed over" eval '! grep -q continue-on-error "$workflow"'
# A job that runs the doctor or the tests on the runner needs the pinned
# libargon2: built before that step, and on the library path (ADR 0015).
runs_lisp() { job "$1" | grep -v ' name:' | grep -qE 'make (doctor|check|test|\$)'; }
builds_first() {
  job "$1" | awk '/^        run: sh ci\/install-argon2\.sh "\$ARGON2_PREFIX"$/ { built = 1 }
    !/ name:/ && /make (doctor|check|test|\$)/ { early = !built; exit } END { exit early }'
}
argon2_on_path() {
  job "$1" | grep '^      LD_LIBRARY_PATH: ' | grep -qF '${{ github.workspace }}/.ci/argon2/lib'
}
lisp_jobs=
for name in $(awk '/^jobs:$/ { on = 1; next } on && /^  [a-z][a-z0-9_-]*:$/ { sub(/:$/, ""); print $1 }' "$workflow"); do
  runs_lisp "$name" || continue
  lisp_jobs="$lisp_jobs $name"
  check "$name builds the pinned libargon2 before it needs it" builds_first "$name"
  check "$name builds it into the prefix its cache keeps" \
    holds_line "$name" '      ARGON2_PREFIX: ${{ github.workspace }}/.ci/argon2'
  check "$name loads it from that prefix" argon2_on_path "$name"
done
check "the job that runs make check is among those looked at" \
  eval 'case "$lisp_jobs " in *" check "*) true ;; *) false ;; esac'
# The gate, whole: what it waits for, that it always runs, and which result
# goes where.
cat >"$tmp/gate" <<'GATE'
  gate:
    name: ci gate
    needs: [changes, check, docker-smoke]
    if: always()
    runs-on: ubuntu-24.04
    timeout-minutes: 5
    steps:
      - uses: actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1
        with:
          persist-credentials: false
      - name: Report the result of the run
        env:
          CHANGES: ${{ needs.changes.result }}
          RUN: ${{ needs.changes.outputs.run }}
          CHECK: ${{ needs.check.result }}
          SMOKE: ${{ needs.docker-smoke.result }}
        run: sh scripts/ci-gate.sh "$CHANGES" "$RUN" "$CHECK" "$SMOKE"
GATE
job gate >"$tmp/gate.found"
check "the gate job is as written here" cmp -s "$tmp/gate" "$tmp/gate.found"
# A pull request starts the workflow on the default events only. `edited`
# would close the retarget hole of FL-CI-01 and would also run everything on
# each change of a title or description: the owner chose the hole
# (2026-12-28). A list of types is refused, so that neither comes back unseen.
check "a pull request starts the workflow on the default events" \
  grep -qxF '  pull_request:' "$workflow"
check "the pull request trigger lists no event types" \
  sh -c '! grep -q "^    types:" "$1"' sh "$workflow"

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
