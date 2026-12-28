#!/bin/sh
# scripts/process-build.sh, which builds the executables of the process tests
# in a copy of the tree and keeps the copy's fasl cache between builds. A kept
# cache must never give an executable of older sources. Shown on a tree of one
# small system, built with this tree's sealed SBCL. `make check-process-build`
# runs this, inside the container.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
trap 'exit 130' INT TERM
fail=0
ok()    { printf 'ok   %s\n' "$1"; }
bad()   { fail=1; printf 'FAIL %s\n' "$1" >&2; tail -8 "$tmp/out" | sed 's/^/     /' >&2; }
check() { said=$1; shift; if "$@"; then ok "$said"; else bad "$said"; fi; }

fake=$tmp/root
mkdir -p "$fake/scripts" "$fake/apps/tiny" "$fake/libraries" "$fake/ocicl" "$fake/build/openapi/apps"
cp "$root/scripts/sbcl-sealed.sh" "$root/scripts/checked-name.sh" "$fake/scripts/"
cp "$root/scripts/process-build.sh" "$fake/scripts/" 2>/dev/null
: >"$fake/konbini.product.asd"
: >"$fake/ocicl.csv"
: >"$fake/build/openapi/.stamp"
printf '.PHONY: build\nbuild:\n\t@scripts/sbcl-sealed.sh --production --non-interactive --load scripts/tiny.lisp </dev/null\n' \
  >"$fake/Makefile"
# The "executable" says what was compiled into it, and whether this build
# compiled a.lisp: the mark is written at compile time, into a fresh tree.
cat >"$fake/scripts/tiny.lisp" <<'LISP'
(asdf:load-system "tiny")
(with-open-file (out "build/konbini-spine" :direction :output)
  (format out "~a ~a ~a~%" (symbol-value (find-symbol "*A*" "CL-USER"))
          (symbol-value (find-symbol "*DATA*" "CL-USER"))
          (if (probe-file "build/compiled") "compiled" "cached")))
LISP
printf '(defsystem "tiny" :components ((:file "a") (:file "b")))\n' \
  >"$fake/apps/tiny/tiny.asd"
a() {
  cat >"$fake/apps/tiny/a.lisp" <<LISP
(eval-when (:compile-toplevel)
  (with-open-file (out "build/compiled" :direction :output :if-exists :supersede)))
(defparameter cl-user::*a* "$1")
LISP
}
# data.txt is read when b.lisp is compiled, and no system names it.
b='(defparameter cl-user::*data* #.(with-open-file (in (merge-pathnames "data.txt" *compile-file-truename*)) (read-line in)))'
printf '%s\n' "$b" >"$fake/apps/tiny/b.lisp"
echo first >"$fake/apps/tiny/data.txt"
a one

build() { (cd "$fake" && sh scripts/process-build.sh spine) >"$tmp/out" 2>&1; status=$?; }
built() { [ "$status" = 0 ] && [ "$(cat "$fake/build/konbini-spine" 2>/dev/null)" = "$1" ]; }
gone()  { [ ! -e "$fake/build/standalone-tree" ]; }

build
check "a first build compiles the sources" built 'one first compiled'
check "a first build leaves no copy of the tree" gone
# past the second the fasls were written in: a copy that did not keep the
# files' times would be compiled again from here on
sleep 2
build
check "an unchanged tree is built from the kept cache" built 'one first cached'
a two
touch -d '2000-01-01' "$fake/apps/tiny/a.lisp"
build
check "a changed source with an older time is compiled" built 'two first compiled'
a three
build
check "a changed source is compiled" built 'three first compiled'
echo second >"$fake/apps/tiny/data.txt"
build
check "a change to a file that is no Lisp source discards the cache" built 'three second compiled'
# A build that fails leaves a cache that the next one can use: a source it did
# not reach, which carries an older time, is still compiled.
echo '(' >"$fake/apps/tiny/a.lisp"
printf '(defparameter cl-user::*data* "third")\n' >"$fake/apps/tiny/b.lisp"
touch -d '2000-01-01' "$fake/apps/tiny/b.lisp"
build
check "a build that fails says so" [ "$status" != 0 ]
check "a failed build leaves no executable" [ ! -e "$fake/build/konbini-spine" ]
check "a failed build leaves no copy of the tree" gone
a three
build
check "a source the failed build did not reach is compiled" built 'three third compiled'
(cd "$fake" && sh scripts/process-build.sh --run false) >"$tmp/out" 2>&1
build
check "a command that failed in the copy costs no compilation" built 'three third cached'
(cd "$fake" && sh scripts/process-build.sh nope) >"$tmp/out" 2>&1
status=$?
check "a name that is no profile is refused" [ "$status" = 2 ]
(cd "$fake" && sh scripts/process-build.sh --run sh -c 'pwd; exit 3') >"$tmp/out" 2>&1
status=$?
check "--run gives the command's status" [ "$status" = 3 ]
check "--run runs it in the copy" grep -qx "$fake/build/standalone-tree" "$tmp/out"
check "--run leaves no copy of the tree" gone

exit "$fail"
