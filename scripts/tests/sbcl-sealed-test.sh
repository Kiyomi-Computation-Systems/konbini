#!/bin/sh
# Tests for scripts/sbcl-sealed.sh, the one supported way into SBCL
# (ADR 0002, "Sealed source registry"). `make verify-sealed` runs this.
# Every case starts the wrapper from a hostile environment and asserts on
# what the Lisp inside can see. Checks name themselves, and the exit status
# is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
wrapper=$root/scripts/sbcl-sealed.sh
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
pass=0
fail=0

ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; [ -s "$tmp/err" ] && sed 's/^/     /' "$tmp/err" >&2; }
check() { name=$1; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }
out_is() { [ "$(cat "$tmp/out")" = "$1" ]; }

# A host as unhelpful as a developer's can be: a HOME whose .sbclrc leaves a
# marker and whose ASDF configuration, in every place ASDF inherits from,
# names a directory holding a system called "rogue".
home="$tmp/home"
rogue="$tmp/rogue"
evil="$tmp/evil-fasls"
mkdir -p "$home/.config/common-lisp/source-registry.conf.d" \
         "$home/.config/common-lisp/asdf-output-translations.conf.d" \
         "$home/common-lisp/rogue-home" \
         "$home/.local/share/common-lisp/source/rogue-share" "$rogue"
printf '(defsystem "rogue")\n' >"$rogue/rogue.asd"
printf '(defsystem "rogue-home")\n' >"$home/common-lisp/rogue-home/rogue-home.asd"
printf '(defsystem "rogue-share")\n' \
  >"$home/.local/share/common-lisp/source/rogue-share/rogue-share.asd"
printf '(:tree "%s/")\n' "$rogue" \
  >"$home/.config/common-lisp/source-registry.conf.d/10-rogue.conf"
printf '(t "%s/")\n' "$evil" \
  >"$home/.config/common-lisp/asdf-output-translations.conf.d/10-evil.conf"
printf '(with-open-file (s "%s/userinit-ran" :direction :output :if-exists :append :if-does-not-exist :create) (print 1 s))\n' "$tmp" \
  >"$home/.sbclrc"

# And a Quicklisp where its installer puts one, with the lines its
# installer adds to ~/.sbclrc. Its setup.lisp, if it ever ran, would make
# the QL package, put its system on ASDF's central registry and leave a
# marker.
mkdir -p "$home/quicklisp/quicklisp"
printf '(defsystem "quicklisp")\n' >"$home/quicklisp/quicklisp/quicklisp.asd"
printf '(require "asdf")
(defpackage "QUICKLISP-CLIENT" (:nicknames "QL") (:use "COMMON-LISP"))
(push #p"%s/quicklisp/quicklisp/" asdf:*central-registry*)
(with-open-file (s "%s/quicklisp-ran" :direction :output :if-exists :append :if-does-not-exist :create) (print 1 s))\n' "$home" "$tmp" \
  >"$home/quicklisp/setup.lisp"
cat >>"$home/.sbclrc" <<'EOF'
;;; The following lines added by ql:add-to-init-file:
#-quicklisp
(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)))
EOF

# lisp FORM: evaluate FORM in the sealed SBCL from the hostile environment
# and print its value with PRINC. stdout -> $tmp/out, stderr -> $tmp/err,
# exit -> $status. The form reaches Lisp through the environment, never
# through the command line, so no test quotes Lisp for a shell.
cwd=$root
lisp() {
  status=999
  ( cd "$cwd" && env HOME="$home" XDG_CONFIG_HOME="$home/.config" \
      XDG_DATA_HOME="$home/.local/share" \
      CL_SOURCE_REGISTRY="$rogue//:" SEALED_TEST_FORM="$1" \
      ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t \"$evil/\") :inherit-configuration)" \
      SEALED_TEST_EVIL="$evil/" \
      "$wrapper" --non-interactive \
      --eval '(princ (eval (read-from-string (uiop:getenv "SEALED_TEST_FORM"))))' \
      </dev/null ) >"$tmp/out" 2>"$tmp/err"
  status=$?
}

registry="$root/ocicl//:$root/:$root/apps//:$root/services//:$root/libraries//"

# T1: the wrapper replaces an inherited CL_SOURCE_REGISTRY with the five
# roots of ADR 0002, in order, and exports it for child processes.
lisp '(uiop:getenv "CL_SOURCE_REGISTRY")'
check "T1 exits 0" [ "$status" -eq 0 ]
check "T1 exports the five roots, ocicl first" out_is "$registry"

# T2: a child SBCL started with nothing but the inherited environment gets
# the same registry.
lisp '(string-trim (list #\Newline) (uiop:run-program (list (first sb-ext:*posix-argv*) "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit" "--eval" "(princ (posix-getenv \"CL_SOURCE_REGISTRY\"))") :output :string))'
check "T2 a child process inherits the registry" out_is "$registry"

# T3: no system resolves from an inherited source: the caller's
# CL_SOURCE_REGISTRY, ASDF's user configuration, ~/common-lisp/ or the XDG
# data directory.
for system in rogue rogue-home rogue-share; do
  lisp "(asdf:find-system \"$system\" nil)"
  check "T3 [$system] exits 0" [ "$status" -eq 0 ]
  check "T3 [$system] is not found" out_is NIL
done

# T4: ~/.sbclrc is not read.
check "T4 no user init file ran" [ ! -e "$tmp/userinit-ran" ]

# T5: nothing is on ASDF's central registry.
lisp 'asdf:*central-registry*'
check "T5 the central registry is empty" out_is NIL

# T6: a project system resolves, from inside the repository.
( cd "$root" && env HOME="$home" SEALED_TEST_ROOT="$root/libraries/" \
    SEALED_TEST_FORM='(and (uiop:subpathp (asdf:system-source-file "konbini.lib.test-support") (uiop:ensure-directory-pathname (uiop:getenv "SEALED_TEST_ROOT"))) :inside)' \
    "$wrapper" --non-interactive \
    --eval '(princ (eval (read-from-string (uiop:getenv "SEALED_TEST_FORM"))))' \
    </dev/null ) >"$tmp/out" 2>"$tmp/err"
check "T6 a project system resolves under libraries/" out_is INSIDE

# T7: SBCL's own contribs still load: they are the allowed exception.
lisp '(and (require "sb-posix") (find-package "SB-POSIX") :loaded)'
check "T7 an SBCL contrib loads" out_is LOADED

# T8: started by relative path from another directory, the roots are the
# same.
cwd=$root/scripts
wrapper_saved=$wrapper
wrapper=./sbcl-sealed.sh
lisp '(uiop:getenv "CL_SOURCE_REGISTRY")'
wrapper=$wrapper_saved
cwd=$root
check "T8 same registry from a subdirectory" out_is "$registry"

# T9: compiled files do not go where an inherited output-translation
# configuration says, from the environment or from the user's files.
lisp '(if (search (uiop:getenv "SEALED_TEST_EVIL") (namestring (asdf:apply-output-translations (asdf:system-relative-pathname "konbini.lib.test-support" "src/package.fasl")))) :redirected :user-cache)'
check "T9 fasls ignore inherited output translations" out_is USER-CACHE

# T10: the development compiler policy is in force with no option given.
lisp '(progn (require "sb-cltl2") (let ((qualities (funcall (intern "DECLARATION-INFORMATION" "SB-CLTL2") (quote optimize)))) (mapcar (lambda (quality) (second (assoc quality qualities))) (quote (safety debug speed)))))'
check "T10 policy is safety 3, debug 2, speed 0" out_is "(3 2 0)"

# T11: SBCL is started without the system and user init files, and the
# caller's options come last. A stand-in for SBCL prints its arguments, one
# per line: no real SBCL has a system init file this test could plant.
printf '#!/bin/sh\nprintf "%%s\\n" "$@"\n' >"$tmp/fake-sbcl"
chmod +x "$tmp/fake-sbcl"
( cd "$root" && SBCL="$tmp/fake-sbcl" "$wrapper" --non-interactive --load 'a file.lisp' ) \
  >"$tmp/out" 2>"$tmp/err"
check "T11 passes --no-sysinit" grep -Fxq -- --no-sysinit "$tmp/out"
check "T11 passes --no-userinit" grep -Fxq -- --no-userinit "$tmp/out"
check "T11 the caller's options come last, unsplit" \
  [ "$(tail -n 3 "$tmp/out" | tr '\n' '|')" = "--non-interactive|--load|a file.lisp|" ]

# T12 (ADR 0002, "Seal checks", bullet 2): a system that depends on rogue, a
# library installed only on the host and named both by the inherited
# CL_SOURCE_REGISTRY and by ASDF's user configuration, does not load. ASDF
# reports the library missing.
mkdir -p "$tmp/needs-rogue"
printf '(defsystem "needs-rogue" :depends-on ("rogue"))\n' >"$tmp/needs-rogue/needs-rogue.asd"
SEALED_TEST_ASD="$tmp/needs-rogue/needs-rogue.asd"
export SEALED_TEST_ASD
lisp '(handler-case (progn (asdf:load-asd (uiop:parse-native-namestring (uiop:getenv "SEALED_TEST_ASD"))) (asdf:load-system "needs-rogue") :loaded) (asdf:missing-dependency (condition) (asdf/find-component:missing-requires condition)))'
check "T12 exits 0" [ "$status" -eq 0 ]
check "T12 a host-only dependency is missing" out_is rogue

# T13 (bullet 4): a negative rehearsal of `make verify-sealed`. An
# unexpected source root, holding a copy of a vendored library that the
# project's systems need, is put ahead of the seal's roots on ASDF's central
# registry. verify-sealed must fail and name that library. The copy is
# compiled into the user cache; its fasls are removed afterwards.
unexpected="$tmp/unexpected"
mkdir -p "$unexpected"
cp -R "$root"/ocicl/documentation-utils-*/. "$unexpected/"
( cd "$root" && env SEALED_TEST_UNEXPECTED="$unexpected/" "$wrapper" --non-interactive \
    --eval '(push (uiop:ensure-directory-pathname (uiop:getenv "SEALED_TEST_UNEXPECTED")) asdf:*central-registry*)' \
    --load "$root/scripts/verify-sealed.lisp" </dev/null ) >"$tmp/out" 2>"$tmp/err"
status=$?
rm -rf "${XDG_CACHE_HOME:-$HOME/.cache}"/common-lisp/*"$tmp"
check "T13 verify-sealed fails when an unexpected root is introduced" [ "$status" -ne 0 ]
check "T13 it names the library that resolved from that root" \
  grep -Fq 'verify-sealed: documentation-utils: outside-allowed-roots' "$tmp/err"

# T14 (bullet 5): Quicklisp is not reachable. The planted ~/.sbclrc would
# load the planted ~/quicklisp/setup.lisp; neither runs, so there is no
# Quicklisp package and no quicklisp system.
lisp '(list (find-package "QL") (asdf:find-system "quicklisp" nil))'
check "T14 exits 0" [ "$status" -eq 0 ]
check "T14 no Quicklisp package and no quicklisp system" out_is "(NIL NIL)"
check "T14 the planted Quicklisp setup did not run" [ ! -e "$tmp/quicklisp-ran" ]

# The production mode, the build entry point of `make build`.
#
# production FORM: as lisp, with --production as the first argument.
production() {
  status=999
  ( cd "$cwd" && env HOME="$home" XDG_CONFIG_HOME="$home/.config" \
      XDG_DATA_HOME="$home/.local/share" \
      CL_SOURCE_REGISTRY="$rogue//:" SEALED_TEST_FORM="$1" \
      ASDF_OUTPUT_TRANSLATIONS="(:output-translations (t \"$evil/\") :inherit-configuration)" \
      SEALED_TEST_EVIL="$evil/" SEALED_TEST_BUILD="$root/build/cache/speed-3-safety-1-debug-0/" \
      "$wrapper" --production --non-interactive \
      --eval '(princ (eval (read-from-string (uiop:getenv "SEALED_TEST_FORM"))))' \
      </dev/null ) >"$tmp/out" 2>"$tmp/err"
  status=$?
}

# T15: the production policy is in force, and announced; without the
# option the development policy is announced, whatever was inherited.
production '(progn (require "sb-cltl2") (let ((qualities (funcall (intern "DECLARATION-INFORMATION" "SB-CLTL2") (quote optimize)))) (mapcar (lambda (quality) (second (assoc quality qualities))) (quote (safety debug speed)))))'
check "T15 exits 0" [ "$status" -eq 0 ]
check "T15 policy is safety 1, debug 0, speed 3" out_is "(1 0 3)"
production '(uiop:getenv "SEALED_POLICY")'
check "T15 production is announced" out_is production
( cd "$root" && env SEALED_POLICY=production "$wrapper" --non-interactive \
    --eval '(princ (posix-getenv "SEALED_POLICY"))' </dev/null ) >"$tmp/out" 2>"$tmp/err"
check "T15 development is announced without the option" out_is development

# T16: production fasls go to build/cache/ under the repository, in a
# directory named after the policy, so a build never loads a fasl compiled
# under another production policy. They never go to the user cache, where
# the development fasls are, nor where an inherited configuration says.
production '(let ((fasl (namestring (asdf:apply-output-translations (asdf:system-relative-pathname "konbini.lib.test-support" "src/package.fasl"))))) (cond ((search (uiop:getenv "SEALED_TEST_EVIL") fasl) :redirected) ((uiop:string-prefix-p (uiop:getenv "SEALED_TEST_BUILD") fasl) :build-cache) (t fasl)))'
check "T16 production fasls go to build/cache/speed-3-safety-1-debug-0/" out_is BUILD-CACHE

# T17: the seal is the same: the registry, and no inherited system.
production '(uiop:getenv "CL_SOURCE_REGISTRY")'
check "T17 the same registry" out_is "$registry"
production '(list (asdf:find-system "rogue" nil) asdf:*central-registry*)'
check "T17 no inherited system" out_is "(NIL NIL)"

# T18: the heap is the 1024 MiB a saved executable keeps (ADR 0015), and
# the runtime option comes before every toplevel option.
production '(floor (sb-ext:dynamic-space-size) (* 1024 1024))'
check "T18 the heap is 1024 MiB" out_is 1024
( cd "$root" && SBCL="$tmp/fake-sbcl" "$wrapper" --production --non-interactive --load 'a file.lisp' ) \
  >"$tmp/out" 2>"$tmp/err"
check "T18 the heap option comes first" \
  [ "$(head -n 3 "$tmp/out" | tr '\n' '|')" = "--dynamic-space-size|1024|--noinform|" ]
check "T18 the caller's options come last, without --production" \
  [ "$(tail -n 3 "$tmp/out" | tr '\n' '|')" = "--non-interactive|--load|a file.lisp|" ]
check "T18 --production does not reach SBCL" sh -c "! grep -Fxq -- --production '$tmp/out'"

# T19: --production is the option only as the first argument.
( cd "$root" && SBCL="$tmp/fake-sbcl" "$wrapper" --non-interactive --production ) \
  >"$tmp/out" 2>"$tmp/err"
check "T19 elsewhere it is passed on, and the mode is development" \
  sh -c "grep -Fxq -- --production '$tmp/out' && ! grep -Fxq -- --dynamic-space-size '$tmp/out'"

# T20: Jzon reads decimal numbers rightly when it is compiled under the
# production policy. SBCL 2.6.4 at speed 3 miscompiled its number reader,
# and 0.1 was read as 0.0625 (FL-JSN-02); SBCL 2.6.11 does not. This holds
# it across an upgrade of SBCL or of Jzon. What a first compilation prints
# is kept out of the answer.
production '(progn (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "com.inuoe.jzon")) (list (uiop:symbol-call "COM.INUOE.JZON" "PARSE" "0.1") (uiop:symbol-call "COM.INUOE.JZON" "PARSE" "1e2") (uiop:symbol-call "COM.INUOE.JZON" "PARSE" "123.456")))'
check "T20 exits 0" [ "$status" -eq 0 ]
check "T20 Jzon reads decimal numbers rightly under --production" out_is "(0.1d0 100.0d0 123.456d0)"

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
