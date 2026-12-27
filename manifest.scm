;;; Development toolchain for Konbini.
;;;
;;; Enter it with scripts/guix-env, which pins Guix to channels.scm and runs
;;; this manifest in a container. Plain `guix shell -m manifest.scm` also
;;; loads this file, but against whatever Guix you have pulled.
;;;
;;; The container supplies SBCL and native libraries only (ADR 0002). ocicl
;;; is not packaged in Guix: `make ocicl` builds the pinned release from
;;; source with the sbcl below, into .guix-env/. Lisp libraries come only
;;; from ocicl.csv.

;;; Guix packages SBCL 2.6.4, at the revision channels.scm pins and on its
;;; master branch (looked at on 2026-12-24). The project needs 2.6.11: SBCL
;;; 2.6.4 miscompiles Jzon's number reader at speed 3 (FL-JSN-02). So the
;;; sbcl below is Guix's own recipe given the 2.6.11 source, with one build
;;; flag dropped: the recipe passes --without-sb-simd, and 2.6.11's make.sh
;;; refuses it as an unknown feature. What is left are the flags
;;; ci/install-sbcl.sh builds with.
;;;
;;; One phase is dropped as well. Guix's recipe replaces the ASDF in SBCL's
;;; contrib directory with Guix's own, 3.3.7; CI and the image build SBCL
;;; from its source and get the ASDF it carries, 3.3.1. The two record
;;; different things about a system, and a gate passed here that failed in
;;; CI (FL-BLD-03). Without the phase the container has the same ASDF, and
;;; `make doctor` checks it against the Makefile's ASDF_VERSION.
;;;
;;; When Guix packages 2.6.11 or later, move channels.scm to that revision
;;; and cut this definition down to the dropped phase: Guix's sbcl would
;;; bring its own ASDF back.

(use-modules (guix packages)
             (guix download)
             (guix utils)
             (guix profiles)
             (gnu packages)
             (gnu packages lisp))

(define sbcl-2.6.11
  (package
    (inherit sbcl)
    (version "2.6.11")
    (source
     (origin
       (inherit (package-source sbcl))
       (uri (string-append "mirror://sourceforge/sbcl/sbcl/" version
                           "/sbcl-" version "-source.tar.bz2"))
       ;; The same tarball as ci/checksums.sha256 names, in Guix's base32.
       (sha256
        (base32 "0kv3pvmhgm09hyq533yrx724kxahgnap6gqdb155x92ab3yhk00r"))))
    (arguments
     (substitute-keyword-arguments (package-arguments sbcl)
       ((#:phases phases)
        `(modify-phases ,phases
           (delete 'replace-asdf)
           (replace 'build
             (lambda* (#:key outputs #:allow-other-keys)
               (setenv "CC" "gcc")
               (invoke "sh" "make.sh" "clisp"
                       (string-append "--prefix=" (assoc-ref outputs "out"))
                       "--dynamic-space-size=3072"
                       "--with-sb-core-compression"
                       "--with-sb-xref-for-internals")))))))))

(packages->manifest
 (cons
  ;; The one supported Lisp. The Makefile's SBCL_VERSION must agree with the
  ;; version above, and `make doctor` checks that it does.
  sbcl-2.6.11
  (map specification->package
       '(;; ocicl's TLS loads libcrypto through CFFI by bare name, which
         ;; resolves only because scripts/guix-env-enter sets LD_LIBRARY_PATH.
         "openssl"
         ;; Every service's store (ADR 0005). cl-sqlite loads libsqlite3
         ;; through CFFI the same way.
         "sqlite"
         ;; libargon2, for Koseki's password hashing (ADR 0015).
         "argon2"
         ;; libyaml, for the OpenAPI source reader (ADR 0008): build and tests only.
         "libyaml"
         ;; What the Makefile and scripts shell out to. The container has
         ;; nothing else.
         "bash" "coreutils" "make" "git" "grep" "sed" "gawk" "findutils"
         "diffutils" "tar" "nss-certs"))))
