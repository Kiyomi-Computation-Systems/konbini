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

(specifications->manifest
 '(;; The one supported Lisp. channels.scm pins its version; the Makefile's
   ;; SBCL_VERSION must agree, and `make doctor` checks that it does.
   "sbcl"
   ;; ocicl's TLS loads libcrypto through CFFI by bare name, which resolves
   ;; only because scripts/guix-env-enter sets LD_LIBRARY_PATH.
   "openssl"
   ;; Every service's store (ADR 0005). cl-sqlite loads libsqlite3 through
   ;; CFFI the same way.
   "sqlite"
   ;; libargon2, for Koseki's password hashing (ADR 0015).
   "argon2"
   ;; What the Makefile and scripts shell out to. The container has nothing
   ;; else.
   "bash" "coreutils" "make" "git" "grep" "sed" "gawk" "findutils"
   "diffutils" "tar" "nss-certs"))
