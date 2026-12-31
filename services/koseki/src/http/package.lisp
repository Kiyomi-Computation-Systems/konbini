(defpackage #:konbini.service.koseki.http
  (:documentation "The HTTP facet of konbini.service.koseki. Loading this system registers
nothing: the application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.service.koseki #:%require-unprinted)
  (:export #:koseki-manifest
           ;; cookie.lisp
           #:session-cookie #:cleared-session-cookie))
