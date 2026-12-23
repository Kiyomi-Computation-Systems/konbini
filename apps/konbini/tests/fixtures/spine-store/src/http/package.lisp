(defpackage #:konbini.service.spine-store.http
  (:documentation "The HTTP facet of konbini.service.spine-store. Its one
route holds a connection of the request pool.")
  (:use #:common-lisp)
  (:export #:make-spine-store-routes))
