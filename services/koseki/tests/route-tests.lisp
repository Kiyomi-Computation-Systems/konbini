(in-package #:konbini.service.koseki.tests)

(define-test the-manifest-is-readable-and-has-no-operation-yet
  (is equal '() (konbini.lib.http:manifest-operations
                 (konbini.lib.http:read-route-manifest
                  (konbini.service.koseki.http:koseki-manifest)))))
