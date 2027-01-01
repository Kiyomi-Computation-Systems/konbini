(in-package #:konbini.service.fake-shimbun.tests)

;;;; The fragment alone and composed with the application's base.

(define-test the-composed-document-breaks-no-publication-rule
  (is equal '() (mapcar (lambda (finding)
                          (list (konbini.lib.openapi:finding-reason finding)
                                (konbini.lib.openapi:finding-pointer finding)))
                        (konbini.lib.openapi:publication-findings (composed-document)))))

(define-test the-fragment-names-no-real-service
  (let ((text (sb-ext:octets-to-string
               (konbini.service.fake-shimbun.http:fake-shimbun-fragment) :external-format :utf-8)))
    (dolist (name '("koseki" "akaibu" "shimbun" "tenki" "fake"))
      (false (search name text :test #'char-equal) "the fragment holds ~A" name))))

(define-test the-operation-documents-its-statuses
  (is equal '("200" "400" "403" "406" "413" "422" "431" "500" "503")
      (sort (documented-statuses "reader.listFeeds") #'string<)))
