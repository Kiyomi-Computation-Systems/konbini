(in-package #:konbini.service.fake-akaibu.tests)

;;;; The fragment alone and composed with the application's base.

(defun finding-list (findings)
  (mapcar (lambda (finding)
            (list (konbini.lib.openapi:finding-reason finding)
                  (konbini.lib.openapi:finding-pointer finding)
                  (konbini.lib.openapi:finding-detail finding)))
          findings))

(define-test the-composed-document-breaks-no-publication-rule
  (is equal '() (finding-list
                 (konbini.lib.openapi:publication-findings (composed-document)))))

(define-test the-fragments-name-no-real-service
  (dolist (octets (list (konbini.service.fake-akaibu.http:fake-akaibu-fragment)
                        (konbini.service.fake-akaibu.http:fake-akaibu-administration-fragment)))
    (let ((text (sb-ext:octets-to-string octets :external-format :utf-8)))
      (dolist (name '("koseki" "akaibu" "shimbun" "tenki" "fake"))
        (false (search name text :test #'char-equal) "the fragment holds ~A" name)))))

(define-test each-operation-documents-its-own-statuses
  (flet ((own (id)
           (sort (remove-if (lambda (status)
                              (member status '("400" "403" "406" "413" "415" "422" "428" "429"
                                               "431" "500" "503")
                                      :test #'string=))
                            (documented-statuses id))
                 #'string<)))
    (is equal '("200" "401") (own "archives.listItems"))
    (is equal '("200" "401") (own "archives.getCaller"))
    (is equal '("200" "401") (own "archives.countItems"))
    (is equal '("201" "401" "409") (own "archives.createItem"))
    (is equal '("201" "401" "409") (own "archives.saveItem"))
    (is equal '("200" "304" "401" "404") (own "archives.getItem"))
    (is equal '("200" "401" "404" "409" "412") (own "archives.replaceItem"))))
