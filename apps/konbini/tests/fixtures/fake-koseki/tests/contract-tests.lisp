(in-package #:konbini.service.fake-koseki.tests)

;;;; The fragment alone and composed with the application's base.

(define-test the-composed-document-breaks-no-publication-rule
  (is equal '() (mapcar (lambda (finding)
                          (list (konbini.lib.openapi:finding-reason finding)
                                (konbini.lib.openapi:finding-pointer finding)))
                        (konbini.lib.openapi:publication-findings (composed-document)))))

(define-test the-fragments-name-no-real-service
  (dolist (octets (list (konbini.service.fake-koseki.http:fake-koseki-fragment)
                        (konbini.service.fake-koseki.http:fake-koseki-administration-fragment)))
    (let ((text (sb-ext:octets-to-string octets :external-format :utf-8)))
      (dolist (name '("koseki" "akaibu" "shimbun" "tenki" "fake"))
        (false (search name text :test #'char-equal) "the fragment holds ~A" name)))))

(define-test each-operation-documents-its-statuses
  (is equal '("200" "400" "403" "406" "413" "422" "500" "503")
      (sort (documented-statuses "accounts.getStatus") #'string<))
  (is equal '("200" "400" "401" "403" "406" "413" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.getSession") #'string<))
  (is equal '("200" "400" "401" "403" "406" "413" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.getAudit") #'string<))
  (is equal '("200" "400" "401" "403" "406" "413" "415" "422" "428" "429" "500" "503")
      (sort (documented-statuses "accounts.replaceState") #'string<))
  ;; anonymous, with a budget: the composer adds the 401 and the 429
  (is equal '("200" "400" "401" "403" "406" "413" "415" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.createSession") #'string<))
  (is equal '("204" "400" "401" "403" "406" "409" "413" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.removeAdministrator") #'string<))
  (is equal '("200" "400" "401" "403" "406" "413" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.getAdministratorSession") #'string<))
  (is equal '("204" "400" "401" "403" "406" "409" "413" "422" "429" "500" "503")
      (sort (documented-statuses "accounts.deleteSubject") #'string<)))
