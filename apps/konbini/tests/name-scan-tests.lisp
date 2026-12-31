;;;; No provider's name in a public artifact (ADR 0003, "Enforcement and
;;;; verification" and AC 14; Phase 2 plan, WP22). The answers the HTTP
;;;; contract suite on full records are scanned by its recorder (CT-RECORD!,
;;;; asserted in contract-full-tests.lisp). Here: the route templates, the
;;;; operation identifiers and the served document; and that a name planted in
;;;; each place is found there. Logs are no public artifact and are not
;;;; scanned.

(in-package #:konbini.app.tests)

(defun ns-distinct (leaks)
  "LEAKS without repetitions, in one order."
  (sort (remove-duplicates leaks :test #'equal) #'string<
        :key (lambda (leak) (format nil "~S" leak))))

(define-test the-scan-finds-each-provider-name-in-any-case-and-inside-a-word
  (is equal '("akaibu") (ns-names "/api/v1/fake-AkAiBu-items"))
  (is equal '("shimbun") (ns-names "SHIMBUN"))
  (is equal '("koseki") (ns-names "x-kosekis"))
  (is equal '("tenki") (ns-names "antenki"))
  (is equal '("akaibu" "tenki") (ns-names "tenki, akaibu"))
  (is equal '() (ns-names "konbini archives reader weather accounts")))

(define-test the-surface-scan-reads-each-of-its-three-places
  (let ((clean (sb-ext:string-to-octets "{}" :external-format :utf-8)))
    (is equal '() (ns-surface-leaks '("/a") '("a.b") clean))
    (is equal '((:route-template "tenki")) (ns-surface-leaks '("/a" "/tenki") '("a.b") clean))
    (is equal '((:operation-id "koseki")) (ns-surface-leaks '("/a") '("a.koseki") clean))
    (is equal '((:document "akaibu"))
        (ns-surface-leaks '("/a") '("a.b")
                          (sb-ext:string-to-octets "{\"d\":\"Akaibu\"}" :external-format :utf-8)))))

(define-test the-recorder-scans-every-answer-it-records
  (let ((recorder (ctf-recorder)))
    ;; of no operation, and a HEAD: scanned all the same
    (ct-record! recorder nil 404 '(("x-akaibu" . "1") ("x-kind" . "Shimbun"))
                (sb-ext:string-to-octets "tenki" :external-format :utf-8))
    (ct-record! recorder "reader.listFeeds" 200 '(("x-kind" . "koseki")) nil :head? t)
    (is = 2 (ct-recorder-scanned recorder))
    (is equal
        (ns-distinct '((nil 404 :header-name "akaibu")
                       (nil 404 :header-value "shimbun")
                       (nil 404 :body "tenki")
                       ("reader.listFeeds" 200 :header-value "koseki")))
        (ns-distinct (ct-recorder-leaks recorder)))))

(define-test no-provider-name-is-in-the-surface-of-the-full-profile
  (sw-call-with-profile
   (konbini.app.full:make-full-profile) "fake-akaibu"
   (lambda (application port directory)
     (declare (ignore directory))
     ;; all four capabilities are there to be scanned
     (is = 4 (length (remove-duplicates
                      (mapcar #'konbini.lib.http:route-capability
                              (konbini.lib.http:route-table-routes
                               (konbini.app::application-runtime-route-table application))))))
     (is equal '() (sw-surface-leaks application port))
     (let ((recorder (make-ct-recorder :document (ct-document port))))
       ;; the health answers, the document and their headers
       (ct-operational! recorder port)
       (is equal '() (ct-recorder-leaks recorder))))))

;;; The composer refuses a provider's name in a fragment or a mounted path
;;; itself (konbini.lib.openapi, the service-name rule), so a start with one
;;; planted there fails. The plants are let past it, to see that the scan finds
;;; them on its own.

(defun ns-leaks-of-plants (&rest plants)
  "Where the names are found in the full profile whose archives provider is
SW-VAULT with PLANTS: the distinct (PLACE NAME) of its surface and of one
answer of its list."
  (let ((found '())
        ;; the start composes on this thread
        (konbini.lib.openapi::*service-names* '()))
    (sw-call-with-profile
     (apply #'sw-vault-profile plants) nil
     (lambda (application port directory)
       (declare (ignore directory))
       (let ((recorder (make-ct-recorder :document (ct-document port))))
         (multiple-value-bind (status operation)
             (ct-send! recorder port :get (concatenate 'string "/api/v1/archives"
                                                       (or (cdr (assoc "/items" (getf plants :paths)
                                                                       :test #'string=))
                                                           "/items"))
                       :headers (list (ct-authorization)))
           (declare (ignore operation))
           (is eql 200 status))
         (setf found (append (sw-surface-leaks application port)
                             (mapcar #'cddr (ct-recorder-leaks recorder)))))))
    (ns-distinct found)))

(define-test a-name-in-a-route-template-is-found
  ;; the document must hold the template too, or the start fails
  (is equal (ns-distinct '((:route-template "koseki") (:document "koseki")))
      (ns-leaks-of-plants :paths '(("/items" . "/koseki-items")))))

(define-test a-name-in-an-operation-identifier-is-found
  (is equal (ns-distinct '((:operation-id "tenki") (:document "tenki")))
      (ns-leaks-of-plants :operation-ids '(("archives.listItems" . "archives.listTenki")))))

(define-test a-name-in-the-document-alone-is-found
  (is equal '((:document "shimbun"))
      (ns-leaks-of-plants :descriptions '(("Items in the order" . "Shimbun items in the order")))))

(define-test a-name-in-a-response-header-value-is-found
  (is equal '((:header-value "akaibu"))
      (ns-leaks-of-plants :headers '(:x-kind "Akaibu"))))

(define-test a-name-in-a-response-header-name-is-found
  (is equal '((:header-name "akaibu"))
      (ns-leaks-of-plants :headers '(:x-akaibu "1"))))

(define-test a-name-in-a-response-body-is-found
  (is equal '((:body "koseki"))
      (ns-leaks-of-plants :title "from Koseki")))
