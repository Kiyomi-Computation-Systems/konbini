(in-package #:konbini.service.fake-shimbun.tests)

(define-test the-manifest-declares-the-one-operation
  (let* ((data (konbini.service.fake-shimbun.http:fake-shimbun-manifest))
         (operations (getf data :operations)))
    (is equal '((:get "/feeds" "reader.listFeeds" :normal (:authentication :none)))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id) (getf operation :kind)
                        (getf operation :request)))
                operations))
    (konbini.lib.http:read-route-manifest data)
    (false (eq data (konbini.service.fake-shimbun.http:fake-shimbun-manifest)))))

(define-test the-feeds-are-answered-as-a-collection
  (with-started-service (service)
    (multiple-value-bind (status headers body) (request! (make-test-client service) :get "/feeds")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"items\":[{\"id\":\"0190f5a1-7c3e-7b21-9d44-000000000001\",\"title\":\"Example news\",\"url\":\"https://example.org/news.xml\"},{\"id\":\"0190f5a1-7c3e-7b21-9d44-000000000002\",\"title\":\"Example notes\",\"url\":\"https://example.org/notes.xml\"}],\"page\":{\"limit\":50,\"next_cursor\":null}}"
          (write-json body)))))

(define-test a-query-name-is-refused
  (with-started-service (service)
    (is equal '(:refused "validation_error")
        (subseq (multiple-value-list
                 (request! (make-test-client service) :get "/feeds" :query '(("limit" . "1"))))
                0 2))))

(define-test the-document-asks-nothing-of-a-request
  (is equal '() (declared-parameters :get "/feeds"))
  (false (%member-of (composed-document) "paths" (concatenate 'string *mount* "/feeds")
                     "get" "requestBody")))
