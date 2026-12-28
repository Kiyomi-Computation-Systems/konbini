(in-package #:konbini.service.fake-shimbun.http)

;;;; The operation of the capability reader: the same two feeds, in one page.

(defun %feed (id title url)
  (json-object-from-alist (list (cons "id" id) (cons "title" title) (cons "url" url))))

(defun %feeds-stages (service context)
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (list 200 '()
                    (collection-envelope
                     (list (%feed "0190f5a1-7c3e-7b21-9d44-000000000001" "Example news"
                                  "https://example.org/news.xml")
                           (%feed "0190f5a1-7c3e-7b21-9d44-000000000002" "Example notes"
                                  "https://example.org/notes.xml"))
                     50 nil)))))

(defun fake-shimbun-manifest ()
  "The route manifest of the capability reader, as plain data for the
application to read (a fresh list on each call): one public JSON operation,
GET /feeds (\"reader.listFeeds\"), which takes no parameter."
  (list :operations
        (list (list :method :get
                    :template "/feeds"
                    :operation-id "reader.listFeeds"
                    :kind :normal
                    :policy :fake-open
                    :contract "reader/listFeeds"
                    :request (list :authentication :none)
                    :handler-factory #'%feeds-stages))))
