(defpackage #:konbini.lib.test-support.canary
  (:documentation "The secret-canary search (the verification plan, \"Secret-canary evidence
(Koseki)\"): it finds a known value, in any of its encodings and digests, in an answer, a text, a
condition and a database. It knows no service: the tests of Koseki and of the application give it
their canaries.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.sqlite #:close-connection! #:open-connection!
                #:query-rows #:with-read-transaction)
  (:import-from #:serapeum #:nlet)
  (:export
   ;; the encodings and the digests
   #:octets #:utf-8 #:hex-text #:base64-text #:base64url-text #:percent-text #:word-32
   #:sha-256 #:sha-1 #:md5 #:*encodings*
   ;; the canaries
   #:canary #:make-canary #:canary-name #:canary-octets #:canary-refused #:canary-refused-reason
   #:stored-request-digest
   ;; the search
   #:canary-search #:make-canary-search #:canary-search-forms
   #:refuse-content #:content-unsearchable #:content-unsearchable-place #:content-unsearchable-type
   #:search-content #:search-answer #:search-condition #:search-database))
