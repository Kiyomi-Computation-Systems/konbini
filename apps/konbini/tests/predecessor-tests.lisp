;;;; The predecessors' paths are absent (ADR 0003, "Enforcement and
;;;; verification": "A predecessor-contract fixture proves that legacy paths are
;;;; absent rather than accidentally retained"; Phase 2 plan, WP22). The
;;;; fixture is tests/fixtures/predecessor-routes.sexp.

(in-package #:konbini.app.tests)

(defun pr-fixture ()
  "The rows of the fixture, each (PREDECESSOR METHOD PATH &KEY UNRESOLVED
RETAINED), METHOD a keyword."
  (with-open-file (stream (asdf:system-relative-pathname
                           "konbini.app" "tests/fixtures/predecessor-routes.sexp")
                          :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (read stream)))))

(defun pr-expanded (row)
  "The (METHOD PATH RETAINED) of ROW: one, or for an unresolved row the path at
the root and under /api. Only the one at the root can be retained."
  (destructuring-bind (predecessor method path &key unresolved retained) row
    (declare (ignore predecessor))
    (cons (list method path retained)
          (if unresolved
              (list (list method
                          (concatenate 'string "/api" (if (char= #\/ (char path 0)) "" "/") path)
                          nil))
              '()))))

(defun pr-entries (rows)
  "The distinct (METHOD PATH RETAINED) of ROWS."
  (remove-duplicates (mappend #'pr-expanded rows) :test #'equal))

(defun pr-filled (path)
  "PATH with each {parameter} given a plausible value."
  (format nil "~{~A~^/~}"
          (mapcar (lambda (segment)
                    (cond ((string= segment "{id}") +ct-full-item-id+)
                          ((string= segment "{name}") "lisp")
                          ((string= segment "{city-id}") "1")
                          (t segment)))
                  (uiop:split-string path :separator "/"))))

(defun pr-shape (path)
  "PATH without a trailing slash and with every parameter written {}."
  (let ((trimmed (if (and (> (length path) 1) (alexandria:ends-with #\/ path))
                     (subseq path 0 (1- (length path)))
                     path)))
    (format nil "~{~A~^/~}"
            (mapcar (lambda (segment)
                      (if (alexandria:starts-with #\{ segment) "{}" segment))
                    (uiop:split-string trimmed :separator "/")))))

(defun pr-spellings (path)
  "PATH without its trailing slash and with it."
  (let ((bare (if (and (> (length path) 1) (alexandria:ends-with #\/ path))
                  (subseq path 0 (1- (length path)))
                  path)))
    (list bare (concatenate 'string bare "/"))))

(defun pr-refusal (target)
  "The status and code of the application's answer to TARGET when no route is
there: a target that is no path, the asterisk form, is malformed."
  (if (alexandria:starts-with #\/ target)
      (list 404 "not_found")
      (list 400 "malformed_request")))

(defun pr-answer (recorder port method target)
  "(STATUS CODE) of the application's answer."
  (multiple-value-bind (status operation findings headers octets)
      (ct-send! recorder port method target)
    (declare (ignore operation headers))
    (is equal '() (ct-findings-text findings) "~A ~A" method target)
    (list status (and octets (oa-at (konbini.lib.json:parse-json octets) "code")))))

(defun pr-findings (recorder application port entries)
  "What of ENTRIES, the (METHOD PATH RETAINED) of the predecessors, APPLICATION
still has: (KIND METHOD PATH), KIND :ANSWERED for a request that is not refused
as no route is, :TEMPLATE or :DOCUMENT for a route template or a path of the
document of the same shape. A retained entry gives :NOT-SERVED instead when GET
of it is not answered 200."
  (let ((templates (mapcar (lambda (route) (pr-shape (second route))) (sw-routes application)))
        (paths (mapcar #'pr-shape
                       (mapcar #'car (konbini.lib.json:json-object-members
                                       (oa-at (ct-recorder-document recorder) "paths"))))))
    (mappend
     (lambda (entry)
       (destructuring-bind (method path retained) entry
         (if retained
             (if (eql 200 (first (pr-answer recorder port method path)))
                 '()
                 (list (list :not-served method path)))
             (append
              (mappend (lambda (spelling)
                         (let ((target (pr-filled spelling)))
                           (if (equal (pr-refusal target) (pr-answer recorder port method target))
                               '()
                               (list (list :answered method spelling)))))
                       (pr-spellings path))
              (and (member (pr-shape path) templates :test #'string=)
                   (list (list :template method path)))
              (and (member (pr-shape path) paths :test #'string=)
                   (list (list :document method path)))))))
     entries)))

(defun pr-findings-of (profile archives-name entries)
  "PR-FINDINGS of the served PROFILE."
  (let ((found nil))
    (sw-call-with-profile
     profile archives-name
     (lambda (application port directory)
       (declare (ignore directory))
       (setf found (pr-findings (make-ct-recorder :document (ct-document port))
                                application port entries))))
    found))

(define-test the-predecessor-fixture-holds-the-89-routes-of-the-inventory
  (let ((rows (pr-fixture)))
    (is = 89 (length rows))
    (is equal '(("akaibu" 16) ("old-konbini" 47) ("shimbun" 26))
        (mapcar (lambda (name)
                  (list name (count name rows :key #'first :test #'string=)))
                '("akaibu" "old-konbini" "shimbun")))
    ;; the only exceptions, ADR 0007 and ADR 0003 AC 13
    (is equal '((:get "/health") (:get "/health/ready"))
        (sort (mapcar (lambda (entry) (list (first entry) (second entry)))
                      (remove-if-not #'third (pr-entries rows)))
              #'string< :key #'second))))

(defun pr-inventory ()
  "The rows of .plans/characterization/route-inventory.tsv in the fixture's
terms: (PREDECESSOR METHOD PATH UNRESOLVED). A file that is not there is an
error."
  (destructuring-bind (header &rest lines)
      (mapcar (lambda (line) (uiop:split-string line :separator (string #\Tab)))
              (uiop:read-file-lines (asdf:system-relative-pathname
                                     "konbini.app"
                                     "../../.plans/characterization/route-inventory.tsv")
                                    :external-format :utf-8))
    (flet ((column (name line) (nth (position name header :test #'string=) line)))
      (mapcar (lambda (line)
                (let* ((effective (column "effective_path_template" line))
                       (unresolved (and (or (search "ROUTE_PREFIX" effective)
                                            (find #\* effective))
                                        t)))
                  (list (column "predecessor" line)
                        (intern (column "method" line) :keyword)
                        (if unresolved (column "path_template" line) effective)
                        unresolved)))
              lines))))

(define-test the-predecessor-fixture-is-the-inventory
  (let ((fixture (mapcar (lambda (row)
                           (destructuring-bind (predecessor method path &key unresolved retained) row
                             (declare (ignore retained))
                             (list predecessor method path unresolved)))
                         (pr-fixture)))
        (inventory (pr-inventory)))
    (is equal '() (set-difference inventory fixture :test #'equal)
        "in the inventory and not in the fixture")
    (is equal '() (set-difference fixture inventory :test #'equal)
        "in the fixture and not in the inventory")))

(define-test a-retained-path-with-a-trailing-slash-is-no-route
  (let ((found '()))
    (sw-call-with-profile
     (konbini.app.full:make-full-profile) "fake-akaibu"
     (lambda (application port directory)
       (declare (ignore application directory))
       (let ((recorder (make-ct-recorder :document (ct-document port))))
         (setf found (mapcar (lambda (path) (cons path (pr-answer recorder port :get path)))
                             '("/health/" "/health/ready/"))))))
    (is equal '(("/health/" 404 "not_found") ("/health/ready/" 404 "not_found")) found)))

(define-test no-path-of-a-predecessor-is-served-by-the-full-profile
  (is equal '()
      (pr-findings-of (konbini.app.full:make-full-profile) "fake-akaibu"
                      (pr-entries (pr-fixture)))))

(define-test a-predecessor-path-is-asked-for-in-each-spelling
  (is equal '("/a" "/a/") (pr-spellings "/a/"))
  (is equal '("/a" "/a/") (pr-spellings "/a"))
  (is equal '((:get "/feeds/{id}" nil) (:get "/api/feeds/{id}" nil))
      (pr-expanded '("shimbun" :get "/feeds/{id}" :unresolved t)))
  (is equal '((:options "*" nil) (:options "/api/*" nil))
      (pr-expanded '("shimbun" :options "*" :unresolved t)))
  (is equal '((:get "/health" "why") (:get "/api/health" nil))
      (pr-expanded '("shimbun" :get "/health" :unresolved t :retained "why"))))

;;; The check is seen to find one. A provider's routes all lie below its mount,
;;; which is below /api/v1 (ADR 0003, mount rules), where no predecessor had a
;;; path: so the provider's legacy route is one the test lists as legacy, and a
;;; predecessor's own path can only come from the application's own routes.

(define-test a-provider-that-keeps-a-legacy-route-is-found
  ;; its spelling with the slash is refused, its spelling without answers
  (is equal '((:answered :get "/api/v1/archives/bookmarks")
              (:template :get "/api/v1/archives/bookmarks/")
              (:document :get "/api/v1/archives/bookmarks/"))
      (pr-findings-of (sw-vault-profile :paths '(("/items" . "/bookmarks"))) nil
                      '((:get "/api/v1/archives/bookmarks/" nil)))))

(define-test a-retained-path-that-is-not-served-is-found
  (is equal '((:not-served :get "/health/old"))
      (pr-findings-of (konbini.app.full:make-full-profile) "fake-akaibu"
                      '((:get "/health/old" "kept")))))
