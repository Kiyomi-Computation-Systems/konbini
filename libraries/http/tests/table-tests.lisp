(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed TABLE-.
;;;;
;;;; The composed route table, its lookup, and the facts about Ningle that
;;;; the lookup is built on. Every fact is pinned on a bare Ningle
;;;; application first (tests named table-ningle-...).

;;; Fixtures

(defun table-factory ()
  "A handler factory that signals if anyone calls it."
  (lambda (&rest arguments)
    (error "The handler factory was called with ~S." arguments)))

(defparameter *table-the-factory* (table-factory))

(defun table-op-plist (spec)
  "The operation property list of SPEC: (METHOD TEMPLATE ID [KIND [POLICY]]). An
administrative operation requires the permission :ADMIN unless POLICY says other."
  (destructuring-bind (method template id
                       &optional (kind :normal)
                                 (policy (if (eq kind :administration)
                                             '(:permission :admin)
                                             '(:authentication))))
      spec
    (append (list :method method :template (copy-seq template)
                  :operation-id (copy-seq id) :kind kind :policy policy
                  :contract (copy-seq "contracts/c") :handler-factory *table-the-factory*)
            ;; a PATCH declares its media type (ADR 0003, "Merge Patch")
            (and (eq method :patch) (list :request (list :body :merge-patch))))))

(defun table-manifest (specs)
  (read-route-manifest (list :operations (mapcar #'table-op-plist specs))))

(defun table-manifests (cap-specs)
  "From a list of (CAPABILITY . SPECS) to a list of (CAPABILITY . MANIFEST)."
  (mapcar (lambda (entry) (cons (car entry) (table-manifest (cdr entry)))) cap-specs))

(defparameter *table-mount-bindings*
  '((:archives . "/api/v1/archives") (:auth . "/api/v1/auth")
    (:admin . "/api/v1/admin") (:empty . "/api/v1/empty") (:ops . "/api/v1/ops")))

(defun table-mounts ()
  (validate-mounts (mapcar (lambda (entry) (cons (car entry) (copy-seq (cdr entry))))
                           *table-mount-bindings*)))

(defparameter *table-fixture-specs*
  '((:archives
     (:get "/bookmarks" "archives.listBookmarks")
     (:post "/bookmarks" "archives.createBookmark")
     (:get "/bookmarks/{bookmark_id}" "archives.getBookmark")
     (:delete "/bookmarks/{bookmark_id}" "archives.deleteBookmark")
     (:patch "/bookmarks/{bookmark_id}" "archives.patchBookmark")
     (:get "/bookmarks/recent" "archives.recentBookmarks")
     (:get "/bookmarks/{bookmark_id}/tags/{tag_name}" "archives.getTag"))
    (:auth
     (:get "/sessions/current" "auth.currentSession")
     (:get "/sessions/{session_id}" "auth.getSession")
     (:delete "/sessions/{session_id}" "auth.deleteSession")
     (:head "/sessions/{session_id}" "auth.headSession")
     (:post "/sessions" "auth.createSession"))
    (:admin
     (:get "/users" "admin.listUsers" :administration (:permission :admin)))))

(defun table-fixture ()
  (compose-route-table (table-mounts) (table-manifests *table-fixture-specs*)))

(defun table-view (route)
  "A route as data: (METHOD TEMPLATE OPERATION-ID)."
  (list (route-method route) (route-path-template route)
        (operation-id (route-operation route))))

(defun table-routes-view (table)
  (mapcar #'table-view (route-table-routes table)))

(defun table-answer (table method path)
  "What FIND-ROUTE answers, as data: (:FOUND VIEW PARAMETERS),
(:METHOD-NOT-ALLOWED ALLOW NIL) or (:NOT-FOUND NIL NIL)."
  (multiple-value-bind (kind second third) (find-route table method path)
    (if (eq kind :found)
        (list kind (table-view second) third)
        (list kind second third))))

(defun table-compose-outcome (mounts manifests &rest keys)
  "What COMPOSE-ROUTE-TABLE does, as data: (:OK TABLE), (:INVALID REASON
OPERATIONS), (:TYPE-ERROR) or (:OTHER TYPE)."
  (handler-case (list :ok (apply #'compose-route-table mounts manifests keys))
    (composition-invalid (condition)
      (list :invalid (composition-invalid-reason condition)
            (composition-invalid-operations condition)))
    (type-error () (list :type-error))
    (error (condition) (list :other (type-of condition)))))

(defun table-invalid (cap-specs &rest keys)
  "The (:INVALID REASON OPERATIONS) or other outcome of composing CAP-SPECS
under the fixture's mounts."
  (apply #'table-compose-outcome (table-mounts) (table-manifests cap-specs) keys))

;;; Ningle, bare: the facts the lookup stands on

(defvar *table-bare-seen* nil
  "What the last bare handler saw: (TEMPLATE PARAMETERS).")

(defun table-environment (method path)
  "A request environment as Clack makes one, with no body at all."
  (let ((headers (make-hash-table :test 'equal)))
    (list :request-method method :script-name "" :path-info path
          :request-uri path :query-string nil :server-name "localhost"
          :server-port 8080 :server-protocol :http/1.1 :url-scheme "http"
          :content-type nil :content-length nil :headers headers)))

(defun table-bare-app (templates &key (method :any))
  "A bare Ningle application with one route for each of TEMPLATES, registered
in that order, each with METHOD. Its handler records the template and the
parameters it was given in *TABLE-BARE-SEEN* and answers the empty string."
  (let ((application (make-instance 'ningle:app)))
    (mapc (lambda (template)
            (setf (ningle:route application template :method method)
                  (lambda (parameters)
                    (setf *table-bare-seen* (list template parameters))
                    "")))
          templates)
    application))

(defun table-bare (application method path)
  "(STATUS TEMPLATE PARAMETERS) of one request of METHOD to PATH."
  (setf *table-bare-seen* nil)
  (let ((response (lack.component:call application (table-environment method path))))
    (list (first response) (first *table-bare-seen*) (second *table-bare-seen*))))

(define-test table-ningle-takes-the-first-registered-route-that-matches
  (let ((parameter-first (table-bare-app '("/s/:session_id" "/s/current")))
        (literal-first (table-bare-app '("/s/current" "/s/:session_id"))))
    (is equal '(200 "/s/:session_id" ((:session_id . "current")))
        (table-bare parameter-first :get "/s/current"))
    (is equal '(200 "/s/current" nil)
        (table-bare literal-first :get "/s/current"))
    (is equal '(200 "/s/:session_id" ((:session_id . "abc")))
        (table-bare literal-first :get "/s/abc"))))

(define-test table-ningle-any-matches-every-method
  (let ((application (table-bare-app '("/s/:session_id"))))
    (dolist (method '(:get :head :options :post :put :patch :delete :propfind :made-up))
      (is equal (list 200 "/s/:session_id" '((:session_id . "abc")))
          (table-bare application method "/s/abc")))))

(define-test table-ningle-answers-404-for-a-known-path-and-another-method
  (let ((application (table-bare-app '("/s/:session_id") :method :get)))
    (is equal '(200 "/s/:session_id" ((:session_id . "abc")))
        (table-bare application :get "/s/abc"))
    (is equal '(404 nil nil) (table-bare application :delete "/s/abc"))
    (is equal '(404 nil nil) (table-bare application :options "/s/abc"))))

(define-test table-ningle-hands-the-handler-an-alist-of-upcased-keywords
  (let ((application (table-bare-app '("/a/:bookmark_id/tags/:tag_name"))))
    (is equal '(200 "/a/:bookmark_id/tags/:tag_name"
                ((:bookmark_id . "x") (:tag_name . "y")))
        (table-bare application :get "/a/x/tags/y"))))

(define-test table-ningle-parameter-is-one-or-more-characters-but-slash-and-question-mark
  (let ((application (table-bare-app '("/s/:p"))))
    (flet ((value (path)
             (destructuring-bind (status template parameters)
                 (table-bare application :get path)
               (declare (ignore template))
               (if (= 200 status) (cdr (assoc :p parameters)) :no-match))))
      (dolist (path '("/s/" "/s" "/s/a/b" "/s/a?b" "/s/?" "/s/abc/" "/s//x" "//s/abc"
                      "" "s/abc" "/"))
        (is eq :no-match (value path)))
      (dolist (value (list "a.b" "a b" ":x" "*" "%2F" "é" "日本" "a#b" "a\\b" "(x)"
                           "a+b" "[a]" ".." "-" (format nil "a~Cb" #\Newline)
                           (format nil "a~Cb" (code-char 0)) (format nil "x~C" #\Newline)
                           (string (code-char 128512))))
        (is equal value (value (concatenate 'string "/s/" value)))))))

(define-test table-ningle-is-not-exact-for-a-literal-and-matches-through-a-newline
  ;; The reason the library compares the path with the matched template.
  (let ((application (table-bare-app '("/s/current"))))
    (is equal '(200 "/s/current" nil)
        (table-bare application :get (format nil "/s/current~C" #\Newline)))
    (is equal '(404 nil nil) (table-bare application :get "/s/current/"))
    (is equal '(404 nil nil) (table-bare application :get "/s/currentx"))))

;;; Composition: what is refused

(define-test table-composes-the-fixture-and-lists-its-routes-in-order
  (let ((table (table-fixture)))
    (true (route-table? table))
    (is equal
        '((:get "/api/v1/admin/users" "admin.listUsers")
          (:get "/api/v1/archives/bookmarks" "archives.listBookmarks")
          (:post "/api/v1/archives/bookmarks" "archives.createBookmark")
          (:get "/api/v1/archives/bookmarks/recent" "archives.recentBookmarks")
          (:get "/api/v1/archives/bookmarks/{bookmark_id}" "archives.getBookmark")
          (:patch "/api/v1/archives/bookmarks/{bookmark_id}" "archives.patchBookmark")
          (:delete "/api/v1/archives/bookmarks/{bookmark_id}" "archives.deleteBookmark")
          (:get "/api/v1/archives/bookmarks/{bookmark_id}/tags/{tag_name}" "archives.getTag")
          (:post "/api/v1/auth/sessions" "auth.createSession")
          (:get "/api/v1/auth/sessions/current" "auth.currentSession")
          (:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
          (:head "/api/v1/auth/sessions/{session_id}" "auth.headSession")
          (:delete "/api/v1/auth/sessions/{session_id}" "auth.deleteSession"))
        (table-routes-view table))))

(define-test table-route-readers-give-the-composed-route
  (let* ((table (table-fixture))
         (route (find "archives.getBookmark" (route-table-routes table)
                      :key (lambda (route) (operation-id (route-operation route)))
                      :test #'string=)))
    (true (route? route))
    (is eq :get (route-method route))
    (is equal "/api/v1/archives/bookmarks/{bookmark_id}" (route-path-template route))
    (is eq :archives (route-capability route))
    (true (operation? (route-operation route)))
    (is equal '(:authentication)
        (konbini.lib.identity:policy-form (operation-policy (route-operation route))))
    (is eq :administration
        (operation-kind (route-operation
                         (first (route-table-routes table)))))
    (is eq :admin (route-capability (first (route-table-routes table))))
    (false (route? (route-operation route)))))

(define-test table-values-are-fresh
  (let* ((table (table-fixture))
         (first-list (route-table-routes table))
         (route (first first-list))
         (template (route-path-template route)))
    (is equal (table-routes-view table) (progn (setf (first first-list) nil)
                                                (table-routes-view table)))
    (false (eq (route-path-template route) (route-path-template route)))
    (setf (char (route-path-template route) 1) #\X)
    (is equal template (route-path-template route))
    (false (eq (route-table-routes table) (route-table-routes table)))))

(define-test table-a-mount-with-no-manifest-contributes-no-route
  (let ((table (table-fixture)))
    (is equal '(:not-found nil nil) (table-answer table :get "/api/v1/empty"))
    (is equal '(:not-found nil nil) (table-answer table :get "/api/v1/empty/anything"))
    (is equal '(:not-found nil nil) (table-answer table :get "/api/v1/ops/users")))
  (let ((table (compose-route-table (table-mounts) '())))
    (true (route-table? table))
    (is equal '() (route-table-routes table))
    (is equal '(:not-found nil nil) (table-answer table :get "/api/v1/archives/bookmarks"))))

(define-test table-refuses-two-manifests-for-one-capability
  (is equal '(:invalid :duplicate-capability ())
      (table-invalid '((:archives (:get "/a" "archives.a"))
                       (:archives (:get "/b" "archives.b")))))
  ;; Even an empty manifest counts, and the reason comes before every other.
  (is equal '(:invalid :duplicate-capability ())
      (table-invalid '((:archives) (:ghost (:get "/a" "reader.a")) (:archives))))
  (is equal '(:invalid :duplicate-capability ())
      (table-invalid '((:auth (:get "/a" "x.a") (:get "/a" "x.a")) (:auth)))))

(define-test table-refuses-an-unmounted-capability
  (is equal '(:invalid :unmounted-capability ())
      (table-invalid '((:ghost (:get "/a" "ghost.a")))))
  (is equal '(:invalid :unmounted-capability ())
      (table-invalid '((:archives (:get "/a" "archives.a")) (:ghost))))
  ;; before an operation fault
  (is equal '(:invalid :unmounted-capability ())
      (table-invalid '((:archives (:get "/a" "reader.a")) (:ghost)))))

(defun table-condition (cap-specs &rest keys)
  "The COMPOSITION-INVALID that composing CAP-SPECS signals."
  (handler-case (progn (apply #'compose-route-table (table-mounts) (table-manifests cap-specs) keys)
                       :composed)
    (composition-invalid (condition) condition)))

(define-test table-the-condition-names-the-capabilities-at-fault
  ;; each once, sorted by name, whatever the order given
  (let ((condition (table-condition '((:auth) (:archives) (:auth (:get "/a" "auth.a"))
                                      (:archives) (:archives) (:admin)))))
    (is eq :duplicate-capability (composition-invalid-reason condition))
    (is equal '(:archives :auth) (composition-invalid-capabilities condition))
    (is equal '() (composition-invalid-operations condition)))
  (let ((condition (table-condition '((:zeta) (:archives) (:ghost) (:auth) (:zeta-b)))))
    (is eq :unmounted-capability (composition-invalid-reason condition))
    (is equal '(:ghost :zeta :zeta-b) (composition-invalid-capabilities condition))
    (is equal '() (composition-invalid-operations condition)))
  (let ((condition (table-condition '((:ghost (:get "/a" "ghost.a")) (:archives)))))
    (is equal '(:ghost) (composition-invalid-capabilities condition)))
  ;; the duplicate comes first, and only duplicated capabilities are named
  (let ((condition (table-condition '((:ghost) (:archives) (:archives)))))
    (is eq :duplicate-capability (composition-invalid-reason condition))
    (is equal '(:archives) (composition-invalid-capabilities condition)))
  ;; no capability is at fault in the other reasons
  (dolist (cap-specs '(((:archives (:get "/a" "reader.a")))
                       ((:archives (:get "/a" "archives.a") (:get "/a" "archives.a")))
                       ((:archives (:get "/a/{x}" "archives.a") (:get "/a/{y}" "archives.b")))
                       ((:archives (:head "/a" "archives.h")))))
    (let ((condition (table-condition cap-specs)))
      (true (typep condition 'composition-invalid))
      (is equal '() (composition-invalid-capabilities condition))
      (true (composition-invalid-operations condition)))))

(define-test table-the-condition-readers-return-fresh-lists
  (let ((condition (table-condition '((:ghost) (:zeta)))))
    (false (eq (composition-invalid-capabilities condition)
               (composition-invalid-capabilities condition)))
    (setf (first (composition-invalid-capabilities condition)) :changed)
    (is equal '(:ghost :zeta) (composition-invalid-capabilities condition)))
  (let ((condition (table-condition '((:archives (:get "/a" "reader.a") (:get "/b" "reader.b"))))))
    (is equal '("reader.a" "reader.b") (composition-invalid-operations condition))
    (false (eq (composition-invalid-operations condition)
               (composition-invalid-operations condition)))
    (setf (first (composition-invalid-operations condition)) "changed")
    (is equal '("reader.a" "reader.b") (composition-invalid-operations condition))))

(define-test table-the-expected-type-of-a-type-error-is-a-type
  (let ((mounts (table-mounts)))
    (flet ((expected (thunk)
             (handler-case (progn (funcall thunk) :no-error)
               (type-error (condition)
                 (list (type-error-datum condition) (type-error-expected-type condition))))))
      (dolist (bad (list :not-a-list 5 (list :archives) (list (cons "archives" nil))
                         (list (cons :archives nil))))
        (destructuring-bind (datum type) (expected (lambda () (compose-route-table mounts bad)))
          (is eq bad datum)
          ;; the type specifier must be one the compiler knows
          (false (typep datum type))
          (true (typep '() type))))
      (dolist (bad (list :not-a-list 5 (list "a") (list (cons "a" "/api/v1/a"))
                         (list (cons nil "/api/v1/a"))))
        (destructuring-bind (datum type) (expected (lambda () (validate-mounts bad)))
          (is eq bad datum)
          (false (typep datum type))
          (true (typep '() type)))))))

(define-test table-refuses-an-operation-outside-its-capability
  (is equal '(:invalid :operation-outside-capability ("reader.listFeeds"))
      (table-invalid '((:archives (:get "/a" "reader.listFeeds") (:get "/b" "archives.b")))))
  ;; every one, each once, sorted whatever the order given
  (is equal '(:invalid :operation-outside-capability
              ("archives-old.list" "archivesx.foo" "old-archives.list" "reader.listFeeds"))
      (table-invalid '((:archives (:get "/a" "reader.listFeeds") (:get "/b" "archivesx.foo")
                       (:get "/c" "archives-old.list") (:get "/d" "archives.d")
                       (:get "/e" "old-archives.list")))))
  ;; the prefix is found at the start of the identifier, never inside it
  (is equal '(:invalid :operation-outside-capability ("old-archives.list"))
      (table-invalid '((:archives (:get "/e" "old-archives.list")))))
  ;; the same identifier twice is reported once
  (is equal '(:invalid :operation-outside-capability ("reader.a"))
      (table-invalid '((:archives (:get "/a" "reader.a") (:post "/a" "reader.a")))))
  ;; in another manifest too, and the prefix is the capability's own
  (is equal '(:invalid :operation-outside-capability ("archives.a"))
      (table-invalid '((:auth (:get "/a" "archives.a") (:get "/b" "auth.b")))))
  ;; a capability with a hyphen
  (let ((mounts (validate-mounts '((:my-team . "/api/v1/my-team")))))
    (true (route-table?
           (compose-route-table
            mounts (table-manifests '((:my-team (:get "/a" "my-team.a"))))))))
  ;; before duplicate identifiers
  (is equal '(:invalid :operation-outside-capability ("reader.a"))
      (table-invalid '((:archives (:get "/a" "reader.a") (:get "/b" "archives.b")
                       (:get "/c" "archives.b"))))))

(define-test table-refuses-a-duplicate-operation-id
  (is equal '(:invalid :duplicate-operation-id ("archives.a"))
      (table-invalid '((:archives (:get "/a" "archives.a") (:get "/b" "archives.a")))))
  ;; three times, still once; two identifiers sorted
  (is equal '(:invalid :duplicate-operation-id ("archives.a" "archives.z"))
      (table-invalid '((:archives (:get "/z1" "archives.z") (:get "/a1" "archives.a")
                       (:get "/z2" "archives.z") (:get "/a2" "archives.a")
                       (:get "/a3" "archives.a") (:get "/ok" "archives.ok")))))
  ;; in two manifests: the second's identifier must lie outside its capability, so
  ;; use identifiers of the shared prefix through the administration cap names
  (is equal '(:invalid :operation-outside-capability ("archives.a"))
      (table-invalid '((:archives (:get "/a" "archives.a")) (:auth (:get "/a" "archives.a")))))
  ;; before duplicate routes
  (is equal '(:invalid :duplicate-operation-id ("archives.a"))
      (table-invalid '((:archives (:get "/a" "archives.a") (:get "/a" "archives.a"))))))

(define-test table-refuses-a-duplicate-route
  (is equal '(:invalid :duplicate-route ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/items/{item_id}" "archives.b")
                       (:get "/items/{item_id}" "archives.a")))))
  ;; every operation of every such pair, sorted
  (is equal '(:invalid :duplicate-route ("archives.a" "archives.b" "archives.c" "archives.d"))
      (table-invalid '((:archives (:get "/x" "archives.d") (:get "/y" "archives.a")
                       (:get "/x" "archives.c") (:get "/y" "archives.b")
                       (:post "/x" "archives.e")))))
  ;; one method each is not a duplicate
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/x" "archives.a") (:post "/x" "archives.b")
                              (:delete "/x" "archives.c"))))))))

(define-test table-refuses-ambiguous-templates
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/items/{item_id}" "archives.b")
                       (:get "/items/{id}" "archives.a")))))
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b" "archives.c"))
      (table-invalid '((:archives (:get "/items/{one}/x/{two}" "archives.c")
                       (:get "/items/{a}/x/{b}" "archives.a")
                       (:get "/items/{two}/x/{one}" "archives.b")))))
  ;; the method does not matter (ADR 0003)
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/items/{item_id}" "archives.a")
                       (:post "/items/{id}" "archives.b")))))
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/bookmarks/{bookmark_id}" "archives.a")
                       (:patch "/bookmarks/{id}" "archives.b")))))
  ;; only the operations on the ambiguous templates are reported
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b" "archives.c"))
      (table-invalid '((:archives (:get "/items/{item_id}" "archives.a")
                       (:delete "/items/{item_id}" "archives.c")
                       (:post "/items/{id}" "archives.b")
                       (:get "/other/{x}" "archives.z")))))
  ;; one template under several methods is no fault
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/items/{item_id}" "archives.a")
                              (:post "/items/{item_id}" "archives.b")))))))
  ;; a literal beside a parameter is no fault
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/sessions/current" "archives.a")
                              (:get "/sessions/{session_id}" "archives.b"))))))))

(define-test table-refuses-crossing-templates
  ;; each has a literal where the other has a parameter, and both match /a/b/c
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}/c" "archives.a") (:post "/a/b/{y}" "archives.b")))))
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}/c" "archives.a") (:get "/a/b/{y}" "archives.b")))))
  ;; the same in the other order, and with the parameters first
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/{x}/b" "archives.b") (:get "/a/{y}" "archives.a")))))
  ;; every operation on a crossing template, each once, sorted; no other
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b" "archives.c" "archives.d"))
      (table-invalid '((:archives (:get "/a/{x}/c" "archives.d") (:delete "/a/{x}/c" "archives.a")
                       (:get "/a/b/{y}" "archives.c") (:post "/a/b/{y}" "archives.b")
                       (:get "/z" "archives.z") (:get "/q/{x}" "archives.y")))))
  ;; a template that crosses two others is reported once, with both
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b" "archives.c"))
      (table-invalid '((:archives (:get "/a/{x}/c/{z}" "archives.a")
                       (:get "/a/b/{y}/d" "archives.b") (:get "/a/{w}/{v}/e" "archives.c")))))
  ;; a template that only has literals beside parameters is not at fault
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}/{z}" "archives.o")
                       (:get "/a/{x}/c/{z}" "archives.a") (:get "/a/b/{y}/d" "archives.b")))))
  ;; not crossing: only one side has an extra literal
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:auth (:get "/sessions/current" "auth.a")
                              (:get "/sessions/{session_id}" "auth.b")))))))
  ;; not crossing: no path matches both
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/a/{x}/c" "archives.a") (:get "/a/b/d" "archives.b")
                              (:get "/z/{x}/c" "archives.c") (:get "/y/b/{y}" "archives.d")))))))
  ;; not crossing: other lengths
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/a/{x}" "archives.a") (:get "/a/b/{y}" "archives.b")
                              (:get "/{x}/{w}" "archives.c")))))))
  ;; not crossing: other lengths, even where each has a literal over a parameter
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/{x}/b" "archives.a") (:get "/a/{y}/c" "archives.b")))))))
  ;; a chain of templates, each with the literals of the one before and more
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/{a}/{b}/{c}" "archives.a") (:get "/x/{b}/{c}" "archives.b")
                              (:get "/x/y/{c}" "archives.c") (:get "/x/y/z" "archives.d"))))))))

(define-test table-refuses-an-inconsistent-head
  (is equal '(:invalid :head-inconsistent ("archives.h"))
      (table-invalid '((:archives (:head "/a" "archives.h")))))
  (is equal '(:invalid :head-inconsistent ("archives.h"))
      (table-invalid '((:archives (:get "/a" "archives.g") (:head "/b" "archives.h")))))
  ;; the template is compared whole, and a GET and a HEAD that differ in a
  ;; parameter's name are ambiguous before they are inconsistent
  (is equal '(:invalid :ambiguous-templates ("archives.g" "archives.h"))
      (table-invalid '((:archives (:get "/a/{x}" "archives.g") (:head "/a/{y}" "archives.h")))))
  (is equal '(:invalid :head-inconsistent ("archives.h"))
      (table-invalid '((:archives (:get "/a" "archives.g" :non-json) (:head "/a" "archives.h")))))
  (is equal '(:invalid :head-inconsistent ("archives.h"))
      (table-invalid '((:archives (:get "/a" "archives.g" :normal (:authentication))
                       (:head "/a" "archives.h" :normal (:permission :admin))))))
  ;; every HEAD at fault, sorted; the GET is never reported
  (is equal '(:invalid :head-inconsistent ("archives.h1" "archives.h2"))
      (table-invalid '((:archives (:head "/b" "archives.h2") (:head "/a" "archives.h1")
                       (:get "/c" "archives.g")))))
  ;; a consistent HEAD composes
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:archives (:get "/a" "archives.g" :non-json (:permission :admin))
                              (:head "/a" "archives.h" :non-json (:permission :admin)))))))))

(define-test table-refuses-administration-outside-the-administration-capability
  (is equal '(:invalid :administration-outside-admin ("archives.a"))
      (table-invalid '((:archives (:get "/a" "archives.a" :administration)
                       (:get "/b" "archives.b")))))
  (is equal '(:invalid :administration-outside-admin ("archives.a" "auth.z"))
      (table-invalid '((:auth (:get "/z" "auth.z" :administration))
                       (:archives (:get "/a" "archives.a" :administration)))))
  ;; ADMINISTRATION names the capability that owns the namespace
  (is equal '(:invalid :administration-outside-admin ("admin.a"))
      (table-invalid '((:admin (:get "/a" "admin.a" :administration)))
                     :administration :ops))
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:ops (:get "/a" "ops.a" :administration))))
          :administration :ops))))

(define-test table-refuses-a-normal-operation-under-administration
  (is equal '(:invalid :normal-under-administration ("admin.a" "admin.b"))
      (table-invalid '((:admin (:get "/b" "admin.b" :normal)
                       (:get "/a" "admin.a" :normal)
                       (:get "/c" "admin.c" :administration)))))
  ;; every other kind is refused, a non-JSON one too (MD-LIF-60)
  (is equal '(:invalid :normal-under-administration ("admin.a"))
      (table-invalid '((:admin (:get "/a" "admin.a" :non-json)
                       (:get "/b" "admin.b" :administration)))))
  (is equal '(:invalid :normal-under-administration ("admin.a" "admin.b"))
      (table-invalid '((:admin (:get "/a" "admin.a" :non-json)
                       (:get "/b" "admin.b" :normal)))))
  (is equal '(:invalid :normal-under-administration ("ops.a"))
      (table-invalid '((:ops (:get "/a" "ops.a" :normal))) :administration :ops))
  ;; with :OPS as the administration capability, :ADMIN is an ordinary one
  (true (route-table?
         (compose-route-table
          (table-mounts)
          (table-manifests '((:admin (:get "/a" "admin.a" :normal))))
          :administration :ops))))

;;; The administration groups (Phase 3 plan, WP10)

(defun table-group-outcome (cap-specs group-specs &rest keys)
  "As TABLE-INVALID, with GROUP-SPECS, a list like CAP-SPECS, as the groups."
  (apply #'table-invalid cap-specs :groups (table-manifests group-specs) keys))

(defparameter *table-ordinary-specs*
  '((:archives (:get "/a" "archives.a")) (:auth (:get "/a" "auth.a"))))

(define-test table-composes-each-group-below-the-segment-of-its-capability
  (destructuring-bind (outcome table)
      (table-group-outcome *table-ordinary-specs*
                           '((:auth (:get "/users" "auth.users" :administration)
                              (:delete "/users/{id}" "auth.deleteUser" :administration))
                             (:archives (:get "/users" "archives.users" :administration))))
    (is eq :ok outcome)
    (is equal '((:get "/api/v1/admin/archives/users" "archives.users")
                (:get "/api/v1/admin/auth/users" "auth.users")
                (:delete "/api/v1/admin/auth/users/{id}" "auth.deleteUser")
                (:get "/api/v1/archives/a" "archives.a")
                (:get "/api/v1/auth/a" "auth.a"))
        (table-routes-view table))
    ;; the route is the contributing capability's, below its group
    (is equal '((:archives "/api/v1/admin/archives") (:auth "/api/v1/admin/auth")
                (:auth "/api/v1/admin/auth") (:archives "/api/v1/archives")
                (:auth "/api/v1/auth"))
        (mapcar (lambda (route) (list (route-capability route) (route-mount route)))
                (route-table-routes table)))
    (is equal '(:found (:delete "/api/v1/admin/auth/users/{id}" "auth.deleteUser")
                (("id" . "7")))
        (table-answer table :delete "/api/v1/admin/auth/users/7"))
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :post "/api/v1/admin/archives/users"))
    (dolist (path '("/api/v1/admin" "/api/v1/admin/archives" "/api/v1/admin/users"
                    "/api/v1/admin/archives/users/7" "/api/v1/archives/users"))
      (is equal '(:not-found nil nil) (table-answer table :get path) "~A" path))))

(define-test table-a-group-cannot-stand-below-another-groups-segment
  ;; The plan's watched failure: whatever its template says, it is below its own.
  (destructuring-bind (outcome table)
      (table-group-outcome *table-ordinary-specs*
                           '((:auth (:get "/archives/users" "auth.users" :administration))
                             (:archives (:get "/users" "archives.users" :administration))))
    (is eq :ok outcome)
    (is equal '("/api/v1/admin/archives/users" "/api/v1/admin/auth/archives/users")
        (subseq (mapcar #'route-path-template (route-table-routes table)) 0 2))))

(define-test table-a-group-has-the-mount-of-the-administration-capability
  (is equal "/api/v1/admin/archives" (group-mount-of (table-mounts) :archives))
  (is equal "/api/v1/admin/archives" (group-mount-of (table-mounts) "archives"))
  (is equal "/api/v1/ops/archives" (group-mount-of (table-mounts) :archives :administration :ops))
  (is eq nil (group-mount-of (table-mounts) :archives :administration :none))
  (fail (group-mount-of (table-mounts) 'archives) 'type-error)
  (fail (group-mount-of nil :archives) 'type-error)
  (is equal '((:get "/api/v1/archives/a" "archives.a")
              (:get "/api/v1/auth/a" "auth.a")
              (:get "/api/v1/ops/archives/b" "archives.b"))
      (table-routes-view
       (second (table-group-outcome *table-ordinary-specs*
                                    '((:archives (:get "/b" "archives.b" :administration)))
                                    :administration :ops)))))

(define-test table-a-group-takes-administrative-operations-only-and-the-ordinary-manifest-none
  (is equal '(:invalid :administration-outside-admin ("archives.x"))
      (table-group-outcome '((:archives (:get "/x" "archives.x" :administration)))
                           '((:archives (:get "/b" "archives.b" :administration)))))
  (dolist (kind '(:normal :non-json))
    (is equal '(:invalid :normal-under-administration ("archives.b"))
        (table-group-outcome *table-ordinary-specs*
                             (list (list :archives
                                         (list :get "/b" "archives.b" kind
                                               '(:permission :admin))))))))

(define-test table-an-administrative-operation-requires-the-permission-admin
  (flet ((outcome (policy &optional (method :get))
           (first (table-compose-outcome
                   (table-mounts) (table-manifests *table-ordinary-specs*)
                   :groups
                   (list (cons :archives
                               (read-route-manifest
                                (list :operations
                                      (list (append (table-op-plist (list method "/b" "archives.b"
                                                                          :administration policy))
                                                    '(:request (:authentication :required
                                                                :principal :session))))))))))))
    (dolist (policy '((:permission :admin)
                      (:all-of (:session-principal) (:permission :admin))
                      (:any-of (:permission :admin)
                       (:all-of (:permission :admin) (:session-principal)))))
      (is eq :ok (outcome policy) "~S" policy))
    (dolist (policy '((:authentication) (:session-principal)
                      (:all-of (:authentication) (:session-principal))
                      (:any-of (:permission :admin) (:session-principal))))
      (dolist (method '(:get :post :put :delete))
        (is eq :invalid (outcome policy method) "~S ~S" method policy)))
    (is eq :ok (outcome '(:permission :admin) :delete)))
  (is equal '(:invalid :administration-without-admin ("archives.b" "archives.c"))
      (table-group-outcome
       *table-ordinary-specs*
       '((:archives (:get "/c" "archives.c" :administration (:any-of (:authentication)
                                                              (:permission :admin)))
          (:get "/d" "archives.d" :administration)
          (:get "/b" "archives.b" :administration (:authentication))))))
  ;; one without authentication has the policy :PUBLIC
  (is equal '(:invalid :administration-without-admin ("archives.b"))
      (table-compose-outcome
       (table-mounts) (table-manifests *table-ordinary-specs*)
       :groups (list (cons :archives
                           (read-route-manifest
                            (list :operations
                                  (list (append (table-op-plist '(:get "/b" "archives.b"
                                                                  :administration :public))
                                                '(:request (:authentication :none)))))))))))

(define-test table-a-group-is-held-to-the-rules-of-every-operation
  (let ((group '((:archives (:get "/b" "archives.b" :administration)))))
    ;; the prefix is the contributing capability's
    (is equal '(:invalid :operation-outside-capability ("admin.b" "auth.b"))
        (table-group-outcome *table-ordinary-specs*
                             '((:archives (:get "/b" "auth.b" :administration)
                                (:get "/c" "admin.b" :administration)))))
    ;; identifiers are one namespace with the ordinary ones
    (is equal '(:invalid :duplicate-operation-id ("archives.a"))
        (table-group-outcome *table-ordinary-specs*
                             '((:archives (:get "/b" "archives.a" :administration)))))
    ;; a route of the administration capability's own may not be a group's
    (is equal '(:invalid :duplicate-route ("admin.b" "archives.b"))
        (table-group-outcome (append '((:admin (:get "/archives/b" "admin.b" :administration)))
                                     *table-ordinary-specs*)
                             group))
    (flet ((faulty (mounts manifests groups)
             (handler-case (progn (compose-route-table mounts (table-manifests manifests)
                                                       :groups groups)
                                  :composed)
               (composition-invalid (condition)
                 (list (composition-invalid-reason condition)
                       (composition-invalid-capabilities condition)))))
           (groups (specs) (table-manifests specs)))
      (is equal '(:duplicate-capability (:archives))
          (faulty (table-mounts) *table-ordinary-specs* (groups (append group group))))
      (is equal '(:group-without-capability (:archives))
          (faulty (table-mounts) '((:auth (:get "/a" "auth.a"))) (groups group)))
      (is equal '(:unmounted-capability (:admin))
          (faulty (validate-mounts (list (cons :archives "/api/v1/archives")
                                         (cons :auth "/api/v1/auth")))
                  *table-ordinary-specs* (groups group)))))
  (dolist (bad (list :not-a-list (list :archives) (list (cons :archives nil))))
    (fail (compose-route-table (table-mounts) (table-manifests *table-ordinary-specs*)
                               :groups bad)
        'type-error)))

(define-test table-reports-the-first-reason-in-the-documented-order
  ;; Each pair has two faults; the earlier of the documented list wins.
  (is equal '(:invalid :operation-outside-capability ("reader.a"))
      (table-invalid '((:archives (:get "/a" "reader.a" :administration)))))
  (is equal '(:invalid :duplicate-operation-id ("archives.a"))
      (table-invalid '((:archives (:head "/h" "archives.a") (:get "/g" "archives.a")))))
  (is equal '(:invalid :duplicate-route ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}" "archives.a") (:get "/a/{x}" "archives.b")
                       (:head "/z" "archives.h")))))
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}" "archives.a") (:get "/a/{y}" "archives.b")
                       (:head "/z" "archives.h")))))
  (is equal '(:invalid :ambiguous-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}" "archives.a") (:post "/a/{y}" "archives.b")
                       (:get "/c/{x}/d" "archives.c") (:get "/c/e/{y}" "archives.e")))))
  (is equal '(:invalid :crossing-templates ("archives.a" "archives.b"))
      (table-invalid '((:archives (:get "/a/{x}/c" "archives.a") (:get "/a/b/{y}" "archives.b")
                       (:head "/z" "archives.h")))))
  (is equal '(:invalid :head-inconsistent ("archives.h"))
      (table-invalid '((:archives (:head "/z" "archives.h")
                       (:get "/a" "archives.a" :administration)))))
  (is equal '(:invalid :administration-outside-admin ("archives.a"))
      (table-invalid '((:archives (:get "/a" "archives.a" :administration))
                       (:admin (:get "/b" "admin.b" :normal))))))

(define-test table-signals-a-type-error-for-bad-arguments
  (let ((mounts (table-mounts))
        (manifests (table-manifests '((:archives (:get "/a" "archives.a"))))))
    (dolist (bad (list nil '() '((:archives . "/api/v1/archives")) "mounts" 1 :mounts))
      (fail (compose-route-table bad manifests) 'type-error))
    (fail (compose-route-table mounts :not-a-list) 'type-error)
    (fail (compose-route-table mounts 5) 'type-error)
    (fail (compose-route-table mounts (list :archives)) 'type-error)
    (fail (compose-route-table mounts (list (cons "archives" (cdr (first manifests)))))
          'type-error)
    (fail (compose-route-table mounts (list (cons nil (cdr (first manifests))))) 'type-error)
    (fail (compose-route-table mounts (list (cons :archives nil))) 'type-error)
    (fail (compose-route-table mounts (list (cons :archives '(:operations ())))) 'type-error)
    (fail (compose-route-table mounts (cons (first manifests) :dotted)) 'type-error)
    (let ((circular (list (first manifests))))
      (setf (cdr circular) circular)
      (fail (compose-route-table mounts circular) 'type-error))
    (fail (compose-route-table mounts manifests :administration "admin") 'type-error)
    (fail (compose-route-table mounts manifests :administration nil) 'type-error)
    (fail (compose-route-table mounts manifests :administration 5) 'type-error)
    (true (route-table? (compose-route-table mounts manifests :administration :admin)))))

(define-test table-signals-a-type-error-for-the-wrong-kind-of-value
  (let* ((table (table-fixture))
         (route (first (route-table-routes table))))
    (dolist (bad (list nil '() 1 "table" :table route (list table)))
      (fail (route-table-routes bad) 'type-error)
      (fail (find-route bad :get "/x") 'type-error))
    (dolist (bad (list nil 1 "route" :route table (route-operation route)))
      (fail (route-method bad) 'type-error)
      (fail (route-path-template bad) 'type-error)
      (fail (route-capability bad) 'type-error)
      (fail (route-operation bad) 'type-error))
    (dolist (bad (list nil "get" 5 'get '(:get) route))
      (fail (find-route table bad "/x") 'type-error))
    (dolist (bad (list nil :path 5 #\/ '("/x") (list 1) #(1)))
      (fail (find-route table :get bad) 'type-error))
    (false (route-table? route))
    (false (route? table))))

(define-test table-composing-and-looking-up-never-call-a-handler-factory
  ;; Every fixture factory signals. Composing and looking up survive.
  (let ((table (table-fixture)))
    (is eq :found (find-route table :get "/api/v1/archives/bookmarks"))
    (is eq :found (find-route table :head "/api/v1/auth/sessions/abc"))
    (is eq :method-not-allowed (find-route table :put "/api/v1/auth/sessions/abc"))
    (is eq :not-found (find-route table :get "/nowhere"))
    (true (functionp (operation-handler-factory
                      (route-operation (first (route-table-routes table))))))))

;;; The lookup

(defparameter *table-bookmark-id-get*
  '(:get "/api/v1/archives/bookmarks/{bookmark_id}" "archives.getBookmark"))

(define-test table-finds-a-route-and-its-parameters
  (let ((table (table-fixture)))
    (is equal '(:found (:get "/api/v1/archives/bookmarks" "archives.listBookmarks") ())
        (table-answer table :get "/api/v1/archives/bookmarks"))
    (is equal (list :found *table-bookmark-id-get* '(("bookmark_id" . "abc")))
        (table-answer table :get "/api/v1/archives/bookmarks/abc"))
    (is equal '(:found (:delete "/api/v1/archives/bookmarks/{bookmark_id}"
                        "archives.deleteBookmark")
                (("bookmark_id" . "abc")))
        (table-answer table :delete "/api/v1/archives/bookmarks/abc"))
    (is equal '(:found (:patch "/api/v1/archives/bookmarks/{bookmark_id}" "archives.patchBookmark")
                (("bookmark_id" . "abc")))
        (table-answer table :patch "/api/v1/archives/bookmarks/abc"))
    (is equal '(:found (:get "/api/v1/archives/bookmarks/{bookmark_id}/tags/{tag_name}"
                        "archives.getTag")
                (("bookmark_id" . "b1") ("tag_name" . "t2")))
        (table-answer table :get "/api/v1/archives/bookmarks/b1/tags/t2"))
    (is equal '(:found (:post "/api/v1/archives/bookmarks" "archives.createBookmark") ())
        (table-answer table :post "/api/v1/archives/bookmarks"))))

(define-test table-the-parameter-value-is-the-segment-unchanged
  (let ((table (table-fixture)))
    (dolist (value (list "a.b" "a b" " a" "a " " " ":x" "*" "%2F" "é" "日本" "a#b" "a\\b" "-" "..." ".a" "a."
                         "UPPER" "x_y" "{a}" (string (code-char 128)) (string (code-char 160))
                         (string (code-char 128512)) "current-ish" "0"))
      (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                      (list (cons "session_id" value)))
          (table-answer table :get (concatenate 'string "/api/v1/auth/sessions/" value))))))

(define-test table-a-parameter-matches-no-empty-segment-and-no-question-mark
  (let ((table (table-fixture)))
    (dolist (path '("/api/v1/auth/sessions/" "/api/v1/auth/sessions/a?b" "/api/v1/auth/sessions/?"
                    "/api/v1/auth/sessions/a/b" "/api/v1/auth/sessions//"
                    "/api/v1/archives/bookmarks//tags/x" "/api/v1/archives/bookmarks/b/tags/"
                    "/api/v1/archives/bookmarks/b?/tags/x"))
      (is equal '(:not-found nil nil) (table-answer table :get path)))))

(define-test table-matching-is-exact-and-nothing-is-normalized
  (let ((table (table-fixture)))
    (dolist (path (list "/api/v1/archives/bookmarks/"
                        "/api/v1/archives//bookmarks"
                        "/api/v1//archives/bookmarks"
                        "/api/v1/Archives/bookmarks"
                        "/api/v1/archives/Bookmarks"
                        "/API/v1/archives/bookmarks"
                        "/api/v1/archives/./bookmarks"
                        "/api/v1/archives/bookmarks/../bookmarks"
                        "/api/v1/archives/bookmarks/abc/"
                        "/api/v1/archives/bookmarks/abc/tags"
                        "/api/v1/archives"
                        "/api/v1/archives/"
                        "/api/v1/archives/bookmark"
                        "/api/v1/archives/bookmarksx"
                        "/api/v1/archives/bookmarks%2Fabc/x"
                        "/api/v1"
                        "/"
                        ""
                        "api/v1/archives/bookmarks"
                        "/api/v1/archives/bookmarks?x=1"
                        "/api/v1/archives/bookmarks#x"
                        " /api/v1/archives/bookmarks"
                        "/api/v1/archives/bookmarks "
                        (format nil "/api/v1/archives/bookmarks~C" #\Newline)
                        (format nil "/api/v1/archives/bookmarks~C" #\Return)
                        (format nil "~C/api/v1/archives/bookmarks" #\Newline)
                        (format nil "/api/v1/archives/bookmarks~C" (code-char 0))
                        (format nil "/api/v1/archives/book~Cmarks" #\Newline)
                        "/api/v1/archives/bookmarks/recent/"
                        (format nil "/api/v1/auth/sessions~C" #\Newline)))
      (is equal (list path :not-found)
          (list path (first (table-answer table :get path)))))))

(define-test table-a-path-with-a-control-character-is-never-found
  ;; Ningle alone would give "current" plus a newline to the literal route.
  (let ((table (table-fixture)))
    (dolist (code (append (alexandria:iota 32) '(127)))
      (let ((c (string (code-char code))))
        (dolist (path (list (concatenate 'string "/api/v1/auth/sessions/current" c)
                            (concatenate 'string "/api/v1/auth/sessions/a" c "b")
                            (concatenate 'string "/api/v1/auth/sessions/" c "a")
                            (concatenate 'string "/api/v1/auth/sessions/" c)
                            (concatenate 'string c "/api/v1/auth/sessions/a")
                            (concatenate 'string "/api/v1/archives/bookmarks/recent" c)
                            (concatenate 'string "/api/v1/archives/bookm" c "arks")
                            (concatenate 'string "/api/v1/archives/bookmarks" c)))
          (is equal (list code path '(:not-found nil nil))
              (list code path (table-answer table :get path)))
          (is equal '(:not-found nil nil) (table-answer table :delete path)))))
    ;; the character just above and the next one below are values like any other
    (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                    (list (cons "session_id" (string (code-char 32)))))
        (table-answer table :get (concatenate 'string "/api/v1/auth/sessions/" (string (code-char 32)))))
    (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                    (list (cons "session_id" (string (code-char 128)))))
        (table-answer table :get (concatenate 'string "/api/v1/auth/sessions/" (string (code-char 128)))))))

(define-test table-a-path-with-a-dot-segment-is-never-found
  (let ((table (table-fixture)))
    (dolist (path '("/api/v1/auth/sessions/."
                    "/api/v1/auth/sessions/.."
                    "/api/v1/auth/./sessions/abc"
                    "/api/v1/auth/../auth/sessions/abc"
                    "/api/v1/archives/bookmarks/./tags/x"
                    "/api/v1/archives/bookmarks/b/tags/.."
                    "/api/v1/archives/bookmarks/b/tags/."
                    "/./api/v1/archives/bookmarks"
                    "/../api/v1/archives/bookmarks"
                    "/api/v1/archives/bookmarks/../bookmarks"
                    "/api/v1/archives/bookmarks/."
                    "/api/v1/archives/bookmarks/.."))
      (dolist (method '(:get :head :delete :put))
        (is equal (list path '(:not-found nil nil))
            (list path (table-answer table method path)))))
    ;; a dot inside a segment, and three dots, are an ordinary value
    (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                    '(("session_id" . "...")))
        (table-answer table :get "/api/v1/auth/sessions/..."))
    (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                    '(("session_id" . ".a")))
        (table-answer table :get "/api/v1/auth/sessions/.a"))))

(define-test table-built-under-any-reader-settings-matches-the-same
  ;; Myway reads each parameter's name with the reader.
  (dolist (case '(:downcase :invert :preserve :upcase))
    (let ((copy (copy-readtable nil))
          (*print-case* :downcase))
      (setf (readtable-case copy) case)
      (let ((table (let ((*readtable* copy)) (table-fixture))))
        (is equal (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                        '(("session_id" . "abc")))
            (table-answer table :get "/api/v1/auth/sessions/abc"))
        (is equal (list :found '(:get "/api/v1/archives/bookmarks/{bookmark_id}/tags/{tag_name}"
                                 "archives.getTag")
                        '(("bookmark_id" . "b1") ("tag_name" . "t2")))
            (let ((*readtable* copy))
              (table-answer table :get "/api/v1/archives/bookmarks/b1/tags/t2")))))))

(define-test table-the-literal-wins-for-every-method
  (let ((table (table-fixture)))
    (is equal '(:found (:get "/api/v1/auth/sessions/current" "auth.currentSession") ())
        (table-answer table :get "/api/v1/auth/sessions/current"))
    ;; /sessions/current has only GET: a DELETE is 405 and never reaches the
    ;; DELETE of /sessions/{session_id}
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :delete "/api/v1/auth/sessions/current"))
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :post "/api/v1/auth/sessions/current"))
    (is equal (list :found '(:delete "/api/v1/auth/sessions/{session_id}" "auth.deleteSession")
                    '(("session_id" . "other")))
        (table-answer table :delete "/api/v1/auth/sessions/other"))
    ;; an explicit HEAD on the parameter template does not catch the literal's HEAD
    (is equal '(:found (:get "/api/v1/auth/sessions/current" "auth.currentSession") ())
        (table-answer table :head "/api/v1/auth/sessions/current"))
    (is equal (list :found '(:head "/api/v1/auth/sessions/{session_id}" "auth.headSession")
                    '(("session_id" . "other")))
        (table-answer table :head "/api/v1/auth/sessions/other"))
    (is equal '(:found (:get "/api/v1/archives/bookmarks/recent" "archives.recentBookmarks") ())
        (table-answer table :get "/api/v1/archives/bookmarks/recent"))
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :delete "/api/v1/archives/bookmarks/recent"))))

(define-test table-answers-405-with-the-allow-set-in-method-order
  (let ((table (table-fixture)))
    (is equal '(:method-not-allowed (:get :head :post) nil)
        (table-answer table :delete "/api/v1/archives/bookmarks"))
    ;; GET, DELETE and PATCH here, so HEAD comes from the GET; OPTIONS never
    (is equal '(:method-not-allowed (:get :head :patch :delete) nil)
        (table-answer table :post "/api/v1/archives/bookmarks/abc"))
    (is equal '(:method-not-allowed (:get :head :delete) nil)
        (table-answer table :put "/api/v1/auth/sessions/abc"))
    (is equal '(:method-not-allowed (:get :head :post) nil)
        (table-answer table :options "/api/v1/archives/bookmarks"))
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :propfind "/api/v1/admin/users"))
    (is equal '(:method-not-allowed (:get :head) nil)
        (table-answer table :made-up "/api/v1/admin/users"))
    (is equal '(:method-not-allowed (:post) nil)
        (table-answer table :get "/api/v1/auth/sessions"))
    ;; a HEAD route and no GET cannot be composed, so :HEAD in Allow means a GET
    (is equal '(:not-found nil nil) (table-answer table :made-up "/nowhere"))
    (is equal '(:not-found nil nil) (table-answer table :options "/nowhere"))))

(define-test table-head-is-derived-from-get
  (let ((table (table-fixture)))
    (is equal '(:found (:get "/api/v1/archives/bookmarks" "archives.listBookmarks") ())
        (table-answer table :head "/api/v1/archives/bookmarks"))
    (is equal (list :found *table-bookmark-id-get* '(("bookmark_id" . "abc")))
        (table-answer table :head "/api/v1/archives/bookmarks/abc"))
    (is equal '(:found (:get "/api/v1/admin/users" "admin.listUsers") ())
        (table-answer table :head "/api/v1/admin/users"))
    ;; an explicit HEAD wins over the derived one
    (is equal (list :found '(:head "/api/v1/auth/sessions/{session_id}" "auth.headSession")
                    '(("session_id" . "abc")))
        (table-answer table :head "/api/v1/auth/sessions/abc"))
    ;; no GET, no HEAD
    (is equal '(:method-not-allowed (:post) nil)
        (table-answer table :head "/api/v1/auth/sessions"))
    (is equal '(:not-found nil nil) (table-answer table :head "/api/v1/archives/nowhere"))))

(define-test table-the-answers-are-fresh
  (let ((table (table-fixture))
        (path "/api/v1/archives/bookmarks/b1/tags/t2"))
    (multiple-value-bind (kind route parameters) (find-route table :get path)
      (declare (ignore kind route))
      (setf (cdr (first parameters)) "changed")
      (setf (car (second parameters)) "changed")
      (setf (cdr (second parameters)) "changed")
      (is equal '(("bookmark_id" . "b1") ("tag_name" . "t2"))
          (nth-value 2 (find-route table :get path))))
    (multiple-value-bind (kind1 route1 parameters1) (find-route table :get path)
      (declare (ignore kind1 route1))
      (multiple-value-bind (kind2 route2 parameters2) (find-route table :get path)
        (declare (ignore kind2 route2))
        (false (eq parameters1 parameters2))
        (false (eq (first parameters1) (first parameters2)))
        (false (eq (car (first parameters1)) (car (first parameters2))))
        (false (eq (cdr (first parameters1)) (cdr (first parameters2))))))
    (let ((allow (nth-value 1 (find-route table :delete "/api/v1/archives/bookmarks"))))
      (setf (first allow) :changed)
      (is equal '(:get :head :post)
          (nth-value 1 (find-route table :delete "/api/v1/archives/bookmarks"))))
    (is equal '() (nth-value 2 (find-route table :get "/api/v1/archives/bookmarks"))))
  ;; An Allow set that ends in the last method must not be the constant's tail.
  (let ((table (compose-route-table
                (table-mounts)
                (table-manifests '((:archives (:delete "/gone" "archives.gone")))))))
    (let ((allow (nth-value 1 (find-route table :get "/api/v1/archives/gone"))))
      (is equal '(:delete) allow)
      (setf (first allow) :changed)
      (is equal '(:get :head :post :put :patch :delete) +route-methods+)
      (is equal '(:delete) (nth-value 1 (find-route table :get "/api/v1/archives/gone"))))))

(define-test table-find-route-never-signals-whatever-the-path-holds
  (let ((table (table-fixture)))
    (dolist (path (list "" "/" "//" "\\" "?" "#" "%" "%zz" "/%" "/?" "/#" "/ " "/*" "/:x" "/{x}"
                        "/api/v1/archives/bookmarks/:x" "/api/v1/archives/bookmarks/(x)"
                        (string (code-char 0)) (string (code-char 128512))
                        (make-string 20000 :initial-element #\a)
                        (concatenate 'string "/api/v1/auth/sessions/"
                                     (make-string 20000 :initial-element #\a))
                        (make-string 500 :initial-element #\/)
                        (format nil "~C~C" #\Newline #\Return)
                        "/api/v1/auth/sessions/日本語"
                        (coerce (list #\/ (code-char 55295) (code-char 57344)) 'string)))
      (let ((kind (handler-case (find-route table :get path)
                    (error (condition) (type-of condition)))))
        (is eq t (and (member kind '(:found :not-found)) t))))))

(define-test table-the-methods-of-one-template-share-its-parameter-names
  (let ((table (compose-route-table
                (table-mounts)
                (table-manifests '((:archives (:get "/items/{item_id}/parts/{part_id}" "archives.a")
                                    (:post "/items/{item_id}/parts/{part_id}" "archives.b")
                                    (:put "/items/{item_id}/parts/{part_id}" "archives.c")))))))
    (dolist (spec '((:get "archives.a") (:post "archives.b") (:put "archives.c")))
      (is equal (list :found
                      (list (first spec)
                            "/api/v1/archives/items/{item_id}/parts/{part_id}" (second spec))
                      '(("item_id" . "1") ("part_id" . "2")))
          (table-answer table (first spec) "/api/v1/archives/items/1/parts/2")))
    (is equal '(:found (:get "/api/v1/archives/items/{item_id}/parts/{part_id}" "archives.a")
                (("item_id" . "1") ("part_id" . "2")))
        (table-answer table :head "/api/v1/archives/items/1/parts/2"))
    (is equal '(:method-not-allowed (:get :head :post :put) nil)
        (table-answer table :delete "/api/v1/archives/items/1/parts/2"))))

(define-test table-the-template-with-the-literal-wins
  ;; Of two templates that match one path, one has literals wherever the other
  ;; has and more: the chain below, and a sibling that shares none of its paths.
  (let ((table (compose-route-table
                (table-mounts)
                (table-manifests
                 '((:archives (:get "/{a}/{b}/{c}" "archives.ppp")
                    (:get "/x/{b}/{c}" "archives.xpp")
                    (:get "/x/y/{c}" "archives.xyp")
                    (:get "/x/y/z" "archives.xyz")
                    (:get "/q/{b}/{c}" "archives.qpp")))))))
    (flet ((id (path)
             (let ((answer (table-answer table :get (concatenate 'string "/api/v1/archives" path))))
               (if (eq :found (first answer)) (third (second answer)) (first answer)))))
      (is equal "archives.xyz" (id "/x/y/z"))
      (is equal "archives.xyp" (id "/x/y/w"))
      (is equal "archives.xpp" (id "/x/w/z"))
      (is equal "archives.xpp" (id "/x/w/w"))
      (is equal "archives.qpp" (id "/q/y/z"))
      (is equal "archives.ppp" (id "/w/y/z"))
      (is equal "archives.ppp" (id "/w/w/w"))
      (is equal :not-found (id "/w/w")))))

(define-test table-routes-of-different-lengths-do-not-meet
  (let ((table (compose-route-table
                (table-mounts)
                (table-manifests '((:archives (:get "/a/{x}" "archives.one")
                                    (:get "/a/{x}/{y}" "archives.two")
                                    (:get "/a" "archives.zero")))))))
    (is equal "archives.zero" (third (second (table-answer table :get "/api/v1/archives/a"))))
    (is equal "archives.one" (third (second (table-answer table :get "/api/v1/archives/a/1"))))
    (is equal "archives.two" (third (second (table-answer table :get "/api/v1/archives/a/1/2"))))
    (is equal '(:not-found nil nil) (table-answer table :get "/api/v1/archives/a/1/2/3"))))

;;; The lookup gives Ningle no body

(define-test table-find-route-hands-ningle-an-environment-with-no-body
  (let ((table (table-fixture))
        (environments '()))
    (sb-int:encapsulate 'lack.component:call 'table-spy
                        (lambda (function &rest arguments)
                          (push (second arguments) environments)
                          (apply function arguments)))
    (unwind-protect
         (progn
           (is eq :found (find-route table :get "/api/v1/archives/bookmarks"))
           (is eq :not-found (find-route table :post "/api/v1/nowhere"))
           (is eq :method-not-allowed (find-route table :delete "/api/v1/archives/bookmarks"))
           (is eq :found (find-route table :head "/api/v1/auth/sessions/abc")))
      (sb-int:unencapsulate 'lack.component:call 'table-spy))
    ;; Ningle was asked, and no environment carried a body.
    (true environments)
    (dolist (environment environments)
      (true (listp environment))
      (false (getf environment :raw-body))
      (false (member :raw-body environment))
      (false (member :input environment)))
    (is eq nil (nth-value 1 (find-route table :put "/nowhere")))))

(defun table-count-registrations (thunk)
  "How many routes THUNK registers with Ningle's router: the calls of Myway's
ADD-ROUTE, which every registration goes through, and of (SETF NINGLE:ROUTE)."
  (let ((registrations 0))
    (sb-int:encapsulate 'myway:add-route 'table-spy-add
                        (lambda (function &rest arguments)
                          (incf registrations)
                          (apply function arguments)))
    (sb-int:encapsulate '(setf ningle:route) 'table-spy-setf
                        (lambda (function &rest arguments)
                          (incf registrations)
                          (apply function arguments)))
    (unwind-protect (funcall thunk)
      (sb-int:unencapsulate 'myway:add-route 'table-spy-add)
      (sb-int:unencapsulate '(setf ningle:route) 'table-spy-setf))
    registrations))

(define-test table-the-registration-spy-sees-a-registration
  ;; Else the next test could not fail.
  (true (plusp (table-count-registrations (lambda () (table-bare-app '("/x" "/y")))))))

(define-test table-find-route-asks-ningle-only-with-the-get-method-and-registers-nothing
  (let ((table (table-fixture))
        (methods '()))
    (sb-int:encapsulate 'lack.component:call 'table-spy-method
                        (lambda (function &rest arguments)
                          (push (getf (second arguments) :request-method) methods)
                          (apply function arguments)))
    (unwind-protect
         (is = 0 (table-count-registrations
                  (lambda ()
                    (dolist (method '(:get :head :delete :options :propfind))
                      (find-route table method "/api/v1/archives/bookmarks/abc"))
                    (find-route table :get "/api/v1/nowhere")
                    (find-route table :get "/api/v1/auth/sessions/current"))))
      (sb-int:unencapsulate 'lack.component:call 'table-spy-method))
    (is equal '(:get :get :get :get :get :get :get) methods)))

(define-test table-find-route-answers-the-route-of-the-table
  ;; Not a copy: EQ to the one in the list of routes, the derived HEAD included.
  (let* ((table (table-fixture))
         (routes (route-table-routes table)))
    (flet ((answered (method path)
             (nth-value 1 (find-route table method path))))
      (dolist (spec '((:get "/api/v1/archives/bookmarks/abc" "archives.getBookmark")
                      (:delete "/api/v1/archives/bookmarks/abc" "archives.deleteBookmark")
                      (:patch "/api/v1/archives/bookmarks/abc" "archives.patchBookmark")
                      (:head "/api/v1/auth/sessions/abc" "auth.headSession")
                      (:get "/api/v1/auth/sessions/current" "auth.currentSession")
                      (:head "/api/v1/admin/users" "admin.listUsers")
                      (:head "/api/v1/archives/bookmarks" "archives.listBookmarks")))
        (let ((route (answered (first spec) (second spec))))
          (is string= (third spec) (operation-id (route-operation route)))
          (true (find route routes :test #'eq))
          (is eq route (find (third spec) routes :test #'string=
                                                 :key (lambda (r) (operation-id (route-operation r)))))))
      (false (eq (answered :get "/api/v1/archives/bookmarks/abc")
                 (answered :delete "/api/v1/archives/bookmarks/abc"))))))

(define-test table-find-route-takes-strings-of-any-kind
  (let* ((table (table-fixture))
         (text "/api/v1/auth/sessions/abc")
         (expected (list :found '(:get "/api/v1/auth/sessions/{session_id}" "auth.getSession")
                         '(("session_id" . "abc"))))
         (base (coerce text 'simple-base-string))
         (fill-pointer (make-array 100 :element-type 'character :fill-pointer 0 :adjustable t))
         (displaced (let ((backing (concatenate 'string "xxxxx" text "yyyyy")))
                      (make-array (length text) :element-type 'character
                                                :displaced-to backing :displaced-index-offset 5))))
    (map nil (lambda (character) (vector-push-extend character fill-pointer)) text)
    (is equal expected (table-answer table :get base))
    (is equal expected (table-answer table :get fill-pointer))
    (is equal expected (table-answer table :get displaced))
    (is equal '(:found (:get "/api/v1/archives/bookmarks" "archives.listBookmarks") ())
        (table-answer table :get (coerce "/api/v1/archives/bookmarks" 'simple-base-string)))
    (is equal '(:not-found nil nil)
        (table-answer table :get (coerce "/api/v1/nowhere" 'simple-base-string)))
    (is equal '(:method-not-allowed (:get :head :post) nil)
        (table-answer table :delete (coerce "/api/v1/archives/bookmarks" 'simple-base-string)))))

(define-test table-a-provider-cannot-claim-a-path-outside-its-mount
  (let ((table (table-fixture)))
    ;; paths of the application, and another capability's mount, are nobody's
    (dolist (path '("/health" "/health/ready" "/metrics" "/api/v1" "/api/v1/archives"
                    "/api/v1/auth" "/api/v1/admin" "/api/v1/empty"
                    "/bookmarks" "/sessions/current" "/users" "/api/v1/bookmarks"))
      (dolist (method '(:get :head :post :delete))
        (is equal (list path '(:not-found nil nil))
            (list path (table-answer table method path)))))
    ;; every composed template begins with its capability's mount and a slash
    (dolist (route (route-table-routes table))
      (let ((prefix (concatenate 'string (mount-of (table-mounts) (route-capability route)) "/")))
        (is string= prefix (subseq (route-path-template route) 0 (length prefix)))))))

;;; Threads

(defun table-thread-work (table path method expected rounds)
  "A thread's work: ROUNDS lookups of its own request, each compared with
EXPECTED. :OK, or the first wrong answer."
  (do ((round 0 (1+ round)))
      ((= round rounds) :ok)
    (let ((answer (table-answer table method path)))
      (unless (equal answer expected)
        (return (list :wrong-answer path answer))))))

(defun table-thread-outcome (table requests rounds time-limit)
  "Run one thread for each of REQUESTS, each (METHOD PATH), for ROUNDS
lookups, and wait at most TIME-LIMIT seconds. :OK, :TIMEOUT, or the first
failure as data."
  (let* ((threads (mapcar (lambda (request)
                            (destructuring-bind (method path) request
                              (let ((expected (table-answer table method path)))
                                (sb-thread:make-thread
                                 (lambda ()
                                   (handler-case (table-thread-work table path method expected rounds)
                                     (error (condition) (list :errored (type-of condition)))))))))
                          requests))
         (deadline (+ (get-internal-real-time)
                      (* time-limit internal-time-units-per-second)))
         (results (mapcar (lambda (thread)
                            (let ((left (/ (- deadline (get-internal-real-time))
                                           internal-time-units-per-second)))
                              (if (plusp left)
                                  (sb-thread:join-thread thread :default :timeout :timeout left)
                                  :timeout)))
                          threads)))
    (mapc (lambda (thread)
            (when (sb-thread:thread-alive-p thread)
              (sb-thread:terminate-thread thread)))
          threads)
    (or (find :timeout results)
        (find-if-not (lambda (result) (eq :ok result)) results)
        :ok)))

(define-test table-many-threads-looking-up-at-once-each-get-their-own-answer
  (let ((table (table-fixture)))
    (is eq :ok
        (table-thread-outcome
         table
         '((:get "/api/v1/archives/bookmarks/aaa")
           (:delete "/api/v1/archives/bookmarks/bbb")
           (:get "/api/v1/archives/bookmarks/ccc/tags/ddd")
           (:head "/api/v1/auth/sessions/eee")
           (:get "/api/v1/auth/sessions/current")
           (:delete "/api/v1/auth/sessions/current")
           (:put "/api/v1/auth/sessions/fff")
           (:get "/api/v1/nowhere/ggg")
           (:patch "/api/v1/archives/bookmarks/hhh")
           (:get "/api/v1/admin/users"))
         400 120))))

;;; Properties

(defparameter *table-pool*
  '((:archives :get "/bookmarks") (:archives :post "/bookmarks")
    (:archives :get "/bookmarks/{bookmark_id}") (:archives :delete "/bookmarks/{bookmark_id}")
    (:archives :patch "/bookmarks/{bookmark_id}") (:archives :get "/bookmarks/recent")
    (:archives :put "/bookmarks/recent/{n}")
    (:archives :get "/bookmarks/{bookmark_id}/tags")
    (:archives :get "/bookmarks/{bookmark_id}/{part}")
    (:archives :get "/bookmarks/recent/tags")
    (:archives :get "/{a}/{b}") (:archives :post "/{a}/tags")
    (:auth :get "/sessions/current") (:auth :get "/sessions/{session_id}")
    (:auth :delete "/sessions/{session_id}") (:auth :head "/sessions/{session_id}")
    (:auth :post "/sessions") (:auth :get "/sessions/{session_id}/refresh")
    (:auth :get "/sessions/current/refresh") (:auth :patch "/sessions/{sid}/{what}"))
  "Operations that may be chosen for a table: (CAPABILITY METHOD TEMPLATE). No
two have one structure and different templates, and a HEAD comes only with its
GET. Some pairs cross, so some tables are refused.")

(defun table-pool-id (index)
  (format nil "~(~A~).op~D" (first (nth index *table-pool*)) index))

(defun table-pool-specs (indexes)
  "The (CAPABILITY . SPECS) list of the pool entries INDEXES, in that order.
A HEAD whose GET is not among INDEXES is dropped."
  (let* ((chosen (remove-duplicates indexes :from-end t))
         (kept (remove-if (lambda (index)
                            (let ((entry (nth index *table-pool*)))
                              (and (eq :head (second entry))
                                   (notany (lambda (other)
                                             (let ((candidate (nth other *table-pool*)))
                                               (and (eq :get (second candidate))
                                                    (equal (first entry) (first candidate))
                                                    (equal (third entry) (third candidate)))))
                                           chosen))))
                          chosen))
         (order '()))
    (dolist (index kept)
      (pushnew (first (nth index *table-pool*)) order))
    (mapcar (lambda (capability)
              (cons capability
                    (mapcar (lambda (index)
                              (let ((entry (nth index *table-pool*)))
                                (list (second entry) (third entry) (table-pool-id index))))
                            (remove-if-not (lambda (index)
                                             (eq capability (first (nth index *table-pool*))))
                                           kept))))
            (nreverse order))))

(defun table-composed-templates ()
  (mapcar (lambda (entry)
            (concatenate 'string (cdr (assoc (first entry) *table-mount-bindings*))
                         (third entry)))
          *table-pool*))

(defun table-split (text)
  "The pieces of TEXT between its slashes, empty ones included."
  (let ((pieces '()) (start 0))
    (do ((slash (position #\/ text :start start) (position #\/ text :start start)))
        ((null slash) (nreverse (cons (subseq text start) pieces)))
      (push (subseq text start slash) pieces)
      (setf start (1+ slash)))))

(defun table-parameter-segment? (segment)
  (and (plusp (length segment)) (char= #\{ (char segment 0))))

(defun table-fill (template value)
  "TEMPLATE with each {name} replaced by VALUE."
  (format nil "~{~A~^/~}"
          (mapcar (lambda (segment) (if (table-parameter-segment? segment) value segment))
                  (table-split template))))

(defparameter *table-probe-values* '("abc" "current" "recent" "a.b" "tags"))

(defun table-probe-paths ()
  "Paths that hit, nearly hit and miss the pool's composed templates."
  (let ((paths '()))
    (dolist (template (table-composed-templates))
      (dolist (value *table-probe-values*)
        (pushnew (table-fill template value) paths :test #'string=))
      (let ((base (table-fill template "abc")))
        (pushnew (concatenate 'string base "/") paths :test #'string=)
        (pushnew (concatenate 'string base (string #\Newline)) paths :test #'string=)
        (pushnew (string-upcase base) paths :test #'string=)
        (pushnew (concatenate 'string base "/x") paths :test #'string=)))
    (append '("/" "" "/api/v1/archives" "/api/v1/nowhere" "/api/v1/auth/sessions//refresh")
            (nreverse paths))))

(defparameter *table-probe-methods* '(:get :head :post :put :patch :delete :options :propfind))

;;; The oracle: every operation tried by brute force

(defun table-oracle-literals (structure)
  "How many of the segments of STRUCTURE, a list of segments with \"{}\" for each
parameter, are literals."
  (count "{}" structure :test-not #'string=))

(defun table-oracle-match (template-segments path-segments)
  "The parameter values (a list) when PATH-SEGMENTS match TEMPLATE-SEGMENTS,
or :NO."
  (if (/= (length template-segments) (length path-segments))
      :no
      (let ((values '()))
        (if (every (lambda (template path)
                     (cond ((table-parameter-segment? template)
                            (and (plusp (length path))
                                 (not (find #\? path))
                                 (progn (push path values) t)))
                           (t (string= template path))))
                   template-segments path-segments)
            (nreverse values)
            :no))))

(defun table-oracle-crosses? (left right)
  "True when the composed templates LEFT and RIGHT have as many segments, some
path matches both, and each has a literal where the other has a parameter. The
path is built, then both are matched against it."
  (let ((left-segments (table-split left))
        (right-segments (table-split right)))
    (and (= (length left-segments) (length right-segments))
         (let ((witness (mapcar (lambda (a b)
                                  (cond ((not (table-parameter-segment? a)) a)
                                        ((not (table-parameter-segment? b)) b)
                                        (t "x")))
                                left-segments right-segments)))
           (and (not (eq :no (table-oracle-match left-segments witness)))
                (not (eq :no (table-oracle-match right-segments witness)))
                (some (lambda (a b) (and (not (table-parameter-segment? a))
                                         (table-parameter-segment? b)))
                      left-segments right-segments)
                (some (lambda (a b) (and (table-parameter-segment? a)
                                         (not (table-parameter-segment? b))))
                      left-segments right-segments))))))

(defun table-oracle-crossing-ids (operations)
  "The identifiers of the OPERATIONS, (METHOD COMPOSED-TEMPLATE ID), whose
template crosses another's, sorted and each once."
  (sort (remove-duplicates
         (mapcar #'third
                 (remove-if-not (lambda (operation)
                                  (some (lambda (other)
                                          (table-oracle-crosses? (second operation) (second other)))
                                        operations))
                                operations))
         :test #'string=)
        #'string<))

(defun table-oracle-answer (operations method path)
  "OPERATIONS is a list of (METHOD COMPOSED-TEMPLATE ID). The answer the
specification gives, as TABLE-ANSWER's data."
  (let* ((path-segments (table-split path))
         (matching (remove-if
                    (lambda (operation)
                      (eq :no (table-oracle-match (table-split (second operation)) path-segments)))
                    operations))
         (structures (mapcar (lambda (operation)
                               (mapcar (lambda (segment)
                                         (if (table-parameter-segment? segment) "{}" segment))
                                       (table-split (second operation))))
                             matching))
         ;; With no two templates crossing, of two that match one path one has
         ;; the literals of the other and more: the most literals wins.
         (best (and structures
                    (reduce (lambda (a b)
                              (if (> (table-oracle-literals b) (table-oracle-literals a)) b a))
                            structures))))
    (if (or (null matching) (string/= "" (first path-segments))
            ;; what no route is found for: a control character, a dot segment
            (some (lambda (character)
                    (or (< (char-code character) 32) (= 127 (char-code character))))
                  path)
            (some (lambda (segment) (member segment '("." "..") :test #'string=))
                  path-segments))
        (list :not-found nil nil)
        (let* ((here (remove-if-not
                      (lambda (operation)
                        (equal best (mapcar (lambda (segment)
                                              (if (table-parameter-segment? segment) "{}" segment))
                                            (table-split (second operation)))))
                      matching))
               (own (or (find method here :key #'first)
                        (and (eq method :head) (find :get here :key #'first))))
               (allow (remove-if-not
                       (lambda (candidate)
                         (or (find candidate here :key #'first)
                             (and (eq candidate :head) (find :get here :key #'first))))
                       +route-methods+)))
          (if own
              (list :found own
                    (let ((names (remove-if-not #'table-parameter-segment?
                                                (table-split (second own))))
                          (values (table-oracle-match (table-split (second own)) path-segments)))
                      (mapcar (lambda (name value)
                                (cons (subseq name 1 (1- (length name))) value))
                              names values)))
              (list :method-not-allowed allow nil))))))

(defun table-oracle-operations (specs)
  "The (METHOD COMPOSED-TEMPLATE ID) of a (CAPABILITY . SPECS) list."
  (mapcan (lambda (entry)
            (mapcar (lambda (spec)
                      (list (first spec)
                            (concatenate 'string (cdr (assoc (car entry) *table-mount-bindings*))
                                         (second spec))
                            (third spec)))
                    (cdr entry)))
          specs))

(defun table-oracle-view (answer)
  "Make the oracle's FOUND operation look like TABLE-ANSWER's route view."
  (if (eq :found (first answer))
      (list :found (list (first (second answer)) (second (second answer))
                         (third (second answer)))
            (third answer))
      answer))

(defun table-tuples-to-specs (tuples key-function)
  "From a list of (INDEX KEY) tuples: pool indexes ordered by KEY-FUNCTION of
the key (a stable sort of a copy)."
  (mapcar #'first (stable-sort (copy-list tuples) #'< :key key-function)))

(defun table-permutations (tuples)
  "Three orders of the indexes in TUPLES (list of (INDEX KEY)): by key, by
descending key, and by index."
  (list (table-tuples-to-specs tuples #'second)
        (table-tuples-to-specs tuples (lambda (tuple) (- (second tuple))))
        (table-tuples-to-specs tuples #'first)))

(defun table-gen-pair (first-generator second-generator)
  "A generator of two-element lists. (GEN-TUPLE makes a structure, which a
list generator does not unwrap.)"
  (lambda (source)
    (let ((first-value (funcall first-generator source)))
      (list first-value (funcall second-generator source)))))

(defun table-gen-selection ()
  (gen-list (table-gen-pair (gen-integer 0 (1- (length *table-pool*))) (gen-integer 0 1000))
            14))

(defun table-oracle-patterns (operations path)
  "The distinct shapes (a list of parameter flags) of the OPERATIONS whose
template PATH matches."
  (remove-duplicates
   (mapcar (lambda (operation)
             (mapcar #'table-parameter-segment? (table-split (second operation))))
           (remove-if (lambda (operation)
                        (eq :no (table-oracle-match (table-split (second operation))
                                                    (table-split path))))
                      operations))
   :test #'equal))

(define-test table-the-answers-do-not-depend-on-the-order-of-the-providers
  (let ((paths (table-probe-paths))
        (conflicts 0) (found 0) (not-allowed 0) (not-found 0) (derived 0)
        (crossing 0) (composed 0))
    (true (check-property
           'order-of-providers-and-operations
           (table-gen-selection)
           (lambda (pairs)
             (let* ((orders (table-permutations pairs))
                    (specs (mapcar #'table-pool-specs orders))
                    (operations (table-oracle-operations (first specs)))
                    (crossing-ids (table-oracle-crossing-ids operations))
                    (outcomes (mapcar (lambda (spec)
                                        (table-compose-outcome (table-mounts)
                                                               (table-manifests spec)))
                                      specs)))
               (if crossing-ids
                   ;; a table with crossing templates is refused, whatever the order
                   (progn (incf crossing)
                          (every (lambda (outcome)
                                   (equal (list :invalid :crossing-templates crossing-ids) outcome))
                                 outcomes))
                   (let ((tables (mapcar #'second outcomes)))
                     (incf composed)
                     (and (every (lambda (outcome) (eq :ok (first outcome))) outcomes)
                          (every (lambda (table)
                                   (equal (table-routes-view (first tables)) (table-routes-view table)))
                                 tables)
                          (every (lambda (path)
                                   (when (> (length (table-oracle-patterns operations path)) 1)
                                     (incf conflicts))
                                   (every (lambda (method)
                                            (let ((expected (table-oracle-view
                                                             (table-oracle-answer operations method path))))
                                              (case (first expected)
                                                (:found (incf found)
                                                 (when (and (eq method :head)
                                                            (eq :get (first (second expected))))
                                                   (incf derived)))
                                                (:method-not-allowed (incf not-allowed))
                                                (:not-found (incf not-found)))
                                              (every (lambda (table)
                                                       (equal expected (table-answer table method path)))
                                                     tables)))
                                          *table-probe-methods*))
                                 paths))))))
           :cases 40))
    (true (plusp crossing))
    (true (plusp composed))
    (true (plusp conflicts))
    (true (plusp found))
    (true (plusp not-allowed))
    (true (plusp not-found))
    (true (plusp derived))))

(define-test table-the-oracle-of-crossing-agrees-with-the-examples
  (true (table-oracle-crosses? "/a/{x}/c" "/a/b/{y}"))
  (true (table-oracle-crosses? "/a/b/{y}" "/a/{x}/c"))
  (false (table-oracle-crosses? "/sessions/current" "/sessions/{session_id}"))
  (false (table-oracle-crosses? "/a/{x}/c" "/a/b/d"))
  (false (table-oracle-crosses? "/a/{x}" "/a/b/{y}"))
  (false (table-oracle-crosses? "/a/{x}" "/a/{y}"))
  (true (table-oracle-crosses? "/{a}/b" "/c/{d}")))

(defun table-vocabulary-spec (choice)
  "An operation spec from the integer CHOICE of the vocabulary generator,
or the capability keyword and spec as (CAPABILITY . SPEC)."
  (destructuring-bind (capability method template id-name foreign? kind policy) choice
    (cons capability
          (list method template
                (format nil "~(~A~).~A"
                        (if foreign? "reader" capability)
                        id-name)
                kind policy))))

(defun table-gen-vocabulary-op ()
  (lambda (source)
    (let ((draw (lambda (items) (funcall (gen-choice items) source))))
      (list (funcall draw '(:archives :archives :auth :admin))
            (funcall draw '(:get :get :head :post))
            (funcall draw '("/a" "/a/{x}" "/a/{y}" "/a/b" "/b" "/{z}/b"))
            (funcall draw '("p" "q" "r" "s" "t" "u" "v" "w"))
            (funcall draw '(nil nil nil nil nil nil nil nil nil t))
            (funcall draw '(:normal :normal :normal :normal :non-json :administration))
            (funcall draw '((:authentication) (:authentication) (:authentication)
                            (:permission :admin)))))))

(defun table-vocabulary-manifests (choices)
  "From CHOICES, a list of vocabulary ops in the order to compose them: the
(CAPABILITY . SPECS) list, capabilities in order of first appearance."
  (let ((order '()) (entries (mapcar #'table-vocabulary-spec choices)))
    (dolist (entry entries)
      (pushnew (car entry) order))
    (mapcar (lambda (capability)
              (cons capability
                    (mapcar #'cdr (remove-if-not (lambda (entry) (eq capability (car entry)))
                                                 entries))))
            (nreverse order))))

(defun table-vocabulary-outcome (choices)
  "COMPOSE-ROUTE-TABLE's outcome for CHOICES, reduced to data: (:OK ROUTES)
or (:INVALID REASON OPERATIONS)."
  (let ((outcome (table-compose-outcome (table-mounts)
                                        (table-manifests (table-vocabulary-manifests choices)))))
    (if (eq :ok (first outcome))
        (list :ok (table-routes-view (second outcome)))
        outcome)))

(define-test table-the-faults-and-their-operations-do-not-depend-on-the-order
  (let ((reasons '()) (ok 0) (invalid 0) (multiple-operations 0))
    (true (check-property
           'order-of-faults
           (gen-list (table-gen-pair (table-gen-vocabulary-op) (gen-integer 0 1000)) 8)
           (lambda (keyed)
             (let* ((choices (mapcar (lambda (entry) (first entry)) keyed))
                    (by-key (mapcar #'first (stable-sort (copy-list keyed) #'< :key #'second)))
                    (reversed (reverse by-key))
                    (outcomes (mapcar #'table-vocabulary-outcome
                                      (list choices by-key reversed))))
               (let ((first-outcome (first outcomes)))
                 (if (eq :ok (first first-outcome))
                     (incf ok)
                     (progn (incf invalid)
                            (pushnew (second first-outcome) reasons)
                            (when (rest (third first-outcome)) (incf multiple-operations)))))
               (every (lambda (outcome) (equal (first outcomes) outcome)) (rest outcomes))))
           :cases 600))
    (true (plusp ok))
    (true (plusp invalid))
    (true (plusp multiple-operations))
    (true (>= (length reasons) 5))
    (true (member :crossing-templates reasons))
    (true (member :ambiguous-templates reasons))))

(define-test table-the-operations-of-a-fault-are-sorted-and-unique
  (true (check-property
   'operations-sorted-and-unique
   (gen-list (table-gen-pair (table-gen-vocabulary-op) (gen-integer 0 1000)) 8)
   (lambda (keyed)
     (let ((outcome (table-vocabulary-outcome (mapcar #'first keyed))))
       (or (eq :ok (first outcome))
           (let ((operations (third outcome)))
             (and (equal operations (sort (copy-list operations) #'string<))
                  (= (length operations)
                     (length (remove-duplicates operations :test #'string=))))))))
   :cases 300)))

;;; The idempotency key

(defun table-request-manifest (specs)
  "A manifest of SPECS, each (METHOD TEMPLATE ID REQUEST), REQUEST the plist of
the operation's :REQUEST."
  (read-route-manifest
   (list :operations
         (mapcar (lambda (spec)
                   (append (table-op-plist
                            (append (subseq spec 0 3)
                                    (if (eq :none (getf (fourth spec) :authentication))
                                        '(:normal :public)
                                        '())))
                           (list :request (fourth spec))))
                 specs))))

(defun table-request-invalid (cap-specs &rest keys)
  "As TABLE-INVALID, for (CAPABILITY . SPECS) with a fourth item, the request."
  (apply #'table-compose-outcome (table-mounts)
         (mapcar (lambda (entry) (cons (car entry) (table-request-manifest (cdr entry))))
                 cap-specs)
         keys))

(define-test table-composes-an-operation-that-accepts-an-idempotency-key
  (let ((table (second (table-request-invalid
                        '((:auth (:post "/c" "auth.c" (:idempotency-key :accepted)))
                          (:archives (:post "/a" "archives.a"
                                      (:idempotency-key :accepted :body :json))
                           (:post "/b" "archives.b" (:body :json))))))))
    (true (route-table? table))
    (is equal '(("archives.a" :accepted) ("archives.b" :none) ("auth.c" :accepted))
        (sort (mapcar (lambda (route)
                        (list (operation-id (route-operation route))
                              (operation-idempotency-key (route-operation route))))
                      (route-table-routes table))
              #'string< :key #'first))))

;;; A HEAD declares what its GET declares

(define-test table-a-head-declares-the-authentication-and-validator-of-its-get
  (flet ((outcome (get-request head-request)
           (table-request-invalid
            `((:archives (:get "/a" "archives.g" ,get-request)
                         (:head "/a" "archives.h" ,head-request))))))
    ;; the same declarations compose
    (dolist (request '(() (:authentication :none) (:validator :required)
                       (:authentication :none :validator :required)))
      (true (route-table? (second (outcome request request)))))
    ;; a HEAD that differs in the authentication is refused, either way
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '() '(:authentication :none)))
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '(:authentication :none) '()))
    ;; and in the principal
    (true (route-table? (second (outcome '(:principal :session) '(:principal :session)))))
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '(:principal :session) '()))
    ;; and in the rules for a token
    (let ((rules '(:token-refused-when (((:own-subject "a_id"))))))
      (flet ((ruled (get-request head-request)
               (table-request-invalid
                `((:archives (:get "/a/{a_id}" "archives.g" ,get-request)
                             (:head "/a/{a_id}" "archives.h" ,head-request))))))
        (true (route-table? (second (ruled rules rules))))
        (is equal '(:invalid :head-inconsistent ("archives.h")) (ruled rules '()))
        (is equal '(:invalid :head-inconsistent ("archives.h")) (ruled '() rules))))
    ;; and in the validator
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '() '(:validator :required)))
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '(:validator :required) '()))
    (is equal '(:invalid :head-inconsistent ("archives.h"))
        (outcome '(:authentication :none :validator :required)
                 '(:authentication :required :validator :required)))))

(define-test table-refuses-a-key-anywhere-but-on-a-post-that-answers-json
  (flet ((outcome (method kind id)
           "Of METHOD and KIND beside a good keyed POST."
           (table-compose-outcome
            (table-mounts)
            (list (cons :archives
                        (read-route-manifest
                         (list :operations
                               (mapcar (lambda (spec)
                                         (list* :request
                                                (append (if (eq :patch (first spec))
                                                            '(:body :merge-patch)
                                                            '())
                                                        '(:idempotency-key :accepted))
                                                (alexandria:remove-from-plist
                                                 (table-op-plist spec) :request)))
                                       (list (list :post "/z" "archives.z")
                                             (list method "/a" id kind))))))))))
    (is eq :ok (first (outcome :post :normal "archives.a")))
    (dolist (row '((:put :normal) (:patch :normal) (:delete :normal) (:get :normal)
                   (:post :non-json)))
      (is equal '(:invalid :idempotency-key-misplaced ("archives.a"))
          (outcome (first row) (second row) "archives.a") "~S" row))))

(define-test table-composes-an-administration-operation-that-accepts-an-idempotency-key
  (let ((manifest (read-route-manifest
                   (list :operations
                         (list (append (table-op-plist '(:post "/a" "admin.a" :administration
                                                         (:all-of (:session-principal)
                                                                  (:permission :admin))))
                                       (list :request '(:principal :session
                                                       :idempotency-key :accepted))))))))
    (true (route-table?
           (second (table-compose-outcome (table-mounts) (list (cons :admin manifest))))))))
