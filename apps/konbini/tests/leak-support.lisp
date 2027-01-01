(in-package #:konbini.app.tests)

;;;; What the last sweep of the canary search reads (Phase 3 plan, WP39; the verification plan, "Secret-canary
;;;; evidence (Koseki)"): a witness keeps every answer, log line, condition, line of a command and copy of a
;;;; database of a run, and the searches below tell what stands in them and may not. The search itself is
;;;; konbini.lib.test-support/canary. No finding holds a value. The helpers are prefixed LKS-.

(defstruct (lks-exchange (:copier nil))
  "One request and its answer. NUMBER counts them, OPERATION is the operationId or NIL, SENT the body of the
request, a string or NIL, HEADERS and ASKED alists, names in lowercase."
  (number 0 :read-only t) (method :get :read-only t) (target "" :read-only t) (operation nil :read-only t)
  (asked '() :read-only t) (sent nil :read-only t)
  (status-line "" :read-only t) (status nil :read-only t) (headers '() :read-only t) (body "" :read-only t))

(defmethod print-object ((exchange lks-exchange) stream)
  "Print no part of the request or of the answer that may hold a secret."
  (print-unreadable-object (exchange stream :type t)
    (format stream "~A ~A ~A" (lks-exchange-number exchange) (lks-exchange-operation exchange)
            (lks-exchange-status exchange))))

(defstruct (lks-witness (:copier nil))
  "What one run showed. Each cell is a list, newest first, but CONDITIONS, a table of (TYPE REPORT PRINTED):
EXCHANGES, (REQUEST-TEXT . RESPONSE-TEXT) until LKS-READ-EXCHANGES! has read them; LOG, each line; OUTPUTS,
\(COMMAND . LINE); COPIES, (LABEL . DIRECTORY) of the databases as they were at one moment. SCHEMAS counts the
calls of the evaluator of schemas, by whether the thread was that of the test."
  (exchanges '())
  (log '())
  (outputs '())
  (copies '())
  (conditions (make-hash-table :test 'equal :synchronized t) :read-only t)
  (schemas (cons 0 0) :read-only t))

(defmethod print-object ((witness lks-witness) stream)
  (print-unreadable-object (witness stream :type t)))

;;; Taking everything down

(defvar *lks-seen* nil
  "The witness of the conditions signalled now, or NIL. Set and not bound: every thread reads it.")

(defun lks-shown (function condition)
  (handler-case (funcall function condition)
    (error () "a condition that cannot be printed")))

(defun lks-see (condition)
  "Keep the report and the printed form of CONDITION as they are when it is signalled, before anything in it
is wiped. SBCL asks this of every condition that any thread signals, for the type of *BREAK-ON-SIGNALS*. NIL:
nothing breaks."
  (let ((*break-on-signals* nil)
        (witness *lks-seen*))
    (when witness
      (setf (gethash (list (string-downcase (princ-to-string (type-of condition)))
                           (lks-shown #'princ-to-string condition)
                           (lks-shown #'prin1-to-string condition))
                     (lks-witness-conditions witness))
            t)))
  nil)

(defun lks-witnessing (witness function)
  "Call FUNCTION while WITNESS takes down every request over HC-EXCHANGE with its answer, whoever sends it,
and every condition that is signalled in any thread, handled or not."
  (let ((thread sb-thread:*current-thread*))
    (sb-int:encapsulate 'hc-exchange 'lks
                        (lambda (next port text &rest options)
                          (multiple-value-bind (answer reason) (apply next port text options)
                            ;; LS-REFUSED? only connects
                            (unless (and (string= "" text) (string= "" answer))
                              (push (cons text answer) (lks-witness-exchanges witness)))
                            (values answer reason))))
    (sb-int:encapsulate 'konbini.lib.openapi:validate 'lks
                        (lambda (next &rest arguments)
                          (if (eq thread sb-thread:*current-thread*)
                              (sb-ext:atomic-incf (car (lks-witness-schemas witness)))
                              (sb-ext:atomic-incf (cdr (lks-witness-schemas witness))))
                          (apply next arguments)))
    (setf *lks-seen* witness
          *break-on-signals* '(satisfies lks-see))
    (unwind-protect (funcall function)
      (setf *break-on-signals* nil
            *lks-seen* nil)
      (sb-int:unencapsulate 'konbini.lib.openapi:validate 'lks)
      (sb-int:unencapsulate 'hc-exchange 'lks))))

(defun lks-event-function (witness)
  "An event function for an application, which writes each event as `serve` does, whatever its level, and keeps
the line."
  (let ((sink (konbini.lib.logging:make-sink
               :debug #'konbini.app::%wall-clock-ms
               (lambda (line) (sb-ext:atomic-push line (lks-witness-log witness))))))
    (lambda (level code &rest fields) (apply #'konbini.lib.logging:log-event! sink level code fields))))

(defun lks-output! (witness command lines err)
  "Keep the LINES and the text ERR that COMMAND wrote."
  (dolist (line (append lines (and (plusp (length err)) (list err))))
    (push (cons command line) (lks-witness-outputs witness))))

(defun lks-files (directory)
  "The files of the databases in DIRECTORY and of their logs."
  (remove-if-not #'probe-file
                 (mappend (lambda (name) (list (concatenate 'string directory name ".db")
                                               (concatenate 'string directory name ".db-wal")))
                          '("koseki" "akaibu"))))

(defun lks-other-files (directory)
  "Every file of DIRECTORY but the two databases and their logs: a shared-memory index, a journal, a copy that
a restore left, a manifest and whatever else stands there."
  (remove-if (lambda (path)
               (member (file-namestring path) '("koseki.db" "koseki.db-wal" "akaibu.db" "akaibu.db-wal")
                       :test #'string=))
             (uiop:directory-files directory)))

(defun lks-copy! (witness directory label)
  "Keep the files of DIRECTORY as they are now, as a process that is killed leaves them, under LABEL. The
directory of the copy."
  (let ((to (concatenate 'string directory "copy-" label "/")))
    (ensure-directories-exist to)
    (dj-copy! directory to)
    (dolist (path (lks-other-files directory))
      (uiop:copy-file path (concatenate 'string to (file-namestring path))))
    (push (cons label to) (lks-witness-copies witness))
    to))

(defun lks-read-exchange (number document request answer)
  "The LKS-EXCHANGE of the texts REQUEST and ANSWER, its operation that of DOCUMENT."
  (let* ((crlf (coerce '(#\Return #\Linefeed) 'string))
         (end (search (concatenate 'string crlf crlf) request))
         (lines (%hc-split-lines (subseq request 0 end))))
    (destructuring-bind (method target version) (uiop:split-string (first lines) :separator " ")
      (declare (ignore version))
      (let ((method (intern method :keyword))
            (sent (subseq request (+ end 4))))
        (multiple-value-bind (status headers body) (hc-parse-response answer)
          (make-lks-exchange
           :number number :method method :target target
           :operation (ct-operation (make-ct-recorder :document document) method target)
           :asked (remove nil (mapcar #'%hc-parse-header (rest lines)))
           :sent (and (plusp (length sent)) sent)
           :status-line (subseq answer 0 (or (search crlf answer) 0))
           :status status :headers headers :body (or body "")))))))

(defun lks-read-exchanges! (witness document)
  "Read the texts of WITNESS's exchanges, which are then LKS-EXCHANGEs in the order they came."
  (let ((number 0))
    (setf (lks-witness-exchanges witness)
          (mapcar (lambda (texts)
                    (lks-read-exchange (incf number) document (car texts) (cdr texts)))
                  (reverse (lks-witness-exchanges witness))))))

;;; What an answer may show, once: a credential in the answer that issues it, and a session's CSRF token in
;;; that of the current session besides (ADR 0012 AC 9; ADR 0014 AC 56; MD-LIF-124, Q4)

(alexandria:define-constant +lks-cookie+ "__Host-konbini_session=" :test #'string=)

(defun lks-cookie-in (text)
  "The value of the session's cookie in TEXT, a Cookie or a Set-Cookie header, or NIL when there is none."
  (let* ((name (and text (search +lks-cookie+ text)))
         (start (and name (+ name (length +lks-cookie+))))
         (value (and start (subseq text start (position #\; text :start start)))))
    (and value (plusp (length value)) value)))

(defun lks-member (body name)
  "The text NAME of BODY, a JSON object, or NIL."
  (let ((value (and (plusp (length body)) (char= #\{ (char body 0)) (ksi-member body name))))
    (and (stringp value) value)))

(defun lks-issued (exchange)
  "What EXCHANGE issued: (KIND . TEXT), KIND one of :SESSION, :CSRF and :TOKEN."
  (let ((operation (lks-exchange-operation exchange)))
    (flet ((issued (kind value) (and value (list (cons kind value)))))
      (when (eql 201 (lks-exchange-status exchange))
        (cond ((member operation '("accounts.createSession" "accounts.rotateSession") :test #'equal)
               (append (issued :session (lks-cookie-in (ksi-header (lks-exchange-headers exchange)
                                                                   "set-cookie")))
                       (issued :csrf (lks-member (lks-exchange-body exchange) "csrf_token"))))
              ((member operation '("accounts.createApiToken" "accounts.rotateApiToken"
                                   "accounts.createPasswordSetup")
                       :test #'equal)
               (issued :token (lks-member (lks-exchange-body exchange) "token"))))))))

(defun lks-own-csrf (exchange exchanges)
  "The CSRF token that was issued with the session whose cookie the request of EXCHANGE carried."
  (let* ((cookie (lks-cookie-in (ksi-header (lks-exchange-asked exchange) "cookie")))
         (issue (and cookie
                     (find-if (lambda (other) (equal cookie (cdr (assoc :session (lks-issued other)))))
                              exchanges))))
    (and issue (cdr (assoc :csrf (lks-issued issue))))))

(defun lks-less (text before value)
  "TEXT without VALUE where it stands first after BEFORE, or as it is."
  (let ((start (and value (search (concatenate 'string before value) text))))
    (if start
        (concatenate 'string (subseq text 0 (+ start (length before)))
                     (subseq text (+ start (length before) (length value))))
        text)))

(defun lks-unshown (exchange exchanges)
  "(HEADERS BODY) of the answer of EXCHANGE without what it may show, at its place and once. Nothing else of
any answer is taken out, so a secret that it shows twice, or at another place, is found."
  (let* ((issued (lks-issued exchange))
         (body (lks-exchange-body exchange))
         (csrf (if (and (eql 200 (lks-exchange-status exchange))
                        (equal "accounts.getCurrentSession" (lks-exchange-operation exchange)))
                   (lks-own-csrf exchange exchanges)
                   (cdr (assoc :csrf issued)))))
    (list (mapcar (lambda (header)
                    (if (string= "set-cookie" (car header))
                        (cons (car header)
                              (lks-less (cdr header) +lks-cookie+ (cdr (assoc :session issued))))
                        header))
                  (lks-exchange-headers exchange))
          (lks-less (lks-less body "\"csrf_token\":\"" csrf)
                    "\"token\":\"" (cdr (assoc :token issued))))))

;;; The canaries

(defun lks-issued-canaries (exchanges)
  "Three canaries of each credential that one of EXCHANGES issued: of its text, of its secret part, which is
the last 43 characters in Base64url (ADR 0004), whose ends are searched for too, and of the octets of that
secret."
  (mappend
   (lambda (exchange)
     (mappend (lambda (issued)
                (destructuring-bind (kind . text) issued
                  (let ((name (format nil "~(~A~) of answer ~D, ~A" kind (lks-exchange-number exchange)
                                      (lks-exchange-operation exchange))))
                    (list (make-canary name text)
                          (make-canary (concatenate 'string name ", its secret part")
                                       (subseq text (- (length text) 43)) :ends? t)
                          (make-canary (concatenate 'string name ", its octets")
                                       (konbini.lib.http.base64url:base64url-octets
                                        (subseq text (- (length text) 43))))))))
              (lks-issued exchange)))
   exchanges))

(defun lks-rows (path statement)
  "The rows of STATEMENT on the copy of a database at PATH, whose log stays as it is: a connection that may
write moves the log into the file when it is closed, and the log is searched too."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect (konbini.lib.sqlite:query-rows connection statement)
      (konbini.lib.sqlite:close-connection! connection))))

(defun lks-stored-canaries (directories &optional subject)
  "A canary of each stored verifier and password hash in the databases of DIRECTORIES, or of SUBJECT's."
  (let ((found '())
        (only (if subject (format nil " WHERE subject = '~A'" subject) "")))
    (dolist (directory directories)
      (dolist (source '(("sessions" "verifier") ("api_tokens" "verifier") ("password_setup_tokens" "verifier")
                        ("password_credentials" "phc")))
        (destructuring-bind (table column) source
          (dolist (row (lks-rows (concatenate 'string directory "koseki.db")
                                (format nil "SELECT ~A FROM ~A~A" column table only)))
            (pushnew (cons (format nil "stored ~A of ~A" column table) (first row)) found :test #'equalp)))))
    (mapcar (lambda (entry) (make-canary (car entry) (cdr entry))) found)))

(defun lks-search-for (canaries exchanges)
  "The search for CANARIES, and for the digests of the bodies of EXCHANGES that held one."
  (let ((plain (mapcar #'canary-octets canaries)))
    (make-canary-search
     canaries
     :request-bodies (remove-duplicates
                      (remove-if-not (lambda (body)
                                       (let ((octets (utf-8 body)))
                                         (some (lambda (value) (search value octets)) plain)))
                                     (remove nil (mapcar #'lks-exchange-sent exchanges)))
                      :test #'string=))))

;;; The searches. Each answers a list of findings, (PLACE CANARY FORM).

(defun lks-answer-findings (search exchanges)
  "Two values: the findings in every answer of EXCHANGES, with what it may show taken out, and what was
searched, (OPERATION STATUS) of each answer, in order."
  (let ((searched '()))
    (values
     (mappend
      (lambda (exchange)
        (let ((label (format nil "~D, ~A ~A," (lks-exchange-number exchange)
                             (lks-exchange-operation exchange) (lks-exchange-status exchange))))
          (destructuring-bind (headers body) (lks-unshown exchange exchanges)
            (push (list (lks-exchange-operation exchange) (lks-exchange-status exchange)) searched)
            (append (search-content search (format nil "answer ~A status line" label)
                                    (lks-exchange-status-line exchange))
                    (search-answer search label
                                   (list (lks-exchange-status exchange)
                                         (mappend (lambda (header) (list (car header) (cdr header)))
                                                  headers)
                                         body))))))
      exchanges)
     (nreverse searched))))

(defun lks-event-code (line)
  "The name of the event in LINE."
  (lks-member line "event"))

(defun lks-log-findings (search witness)
  (mappend (lambda (line) (search-content search (format nil "log event ~A" (lks-event-code line)) line))
           (lks-witness-log witness)))

(defun lks-output-findings (search witness)
  (mappend (lambda (output)
             (search-content search (format nil "output of ~A" (car output)) (cdr output)))
           (lks-witness-outputs witness)))

(defun lks-condition-findings (search witness)
  (mappend (lambda (shown)
             (destructuring-bind (type report printed) shown
               (append (search-content search (format nil "report of ~A" type) report)
                       (search-content search (format nil "printed form of ~A" type) printed))))
           (alexandria:hash-table-keys (lks-witness-conditions witness))))

(defun lks-told-findings (search witness)
  "The findings in every line of the log and of a command, and in every condition of WITNESS."
  (append (lks-log-findings search witness) (lks-output-findings search witness)
          (lks-condition-findings search witness)))

(defun lks-other-findings (search directory)
  "The findings in the octets of each of LKS-OTHER-FILES of DIRECTORY."
  (mappend (lambda (path)
             (search-content search (format nil "file ~A" (file-namestring path))
                             (alexandria:read-file-into-byte-vector path)))
           (lks-other-files directory)))

(defun lks-database-findings (search directory)
  "The findings in the two databases in DIRECTORY, every column of every table, the file and its log, and in
the octets of every other file there."
  (append (mappend (lambda (name) (search-database search (concatenate 'string directory name ".db")))
                   '("koseki" "akaibu"))
          (lks-other-findings search directory)))

(defun lks-vacuumed! (directory)
  "Write the two databases of DIRECTORY anew, without the space that nothing uses, into a directory below it,
which is answered.

This is the whole allowance for FL-APP-26 (\"The unused space of the main file: open; only VACUUM clears it\"):
no place is left out of the search, and no finding is dropped. What is searched for a deleted person is this
copy beside the log of the original, so all that a row, an index, the schema or the log holds is found, and
only what no page in use holds is not."
  (let ((to (concatenate 'string directory "vacuumed/")))
    (ensure-directories-exist to)
    (dolist (name '("koseki" "akaibu") to)
      (let ((from (concatenate 'string directory name ".db"))
            (new (concatenate 'string to name ".db")))
        (uiop:delete-file-if-exists new)
        (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
          (sqlite:with-open-database (database from)
            (sqlite:execute-non-query database "VACUUM INTO ?" new))
          ;; as the library opens one
          (sqlite:with-open-database (database new)
            (sqlite:execute-single database "PRAGMA journal_mode = wal")))))))

(defun lks-left-findings (search directory)
  "The findings of SEARCH for a deleted person in the databases of DIRECTORY, but for the unused space of the
main files (LKS-VACUUMED!)."
  (append (mappend (lambda (file)
                     (if (alexandria:ends-with-subseq "-wal" file)
                         (search-content search (format nil "file ~A" (file-namestring file))
                                         (alexandria:read-file-into-byte-vector file))
                         '()))
                   (lks-files directory))
          (lks-other-findings search directory)
          (lks-database-findings search (lks-vacuumed! directory))))

(defun lks-table-rows (directory)
  "((DATABASE TABLE) . ROWS) of each table in the databases of DIRECTORY."
  (mappend (lambda (name)
             (let ((path (concatenate 'string directory name ".db")))
               (mapcar (lambda (row)
                         (cons (list name (first row))
                               (first (first (lks-rows path (format nil "SELECT count(*) FROM ~A"
                                                                   (first row)))))))
                       (lks-rows path "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite%'"))))
           '("koseki" "akaibu")))

(defun lks-places (findings)
  "The places of FINDINGS, each once."
  (sort (remove-duplicates (mapcar #'first findings) :test #'string=) #'string<))
