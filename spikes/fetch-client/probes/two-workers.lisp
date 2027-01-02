;;;; Case 13: two worker threads, 1,000 requests each over plain HTTP, and then
;;;; 200 each over TLS. Passes when no descriptor, thread, handle or foreign
;;;; memory is left, every request ended as planned, and every answer came from
;;;; the server its own worker chose.
;;;;
;;;; Every seventh request goes to a silent server and ends at its deadline;
;;;; every other tenth one passes the size limit, by turns stopped by curl's own
;;;; check and by the write callback alone. Three more in twenty fail by a code of
;;;; curl's own before there is a response: a connection refused, a scheme refused, and
;;;; a certificate refused. The failure paths are in the count.
;;;;
;;;; Each worker has servers of its own, at an address of its own, whose body
;;;; names the worker. Over TLS each also has an authority of its own, so an
;;;; answer that crossed over would fail the certificate check as well.
;;;;
;;;; The two threads live for the whole run and pause ten times, so memory is
;;;; read while nothing is in flight. Foreign memory is read twice: resident
;;;; memory after a full collection, and the octets that malloc_info of glibc
;;;; says are handed out. The second is exact, and the verdict rests on it.
;;;;
;;;; For a client in Lisp the sockets are counted in place of the easy handles, the TLS
;;;; contexts in place of the multi handles, and the TLS streams in place of the lists.
;;;; The breaks act on those: leak-handle leaves a descriptor open for one socket in
;;;; fifty, and leak-multi and leak-failed leave a context. A socket object that is only
;;;; forgotten is closed by SBCL's collector, so the descriptors alone would not show it:
;;;; the count does.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   leak-handle  one easy handle in fifty is not cleaned up, though it is
;;;;                counted as if it were: only the memory can show it
;;;;   leak-multi   the same, of the multi handles
;;;;   leak-failed  no easy handle is cleaned up whose transfer failed by a code of
;;;;                curl's with no response, though it is counted
;;;;   skip-count   some are cleaned up and not counted: only the count shows it
;;;;   crosstalk    one request in a hundred goes to the other worker's server
;;;;   descriptor   each pause leaves a descriptor open
;;;;
;;;; TLS_REQUESTS, 200 unless set, is each worker's requests over TLS, in tens:
;;;; growth that does not follow it is not a leak.

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defun break? (name) (equal name *break*))

;;; Counting easy handles, multi handles and string lists, from any thread

(defstruct (counter (:constructor make-counter ()))
  (value 0 :type sb-ext:word))

(defun count! (counter) (sb-ext:atomic-incf (counter-value counter)))

(defparameter *handles-created* (make-counter))
(defparameter *handles-cleaned* (make-counter))
(defparameter *multis-created* (make-counter))
(defparameter *multis-cleaned* (make-counter))
(defparameter *lists-created* (make-counter))
(defparameter *lists-freed* (make-counter))

(sb-int:encapsulate '%easy-init 'count
                    (lambda (function)
                      (count! *handles-created*)
                      (funcall function)))
(sb-int:encapsulate 'easy-cleanup! 'count
                    (lambda (function handle)
                      (let ((chosen? (zerop (mod (count! *handles-cleaned*) 50))))
                        (unless (or (and chosen? (break? "leak-handle"))
                                    (and (break? "leak-failed")
                                         (null (hop-stopped *hop*))
                                         (zerop (response-code handle))))
                          (funcall function handle))
                        (when (and chosen? (break? "skip-count"))
                          (sb-ext:atomic-decf (counter-value *handles-cleaned*))))))
(sb-int:encapsulate '%multi-init 'count
                    (lambda (function)
                      (count! *multis-created*)
                      (funcall function)))
(sb-int:encapsulate 'multi-cleanup! 'count
                    (lambda (function multi)
                      (let* ((chosen? (zerop (mod (count! *multis-cleaned*) 50)))
                             (code (if (and chosen? (break? "leak-multi"))
                                       0
                                       (funcall function multi))))
                        ;; curl refuses, and frees nothing, when it believes it
                        ;; is still inside a callback.
                        (unless (zerop code)
                          (sb-ext:atomic-decf (counter-value *multis-cleaned*)))
                        code)))
(sb-int:encapsulate '%slist-append 'count
                    (lambda (function list text)
                      (count! *lists-created*)
                      (funcall function list text)))
(sb-int:encapsulate 'slist-free-all! 'count
                    (lambda (function list)
                      (funcall function list)
                      (count! *lists-freed*)))

;;; The same for a client in Lisp

(defun count-maker! (name counter)
  (sb-int:encapsulate name 'count
                      (lambda (function &rest arguments)
                        (let ((made (apply function arguments)))
                          (count! counter)
                          made))))

(defun count-closer! (name counter leaks?)
  "LEAKS? is called with how many were closed before: true leaves this one open."
  (sb-int:encapsulate name 'count
                      (lambda (function thing)
                        (let ((number (count! counter)))
                          (cond ((not (funcall leaks? number)) (funcall function thing))
                                ((eq counter *handles-cleaned*)
                                 (funcall function thing)
                                 (sb-posix:open "/dev/null" sb-posix:o-rdonly)))
                          (when (and (eq counter *handles-cleaned*) (break? "skip-count")
                                     (zerop (mod number 50)))
                            (sb-ext:atomic-decf (counter-value counter)))))))

(unless (curl?)
  (count-maker! 'make-socket! *handles-created*)
  (count-maker! 'make-tls-context! *multis-created*)
  (count-maker! 'start-tls! *lists-created*)
  (count-closer! 'close-socket! *handles-cleaned*
                 (lambda (number) (and (break? "leak-handle") (zerop (mod number 50)))))
  (count-closer! 'free-tls-context! *multis-cleaned*
                 (lambda (number)
                   (or (and (break? "leak-multi") (zerop (mod number 50)))
                       (and (break? "leak-failed") (zerop (mod number 5))))))
  (count-closer! 'close-tls! *lists-freed* (constantly nil)))

(defun balance ()
  (list :handles (- (counter-value *handles-created*) (counter-value *handles-cleaned*))
        :multis (- (counter-value *multis-created*) (counter-value *multis-cleaned*))
        :lists (- (counter-value *lists-created*) (counter-value *lists-freed*))))

(defun threads-of-process ()
  (length (directory "/proc/self/task/*/" :resolve-symlinks nil)))

(defun sample (requests)
  "What the process holds, with no request in flight."
  (sb-ext:gc :full t)
  (list :requests requests :malloc (malloc-in-use) :rss-kib (status-field "VmRSS")
        :peak-kib (peak-memory) :descriptors (open-descriptors) :threads (threads-of-process)))

;;; What a worker asks for

(defparameter *page-octets* 20000)
(defparameter *small-limit* 1000)
(defparameter *short-deadline* 0.05)

(defstruct site
  "The servers of one worker."
  (name nil :read-only t) (url nil :read-only t) (ca-file nil :read-only t)
  (pages nil :read-only t) (silent nil :read-only t)
  (stranger nil :read-only t)           ; its certificate is from no authority given
  (closed nil :read-only t))            ; a port where every connection is refused

(defvar *bound* '() "Sockets bound and not listening. Nobody else can take their ports.")

(defun closed-port! (address)
  "A port of ADDRESS that refuses connections for as long as the probe runs."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-bind socket (sb-bsd-sockets:make-inet-address address) 0)
    (push socket *bound*)
    (nth-value 1 (sb-bsd-sockets:socket-name socket))))

(defun start-stranger! (name address)
  "A TLS server for NAME.test whose authority nobody is given."
  (let ((authority (make-authority! (format nil "stranger-~A" name))))
    (start-tls-server! (make-certificate! (format nil "strange-~A" name) "site.test"
                                          '("subjectAltName=DNS:site.test") authority)
                       :mode :www :address address)))

(defun page-body (name)
  (let ((text (format nil "the page of ~A;" name)))
    (concatenate 'string text
                 (make-string (- *page-octets* (length text)) :initial-element #\.))))

(defun page-head (name)
  (http-head "HTTP/1.1 200 OK" (format nil "X-Site: ~A" name)
             (format nil "Content-Length: ~D" *page-octets*)))

(defun planned-ending (number)
  "How request NUMBER, from 1, must end."
  (cond ((zerop (mod number 7)) :deadline)
        ((zerop (mod number 20)) :too-large-by-callback)
        ((zerop (mod number 10)) :too-large-by-curl)
        (t (case (mod number 20)
             (3 :refused-connection)
             (11 :refused-scheme)
             (17 :refused-certificate)
             (t :answer)))))

(defun to-pages? (plan)
  "True when a request with PLAN is one the site's page server sees."
  (and (member plan '(:answer :too-large-by-curl :too-large-by-callback)) t))

(defparameter *some-ca* (certificate-file (make-authority! "some"))
  "Anchors for the plain sites, which have none of their own. They signed nothing.")

(defun request! (site number target)
  "Run request NUMBER of the worker of SITE. TARGET is the site whose servers it
connects to: SITE itself, but for the break CROSSTALK."
  (let* ((plan (planned-ending number))
         (server (case plan
                   (:deadline (site-silent target))
                   (:refused-certificate (site-stranger target))
                   (t (site-pages target)))))
    (fetch-one-hop (case plan
                     (:refused-scheme "ftp://site.test/x")
                     (:refused-certificate "https://site.test/")
                     (t (format nil "~A~@[?~D~]" (site-url site)
                                (and (null (site-ca-file site)) number))))
                   (server-address server)
                   (if (eq :refused-connection plan) (site-closed target) (server-port server))
                   :ca-file (or (site-ca-file site)
                                (and (eq :refused-certificate plan) *some-ca*))
                   :deadline (if (eq :deadline plan) *short-deadline* 30)
                   :limit (if (member plan '(:too-large-by-curl :too-large-by-callback))
                              *small-limit*
                              1000000)
                   :early-size-check? (not (eq :too-large-by-callback plan)))))

(defun actual-ending (site outcome)
  "As PLANNED-ENDING names it, or what went wrong. An answer counts only when
all of it is the page of SITE, from the address of SITE."
  (etypecase outcome
    (answer
     (cond ((not (equal (site-name site) (answer-header outcome "x-site")))
            (list :answer-of-another (answer-header outcome "x-site")))
           ((not (string= (page-body (site-name site)) (octets-to-text (answer-body outcome))))
            :wrong-body)
           ((not (equal (server-address (site-pages site)) (answer-address outcome)))
            (list :wrong-address (answer-address outcome)))
           (t :answer)))
    (failure
     (case (failure-kind outcome)
       (:deadline :deadline)
       (:connect-failure (if (if (curl?)
                                 (eql 7 (failure-code outcome))
                                 (search "refused" (failure-message outcome) :test #'char-equal))
                             :refused-connection
                             :no-connection))
       (:refused-scheme :refused-scheme)
       (:tls-failure (if (if (curl?)
                             (eql 60 (failure-code outcome))
                             (search "verify" (failure-message outcome)))
                         :refused-certificate
                         :other-tls-failure))
       (:too-large (if (if (curl?) (= 63 (failure-code outcome)) (failure-message outcome))
                       :too-large-by-curl
                       :too-large-by-callback))
       (t (list (failure-kind outcome) (failure-code outcome) (failure-message outcome)))))))

;;; The workers

(defstruct worker
  (site nil :read-only t)
  (other nil :read-only t)
  (go (sb-thread:make-semaphore) :read-only t)
  (done (sb-thread:make-semaphore) :read-only t)
  (endings (make-hash-table :test 'equal) :read-only t)
  (surprises '()))

(defun target-of (worker number)
  (if (and (break? "crosstalk") (= 1 (mod number 100)))
      (worker-other worker)
      (worker-site worker)))

(defun work! (worker requests rounds)
  "ROUNDS rounds of requests, REQUESTS in all, waiting before each round."
  (let ((per-round (/ requests rounds)))
    (dotimes (round rounds)
      (sb-thread:wait-on-semaphore (worker-go worker))
      (dotimes (index per-round)
        (let* ((number (+ 1 index (* round per-round)))
               (ending (actual-ending (worker-site worker)
                                      (request! (worker-site worker) number
                                                (target-of worker number)))))
          (incf (gethash ending (worker-endings worker) 0))
          (unless (equal ending (planned-ending number))
            (push (list number ending) (worker-surprises worker)))))
      (sb-thread:signal-semaphore (worker-done worker)))
    ;; Stay until the last sample is taken: a thread's end frees what it cached.
    (sb-thread:wait-on-semaphore (worker-go worker))
    :finished))

(defun run-round! (workers)
  (dolist (worker workers) (sb-thread:signal-semaphore (worker-go worker)))
  (dolist (worker workers) (sb-thread:wait-on-semaphore (worker-done worker))))

(defparameter *leaked* '() "What the break DESCRIPTOR opened.")

(defun samples-of-run! (workers requests rounds)
  "Run the workers to their end and return the sample after each round."
  (let ((threads (mapcar (lambda (worker)
                           (sb-thread:make-thread #'work! :name "fetch worker"
                                                          :arguments (list worker requests rounds)))
                         workers))
        (samples '()))
    (dotimes (round rounds)
      (run-round! workers)
      (when (break? "descriptor")
        (push (open "/dev/null") *leaked*))
      (push (sample (* (length workers) (/ requests rounds) (1+ round))) samples)
      (format t "~&   ~{~(~A~) ~D~^, ~}~%" (first samples))
      (finish-output))
    (dolist (worker workers) (sb-thread:signal-semaphore (worker-go worker)))
    (observe "how the threads ended"
             (mapcar (lambda (thread) (sb-thread:join-thread thread :default :died)) threads))
    (nreverse samples)))

(defun planned-counts (requests)
  (let ((counts (make-hash-table :test 'equal)))
    (dotimes (index requests)
      (incf (gethash (planned-ending (1+ index)) counts 0)))
    counts))

(defun counts-list (table)
  (sort (alexandria:hash-table-alist table) #'string<
        :key (lambda (entry) (princ-to-string (car entry)))))

;;; The verdict compares before with after, no worker alive in either. While the
;;; workers live, their own malloc caches move by a few KiB, which would hide a
;;; small leak or look like one.
;;;
;;; A leak of the smallest thing malloc gives (32 octets with its header) on
;;; the rarest path (one request in twenty, a little less the sevenths) is more
;;; than an octet a request.
(defparameter *octets-per-request* 1)

(defparameter *warm-up* 20 "Requests of each worker; every way to end is among them.")

(defun workers-for (sites)
  (list (make-worker :site (first sites) :other (second sites))
        (make-worker :site (second sites) :other (first sites))))

(defun check-run! (title sites requests rounds)
  "Two workers, REQUESTS each. Returns true when nothing was left, the endings
were those planned, and nothing crossed over."
  (section title)
  (let* ((workers (workers-for sites)))
    ;; A short run of the same shape: what curl, GnuTLS and SBCL allocate once,
    ;; threads included, is there before the count begins.
    (observe "a run to warm up, requests a worker" *warm-up*)
    (samples-of-run! (workers-for sites) *warm-up* 1)
    (let* ((before (observe "before" (sample 0)))
           (samples (samples-of-run! workers requests rounds))
           (after (observe "after, the threads gone" (sample (* 2 requests))))
           (first-sample (first samples))
           (last-sample (car (last samples)))
           (half (nth (1- (floor rounds 2)) samples))
           (growth (observe "malloc's growth from before to after, octets"
                            (- (getf after :malloc) (getf before :malloc)))))
      (observe "the same, octets a request" (float (/ growth (* 2 requests))))
      (observe "malloc's growth from the first pause to the last, octets"
               (- (getf last-sample :malloc) (getf first-sample :malloc)))
      (observe "resident memory's growth over the second half, KiB"
               (- (getf last-sample :rss-kib) (getf half :rss-kib)))
      (observe "created less cleaned up" (balance))
      (mapc (lambda (worker)
              (observe (format nil "endings of ~A" (site-name (worker-site worker)))
                       (counts-list (worker-endings worker)))
              (observe "endings not planned, the first five"
                       (let ((surprises (reverse (worker-surprises worker))))
                         (subseq surprises 0 (min 5 (length surprises))))))
            workers)
      (let ((checks
              (list
               (cons "descriptors" (= (getf before :descriptors) (getf after :descriptors)))
               (cons "threads" (= (getf before :threads) (getf after :threads)))
               (cons "handles and lists" (equal '(:handles 0 :multis 0 :lists 0) (balance)))
               (cons "foreign memory" (< growth (* *octets-per-request* 2 requests)))
               (cons "endings" (every (lambda (worker)
                                        (and (null (worker-surprises worker))
                                             (equalp (planned-counts requests)
                                                     (worker-endings worker))))
                                      workers)))))
        (observe "checks" checks)))))

;;; Plain HTTP

(defun plain-site! (name address)
  (make-site
   :name name :url (format nil "http://site.test/~A" name)
   :pages (start-scripted-server!
           `((:await-request) (:send ,(page-head name) ,(page-body name)))
           :address address)
   :silent (start-scripted-server! '((:await-request) (:hold)) :address address)
   :stranger (start-stranger! name address)
   :closed (closed-port! address)))

(defun own-requests? (site requests)
  "True when the server of SITE accepted one connection for each request that
was for it, those of the warm-up included, and no request of another."
  (let* ((lines (server-lines (site-pages site) "REQUEST"))
         (own (count-if (lambda (line) (search (format nil " /~A?" (site-name site)) line)) lines))
         (planned (reduce #'+ (list *warm-up* requests)
                          :key (lambda (count)
                                 (count-if #'to-pages?
                                           (mapcar #'planned-ending
                                                   (alexandria:iota count :start 1)))))))
    (observe (format nil "~A: connections, requests, its own requests, planned" (site-name site))
             (list (server-connections (site-pages site)) (length lines) own planned))
    (= (server-connections (site-pages site)) (length lines) own planned)))

(defparameter *plain*
  (let ((sites (list (plain-site! "one" "127.0.0.2") (plain-site! "two" "127.0.0.3"))))
    (append (check-run! "plain HTTP, 2 workers, 1,000 requests each" sites 1000 10)
            (list (cons "connections" (every (lambda (site) (own-requests? site 1000)) sites))))))

(mapc #'stop-server! *servers*)

;;; TLS

(defun tls-site! (name address)
  (let* ((authority (make-authority! (format nil "authority-~A" name)))
         (certificate (issue-certificate! authority (format nil "~A.test" name))))
    (write-octets-file! name (page-head name) (page-body name))
    (make-site :name name :url (format nil "https://~A.test/~A" name name)
               :ca-file (certificate-file authority)
               :pages (start-tls-server! certificate :mode :files :address address
                                                     :directory (scratch-directory))
               :silent (start-tls-server! certificate :mode :silent :address address)
               :stranger (start-stranger! name address)
               :closed (closed-port! address))))

(defparameter *tls-requests* (parse-integer (or (uiop:getenv "TLS_REQUESTS") "200")))

(defparameter *tls*
  (check-run! (format nil "TLS, 2 workers, ~D requests each" *tls-requests*)
              (list (tls-site! "one" "127.0.0.2") (tls-site! "two" "127.0.0.3")) *tls-requests* 10))

;;; What is global

(when (curl?)
  (section "what is global in this library"))

(defun features ()
  (cffi:with-foreign-slots ((features) (%version-info 0) (:struct version-data))
    features))

(when (curl?)
  (observe "curl_version_info has CURL_VERSION_THREADSAFE (curl_global_init may race)"
           (logbitp 30 (features)))

  (let ((before (malloc-in-use)))
    (flet ((init-often! ()
             (let ((codes '()))
               (dotimes (turn 1000)
                 (pushnew (%global-init +global-all+) codes))
               codes)))
      (let ((threads (list (sb-thread:make-thread #'init-often!)
                           (sb-thread:make-thread #'init-often!))))
        (observe "codes of 2 x 1,000 more calls of curl_global_init, from two threads"
                 (mapcar #'sb-thread:join-thread threads))))
    (observe "malloc's growth over them, octets" (- (malloc-in-use) before))
    ;; As many calls of curl_global_cleanup leave the first initialization.
    (dotimes (turn 2000)
      (cffi:foreign-funcall "curl_global_cleanup" :void))
    (let ((server (start-scripted-server!
                   `((:await-request) (:send ,(page-head "one") ,(page-body "one"))))))
      (observe "a hop after 2,000 calls of curl_global_cleanup returns an answer"
               (answer-p (fetch-one-hop "http://site.test/" (server-address server)
                                        (server-port server)))))))

(flet ((failed (checks) (mapcar #'car (remove-if #'cdr checks))))
  (verdict 13
           (if (and (null (failed *plain*)) (null (failed *tls*))) :pass :fail)
           (format nil "2 x 1,000 plain: ~:[FAILED ~{~A~^, ~}~;nothing left, nothing crossed~*~]; 2 x ~D TLS: ~:[FAILED ~{~A~^, ~}~;nothing left, nothing crossed~*~]; ~D ~A created, ~D cleaned up; ~D ~A created, ~D cleaned up"
                   (null (failed *plain*)) (failed *plain*)
                   *tls-requests* (null (failed *tls*)) (failed *tls*)
                   (counter-value *handles-created*) (if (curl?) "easy handles" "sockets")
                   (counter-value *handles-cleaned*)
                   (counter-value *multis-created*) (if (curl?) "multi handles" "TLS contexts")
                   (counter-value *multis-cleaned*))))
