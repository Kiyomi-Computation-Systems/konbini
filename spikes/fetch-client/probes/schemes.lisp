;;;; Case 9: refused schemes. A URL or a Location of file:, ftp:, gopher: or
;;;; dict: is refused by the transport's own configuration. Nothing is read
;;;; from the filesystem and no connection is attempted.
;;;;
;;;; "Nothing is read" is held by an inotify watch on a real readable file: it
;;;; reports any open of it, by anyone. "No connection" is held by a recording
;;;; server, which the URL names and the hop is also pointed at.
;;;;
;;;; The restriction that refuses is CURLOPT_PROTOCOLS: curl holds the target of a
;;;; redirect to it as well. CURLOPT_REDIR_PROTOCOLS matters only when a caller both
;;;; turns following on and opens the other; the lines "following forced on" show it.
;;;;
;;;; SPIKE_BREAK=open-protocols sets CURLOPT_PROTOCOLS_STR and
;;;; CURLOPT_REDIR_PROTOCOLS_STR to "all" after the hop's own options, which is
;;;; the hop without its restriction.

(in-package #:fetch-client)

(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))
(defparameter *canary* "canary-9: the contents of a local file")

;;; The hop

(defun tweaked-hop (url address port tweak &key (deadline 5))
  "PERFORM-HOP of hop.lisp, with TWEAK called on the handle after the hop's own
options are set."
  (let ((hop (make-hop :limit 1048576))
        (connect-to (slist-of-one (connect-to-entry address port))))
    (unwind-protect
         (let ((handle (easy-init!))
               (*hop* hop))
           (cffi:with-foreign-object (error-buffer :char 256)
             (setf (cffi:mem-aref error-buffer :char 0) 0)
             (unwind-protect
                  (progn
                    (set-transport-options! handle url connect-to error-buffer
                                            :limit 1048576 :deadline deadline
                                            :accept-encoding "gzip, deflate")
                    (funcall tweak handle)
                    (outcome hop handle (perform! handle) error-buffer))
               (easy-cleanup! handle))))
      (slist-free-all! connect-to))))

(defun open-protocols! (handle)
  (set-option! handle :protocols "all")
  (set-option! handle :redirect-protocols "all"))

(defun do-hop (url address port)
  (cond ((string/= *break* "open-protocols") (fetch-one-hop url address port :deadline 3))
        ((curl?) (tweaked-hop url address port #'open-protocols! :deadline 3))
        (t (let ((*spoiled* '(:open-schemes)))
             (fetch-one-hop url address port :deadline 3)))))

;;; Was the file opened?

(defun watch-file! (path)
  "An inotify descriptor that reports every open and read of PATH."
  (let ((descriptor (cffi:foreign-funcall "inotify_init1" :int #x800 :int))) ; IN_NONBLOCK
    (unless (and (>= descriptor 0)
                 (>= (cffi:foreign-funcall "inotify_add_watch"
                                           :int descriptor :string path
                                           :uint32 #x21 :int) ; IN_ACCESS | IN_OPEN
                     0))
      (error 'kit-error :what "inotify did not start" :output path))
    descriptor))

(defun touched? (descriptor)
  "True when the watched file was opened or read since the last call."
  (cffi:with-foreign-object (buffer :uint8 4096)
    (serapeum:nlet drain ((seen? nil))
      (if (plusp (cffi:foreign-funcall "read" :int descriptor :pointer buffer
                                              :size 4096 :long))
          (drain t)
          seen?))))

;;; One URL

(defun summary (outcome)
  (etypecase outcome
    (answer (list :answer (answer-status outcome)
                  :body (octets-to-text
                         (subseq (answer-body outcome)
                                 0 (min 60 (length (answer-body outcome)))))))
    (failure (list (failure-kind outcome) :code (failure-code outcome)
                   :message (failure-message outcome)))))

(defun try-url (url recorder watch)
  "One hop for URL, pointed at RECORDER. Returns the outcome, the connections
RECORDER got, and whether the watched file was touched."
  (let* ((before (server-connections recorder))
         (outcome (do-hop url (server-address recorder) (server-port recorder))))
    (sleep 0.3)                         ; let the recorder log what reached it
    (let ((connections (- (server-connections recorder) before))
          (touched (touched? watch)))
      (observe (format nil "~S" url)
               (append (summary outcome)
                       (list :connections connections :file-opened touched)))
      (values outcome connections touched))))

(defun refused? (url recorder watch)
  "True when the transport refused URL by its protocol list and nothing else
happened."
  (multiple-value-bind (outcome connections touched) (try-url url recorder watch)
    (and (failure-p outcome)
         (eq :refused-scheme (failure-kind outcome))
         (eql (if (curl?) 1 nil) (failure-code outcome))
         (zerop (failure-octets outcome))
         (zerop connections)
         (not touched))))

(defun harmless? (url recorder watch)
  "True when URL gave no answer, no connection and no read, whatever the error."
  (multiple-value-bind (outcome connections touched) (try-url url recorder watch)
    (and (failure-p outcome) (zerop connections) (not touched))))

;;; A Location of the scheme

(defun location-not-followed? (location recorder watch)
  "True when a 302 to LOCATION comes back as it is."
  (with-server (first-server (start-scripted-server!
                              `((:await-request)
                                (:send ,(http-head "HTTP/1.1 302 Found"
                                                   (format nil "Location: ~A" location)
                                                   "Content-Length: 0"
                                                   "Connection: close")))
                              :address "127.0.0.2"))
    (let* ((before (server-connections recorder))
           (outcome (do-hop "http://site.test/start"
                            (server-address first-server) (server-port first-server))))
      (sleep 0.3)
      (let ((connections (server-connections first-server))
            (others (- (server-connections recorder) before))
            (touched (touched? watch)))
        (observe (format nil "Location ~S" location)
                 (append (summary outcome)
                         (list :location (and (answer-p outcome)
                                              (answer-header outcome "location"))
                               :first-server-connections connections
                               :recorder-connections others
                               :file-opened touched)))
        ;; What the transport would do if a caller turned following on by
        ;; mistake, and which restriction refuses: an observation, not part of
        ;; the verdict.
        (flet ((observe-followed (label &rest opened)
                 (let ((followed (tweaked-hop "http://site.test/start"
                                              (server-address first-server)
                                              (server-port first-server)
                                              (lambda (handle)
                                                (set-option! handle :follow-location 1)
                                                (dolist (option opened)
                                                  (set-option! handle option "all")))
                                              :deadline 2)))
                   (observe label (append (summary followed)
                                          (list :file-opened (touched? watch)))))))
          (when (curl?)
            (observe-followed "  following forced on, both restrictions kept")
            (observe-followed "  following forced on, PROTOCOLS kept, REDIR_PROTOCOLS opened"
                              :redirect-protocols)
            (observe-followed "  following forced on, PROTOCOLS opened, REDIR_PROTOCOLS kept"
                              :protocols)
            (observe-followed "  following forced on, both opened"
                              :protocols :redirect-protocols)))
        (unless (curl?)
          (observe "  following forced on, the client alone"
                   (let ((*spoiled* '(:follow)))
                     (append (summary (funcall 'client-alone
                                               (format nil "http://~A:~D/start"
                                                       (server-address first-server)
                                                       (server-port first-server))
                                               :limit 1000 :deadline 2))
                             (list :file-opened (touched? watch))))))
        (and (answer-p outcome)
             (= 302 (answer-status outcome))
             (equal location (answer-header outcome "location"))
             (= 1 connections)
             (zerop others)
             (not touched))))))

;;; The run

(defun failures (names predicate)
  "Those of NAMES for which PREDICATE is false. PREDICATE is called on every one."
  (remove nil (mapcar (lambda (name) (if (funcall predicate name) nil name)) names)))

(section "what this client can speak")
(observe "SPIKE_BREAK" *break*)
(when (curl?)
  (observe "protocols built in" (getf (curl-version-info) :protocols)))

(defparameter *path*
  (namestring (write-octets-file! "canary.txt" *canary*)))

(defparameter *watch* (watch-file! *path*))

(section "control: the watch reports a read")
(uiop:read-file-string *path*)
(defparameter *watch-works?* (observe "opened, after the probe read it" (touched? *watch*)))

(with-server (recorder (start-scripted-server!
                        `((:send ,(http-head "220 recorder")) (:pause 0.2))
                        :address "127.0.0.5"))
  (let* ((authority (format nil "127.0.0.5:~D" (server-port recorder)))
         (file-url (format nil "file://~A" *path*))
         (urls (list file-url
                     (format nil "ftp://~A/x" authority)
                     (format nil "gopher://~A/1x" authority)
                     (format nil "dict://~A/d:word" authority)))
         (upper (list (format nil "FILE://~A" *path*)
                      (format nil "File:~A" *path*)
                      (format nil "FTP://~A/x" authority)
                      (format nil "GOPHER://~A/1x" authority)
                      (format nil "DICT://~A/d:word" authority))))
    (section "the four schemes as the URL")
    (let ((bad-urls (failures urls (lambda (url) (refused? url recorder *watch*))))
          (bad-upper (progn
                       (section "upper and mixed case")
                       (failures upper (lambda (url) (refused? url recorder *watch*)))))
          (bad-locations
            (progn
              (section "the four schemes as a Location")
              (failures urls (lambda (url)
                               (location-not-followed? url recorder *watch*))))))
      (section "observations: other schemes")
      (let ((bad-others
              (failures (list (format nil "telnet://~A/" authority)
                              (format nil "ldap://~A/dc=x" authority)
                              (format nil "ldaps://~A/dc=x" authority)
                              (format nil "smb://~A/share/x" authority)
                              (format nil "ws://~A/" authority)
                              (format nil "wss://~A/" authority)
                              (format nil "scp://~A/x" authority)
                              (format nil "sftp://~A/x" authority)
                              (format nil "ftps://~A/x" authority)
                              (format nil "tftp://~A/x" authority)
                              (format nil "smtp://~A/" authority)
                              (format nil "imap://~A/" authority)
                              (format nil "mqtt://~A/x" authority)
                              (format nil "rtsp://~A/x" authority)
                              (format nil "file:~A" *path*)
                              (format nil "file://127.0.0.5~A" *path*)
                              *path*)
                        (lambda (url) (harmless? url recorder *watch*)))))
        (section "observations: URLs without a scheme")
        (mapc (lambda (url) (try-url url recorder *watch*))
              (list (format nil "~A/feed" authority)
                    (format nil "//~A/feed" authority)
                    "ftp.site.test/x"
                    "dict.site.test/x"
                    "ldap.site.test/x"
                    "smtp.site.test/x"))
        (section "observations: CR and LF in an http URL")
        (with-server (server (start-scripted-server!
                              `((:await-request)
                                (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
          (mapc (lambda (url)
                  (observe (format nil "~S" url)
                           (summary (do-hop url (server-address server)
                                            (server-port server)))))
                (list (format nil "http://site.test/a~C~CX-Injected: 1" #\Return #\Newline)
                      (format nil "http://site.test~C~CX-Injected: 1/a" #\Return #\Newline)
                      (format nil "http://site.test/a?q=1~CX-Injected: 1" #\Newline)
                      "http://site.test/a%0d%0aX-Injected:%201"))
          (sleep 0.3)
          (observe "the server's log" (server-log server)))
        (section "observations: curl's code 1 before a connection, and after one")
        (flet ((observe-kind (label outcome)
                 (observe label (append (summary outcome)
                                        (list :connected-to (and (failure-p outcome)
                                                                 (failure-address outcome)))))))
          (observe-kind "ftp: as the URL" (do-hop (second urls) (server-address recorder)
                                                  (server-port recorder)))
          (with-server (old (start-scripted-server! '((:await-request) (:send "hello, 0.9"))))
            (observe-kind "an HTTP/0.9 response to http:"
                          (do-hop "http://site.test/" (server-address old) (server-port old)))
            (observe "connections that server accepted" (server-connections old))))
        (let ((bad (append bad-urls bad-upper
                           (mapcar (lambda (url) (format nil "Location ~A" url))
                                   bad-locations)
                           bad-others)))
          (verdict 9
                   (if (and *watch-works?* (null bad)) :pass :fail)
                   (if bad
                       (format nil "not refused, or connected, or read: ~{~A~^, ~}" bad)
                       (format nil "file, ftp, gopher, dict refused by ~:[the adapter~;curl (code 1)~], no connection, file never opened (watch control ~:[did not fire~;fired~]); as a Location, not followed"
                               (curl?) *watch-works?*))))))))
