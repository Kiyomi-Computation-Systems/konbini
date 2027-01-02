;;;; Which host does curl take from a URL that two parsers may read in two ways, and
;;;; does the hop ever send credentials? For every shape the outcome and the Host field
;;;; are shown, and for a few over https the name sent for SNI. These are observations:
;;;; the caller's parser decides which host is checked, and these are the shapes on
;;;; which it must agree with curl's or refuse.
;;;;
;;;; The verdict, on case 1, is about credentials: a URL that holds any is refused and
;;;; nothing is sent, no request carries an Authorization field though the HOME of this
;;;; process has a .netrc for the host, and nothing from a .curlrc in HOME or CURL_HOME
;;;; is sent. A control shows that curl does read that .netrc when it is told to.
;;;;
;;;; A client in Lisp has nothing that reads .netrc, so there is no such control for it.
;;;; An inotify watch takes its place: the file is not opened while the requests are
;;;; made, and the watch is seen to fire when the probe reads it. The break netrc has
;;;; the probe read it meanwhile.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   netrc     curl may read .netrc (CURLOPT_NETRC is CURL_NETRC_OPTIONAL)
;;;;   userinfo  curl may take a user name from the URL

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defun netrc-on! (handle) (set-option! handle :netrc 1))

(when (equal *break* "userinfo")
  (setf *spoiled* '(:userinfo)))

(setf *tweak* (cond ((equal *break* "netrc") #'netrc-on!)
                    ((equal *break* "userinfo")
                     (lambda (handle) (set-option! handle :disallow-userinfo 0)))))

;;; Was .netrc opened? As in schemes.lisp.

(defun watch-file! (path)
  (let ((descriptor (cffi:foreign-funcall "inotify_init1" :int #x800 :int))) ; IN_NONBLOCK
    (cffi:foreign-funcall "inotify_add_watch" :int descriptor :string path
                                              :uint32 #x21 :int) ; IN_ACCESS | IN_OPEN
    descriptor))

(defun touched? (descriptor)
  (cffi:with-foreign-object (buffer :uint8 4096)
    (serapeum:nlet drain ((seen? nil))
      (if (plusp (cffi:foreign-funcall "read" :int descriptor :pointer buffer
                                              :size 4096 :long))
          (drain t)
          seen?))))

;;; A home directory with both files. curl's command reads CURL_HOME first.

(defparameter *home* (scratch-file "home/"))
(ensure-directories-exist *home*)
(write-octets-file! "home/.netrc"
                    (format nil "machine good.test login netrc-user password netrc-word~%~
                                 default login anyone password any-word~%"))
(sb-posix:chmod (namestring (scratch-file "home/.netrc")) #o600)
(write-octets-file! "home/.curlrc"
                    (format nil "header = \"X-From-Curlrc: 1\"~%user = \"curlrc-user:word\"~%"))
(mapc (lambda (name) (sb-posix:setenv name (namestring *home*) 1)) '("HOME" "CURL_HOME"))

(defparameter *netrc-path* (namestring (scratch-file "home/.netrc")))
(defparameter *netrc-watch* (watch-file! *netrc-path*))

(defun wide (text)
  "TEXT with its first letter as the full-width form of it."
  (concatenate 'string (string (code-char (+ (char-code (char text 0)) #xfee0))) (subseq text 1)))

(defparameter *shapes*
  (list "http://good.test/"
        "http://good.test\\@evil.test/"
        "http://good.test#@evil.test/"
        "http://good.test?@evil.test/"
        "http://good.test/@evil.test/"
        "http://good.test;@evil.test/"
        "http://good.test%40evil.test/"
        "http://good.test%2f.evil.test/"
        "http://good.test%00.evil.test/"
        "http://good%2etest/"
        "http://good.test;evil.test/"
        "http://good.test,evil.test/"
        "http://good.test evil.test/"
        (format nil "http://good.test~Cevil.test/" #\Tab)
        "http://good.test:80:81/"
        "http://good.test:/"
        "http://good.test:0/"
        "http://good.test:99999/"
        "http://good.test:+81/"
        "http:/good.test/"
        "http:///good.test/"
        "http:////good.test/"
        "http:good.test/"
        "http:\\\\good.test/"
        " http://good.test/"
        "good.test/"
        "HTTP://GOOD.TEST/"
        "http://good.test../"
        "http://.good.test/"
        (format nil "http://~A/" (wide "good.test"))
        (format nil "http://good~Ctest/" (code-char #x3002)) ; the ideographic full stop
        "http://127.1/"
        "http://0x7f.1/"
        "http://017700000001/"
        "http://127.0.0.1./"
        "http://[::1]/"
        "http://[::ffff:127.0.0.1]/"
        "http://[::1%25lo]/"
        "http://[::1]evil.test/"))

(defparameter *with-userinfo*
  (list "http://user:word@good.test/"
        "http://user@good.test/"
        "http://:word@good.test/"
        "http://@good.test/"
        "http://:@good.test/"
        "http://good.test@evil.test/"
        "http://good.test:80@evil.test/"
        "http://good.test%5c@evil.test/"
        "http://a@b@good.test/"))

(defun ending (outcome)
  (if (answer-p outcome)
      (list (answer-status outcome))
      (list (failure-kind outcome) (failure-message outcome))))

(defun new-fields (server seen name)
  "The values of the field NAME in what SERVER logged after its first SEEN lines."
  (remove nil (mapcar (lambda (line)
                        (let ((at (search (format nil " ~A: " name) line)))
                          (and at (subseq line (+ at (length name) 3)))))
                      (nthcdr seen (server-log server)))))

(defun try-url! (server url)
  "Two values: the outcome, and the lines SERVER logged meanwhile."
  (let* ((seen (length (server-log server)))
         (outcome (fetch-one-hop url (server-address server) (server-port server) :deadline 3)))
    (sleep 0.05)
    (observe (remove #\Tab (format nil "~A~:[~; (with a tab)~]" url (find #\Tab url)))
             (append (ending outcome)
                     (let ((hosts (new-fields server seen "Host")))
                       (and hosts (list :host (first hosts))))))
    (values outcome (nthcdr seen (server-log server)))))

(defun sni-observations! ()
  "For a server that completes the handshake: the name for SNI, and the Host field."
  (let* ((authority (make-authority!))
         (certificate (issue-certificate! authority "good.test"
                                          :san "DNS:good.test,DNS:evil.test,IP:127.0.0.1")))
    (mapc (lambda (url)
            (with-server (server (start-tls-server!
                                  certificate :mode :silent
                                  :extra (list "-servername" "good.test"
                                               "-cert2" (namestring (certificate-file certificate))
                                               "-key2" (namestring (certificate-key certificate)))))
              (let ((outcome (fetch-one-hop url (server-address server) (server-port server)
                                            :ca-file (certificate-file authority) :deadline 0.5)))
                (observe url
                         (list (failure-kind outcome)
                               :sni (find "Hostname in TLS" (server-log server) :test #'search)
                               :host (find "Host: " (server-log server) :test #'search))))))
          '("https://good.test/" "https://good.test\\@evil.test/" "https://good.test#@evil.test/"
            "https://good%2etest/" "https://good.test./" "https://127.1/"))))

(observe "SPIKE_BREAK" *break*)

(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
  (section "URLs that two parsers may read in two ways")
  (dolist (url *shapes*)
    (try-url! server url))
  (section "URLs with a user name or a password")
  (let ((not-refused
          (remove-if (lambda (url)
                       (multiple-value-bind (outcome lines) (try-url! server url)
                         (and (failure-p outcome)
                              (eq :refused-userinfo (failure-kind outcome))
                              (null lines))))
                     *with-userinfo*)))
    (section "the host the client would take if userinfo were not refused")
    (with-server (other (start-scripted-server!
                         `((:await-request)
                           (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
      (let ((*tweak* (lambda (handle) (set-option! handle :disallow-userinfo 0)))
            (*spoiled* '(:userinfo)))
        (try-url! other "http://good.test\\@evil.test/")
        (try-url! other "http://good.test;@evil.test/")
        (try-url! other "http://a@b@good.test/")))
    (section "the same over https: the name for SNI")
    (sni-observations!)
    (section "what this process's .netrc and .curlrc added to the requests so far")
    (let ((credentials (observe "Authorization fields"
                                (new-fields server 0 "Authorization")))
          (curlrc (observe "X-From-Curlrc fields" (new-fields server 0 "X-From-Curlrc")))
          (requests (observe "requests" (length (server-lines server "REQUEST"))))
          (seen (length (server-log server))))
      (when (and (not (curl?)) (equal *break* "netrc"))
        (uiop:read-file-string *netrc-path*))
      (let* ((opened? (observe ".netrc was opened" (touched? *netrc-watch*)))
             (control
               (cond ((curl?)
                      (section "control: CURLOPT_NETRC is CURL_NETRC_OPTIONAL")
                      (let ((*tweak* #'netrc-on!))
                        (try-url! server "http://good.test/"))
                      (observe "Authorization fields" (new-fields server seen "Authorization")))
                     (t (section "control: the watch on .netrc")
                        (uiop:read-file-string *netrc-path*)
                        (and (observe "opened, after the probe read it" (touched? *netrc-watch*))
                             (not opened?))))))
        (section "conclusion")
        (verdict 1
                 (if (and (null not-refused) (null credentials) (null curlrc)
                          (plusp requests) control)
                     :pass
                     :fail)
                 (format nil "URLs with userinfo: ~A; ~D requests, ~:[SOME with credentials or a field of .curlrc~;none with credentials~] though HOME has a .netrc for the host (control ~:[FAILED~;passed~])"
                         (if not-refused
                             (format nil "NOT refused: ~{~A~^, ~}" not-refused)
                             (format nil "~R refused, nothing sent" (length *with-userinfo*)))
                         requests
                         (and (null credentials) (null curlrc)) control))))))
