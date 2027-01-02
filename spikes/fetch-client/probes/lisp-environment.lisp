;;;; Does a client in Lisp take its proxy from the environment when it is loaded? Each
;;;; part is a process of its own (lisp-environment-child.lisp), started with the proxy
;;;; variables set or without them, which asks the client alone, with no word about a
;;;; proxy, for a page. No verdict: COMPARISON.org takes from here what it says of the
;;;; variables. proxy-env.lisp judges the hop.

(in-package #:fetch-client)

(defparameter *variables*
  '("http_proxy" "https_proxy" "HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "all_proxy"
    "NO_PROXY" "no_proxy"))

(defun named? (entry)
  (some (lambda (name) (uiop:string-prefix-p (format nil "~A=" name) entry)) *variables*))

(defun run-child! (url settings)
  (flet ((path (name) (namestring (merge-pathnames name *spike-directory*))))
    (let ((output (make-string-output-stream)))
      (sb-ext:run-program (path "../../scripts/sbcl-sealed.sh")
                          (list "--non-interactive" "--load" (path "probes/common.lisp")
                                "--load" (path "probes/lisp-environment-child.lisp"))
                          :environment (append settings (list (format nil "SPIKE_URL=~A" url))
                                               (remove-if #'named? (sb-ext:posix-environ)))
                          :input nil :output output :error :output)
      (write-string (without-paths (get-output-stream-string output)))
      (finish-output))))

(defun page (text)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK" (format nil "Content-Length: ~D" (length text))) ,text)))

(with-server (server (start-scripted-server! (page "direct") :address "127.0.0.2"))
  (with-server (proxy (start-scripted-server! (page "by the proxy") :address "127.0.0.4"))
    (let ((url (format nil "http://127.0.0.2:~D/" (server-port server)))
          (proxy-url (format nil "http://127.0.0.4:~D" (server-port proxy))))
      (flet ((try (title names)
               (section title)
               (let ((before (list (server-connections server) (server-connections proxy))))
                 (run-child! url (mapcar (lambda (name) (format nil "~A=~A" name proxy-url)) names))
                 (sleep 0.3)
                 (observe "connections at the server, at the proxy"
                          (mapcar #'- (list (server-connections server) (server-connections proxy))
                                  before)))))
        (try "no variable set" '())
        (try "HTTP_PROXY" '("HTTP_PROXY"))
        (try "HTTPS_PROXY" '("HTTPS_PROXY"))
        (try "http_proxy, https_proxy, ALL_PROXY and all_proxy"
             '("http_proxy" "https_proxy" "ALL_PROXY" "all_proxy"))))))
