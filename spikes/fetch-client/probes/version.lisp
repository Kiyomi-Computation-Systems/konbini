;;;; Case 14: the version string names curl's version and the TLS library's,
;;;; so `make doctor' can hold both to a pin.

(in-package #:fetch-client)

(defun product-version (token)
  "The name and the version of a token such as libcurl/8.20.0, when what
follows the slash begins with a digit; otherwise NIL."
  (let ((slash (position #\/ token)))
    (if (and slash (< (1+ slash) (length token))
             (digit-char-p (char token (1+ slash))))
        (values (subseq token 0 slash) (subseq token (1+ slash)))
        nil)))

(section "what the loaded library says it is")

(let* ((text (observe "curl_version" (curl-version)))
       (info (curl-version-info))
       (tokens (uiop:split-string text :separator " "))
       (ssl (getf info :ssl-version)))
  (observe "curl_version_info, version" (getf info :version))
  (observe "curl_version_info, ssl_version" ssl)
  (observe "curl_version_info, libz_version" (getf info :libz-version))
  (observe "curl_version_info, host" (getf info :host))
  (observe "curl_version_info, protocols" (getf info :protocols))
  (observe "the library CFFI loaded by bare name"
           (princ-to-string (cffi:foreign-library-pathname 'libcurl)))
  (observe "the openssl command of this environment" (uiop:stripln (run-openssl! "version")))
  (multiple-value-bind (curl-name curl-number) (product-version (first tokens))
    (multiple-value-bind (ssl-name ssl-number) (and ssl (product-version ssl))
      (verdict 14
               (if (and (equal "libcurl" curl-name)
                        (equal curl-number (getf info :version))
                        ssl-name
                        (member ssl tokens :test #'string=))
                   :pass
                   :fail)
               (format nil "curl ~A, TLS library ~A ~A" curl-number ssl-name ssl-number)))))
