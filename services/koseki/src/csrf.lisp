(in-package #:konbini.service.koseki)

;;;; The CSRF token of a session (ADR 0004; ADR 0014: "derived from the session value, so Koseki
;;;; can return it again without storing anything recoverable"). Pure. The derivation stands in
;;;; CSRF-TOKEN alone. WORKING ASSUMPTION until the owner decides (decision 19): the HMAC-SHA-256 of
;;;; the ASCII text "konbini.koseki.csrf" under the session's 32 secret octets, in base64url
;;;; without padding, 43 characters. A client holds one no longer than its session, so a change
;;;; costs each browser one 403 and a read of /sessions/current.

(defconstant +csrf-token-characters+ 43
  "A HMAC-SHA-256 in base64url without padding.")

(defun csrf-token (credential)
  "The CSRF token of CREDENTIAL, a :SESSION: a fresh string, the same on every call. Another
kind is a TYPE-ERROR. It is a secret of the session: it goes to its holder and into no log."
  (%require-unprinted (credential-kind credential) '(eql :session))
  (let ((mac (ironclad:make-mac :hmac (%credential-secret-of credential) :sha256)))
    (ironclad:update-mac mac (sb-ext:string-to-octets "konbini.koseki.csrf"
                                                      :external-format :ascii))
    (konbini.lib.http.base64url:base64url-text (ironclad:produce-mac mac))))

(defun csrf-token-matches? (credential text)
  "True when TEXT, the value of X-CSRF-Token or NIL when the header is absent, is the CSRF
token of CREDENTIAL, a :SESSION. NIL and a text of another length are false. The comparison is
in constant time. A repeated header, which arrives joined by a comma, is no token."
  (let ((token (csrf-token credential)))
    (and (stringp text)
         (= +csrf-token-characters+ (length text))
         (every (lambda (character) (< (char-code character) 128)) text)
         (ironclad:constant-time-equal
          (sb-ext:string-to-octets token :external-format :ascii)
          (sb-ext:string-to-octets text :external-format :ascii)))))
