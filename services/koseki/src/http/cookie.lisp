(in-package #:konbini.service.koseki.http)

;;;; The writer of the one session cookie (ADR 0004, "Credentials and authentication"). Pure. It
;;;; takes a value and a lifetime and nothing else, so no caller can write the cookie with a Domain
;;;; or without Secure (ADR 0004, AC 4). Reading a Cookie header is WP23's.

(defun %cookie-text? (value)
  "True when VALUE is a non-empty string of ASCII letters, digits, hyphens and underscores."
  (and (stringp value)
       (plusp (length value))
       (every (lambda (character)
                (or (char<= #\a character #\z)
                    (char<= #\A character #\Z)
                    (char<= #\0 character #\9)
                    (char= #\- character)
                    (char= #\_ character)))
              value)))

(defun %cookie (value max-age)
  "The one line that names the cookie and its attributes."
  (format nil "__Host-konbini_session=~A; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=~D"
          value max-age))

(defun session-cookie (text max-age)
  "The value of the Set-Cookie header that gives a client the session TEXT, a CREDENTIAL-TEXT,
for MAX-AGE seconds, a positive integer: the absolute lifetime that remains (ADR 0014). Exactly

  __Host-konbini_session=TEXT; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=MAX-AGE

A TEXT with a character outside the letters, digits, hyphen and underscore of a credential is a
TYPE-ERROR that does not hold it, so nothing can add an attribute."
  (%require-unprinted text '(satisfies %cookie-text?))
  (%require-unprinted max-age '(integer 1))
  (%cookie text max-age))

(defun cleared-session-cookie ()
  "The value of the Set-Cookie header that makes a client drop the session cookie: the same
name and attributes, which a browser compares, an empty value and Max-Age=0."
  (%cookie "" 0))
