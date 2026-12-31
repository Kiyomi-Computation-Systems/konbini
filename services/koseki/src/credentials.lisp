(in-package #:konbini.service.koseki)

;;;; The three bearer credentials and their text (ADR 0004; ADR 0014, "Password setup tokens").
;;;; Pure. The wire form stands in this file alone, in CREDENTIAL-TEXT and PARSE-CREDENTIAL. It
;;;; outlives a release: see decision 19 of the Phase 3 plan. The form below is a WORKING
;;;; ASSUMPTION until the owner decides.
;;;;
;;;;   konbini_session_0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05_<43 characters>   a session's cookie
;;;;   konbini_api_...                                                       an API token
;;;;   konbini_setup_...                                                     a setup token
;;;;
;;;; The identifier is the canonical UUIDv7; the secret is 32 octets in base64url without
;;;; padding (konbini.lib.http/base64url).

(defconstant +credential-secret-octets+ 32
  "ADR 0004: at least 256 bits of entropy.")

(defconstant +credential-id-characters+ 36)

(defconstant +credential-secret-characters+ 43
  "+CREDENTIAL-SECRET-OCTETS+ octets in base64url without padding.")

(defstruct (credential (:constructor %make-credential (%kind %id %secret)) (:copier nil)
                       (:predicate nil))
  "A bearer credential: its kind, its public id, a canonical UUIDv7 string, and its secret. It
prints its kind only. WIPED? changes once, in WIPE-CREDENTIAL!."
  (%kind nil :type (member :session :api-token :setup-token) :read-only t)
  (%id "" :type string :read-only t)
  (%secret nil :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (%wiped? nil :type boolean))

(defun credential-kind (credential)
  "The kind of CREDENTIAL: :SESSION, :API-TOKEN or :SETUP-TOKEN."
  (%require-unprinted credential 'credential)
  (credential-%kind credential))

(defun credential-id (credential)
  "The public identifier of CREDENTIAL."
  (%require-unprinted credential 'credential)
  (credential-%id credential))

(defun %credential-secret-of (credential)
  "The secret octets of CREDENTIAL, or WIPED-SECRET-USED."
  (when (credential-%wiped? credential)
    (error 'wiped-secret-used))
  (credential-%secret credential))

(defun wipe-credential! (credential)
  "Write zeros over the secret octets of CREDENTIAL. Every later use of the secret is
WIPED-SECRET-USED; its kind and id stay readable. Calling it again does nothing. Texts already
made from it are not reached. Call it once no other thread uses CREDENTIAL. No value."
  (%require-unprinted credential 'credential)
  (setf (credential-%wiped? credential) t)
  (fill (credential-%secret credential) 0)
  (values))

(defmethod print-object ((credential credential) stream)
  (print-unreadable-object (credential stream)
    (format stream "CREDENTIAL ~S" (credential-kind credential))))

(defmethod describe-object ((credential credential) stream)
  "As PRINT-OBJECT: the default description would list the secret."
  (format stream "~&~S~%" credential))

(defun %secret-octets? (value)
  "True when VALUE is a vector of +CREDENTIAL-SECRET-OCTETS+ octets."
  (and (vectorp value)
       (= +credential-secret-octets+ (length value))
       (every (lambda (element) (typep element '(unsigned-byte 8))) value)))

(defun %copy-secret (octets)
  (make-array +credential-secret-octets+ :element-type '(unsigned-byte 8)
                                         :initial-contents (coerce octets 'list)))

(defun %require-kind (kind)
  "%REQUIRE-UNPRINTED, since an argument given in another's place may be a secret."
  (%require-unprinted kind '(member :session :api-token :setup-token)))

(defun make-credential (kind id secret)
  "The CREDENTIAL of KIND (:SESSION, :API-TOKEN or :SETUP-TOKEN) with the identifier ID, a
canonical UUIDv7 string, and SECRET, a vector of +CREDENTIAL-SECRET-OCTETS+ octets, which is
copied. A caller that issues one takes both from the service's clock and random source:
(MAKE-CREDENTIAL KIND (MAKE-UUIDV7 NOW (FUNCALL RANDOM-OCTETS 10)) (FUNCALL RANDOM-OCTETS 32)).
A TYPE-ERROR for SECRET does not hold it."
  (%require-kind kind)
  (%require-unprinted id '(satisfies konbini.lib.uuidv7:uuidv7?))
  (%require-unprinted secret '(satisfies %secret-octets?))
  (%make-credential kind (copy-seq id) (%copy-secret secret)))

(defun %credential-prefix (kind)
  "What the text of a credential of KIND starts with."
  (ecase kind
    (:session "konbini_session_")
    (:api-token "konbini_api_")
    (:setup-token "konbini_setup_")))

(defun credential-text (credential)
  "The text a client is given for CREDENTIAL, once, and sends back: a fresh string of ASCII
letters, digits, hyphens and underscores, so it needs no quoting in a cookie, a bearer header or
JSON. This is the raw secret: never log or store it."
  (%require-unprinted credential 'credential)
  (with-output-to-string (out)
    (write-string (%credential-prefix (credential-kind credential)) out)
    (write-string (credential-id credential) out)
    (write-char #\_ out)
    (write-string (konbini.lib.http.base64url:base64url-text (%credential-secret-of credential))
                  out)))

(defun %secret-of-text (text)
  "The secret that TEXT, +CREDENTIAL-SECRET-CHARACTERS+ characters, spells, or NIL."
  (handler-case (konbini.lib.http.base64url:base64url-octets text)
    (konbini.lib.http.base64url:base64url-invalid () nil)))

(defun parse-credential (kind text)
  "The CREDENTIAL of KIND that TEXT spells, or NIL. One credential has one text: every other
spelling is NIL, such as a credential of another kind, an uppercase identifier, padding, a last
character with unused bits set, or anything before or after.

TEXT is what a client sent, of any length and any characters. Its length is checked first, so a
long text costs nothing. A TEXT that is no string is a TYPE-ERROR that does not hold it; a text
never signals."
  (%require-kind kind)
  (%require-unprinted text 'string)
  (let* ((prefix (%credential-prefix kind))
         (id-start (length prefix))
         (id-end (+ id-start +credential-id-characters+))
         (secret-start (1+ id-end)))
    (when (and (= (length text) (+ secret-start +credential-secret-characters+))
               (string= prefix text :end2 id-start)
               (char= #\_ (char text id-end)))
      (let ((id (subseq text id-start id-end))
            (secret (%secret-of-text (subseq text secret-start))))
        (when (and secret (konbini.lib.uuidv7:uuidv7? id))
          (%make-credential kind id (%copy-secret secret)))))))
