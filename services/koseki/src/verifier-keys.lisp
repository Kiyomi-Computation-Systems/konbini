(in-package #:konbini.service.koseki)

;;;; The verifier keys and the verifier of a credential, the only form of it that is stored (ADR
;;;; 0004; ADR 0012, "Verifier-key generations"; ADR 0015 on HMAC). Pure. What goes into the HMAC
;;;; stands in one function, %VERIFIER-OCTETS: stored verifiers outlive a
;;;; release, so it cannot change later. WORKING ASSUMPTION until the owner decides:
;;;;
;;;;   HMAC-SHA-256(key, field(label) field(id) field(secret))
;;;;
;;;; with each field preceded by its length in four octets, big-endian, as in a cursor; the label
;;;; "konbini.koseki.session", "konbini.koseki.api-token" or "konbini.koseki.setup-token"; the id
;;;; as its 36 ASCII characters; the secret as its 32 octets.

(defstruct (verifier-key (:constructor %make-verifier-key (%label %octets)) (:copier nil)
                         (:predicate nil))
  "One generation of a verifier key: its label, which is public, and its 32 octets. It prints
its label only."
  (%label "" :type string :read-only t)
  (%octets nil :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defmethod print-object ((key verifier-key) stream)
  (print-unreadable-object (key stream)
    (format stream "VERIFIER-KEY ~A" (verifier-key-%label key))))

(defmethod describe-object ((key verifier-key) stream)
  "As PRINT-OBJECT: the default description would list the octets."
  (format stream "~&~S~%" key))

(defstruct (verifier-keys (:constructor %make-verifier-keys
                              (%session %previous-session %token %previous-token))
                          (:copier nil) (:predicate nil))
  "The keys a process accepts: for sessions, and for API tokens and setup tokens together, the
current generation and, or NIL, the one before it. It prints its type only."
  (%session nil :type verifier-key :read-only t)
  (%previous-session nil :type (or null verifier-key) :read-only t)
  (%token nil :type verifier-key :read-only t)
  (%previous-token nil :type (or null verifier-key) :read-only t))

(defmethod print-object ((keys verifier-keys) stream)
  (print-unreadable-object (keys stream) (write-string "VERIFIER-KEYS" stream)))

(defun %label? (value)
  "True when VALUE is 1 to 32 lowercase ASCII letters, digits and hyphens."
  (and (stringp value)
       (<= 1 (length value) 32)
       (every (lambda (character)
                (or (char<= #\a character #\z)
                    (char<= #\0 character #\9)
                    (char= #\- character)))
              value)))

(defun make-verifier-key (label octets)
  "The VERIFIER-KEY of the generation LABEL, 1 to 32 lowercase letters, digits and hyphens, and
OCTETS, a vector of 32 octets, which is copied. A TYPE-ERROR for OCTETS does not hold them."
  (%require-unprinted label '(satisfies %label?))
  (%require-unprinted octets '(satisfies %secret-octets?))
  (%make-verifier-key (copy-seq label) (%copy-secret octets)))

(defun %require-distinct-labels (current previous current-name previous-name)
  (when (and previous (string= (verifier-key-%label current) (verifier-key-%label previous)))
    (error 'verifier-keys-invalid :reason :same-label
                                  :names (list current-name previous-name))))

(defun %require-distinct-keys (named-keys)
  "NAMED-KEYS is a list of (NAME . KEY) whose KEY may be NIL, at most four of them."
  (maplist (lambda (rest)
             (destructuring-bind ((name . key) . others) rest
               (dolist (other others)
                 (when (ironclad:constant-time-equal (verifier-key-%octets key)
                                                     (verifier-key-%octets (cdr other)))
                   (error 'verifier-keys-invalid :reason :same-key
                                                 :names (list name (car other)))))))
           (remove nil named-keys :key #'cdr)))

(defun make-verifier-keys (&key session previous-session token previous-token)
  "The VERIFIER-KEYS of four VERIFIER-KEYs, the two previous ones optional. Signals
VERIFIER-KEYS-INVALID: :SAME-LABEL when a purpose's previous generation has the label of its
current one, :SAME-KEY when two of the keys given have the same octets (compared in constant
time), whatever their purpose. A session's and a token's generation may share a label."
  (%require-unprinted session 'verifier-key)
  (%require-unprinted previous-session '(or null verifier-key))
  (%require-unprinted token 'verifier-key)
  (%require-unprinted previous-token '(or null verifier-key))
  (%require-distinct-labels session previous-session "session" "previous-session")
  (%require-distinct-labels token previous-token "token" "previous-token")
  (%require-distinct-keys (list (cons "session" session)
                                (cons "previous-session" previous-session)
                                (cons "token" token)
                                (cons "previous-token" previous-token)))
  (%make-verifier-keys session previous-session token previous-token))

(defun %accepted-keys (keys kind)
  "The keys accepted for a credential of KIND, the current one first."
  (ecase kind
    (:session (remove nil (list (verifier-keys-%session keys)
                                (verifier-keys-%previous-session keys))))
    ((:api-token :setup-token) (remove nil (list (verifier-keys-%token keys)
                                                 (verifier-keys-%previous-token keys))))))

(defun accepted-generations (keys kind)
  "The labels of the generations KEYS accepts for a credential of KIND, the current one first.
WP31 counts the artifacts that name any other."
  (%require-unprinted keys 'verifier-keys)
  (%require-kind kind)
  (mapcar #'verifier-key-%label (%accepted-keys keys kind)))

(defun %verifier-octets (key credential)
  "The stored form of CREDENTIAL under KEY: owner question 5.2, the whole of it. The HMAC object
is made and dropped here."
  (let ((mac (ironclad:make-mac :hmac (verifier-key-%octets key) :sha256))
        (label (ecase (credential-kind credential)
                 (:session "konbini.koseki.session")
                 (:api-token "konbini.koseki.api-token")
                 (:setup-token "konbini.koseki.setup-token"))))
    (dolist (field (list (sb-ext:string-to-octets label :external-format :ascii)
                         (sb-ext:string-to-octets (credential-id credential)
                                                  :external-format :ascii)
                         (%credential-secret-of credential)))
      (let ((size (make-array 4 :element-type '(unsigned-byte 8))))
        (dotimes (index 4)
          (setf (aref size index) (ldb (byte 8 (* 8 (- 3 index))) (length field))))
        (ironclad:update-mac mac size)
        (ironclad:update-mac mac field)))
    (ironclad:produce-mac mac)))

(defun make-verifier (keys credential)
  "Two values to store for a new CREDENTIAL: its verifier, 32 octets, and the label of the
generation that made it, the current one of its kind's key. A setup token uses the token key
with a label of its own inside the HMAC, so the verifiers of a setup token and of an API token
differ also when identifier, secret and key are the same (ADR 0014)."
  (%require-unprinted keys 'verifier-keys)
  (%require-unprinted credential 'credential)
  (let ((key (first (%accepted-keys keys (credential-kind credential)))))
    (values (%verifier-octets key credential) (verifier-key-%label key))))

(defun verifier-matches? (keys credential generation verifier)
  "True when VERIFIER, the octets stored for CREDENTIAL's identifier, is the verifier of
CREDENTIAL under the key that GENERATION, the label stored beside it, names.

- The named key is used directly; no other is tried. A GENERATION that is not accepted is
  false.
- The comparison is IRONCLAD:CONSTANT-TIME-EQUAL.
- For an identifier that has no row the caller passes NIL for both, and the answer is NIL after
  one HMAC like any other, so the time does not tell a missing credential from a wrong one
  (ADR 0012). The same holds for a GENERATION that is not accepted.
- An HMAC object is made for each call and never kept: Ironclad's are not thread safe."
  (%require-unprinted keys 'verifier-keys)
  (%require-unprinted credential 'credential)
  (%require-unprinted verifier '(or null (simple-array (unsigned-byte 8) (*))))
  (let* ((accepted (%accepted-keys keys (credential-kind credential)))
         (named (and (stringp generation)
                     (find generation accepted :key #'verifier-key-%label :test #'string=)))
         ;; with no key named or no row, the current key does the same work
         (computed (%verifier-octets (or named (first accepted)) credential))
         (equal? (ironclad:constant-time-equal computed (or verifier computed))))
    (and named verifier equal? t)))
