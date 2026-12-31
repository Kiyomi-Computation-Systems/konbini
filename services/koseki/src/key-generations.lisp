(in-package #:konbini.service.koseki)

;;;; Which generations of a verifier key are accepted, and who still needs one that is not (KEY-01 to
;;;; KEY-04; ADR 0012, "Verifier-key generations"; ADR 0004). Pure.

(defstruct (generation-use (:constructor make-generation-use
                               (purpose generation &key (sessions 0) (api-tokens 0)
                                                     (setup-tokens 0)))
                           (:copier nil) (:predicate nil))
  "How many live artifacts depend on the GENERATION, a stored label, of the key of PURPOSE, :SESSION
or :TOKEN. It prints its purpose and its counts: the label comes from a row, which may be damaged."
  (purpose nil :type (member :session :token) :read-only t)
  (generation "" :type string :read-only t)
  (sessions 0 :type (integer 0) :read-only t)
  (api-tokens 0 :type (integer 0) :read-only t)
  (setup-tokens 0 :type (integer 0) :read-only t))

(defmethod print-object ((use generation-use) stream)
  (print-unreadable-object (use stream)
    (format stream "GENERATION-USE ~(~A~) sessions ~D api-tokens ~D setup-tokens ~D"
            (generation-use-purpose use) (generation-use-sessions use)
            (generation-use-api-tokens use) (generation-use-setup-tokens use))))

(defmethod describe-object ((use generation-use) stream)
  "As PRINT-OBJECT: the default description would show the label."
  (format stream "~&~S~%" use))

(defun lost-generations (uses keys)
  "Those of USES, a list of GENERATION-USE each with a count above zero, whose generation KEYS, a
VERIFIER-KEYS, does not accept for its purpose, in the order of USES. Empty: every live artifact can
still be verified. This is the one judgement of KEY-02, KEY-03 and KEY-04 that needs the database: a
second rotation, a retirement and a mistyped label all lose a generation, and all are allowed when
nothing depends on it."
  (%require-unprinted uses 'list)
  (%require-unprinted keys 'verifier-keys)
  (remove-if (lambda (use)
               (member (generation-use-generation use)
                       (accepted-generations keys (ecase (generation-use-purpose use)
                                                    (:session :session)
                                                    ;; a setup token uses the same key
                                                    (:token :api-token)))
                       :test #'string=))
             uses))

(defun %purpose-text (purpose)
  "The word of PURPOSE, :SESSION or :TOKEN, in a row of verifier_key_generations and in the log."
  (ecase purpose
    (:session "session")
    (:token "token")))

(defun generation-digest (key purpose)
  "32 octets: HMAC-SHA-256 under the octets of KEY, a VERIFIER-KEY, over the text
konbini.koseki.key-digest, the word of PURPOSE (session or token) and KEY's label, each after its
length, as %VERIFIER-OCTETS frames its parts. It says whether two starts gave one label the same key,
and nothing of the key.

It is stored (the owner's answer 8A, \"one stored one-way digest per label\"). It is HMAC-SHA-256
under the key over public text: the fixed label, the purpose and the generation's label. So it lets
someone who reads the database confirm a GUESS of the key. That is infeasible for a random 256-bit
key (ADR 0004) and feasible for a weak hand-typed one. A stored verifier does not allow it, since it
also covers the credential's own 256-bit secret. The first field is a text that begins no verifier, so a digest is never the verifier of a
credential. The purpose and the label are covered too: the digests of two rows do not tell that one
key is behind both."
  (%require-unprinted key 'verifier-key)
  (%require-unprinted purpose '(member :session :token))
  (let ((mac (ironclad:make-mac :hmac (verifier-key-%octets key) :sha256)))
    (dolist (text (list "konbini.koseki.key-digest" (%purpose-text purpose)
                        (verifier-key-%label key)))
      (let ((field (sb-ext:string-to-octets text :external-format :ascii))
            (size (make-array 4 :element-type '(unsigned-byte 8))))
        (dotimes (index 4)
          (setf (aref size index) (ldb (byte 8 (* 8 (- 3 index))) (length field))))
        (ironclad:update-mac mac size)
        (ironclad:update-mac mac field)))
    (ironclad:produce-mac mac)))

(defun accepted-generation-rows (keys)
  "A list of (PURPOSE-TEXT LABEL DIGEST), one for each configured generation of KEYS, a VERIFIER-KEYS,
so two to four: session before token, current before previous."
  (%require-unprinted keys 'verifier-keys)
  (flet ((rows (purpose kind)
           (mapcar (lambda (key)
                     (list (%purpose-text purpose) (verifier-key-%label key)
                           (generation-digest key purpose)))
                   (%accepted-keys keys kind))))
    (append (rows :session :session) (rows :token :api-token))))

(defun %same-generation? (row other)
  "True when ROW and OTHER name one generation of one purpose, whatever their digests."
  (and (string= (first row) (first other))
       (string= (second row) (second other))))

(defun %same-key? (row other)
  "True when ROW and OTHER name one generation and have one digest: a row that need not be written."
  (and (%same-generation? row other)
       (equalp (third row) (third other))))

(defun %judge-purpose (purpose accepted stored)
  "The entry of JUDGE-GENERATIONS for PURPOSE, from its rows ACCEPTED and STORED, or NIL."
  (flet ((labels-without (rows others)
           (mapcar #'second
                   (remove-if (lambda (row) (member row others :test #'%same-generation?)) rows))))
    (let ((added (labels-without accepted stored))
          (removed (labels-without stored accepted))
          (replaced (mapcar #'second
                            (remove-if-not
                             (lambda (row)
                               (let ((held (find row stored :test #'%same-generation?)))
                                 (and held (not (%same-key? row held)))))
                             accepted))))
      (when (or added removed replaced)
        (list purpose :first? (null stored) :added added :removed removed :replaced replaced)))))

(defun judge-generations (accepted stored)
  "A list of (PURPOSE &key FIRST? ADDED REMOVED REPLACED): what changed for each purpose, at most one
entry for each and none for one that did not. ACCEPTED and STORED are rows as
ACCEPTED-GENERATION-ROWS gives them, and PURPOSE is the text of a row.

- ADDED and REMOVED are the labels in one of the two only.
- REPLACED are the labels in both whose digests differ (the owner's answer 8A).
- FIRST? is true when STORED has no row of the purpose: KEY-01.

Swapping the current and the previous generation changes nothing here."
  (%require-unprinted accepted 'list)
  (%require-unprinted stored 'list)
  (flet ((rows-of (purpose rows)
           (remove purpose rows :key #'first :test-not #'string=)))
    (remove nil (mapcar (lambda (purpose)
                          (%judge-purpose purpose (rows-of purpose accepted)
                                          (rows-of purpose stored)))
                        '("session" "token")))))
