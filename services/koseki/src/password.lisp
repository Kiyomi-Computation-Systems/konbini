(in-package #:konbini.service.koseki)

;;;; The password policy (ADR 0004; ADR 0014, "Password length"). Pure.
;;;;
;;;; The one place that says how two passwords are compared with the blocklist is %BLOCKED-FORM:
;;;; NFC, then case folding, then NFC (the Phase 3 plan, decision 19: a working assumption
;;;; until the owner decides).

(defconstant +password-minimum-length+ 15
  "The fewest code points of a password after NFC (ADR 0014).")

(defconstant +password-maximum-length+ 256
  "The most code points of a password after NFC (ADR 0014).")

(defstruct (password (:constructor %make-password (%text %octets %length)) (:copier nil)
                     (:predicate nil))
  "A candidate password. %TEXT is its NFC form, or NIL when it was too long to be
normalized; %OCTETS the UTF-8 of that form, what Argon2 is given; %LENGTH its code points. It
prints nothing of itself, and has no exported reader. WIPED? changes once, in WIPE-PASSWORD!."
  (%text nil :type (or null string) :read-only t)
  (%octets nil :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (%length 0 :type (integer 0) :read-only t)
  (%wiped? nil :type boolean))

(defun %require-unwiped (password)
  "WIPED-SECRET-USED when PASSWORD, a PASSWORD, has been wiped."
  (when (password-%wiped? password)
    (error 'wiped-secret-used)))

(defun wipe-password! (password)
  "Write zeros over the octets of PASSWORD, what Argon2 is given. Every later use of PASSWORD
is WIPED-SECRET-USED. Calling it again does nothing. The strings it was made from and its NFC
text are Lisp strings, which this does not reach. Call it once no other thread uses PASSWORD.
No value."
  (%require-unprinted password 'password)
  (setf (password-%wiped? password) t)
  (fill (password-%octets password) 0)
  (values))

(defmethod print-object ((password password) stream)
  (print-unreadable-object (password stream) (write-string "PASSWORD" stream)))

(defmethod describe-object ((password password) stream)
  "As PRINT-OBJECT: the default description would show the text."
  (format stream "~&~S~%" password))

(defun %surrogate? (character)
  (<= #xD800 (char-code character) #xDFFF))

(defun %utf-8 (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun %blocked-form (text)
  "The form in which a password and a blocklist line are compared (the plan's question 5.4):
NFC, case folding, NFC again. Another answer changes this function alone."
  (sb-unicode:normalize-string
   (sb-unicode:casefold (sb-unicode:normalize-string text :nfc))
   :nfc))

(defun make-password (text)
  "The PASSWORD of TEXT, a string as a client sent it, whatever its length: the policy is
PASSWORD-PROBLEM's, since a sign-in runs its verification before it judges the policy (PWD-05,
\"every one of these guards is reached only after one Argon2id verification\").

- The octets are the UTF-8 of the NFC form (SB-UNICODE:NORMALIZE-STRING, :NFC), so that one
  password typed in two forms is one password. Nothing is trimmed, folded or replaced.
- A TEXT of more than 4 times +PASSWORD-MAXIMUM-LENGTH+ characters is over the maximum in any
  form (no code point of an NFC text stands for more than four). It is not normalized: its
  %TEXT is NIL, its octets are those of its first 1024 characters and its length is its own.
  Such a password is :TOO-LONG and VERIFY-PASSWORD never says that it matches.
- Anything but a string is a TYPE-ERROR that does not hold the argument (a datum of
  :REDACTED), and so is a string with a surrogate, which UTF-8 cannot encode."
  (%require-unprinted text 'string)
  (when (find-if #'%surrogate? text)
    (error 'type-error :datum :redacted :expected-type 'string))
  (let ((length (length text)))
    (if (> length (* 4 +password-maximum-length+))
        (%make-password nil (%utf-8 (subseq text 0 (* 4 +password-maximum-length+))) length)
        (let ((normal (sb-unicode:normalize-string text :nfc)))
          (%make-password normal (%utf-8 normal) (length normal))))))

(defstruct (blocklist (:constructor %make-blocklist (%forms)) (:copier nil) (:predicate nil))
  "The passwords nobody may choose. %FORMS is a hash table whose keys are blocked forms.
Never changed after it is made, so threads may share it. It prints its count only."
  (%forms nil :type hash-table :read-only t))

(defmethod print-object ((blocklist blocklist) stream)
  (print-unreadable-object (blocklist stream) (write-string "BLOCKLIST" stream)))

(defun make-blocklist (text)
  "The BLOCKLIST of TEXT, the content of the file koseki.password-blocklist-ref names: one
password on a line, lines ended by a line feed.

- A line is taken whole. One carriage return at its end is dropped, and one U+FEFF at the
  start of TEXT; nothing else is trimmed, and there is no comment syntax. An empty line says
  nothing.
- A line is kept in its blocked form: NFC, case folded (SB-UNICODE:CASEFOLD), NFC again,
  since folding can leave a text that is not NFC (26 code points do).
- A line whose blocked form has fewer than +PASSWORD-MINIMUM-LENGTH+ code points is dropped:
  the length already refuses it. Most published lists are nearly all such lines.
- The forms are kept as base strings where they can be, in one EQUAL table. TEXT may have 16
  MiB; it is walked once and no copy of it is made (a million lines of 16 characters took 1.8
  s and left the whole process at 181 MB, measured on 2026-12-30).

TEXT that is no string is a TYPE-ERROR that does not hold it. No condition holds a line."
  (%require-unprinted text 'string)
  (let ((forms (make-hash-table :test 'equal))
        (end-of-text (length text)))
    (serapeum:nlet next ((start (if (and (plusp end-of-text) (char= (char text 0) (code-char #xFEFF)))
                           1
                           0)))
      (when (< start end-of-text)
        (let* ((newline (position #\Newline text :start start))
               (end (or newline end-of-text))
               (stop (if (and (> end start) (char= (char text (1- end)) #\Return)) (1- end) end))
               (form (%blocked-form (subseq text start stop))))
          (when (>= (length form) +password-minimum-length+)
            (setf (gethash (if (every (lambda (character) (typep character 'base-char)) form)
                               (coerce form 'simple-base-string)
                               form)
                           forms)
                  t))
          (next (1+ end)))))
    (%make-blocklist forms)))

(defun blocklist-count (blocklist)
  "How many forms BLOCKLIST holds, for the log event of a start."
  (%require-unprinted blocklist 'blocklist)
  (hash-table-count (blocklist-%forms blocklist)))

(defun password-problem (password blocklist)
  "What the policy has against PASSWORD, or NIL. The first of:

  :TOO-SHORT  fewer than +PASSWORD-MINIMUM-LENGTH+ code points after NFC
  :TOO-LONG   more than +PASSWORD-MAXIMUM-LENGTH+
  :BLOCKED    its blocked form is one of BLOCKLIST's: the whole password, never a part

There is no other rule: no composition rule, no comparison with the login name."
  ;; not CHECK-TYPE: the text of a password given in its place would be printed
  (%require-unprinted password 'password)
  (%require-unprinted blocklist 'blocklist)
  (%require-unwiped password)
  (let ((length (password-%length password))
        (text (password-%text password)))
    (cond ((< length +password-minimum-length+) :too-short)
          ((> length +password-maximum-length+) :too-long)
          ((gethash (%blocked-form text) (blocklist-%forms blocklist)) :blocked))))
