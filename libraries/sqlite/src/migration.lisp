(in-package #:konbini.lib.sqlite)

;;;; Migrations as data, the registry, and the judgement of a database's
;;;; history (ADR 0005, "Migration registry and boot lock"). All pure.

(defun ascii-digit? (character)
  "True when CHARACTER is one of 0 to 9."
  (char<= #\0 character #\9))

(defun migration-id-character? (character)
  "True when CHARACTER is an ASCII lower-case letter, an ASCII digit or a hyphen."
  (or (char<= #\a character #\z) (ascii-digit? character) (char= character #\-)))

(defun migration-id? (object)
  "True when OBJECT is a string of four ASCII digits, a hyphen, and one or
more characters each an ASCII lower-case letter, an ASCII digit or a hyphen:
0001-create-notes."
  (and (stringp object)
       (> (length object) 5)
       (every #'ascii-digit? (subseq object 0 4))
       (char= (char object 4) #\-)
       (every #'migration-id-character? (subseq object 5))))

(defun octets (string)
  "STRING in UTF-8 as a vector of octets."
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun concatenate-octets (parts)
  "The octet vectors PARTS, a list, joined into a fresh vector."
  (let ((result (make-array (reduce #'+ parts :key #'length)
                            :element-type '(unsigned-byte 8))))
    (reduce (lambda (start part) (replace result part :start1 start) (+ start (length part)))
            parts :initial-value 0)
    result))

(defun migration-payload (id statements)
  "The canonical payload of a migration as a fresh vector of octets: ID in
UTF-8 and a line feed, then for each of STATEMENTS, a list of strings, the
decimal number of its UTF-8 octets, a colon, those octets and a line feed.
(\"0001-a\" (\"SELECT 1\")) gives the octets of \"0001-a\\n8:SELECT 1\\n\"."
  (check-type id string)
  (check-type statements list)
  (concatenate-octets
   (cons (octets (format nil "~A~%" id))
         (mapcar (lambda (statement)
                   (check-type statement string)
                   (let ((body (octets statement)))
                     (concatenate-octets
                      (list (octets (format nil "~D:" (length body))) body (octets (string #\Newline))))))
                 statements))))

(defun compute-migration-digest (id statements)
  "The SHA-256 digest of MIGRATION-PAYLOAD as 64 lower-case hexadecimal
characters."
  (with-output-to-string (out)
    (map nil (lambda (octet) (format out "~(~2,'0X~)" octet))
         (ironclad:digest-sequence :sha256 (migration-payload id statements)))))

(defstruct (migration (:copier nil) (:constructor %make-migration) (:predicate nil))
  "One migration: its ID, its STATEMENTS (a list of strings, each one SQL
statement) and its declared DIGEST. Immutable; it shares no string with
its maker."
  (id "" :read-only t :type string)
  (statements '() :read-only t :type list)
  (digest "" :read-only t :type string))

(defun statement-whitespace? (character)
  "True when CHARACTER is a space, a tab, a line feed or another of that kind."
  (member character '(#\Space #\Tab #\Newline #\Return #\Page #\Vt)))

(defun blank-statement? (object)
  "True when OBJECT is not a string, holds only whitespace, or holds a NUL
character: SQLite reads the text of a statement only up to a NUL, so such a
statement is not the one that was written."
  (or (not (stringp object))
      (find (code-char 0) object)
      (every #'statement-whitespace? object)))

(defun digest-syntax? (object)
  "True when OBJECT is 64 lower-case hexadecimal characters."
  (and (stringp object)
       (= (length object) 64)
       (every (lambda (character) (or (ascii-digit? character) (char<= #\a character #\f)))
              object)))

(defun invalid-migration! (reason id)
  "Signal MIGRATION-REGISTRY-INVALID with REASON and ID."
  (error 'migration-registry-invalid :reason reason :id id))

(defun copy-string (string)
  "A fresh simple string with the characters of STRING."
  (coerce (copy-seq string) 'simple-string))

(defmethod print-object ((migration migration) stream)
  "Print the id and nothing else: the statements are SQL."
  (print-unreadable-object (migration stream :type t)
    (write-string (migration-id migration) stream)))

(defun make-migration (id statements digest)
  "The migration ID with STATEMENTS and the declared DIGEST, which the
source states as a literal. Signal MIGRATION-REGISTRY-INVALID with the id
and, in this order of checks, :ID-SYNTAX; :NO-STATEMENT for an empty list;
:EMPTY-STATEMENT for a statement that is not a string, holds only
whitespace, or holds a NUL character; :DIGEST-SYNTAX unless DIGEST is 64 lower-case hexadecimal
characters; :DIGEST-MISMATCH when DIGEST is not COMPUTE-MIGRATION-DIGEST
of ID and STATEMENTS."
  (check-type statements list)
  (unless (migration-id? id) (invalid-migration! :id-syntax id))
  (when (endp statements) (invalid-migration! :no-statement id))
  (when (some #'blank-statement? statements) (invalid-migration! :empty-statement id))
  (unless (digest-syntax? digest) (invalid-migration! :digest-syntax id))
  (unless (string= digest (compute-migration-digest id statements))
    (invalid-migration! :digest-mismatch id))
  (%make-migration :id (copy-string id)
                   :statements (mapcar #'copy-string statements)
                   :digest (copy-string digest)))

(defstruct (registry (:copier nil) (:constructor %make-registry) (:predicate nil))
  "A service's migrations in order. Immutable."
  (service "" :read-only t :type string)
  (migrations '() :read-only t :type list))

(defmethod print-object ((registry registry) stream)
  "Print the service and the number of migrations, nothing else."
  (print-unreadable-object (registry stream :type t)
    (format stream "~A, ~D migration~:P" (registry-service registry)
            (length (registry-migrations registry)))))

(defun migration-number (migration)
  "The four-digit number of MIGRATION's identifier."
  (parse-integer (migration-id migration) :end 4))

(defun empty-string? (string)
  "True when STRING has no character."
  (zerop (length string)))

(defun make-registry (service migrations)
  "The registry of SERVICE, a non-empty string, holding MIGRATIONS, a list of
MIGRATIONs that may be empty. The four-digit numbers of the identifiers
must strictly increase down the list, so no number repeats; otherwise
signal MIGRATION-REGISTRY-INVALID :NOT-INCREASING with the first
identifier that is out of place."
  (check-type service (and string (not (satisfies empty-string?))))
  (check-type migrations list)
  (nlet check ((rest migrations) (previous -1))
    (unless (endp rest)
      (let ((migration (first rest)))
        (check-type migration migration)
        (let ((number (migration-number migration)))
          (unless (> number previous)
            (invalid-migration! :not-increasing (migration-id migration)))
          (check (rest rest) number)))))
  (%make-registry :service (copy-string service) :migrations (copy-list migrations)))

(defun history-mismatch! (reason id)
  "Signal MIGRATION-HISTORY-MISMATCH with REASON and ID."
  (error 'migration-history-mismatch :reason reason :id id))

(defun malformed-entry? (entry)
  "True unless ENTRY is a cons of two strings."
  (not (and (consp entry) (stringp (car entry)) (stringp (cdr entry)))))

(defun first-duplicate (ids)
  "The first of IDS, a list of strings, that an earlier one equals, or NIL."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (id ids nil)
      (when (gethash id seen) (return id))
      (setf (gethash id seen) t))))

(defun first-out-of-order (ids positions)
  "The first of IDS, a list, whose position in the registry (POSITIONS maps
an identifier to it) is greater than that of some later one, or NIL."
  (let* ((numbers (mapcar (lambda (id) (gethash id positions)) ids))
         ;; LATER-MINIMUM[i] is the least number after position i.
         (later-minimum
           (cdr (reduce (lambda (state number)
                          (cons (min number (car state)) (cons (car state) (cdr state))))
                        (reverse numbers)
                        :initial-value (cons most-positive-fixnum '())))))
    (some (lambda (id number later) (and (> number later) id)) ids numbers later-minimum)))

(defun judge-history (registry applied &key (history-table? t) (other-tables? nil))
  "Judge a database's recorded history against REGISTRY. APPLIED is the
list of (id . checksum) pairs in the history table, in the order they were
inserted. HISTORY-TABLE? says whether the table exists; OTHER-TABLES? says
whether the database holds any other schema object (a table, a view, an
index or a trigger; not the history table, its automatic index or SQLite's
own sqlite_ objects). The keyword keeps its name.

Return two values, a state and the list of pending MIGRATIONs:
- :FRESH and the whole registry when there is no history table and no
  other schema object;
- :CURRENT and () when APPLIED is the whole registry;
- :PENDING and the rest when APPLIED is a proper prefix of it. A history
  table with no row is :PENDING, or :CURRENT for an empty registry.

Signal MIGRATION-HISTORY-MISMATCH, with the reason and the identifier, for
the first of these that holds, reading APPLIED in order:
- :NO-HISTORY (id NIL): no history table but other schema objects, or a
  history table with no row and other schema objects (the runner never
  makes that state: the objects came from elsewhere);
- :DUPLICATE: an identifier appears twice in APPLIED;
- :UNKNOWN-ID: an applied identifier is not in the registry;
- :OUT-OF-ORDER: an applied identifier is in the registry but stands
  before one that the registry puts earlier;
- :GAP: an applied identifier is in the registry but one before it there
  was not applied; the identifier reported is the missing one;
- :CHECKSUM: the recorded checksum is not the registry's digest.
An identifier or checksum that is not a string is :MALFORMED."
  (check-type registry registry)
  (check-type applied list)
  (let ((migrations (registry-migrations registry)))
    (cond
      ((and (not history-table?) other-tables?) (history-mismatch! :no-history nil))
      ((not history-table?) (values :fresh migrations))
      ((and (endp applied) other-tables?) (history-mismatch! :no-history nil))
      (t
       (let ((bad (member-if #'malformed-entry? applied)))
         (when bad
           (let ((entry (first bad)))
             (history-mismatch! :malformed (and (consp entry) (stringp (car entry)) (car entry))))))
       (let* ((ids (mapcar #'car applied))
              (positions (make-hash-table :test 'equal))
              (vector (coerce migrations 'simple-vector)))
         (dotimes (index (length vector))
           (setf (gethash (migration-id (svref vector index)) positions) index))
         (let ((duplicate (first-duplicate ids)))
           (when duplicate (history-mismatch! :duplicate duplicate)))
         (let ((unknown (find-if-not (lambda (id) (gethash id positions)) ids)))
           (when unknown (history-mismatch! :unknown-id unknown)))
         (let ((early (first-out-of-order ids positions)))
           (when early (history-mismatch! :out-of-order early)))
         ;; Distinct, known and increasing: a gap is a position that is not its index.
         (let ((gap (some (lambda (id index)
                            (and (/= (gethash id positions) index)
                                 (migration-id (svref vector index))))
                          ids (alexandria:iota (length ids)))))
           (when gap (history-mismatch! :gap gap)))
         (let ((wrong (some (lambda (entry migration)
                              (and (not (string= (cdr entry) (migration-digest migration)))
                                   (car entry)))
                            applied migrations)))
           (when wrong (history-mismatch! :checksum wrong)))
         (let ((rest (nthcdr (length applied) migrations)))
           (values (if (endp rest) :current :pending) rest)))))))
