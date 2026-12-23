;;;; The sidecar manifest of a backup (ADR 0005, "Verification, backup, and
;;;; recovery"): its value, its text and its place. Pure code; operator.lisp
;;;; reads and writes the file.

(in-package #:konbini.app)

(defconstant +manifest-format+ 1
  "The number of the manifest's format. A reader refuses any other.")

(defconstant +manifest-limit+ 65536
  "The most characters a manifest's text may hold.")

(defun %fingerprint? (object)
  "True when OBJECT is \"sha256:\" and 64 lowercase hexadecimal digits."
  (and (stringp object)
       (= 71 (length object))
       (string= "sha256:" object :end2 7)
       (every (lambda (character) (find character "0123456789abcdef")) (subseq object 7))))

(defun %strings? (object)
  "True when OBJECT is a proper list of strings."
  (and (alexandria:proper-list-p object) (every #'stringp object)))

(defstruct (backup-manifest (:constructor %make-backup-manifest) (:copier nil)
                            (:predicate backup-manifest?))
  "What a backup says of itself. See MAKE-BACKUP-MANIFEST."
  (service "" :type string :read-only t)
  (fingerprint "" :type string :read-only t)
  (revision "" :type string :read-only t)
  (sqlite-version "" :type string :read-only t)
  (history '() :type list :read-only t)
  (completed-at "" :type string :read-only t)
  (verified? t :type boolean :read-only t))

(defun make-backup-manifest (&key service fingerprint revision sqlite-version history
                               completed-at (verified? t))
  "The manifest of a backup:

- SERVICE: the name of the service whose database was copied;
- FINGERPRINT: \"sha256:\" and the SHA-256 of the backup file, 64 lowercase
  hexadecimal digits. The backup is the source's content at the snapshot
  (Phase 1 plan, work package 11b, owner decision): a digest of the live main
  file would miss what its WAL holds;
- REVISION: the version of the build that took the backup;
- SQLITE-VERSION: the version of the SQLite library that took it;
- HISTORY: the identifiers of the migrations the backup holds, in order;
- COMPLETED-AT: when it was finished, RFC 3339 in UTC;
- VERIFIED?: true, the default, when the copy verified against the registry
  of the build that took it. False only for the copy `restore` keeps of a
  database it could not judge; HISTORY is then empty.

SERVICE, REVISION, SQLITE-VERSION and COMPLETED-AT are non-empty strings and
HISTORY a list of strings, which is copied; anything else is a TYPE-ERROR."
  (check-type service non-empty-string)
  (check-type fingerprint (satisfies %fingerprint?))
  (check-type revision non-empty-string)
  (check-type sqlite-version non-empty-string)
  (check-type history (satisfies %strings?))
  (check-type completed-at non-empty-string)
  (%make-backup-manifest :service service :fingerprint fingerprint :revision revision
                         :sqlite-version sqlite-version :history (copy-list history)
                         :completed-at completed-at :verified? (and verified? t)))

(defun manifest-text (manifest)
  "The text of MANIFEST: one JSON object on one line, then a line feed, with
the members \"format\" (1), \"service\", \"fingerprint\", \"target_revision\",
\"sqlite_version\", \"migration_history\" (an array of strings),
\"completed_at\" and \"verified\" (true or false), in that order."
  (check-type manifest backup-manifest)
  (flet ((json (string) (com.inuoe.jzon:stringify string)))
    (format nil "{\"format\":~D,\"service\":~A,\"fingerprint\":~A,\"target_revision\":~A,~
                 \"sqlite_version\":~A,\"migration_history\":[~{~A~^,~}],~
                 \"completed_at\":~A,\"verified\":~:[false~;true~]}~%"
            +manifest-format+
            (json (backup-manifest-service manifest))
            (json (backup-manifest-fingerprint manifest))
            (json (backup-manifest-revision manifest))
            (json (backup-manifest-sqlite-version manifest))
            (mapcar #'json (backup-manifest-history manifest))
            (json (backup-manifest-completed-at manifest))
            (backup-manifest-verified? manifest))))

(defun %manifest-of (object)
  "The manifest that OBJECT, a parsed JSON value, describes, or NIL."
  (when (hash-table-p object)
    (flet ((member-of (name) (gethash name object)))
      (let ((history (member-of "migration_history"))
            (verified (multiple-value-bind (value present?) (member-of "verified")
                        (if present? value t))))
        (and (eql +manifest-format+ (member-of "format"))
             (typep verified 'boolean)
             (typep (member-of "service") 'non-empty-string)
             (%fingerprint? (member-of "fingerprint"))
             (typep (member-of "target_revision") 'non-empty-string)
             (typep (member-of "sqlite_version") 'non-empty-string)
             (vectorp history) (not (stringp history)) (every #'stringp history)
             (typep (member-of "completed_at") 'non-empty-string)
             (make-backup-manifest :service (member-of "service")
                                   :fingerprint (member-of "fingerprint")
                                   :revision (member-of "target_revision")
                                   :sqlite-version (member-of "sqlite_version")
                                   :history (coerce history 'list)
                                   :completed-at (member-of "completed_at")
                                   :verified? verified))))))

(defun parse-manifest (text)
  "The BACKUP-MANIFEST that TEXT, a string, is the text of, or NIL when it is
none: text that is not one JSON object, an object whose \"format\" is not 1,
a member that is missing or of the wrong type or form, or more than
+MANIFEST-LIMIT+ characters. Members this format does not name are passed
over, and a text without \"verified\" is of a verified backup. A TYPE-ERROR when TEXT is not a string."
  (check-type text string)
  ;; Jzon signals a TYPE-ERROR, not a JSON-ERROR, for the empty string, and
  ;; a floating-point trap for a number such as 1e999.
  (and (<= 1 (length text) +manifest-limit+)
       (%manifest-of (handler-case (com.inuoe.jzon:parse text)
                       (com.inuoe.jzon:json-error () nil)
                       (arithmetic-error () nil)))))

(defun manifest-path (backup-path)
  "The path of the manifest of the backup at BACKUP-PATH, an absolute native
namestring: the same path with \".manifest.json\" added."
  (check-type backup-path (and string (satisfies %absolute-path?)))
  (concatenate 'string backup-path ".manifest.json"))

(defun rfc-3339-utc (universal-time)
  "UNIVERSAL-TIME, a non-negative integer, as RFC 3339 in UTC with a Z:
\"2026-12-23T10:11:12Z\"."
  (check-type universal-time (integer 0))
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
            year month day hour minute second)))
