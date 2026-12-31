(in-package #:konbini.service.koseki)

;;;; The verifier-key generations against the database: what a preflight asks and what a start writes
;;;; (KEY-01 to KEY-04; decision 21 of the Phase 3 plan; the owner's answers 7C and 8A). Shell. An
;;;; operator command calls none of it (ADR 0004).

(defun %joined-names (names)
  "NAMES, texts, joined by commas, as one field of an event holds them."
  (format nil "~{~A~^,~}" names))

(defun %shown-label (label)
  "LABEL, as a row holds it, for the log: \"invalid\" unless it is a %LABEL?. A damaged row may hold
anything."
  (if (%label? label) label "invalid"))

(defun %token-uses (api-tokens setup-tokens)
  "The GENERATION-USEs of the token key, by label, from two lists of rows (LABEL COUNT)."
  (flet ((count-of (label rows)
           (or (second (assoc label rows :test #'string=)) 0)))
    (mapcar (lambda (label)
              (make-generation-use :token label :api-tokens (count-of label api-tokens)
                                                :setup-tokens (count-of label setup-tokens)))
            (sort (remove-duplicates (mapcar #'first (append api-tokens setup-tokens))
                                     :test #'string=)
                  #'string<))))

(defun count-dependent-artifacts (connection &key now absolute-ms idle-ms)
  "A list of GENERATION-USE: who depends on which generation at NOW, by purpose, :SESSION before
:TOKEN, and then label (the state model: \"An artifact depends on the generation named in its row\").

- :SESSION counts the sessions that are not revoked and are SESSION-EFFECTIVE? at the lifetimes
  ABSOLUTE-MS and IDLE-MS.
- :TOKEN counts the API tokens that are not revoked and not expired, and the setup tokens that are
  not consumed, revoked or expired. An API token without an expiry never stops depending.

A generation on which nothing depends has no entry. Three statements, each with GROUP BY. It writes
nothing; the caller's read transaction makes it one snapshot."
  (%require-unprinted connection 'connection)
  (dolist (time (list now absolute-ms idle-ms))
    (%require-unprinted time 'integer))
  (append
   ;; the comparisons of SESSION-EFFECTIVE?
   (mapcar (lambda (row) (make-generation-use :session (first row) :sessions (second row)))
           (query-rows connection
                       "SELECT generation, count(*) FROM sessions WHERE revoked_at_ms IS NULL AND ? < issued_at_ms + ? AND ? < last_used_at_ms + ? GROUP BY generation ORDER BY generation"
                       now absolute-ms now idle-ms))
   (%token-uses
    ;; those of API-TOKEN-LIVE?
    (query-rows connection
                "SELECT generation, count(*) FROM api_tokens WHERE revoked_at_ms IS NULL AND (expires_at_ms IS NULL OR ? < expires_at_ms) GROUP BY generation"
                now)
    ;; and those of FIND-REDEMPTION-CANDIDATE
    (query-rows connection
                "SELECT generation, count(*) FROM password_setup_tokens WHERE consumed_at_ms IS NULL AND revoked_at_ms IS NULL AND ? < expires_at_ms GROUP BY generation"
                now))))

;;; The preflight

(defun %refusal-word (reason)
  "The word of REASON, a VERIFIER-KEYS-INVALID-REASON, in the log."
  (ecase reason
    (:incomplete-previous "incomplete_previous")
    (:same-label "same_label")
    (:same-key "same_key")))

(defun %preflight-verifier-keys! (service)
  "The CONFIGURED-VERIFIER-KEYS of SERVICE. When they are refused, first one event at :ERROR,
\"verifier_keys_refused\", because the application reports a failed preflight without its condition
\(ADR 0004: \"names the configuration keys\"):

- reason: \"incomplete_previous\", \"same_label\" or \"same_key\";
- keys: VERIFIER-KEYS-INVALID-NAMES joined by a comma.

Then the VERIFIER-KEYS-INVALID goes on. The event holds no reference and no label."
  (handler-bind ((verifier-keys-invalid
                   (lambda (condition)
                     (log-service-event!
                      service :error "verifier_keys_refused"
                      "reason" (%refusal-word (verifier-keys-invalid-reason condition))
                      "keys" (%joined-names (verifier-keys-invalid-names condition))))))
    (configured-verifier-keys (%name service) (%configuration service))))

(defun %generation-keys (service purpose)
  "The configuration keys of SERVICE that could accept a generation of PURPOSE, a keyword, again: the
current label's and the two of the previous generation."
  (mapcar (lambda (end) (%full-key (%name service) (%purpose-text purpose) end))
          '("key-label" "previous-key-ref" "previous-key-label")))

(defun %refuse-lost-generations! (service lost)
  "Log one event for each of LOST, GENERATION-USEs, and signal VERIFIER-GENERATION-IN-USE."
  (dolist (use lost)
    (let ((purpose (generation-use-purpose use)))
      (log-service-event! service :error "verifier_generation_in_use"
                          "purpose" (%purpose-text purpose)
                          "generation" (%shown-label (generation-use-generation use))
                          "sessions" (generation-use-sessions use)
                          "api_tokens" (generation-use-api-tokens use)
                          "setup_tokens" (generation-use-setup-tokens use)
                          "keys" (%joined-names (%generation-keys service purpose)))))
  (error 'verifier-generation-in-use
         :uses lost
         :names (alexandria:mappend (lambda (purpose) (%generation-keys service purpose))
                                    (remove-duplicates (mapcar #'generation-use-purpose lost)))))

(defun %require-no-lost-generation! (service connection keys)
  "Return no value when every live artifact of SERVICE's database can still be verified by KEYS. In
one read transaction on CONNECTION: COUNT-DEPENDENT-ARTIFACTS at SERVICE-NOW and the
SESSION-LIFETIMES, then LOST-GENERATIONS. It writes nothing to the database.

With a lost generation, one event at :ERROR for each, \"verifier_generation_in_use\": purpose
\(\"session\" or \"token\"), generation, sessions, api_tokens, setup_tokens, and keys, the names of the
current label's configuration key and of the previous pair's, joined by a comma. A stored label that
is not %LABEL? (a damaged row) is written as \"invalid\", never as it stands. Then
VERIFIER-GENERATION-IN-USE with the lost uses and those names."
  (let ((lost (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
                (with-read-transaction (connection)
                  (lost-generations (count-dependent-artifacts connection
                                                               :now (service-now service)
                                                               :absolute-ms absolute-ms
                                                               :idle-ms idle-ms)
                                    keys)))))
    (when lost (%refuse-lost-generations! service lost)))
  (values))

;;; The start

(defun %stored-generation-rows (connection)
  "The rows of verifier_key_generations, as ACCEPTED-GENERATION-ROWS gives such rows."
  (query-rows connection
              "SELECT purpose, generation, digest FROM verifier_key_generations ORDER BY purpose, generation"))

(defun %replace-generation-rows! (connection accepted stored now)
  "Turn the table from STORED into ACCEPTED, both lists of rows, inside the caller's write
transaction. A row that is in both is not touched."
  (dolist (row (set-difference stored accepted :test #'%same-key?))
    (execute! connection
              "DELETE FROM verifier_key_generations WHERE purpose = ? AND generation = ?"
              (first row) (second row)))
  (dolist (row (set-difference accepted stored :test #'%same-key?))
    (execute! connection
              "INSERT INTO verifier_key_generations (purpose, generation, digest, accepted_at_ms) VALUES (?, ?, ?, ?)"
              (first row) (second row) (third row) now)))

(defun %store-generations! (service connection accepted)
  "The write transaction of RECORD-ACCEPTED-GENERATIONS!, which reads again. What changed."
  (with-write-transaction (connection)
    (let* ((stored (%stored-generation-rows connection))
           (changes (judge-generations accepted stored))
           (now (service-now service)))
      (%replace-generation-rows! connection accepted stored now)
      (dolist (change changes)
        (unless (getf (rest change) :first?)
          (append-audit-event! connection :id (service-identifier service now)
                                          :kind :verifier-key-changed :now now)))
      changes)))

(defun %log-generation-change! (service purpose &key first? added removed replaced)
  "The events of one entry of JUDGE-GENERATIONS."
  (declare (ignore first?))
  (log-service-event! service :info "verifier_generations_changed"
                      "purpose" purpose
                      "added" (%joined-names added)
                      ;; these come from rows
                      "removed" (%joined-names (mapcar #'%shown-label removed)))
  (dolist (label replaced)
    (log-service-event! service :warn "verifier_key_replaced"
                        "purpose" purpose "generation" label)))

(defun record-accepted-generations! (service keys)
  "Make the table verifier_key_generations equal to what KEYS accepts, after SERVICE's pool is open.
No value. It reads first and opens no write transaction when nothing changed, which is every ordinary
restart. Otherwise, in one write transaction that reads again: delete, insert and replace rows, and
append one :VERIFIER-KEY-CHANGED for each purpose that changed and is not FIRST?, with no subject,
resource, actor or request (the owner's answer 7C). After the commit, for each purpose that changed:

- :INFO \"verifier_generations_changed\", with purpose, added and removed, labels joined by a comma;
- :WARN \"verifier_key_replaced\", with purpose and generation, for each replaced label: every
  session or token under that label is refused from now on, and the operator may have mistyped a
  file. The new digest is stored, so the warning comes once for each change, and again if the old key
  is put back.

A row that stays keeps its ACCEPTED_AT_MS; one that is new or replaced has SERVICE-NOW."
  (%require-unprinted service 'koseki)
  (let ((accepted (accepted-generation-rows keys)))
    (dolist (change (with-pooled-connection (connection (koseki-pool service))
                      (when (judge-generations accepted (%stored-generation-rows connection))
                        (%store-generations! service connection accepted))))
      (apply #'%log-generation-change! service change)))
  (values))
