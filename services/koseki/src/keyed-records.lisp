(in-package #:konbini.service.koseki)

;;;; The idempotency records of Koseki's keyed operations, and which subject each is about (ADR
;;;; 0003, "Idempotency and retries"; decision 26 of the Phase 3 plan). Shell. RECHECK-REQUEST and
;;;; STORE-RESPONSE! are called by name here and nowhere else: the library's conformance suite finds
;;;; the second look by the names.

(defun look-up-keyed-request (service keyed now)
  "LOOK-UP-REQUEST of KEYED, a KEYED-REQUEST, at NOW on a pooled connection: the look of the gate,
before the write transaction. Its two values."
  (%require-unprinted service 'koseki)
  (with-pooled-connection (connection (koseki-pool service))
    (look-up-request connection keyed now)))

(defun %record-about! (connection keyed about now)
  "Store that the record of KEYED, stored at NOW, is about the account ABOUT. An older row of the
same name goes: its record was expired and STORE-RESPONSE! has replaced it."
  (let ((name (keyed-request-name keyed)))
    (execute! connection
              "INSERT OR REPLACE INTO idempotency_record_subjects (about_subject, subject, method, path, operation, idempotency_key, stored_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
              about (record-name-subject name) (record-name-method name) (record-name-path name)
              (record-name-operation name) (record-name-key name) now)))

(defun %caller-there? (connection keyed)
  "True when the subject of KEYED's record has an account, in any state."
  (nth-value 1 (query-value connection "SELECT 1 FROM accounts WHERE subject = ?"
                            (record-name-subject (keyed-request-name keyed)))))

(defun call-with-keyed-transaction (service keyed now function)
  "Run one keyed operation in one write transaction on a pooled connection of SERVICE, at NOW, one
value of SERVICE-NOW. KEYED is what the gate passed: a KEYED-REQUEST, or NIL for a request with no
key, which looks for no record and leaves none. Two values:

  :REPLAY STORED               the second look found the record of the same request
  :IDEMPOTENCY-KEY-REUSED NIL  it found that of another request
  ANSWER NIL                   FUNCTION ran

In the first two cases FUNCTION is not called. Else it is called with the connection and answers up
to three values, (values ANSWER STORED ABOUT):

- ANSWER: anything but the two keywords above.
- STORED: the STORED-RESPONSE of a success, which is stored when there is a key; NIL for a refusal,
  so that no request that is refused leaves a record. A refusal has written nothing.
- ABOUT: the subject of an account that the record names, in its path or its stored response, and
  that is not the caller's as a rule, or NIL. It is kept beside the record, for the finalization of
  that account's deletion (WP36). The account must be there.

No record is stored when the account of the caller, the record's own subject, is gone: the finalization of
its deletion has removed its records, and none may outlive that. It takes a request that was authenticated
and then stood still while the whole deletion ran. The effect itself stands.

The effects, the record and the row about it commit together or not at all: a condition, whether
FUNCTION's, the store's or the commit's, passes through with nothing written. An argument of another
type is a TYPE-ERROR that does not hold it."
  (%require-unprinted service 'koseki)
  (%require-unprinted keyed '(or null keyed-request))
  (%require-unprinted now '(integer 0))
  (%require-unprinted function 'function)
  (with-pooled-connection (connection (koseki-pool service))
    (with-write-transaction (connection)
      (multiple-value-bind (found stored)
          (if keyed (recheck-request connection keyed now) (values :first-use nil))
        (if (eq :first-use found)
            (multiple-value-bind (answer response about) (funcall function connection)
              (when (and keyed response (%caller-there? connection keyed))
                (store-response! connection keyed now response)
                (when about (%record-about! connection keyed about now)))
              (values answer nil))
            (values found stored))))))
