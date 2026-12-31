(in-package #:konbini.service.koseki.tests)

;;;; What a replacement of an account may do, from facts alone (KAC-03, KAC-04). The helpers are
;;;; prefixed RULE-.

(defun rule-judge (account &key (current? t) (changes '(:login-name "ren" :permissions ()))
                             (name-held? nil) (last-administrator? nil))
  (judge-replacement :account account :current? current? :changes changes :name-held? name-held?
                     :last-administrator? last-administrator?))

(define-test the-first-reason-against-a-replacement-is-the-answer
  ;; The order of KAC-03 with the answers of ADR 0014. Each row has every later reason as well.
  ;; WATCH IT FAIL: two neighbours exchanged, the claim of the name after the last administrator
  ;; above all ("The claim is checked before the last-administrator guard")
  (let ((hana (store-make-account :permissions '(:admin)))
        (leaving (store-make-account :permissions '(:admin) :state :deletion-pending))
        (nothing '(:login-name "hana" :permissions (:admin))))
    (flet ((judge (account &rest facts)
             (apply #'rule-judge account
                    (append facts '(:name-held? t :last-administrator? t)))))
      (is eq :not-found (judge nil :current? nil))
      (is eq :stale (judge leaving :current? nil :changes nothing))
      (is eq :state-conflict (judge leaving :changes nothing))
      (is eq :unchanged (judge hana :changes nothing))
      (is eq :login-name-conflict (judge hana))
      (is eq :last-admin (judge hana :name-held? nil))
      (is eq :updated (judge hana :name-held? nil :last-administrator? nil)))))

(define-test only-a-counted-target-with-no-other-is-the-last-administrator
  ;; "The transition is refused ... when the target is a counted administrator, is the only one".
  ;; WATCHED: COUNTED? left out; one other taken for none
  (dolist (row '((t 0 t) (:yes 0 t) (t 1 nil) (t 7 nil) (nil 0 nil) (nil 1 nil)))
    (destructuring-bind (counted? others last?) row
      (is eq last? (last-administrator? :counted? counted? :others others) "~S" row))))

(define-test what-equals-the-account-is-no-change
  ;; KAC-04. WATCHED: the permissions compared as lists; a member that is absent taken for one that
  ;; differs
  (let ((admin (store-make-account :permissions '(:admin)))
        (nobody (store-make-account)))
    (dolist (row (list (list admin '())
                       (list admin '(:login-name "hana"))
                       (list admin '(:display-name "Hana"))
                       (list admin '(:permissions (:admin)))
                       (list admin '(:permissions (:admin :admin)))
                       (list admin '(:permissions (:admin) :display-name "Hana" :login-name "hana"))
                       (list nobody '(:permissions ()))
                       (list (store-make-account :permissions '(:admin :reader))
                             '(:permissions (:reader :admin :reader)))))
      (is eq :unchanged (rule-judge (first row) :changes (second row)) "~S" (second row)))))

(define-test each-member-that-differs-is-a-change
  ;; WATCHED: each of the three comparisons left out; the names compared without their case
  (let ((admin (store-make-account :permissions '(:admin)))
        (nobody (store-make-account)))
    (dolist (row (list (list admin '(:login-name "ren"))
                       (list admin '(:display-name "hana"))
                       (list admin '(:permissions ()))
                       (list nobody '(:permissions (:admin)))
                       (list admin '(:login-name "hana" :display-name "Ren"))
                       (list (store-make-account :state :disabled) '(:display-name "Ren"))
                       (list (store-make-account :state :disabled :permissions '(:admin))
                             '(:permissions ()))))
      (is eq :updated (rule-judge (first row) :changes (second row)) "~S" (second row)))))

(define-test the-last-administrator-keeps-admin-and-may-change-the-rest
  ;; KAC-03: the guard is about a transition that "removes admin".
  ;; WATCHED: the guard asked of every change of the last administrator
  (let ((admin (store-make-account :permissions '(:admin))))
    (dolist (row '((:updated (:display-name "Ren"))
                   (:updated (:login-name "ren"))
                   (:updated (:login-name "ren" :permissions (:admin)))
                   (:last-admin (:permissions ()))
                   (:last-admin (:display-name "Ren" :permissions ()))))
      (is eq (first row) (rule-judge admin :changes (second row) :last-administrator? t)
          "~S" (second row)))))

(define-test a-fact-left-out-is-an-error-and-no-guess
  ;; WATCHED: a default given to :LAST-ADMINISTRATOR?
  (let ((facts (list :account nil :current? t :changes '() :name-held? nil
                     :last-administrator? nil)))
    (is eq :not-found (apply #'judge-replacement facts))
    (dolist (name '(:account :current? :changes :name-held? :last-administrator?))
      (fail (apply #'judge-replacement (alexandria:remove-from-plist facts name)) 'error)))
  (fail (funcall 'last-administrator? :others 0) 'error)
  (fail (funcall 'last-administrator? :counted? t) 'error))

(define-test a-rule-shows-no-argument-in-the-wrong-place
  ;; WATCHED: CHECK-TYPE in the place of %REQUIRE-UNPRINTED
  (let ((hana (store-make-account)))
    (redaction-each
      (last-administrator? :counted? t :others m)
      (rule-judge m)
      (rule-judge hana :changes m)
      (rule-judge hana :changes (list :login-name w))
      (rule-judge hana :changes (list :display-name w))
      (rule-judge hana :changes (list :permissions w))
      (rule-judge hana :changes (list :state m)))))
