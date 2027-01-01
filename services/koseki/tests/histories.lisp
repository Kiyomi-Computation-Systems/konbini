(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the reference model, their replay against a system under test, and
;;;; the model's state as rows. A history is a list of commands with every input written in,
;;;; so the printed list is its trace (the verification plan, "Reproducible traces"): read it
;;;; back and give it to REPLAY-HISTORY!. CHECK-PROPERTY prints the seed and shrinks it.

(defconstant +history-start-ms+ 1790000000000
  "The time at which every history starts.")

;;; Generating

(defparameter *history-login-names* #("ren" "sora" "aoi")
  "Few, so that a claim is often held.")

(defun draw-subject (state source)
  "The subject of an account of STATE; now and then, or when there is none, an unknown one."
  (let ((accounts (state-accounts state)))
    (if (or (null accounts) (zerop (draw-below source 8)))
        (funcall (gen-uuid) source)
        (account-subject (draw-choice source accounts)))))

(defun draw-target (state source)
  "The arguments that name an account and a revision: mostly its own, else one beside it."
  (let* ((subject (draw-subject state source))
         (account (find subject (state-accounts state) :key #'account-subject :test #'string=)))
    (list :subject subject
          :expected-revision (+ (if account (account-revision account) 1)
                                (draw-weighted source '((8 . 0) (1 . -1) (1 . 1)))))))

(defun draw-permissions (source)
  "ADR 0004's vocabulary has one permission so far."
  (draw-choice source '(() ("admin"))))

(defun history-phc (number &key obsolete?)
  "A well-formed hash of the current profile, or of an accepted OBSOLETE? one, that is no
password's, another for each NUMBER under 1000."
  (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~3,'0D~A"
          (if obsolete? "m=65536,t=2,p=1" "m=65536,t=3,p=4") number
          (make-string 40 :initial-element #\A)))

(defparameter *history-lifetimes* #((2592000000 604800000) (3600000 3600000))
  "The absolute and the idle lifetime of a running process, in milliseconds: the defaults, and
two that are equal, so that the absolute one ends first for a session in use.")

(defun history-sessions (state)
  "The sessions of STATE as PROJECTION shows them."
  (getf (projection state) :sessions))

(defun session-boundaries (session)
  "The times at which what becomes of SESSION changes, and the last moment before each."
  (let ((issued-at (getf session :issued-at))
        (last-used-at (getf session :last-used-at)))
    (list* (+ last-used-at 60000) (+ last-used-at 60001)
           (alexandria:mappend (lambda (lifetimes)
                                 (destructuring-bind (absolute-ms idle-ms) lifetimes
                                   (list (+ issued-at absolute-ms -1) (+ issued-at absolute-ms)
                                         (+ last-used-at idle-ms -1) (+ last-used-at idle-ms))))
                               (coerce *history-lifetimes* 'list)))))

(defun history-setup-tokens (state)
  "The setup tokens of STATE as PROJECTION shows them."
  (getf (projection state) :setup-tokens))

(defun history-api-tokens (state)
  "The API tokens of STATE as PROJECTION shows them."
  (getf (projection state) :api-tokens))

(defun setup-token-boundaries (token)
  "As SESSION-BOUNDARIES: its expiry."
  (let ((expires-at (getf token :expires-at)))
    (list (1- expires-at) expires-at)))

(defun api-token-boundaries (token)
  "As SESSION-BOUNDARIES: its expiry and the next write of its last use, of those that it has."
  (let ((expires-at (getf token :expires-at))
        (last-used-at (getf token :last-used-at)))
    (append (when expires-at (list (1- expires-at) expires-at))
            (when last-used-at (list (+ last-used-at 60000) (+ last-used-at 60001))))))

(defun record-boundaries (record)
  "The last moment of a record inside its window, and the first outside."
  (list (+ (getf record :stored-at) 86399999) (+ (getf record :stored-at) 86400000)))

(defun history-active (artifacts)
  "Those of ARTIFACTS, sessions or tokens as PROJECTION shows them, that have not been ended."
  (remove-if (lambda (artifact) (or (getf artifact :revoked-at) (getf artifact :consumed-at)))
             artifacts))

(defun history-disabled-artifacts (state artifacts)
  "Those of ARTIFACTS, sessions or tokens of STATE, that the disabling of their account ended."
  (let ((disablings (mapcar (lambda (event) (list (getf event :subject) (getf event :at)))
                            (remove :account-disabled (getf (projection state) :events)
                                    :key (lambda (event) (getf event :kind)) :test-not #'eq))))
    (remove-if-not (lambda (artifact)
                     (member (list (getf artifact :subject) (getf artifact :revoked-at)) disablings
                             :test #'equal))
                   artifacts)))

(defun draw-artifact (state source artifacts boundaries)
  "The identifier of one of ARTIFACTS, sessions or tokens of STATE: mostly of one at one of its
BOUNDARIES now, else of one that is active, else of any; now and then of one that a disabling ended; and
now and then, or when there is none, an unknown one."
  (let* ((active (history-active artifacts))
         (at-boundary (remove-if-not (lambda (artifact)
                                       (member (state-now state) (funcall boundaries artifact)))
                                     active))
         (disabled (history-disabled-artifacts state artifacts)))
    (flet ((one-of (artifacts) (getf (draw-choice source artifacts) :id)))
      (cond ((or (null artifacts) (zerop (draw-below source 12))) (funcall (gen-uuid) source))
            ((and disabled (zerop (draw-below source 4))) (one-of disabled))
            ((and at-boundary (plusp (draw-below source 6))) (one-of at-boundary))
            ((and active (plusp (draw-below source 4))) (one-of active))
            (t (one-of artifacts))))))

(defun draw-session (state source)
  "The identifier of a session of STATE, by DRAW-ARTIFACT."
  (draw-artifact state source (history-sessions state) #'session-boundaries))

(defun draw-login-name (state source)
  "Mostly the login name of an account of STATE that has a password, else one that may be
nobody's."
  (let ((accounts (remove nil (state-accounts state) :key #'account-password)))
    (if (or (null accounts) (zerop (draw-below source 4)))
        (draw-choice source *history-login-names*)
        (account-login-name (draw-choice source accounts)))))

(defgeneric draw-command (name state source)
  (:documentation "The arguments of a command NAME that is worth trying in STATE, legal or
not, drawn from SOURCE. A package that adds a command to the model adds a method here."))

(defmethod draw-command ((name (eql :create-admin)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :phc (history-phc (draw-below source 100) :obsolete? (zerop (draw-below source 3)))))

(defmethod draw-command ((name (eql :provision-subject)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :display-name (draw-choice source #("One" "Two"))
        :permissions (draw-permissions source)
        :actor (draw-actor state source)
        :key (draw-key state source)
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :read-subject)) state source)
  (list :subject (or (draw-deleted-subject state source) (draw-subject state source))))

(defun draw-actor (state source)
  "The subject of an account of STATE, or an unknown one when there is none: who acts. There is always
a principal in a request."
  (if (state-accounts state)
      (account-subject (draw-choice source (state-accounts state)))
      (funcall (gen-uuid) source)))

(defun draw-key (state source)
  "The key of a request, one of few, or NIL for a request without one. None when STATE has no account:
a record belongs to the account that asked."
  (when (and (state-accounts state) (plusp (draw-below source 3)))
    (draw-choice source #("k-1" "k-2"))))

(defun draw-changes (source)
  "The members of a patch, each there or not."
  (append (when (zerop (draw-below source 2))
            (list :login-name (draw-choice source *history-login-names*)))
          (when (zerop (draw-below source 2))
            (list :display-name (draw-choice source #("One" "Two"))))
          (when (zerop (draw-below source 2))
            (list :permissions (draw-permissions source)))))

(defun draw-demotion (state source)
  "The arguments by which another account with a password, or its own when there is none, takes admin
from a counted administrator, whose revision is the right one: two administrators remove each other
when this is drawn twice. There is such an administrator in STATE. One that has an API token is
preferred, whose grant then holds more than its account."
  (let* ((holders (mapcar (lambda (token) (getf token :subject))
                          (history-active (history-api-tokens state))))
         (account (draw-choice source
                               (or (remove-if-not (lambda (account)
                                                    (member (account-subject account) holders
                                                            :test #'string=))
                                                  (counted-administrators state))
                                   (counted-administrators state))))
         (others (remove account (remove nil (state-accounts state) :key #'account-password))))
    (list :subject (account-subject account) :expected-revision (account-revision account)
          :changes '(:permissions ())
          :actor (account-subject (if others (draw-choice source others) account)))))

(defmethod draw-command ((name (eql :replace-subject)) state source)
  "Now and then the demotion of an administrator, else any patch of any account."
  (append (if (and (counted-administrators state) (zerop (draw-below source 3)))
              (draw-demotion state source)
              (append (draw-target state source)
                      (list :changes (draw-changes source)
                            ;; there is always a principal, as a UUID
                            :actor (draw-subject state source))))
          (list :request (funcall (gen-uuid) source))))

(defun draw-state-change (state source wanted)
  "The arguments that ask for a change of an account's state: often of one whose state is WANTED, when
there is one, at its own revision."
  (let ((candidates (remove wanted (state-accounts state) :key #'account-state :test-not #'eq)))
    (append (if (and candidates (plusp (draw-below source 3)))
                (let ((account (draw-choice source candidates)))
                  (list :subject (account-subject account)
                        :expected-revision (account-revision account)))
                (draw-target state source))
            (list :actor (draw-actor state source) :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :disable-subject)) state source)
  (draw-state-change state source :active))

(defmethod draw-command ((name (eql :enable-subject)) state source)
  (draw-state-change state source :disabled))

(defun history-deletions (state)
  "The deletion operations of STATE as PROJECTION shows them."
  (getf (projection state) :deletions))

(defun deletion-boundaries (deletion)
  "As SESSION-BOUNDARIES: the end of its lease, or when it is due."
  (let ((time (or (getf deletion :expires-at) (getf deletion :next-due))))
    (and time (list (1- time) time))))

(defun draw-times-ahead (state source)
  "The boundaries still to come, in their order, of the active sessions of STATE, of its active setup
tokens, of its active API tokens, of its deletions or, seldom, of its records: of one of the kinds that
have any."
  (let ((kinds (remove nil
                       (mapcar (lambda (artifacts boundaries)
                                 (sort (remove (state-now state)
                                               (alexandria:mappend boundaries
                                                                   (history-active artifacts))
                                               :test #'>=)
                                       #'<))
                               (list (history-sessions state) (history-setup-tokens state)
                                     (history-api-tokens state) (history-api-tokens state)
                                     (history-deletions state)
                                     (when (zerop (draw-below source 5))
                                       (getf (projection state) :records)))
                               ;; twice, since only a token that is in use has the most of them
                               (list #'session-boundaries #'setup-token-boundaries
                                     #'api-token-boundaries #'api-token-boundaries
                                     #'deletion-boundaries
                                     #'record-boundaries)))))
    (if kinds (draw-choice source kinds) '())))

(defmethod draw-command ((name (eql :advance-clock)) state source)
  "Mostly to a boundary that is still to come, and of those often to one of the first, since a later one
passes over the rest."
  (let ((ahead (draw-times-ahead state source)))
    (list :by-ms (if (or (null ahead) (zerop (draw-below source 3)))
                     ;; the longest is the default idle lifetime, which ends every session
                     (draw-choice source #(1 1000 86400000 604800000 -1000 -1000))
                     (- (if (zerop (draw-below source 2))
                            (draw-choice source ahead)
                            (nth (draw-below source (min 6 (length ahead))) ahead))
                        (state-now state))))))

(defmethod draw-command ((name (eql :sign-in)) state source)
  (list :login-name (draw-login-name state source)
        :password (draw-weighted source '((6 . :right) (1 . :wrong) (1 . :right-and-blocked)))
        :session (funcall (gen-uuid) source)
        :new-phc (history-phc (draw-below source 100))
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :authenticate)) state source)
  (let ((lifetimes (draw-choice source *history-lifetimes*)))
    (list :session (draw-session state source)
          :evidence (draw-weighted source '((8 . :right) (1 . :wrong-secret)
                                            (1 . :unaccepted-key)))
          :csrf-passes? (plusp (draw-below source 6))
          :absolute-ms (first lifetimes) :idle-ms (second lifetimes))))

(defun idle-sessions (state)
  "The sessions of STATE that nobody has revoked and whose default idle lifetime is over."
  (remove-if (lambda (session)
               (or (getf session :revoked-at)
                   (< (state-now state)
                      (+ (getf session :last-used-at) (second (svref *history-lifetimes* 0))))))
             (history-sessions state)))

(defun draw-owned-session (state source)
  "The arguments :SESSION and :SUBJECT: a session, mostly with its own account, else with another's.
It is drawn as DRAW-SESSION does, but often one that has expired: there are few, since the next
authentication revokes it."
  (let* ((idle (idle-sessions state))
         (id (if (and idle (zerop (draw-below source 3)))
                 (getf (draw-choice source idle) :id)
                 (draw-session state source)))
         (session (find id (history-sessions state)
                        :key (lambda (session) (getf session :id)) :test #'string=)))
    (list :session id
          :subject (cond ((null session) (draw-subject state source))
                         ((plusp (draw-below source 6)) (getf session :subject))
                         (t (let ((others (remove (getf session :subject)
                                                  (mapcar #'account-subject (state-accounts state))
                                                  :test #'string=)))
                              (if others
                                  (draw-choice source others)
                                  (funcall (gen-uuid) source))))))))

(defun lifetime-arguments (lifetimes)
  (list :absolute-ms (first lifetimes) :idle-ms (second lifetimes)))

(defmethod draw-command ((name (eql :rotate-session)) state source)
  (append (draw-owned-session state source)
          (list :new-session (funcall (gen-uuid) source))
          (lifetime-arguments (draw-choice source *history-lifetimes*))
          (list :request (funcall (gen-uuid) source))))

(defmethod draw-command ((name (eql :revoke-session)) state source)
  "Mostly the owner's own act, else that of any account, an administrator's."
  (let ((owned (draw-owned-session state source)))
    (append owned
            (list :actor (if (plusp (draw-below source 4))
                             (getf owned :subject)
                             (draw-subject state source)))
            (lifetime-arguments (draw-choice source *history-lifetimes*))
            (list :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :change-password)) state source)
  "The lifetimes are always the defaults: production takes them from the running service."
  (append (draw-owned-session state source)
          (list :current (draw-weighted source '((5 . :right) (2 . :wrong)
                                                 (1 . :right-and-blocked)))
                :new-phc (history-phc (draw-below source 100)))
          (lifetime-arguments (svref *history-lifetimes* 0))
          (list :request (funcall (gen-uuid) source))))

;;; The commands of tokens

(defmethod draw-command ((name (eql :issue-setup-token)) state source)
  (list :subject (draw-subject state source)
        :setup-token (funcall (gen-uuid) source)
        :ttl-ms (draw-choice source #(86400000 60000))
        :actor (draw-actor state source)
        :key (draw-key state source)
        :request (funcall (gen-uuid) source)))

(defun draw-evidence (source)
  (draw-weighted source '((8 . :right) (1 . :wrong-secret) (1 . :unaccepted-key))))

(defmethod draw-command ((name (eql :redeem)) state source)
  (list :setup-token (draw-artifact state source (history-setup-tokens state)
                                    #'setup-token-boundaries)
        :evidence (draw-evidence source)
        :new-password (draw-weighted source '((6 . :accepted) (1 . :blocked)))
        :new-phc (history-phc (draw-below source 100))
        :request (funcall (gen-uuid) source)))

(defun history-cut-tokens (state)
  "The active API tokens of STATE whose account no longer holds all of their grant."
  (remove-if (lambda (token)
               (let ((account (find (getf token :subject) (state-accounts state)
                                    :key #'account-subject :test #'string=)))
                 (subsetp (getf token :permissions) (account-permissions account)
                          :test #'string=)))
             (history-active (history-api-tokens state))))

(defun draw-api-token (state source)
  "The arguments :TOKEN and :SUBJECT: a token by DRAW-ARTIFACT, or now and then one whose grant holds more
than its account, mostly with its own account."
  (let* ((cut (history-cut-tokens state))
         (id (if (and cut (zerop (draw-below source 3)))
                 (getf (draw-choice source cut) :id)
                 (draw-artifact state source (history-api-tokens state) #'api-token-boundaries)))
         (token (find id (history-api-tokens state)
                      :key (lambda (token) (getf token :id)) :test #'string=)))
    (list :token id
          :subject (if (and token (plusp (draw-below source 8)))
                       (getf token :subject)
                       (draw-subject state source)))))

(defun draw-session-of (state source subject)
  "The identifier of a session: mostly of an active one of SUBJECT, when there is one."
  (let ((own (remove subject (history-active (history-sessions state))
                     :key (lambda (session) (getf session :subject)) :test-not #'string=)))
    (if (and own (plusp (draw-below source 8)))
        (getf (draw-choice source own) :id)
        (draw-session state source))))

(defun draw-grant (state source subject)
  "The permissions that SUBJECT asks a token for: mostly some that it holds."
  (let ((account (find subject (state-accounts state) :key #'account-subject :test #'string=)))
    (if (and account (plusp (draw-below source 3)))
        (draw-choice source (list '() (account-permissions account) (account-permissions account)))
        (draw-permissions source))))

(defconstant +history-token-maximum+ 2 "The most API tokens of an account: few, so that it is met.")

(defun draw-owner (state source)
  "The arguments :SESSION and :SUBJECT of an owner who asks for something: mostly an active session, when
there is one, with its own account, else as DRAW-OWNED-SESSION has them."
  (let ((active (history-active (history-sessions state))))
    (if (and active (plusp (draw-below source 5)))
        (let ((session (draw-choice source active)))
          (list :session (getf session :id) :subject (getf session :subject)))
        (draw-owned-session state source))))

(defmethod draw-command ((name (eql :create-token)) state source)
  (let* ((owned (draw-owner state source))
         (subject (getf owned :subject)))
    (append (list :token (funcall (gen-uuid) source))
            owned
            (list :label (draw-choice source #(nil "laptop" "phone"))
                  :permissions (draw-grant state source subject)
                  :expires-at (let ((after (draw-weighted source '((4 . nil) (3 . 3600000)
                                                                   (2 . 60000) (1 . 0) (1 . -1)))))
                                (and after (+ (state-now state) after)))
                  :maximum +history-token-maximum+)
            (lifetime-arguments (svref *history-lifetimes* (if (zerop (draw-below source 4)) 1 0)))
            (list :key (draw-key state source) :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :rotate-token)) state source)
  (let ((chosen (draw-api-token state source)))
    (append chosen
            (list :new-token (funcall (gen-uuid) source)
                  :session (draw-session-of state source (getf chosen :subject)))
            (lifetime-arguments (svref *history-lifetimes* (if (zerop (draw-below source 4)) 1 0)))
            (list :key (draw-key state source) :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :revoke-token)) state source)
  "As :REVOKE-SESSION: mostly the owner's own act."
  (let ((chosen (draw-api-token state source)))
    (append chosen
            (list :actor (if (plusp (draw-below source 4))
                             (getf chosen :subject)
                             (draw-subject state source))
                  :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :authenticate-token)) state source)
  (list :token (getf (draw-api-token state source) :token) :evidence (draw-evidence source)))

;;; The commands of a maintenance run and of a start

(defconstant +history-day-ms+ 86400000)

(defconstant +history-retention-days+ 30
  "The retention of most runs: the shortest that the configuration allows, so that few days have to pass.")

(defun history-ended-at (artifact)
  "Since when ARTIFACT, a session or a token as PROJECTION shows it, has been ineffective by its row, or
NIL: the earliest of its consumption, its revocation and its stored expiry."
  (let ((ends (remove nil (list (getf artifact :consumed-at) (getf artifact :revoked-at)
                                (getf artifact :expires-at)))))
    (and ends (reduce #'min ends))))

(defun retention-boundaries (state)
  "The last moment at which a run leaves each event and each ended session and token of STATE, and the
first at which it removes it."
  (destructuring-bind (&key sessions setup-tokens api-tokens events &allow-other-keys)
      (projection state)
    (alexandria:mappend (lambda (time)
                          (let ((last (+ time (* +history-retention-days+ +history-day-ms+))))
                            (list last (1+ last))))
                        (append (mapcar (lambda (event) (getf event :at)) events)
                                (remove nil (mapcar #'history-ended-at
                                                    (append sessions setup-tokens api-tokens)))))))

(defmethod draw-command ((name (eql :let-days-pass)) state source)
  "Mostly to a boundary of the retention that is still to come, else by days: within the idle lifetime
of a session, past it, and past every period."
  (let ((ahead (remove (state-now state) (retention-boundaries state) :test #'>=)))
    (list :by-ms (if (or (null ahead) (zerop (draw-below source 3)))
                     (* +history-day-ms+ (draw-choice source #(1 6 8 31 400)))
                     (- (draw-choice source ahead) (state-now state))))))

(defmethod draw-command ((name (eql :maintain)) state source)
  "The shorter lifetimes are those of a process whose configuration was changed: they end what the
next one, with the longer, would have let pass."
  (cons :retention-days
        (cons (draw-weighted source `((8 . ,+history-retention-days+) (1 . 365)))
              (lifetime-arguments
               (svref *history-lifetimes* (if (zerop (draw-below source 3)) 1 0))))))

(defparameter *history-key-labels* '((:session "s2" "s3" "s4") (:token "t2" "t3" "t4"))
  "The labels of the generations of each purpose: few, so that one that was retired comes back.")

(defun history-other-key (key)
  "The other of the two keys that a history has under the label of KEY."
  (let ((mark (search "~b" key)))
    (if mark (subseq key 0 mark) (concatenate 'string key "~b"))))

(defparameter *history-keys*
  (alexandria:mappend (lambda (entry)
                        (alexandria:mappend (lambda (label) (list label (history-other-key label)))
                                            (rest entry)))
                      *history-key-labels*)
  "Every key that a history can have.")

(defun history-label (key)
  "The generation label of KEY."
  (subseq key 0 (position #\~ key)))

(defun history-accepted-keys (state purpose)
  "The keys that the running process of STATE accepts for PURPOSE, the current one first."
  ;; the model's package does not export the function
  (konbini.service.koseki.model.tests::state-keys state purpose))

(defun draw-keys (state source purpose)
  "The keys of PURPOSE with which a process starts after the one of STATE: what an operator may mean, and
what one may get wrong."
  (destructuring-bind (current &optional previous) (history-accepted-keys state purpose)
    (let ((new (draw-choice source (remove-if (lambda (label)
                                                (member label (list current previous)
                                                        :key (lambda (key)
                                                               (and key (history-label key)))
                                                        :test #'equal))
                                              (rest (assoc purpose *history-key-labels*)))))
          (previous (and previous (list previous))))
      (ecase (draw-weighted source '((5 . :rotated) (3 . :retired) (2 . :not-kept) (1 . :swapped)
                                     (2 . :replaced) (1 . :old-one-added) (1 . :one-label-twice)))
        (:rotated (list new current))
        (:retired (list current))
        (:not-kept (list new))
        (:swapped (append previous (list current)))
        (:replaced (cons (history-other-key current) previous))
        (:old-one-added (list current new))
        (:one-label-twice (list current (history-other-key current)))))))

(defmethod draw-command ((name (eql :boot)) state source)
  "Now and then an ordinary restart, else the keys of one purpose are others, and seldom of both."
  (let ((changed (draw-weighted source '((2) (4 :session) (4 :token) (1 :session :token)))))
    (flet ((keys (purpose)
             (if (member purpose changed)
                 (draw-keys state source purpose)
                 (history-accepted-keys state purpose))))
      (list* :session-keys (keys :session) :token-keys (keys :token)
             (lifetime-arguments
              (svref *history-lifetimes* (if (zerop (draw-below source 3)) 1 0)))))))

(defmethod draw-command ((name (eql :list-events)) state source)
  "Each filter is there or not. A time is mostly that of an event, or the millisecond beside it."
  (let ((events (getf (projection state) :events)))
    (flet ((maybe (function) (when (zerop (draw-below source 3)) (funcall function)))
           (event () (when events (draw-choice source events))))
      (flet ((time-near ()
               (+ (or (getf (event) :at) (state-now state)) (draw-choice source #(-1 0 0 1)))))
        (list :subject (when (zerop (draw-below source 2)) (draw-subject state source))
              :kind (maybe (lambda () (or (getf (event) :kind) :account-provisioned)))
              :from (maybe #'time-near) :until (maybe #'time-near)
              :limit (1+ (draw-below source 4)))))))

;;; The commands of a deletion

(defun draw-deleted-subject (state source)
  "A subject that is being deleted or is deleted; or NIL, always when there is none and half the time when
there is."
  (let ((deletions (history-deletions state)))
    (when (and deletions (zerop (draw-below source 2)))
      (getf (draw-choice source deletions) :subject))))

(defun draw-subject-with-access (state source)
  "As DRAW-SUBJECT, but in half of the cases the owner of a session or a token, when there is one: what a
finalization removes."
  (let ((artifacts (append (history-sessions state) (history-api-tokens state)
                           (history-setup-tokens state))))
    (if (and artifacts (zerop (draw-below source 2)))
        (getf (draw-choice source artifacts) :subject)
        (draw-subject state source))))

(defmethod draw-command ((name (eql :request-deletion)) state source)
  (list :subject (or (draw-deleted-subject state source) (draw-subject-with-access state source))
        :operation (funcall (gen-uuid) source)
        :actor (draw-actor state source)
        :key (draw-key state source)
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :request-own-deletion)) state source)
  "The lifetimes are always the defaults, as in :CHANGE-PASSWORD."
  (append (draw-owner state source)
          (list :operation (funcall (gen-uuid) source)
                :current (draw-weighted source '((8 . :right) (1 . :wrong)
                                                 (1 . :right-and-blocked))))
          (lifetime-arguments (svref *history-lifetimes* 0))
          (list :request (funcall (gen-uuid) source))))

(defun draw-operation (state source &optional wanted)
  "The identifier of a deletion operation of STATE, mostly of one in the state WANTED when there is one; now
and then, or when there is none, an unknown one."
  (let* ((deletions (history-deletions state))
         (fitting (remove wanted deletions :key (lambda (each) (getf each :state)) :test-not #'eq)))
    (cond ((or (null deletions) (zerop (draw-below source 12))) (funcall (gen-uuid) source))
          ((and fitting (plusp (draw-below source 5))) (getf (draw-choice source fitting) :id))
          (t (getf (draw-choice source deletions) :id)))))

(defmethod draw-command ((name (eql :read-deletion)) state source)
  (list :operation (draw-operation state source)))

(defmethod draw-command ((name (eql :resume-deletion)) state source)
  (list :operation (draw-operation state source :blocked)
        :actor (draw-actor state source)
        :key (draw-key state source)
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :run-deletion)) state source)
  "What refuses again and again is what blocks a deletion: by the first digits of its identifier, the
participant answers one deletion in two badly six times in seven, and the finalization of one in four fails
five times in six."
  (let* ((open (find :completed (history-deletions state)
                     :key (lambda (each) (getf each :state)) :test-not #'eq))
         (bad? (and open (evenp (digit-char-p (char (getf open :id) 0) 16))))
         (stuck? (and open (< (digit-char-p (char (getf open :id) 1) 16) 4))))
    (list :answer (draw-weighted source (if bad?
                                            '((4 . :unavailable) (2 . :receipt-of-another)
                                              (1 . :purged))
                                            '((6 . :purged) (1 . :no-data) (1 . :unavailable))))
          :commits? (if stuck? (zerop (draw-below source 6)) (plusp (draw-below source 6)))
          :dies? (zerop (draw-below source 6)))))

(defmethod draw-command ((name (eql :recover-deletions)) state source)
  (declare (ignore state source))
  '())

(defmethod draw-command ((name (eql :end-worker)) state source)
  (declare (ignore state))
  (list :by (draw-choice source #(:crash :drain :stall))))

;;; The histories

(defparameter *history-created*
  '((:provision-subject . :subject) (:issue-setup-token . :setup-token) (:create-token . :token)
    (:rotate-token . :new-token) (:request-deletion . :operation) (:resume-deletion))
  "The keyed commands, each with the argument that names what it creates, or NIL.")

(defun history-caller-there? (state command)
  "True unless the account that sent COMMAND, a keyed one, is deleted: nobody then gets as far as a key."
  (destructuring-bind (name &key subject actor &allow-other-keys) command
    (not (find (if (member name '(:create-token :rotate-token)) subject actor)
               (getf (projection state) :tombstones)
               :key (lambda (tombstone) (getf tombstone :subject)) :test #'equal))))

(defun draw-repetition (name history state source)
  "The arguments of a command NAME of HISTORY that had a key, sent once more in STATE; or NIL, always when
there is none and two times in three when there is. What it would create has another identifier, and the
request is another."
  (let* ((entry (assoc name *history-created*))
         (created (cdr entry))
         (earlier (and entry
                       (remove-if-not (lambda (command)
                                        (and (eq name (first command)) (getf (rest command) :key)
                                             (history-caller-there? state command)))
                                      history))))
    (when (and earlier (zerop (draw-below source 3)))
      (append (and created (list created (funcall (gen-uuid) source)))
              (list :request (funcall (gen-uuid) source))
              (alexandria:remove-from-plist (rest (draw-choice source earlier)) created :request)))))

(defun draw-sequel (history state source)
  "Now and then, right after a run that revoked a session, that session presented under the default
lifetimes, by which it may still be good; else NIL."
  (when (eq :maintain (first (first history)))
    (let ((swept (remove (state-now state) (history-sessions state)
                         :key (lambda (session) (getf session :revoked-at)) :test-not #'eql)))
      (when (and swept (zerop (draw-below source 2)))
        (list* :authenticate :session (getf (draw-choice source swept) :id) :evidence :right
               :csrf-passes? t (lifetime-arguments (svref *history-lifetimes* 0)))))))

(defun gen-history (names max-length)
  "A generator of histories of 1 to MAX-LENGTH commands, each named by one of NAMES, a list of
the commands that the system under test has; one that is there twice is drawn twice as often.
Each command is drawn from the state that the model has reached, or repeats a keyed one, or follows a
run; so with :MAINTAIN among NAMES there is an :AUTHENTICATE too."
  (let ((names (coerce names 'simple-vector)))
    (lambda (source)
      (nlet next ((remaining (1+ (draw-below source max-length)))
                  (state (initial-state +history-start-ms+))
                  (history '()))
        (if (zerop remaining)
            (nreverse history)
            (let* ((name (draw-choice source names))
                   (command (or (draw-sequel history state source)
                                (cons name (or (draw-repetition name history state source)
                                               (draw-command name state source))))))
              (next (1- remaining) (values (run-command state command))
                    (cons command history))))))))

;;; Replaying

(define-condition history-mismatch (error)
  ((step :initarg :step :reader history-mismatch-step)
   (command :initarg :command :reader history-mismatch-command)
   (expected :initarg :expected :reader history-mismatch-expected)
   (actual :initarg :actual :reader history-mismatch-actual))
  (:report (lambda (condition stream)
             (format stream "~A, SQLite ~A, SBCL ~A: step ~D, ~S~%  expected ~S~%  actual   ~S"
                     +model-version+ (loaded-sqlite-version) (lisp-implementation-version)
                     (history-mismatch-step condition) (history-mismatch-command condition)
                     (history-mismatch-expected condition)
                     (history-mismatch-actual condition))))
  (:documentation "The first step, counted from 1, at which the model and the system under
test differ, in the outcome or, where that agrees, in the projection."))

(defun replay-history! (history apply! observe)
  "Run HISTORY in the model and in a system under test that starts empty at
+HISTORY-START-MS+, and signal HISTORY-MISMATCH at the first difference. APPLY! is a function
of a command that carries it out through the production port and returns its outcome in the
model's word. OBSERVE is a function of no arguments that returns the whole state as PROJECTION
does. The two are compared after every command, a refused one too, so a write that no effect
names is found, an event as well. Returns the number of steps.

What the driver of a real service must do in the two functions:
- name in GEN-HISTORY only the commands that production has;
- have the clock of the model: +HISTORY-START-MS+ at first, then moved by :ADVANCE-CLOCK alone,
  also backwards;
- map identifiers. A command names accounts, sessions and tokens that the generator made up, :SUBJECT,
  :ACTOR, :SESSION, :NEW-SESSION, :SETUP-TOKEN, :TOKEN and :NEW-TOKEN, and production makes its own:
  APPLY! keeps the pairs, gives production's for the model's, and OBSERVE and the outcomes that hold an
  identifier map back, in the subject, resource and actor of an event and in the caller, target and
  subject of a record too. An identifier with no pair, of something that never was, is given as it is.
  :REQUEST is passed as it is and is not mapped;
- run a command that takes a :KEY as one keyed transaction, also when that is NIL. Its record is named
  by the caller (:ACTOR, or :SUBJECT for a token), HISTORY-RECORD-OPERATION, HISTORY-RECORD-PATH of what
  the command names, and the key; its digest is of the rest of the request: what a first request and its
  repetition have in common. A replay answers (:REPLAYED SUBJECT) or
  (:CREDENTIAL-SECRET-NOT-REPLAYABLE ID), read from what was stored;
- apply :MAINTAIN as the worker does, each step of +MAINTENANCE-STEPS+ in batches until one is not full,
  and answer (:MAINTAINED ...) with the count of each step. The batches are small;
- let a :BOOT judge its keys by PREFLIGHT-SERVICE! of a service that is configured with them, answer
  :VERIFIER-KEYS-INVALID or (:VERIFIER-GENERATION-IN-USE (PURPOSE LABEL SESSIONS API-TOKENS SETUP-TOKENS)
  ...), and otherwise store the generations as a start does, have every later command use the new keys,
  and answer (:BOOTED (PURPOSE LABEL) ...) with the replaced keys that were warned of. A key of the model
  is another 32 octets for each name in *HISTORY-KEYS*, under the label before the tilde. OBSERVE knows
  a key again by its digest;
- read :LIST-EVENTS in pages of :LIMIT to the end, hold each to what a page must be, and answer
  (:EVENTS ...) with all of them in the order appended, each as PROJECTION has it;
- sort again. All but :EVENTS are in the order of the model's identifiers, not of production's. :EVENTS are
  in the order appended, which is that of the rowid and not of the time;
- map the password. :PHC and :NEW-PHC are inputs of the model and outputs of production: APPLY!
  enrolls a password of the test's own for each account, and OBSERVE answers the command's text
  for the string it finds. After a :SIGN-IN, a :CHANGE-PASSWORD and a :REDEEM, a stored string that has no
  pair yet is paired with that command's :NEW-PHC. A login name may move to another account, so the
  password that is right is kept by the account and not by the name;
- make the obsolete hash. When the :PHC of a :CREATE-ADMIN is of an obsolete profile, APPLY!
  replaces the string that production stored by a hash of the same password under that profile, by
  the test's own SQL: no production write makes one;
- present the :PASSWORD of a :SIGN-IN: for :RIGHT the account's own, for :WRONG another, for
  :RIGHT-AND-BLOCKED the account's own in a service on the same database whose blocklist has it.
  For a login name without an account or a password any will do. The :CURRENT of a
  :CHANGE-PASSWORD is the same three. Its lifetimes are those of the running service, which the
  driver compares and cannot give;
- keep the credential of each session and token and present it for :AUTHENTICATE,
  :AUTHENTICATE-TOKEN and :REDEEM: for :WRONG-SECRET one with
  the same identifier and another secret, for :UNACCEPTED-KEY the right one with verifier keys that
  lack its generation. One that never was has a well-formed credential. The generation of the
  current session key is \"s2\" at first and that of the token key \"t2\", and none is stored;
- judge the :NEW-PASSWORD of a :REDEEM by the policy before the redemption, as the validation of the
  request does: a :BLOCKED one is :PASSWORD-POLICY-REJECTED whatever the token is;
- answer with what production returned for a new token, (:SETUP-TOKEN-ISSUED ...), (:TOKEN-CREATED ...)
  and (:TOKEN-ROTATED ...), and for :AUTHENTICATE-TOKEN with the token, its account and the permissions
  that are left;
- give the lifetimes and :CSRF-PASSES? of :AUTHENTICATE to AUTHENTICATE-SESSION! as they are;
- answer (:AUTHENTICATED :SUBJECT S :PERMISSIONS P), with P sorted texts in lower case, or
  :AUTHENTICATION-FAILED or :FORBIDDEN; for :SIGN-IN :SIGNED-IN or :AUTHENTICATION-FAILED; for
  :READ-SUBJECT :ACCOUNT and the account as PROJECTION has it, without its password; and for
  :ROTATE-SESSION (:ROTATED :PERMISSIONS P :ISSUED-AT T), from the session that production returns;
- carry out :ROTATE-SESSION, :REVOKE-SESSION and :CHANGE-PASSWORD without an authentication before
  them: they are what follows it, and an authentication could write a touch or revoke;
- keep the budget out of it: the model never refuses for it, so each sign-in comes from a client
  address of its own, or the limits are out of reach, those of the login name's entry too;
- give a deletion the identifier that its command has, :OPERATION, which is not mapped: two operations that are
  due in the same moment are claimed in the order of their identifiers. Production makes the one of a
  :REQUEST-OWN-DELETION itself, so the driver gives the row the model's afterwards, by the test's own SQL;
- run one look of the deletion worker for a :RUN-DELETION, by the functions of the store and the pure step,
  and keep what a process knows, its generation and the lease it holds. The participant archives is a
  database of its own with the fence of konbini.lib.deletion, and it is called for the answer :PURGED alone.
  With :DIES? the lease is forgotten after the call and the generation is another. The limits are 2 failures
  and one free recovery. A :BOOT that is not refused and an :END-WORKER but for a stall are another
  generation too;
- consult the tombstone where a store function finds no account, as the HTTP layer does: a :READ-SUBJECT is
  (:DELETED-ACCOUNT :SUBJECT S :DELETED-AT T), a changed account is refused for its revision, and a setup
  token for the account's state;
- put no real password, secret or canary in a command. The report of a mismatch, the shrunk input
  and the trace print commands as they are;
- judge the effects itself, where they matter. The model's effects are not compared here: they
  say which writes were due, and only the resulting state is looked at."
  (nlet next ((rest history) (step 1) (state (initial-state +history-start-ms+)))
    (if (endp rest)
        (1- step)
        (multiple-value-bind (after outcome) (run-command state (first rest))
          (flet ((compare! (expected actual)
                   (unless (equal expected actual)
                     (error 'history-mismatch :step step :command (first rest)
                                              :expected expected :actual actual))))
            (compare! outcome (funcall apply! (first rest)))
            (compare! (projection after) (funcall observe)))
          (next (rest rest) (1+ step) after)))))

;;; The rows

(defun store-accounts! (connection state)
  "Write the accounts of STATE as rows, by the test's own SQL. No value."
  (dolist (account (state-accounts state) (values))
    (let ((subject (account-subject account)))
      (execute! connection
                "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
                subject (account-login-name account) (account-display-name account)
                (ecase (account-state account)
                  (:active "active") (:disabled "disabled") (:deletion-pending "deletion-pending"))
                (account-revision account) (account-created-at account)
                (account-updated-at account))
      (dolist (permission (account-permissions account))
        (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
                  subject permission))
      (when (account-password account)
        (execute! connection
                  "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, ?)"
                  subject (first (account-password account)) (second (account-password account)))))))

(defun store-sessions! (connection state)
  "Write the sessions of STATE as rows. The model has no verifier, so each is of zeros. No value."
  (dolist (session (history-sessions state) (values))
    (destructuring-bind (&key id subject generation issued-at last-used-at revoked-at) session
      (execute! connection
                "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms, revoked_at_ms) VALUES (?, ?, zeroblob(32), ?, ?, ?, ?)"
                id subject generation issued-at last-used-at revoked-at))))

(defun store-setup-tokens! (connection state)
  "Write the setup tokens of STATE as rows, as STORE-SESSIONS! does. No value."
  (dolist (token (history-setup-tokens state) (values))
    (destructuring-bind (&key id subject generation issued-at expires-at consumed-at revoked-at)
        token
      (execute! connection
                "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms) VALUES (?, ?, zeroblob(32), ?, ?, ?, ?, ?)"
                id subject generation issued-at expires-at consumed-at revoked-at))))

(defun store-api-tokens! (connection state)
  "Write the API tokens of STATE and their grants as rows, as STORE-SESSIONS! does. No value."
  (dolist (token (history-api-tokens state) (values))
    (destructuring-bind (&key id subject label permissions generation issued-at last-used-at
                           expires-at revoked-at)
        token
      (execute! connection
                "INSERT INTO api_tokens (id, subject, label, verifier, generation, issued_at_ms, last_used_at_ms, expires_at_ms, revoked_at_ms) VALUES (?, ?, ?, zeroblob(32), ?, ?, ?, ?, ?)"
                id subject label generation issued-at last-used-at expires-at revoked-at)
      (dolist (permission permissions)
        (execute! connection "INSERT INTO api_token_permissions (token, permission) VALUES (?, ?)"
                  id permission)))))

(defun history-record-operation (name)
  "The operation of the record of the command NAME, as the API names it, since the verifier asks for two
of them by their names."
  (ecase name
    (:provision-subject "accounts.createSubject")
    (:issue-setup-token "accounts.createPasswordSetup")
    (:create-token "accounts.createApiToken")
    (:rotate-token "accounts.rotateApiToken")
    (:request-deletion "accounts.requestDeletion")
    (:resume-deletion "accounts.resumeDeletion")))

(defun history-record-path (target)
  "The path of the record of a command that names TARGET, an identifier or NIL."
  (format nil "/~@[~A~]" target))

(defun history-record-order (record)
  "The order of the records in PROJECTION, from RECORD as it is there."
  (destructuring-bind (&key caller operation target key &allow-other-keys) record
    (format nil "~A ~A ~A ~A" caller operation target key)))

(defun store-records! (connection state)
  "Write the records of STATE as rows, and which account each is about. The model has no digest and
no response, so the one is of zeros and the other empty. No value."
  (dolist (record (getf (projection state) :records) (values))
    (destructuring-bind (&key caller operation target key stored-at about) record
      (let ((name (list caller (history-record-path target) (history-record-operation operation)
                        key)))
        (apply #'execute! connection
               "INSERT INTO idempotency_records (subject, method, path, operation, idempotency_key, request_digest, stored_at_ms, status, headers, media_type, body) VALUES (?, 'POST', ?, ?, ?, zeroblob(32), ?, 201, '[]', NULL, NULL)"
               (append name (list stored-at)))
        (when about
          (apply #'execute! connection
                 "INSERT INTO idempotency_record_subjects (subject, method, path, operation, idempotency_key, stored_at_ms, about_subject) VALUES (?, 'POST', ?, ?, ?, ?, ?)"
                 (append name (list stored-at about))))))))

(defparameter *history-deletion-reasons*
  '((:receipt-invalid . "receipt_invalid") (:participant-unavailable . "database_unavailable")
    (:finalization-failed . "finalization_failed") (:lease-expired . "lease_expired"))
  "The stored text of each reason of the model. That of a participant is the one that the driver's gives.")

(defparameter *history-deletion-columns*
  '((:attempts . "attempts") (:finalization-failures . "finalization_failures")
    (:process-recoveries . "process_recoveries") (:next-due . "next_due_ms")
    (:completed-at . "completed_at_ms") (:expires-at . "lease_expires_at_ms"))
  "The columns of an operation that are as the model has them.")

(defun history-underscored (keyword)
  "The stored word of KEYWORD."
  (substitute #\_ #\- (string-downcase (symbol-name keyword))))

(defun history-keyword (text)
  (alexandria:make-keyword (string-upcase (substitute #\- #\_ text))))

(defun store-deletions! (connection state)
  "Write the deletion operations, their participants and the tombstones of STATE as rows. A token and a
generation are the text of their number. What the participants hold is in no table of Koseki. No value."
  (dolist (row (history-deletions state))
    (destructuring-bind (&key id subject trigger created-at ((:state word)) reason token
                           lease-generation participants &allow-other-keys)
        row
      (apply #'execute! connection
             (format nil "INSERT INTO deletion_operations (id, subject, requested_by, state, reason, lease_token, lease_generation, created_at_ms~{, ~A~}) VALUES (?, ?, ?, ?, ?, ?, ?, ?~{, ?~*~})"
                     (mapcar #'cdr *history-deletion-columns*)
                     (mapcar #'cdr *history-deletion-columns*))
             id subject (history-underscored trigger) (history-underscored word)
             (cdr (assoc reason *history-deletion-reasons*))
             (and token (princ-to-string token))
             (and lease-generation (princ-to-string lease-generation)) created-at
             (mapcar (lambda (column) (getf row (car column))) *history-deletion-columns*))
      (dolist (participant participants)
        (destructuring-bind (name status failures settled-at) participant
          (execute! connection
                    "INSERT INTO deletion_participants (operation, participant, status, failures, settled_at_ms) VALUES (?, ?, ?, ?, ?)"
                    id name (history-underscored status) failures settled-at)))))
  (dolist (row (getf (projection state) :tombstones) (values))
    (destructuring-bind (&key subject operation deleted-at) row
      (execute! connection
                "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, ?)"
                subject operation deleted-at))))

(defun history-key-digest (key)
  "What stands for the digest of KEY in the rows of STORE-STATE!."
  (sha-256 (utf-8 key)))

(defun store-generations! (connection state)
  "Write the accepted generations of STATE as rows. No value."
  (dolist (row (getf (projection state) :generations) (values))
    (destructuring-bind (&key purpose generation key accepted-at) row
      (execute! connection
                "INSERT INTO verifier_key_generations (purpose, generation, digest, accepted_at_ms) VALUES (?, ?, ?, ?)"
                (string-downcase purpose) generation (history-key-digest key) accepted-at))))

(defun store-events! (connection state)
  "Write the audit events of STATE as rows. The model gives an event no identifier, so each has
the number of its place. No value."
  (let ((number 0))
    (dolist (event (getf (projection state) :events) (values))
      (destructuring-bind (&key kind outcome subject resource actor request at) event
        (execute! connection
                  "INSERT INTO audit_events (id, kind, outcome, subject, resource, actor, request_id, occurred_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
                  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" (incf number))
                  (cdr (assoc kind +audit-event-kinds+))
                  (ecase outcome (:succeeded "succeeded"))
                  subject resource actor request at)))))

(defun store-state! (connection state)
  "Write STATE as rows, by the test's own SQL. No value."
  (store-accounts! connection state)
  (store-sessions! connection state)
  (store-setup-tokens! connection state)
  (store-api-tokens! connection state)
  (store-records! connection state)
  (store-generations! connection state)
  (store-deletions! connection state)
  (store-events! connection state))

(defun accounts-in-database (connection)
  "The accounts of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (subject login-name display-name state revision created updated)
                row
              (list :subject subject :login-name login-name :display-name display-name
                    :permissions (mapcar #'first
                                         (query-rows connection "SELECT permission FROM account_permissions WHERE subject = ? ORDER BY permission" subject))
                    :state (cond ((string= state "active") :active)
                                 ((string= state "disabled") :disabled)
                                 ((string= state "deletion-pending") :deletion-pending)
                                 (t state))
                    :revision revision :created-at created :updated-at updated
                    :password (first (query-rows connection "SELECT phc, version FROM password_credentials WHERE subject = ?" subject)))))
          (query-rows connection "SELECT subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms FROM accounts ORDER BY subject")))

(defun sessions-in-database (connection)
  "The sessions of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (id subject generation issued-at last-used-at revoked-at) row
              (list :id id :subject subject :generation generation :issued-at issued-at
                    :last-used-at last-used-at :revoked-at revoked-at)))
          (query-rows connection "SELECT id, subject, generation, issued_at_ms, last_used_at_ms, revoked_at_ms FROM sessions ORDER BY id")))

(defun setup-tokens-in-database (connection)
  "The setup tokens of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (mapcan #'list '(:id :subject :generation :issued-at :expires-at :consumed-at :revoked-at)
                    row))
          (query-rows connection "SELECT id, subject, generation, issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms FROM password_setup_tokens ORDER BY id")))

(defun api-tokens-in-database (connection)
  "The API tokens of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (id subject label . others) row
              (list* :id id :subject subject :label label
                     :permissions (mapcar #'first
                                          (query-rows connection "SELECT permission FROM api_token_permissions WHERE token = ? ORDER BY permission" id))
                     (mapcan #'list '(:generation :issued-at :last-used-at :expires-at :revoked-at)
                             others))))
          (query-rows connection "SELECT id, subject, label, generation, issued_at_ms, last_used_at_ms, expires_at_ms, revoked_at_ms FROM api_tokens ORDER BY id")))

(defun records-in-database (connection)
  "The records of the database in the form of PROJECTION. An operation of no command is the text
itself."
  (sort (mapcar (lambda (row)
                  (destructuring-bind (caller path operation key stored-at about) row
                    (list :caller caller
                          :operation (or (find operation (mapcar #'car *history-created*)
                                               :key #'history-record-operation :test #'equal)
                                         operation)
                          :target (and (< 1 (length path)) (subseq path 1))
                          :key key :stored-at stored-at :about about)))
                (query-rows connection "SELECT held.subject, held.path, held.operation, held.idempotency_key, held.stored_at_ms, about_subject FROM idempotency_records AS held LEFT JOIN idempotency_record_subjects AS named ON named.subject = held.subject AND named.method = held.method AND named.path = held.path AND named.operation = held.operation AND named.idempotency_key = held.idempotency_key"))
        #'string< :key #'history-record-order))

(defun deletions-in-database (connection number)
  "The deletion operations of the database in the form of PROJECTION. NUMBER is a function of the text of a
token or of a generation, and of the key of it, that answers the model's number of it."
  (mapcar (lambda (row)
            (destructuring-bind (id subject trigger created-at state reason token generation . others) row
              (let ((values (mapcan #'list (mapcar #'car *history-deletion-columns*) others)))
                (append
                 (list :id id :subject subject :trigger (history-keyword trigger)
                       :created-at created-at :state (history-keyword state))
                 (mapcan (lambda (key) (list key (getf values key)))
                         '(:attempts :finalization-failures :process-recoveries :next-due))
                 (list :reason (and reason (or (car (rassoc reason *history-deletion-reasons*
                                                            :test #'equal))
                                               reason))
                       :completed-at (getf values :completed-at)
                       :participants
                       (mapcar (lambda (participant)
                                 (destructuring-bind (name status failures settled-at) participant
                                   (list name (history-keyword status) failures settled-at)))
                               (query-rows connection "SELECT participant, status, failures, settled_at_ms FROM deletion_participants WHERE operation = ? ORDER BY participant" id))
                       :token (and token (funcall number token :token))
                       :expires-at (getf values :expires-at)
                       :lease-generation (and generation
                                              (funcall number generation :lease-generation)))))))
          (query-rows connection
                      (format nil "SELECT id, subject, requested_by, created_at_ms, state, reason, lease_token, lease_generation~{, ~A~} FROM deletion_operations ORDER BY id"
                              (mapcar #'cdr *history-deletion-columns*)))))

(defun tombstones-in-database (connection)
  "The tombstones of the database in the form of PROJECTION."
  (mapcar (lambda (row) (mapcan #'list '(:subject :operation :deleted-at) row))
          (query-rows connection "SELECT subject, operation, deleted_at_ms FROM tombstones ORDER BY subject")))

(defun generations-in-database (connection digest)
  "The accepted generations of the database in the form of PROJECTION. DIGEST is a function of a key and
its purpose; a stored digest that it answers for none of *HISTORY-KEYS* is shown as it is."
  (mapcar (lambda (row)
            (destructuring-bind (word generation stored accepted-at) row
              (let ((purpose (alexandria:switch (word :test #'equal)
                               ("session" :session) ("token" :token) (t word))))
                (list :purpose purpose :generation generation
                      :key (or (find-if (lambda (key)
                                          (and (equal generation (history-label key))
                                               (equalp stored (funcall digest key purpose))))
                                        *history-keys*)
                               stored)
                      :accepted-at accepted-at))))
          (query-rows connection "SELECT purpose, generation, digest, accepted_at_ms FROM verifier_key_generations ORDER BY purpose, generation")))

(defun events-in-database (connection)
  "The audit events of the database in the form of PROJECTION, in the order appended. A kind or
an outcome that is not known is the text itself."
  (mapcar (lambda (row)
            (destructuring-bind (kind outcome subject resource actor request at) row
              (list :kind (or (car (rassoc kind +audit-event-kinds+ :test #'equal)) kind)
                    :outcome (if (equal "succeeded" outcome) :succeeded outcome)
                    :subject subject :resource resource :actor actor :request request :at at)))
          (query-rows connection "SELECT kind, outcome, subject, resource, actor, request_id, occurred_at_ms FROM audit_events ORDER BY rowid")))

(defun state-in-database (connection &key (digest (lambda (key purpose)
                                                    (declare (ignore purpose))
                                                    (history-key-digest key)))
                                 (number (lambda (text key)
                                           (declare (ignore key))
                                           (parse-integer text)))
                                 (receipts '()))
  "The whole database in the form of PROJECTION, with production's identifiers in their order. DIGEST is
as in GENERATIONS-IN-DATABASE and NUMBER as in DELETIONS-IN-DATABASE; the defaults know the rows of
STORE-STATE!. RECEIPTS is what the participants hold, which no table of Koseki says."
  (list :accounts (accounts-in-database connection)
        :sessions (sessions-in-database connection)
        :setup-tokens (setup-tokens-in-database connection)
        :api-tokens (api-tokens-in-database connection)
        :records (records-in-database connection)
        :generations (generations-in-database connection digest)
        :deletions (deletions-in-database connection number)
        :tombstones (tombstones-in-database connection)
        :receipts receipts
        :events (events-in-database connection)))
