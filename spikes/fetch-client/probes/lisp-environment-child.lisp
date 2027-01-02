;;;; Started by lisp-environment.lisp, with or without proxy variables: what the client,
;;;; loaded in that environment, has for its default, and where it goes for SPIKE_URL. Not
;;;; a probe (the runner skips -child files).

(in-package #:fetch-client)

(observe "the client's default proxy"
         (ecase *client*
           (:dexador (symbol-value (uiop:find-symbol* '#:*default-proxy* '#:dexador)))
           (:drakma (symbol-value (uiop:find-symbol* '#:*default-http-proxy* '#:drakma)))))

;;; Dexador alone is told :PROXY NIL, but for the break :PROXY. Drakma is told nothing of
;;; a proxy in either.
(flet ((answered (label spoiled)
         (let* ((*spoiled* spoiled)
                (outcome (funcall 'client-alone (uiop:getenv "SPIKE_URL")
                                  :limit 1000 :deadline 5)))
           (observe label (if (answer-p outcome)
                              (octets-to-text (answer-body outcome))
                              (list (failure-kind outcome) (failure-message outcome)))))))
  (answered "answered, with no word about a proxy" '(:proxy))
  (when (eq :dexador *client*)
    (answered "answered, with :PROXY NIL" '())))
