(in-package #:konbini.service.koseki)

;;;; The names a person gives an account (the Phase 3 plan, decision 20). Pure.

(defconstant +login-name-maximum-length+ 64
  "The most code points of a login name, after normalization.")

(defconstant +display-name-maximum-length+ 64
  "The most code points of a display name, after normalization (decided by the owner on
2026-12-31).")

(defun %login-name-character? (character)
  "Whether a login name may hold CHARACTER."
  (not (or (sb-unicode:whitespace-p character)
           (member (sb-unicode:general-category character)
                   '(:cc :cf :cs :co :cn :zl :zp :zs)))))

(defun normalized-login-name (text)
  "The login name that TEXT, a string as a person or a client sent it, stands for: a fresh string,
the one form that is stored, claimed and counted by the budget. Or two values, NIL and why TEXT is
no login name, the first that holds of:

  :TOO-LONG   more than +LOGIN-NAME-MAXIMUM-LENGTH+ code points after normalization, or more than
              4 times that before it, which is found without normalizing: TEXT may be a whole body
  :EMPTY      no code point
  :CHARACTER  one that a login name may not hold

Normalized is %FOLDED-TEXT: NFC, case folding, NFC again. So \"Hana\" and \"HANA\"
are one name, and \"ß\" is \"ss\". Nothing is trimmed. The characters refused (decided by the owner on
2026-12-31; %LOGIN-NAME-CHARACTER?) are those with the property White_Space and those of the general
categories Cc, Cf, Cs, Co, Cn, Zl, Zp and Zs, judged after normalization.

A second call on the result answers the same name. TEXT that is no string is a TYPE-ERROR that
does not hold it: a password may have been given in its place."
  (%require-unprinted text 'string)
  (if (> (length text) (* 4 +login-name-maximum-length+))
      (values nil :too-long)
      (let ((name (copy-seq (%folded-text text))))
        (cond ((> (length name) +login-name-maximum-length+) (values nil :too-long))
              ((zerop (length name)) (values nil :empty))
              ((notevery #'%login-name-character? name) (values nil :character))
              (t name)))))

(defun %display-name-character? (character)
  "Whether a display name may hold CHARACTER."
  (not (member (sb-unicode:general-category character) '(:cc :cs :co :cn :zl :zp))))

(defun normalized-display-name (text)
  "The display name that TEXT, a string, stands for: its NFC, a fresh string, with case and inner
spaces kept. Or two values, NIL and the first that holds of :TOO-LONG (as for a login name, with
+DISPLAY-NAME-MAXIMUM-LENGTH+), :EMPTY (no code point but white space) and :CHARACTER (one of the
categories Cc, Cs, Co, Cn, Zl or Zp; Cf is allowed, since some scripts and emoji need a joiner).
Nothing is trimmed. Every login name is a display name. TEXT that is no string is a TYPE-ERROR
that does not hold it."
  (%require-unprinted text 'string)
  (if (> (length text) (* 4 +display-name-maximum-length+))
      (values nil :too-long)
      (let ((name (copy-seq (sb-unicode:normalize-string text :nfc))))
        (cond ((> (length name) +display-name-maximum-length+) (values nil :too-long))
              ((every #'sb-unicode:whitespace-p name) (values nil :empty))
              ((notevery #'%display-name-character? name) (values nil :character))
              (t name)))))
