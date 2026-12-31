(in-package #:konbini.service.koseki)

;;;; The form in which two texts that differ only in case or in composition are one: of a login name
;;;; (names.lisp) and of a password beside the blocklist (password.lisp). Pure.

(defun %small-cherokee? (character)
  "True when CHARACTER is a small Cherokee letter that has a capital."
  (let ((code (char-code character)))
    (or (<= #xAB70 code #xABBF) (<= #x13F8 code #x13FD))))

(defun %fold-character (character)
  "CHARACTER, or the capital of a small Cherokee letter: Unicode folds Cherokee to its capitals."
  (let ((code (char-code character)))
    (cond ((not (%small-cherokee? character)) character)
          ((<= #x13F8 code #x13FD) (code-char (- code 8)))
          (t (code-char (+ #x13A0 (- code #xAB70)))))))

(defun %folded-text (text)
  "NFC, case folding, NFC again, of TEXT, a string: folding can leave a text that is not NFC.
SB-UNICODE:CASEFOLD of SBCL 2.6.11 swaps the two cases of Cherokee, and is wrong for no other code
point in this way, so what it leaves small is made the capital here."
  (let ((folded (sb-unicode:casefold (sb-unicode:normalize-string text :nfc))))
    (sb-unicode:normalize-string (if (some #'%small-cherokee? folded)
                                     (map 'string #'%fold-character folded)
                                     folded)
                                 :nfc)))
