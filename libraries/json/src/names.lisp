(in-package #:konbini.lib.json)

;;;; Member and enum names (ADR 0003, "Member and enum naming").

(defun %name-letter? (character)
  "True when CHARACTER is an ASCII letter a to z. Letters of other scripts
are no letters here, whatever ALPHA-CHAR-P says."
  (char<= #\a character #\z))

(defun %name-digit? (character)
  "True when CHARACTER is an ASCII digit 0 to 9."
  (char<= #\0 character #\9))

(defun snake-case-name? (value)
  "True when VALUE is a string in lowercase snake_case: one or more words
joined by single underscores, where a word is one or more of the ASCII
letters a to z and the ASCII digits 0 to 9, and the first character of the
name is a letter. So created_at, next_cursor, api_token, sha256 and
page_2 are names; the empty string, Created_at, createdAt, _id, id_,
a__b, 2fa, a-b and a name with a letter or digit of another script
are not. It never signals, whatever VALUE is."
  (and (stringp value)
       (let ((end (length value)))
         (and (plusp end)
              (%name-letter? (char value 0))
              (labels ((scan (position after-underscore?)
                         (if (= position end)
                             (not after-underscore?)
                             (let ((character (char value position)))
                               (cond ((or (%name-letter? character) (%name-digit? character))
                                      (scan (1+ position) nil))
                                     ((and (char= character #\_) (not after-underscore?))
                                      (scan (1+ position) t))
                                     (t nil))))))
                (scan 1 nil))))))
