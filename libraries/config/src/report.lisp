(in-package #:konbini.lib.config)

;;;; The redacted report behind the effective-config command (ADR 0009,
;;;; "Secret handling and inspection"). See the docstrings.

(defstruct (report-row (:copier nil))
  "One line of the effective-configuration report: the KEY, its OWNER,
whether it applies (APPLICABLE?), its ORIGIN, and its VALUE as text.

ORIGIN is :ENVIRONMENT when the value came from a variable, :DEFAULT when it
is the declaration's default, and :NONE for an inapplicable key or an unset
optional one.

VALUE is the normalized public value as text: an integer in decimal, true
or false, a string or pathname as it is. It is +REDACTED+ for a key whose
sensitivity is :SENSITIVE or :SECRET, and for any string value that shows a
credential (ADR 0009: credentialed URLs and connection strings): anywhere in
the text, // followed by an authority (the characters up to the next /, ?, #,
whitespace or the end) that holds an @, as in scheme://user@host,
scheme://user:password@host or a list of URLs; or password= or pwd= in any
letter case. A near miss stays visible: an @ after the authority
(https://host/a@b), no // (user@host, mailto:a@b), or the word password
without an equals sign. It is the empty string for an inapplicable key and for
an unset optional one. It
never holds a secret, a secret reference or a reference payload."
  (key "" :read-only t :type string)
  (owner "" :read-only t :type string)
  (applicable? nil :read-only t :type boolean)
  (origin :none :read-only t :type (member :environment :default :none))
  (value "" :read-only t :type string))

(defun user-information-after? (text start)
  "True when the authority that begins at START in TEXT, which ends at the
next /, ? or #, at whitespace or at the end, holds an @."
  (let ((end (or (position-if (lambda (character)
                                (or (find character "/?#") (whitespace? character)))
                              text :start start)
                 (length text))))
    (and (position #\@ text :start start :end end) t)))

(defun credentialed-text? (text)
  "True when TEXT shows a credential: a // anywhere in it that is followed by
an authority with an @ (user information before the host: scheme://user@host,
scheme://user:password@host, a connection string with a URL in it), or
password= or pwd= in any letter case (a key-value connection string)."
  (or (and (search "password=" text :test #'char-equal) t)
      (and (search "pwd=" text :test #'char-equal) t)
      (nlet next ((from 0))
        (let ((at (search "//" text :start2 from)))
          (and at
               (or (user-information-after? text (+ at 2))
                   (next (1+ at))))))))

(defun value-text (declaration value)
  "VALUE, of DECLARATION, as report text: redacted for a :SENSITIVE or
:SECRET declaration and for a string that CREDENTIALED-TEXT? finds a
credential in."
  (if (or (not (eq :public (declaration-sensitivity declaration)))
          (and (stringp value) (credentialed-text? value)))
      +redacted+
      (ematch (declaration-type declaration)
        ((list :integer _ _) (format nil "~D" value))
        (:boolean (ecase value (:true "true") (:false "false")))
        ((or :string :absolute-pathname :ip-address (list* :enumeration _))
         (fresh-value value)))))

(defun %entry-row (entry)
  "The REPORT-ROW of ENTRY, a CONFIG-ENTRY."
  (let ((declaration (config-entry-declaration entry)))
    (make-report-row :key (declaration-key declaration)
                     :owner (declaration-owner declaration)
                     :applicable? (config-entry-applicable? entry)
                     :origin (config-entry-origin entry)
                     :value (if (and (config-entry-applicable? entry)
                                  (config-entry-value entry))
                                (value-text declaration (config-entry-value entry))
                                ""))))

(defun effective-config-report (config)
  "A REPORT-ROW for every declaration of CONFIG, applicable or not, sorted
by key."
  (check-type config effective-config)
  (mapcar #'%entry-row
          (sort (alexandria:hash-table-values (%effective-config-entries config))
                #'string< :key (lambda (entry)
                                 (declaration-key (config-entry-declaration entry))))))
