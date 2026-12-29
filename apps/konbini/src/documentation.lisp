;;;; The README's list of KONBINI_* variables, generated from the
;;;; configuration declarations (ADR 0015, "Documentation": "every KONBINI_*
;;;; variable generated from the ADR 0009 registry"). Pure code.

(in-package #:konbini.app)


(defparameter *begin-marker* "# BEGIN generated: konbini variables (make readme)")
(defparameter *end-marker* "# END generated: konbini variables")

(defun type-words (type)
  "TYPE, a configuration type, in words an operator reads."
  (ematch type
    ((list :integer minimum maximum) (format nil "integer ~D to ~D" minimum maximum))
    (:boolean "boolean")
    (:string "string")
    (:absolute-pathname "absolute path")
    (:ip-address "IP address")
    (:secret-reference "secret reference (env:NAME or file:/absolute/path)")
    ((list* :enumeration choices) (format nil "one of ~{~A~^, ~}" choices))))

(defparameter +unset-words+
  '(("application.cursor-key-ref" . "a random key at each start"))
  "For an optional key, what the application does when it is unset, as (KEY .
WORDS); a key not listed shows \"unset\".")

(defun default-words (declaration)
  "The default of DECLARATION as an operator writes it in the environment."
  (multiple-value-bind (kind value) (konbini.lib.config:declaration-default-kind declaration)
    (ecase kind
      (:required "required")
      (:optional (or (cdr (assoc (konbini.lib.config:declaration-key declaration)
                                 +unset-words+ :test #'string=))
                     "unset"))
      (:computed "computed")
      (:literal (ematch value
                  (:true "true")
                  (:false "false")
                  ((type integer) (format nil "~D" value))
                  ((type string) value))))))

(defun variable-rows (declarations)
  "One row for each of DECLARATIONS, a list of KONBINI.LIB.CONFIG key
declarations, sorted by environment variable name: a list of four strings,

1. the environment variable (DECLARATION-ENVIRONMENT-NAME);
2. the configuration key;
3. the type, in words an operator reads: \"integer 1024 to 65535\",
   \"boolean\", \"one of debug, info, warn, error\", \"string\", \"secret
   reference (env:NAME or file:/absolute/path)\" and so on for every type
   the config library has;
4. the default, printed as an operator would write it in the environment;
   \"required\" for a required key; \"computed\" for a default that a
   function computes; for an optional key, what happens when it is unset;
   never the value of a secret.

It reads declarations only: no environment and no file."
  (check-type declarations list)
  (mapcar (lambda (declaration)
            (list (konbini.lib.config:declaration-environment-name declaration)
                  (konbini.lib.config:declaration-key declaration)
                  (type-words (konbini.lib.config:declaration-type declaration))
                  (default-words declaration)))
          (sort (copy-list declarations) #'string<
                :key #'konbini.lib.config:declaration-environment-name)))

(defun escape-cell (text)
  "TEXT with each | written as \\vert{}."
  (with-output-to-string (out)
    (map nil (lambda (character)
               (if (char= character #\|)
                   (write-string "\\vert{}" out)
                   (write-char character out)))
         text)))

(defun table-line (cells)
  "One Org table line of CELLS, a list of strings."
  (format nil "| ~{~A~^ | ~} |~%" (mapcar #'escape-cell cells)))

(defun variable-table (rows)
  "ROWS, as VARIABLE-ROWS returns them, as the text of an Org table: a header
row (Variable, Key, Type, Default), a rule, then one line a row, each line
ended by a line feed. Variable and key are wrapped in = signs; a | inside a
cell is written \\vert{}."
  (check-type rows list)
  (with-output-to-string (out)
    (write-string (table-line '("Variable" "Key" "Type" "Default")) out)
    (format out "|----+----+----+----|~%")
    (dolist (row rows)
      (ematch row
        ((list variable key type default)
         (write-string (table-line (list (format nil "=~A=" variable)
                                         (format nil "=~A=" key)
                                         type default))
                       out))))))

(defun readme-variable-block (declarations)
  "The text between, and including, the two marker lines of the README's
variable list for DECLARATIONS: the line
\"# BEGIN generated: konbini variables (make readme)\", VARIABLE-TABLE of
VARIABLE-ROWS, and the line \"# END generated: konbini variables\", each
ended by a line feed."
  (format nil "~A~%~A~A~%" *begin-marker*
          (variable-table (variable-rows declarations)) *end-marker*))

(defun marker-line-positions (text marker)
  "The start positions in TEXT of each line that is exactly MARKER."
  (nlet scan ((from 0) (found '()))
    (let ((position (search marker text :start2 from)))
      (cond ((null position) (nreverse found))
            ((and (or (zerop position) (char= #\Newline (char text (1- position))))
                  (let ((end (+ position (length marker))))
                    (or (= end (length text)) (char= #\Newline (char text end)))))
             (scan (+ position (length marker)) (cons position found)))
            (t (scan (1+ position) found))))))

(defun replace-readme-variable-block (text block)
  "TEXT, the whole of a README, with the part from its BEGIN marker line to
its END marker line replaced by BLOCK. NIL when TEXT does not hold each
marker line exactly once, in order."
  (check-type text string)
  (check-type block string)
  (let ((begins (marker-line-positions text *begin-marker*))
        (ends (marker-line-positions text *end-marker*)))
    (when (and begins ends (null (rest begins)) (null (rest ends))
               (< (first begins) (first ends)))
      (let* ((end-line-end (+ (first ends) (length *end-marker*)))
             (resume (if (< end-line-end (length text)) (1+ end-line-end) end-line-end)))
        (concatenate 'string (subseq text 0 (first begins)) block (subseq text resume))))))
