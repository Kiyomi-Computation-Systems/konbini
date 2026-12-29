;;;; The process edge of configuration (ADR 0009): the reader of the
;;;; environment and the resolver of secret references. This is the only
;;;; place in the product that reads the environment, and it does so only
;;;; when its functions are called, never at compile or load time.

(in-package #:konbini.app)

(defun environment-pairs (entries)
  "ENTRIES, a list of strings \"NAME=VALUE\" as the operating system gives a
process its environment, as a fresh list of (NAME . VALUE) pairs of fresh
strings, in the same order. An entry is split at its first \"=\"; VALUE may
be empty and may hold further \"=\". An entry with no \"=\", or with nothing
before it, is left out. A name that appears twice gives two pairs: the
configuration library reports the duplicate. Pure. A TYPE-ERROR when ENTRIES
is not a proper list of strings."
  (check-type entries list)
  (unless (alexandria:proper-list-p entries)
    (error 'type-error :datum entries :expected-type 'list))
  (nlet next ((rest entries) (pairs '()))
    (if (endp rest)
        (nreverse pairs)
        (let* ((entry (first rest))
               (at (progn (check-type entry string) (position #\= entry))))
          (next (rest rest)
                (if (and at (plusp at))
                    (cons (cons (subseq entry 0 at) (subseq entry (1+ at))) pairs)
                    pairs))))))

(defun konbini-variables (pairs)
  "The pairs of PAIRS, a list of (NAME . VALUE), whose name begins with
\"KONBINI_\", as a fresh list in the same order, duplicates kept. Pure."
  (check-type pairs list)
  (let ((prefix "KONBINI_"))
    (nlet next ((rest pairs) (kept '()))
      (if (endp rest)
          (nreverse kept)
          (let ((name (car (first rest))))
            (next (rest rest)
                  (if (and (>= (length name) (length prefix))
                           (string= prefix name :end2 (length prefix)))
                      (cons (first rest) kept)
                      kept)))))))

(defun make-environment-reader (&optional (source #'sb-ext:posix-environ))
  "A reader for ASSEMBLE-CONFIGURATION: a function of no arguments that calls
SOURCE, a function of no arguments returning the environment as a list of
\"NAME=VALUE\" strings, and returns KONBINI-VARIABLES of its
ENVIRONMENT-PAIRS. SOURCE is called each time the reader is, and never when
the reader is made. The default SOURCE reads the process environment."
  (check-type source function)
  (lambda () (konbini-variables (environment-pairs (funcall source)))))

;;; Reading a secret file

(defun %regular-file? (path)
  "True when PATH, a native namestring, names a regular file, through any
symbolic links."
  (multiple-value-bind (ok? device inode mode) (sb-unix:unix-stat path)
    (declare (ignore device inode))
    (and ok? (= #o100000 (logand #o170000 mode)))))

(defconstant +secret-chunk-octets+ 4096)

(defun %open-secret-file (path function)
  "FUNCTION of a binary input stream of the file at PATH, an absolute native
namestring, and what it answers; or NIL when the file is not a regular one: a
FIFO would block the reader until something wrote to it, before any deadline.
PATH is not a wild pathname: it goes through PARSE-NATIVE-NAMESTRING."
  (and (%regular-file? path)
       (with-open-file (stream (sb-ext:parse-native-namestring path)
                               :element-type '(unsigned-byte 8))
         (funcall function stream))))

(defun %read-octets (stream count)
  "Up to COUNT octets of STREAM, as a fresh octet vector: fewer only at its
end. No more than COUNT octets are taken from STREAM, whatever it holds."
  (nlet next ((chunks '()) (total 0))
    (let* ((chunk (make-array (min +secret-chunk-octets+ (- count total))
                              :element-type '(unsigned-byte 8)))
           (end (if (zerop (length chunk)) 0 (read-sequence chunk stream))))
      (if (zerop end)
          (let ((octets (make-array total :element-type '(unsigned-byte 8))))
            (reduce (lambda (from chunk)
                      (let ((start (- from (length chunk))))
                        (replace octets chunk :start1 start)
                        start))
                    chunks :initial-value total)
            octets)
          (next (cons (if (= end (length chunk)) chunk (subseq chunk 0 end)) chunks)
                (+ total end))))))

(defun %read-secret-file (path limit open-file)
  "The content of the file at PATH as UTF-8 with one trailing line feed
removed, or NIL when it cannot be read. OPEN-FILE is as %OPEN-SECRET-FILE. The
read stops once LIMIT octets and one more are taken from the stream; a file
over LIMIT, its trailing newline counted, signals SECRET-OVER-LIMIT."
  (let ((octets (handler-case
                    (funcall open-file path
                             (lambda (stream) (%read-octets stream (1+ limit))))
                  (error () nil))))
    (when (and octets (> (length octets) limit))
      (error 'konbini.lib.config:secret-over-limit :limit limit))
    (let ((text (and octets
                     (handler-case (sb-ext:octets-to-string octets :external-format :utf-8)
                       (error () nil)))))
      (cond ((null text) nil)
            ((and (plusp (length text)) (char= #\Newline (char text (1- (length text)))))
             (subseq text 0 (1- (length text))))
            (t text)))))

(defun %within-limit (secret limit)
  "SECRET, a string or NIL, or SECRET-OVER-LIMIT when its UTF-8 form has more
than LIMIT octets."
  (when (and secret
             (or (> (length secret) limit)
                 (> (length (sb-ext:string-to-octets secret :external-format :utf-8)) limit)))
    (error 'konbini.lib.config:secret-over-limit :limit limit))
  secret)

(defun make-secret-resolver (&optional (source #'sb-ext:posix-environ)
                             &key (open-file #'%open-secret-file))
  "A resolver for ASSEMBLE-CONFIGURATION: a function of one argument, a
KONBINI.LIB.CONFIG secret reference, that returns the secret as a string, or
NIL when it cannot be read.

- An env: reference names a variable: the value of the first entry of that
  name in what SOURCE returns (the whole environment, not only KONBINI_
  names); NIL when there is none.
- A file: reference names an absolute path: the file's whole content, read
  as UTF-8, with exactly one trailing newline (a line feed) removed when
  there is one, because a secret file written from a shell ends in one
  (owner decision, 2026-12-21). Nothing else is trimmed. The path is turned
  into a pathname with SB-EXT:PARSE-NATIVE-NAMESTRING, so *, ?, [ and a
  backslash in it are ordinary characters. NIL when the file does not exist,
  is a directory, cannot be read, or is not valid UTF-8.

A secret of more octets than the reference's MAX-OCTETS, for a file: with its
trailing newline, signals KONBINI.LIB.CONFIG:SECRET-OVER-LIMIT. The read of a
file stops once one octet past the limit is taken from its stream, and no more
than that is kept: the read is bounded whatever the file's size (the stream
may read ahead by a buffer). OPEN-FILE replaces the opening
of a file, for tests: a function of a path and of a function of a binary
input stream.

It handles ERROR only, and only around the read of the file. It never logs,
prints or keeps the secret. SOURCE is called when a reference is resolved,
never when the resolver is made."
  (check-type source function)
  (check-type open-file function)
  (lambda (reference)
    (ecase (konbini.lib.config:secret-reference-scheme reference)
      (:env (let ((pair (assoc (konbini.lib.config:secret-reference-payload reference)
                               (environment-pairs (funcall source))
                               :test #'string=)))
              (%within-limit (and pair (cdr pair))
                             (konbini.lib.config:secret-reference-max-octets reference))))
      (:file (%read-secret-file (konbini.lib.config:secret-reference-payload reference)
                                (konbini.lib.config:secret-reference-max-octets reference)
                                open-file)))))
