(in-package #:konbini.lib.logging)

;;;; The stream writer: the one place where a line leaves the library. It
;;;; is given its stream; it opens nothing and reads no environment.

(defstruct (stream-writer (:copier nil) (:constructor %make-stream-writer))
  "A character output stream, the lock that keeps its lines whole, and the
count of lines dropped because the stream signalled an error. The count is
the only thing that changes."
  (stream nil :read-only t :type stream)
  (lock nil :read-only t :type sb-thread:mutex)
  (dropped-lines 0 :type (integer 0)))

(defmethod print-object ((writer stream-writer) stream)
  "Print the number of dropped lines only."
  (format stream "#<STREAM-WRITER dropped ~D>" (stream-writer-dropped-lines writer))
  writer)

(defun %open-character-output-stream? (object)
  "True when OBJECT is an open output stream of characters."
  (and (streamp object)
       (output-stream-p object)
       (open-stream-p object)
       (subtypep (stream-element-type object) 'character)))

(defun make-stream-writer (stream)
  "A STREAM-WRITER on STREAM, which must be an open character output
stream; anything else is a TYPE-ERROR. Nothing is written yet.

Make one writer for a stream and share it: two writers on one stream do
not know of each other and their lines can interleave. Make it when the
process starts, never at build time, because a stream saved into an
executable is dead when the executable starts."
  (check-type stream (satisfies %open-character-output-stream?))
  (%make-stream-writer :stream stream :lock (sb-thread:make-mutex :name "log writer")))

(defun write-line! (writer line)
  "Write LINE, a string, and one newline to WRITER's stream as a single
write, then flush, all while holding the writer's lock: threads that write
at once produce whole lines. LINE is written as it is; nothing is added
and nothing in it is interpreted. Return no value.

A STREAM-ERROR from the stream (a broken pipe, a closed stream) does not
reach the caller: the line is dropped, the count of dropped lines goes up
by one, and the next call tries the stream afresh (owner decision,
2026-12-21). A line that failed part-way may leave its beginning in the
stream. No other condition is handled.

Do not call this from an interrupt or signal handler, and do not
terminate a thread that may be inside it: either can cut a line in two or
find the lock held."
  (check-type writer stream-writer)
  (check-type line string)
  (let ((text (concatenate 'string line (string #\Newline))))
    (sb-thread:with-mutex ((stream-writer-lock writer))
      (handler-case
          (progn (write-string text (stream-writer-stream writer))
                 (finish-output (stream-writer-stream writer)))
        (stream-error ()
          (incf (stream-writer-dropped-lines writer))))))
  (values))

(defun stream-writer-line-function (writer)
  "A function of one string that calls WRITE-LINE! on WRITER: the line
writer that MAKE-SINK takes."
  (check-type writer stream-writer)
  (lambda (line) (write-line! writer line)))
