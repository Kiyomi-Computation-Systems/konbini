;;;; The process generation (ADR 0007, "Process generation").

(in-package #:konbini.app)

(defun %sixteen-octets? (object)
  "True when OBJECT is a vector of exactly 16 octets of any element type."
  (and (vectorp object)
       (= 16 (length object))
       (every (lambda (element) (typep element '(unsigned-byte 8))) object)))

(defun make-process-generation (random-octets)
  "A process generation: 128 bits from RANDOM-OCTETS, a function of one
argument, an octet count, that returns that many octets, as a string of 32
lowercase hexadecimal digits. RANDOM-OCTETS is called once, with 16. A
result that is not a vector of 16 octets is a TYPE-ERROR: a short answer
never becomes a generation."
  (check-type random-octets function)
  (let ((octets (funcall random-octets 16)))
    (check-type octets (satisfies %sixteen-octets?))
    (with-output-to-string (out)
      (map nil (lambda (octet) (format out "~(~2,'0x~)" octet)) octets))))

(defun configured-log-level (configuration)
  "The level of application.log.level in CONFIGURATION, as
KONBINI.LIB.LOGGING:PARSE-LEVEL gives it."
  (konbini.lib.logging:parse-level
   (konbini.lib.config:config-value configuration "application.log.level")))
