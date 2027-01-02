;;;; HOOK-SYMBOL!: make a loaded C library call a Lisp function in place of a C
;;;; function it imports, by changing the slots of its global offset table. Probes use
;;;; it to record what a library asks the system for. Not a probe (the runner skips
;;;; -child files); a probe loads it.
;;;;
;;;; The slots are found in the relocations of the ELF64 file the library was loaded
;;;; from, which are laid out alike on x86-64 and arm64.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)


(defun library-mapping (name)
  "Two values: the path of the loaded library whose file name begins with NAME, and
the address it is loaded at. NIL when it is not loaded."
  (with-open-file (maps "/proc/self/maps")
    (serapeum:nlet next ()
      (let ((line (read-line maps nil nil)))
        (cond ((null line) nil)
              ((and (search (format nil "/~A.so" name) line) (search " 00000000 " line))
               (values (subseq line (position #\/ line))
                       (parse-integer line :end (position #\- line) :radix 16)))
              (t (next)))))))

(defun file-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun little (octets start count)
  (serapeum:nlet next ((index (1- count)) (value 0))
    (if (minusp index)
        value
        (next (1- index) (+ (ash value 8) (aref octets (+ start index)))))))

(defun slot-offsets (octets symbol)
  "The r_offset of every relocation against SYMBOL in the ELF64 file OCTETS."
  (let ((table (little octets #x28 8))
        (entry (little octets #x3a 2))
        (count (little octets #x3c 2))
        (offsets '()))
    (labels ((header (index field size)
               (little octets (+ table (* index entry) field) size))
             (name-at (start)
               (octets-to-text (subseq octets start (position 0 octets :start start)))))
      (dotimes (section count offsets)
        (when (= 4 (header section 4 4))        ; SHT_RELA
          (let* ((symbols (header section 40 4))
                 (strings (header symbols 40 4)))
            (dotimes (index (floor (header section 32 8) 24))
              (let* ((at (+ (header section 24 8) (* index 24)))
                     (number (little octets (+ at 12) 4))
                     (symbol-at (+ (header symbols 24 8) (* number 24))))
                (when (and (plusp number)
                           (string= symbol
                                    (name-at (+ (header strings 24 8)
                                                (little octets symbol-at 4)))))
                  (push (little octets at 8) offsets))))))))))

(defun hook-symbol! (library symbol function)
  "Point LIBRARY's SYMBOL at FUNCTION, a pointer. Returns how many slots were
changed: 0 when the library does not import SYMBOL, NIL when it is not loaded."
  (multiple-value-bind (path base) (library-mapping library)
    (when path
      (let ((offsets (slot-offsets (file-octets path) symbol))
            (page (cffi:foreign-funcall "getpagesize" :int)))
        (dolist (offset offsets (length offsets))
          (let ((address (+ base offset)))
            (unless (zerop (cffi:foreign-funcall "mprotect"
                                                 :pointer (cffi:make-pointer
                                                           (* page (floor address page)))
                                                 :size page :int 3 :int))
              (error 'kit-error :what "mprotect refused" :output path))
            (setf (cffi:mem-ref (cffi:make-pointer address) :pointer) function)))))))
