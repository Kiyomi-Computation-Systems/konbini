;;;; The transport rules (ADR 0014, "Reverse proxy and transport"; Phase 2,
;;;; WP13): the list of trusted proxies, the client address, the scheme and the
;;;; two refusals made before authentication. Pure: no I/O, no clock, no
;;;; configuration lookup. Every address is compared by its value, never by its
;;;; text, and an IPv4-mapped IPv6 address is the IPv4 address it maps.

(in-package #:konbini.app)

(defstruct (%address (:copier nil) (:constructor %make-address (width number)))
  "An IP address: its WIDTH in bits, 32 or 128, and its NUMBER."
  (width 32 :read-only t :type (member 32 128))
  (number 0 :read-only t :type (integer 0)))

(defstruct (%range (:copier nil) (:constructor %make-range (base prefix)))
  "The addresses of the width of BASE whose first PREFIX bits are those of
BASE."
  (base nil :read-only t :type %address)
  (prefix 0 :read-only t :type (integer 0 128)))

(defstruct (trusted-addresses (:copier nil) (:constructor %make-trusted-addresses (ranges)))
  "The trusted proxy addresses, as PARSE-TRUSTED-ADDRESSES makes them."
  (ranges '() :read-only t :type list))

(defconstant +ipv4-mapped-prefix+ #xFFFF
  "The 96 bits above the IPv4 address in an IPv4-mapped IPv6 address.")

(defun %split (separator text)
  "The parts of TEXT between the characters SEPARATOR, empty ones included."
  (nlet next ((end (length text)) (parts '()))
    (let ((position (position separator text :from-end t :end end)))
      (if position
          (next position (cons (subseq text (1+ position) end) parts))
          (cons (subseq text 0 end) parts)))))

(defun %trim (text)
  "TEXT without the spaces and tabs at its ends."
  (string-trim '(#\Space #\Tab) text))

(defun %address-syntax? (text)
  "True when TEXT is an address as the configuration library reads one: four
decimal numbers, or IPv6 groups with no embedded IPv4 and no zone."
  (nth-value 1 (konbini.lib.config:parse-config-value :ip-address text)))

(defun %ipv4-number (text)
  "The number of TEXT, a dotted IPv4 address, or NIL."
  (and (not (find #\: text))
       (%address-syntax? text)
       (reduce (lambda (number group) (+ (* 256 number) (parse-integer group)))
               (%split #\. text)
               :initial-value 0)))

(defun %ipv6-groups-number (text)
  "The number of TEXT, an IPv6 address without an embedded IPv4 one, or NIL."
  (and (find #\: text)
       (%address-syntax? text)
       (flet ((groups (side)
                (if (string= side "")
                    '()
                    (mapcar (lambda (group) (parse-integer group :radix 16))
                            (%split #\: side)))))
         (let* ((gap (search "::" text))
                (left (groups (subseq text 0 gap)))
                (right (if gap (groups (subseq text (+ gap 2))) '())))
           (reduce (lambda (number group) (+ (* 65536 number) group))
                   (append left
                           (make-list (- 8 (length left) (length right)) :initial-element 0)
                           right)
                   :initial-value 0)))))

(defun %mapped? (number)
  "True when the IPv6 address NUMBER is IPv4-mapped."
  (= +ipv4-mapped-prefix+ (ash number -32)))

(defun %ipv6-number (text)
  "The number of TEXT, an IPv6 address, or NIL. An IPv4 tail is read only in an
IPv4-mapped address."
  (if (find #\. text)
      (let* ((colon (position #\: text :from-end t))
             (tail (and colon (%ipv4-number (subseq text (1+ colon)))))
             (number (and tail
                          (%ipv6-groups-number
                           (format nil "~A~X:~X" (subseq text 0 (1+ colon))
                                   (ash tail -16) (ldb (byte 16 0) tail))))))
        (and number (%mapped? number) number))
      (%ipv6-groups-number text)))

(defun %parse-address (text)
  "The %ADDRESS that TEXT spells, or NIL. An IPv4-mapped address is the IPv4
address."
  (if (find #\: text)
      (let ((number (%ipv6-number text)))
        (cond ((null number) nil)
              ((%mapped? number) (%make-address 32 (ldb (byte 32 0) number)))
              (t (%make-address 128 number))))
      (let ((number (%ipv4-number text)))
        (and number (%make-address 32 number)))))

(defun %prefix-length (text maximum)
  "The prefix length TEXT spells in decimal without a leading zero, from 0 to
MAXIMUM, or NIL."
  (and (<= 1 (length text) 3)
       (every (lambda (character) (char<= #\0 character #\9)) text)
       (or (= 1 (length text)) (char/= #\0 (char text 0)))
       (let ((length (parse-integer text)))
         (and (<= length maximum) length))))

(defun %parse-range (text)
  "The %RANGE that TEXT spells, an address or an address, a slash and a prefix
length, or NIL. The length counts the bits of the form the address is written
in, so a mapped address takes 96 to 128. No bit of the address may be set
beyond the prefix."
  (ematch (%split #\/ text)
    ((list written)
     (let ((address (%parse-address written)))
       (and address (%make-range address (%address-width address)))))
    ((list written length-text)
     (let* ((address (%parse-address written))
            (written-width (if (find #\: written) 128 32))
            (length (%prefix-length length-text written-width))
            (prefix (and address length
                         (- length (- written-width (%address-width address))))))
       (and prefix
            (>= prefix 0)
            (zerop (ldb (byte (- (%address-width address) prefix) 0)
                        (%address-number address)))
            (%make-range address prefix))))
    ;; more than one slash
    (_ nil)))

(defun parse-trusted-addresses (text)
  "The TRUSTED-ADDRESSES that TEXT spells, or NIL when TEXT is malformed. TEXT
is \"none\", the empty list, or IP addresses and CIDR ranges separated by
commas, each with any spaces around it. A range with a bit set beyond its
prefix is malformed, and so is an IPv4-mapped address whose prefix length is
below 96."
  (check-type text string)
  (if (string= text "none")
      (%make-trusted-addresses '())
      (let ((ranges (mapcar (lambda (item) (%parse-range (%trim item)))
                            (%split #\, text))))
        (and (every #'identity ranges)
             (%make-trusted-addresses ranges)))))

(defun %in-range? (address range)
  (let* ((base (%range-base range))
         (shift (- (%range-prefix range) (%address-width base))))
    (and (= (%address-width address) (%address-width base))
         (= (ash (%address-number address) shift)
            (ash (%address-number base) shift)))))

(defun %trusted? (address trusted)
  (some (lambda (range) (%in-range? address range))
        (trusted-addresses-ranges trusted)))

(defun trusted-address? (address trusted)
  "True when ADDRESS, the text of an IP address, is in TRUSTED, a
TRUSTED-ADDRESSES. A text that is no address is in no list."
  (check-type address string)
  (check-type trusted trusted-addresses)
  (let ((parsed (%parse-address address)))
    (and parsed (%trusted? parsed trusted) t)))

(defun %zero-run (groups)
  "Two values: the start and the length of the first of the longest runs of at
least two zeros in GROUPS, a list; NIL and 0 when there is none."
  (nlet next ((rest groups) (index 0) (run 0) (start nil) (longest 0))
    (if (endp rest)
        (values start longest)
        (let ((run (if (zerop (first rest)) (1+ run) 0)))
          (if (and (>= run 2) (> run longest))
              (next (cdr rest) (1+ index) run (- (1+ index) run) run)
              (next (cdr rest) (1+ index) run start longest))))))

(defun %address-text (address)
  "The canonical text of ADDRESS: dotted decimal, or the form of RFC 5952."
  (let ((number (%address-number address)))
    (if (= 32 (%address-width address))
        (format nil "~{~D~^.~}"
                (mapcar (lambda (shift) (ldb (byte 8 shift) number)) '(24 16 8 0)))
        (let ((groups (mapcar (lambda (shift) (ldb (byte 16 shift) number))
                              '(112 96 80 64 48 32 16 0))))
          (flet ((joined (groups)
                   (format nil "~(~{~X~^:~}~)" groups)))
            (multiple-value-bind (start length) (%zero-run groups)
              (if start
                  (format nil "~A::~A"
                          (joined (subseq groups 0 start))
                          (joined (subseq groups (+ start length))))
                  (joined groups))))))))

(defun %forwarded-client (forwarded-for trusted)
  "The rightmost entry of FORWARDED-FOR, a header value or NIL, that is not in
TRUSTED, as a %ADDRESS. NIL when there is no such entry, or when any entry is
not a bare IP address."
  (and forwarded-for
       (let ((entries (mapcar (lambda (entry) (%parse-address (%trim entry)))
                              (%split #\, forwarded-for))))
         (and (every #'identity entries)
              (find-if-not (lambda (entry) (%trusted? entry trusted))
                           entries :from-end t)))))

(defun %api-path? (path)
  "True for /api/v1 and every path below it, compared with case."
  (or (string= path "/api/v1")
      (and (> (length path) 7) (string= path "/api/v1/" :end1 8))))

(defun transport-decision (trusted allow-insecure? peer-address forwarded-for
                           forwarded-proto path)
  "What the transport rules of ADR 0014 make of one request. TRUSTED is a
TRUSTED-ADDRESSES, ALLOW-INSECURE? a boolean, PEER-ADDRESS the text of the
address of the connection's other end, FORWARDED-FOR and FORWARDED-PROTO the
values of X-Forwarded-For and X-Forwarded-Proto (the lines of a repeated header
joined by commas) or NIL, and PATH the decoded request path.

The two headers are read only when the peer is in TRUSTED. The client address
is then the rightmost entry of FORWARDED-FOR that is not in TRUSTED, and the
scheme is :HTTPS when FORWARDED-PROTO, without spaces and tabs at its ends, is
https in any case. Otherwise the client is the peer and the scheme :HTTP.

Two or three values:

- :REFUSE \"malformed_request\": under /api/v1, the peer is trusted and
  FORWARDED-FOR has no usable entry: it is absent, one of its entries is no
  bare IP address, or all of them are in TRUSTED.
- :REFUSE \"insecure_transport\": under /api/v1, the scheme is not :HTTPS and
  ALLOW-INSECURE? is false.
- :PASS CLIENT SCHEME: CLIENT is the client address in canonical text. Outside
  /api/v1, where nothing is refused, it is the peer when a trusted peer gives
  no usable entry. It is NIL when PEER-ADDRESS is no address and so no client
  is known."
  (check-type trusted trusted-addresses)
  (check-type allow-insecure? boolean)
  (check-type peer-address string)
  (check-type forwarded-for (or null string))
  (check-type forwarded-proto (or null string))
  (check-type path string)
  (let* ((peer (%parse-address peer-address))
         (trusted-peer? (and peer (%trusted? peer trusted)))
         (client (and trusted-peer? (%forwarded-client forwarded-for trusted)))
         (scheme (if (and trusted-peer? forwarded-proto
                          (string-equal "https" (%trim forwarded-proto)))
                     :https
                     :http))
         (api? (%api-path? path))
         (answered (or client peer)))
    (cond ((and api? trusted-peer? (not client))
           (values :refuse "malformed_request"))
          ((and api? (eq scheme :http) (not allow-insecure?))
           (values :refuse "insecure_transport"))
          (t
           (values :pass (and answered (%address-text answered)) scheme)))))
