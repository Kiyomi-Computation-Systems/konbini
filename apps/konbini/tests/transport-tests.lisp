(in-package #:konbini.app.tests)

;;;; The transport rules (ADR 0014, "Reverse proxy and transport"; Phase 2
;;;; plan, work package 13). Pure: no listener, no clock, no environment.

(defun tr-decide (trusted forwarded-for &key (peer "10.0.0.1") (proto "https")
                                          (path "/api/v1/items") allow-insecure?)
  "The list of the values of TRANSPORT-DECISION, TRUSTED being the list's text."
  (multiple-value-list
   (transport-decision (parse-trusted-addresses trusted) allow-insecure?
                       peer forwarded-for proto path)))

(defun tr-each-row (rows function)
  "Call FUNCTION on the elements of each of ROWS."
  (dolist (row rows)
    (apply function row)))

(define-test transport-a-trusted-peer-that-names-only-itself-is-400
  (is equal '(:refuse "malformed_request") (tr-decide "10.0.0.1" "10.0.0.1")))

;;; Shown first: what KONBINI.LIB.CONFIG gives

(define-test transport-the-config-library-checks-an-address-and-answers-its-text
  "PARSE-CONFIG-VALUE's :IP-ADDRESS is the only address syntax the library
exports: it answers the text itself, takes upper-case hex digits and refuses an
embedded IPv4 tail, so the numbers and the mapped form are the application's."
  (is equal '("2001:DB8::1" t)
      (multiple-value-list
       (konbini.lib.config:parse-config-value :ip-address "2001:DB8::1")))
  (is equal '(nil nil)
      (multiple-value-list
       (konbini.lib.config:parse-config-value :ip-address "::ffff:10.0.0.1")))
  (is equal '(nil nil)
      (multiple-value-list
       (konbini.lib.config:parse-config-value :ip-address "10.0.0.0/8"))))

(define-test transport-a-string-key-cannot-default-to-the-empty-text
  (is eq :default-out-of-type
      (handler-case
          (progn (konbini.lib.config:make-declaration "a.key" :owner "a" :type :string
                                                              :default ""
                                                              :applicable? (constantly t))
                 :declared)
        (konbini.lib.config:invalid-declaration (condition)
          (konbini.lib.config:invalid-declaration-reason condition)))))

;;; The trusted list

(define-test transport-the-trusted-list-takes-addresses-and-ranges
  (dolist (text '("none" "10.0.0.1" "::1" "10.0.0.0/8" "0.0.0.0/0" "10.0.0.1/32"
                  "::/0" "2001:db8::/32" "::1/128" "10.0.0.1,::1" " 10.0.0.1 , ::1 "
                  "::ffff:10.0.0.1" "0:0:0:0:0:FFFF:10.0.0.1" "::ffff:a00:1"
                  "::ffff:10.0.0.0/104" "::ffff:0:0/96"))
    (true (typep (parse-trusted-addresses text) 'trusted-addresses) "~S" text)))

(define-test transport-a-malformed-trusted-list-is-refused
  (dolist (text '("" " " "," "10.0.0.1," ",10.0.0.1" "10.0.0.1,,::1" "none,10.0.0.1"
                  "NONE" "localhost" "10.0.0" "010.0.0.1" "10.0.0.1:80" "[::1]" "fe80::1%eth0"
                  "10.0.0.1 10.0.0.2" "10.0.0.1;::1"
                  "10.0.0.0/33" "::/129" "10.0.0.0/" "/8" "10.0.0.0/8/8" "10.0.0.0/08"
                  "10.0.0.0/+8" "10.0.0.0/-1" "10.0.0.0/ 8" "10.0.0.0 /8" "10.0.0.0/eight"
                  "10.0.0.0/255.0.0.0" "::/999999999999999999999999"
                  ;; bits set beyond the prefix
                  "10.0.0.1/8" "10.0.0.1/31" "10.0.0.1/0" "::1/127" "::1/0"
                  ;; a mapped base with a prefix that leaves the mapped block
                  "::ffff:10.0.0.0/8" "::ffff:0:0/95"
                  "::ffff:10.0.0.256" "::ffff:10.0.0" "::1.2.3.4" "64:ff9b::1.2.3.4"
                  "1:2:3:4:5:6:7:1.2.3.4" "::ffff:1.2.3.4:5"))
    (is eq nil (parse-trusted-addresses text) "~S" text))
  (fail (parse-trusted-addresses nil) 'type-error))

(define-test transport-membership
  (tr-each-row
   '(;; list, address, member?
     ("none" "10.0.0.1" nil)
     ("none" "::1" nil)
     ("10.0.0.1" "10.0.0.1" t)
     ("10.0.0.1" "10.0.0.2" nil)
     ("10.0.0.1,10.0.0.2" "10.0.0.2" t)
     ;; IPv4 prefixes, both sides of the edge
     ("10.1.0.0/16" "10.1.0.0" t)
     ("10.1.0.0/16" "10.1.255.255" t)
     ("10.1.0.0/16" "10.0.255.255" nil)
     ("10.1.0.0/16" "10.2.0.0" nil)
     ("10.0.0.0/31" "10.0.0.1" t)
     ("10.0.0.0/31" "10.0.0.2" nil)
     ("10.0.0.1/32" "10.0.0.1" t)
     ("10.0.0.1/32" "10.0.0.0" nil)
     ("128.0.0.0/1" "255.255.255.255" t)
     ("128.0.0.0/1" "127.255.255.255" nil)
     ("0.0.0.0/0" "0.0.0.0" t)
     ("0.0.0.0/0" "255.255.255.255" t)
     ("0.0.0.0/0" "::ffff:1.2.3.4" t)
     ("0.0.0.0/0" "::1" nil)
     ;; IPv6 prefixes
     ("2001:db8::/32" "2001:db8:ffff:ffff:ffff:ffff:ffff:ffff" t)
     ("2001:db8::/32" "2001:db9::" nil)
     ("2001:db8::/32" "2001:db7:ffff:ffff:ffff:ffff:ffff:ffff" nil)
     ("fe80::/127" "fe80::1" t)
     ("fe80::/127" "fe80::2" nil)
     ("::1/128" "::1" t)
     ("::1/128" "::" nil)
     ("8000::/1" "ffff::" t)
     ("8000::/1" "7fff::" nil)
     ("::/0" "ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff" t)
     ;; an IPv6 range holds no IPv4 address
     ("::/0" "10.0.0.1" nil)
     ("::/0" "::ffff:10.0.0.1" nil)
     ("::/80" "10.0.0.1" nil)
     ;; by value, not text
     ("::1" "0:0:0:0:0:0:0:1" t)
     ("0:0:0:0:0:0:0:1" "::1" t)
     ("2001:DB8::A" "2001:db8:0:0:0:0:0:a" t)
     ;; an IPv4-mapped address is that IPv4 address, in either spelling
     ("10.0.0.1" "::ffff:10.0.0.1" t)
     ("10.0.0.1" "::FFFF:A00:1" t)
     ("10.0.0.1" "0:0:0:0:0:ffff:0a00:0001" t)
     ("::ffff:10.0.0.1" "10.0.0.1" t)
     ("::ffff:a00:1" "10.0.0.1" t)
     ("::ffff:10.0.0.0/104" "10.255.0.1" t)
     ("::ffff:10.0.0.0/104" "11.0.0.0" nil)
     ("::ffff:0:0/96" "203.0.113.9" t)
     ("::ffff:0:0/96" "::1" nil)
     ;; the deprecated compatible form and its neighbour are not mapped
     ("10.0.0.1" "::a00:1" nil)
     ("10.0.0.1" "::fffe:a00:1" nil)
     ;; what is not an address is in no list
     ("0.0.0.0/0" "" nil)
     ("0.0.0.0/0" "10.0.0.1:80" nil)
     ("::/0" "unknown" nil))
   (lambda (list address member?)
     (is eq member? (trusted-address? address (parse-trusted-addresses list))
         "~S in ~S" address list)))
  (fail (trusted-address? nil (parse-trusted-addresses "none")) 'type-error)
  (fail (trusted-address? "::1" "::1") 'type-error))

;;; The client address

(define-test transport-the-client-is-the-rightmost-entry-that-is-not-trusted
  (tr-each-row
   '(;; X-Forwarded-For, client
     ("203.0.113.9" "203.0.113.9")
     ("198.51.100.1,203.0.113.9" "203.0.113.9")
     ("198.51.100.1, 203.0.113.9, 10.0.0.1" "203.0.113.9")
     ("203.0.113.9, 10.0.0.2, 10.0.0.1" "203.0.113.9")
     ("10.0.0.3, 203.0.113.9, 10.9.9.9" "203.0.113.9")
     ("  203.0.113.9	" "203.0.113.9")
     ("203.0.113.9 ,	10.0.0.1" "203.0.113.9")
     ;; canonical text
     ("::FFFF:203.0.113.9" "203.0.113.9")
     ("::ffff:cb00:7109" "203.0.113.9")
     ("2001:0DB8:0000:0000:0000:0000:0000:0001" "2001:db8::1")
     ("2001:db8:0:1:1:1:1:1" "2001:db8:0:1:1:1:1:1")
     ("2001:0:0:1:0:0:0:1" "2001:0:0:1::1")
     ("2001:db8:0:0:1:0:0:1" "2001:db8::1:0:0:1")
     ("0:0:0:0:0:0:0:0" "::")
     ("1:0:0:0:0:0:0:0" "1::")
     ("0:0:0:0:0:0:0:1" "::1"))
   (lambda (forwarded client)
     (is equal (list :pass client :https)
         (tr-decide "10.0.0.0/8" forwarded) "~S" forwarded))))

(define-test transport-no-usable-entry-is-400-under-the-api
  (dolist (forwarded (list nil "" "   " "," "203.0.113.9," ",203.0.113.9"
                           "203.0.113.9,,10.0.0.1" "unknown" "_hidden" "203.0.113.9:80"
                           "[2001:db8::1]" "[2001:db8::1]:80" "example.org" "203.0.113.9 10.0.0.1"
                           "203.0.113.9;10.0.0.1" "fe80::1%eth0" "203.0.113.999"
                           ;; an entry left of the client spoils the whole header
                           "unknown, 203.0.113.9" "203.0.113.9:80, 203.0.113.10"
                           (format nil "203.0.113.9~C" #\Newline)
                           (format nil "~C203.0.113.9" (code-char #xA0))
                           ;; all trusted
                           "10.0.0.1" "10.0.0.2, 10.0.0.1" "::ffff:10.0.0.2"))
    (dolist (path '("/api/v1" "/api/v1/" "/api/v1/items"))
      (is equal '(:refuse "malformed_request")
          (tr-decide "10.0.0.0/8" forwarded :path path) "~S ~S" forwarded path))))

;;; From an untrusted peer

(define-test transport-an-untrusted-peer-s-headers-are-not-read
  (dolist (trusted '("none" "10.0.0.1"))
    (dolist (forwarded '(nil "" "unknown" "203.0.113.9" "10.0.0.1"))
      (is equal '(:refuse "insecure_transport")
          (tr-decide trusted forwarded :peer "198.51.100.7" :proto "https"))
      (is equal '(:pass "198.51.100.7" :http)
          (tr-decide trusted forwarded :peer "198.51.100.7" :proto "https"
                                       :allow-insecure? t))))
  (is equal '(:pass "198.51.100.7" :http)
      (tr-decide "none" "203.0.113.9" :peer "::FFFF:C633:6407" :allow-insecure? t))
  (is equal '(:pass "2001:db8::1" :http)
      (tr-decide "none" nil :peer "2001:DB8:0:0:0:0:0:1" :allow-insecure? t))
  ;; a peer that is no address is in no list, and no client address is made up
  (is equal '(:pass nil :http)
      (tr-decide "0.0.0.0/0,::/0" "203.0.113.9" :peer "" :allow-insecure? t)))

(define-test transport-a-mapped-peer-is-trusted-as-its-ipv4-address
  (is equal '(:pass "203.0.113.9" :https)
      (tr-decide "127.0.0.1" "203.0.113.9" :peer "::FFFF:7F00:1"))
  (is equal '(:pass "203.0.113.9" :https)
      (tr-decide "127.0.0.0/8" "203.0.113.9" :peer "::ffff:127.0.0.1")))

(define-test transport-the-peer-a-dual-stack-listener-reports-is-the-ipv4-one
  "What the listener on \"::\" hands over for a peer that came by IPv4."
  (let* ((peers '())
         (handler (lambda (arrival)
                    (push (getf arrival :peer-address) peers)
                    (list 200 '() ""))))
    (ls-with-listener (listener port handler :address "::")
      ;; the listener's own probe has arrived by now
      (setf peers '())
      (hc-get port "/"))
    (is = 1 (length peers))
    (true (trusted-address? (first peers) (parse-trusted-addresses "127.0.0.1"))
          "~S" (first peers))
    (is equal '(:pass "127.0.0.1" :http)
        (tr-decide "none" nil :peer (or (first peers) "") :allow-insecure? t))))

;;; Only a mapped address is its IPv4 address

(define-test transport-only-all-96-upper-bits-make-an-address-mapped
  "Each address ends as 10.0.0.1 mapped does, ffff and all, with a bit set
above; none of them is 10.0.0.1."
  (let ((trusted (parse-trusted-addresses "10.0.0.1")))
    (tr-each-row
     '(("2001:db8::ffff:a00:1" "2001:db8::ffff:a00:1")
       ("8000::ffff:a00:1" "8000::ffff:a00:1")
       ("1:0:0:0:0:ffff:a00:1" "1::ffff:a00:1")
       ("0:1:0:0:0:ffff:a00:1" "0:1::ffff:a00:1")
       ("0:0:1:0:0:ffff:a00:1" "::1:0:0:ffff:a00:1")
       ("0:0:0:1:0:ffff:a00:1" "::1:0:ffff:a00:1")
       ("0:0:0:0:1:ffff:a00:1" "::1:ffff:a00:1"))
     (lambda (address canonical)
       (false (trusted-address? address trusted) "~S" address)
       ;; as an entry it stays an IPv6 address
       (is equal (list :pass canonical :https)
           (tr-decide "10.0.0.1" address) "~S" address)
       ;; as a peer its headers are not read
       (is equal (list :pass canonical :http)
           (tr-decide "10.0.0.1" "203.0.113.9" :peer address :allow-insecure? t)
           "~S" address)))))

(define-test transport-a-dotted-tail-needs-all-96-upper-bits
  (is eq nil (parse-trusted-addresses "1::ffff:1.2.3.4"))
  (is equal '(:refuse "malformed_request") (tr-decide "10.0.0.1" "1::ffff:1.2.3.4")))

(define-test transport-only-ascii-digits-are-digits
  (dolist (zero '(#x0660 #xFF10))
    (let ((eight (string (code-char (+ zero 8))))
          (one (string (code-char (+ zero 1)))))
      (dolist (text (list (concatenate 'string "10.0.0.0/" eight)
                          (concatenate 'string "2001:db8::/3" one)
                          (concatenate 'string "10.0.0." one)
                          (concatenate 'string "::ffff:10.0.0." one)
                          (concatenate 'string "2001:db8::" one)))
        (is eq nil (parse-trusted-addresses text) "~S" text)))))

;;; Long headers

(defun tr-trusted-chain (count)
  "COUNT entries of 10.0.0.0/8, as a header holds them."
  (format nil "~{~A~^, ~}" (make-list count :initial-element "10.0.0.2")))

(define-test transport-every-entry-of-a-long-chain-is-read
  (is equal '(:pass "203.0.113.9" :https)
      (tr-decide "10.0.0.0/8" (format nil "203.0.113.9, ~A" (tr-trusted-chain 20))))
  (is equal '(:refuse "malformed_request")
      (tr-decide "10.0.0.0/8" (format nil "junk, ~A" (tr-trusted-chain 20))))
  (is equal '(:refuse "malformed_request")
      (tr-decide "10.0.0.0/8" (format nil "junk, ~A, 203.0.113.9" (tr-trusted-chain 20)))))

(define-test transport-a-header-of-100000-entries-is-answered
  (is equal '(:pass "203.0.113.9" :https)
      (tr-decide "10.0.0.0/8" (format nil "203.0.113.9, ~A" (tr-trusted-chain 100000)))))

;;; The scheme

(define-test transport-the-scheme-is-the-forwarded-protocol-of-a-trusted-peer
  (dolist (proto '("https" "HTTPS" "HttpS" " https " "	https	"))
    (is equal '(:pass "203.0.113.9" :https)
        (tr-decide "10.0.0.1" "203.0.113.9" :proto proto) "~S" proto))
  (dolist (proto (list nil "" "http" "httpss" "HTTP" "https, http" "http, https" "https,https"
                       "wss" "https:" (format nil "https~%")))
    (is equal '(:refuse "insecure_transport")
        (tr-decide "10.0.0.1" "203.0.113.9" :proto proto) "~S" proto)
    (is equal '(:pass "203.0.113.9" :http)
        (tr-decide "10.0.0.1" "203.0.113.9" :proto proto :allow-insecure? t) "~S" proto)))

(define-test transport-a-missing-client-is-judged-before-the-scheme
  (dolist (allow '(nil t))
    (is equal '(:refuse "malformed_request")
        (tr-decide "10.0.0.1" nil :proto "http" :allow-insecure? allow))))

;;; The paths

(define-test transport-only-paths-under-the-api-are-refused
  (dolist (path '("/api/v1" "/api/v1/" "/api/v1/items" "/api/v1/health" "/api/v1/health/ready"
                  "/api/v1/openapi.json" "/api/v1/healthz"))
    (is equal '(:refuse "insecure_transport")
        (tr-decide "10.0.0.1" "203.0.113.9" :proto "http" :path path) "~S" path)
    (is equal '(:refuse "insecure_transport")
        (tr-decide "none" nil :path path) "~S" path)
    (is equal '(:refuse "malformed_request")
        (tr-decide "10.0.0.1" nil :path path) "~S" path))
  (dolist (path '("/health" "/health/ready" "/openapi.json" "/" "/api" "/api/v10"
                  "/api/v10/items" "/api/v1x" "/healthz" "/API/V1/items"))
    ;; the peer stands for a client that has no usable entry
    (is equal '(:pass "10.0.0.1" :http)
        (tr-decide "10.0.0.1" nil :proto "http" :path path) "~S" path)
    (is equal '(:pass "10.0.0.1" :http)
        (tr-decide "10.0.0.1" "unknown" :proto nil :path path) "~S" path)
    (is equal '(:pass "10.0.0.1" :https)
        (tr-decide "10.0.0.1" "10.0.0.1" :path path) "~S" path)
    (is equal '(:pass "203.0.113.9" :https)
        (tr-decide "10.0.0.1" "203.0.113.9" :path path) "~S" path)
    (is equal '(:pass "198.51.100.7" :http)
        (tr-decide "10.0.0.1" nil :peer "198.51.100.7" :path path) "~S" path)))

(define-test transport-the-decision-checks-its-arguments
  (let ((none (parse-trusted-addresses "none")))
    (fail (transport-decision nil nil "::1" nil nil "/") 'type-error)
    (fail (transport-decision none :false "::1" nil nil "/") 'type-error)
    (fail (transport-decision none nil nil nil nil "/") 'type-error)
    (fail (transport-decision none nil "::1" 1 nil "/") 'type-error)
    (fail (transport-decision none nil "::1" nil :https "/") 'type-error)
    (fail (transport-decision none nil "::1" nil nil nil) 'type-error)))

;;; Properties

(defparameter +tr-addresses+
  '("10.0.0.1" "10.200.0.9" "::ffff:10.0.0.1" "::FFFF:A00:2" "203.0.113.9" "198.51.100.1"
    "192.0.2.1" "::1" "2001:db8::1" "fd00::1" "FD00:0:0:0:0:0:0:2"))

(defun gen-tr-kind ()
  "0 for no header at all."
  (gen-integer 0 9))

(defun gen-tr-entries ()
  "The entries of a header: mostly addresses, now and then rubbish."
  (konbini.lib.test-support:gen-list
   (gen-choice (append +tr-addresses+ +tr-addresses+ '("unknown" "" "x:1")))
   4))

(defun tr-header (kind entries)
  (and (plusp kind) (format nil "~{~A~^, ~}" entries)))

(define-test transport-from-an-untrusted-peer-no-header-changes-the-answer
  (let ((trusted (parse-trusted-addresses "10.0.0.0/8,fd00::/8")))
    (true (check-property
           "an untrusted peer's headers change nothing"
           (gen-tuple (gen-choice '("203.0.113.9" "::1" "2001:db8::1" "::ffff:192.0.2.1" ""))
                      (gen-tr-kind)
                      (gen-tr-entries)
                      (gen-choice '(nil "https" "http" "HTTPS" "junk"))
                      (gen-choice '(nil t))
                      (gen-choice '("/api/v1" "/api/v1/x" "/health" "/api/v10")))
           (lambda (case)
             (destructuring-bind (peer kind entries proto allow path) case
               (equal (multiple-value-list
                       (transport-decision trusted allow peer (tr-header kind entries)
                                           proto path))
                      (multiple-value-list
                       (transport-decision trusted allow peer nil nil path)))))
           :cases 500))))

(defparameter +tr-trusted-peers+ #("10.0.0.1" "::ffff:10.3.0.1" "fd00::9"))

(define-test transport-the-client-of-a-trusted-peer-is-never-a-trusted-address
  (let ((trusted (parse-trusted-addresses "10.0.0.0/8,fd00::/8"))
        (passed 0))
    (true (check-property
           "under the API the client of a trusted peer is not trusted"
           ;; the peer is drawn by its index, which shrinks to a trusted peer
           (gen-tuple (gen-integer 0 (1- (length +tr-trusted-peers+)))
                      (gen-tr-kind)
                      (gen-tr-entries))
           (lambda (case)
             (destructuring-bind (index kind entries
                                  &aux (peer (svref +tr-trusted-peers+ index)))
                 case
               (multiple-value-bind (answer client)
                   (transport-decision trusted nil peer (tr-header kind entries)
                                       "https" "/api/v1/x")
                 (ecase answer
                   (:pass (incf passed)
                          (not (trusted-address? client trusted)))
                   (:refuse (equal client "malformed_request"))))))
           :cases 1000))
    (true (> passed 100) "only ~D cases passed" passed)))

;;; The keys

(define-test transport-the-two-keys-and-their-defaults
  (is string= "none" (value-with "application.proxy.trusted-addresses"))
  (is eq :false (value-with "application.transport.allow-insecure"))
  (is eq :true (value-with "application.transport.allow-insecure"
                           '("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE" . "true")))
  (is string= "10.0.0.0/8, ::1"
      (value-with "application.proxy.trusted-addresses"
                  '("KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES" . "10.0.0.0/8, ::1")))
  (is eq nil (trusted-address? "10.0.0.1" (parse-trusted-addresses
                                           (value-with
                                            "application.proxy.trusted-addresses")))))

(define-test transport-a-malformed-trusted-list-refuses-the-configuration
  (dolist (bad '("" "10.0.0.0/33" "secret-host.internal" "10.0.0.1,"))
    (is equal '((:malformed "application.proxy.trusted-addresses"))
        (problems-with (cons "KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES" bad))
        "~S" bad))
  (is equal '((:malformed "application.transport.allow-insecure"))
      (problems-with '("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE" . "yes"))))

(define-test transport-a-refused-trusted-list-is-logged-without-its-value
  (let* ((output (make-string-output-stream))
         (status (serve! (dp-profile)
                         :environment
                         (lambda ()
                           (st-entries
                            (list "KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES=secret-host-9c1")))
                         :output output
                         :install-signal-handlers? nil
                         :heap-bytes +sv-heap-bytes+
                         ;; were the list accepted, the start would fail here
                         ;; and not serve for ever
                         :listen-function (lambda (handler settings context)
                                            (declare (ignore handler settings context))
                                            (error 'konbini.app:listener-start-failed
                                                   :reason :bind-failed))))
         (text (get-output-stream-string output)))
    (is eql 1 status)
    (true (search "\"class\":\"malformed\"" text))
    (true (search "\"names\":\"application.proxy.trusted-addresses\"" text))
    (false (search "secret-host-9c1" text))))

;;; The startup warning

(defun tr-warnings (lines)
  (remove-if-not (lambda (line) (search "\"event\":\"insecure_transport_allowed\"" line))
                 lines))

(define-test transport-allowing-insecure-transport-is-warned-of-once-at-start
  (multiple-value-bind (status lines)
      (sv-run '() :entries '("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true")
                  :after-running #'note-signal!)
    (is eql 0 status)
    (let ((warnings (tr-warnings lines)))
      (is = 1 (length warnings))
      (let ((object (konbini.lib.json:parse-json
                     (sb-ext:string-to-octets (or (first warnings) "{}")
                                              :external-format :utf-8))))
        (is equal "warn" (values (konbini.lib.json:json-object-get object "level")))
        (is = 3 (konbini.lib.json:json-object-count object))))))

(define-test transport-a-start-that-fails-has-been-warned-of-once
  (multiple-value-bind (status lines)
      (sv-run (list :listen-function (lambda (handler settings context)
                                       (declare (ignore handler settings context))
                                       (error 'konbini.app:listener-start-failed
                                              :reason :bind-failed)))
              :entries '("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true"))
    (is eql 1 status)
    (is = 1 (length (tr-warnings lines)))))

(define-test transport-allowing-insecure-transport-behind-a-proxy-is-warned-of
  (multiple-value-bind (status lines)
      (sv-run '() :entries '("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true"
                             "KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES=10.0.0.0/8")
                  :after-running #'note-signal!)
    (is eql 0 status)
    (is = 1 (length (tr-warnings lines)))))

(define-test transport-a-secure-start-is-not-warned-of
  (dolist (entries '(() ("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=false")))
    (multiple-value-bind (status lines)
        (sv-run '() :entries entries :after-running #'note-signal!)
      (is eql 0 status)
      (is = 0 (length (tr-warnings lines))))))
