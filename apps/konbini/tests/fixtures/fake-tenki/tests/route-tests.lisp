(in-package #:konbini.service.fake-tenki.tests)

(define-test the-manifest-declares-the-one-operation
  (let* ((data (konbini.service.fake-tenki.http:fake-tenki-manifest))
         (operations (getf data :operations)))
    (is equal '((:get "/current" "weather.getCurrent" :normal
                 (:authentication :none :query ("latitude" "longitude"))))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id) (getf operation :kind)
                        (getf operation :request)))
                operations))
    (konbini.lib.http:read-route-manifest data)
    (false (eq data (konbini.service.fake-tenki.http:fake-tenki-manifest)))))

(defun current (service query)
  (request! (make-test-client service) :get "/current" :query query))

(define-test the-weather-is-answered-for-a-place
  (with-started-service (service)
    (dolist (place '(("0" . "0") ("51.5" . "-0.1") ("-90" . "-180") ("90" . "180")
                     ("90.0" . "180.000") ("89.99" . "-179.99") ("0.5" . "-0")))
      (multiple-value-bind (status headers body)
          (current service `(("latitude" . ,(car place)) ("longitude" . ,(cdr place))))
        (declare (ignore headers))
        (is = 200 status)
        (is equal "{\"temperature_c\":12.5,\"conditions\":\"clear\",\"observed_at\":\"2026-09-13T14:25:31.482Z\"}"
            (write-json body))))))

(defun refusal (service query)
  "The (CODE PARAMETER) of the issues with which QUERY is refused."
  (multiple-value-bind (outcome code issues) (current service query)
    (is eq :refused outcome)
    (is equal "validation_error" code)
    (mapcar (lambda (issue)
              (list (konbini.lib.http:issue-code issue) (konbini.lib.http:issue-parameter issue)))
            issues)))

(define-test a-missing-coordinate-is-refused
  (with-started-service (service)
    (is equal '(("missing_parameter" "latitude") ("missing_parameter" "longitude"))
        (refusal service '()))
    (is equal '(("missing_parameter" "longitude")) (refusal service '(("latitude" . "1"))))))

(define-test a-bad-coordinate-is-refused
  (with-started-service (service)
    (dolist (text '("" "a" "1." ".5" "+1" "1e1" "1,5" "--1" "-" " 1" "1 " "1.2.3" "#x10" "1/2"
                    "١" "007" "00" "-01.5" "010"
                    "0.0000000000000000000000000000000"))
      (is equal '(("invalid_number" "latitude"))
          (refusal service `(("latitude" . ,text) ("longitude" . "0")))))
    (dolist (place '(("90.000001" . "latitude") ("-90.5" . "latitude")))
      (is equal (list (list "out_of_range" (cdr place)))
          (refusal service `(("latitude" . ,(car place)) ("longitude" . "0")))))
    (dolist (text '("180.001" "-181"))
      (is equal '(("out_of_range" "longitude"))
          (refusal service `(("latitude" . "0") ("longitude" . ,text)))))
    (is equal '(("repeated_parameter" "latitude"))
        (refusal service '(("latitude" . "1") ("latitude" . "2") ("longitude" . "0"))))))

(define-test a-coordinate-is-read-to-its-value
  (flet ((read-as (text) (konbini.service.fake-tenki.http::%decimal text)))
    (is eql 8999/100 (read-as "89.99"))
    (is eql -1/1000 (read-as "-0.001"))
    (is eql 90 (read-as "90.000"))
    (is eql 120 (read-as "120"))))

(define-test a-coordinate-of-thirty-two-characters-is-read
  (with-started-service (service)
    (let ((longest "0.000000000000000000000000000000"))
      (is = 32 (length longest))
      (is = 200 (current service `(("latitude" . ,longest) ("longitude" . "0")))))))

(define-test the-query-parameters-are-those-the-document-describes
  (is equal '(("latitude" "query" t) ("longitude" "query" t))
      (mapcar (lambda (parameter) (subseq parameter 0 3))
              (declared-parameters :get "/current")))
  (with-started-service (service)
    (dolist (case '(("latitude" "90" t) ("latitude" "-90" t) ("latitude" "89.99" t)
                    ("latitude" "90.000001" nil) ("latitude" "-90.000001" nil)
                    ("longitude" "180" t) ("longitude" "-180" t)
                    ("longitude" "180.000001" nil) ("longitude" "-180.000001" nil)))
      (destructuring-bind (name text accepted?) case
        (is eq accepted?
            (parameter-holds? :get "/current" name
                              (parse-json (sb-ext:string-to-octets text :external-format :utf-8)))
            "document: ~A ~A" name text)
        (is eq (not accepted?)
            (eq :refused (current service
                                  (list (cons name text)
                                        (cons (if (string= name "latitude")
                                                  "longitude"
                                                  "latitude")
                                              "0"))))
            "handler: ~A ~A" name text)))))
