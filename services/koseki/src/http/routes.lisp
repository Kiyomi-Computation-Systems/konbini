(in-package #:konbini.service.koseki.http)

(defun koseki-manifest ()
  "The route manifest of the capability accounts, as plain data for the application to read
(a fresh list on each call).

- POST /sessions (\"accounts.createSession\"), public: the sign-in, with a budget admitted right
  after the parse."
  (list :operations
        (list (list :method :post
                    :template "/sessions"
                    :operation-id "accounts.createSession"
                    :kind :normal
                    :policy :public
                    :contract "accounts/createSession"
                    :request '(:authentication :none :body :json :budget :after-parse)
                    :handler-factory #'sign-in-stages))))
