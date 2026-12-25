(defsystem "almighty-smtp"
  :version "0.1.0"
  :description "An SMTP client: TLS that checks the server, timeouts, many
messages per connection, PLAIN, LOGIN and XOAUTH2, and SMTPUTF8."
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("usocket" "cl+ssl" "babel" "cl-base64" "bordeaux-threads")
  :components ((:file "conditions")
               (:file "wire")
               (:file "data")
               (:file "auth")
               (:file "connection")
               (:file "send")
               (:file "package"))
  :in-order-to ((test-op (test-op "almighty-smtp/tests"))))

(defsystem "almighty-smtp/tests"
  :depends-on ("almighty-smtp" "lisp-unit2" "bordeaux-threads" "flexi-streams")
  :pathname "t"
  :serial t
  :components ((:file "server")
               (:file "wire")
               (:file "data")
               (:file "auth")
               (:file "connection")
               (:file "send"))
  :perform (test-op (o s)
                    (dolist (package '(:almighty-smtp/t/wire
                                       :almighty-smtp/t/data
                                       :almighty-smtp/t/auth
                                       :almighty-smtp/t/connection
                                       :almighty-smtp/t/send))
                      (uiop:symbol-call :lisp-unit2 :print-summary
                                        (uiop:symbol-call :lisp-unit2 :run-tests
                                                          :package package)))))
