(defsystem "almighty-email"
  :version "0.1.0"
  :description "Email messages: addresses, headers that can't be injected,
text and HTML bodies, attachments, inline images, and UTF-8 throughout."
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("babel" "cl-base64" "idna" "trivial-mimes" "ironclad/core")
  :components ((:file "conditions")
               (:file "policy")
               (:file "encoding")
               (:file "address")
               (:file "header")
               (:file "mime")
               (:file "message")
               (:file "package"))
  :in-order-to ((test-op (test-op "almighty-email/tests"))))

(defsystem "almighty-email/tests"
  :depends-on ("almighty-email" "lisp-unit2")
  :pathname "t"
  :serial t
  :components ((:file "suite")
               (:file "encoding")
               (:file "address")
               (:file "header")
               (:file "message"))
  :perform (test-op (o s)
                    (dolist (package '(:almighty-email/t/encoding
                                       :almighty-email/t/address
                                       :almighty-email/t/header
                                       :almighty-email/t/message))
                      (uiop:symbol-call :lisp-unit2 :print-summary
                                        (uiop:symbol-call :lisp-unit2 :run-tests
                                                          :package package)))))
