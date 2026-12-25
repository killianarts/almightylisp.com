(defsystem "almighty-passwords"
  :version "0.1.0"
  :description "Password hashing: Argon2id in the standard text form, and
verification of PBKDF2 hashes from cl-pass."
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("ironclad" "trivial-utf-8" "bordeaux-threads")
  :components ((:file "conditions")
               (:file "parameters")
               (:file "encoding")
               (:file "parse")
               (:file "hashing")
               (:file "package"))
  :in-order-to ((test-op (test-op "almighty-passwords/tests"))))

(defsystem "almighty-passwords/tests"
  :depends-on ("almighty-passwords" "lisp-unit2" "bordeaux-threads" "ironclad")
  :pathname "t"
  :serial t
  :components ((:file "encoding")
               (:file "hashing")
               (:file "legacy")
               (:file "hostile")
               (:file "concurrency"))
  :perform (test-op (o s)
                    (dolist (package '(:almighty-passwords/t/encoding
                                       :almighty-passwords/t/hashing
                                       :almighty-passwords/t/legacy
                                       :almighty-passwords/t/hostile
                                       :almighty-passwords/t/concurrency))
                      (uiop:symbol-call :lisp-unit2 :print-summary
                                        (uiop:symbol-call :lisp-unit2 :run-tests
                                                          :package package)))))
