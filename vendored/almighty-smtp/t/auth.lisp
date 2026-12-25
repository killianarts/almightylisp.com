(defpackage #:almighty-smtp/t/auth
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:smtp #:almighty-smtp)))

(in-package #:almighty-smtp/t/auth)

(define-test plain-matches-rfc-4616 ()
  ;; RFC 4616, section 4: user "tim", password "tanstaaftanstaaf".
  (assert-equal "AHRpbQB0YW5zdGFhZnRhbnN0YWFm"
                (smtp:plain-response (smtp:parse-credentials '("tim" "tanstaaftanstaaf")))))

(define-test plain-sends-utf-8 ()
  (let ((response (smtp:plain-response (smtp:parse-credentials '("山田" "パスワード")))))
    (assert-equal (format nil "~c山田~cパスワード" (code-char 0) (code-char 0))
                  (smtp:decode-base64-utf-8 response))))

(define-test xoauth2-response ()
  (let ((ctrl-a (code-char 1)))
    (assert-equal (format nil "user=someone@example.com~cauth=Bearer token123~c~c"
                          ctrl-a ctrl-a ctrl-a)
                  (smtp:decode-base64-utf-8
                   (smtp:xoauth2-response
                    (smtp:parse-credentials '(:xoauth2 "someone@example.com" "token123")))))))

(define-test credentials-forms ()
  (let ((credentials (smtp:parse-credentials '("user" "secret"))))
    (assert-false (smtp:credentials-mechanism credentials))
    (assert-equal "user" (smtp:credentials-user credentials)))
  (assert-eq :login (smtp:credentials-mechanism (smtp:parse-credentials '(:login "u" "p"))))
  (assert-error 'type-error (smtp:parse-credentials "user")))

(define-test credentials-never-print-their-secret ()
  (assert-false (search "hunter2" (prin1-to-string (smtp:parse-credentials '("u" "hunter2"))))))

(define-test mechanism-choice ()
  (let ((automatic (smtp:parse-credentials '("u" "p"))))
    (assert-eq :plain (smtp:choose-mechanism automatic '("LOGIN" "PLAIN")))
    (assert-eq :login (smtp:choose-mechanism automatic '("login" "CRAM-MD5")))
    (assert-error 'smtp:mechanism-unsupported (smtp:choose-mechanism automatic '("CRAM-MD5"))))
  (let ((token (smtp:parse-credentials '(:xoauth2 "u" "t"))))
    (assert-eq :xoauth2 (smtp:choose-mechanism token '("PLAIN" "XOAUTH2")))
    (assert-error 'smtp:mechanism-unsupported (smtp:choose-mechanism token '("PLAIN")))))
