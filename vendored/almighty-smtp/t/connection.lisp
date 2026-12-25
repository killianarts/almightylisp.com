(defpackage #:almighty-smtp/t/connection
  (:use #:cl #:lisp-unit2 #:almighty-smtp/t/server)
  (:local-nicknames (#:smtp #:almighty-smtp)))

(in-package #:almighty-smtp/t/connection)

;;;; The handshake, TLS, authentication and timeouts, against a fake server.

(defun connect (port &rest options)
  "Open a connection to the fake server on PORT, and close it again. Return
the connection, or the SMTP-ERROR it signalled."
  (handler-case
      ;; OPTIONS first: of two equal keywords, the first one counts.
      (let ((connection (apply #'smtp:open-connection "localhost"
                               (append options (list :port port
                                                     :local-hostname "client.test"
                                                     :timeout 5)))))
        (smtp:close-connection connection)
        connection)
    (smtp:smtp-error (condition) condition)))

(defun ca ()
  (certificate "ca.pem"))

(define-test plain-handshake ()
  (multiple-value-bind (connection server)
      (fake-session (server (greet-client server "SIZE 1000" "8BITMIME") (drain server))
                    (port (connect port :security :none)))
    (assert-typep 'smtp:smtp-connection connection)
    (assert-equal '("1000") (smtp:connection-extension connection "size"))
    (assert-true (nth-value 1 (smtp:connection-extension connection "8BITMIME")))
    (assert-false (nth-value 1 (smtp:connection-extension connection "SMTPUTF8")))
    (assert-false (smtp:connection-open-p connection))
    (assert-equal '("EHLO client.test" "QUIT") (received server))))

(define-test helo-when-ehlo-is-refused ()
  (multiple-value-bind (connection server)
      (fake-session (server (say server "220 old.test")
                            (expect server "EHLO")
                            (say server "502 what?")
                            (expect server "HELO client.test")
                            (say server "250 old.test")
                            (drain server))
                    (port (connect port :security :none)))
    (assert-typep 'smtp:smtp-connection connection)
    (assert-false (smtp:connection-extensions connection))
    (assert-equal '("EHLO client.test" "HELO client.test" "QUIT") (received server))))

(define-test a-refused-greeting ()
  (let ((result (fake-session (server (say server "554 go away") (drain server))
                              (port (connect port :security :none)))))
    (assert-typep 'smtp:smtp-reply-error result)
    (assert-eql 554 (smtp:reply-code (smtp:smtp-reply-error-reply result)))))

(defun starttls-script (server &key (certificate "localhost"))
  (greet-client server "STARTTLS" "SIZE 10")
  (expect server "STARTTLS")
  (say server "220 go ahead")
  (serve-tls server certificate)
  (greet-client-again server)
  (drain server))

(defun greet-client-again (server)
  (expect server "EHLO client.test")
  (say server "250-fake.test" "250-SIZE 2000" "250 AUTH PLAIN LOGIN XOAUTH2"))

(define-test starttls-and-ehlo-again ()
  (multiple-value-bind (connection server)
      (fake-session (server (starttls-script server))
                    (port (connect port :ca-file (ca))))
    (assert-typep 'smtp:smtp-connection connection)
    (assert-true (smtp:connection-tls-p connection))
    ;; Only what the server offered after STARTTLS counts.
    (assert-equal '("2000") (smtp:connection-extension connection "SIZE"))
    (assert-false (nth-value 1 (smtp:connection-extension connection "STARTTLS")))
    (assert-equal '("EHLO client.test" "STARTTLS" "EHLO client.test" "QUIT")
                  (received server))))

(define-test starttls-required ()
  (assert-typep 'smtp:starttls-unsupported
                (fake-session (server (greet-client server "SIZE 10") (drain server))
                              (port (connect port :ca-file (ca))))))

(define-test a-certificate-for-another-name-is-refused ()
  (assert-typep 'smtp:smtp-tls-error
                (fake-session (server (ignore-errors (starttls-script server :certificate "other")))
                              (port (connect port :ca-file (ca))))))

(define-test an-untrusted-certificate-is-refused ()
  ;; Without CA-FILE, the system's certificates don't include the test CA.
  (assert-typep 'smtp:smtp-tls-error
                (fake-session (server (ignore-errors (starttls-script server)))
                              (port (connect port)))))

(define-test verify-nil-accepts-any-certificate ()
  (let ((connection (fake-session (server (starttls-script server :certificate "other"))
                                  (port (connect port :verify nil)))))
    (assert-typep 'smtp:smtp-connection connection)
    (assert-true (smtp:connection-tls-p connection))))

(define-test implicit-tls ()
  (multiple-value-bind (connection server)
      (fake-session (server (serve-tls server)
                            (greet-client server "SIZE 10")
                            (drain server))
                    (port (connect port :security :tls :ca-file (ca))))
    (assert-true (smtp:connection-tls-p connection))
    (assert-equal '("EHLO client.test" "QUIT") (received server))))

;;; Authentication

(defun auth-script (server &rest exchange)
  "STARTTLS, then hear and answer each pair in EXCHANGE: a prefix the client
must send, and the lines to answer with."
  (greet-client server "STARTTLS")
  (expect server "STARTTLS")
  (say server "220 go ahead")
  (serve-tls server)
  (greet-client-again server)
  (loop for (prefix answer) on exchange by #'cddr
        do (expect server prefix)
           (apply #'say server (if (listp answer) answer (list answer))))
  (drain server))

(define-test auth-plain ()
  (multiple-value-bind (connection server)
      (fake-session (server (auth-script server "AUTH PLAIN AHRpbQB0YW5zdGFhZnRhbnN0YWFm"
                                         "235 welcome"))
                    (port (connect port :ca-file (ca)
                                        :credentials '("tim" "tanstaaftanstaaf"))))
    (assert-typep 'smtp:smtp-connection connection)
    (assert-true (member "AUTH PLAIN AHRpbQB0YW5zdGFhZnRhbnN0YWFm" (received server)
                         :test #'string=))))

(define-test auth-login ()
  (let ((connection
          (fake-session (server (auth-script server
                                             "AUTH LOGIN" "334 VXNlcm5hbWU6"
                                             (smtp:base64-utf-8 "tim") "334 UGFzc3dvcmQ6"
                                             (smtp:base64-utf-8 "secret") "235 welcome"))
                        (port (connect port :ca-file (ca)
                                            :credentials '(:login "tim" "secret"))))))
    (assert-typep 'smtp:smtp-connection connection)))

(define-test auth-rejected ()
  (let ((result (fake-session (server (auth-script server "AUTH PLAIN" "535 5.7.8 no"))
                              (port (connect port :ca-file (ca) :credentials '("tim" "wrong"))))))
    (assert-typep 'smtp:authentication-failed result)
    (assert-eql 535 (smtp:reply-code (smtp:smtp-reply-error-reply result)))
    ;; The error names the command, never the credentials.
    (assert-false (search (smtp:plain-response (smtp:parse-credentials '("tim" "wrong")))
                          (princ-to-string result)))))

(define-test xoauth2-failure-details ()
  (let* ((detail "{\"status\":\"401\",\"schemes\":\"bearer\"}")
         (result (fake-session (server (auth-script server
                                                    "AUTH XOAUTH2"
                                                    (format nil "334 ~a" (smtp:base64-utf-8 detail))
                                                    "" "535 5.7.8 rejected"))
                               (port (connect port :ca-file (ca)
                                                   :credentials '(:xoauth2 "u@test" "expired"))))))
    (assert-typep 'smtp:authentication-failed result)
    (assert-equal (list "5.7.8 rejected" detail)
                  (smtp:reply-lines (smtp:smtp-reply-error-reply result)))))

(define-test no-credentials-without-tls ()
  (multiple-value-bind (result server)
      (fake-session (server (greet-client server "AUTH PLAIN") (drain server))
                    (port (connect port :security :none :credentials '("tim" "secret"))))
    (assert-typep 'smtp:insecure-authentication result)
    (assert-false (find "AUTH" (received server) :test #'search))))

(define-test insecure-authentication-when-allowed ()
  (flet ((script (server)
           (greet-client server "AUTH PLAIN")
           (expect server "AUTH PLAIN")
           (say server "235 ok")
           (drain server)))
    (assert-typep 'smtp:smtp-connection
                  (fake-session (server (script server))
                                (port (connect port :security :none :allow-insecure-auth t
                                                    :credentials '("tim" "secret")))))
    (assert-typep 'smtp:smtp-connection
                  (fake-session (server (script server))
                                ;; Not through CONNECT: its handler would catch the
                                ;; condition before this one could take the restart.
                                (port (handler-bind ((smtp:insecure-authentication
                                                       (lambda (condition)
                                                         (declare (ignore condition))
                                                         (invoke-restart 'smtp:authenticate-anyway))))
                                        (let ((connection (smtp:open-connection
                                                           "localhost" :port port :security :none
                                                                       :local-hostname "client.test"
                                                                       :credentials '("tim" "secret"))))
                                          (smtp:close-connection connection)
                                          connection)))))))

(define-test no-common-mechanism ()
  (assert-typep 'smtp:mechanism-unsupported
                (fake-session (server (greet-client server "AUTH CRAM-MD5") (drain server))
                              (port (connect port :security :none :allow-insecure-auth t
                                                  :credentials '("tim" "secret"))))))

;;; Timeouts and broken servers

(define-test a-silent-server-times-out ()
  (let ((seconds nil))
    (let ((result (fake-session (server (pause 3))
                                (port (let ((start (get-internal-real-time)))
                                        (prog1 (connect port :security :none :timeout 1)
                                          (setf seconds (/ (- (get-internal-real-time) start)
                                                           internal-time-units-per-second))))))))
      (assert-typep 'smtp:smtp-timeout result)
      (assert-true (< seconds 2) seconds))))

(define-test a-silent-server-times-out-inside-tls ()
  ;; The read after STARTTLS goes through cl+ssl, not the plain socket.
  (let ((result (fake-session (server (greet-client server "STARTTLS")
                                      (expect server "STARTTLS")
                                      (say server "220 go ahead")
                                      (serve-tls server)
                                      (expect server "EHLO")
                                      (pause 3))
                              (port (connect port :ca-file (ca) :timeout 1)))))
    (assert-typep 'smtp:smtp-timeout result)))

(define-test a-malformed-greeting ()
  (assert-typep 'smtp:smtp-protocol-error
                (fake-session (server (say server "hello there") (drain server))
                              (port (connect port :security :none)))))

(define-test a-hang-up-mid-reply ()
  (assert-typep 'smtp:smtp-connection-error
                (fake-session (server (say server "220-still talking"))
                              (port (connect port :security :none)))))

(define-test nothing-listening ()
  ;; Port 1 on loopback has no server.
  (assert-typep 'smtp:smtp-connection-error
                (handler-case (smtp:open-connection "127.0.0.1" :port 1 :security :none
                                                                :connect-timeout 2)
                  (smtp:smtp-error (condition) condition))))
