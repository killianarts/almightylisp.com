(defpackage #:almighty-smtp/t/send
  (:use #:cl #:lisp-unit2 #:almighty-smtp/t/server)
  (:local-nicknames (#:smtp #:almighty-smtp)))

(in-package #:almighty-smtp/t/send)

;;;; Sending messages: the envelope, refusals, extensions and reuse.

(defparameter *message*
  (format nil "From: a@test~%To: b@test~%Subject: Hi~%~%.leading period~%Bye~%"))

(defun call-sending (extensions script client)
  "Run a fake server that offers EXTENSIONS, then plays SCRIPT. Call CLIENT
with an open connection. Return CLIENT's value, or the SMTP-ERROR it
signalled, and the peer."
  (call-with-fake-server
   (lambda (server)
     (apply #'greet-client server extensions)
     (funcall script server)
     (drain server))
   (lambda (port)
     (handler-case
         (smtp:with-connection (connection "localhost" :port port :security :none
                                                       :local-hostname "client.test"
                                                       :timeout 5)
           (funcall client connection))
       (smtp:smtp-error (condition) condition)))))

(defmacro sending ((&rest extensions) (server &body script) (connection &body client))
  `(call-sending (list ,@extensions)
                 (lambda (,server) (declare (ignorable ,server)) ,@script)
                 (lambda (,connection) ,@client)))

(defun accept-message (server &rest recipient-replies)
  "Accept MAIL FROM, answer each RCPT TO with the next of RECIPIENT-REPLIES,
then take the message and return it."
  (expect server "MAIL FROM:")
  (say server "250 ok")
  (dolist (reply recipient-replies)
    (expect server "RCPT TO:")
    (say server reply))
  (expect server "DATA")
  (say server "354 go on")
  (prog1 (hear-data server)
    (say server "250 2.0.0 queued as 42")))

(define-test a-message-is-sent ()
  (let ((data nil))
    (multiple-value-bind (refused server)
        (sending () (server (setf data (accept-message server "250 ok" "250 ok")))
                 (connection (smtp:send-message connection "a@test" '("b@test" "c@test")
                                                *message*)))
      (assert-equal '() refused)
      (assert-equal '("EHLO client.test" "MAIL FROM:<a@test>" "RCPT TO:<b@test>"
                      "RCPT TO:<c@test>" "DATA" "<data>" "QUIT")
                    (received server))
      ;; The server sees the period doubled; it removes the second one.
      (assert-equal (format nil "From: a@test~%To: b@test~%Subject: Hi~%~%..leading period~%Bye~%")
                    data))))

(define-test the-final-reply-is-returned ()
  (let ((reply (sending () (server (accept-message server "250 ok"))
                        (connection (nth-value 1 (smtp:send-message connection "a@test"
                                                                    '("b@test") *message*))))))
    (assert-equal '("2.0.0 queued as 42") (smtp:reply-lines reply))))

(define-test some-recipients-refused ()
  (let ((refused (sending () (server (accept-message server "550 no such user" "251 forwarded"))
                          (connection (smtp:send-message connection "a@test"
                                                         '("gone@test" "moved@test")
                                                         *message*)))))
    (assert-eql 1 (length refused))
    (assert-equal "gone@test" (car (first refused)))
    (assert-eql 550 (smtp:reply-code (cdr (first refused))))))

(define-test every-recipient-refused ()
  (multiple-value-bind (result server)
      (sending () (server (expect server "MAIL FROM:")
                          (say server "250 ok")
                          (expect server "RCPT TO:")
                          (say server "550 no")
                          (expect server "RSET")
                          (say server "250 reset"))
               (connection (smtp:send-message connection "a@test" '("gone@test") *message*)))
    (assert-typep 'smtp:recipients-refused result)
    (assert-equal '("gone@test") (mapcar #'car (smtp:recipients-refused-recipients result)))
    (assert-false (member "DATA" (received server) :test #'string=))))

(define-test the-sender-refused ()
  (multiple-value-bind (result server)
      (sending () (server (expect server "MAIL FROM:")
                          (say server "553 not you")
                          (expect server "RSET")
                          (say server "250 reset"))
               (connection (smtp:send-message connection "a@test" '("b@test") *message*)))
    (assert-typep 'smtp:sender-refused result)
    (assert-true (member "RSET" (received server) :test #'string=))))

(define-test the-message-refused ()
  (let ((result (sending () (server (expect server "MAIL FROM:")
                                    (say server "250 ok")
                                    (expect server "RCPT TO:")
                                    (say server "250 ok")
                                    (expect server "DATA")
                                    (say server "354 go on")
                                    (hear-data server)
                                    (say server "554 5.7.1 looks like spam")
                                    (expect server "RSET")
                                    (say server "250 reset"))
                         (connection (smtp:send-message connection "a@test" '("b@test")
                                                        *message*)))))
    (assert-typep 'smtp:message-refused result)
    (assert-eql 554 (smtp:reply-code (smtp:smtp-reply-error-reply result)))))

(define-test line-breaks-in-addresses-are-refused ()
  (multiple-value-bind (result server)
      (sending () (server)
               (connection (smtp:send-message connection "a@test"
                                              (list (format nil "b@test>~c~cRCPT TO:<c@test"
                                                            #\Return #\Newline))
                                              *message*)))
    (assert-typep 'smtp:invalid-address result)
    (assert-equal '("EHLO client.test" "QUIT") (received server))))

(define-test envelope-addresses ()
  (assert-equal "a@test" (smtp:check-envelope-address "a@test"))
  (assert-equal "" (smtp:check-envelope-address "" :allow-empty t))
  (dolist (address '("" "no-at-sign" "a b@test" "<a@test>" "a@test>"))
    (assert-error 'smtp:invalid-address (smtp:check-envelope-address address) address)))

(define-test size-is-declared-and-enforced ()
  (multiple-value-bind (refused server)
      (sending ("SIZE 1000") (server (accept-message server "250 ok"))
               (connection (smtp:send-message connection "a@test" '("b@test") *message*)))
    (assert-equal '() refused)
    (assert-true (search "SIZE=" (second (received server)))))
  (assert-typep 'smtp:message-too-large
                (sending ("SIZE 10") (server)
                         (connection (smtp:send-message connection "a@test" '("b@test")
                                                        *message*)))))

(define-test smtputf8-for-unicode-addresses ()
  (multiple-value-bind (refused server)
      (sending ("SMTPUTF8" "8BITMIME") (server (accept-message server "250 ok"))
               (connection (smtp:send-message connection "山田@例え.jp" '("b@test") *message*)))
    (assert-equal '() refused)
    (assert-equal "MAIL FROM:<山田@例え.jp> SMTPUTF8" (second (received server))))
  (assert-typep 'smtp:extension-unsupported
                (sending () (server)
                         (connection (smtp:send-message connection "山田@例え.jp" '("b@test")
                                                        *message*)))))

(define-test eight-bit-bodies-need-8bitmime ()
  (let ((message (format nil "Subject: x~%~%café~%")))
    (multiple-value-bind (refused server)
        (sending ("8BITMIME") (server (accept-message server "250 ok"))
                 (connection (smtp:send-message connection "a@test" '("b@test") message)))
      (assert-equal '() refused)
      (assert-equal "MAIL FROM:<a@test> BODY=8BITMIME" (second (received server))))
    (let ((result (sending () (server)
                           (connection (smtp:send-message connection "a@test" '("b@test")
                                                          message)))))
      (assert-typep 'smtp:extension-unsupported result)
      (assert-equal "8BITMIME" (smtp:extension-unsupported-extension result)))))

(define-test a-timeout-abandons-the-connection ()
  ;; A late reply must never answer a later command: after a timeout, the
  ;; connection is closed, not reused.
  (let ((state nil))
    (call-with-fake-server
     (lambda (server)
       (greet-client server)
       (expect server "MAIL FROM:") (say server "250 ok")
       (expect server "RCPT TO:") (say server "250 ok")
       (expect server "DATA") (say server "354 go on")
       (hear-data server)
       (pause 2)
       (ignore-errors (say server "250 too late")))
     (lambda (port)
       (let ((connection (smtp:open-connection "localhost" :port port :security :none
                                                           :local-hostname "client.test"
                                                           :data-timeout 1)))
         (unwind-protect
              (setf state (list (handler-case (smtp:send-message connection "a@test" '("b@test")
                                                                 *message*)
                                  (smtp:smtp-error (condition) condition))
                                (smtp:connection-open-p connection)
                                (smtp:connection-alive-p connection)))
           (smtp:close-connection connection)))))
    (destructuring-bind (result open alive) state
      (assert-typep 'smtp:smtp-timeout result)
      (assert-false open)
      (assert-false alive))))

(define-test many-messages-over-one-connection ()
  (multiple-value-bind (count server)
      (sending () (server (accept-message server "250 ok")
                          (accept-message server "250 ok")
                          (expect server "NOOP")
                          (say server "250 ok"))
               (connection (smtp:send-message connection "a@test" '("b@test") *message*)
                           (smtp:send-message connection "a@test" '("c@test") *message*)
                           (and (smtp:connection-alive-p connection) 2)))
    (assert-eql 2 count)
    (assert-eql 1 (count "EHLO client.test" (received server) :test #'string=))
    (assert-eql 2 (count "DATA" (received server) :test #'string=))
    (assert-eql 1 (count "QUIT" (received server) :test #'string=))))
