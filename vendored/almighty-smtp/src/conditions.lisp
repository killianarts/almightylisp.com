(defpackage #:almighty-smtp/conditions
  (:use #:cl)
  (:export #:smtp-error #:smtp-error-host
           #:smtp-connection-error #:smtp-connection-error-cause
           #:smtp-timeout
           #:smtp-tls-error #:smtp-tls-error-cause
           #:smtp-protocol-error #:smtp-protocol-error-text
           #:smtp-reply-error #:smtp-reply-error-command #:smtp-reply-error-reply
           #:sender-refused
           #:recipients-refused #:recipients-refused-recipients
           #:message-refused
           #:authentication-failed
           #:starttls-unsupported
           #:extension-unsupported #:extension-unsupported-extension
           #:mechanism-unsupported #:mechanism-unsupported-mechanism
           #:mechanism-unsupported-offered
           #:insecure-authentication
           #:message-too-large #:message-too-large-size #:message-too-large-limit
           #:invalid-address #:invalid-address-address #:invalid-address-reason
           #:authenticate-anyway))

(in-package #:almighty-smtp/conditions)

;;;; What goes wrong when you send mail.
;;;
;;; Every condition here is an SMTP-ERROR, so one handler catches them
;;; all. The subclasses say what went wrong: the network, the server's
;;; reply, TLS, or a request this library refuses to make.

(define-condition smtp-error (error)
  ((host :initarg :host :initform nil :reader smtp-error-host))
  (:documentation "The base class of every error almighty-smtp signals."))

(define-condition smtp-connection-error (smtp-error)
  ((cause :initarg :cause :initform nil :reader smtp-connection-error-cause))
  (:report (lambda (condition stream)
             (format stream "Could not talk to the SMTP server ~@[~a~]~@[: ~a~]"
                     (smtp-error-host condition)
                     (smtp-connection-error-cause condition))))
  (:documentation "The connection failed, or the server closed it."))

(define-condition smtp-timeout (smtp-connection-error)
  ()
  (:report (lambda (condition stream)
             (format stream "The SMTP server ~@[~a ~]did not answer in time."
                     (smtp-error-host condition))))
  (:documentation "The server took longer than the connection's timeout."))

(define-condition smtp-tls-error (smtp-error)
  ((cause :initarg :cause :initform nil :reader smtp-tls-error-cause))
  (:report (lambda (condition stream)
             (format stream "TLS with the SMTP server ~@[~a ~]failed~@[: ~a~]"
                     (smtp-error-host condition)
                     (smtp-tls-error-cause condition))))
  (:documentation "The TLS handshake failed, or the server's certificate
didn't verify."))

(define-condition smtp-protocol-error (smtp-error)
  ((text :initarg :text :reader smtp-protocol-error-text))
  (:report (lambda (condition stream)
             (format stream "The SMTP server ~@[~a ~]sent a malformed reply: ~s"
                     (smtp-error-host condition)
                     (smtp-protocol-error-text condition))))
  (:documentation "The server sent something that isn't an SMTP reply."))

(define-condition smtp-reply-error (smtp-error)
  ((command :initarg :command :initform nil :reader smtp-reply-error-command)
   (reply :initarg :reply :reader smtp-reply-error-reply))
  (:report (lambda (condition stream)
             (let ((reply (smtp-reply-error-reply condition)))
               (format stream "The SMTP server ~@[~a ~]refused ~:[the connection~;~:*~a~]: ~a"
                       (smtp-error-host condition)
                       (smtp-reply-error-command condition)
                       reply))))
  (:documentation "The server answered with a code the command didn't expect.
SMTP-REPLY-ERROR-REPLY holds the reply."))

(define-condition sender-refused (smtp-reply-error) ()
  (:documentation "The server refused the envelope sender (MAIL FROM)."))

(define-condition recipients-refused (smtp-reply-error)
  ((recipients :initarg :recipients :reader recipients-refused-recipients))
  (:report (lambda (condition stream)
             (format stream "The SMTP server ~@[~a ~]refused every recipient:~{ ~a~^,~}"
                     (smtp-error-host condition)
                     (mapcar #'car (recipients-refused-recipients condition)))))
  (:documentation "The server refused every recipient (RCPT TO).
RECIPIENTS-REFUSED-RECIPIENTS is a list of (address . reply)."))

(define-condition message-refused (smtp-reply-error) ()
  (:documentation "The server refused the message itself (DATA)."))

(define-condition authentication-failed (smtp-reply-error) ()
  (:documentation "The server rejected the credentials."))

(define-condition starttls-unsupported (smtp-error) ()
  (:report (lambda (condition stream)
             (format stream "The SMTP server ~@[~a ~]does not offer STARTTLS."
                     (smtp-error-host condition))))
  (:documentation "STARTTLS was asked for, and the server doesn't offer it."))

(define-condition extension-unsupported (smtp-error)
  ((extension :initarg :extension :reader extension-unsupported-extension))
  (:report (lambda (condition stream)
             (format stream "The message needs the ~a extension, and the SMTP server ~@[~a ~]does not offer it."
                     (extension-unsupported-extension condition)
                     (smtp-error-host condition))))
  (:documentation "The message needs an extension, such as SMTPUTF8 or
8BITMIME, that the server doesn't offer."))

(define-condition mechanism-unsupported (smtp-error)
  ((mechanism :initarg :mechanism :initform nil :reader mechanism-unsupported-mechanism)
   (offered :initarg :offered :initform nil :reader mechanism-unsupported-offered))
  (:report (lambda (condition stream)
             (format stream "The SMTP server ~@[~a ~]offers ~:[no authentication~;~:*~{~a~^, ~}~]~@[, not ~a~]."
                     (smtp-error-host condition)
                     (mechanism-unsupported-offered condition)
                     (mechanism-unsupported-mechanism condition))))
  (:documentation "The server offers no authentication mechanism this
library can use, or not the one asked for."))

(define-condition insecure-authentication (smtp-error) ()
  (:report (lambda (condition stream)
             (format stream "Refusing to send credentials to ~@[~a ~]without TLS. ~
Use :SECURITY :STARTTLS or :TLS, or pass :ALLOW-INSECURE-AUTH T."
                     (smtp-error-host condition))))
  (:documentation "Credentials would cross the network unencrypted. The
AUTHENTICATE-ANYWAY restart sends them all the same."))

(define-condition message-too-large (smtp-error)
  ((size :initarg :size :reader message-too-large-size)
   (limit :initarg :limit :reader message-too-large-limit))
  (:report (lambda (condition stream)
             (format stream "The message is ~:d bytes; the SMTP server ~@[~a ~]accepts at most ~:d."
                     (message-too-large-size condition)
                     (smtp-error-host condition)
                     (message-too-large-limit condition))))
  (:documentation "The message is larger than the server's SIZE limit."))

(define-condition invalid-address (smtp-error)
  ((address :initarg :address :reader invalid-address-address)
   (reason :initarg :reason :reader invalid-address-reason))
  (:report (lambda (condition stream)
             (format stream "Invalid envelope address ~s: ~a"
                     (invalid-address-address condition)
                     (invalid-address-reason condition))))
  (:documentation "An envelope address can't be sent, for example because it
contains a line break."))
