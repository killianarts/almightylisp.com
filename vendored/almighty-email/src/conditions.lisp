(defpackage #:almighty-email/conditions
  (:use #:cl)
  (:export #:email-error
           #:header-invalid #:header-invalid-name #:header-invalid-value #:header-invalid-reason
           #:address-invalid #:address-invalid-text #:address-invalid-reason
           #:message-invalid #:message-invalid-reason))

(in-package #:almighty-email/conditions)

;;;; What goes wrong when you build a message. Every condition here is an
;;;; EMAIL-ERROR, so one handler catches them all.

(define-condition email-error (error) ()
  (:documentation "The base class of every error almighty-email signals."))

(define-condition header-invalid (email-error)
  ((name :initarg :name :reader header-invalid-name)
   (value :initarg :value :initform nil :reader header-invalid-value)
   (reason :initarg :reason :reader header-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "Invalid ~a header: ~a"
                     (header-invalid-name condition)
                     (header-invalid-reason condition))))
  (:documentation "A header's name or value can't be written, for example
because the value contains a line break. A line break could add headers of
its own, such as Bcc."))

(define-condition address-invalid (email-error)
  ((text :initarg :text :reader address-invalid-text)
   (reason :initarg :reason :reader address-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "Invalid email address ~s: ~a"
                     (address-invalid-text condition)
                     (address-invalid-reason condition))))
  (:documentation "An email address can't be parsed or written."))

(define-condition message-invalid (email-error)
  ((reason :initarg :reason :reader message-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "The message can't be written: ~a"
                     (message-invalid-reason condition))))
  (:documentation "The message as a whole can't be written, for example
because it has no From address."))
