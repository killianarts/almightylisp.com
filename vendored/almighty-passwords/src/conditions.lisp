(defpackage #:almighty-passwords/conditions
  (:use #:cl)
  (:export #:password-error
           #:password-too-long-error #:password-too-long-error-length
           #:password-too-long-error-limit
           #:invalid-parameter-error #:invalid-parameter-error-parameter
           #:invalid-parameter-error-value #:invalid-parameter-error-minimum
           #:invalid-parameter-error-maximum))

(in-package #:almighty-passwords/conditions)

;;;; What goes wrong when you hash a password.
;;;
;;; Hashing signals these conditions, because a bad argument there is a
;;; mistake in your program. Checking a password never signals them: it
;;; answers NIL, so a damaged hash can't sign anyone in.

(define-condition password-error (error)
  ()
  (:documentation "The base class of every error almighty-passwords signals."))

(define-condition password-too-long-error (password-error)
  ((length :initarg :length :reader password-too-long-error-length)
   (limit :initarg :limit :reader password-too-long-error-limit))
  (:report (lambda (condition stream)
             (format stream "A password may have at most ~D characters, not ~D."
                     (password-too-long-error-limit condition)
                     (password-too-long-error-length condition))))
  (:documentation "The password has more characters than *MAX-PASSWORD-LENGTH* allows."))

(define-condition invalid-parameter-error (password-error)
  ((parameter :initarg :parameter :reader invalid-parameter-error-parameter)
   (value :initarg :value :reader invalid-parameter-error-value)
   (minimum :initarg :minimum :reader invalid-parameter-error-minimum)
   (maximum :initarg :maximum :reader invalid-parameter-error-maximum))
  (:report (lambda (condition stream)
             (format stream "~(~A~) must be an integer from ~D to ~D, not ~S."
                     (invalid-parameter-error-parameter condition)
                     (invalid-parameter-error-minimum condition)
                     (invalid-parameter-error-maximum condition)
                     (invalid-parameter-error-value condition))))
  (:documentation "A hashing parameter is not an integer in its allowed range."))
