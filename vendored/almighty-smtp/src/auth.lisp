(defpackage #:almighty-smtp/auth
  (:use #:cl #:almighty-smtp/conditions)
  (:export #:credentials #:credentials-mechanism #:credentials-user #:credentials-secret
           #:parse-credentials #:choose-mechanism
           #:plain-response #:xoauth2-response #:base64-utf-8 #:decode-base64-utf-8))

(in-package #:almighty-smtp/auth)

;;;; Credentials and the strings SMTP AUTH sends (RFC 4954).
;;;
;;; Three mechanisms: PLAIN (RFC 4616), LOGIN, and XOAUTH2, which sends an
;;; OAuth 2.0 access token in place of a password. Getting and refreshing
;;; the token is the caller's job.

(defstruct (credentials (:constructor make-credentials (mechanism user secret)))
  "A user name, and a password or access token. MECHANISM is :PLAIN, :LOGIN,
:XOAUTH2, or NIL to use the best one the server offers."
  (mechanism nil :type (member nil :plain :login :xoauth2))
  (user "" :type string)
  (secret "" :type string))

(defmethod print-object ((credentials credentials) stream)
  ;; Never print the secret, even in a backtrace.
  (print-unreadable-object (credentials stream :type t)
    (format stream "~@[~a ~]~s" (credentials-mechanism credentials)
            (credentials-user credentials))))

(defun parse-credentials (spec)
  "Turn SPEC into CREDENTIALS. SPEC is (USER PASSWORD), (:PLAIN USER PASSWORD),
(:LOGIN USER PASSWORD) or (:XOAUTH2 USER ACCESS-TOKEN)."
  (cond ((typep spec 'credentials) spec)
        ((and (consp spec) (member (first spec) '(:plain :login :xoauth2)))
         (destructuring-bind (mechanism user secret) spec
           (make-credentials mechanism user secret)))
        ((consp spec)
         (destructuring-bind (user secret) spec
           (make-credentials nil user secret)))
        (t (error 'type-error :datum spec
                              :expected-type '(or credentials cons)))))

(defun choose-mechanism (credentials offered)
  "The mechanism to use for CREDENTIALS, given OFFERED, the mechanism names
the server listed after AUTH. Signal MECHANISM-UNSUPPORTED if none fits."
  (let ((offered (mapcar #'string-upcase offered))
        (wanted (credentials-mechanism credentials)))
    (flet ((offeredp (mechanism) (member (symbol-name mechanism) offered
                                         :test #'string=)))
      (or (if wanted
              (and (offeredp wanted) wanted)
              (find-if #'offeredp '(:plain :login)))
          (error 'mechanism-unsupported :mechanism wanted :offered offered)))))

(defun base64-utf-8 (string)
  "STRING encoded as UTF-8, then as base64."
  (cl-base64:usb8-array-to-base64-string
   (babel:string-to-octets string :encoding :utf-8)))

(defun decode-base64-utf-8 (string)
  "The inverse of BASE64-UTF-8. Returns NIL if STRING isn't base64."
  (ignore-errors
   (babel:octets-to-string (cl-base64:base64-string-to-usb8-array string)
                           :encoding :utf-8 :errorp nil)))

(defun plain-response (credentials)
  "The PLAIN initial response: no authorization identity, then the user and
the password, each after a NUL."
  (base64-utf-8 (format nil "~c~a~c~a" (code-char 0) (credentials-user credentials)
                        (code-char 0) (credentials-secret credentials))))

(defun xoauth2-response (credentials)
  "The XOAUTH2 initial response: user=USER^Aauth=Bearer TOKEN^A^A, where ^A is
the octet 1."
  (let ((ctrl-a (code-char 1)))
    (base64-utf-8 (format nil "user=~a~cauth=Bearer ~a~c~c"
                          (credentials-user credentials) ctrl-a
                          (credentials-secret credentials) ctrl-a ctrl-a))))
