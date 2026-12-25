(defpackage #:almighty-email/policy
  (:use #:cl)
  (:export #:policy #:make-policy #:policy-line-ending #:policy-max-line-length
           #:policy-utf-8-p #:policy-newline
           #:*smtp-policy* #:*smtputf8-policy* #:*display-policy* #:*policy*))

(in-package #:almighty-email/policy)

;;;; A policy decides how a message is written, not what it says: its line
;;;; endings, how long its header lines may grow, and whether headers may
;;;; hold raw UTF-8.

(defstruct policy
  "How to write a message.

LINE-ENDING is :CRLF, as SMTP requires, or :LF, for files and display.
MAX-LINE-LENGTH is where header lines fold; RFC 5322 recommends 78.
UTF-8-P true writes non-ASCII headers and addresses as raw UTF-8. Send such
a message only to a server that offers SMTPUTF8."
  (line-ending :crlf :type (member :crlf :lf))
  (max-line-length 78 :type (integer 20 998))
  (utf-8-p nil :type boolean))

(defun policy-newline (policy)
  "The policy's line ending, as a string."
  (ecase (policy-line-ending policy)
    (:crlf (coerce '(#\Return #\Newline) 'string))
    (:lf (string #\Newline))))

(defparameter *smtp-policy* (make-policy)
  "For sending: CRLF line endings, and only ASCII in headers.")

(defparameter *smtputf8-policy* (make-policy :utf-8-p t)
  "For sending to a server that offers SMTPUTF8: CRLF line endings, and raw
UTF-8 in headers and addresses.")

(defparameter *display-policy* (make-policy :line-ending :lf)
  "For files, logs and the REPL: LF line endings, and only ASCII in headers.")

(defvar *policy* *smtp-policy*
  "The policy used when none is given.")
