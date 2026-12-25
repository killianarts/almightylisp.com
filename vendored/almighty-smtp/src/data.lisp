(defpackage #:almighty-smtp/data
  (:use #:cl)
  (:export #:message-octets #:prepare-data #:eight-bit-p #:ascii-string-p))

(in-package #:almighty-smtp/data)

;;;; The message as the DATA command sends it.
;;;
;;; SMTP ends a message with a line holding one period. So every line of
;;; the message ends in CRLF, and a line that starts with a period gets a
;;; second one (RFC 5321, section 4.5.2). The receiving server removes it.

(defun message-octets (message)
  "MESSAGE as octets: a string is encoded as UTF-8; an octet vector is
returned as it is."
  (etypecase message
    (string (babel:string-to-octets message :encoding :utf-8))
    ((vector (unsigned-byte 8)) message)))

(defun eight-bit-p (octets)
  "Whether any octet in OCTETS is above 127."
  (some (lambda (octet) (> octet 127)) octets))

(defun ascii-string-p (string)
  (every (lambda (char) (< (char-code char) 128)) string))

(defun prepare-data (message)
  "Return MESSAGE, a string or octet vector, ready to send after DATA: every
line ending made CRLF, leading periods doubled, and the closing period line
added."
  (let* ((octets (message-octets message))
         (length (length octets))
         (out (make-array (+ length (floor length 32) 8)
                          :element-type '(unsigned-byte 8)
                          :adjustable t :fill-pointer 0))
         (line-start t))
    (flet ((emit (octet) (vector-push-extend octet out))
           (newline (out-vector)
             (vector-push-extend 13 out-vector)
             (vector-push-extend 10 out-vector)))
      (loop with i = 0
            while (< i length)
            do (let ((octet (aref octets i)))
                 (cond ((= octet 13)
                        ;; CR, alone or before LF: one line ending.
                        (newline out)
                        (setf line-start t)
                        (when (and (< (1+ i) length) (= 10 (aref octets (1+ i))))
                          (incf i)))
                       ((= octet 10)
                        (newline out)
                        (setf line-start t))
                       (t
                        (when (and line-start (= octet 46))
                          (emit 46))
                        (emit octet)
                        (setf line-start nil))))
               (incf i))
      (unless line-start
        (newline out))
      (emit 46)
      (newline out))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))
