(defpackage #:almighty-smtp/send
  (:use #:cl
        #:almighty-smtp/conditions
        #:almighty-smtp/wire
        #:almighty-smtp/data
        #:almighty-smtp/connection)
  (:export #:send-message #:check-envelope-address))

(in-package #:almighty-smtp/send)

;;;; Sending one finished message over an open connection.
;;;
;;; The message arrives already built, as a string or octets: headers, a
;;; blank line, then the body. This library doesn't build messages; it
;;; carries them.

(defun check-envelope-address (address &key (allow-empty nil))
  "Signal INVALID-ADDRESS unless ADDRESS can go between < and > in MAIL FROM
or RCPT TO. The empty address, for bounces, passes when ALLOW-EMPTY is true."
  (flet ((invalid (reason)
           (error 'invalid-address :address address :reason reason)))
    (unless (stringp address)
      (invalid "it is not a string"))
    (cond ((string= address "")
           (unless allow-empty (invalid "it is empty")))
          ((find-if (lambda (char) (or (char< char #\Space) (char= char (code-char 127))))
                    address)
           (invalid "it contains a control character or line break"))
          ((find-if (lambda (char) (find char "<> ")) address)
           (invalid "it contains a space, < or >"))
          ((not (find #\@ address))
           (invalid "it has no @")))
    address))

(defun mail-parameters (connection octets smtputf8 addresses)
  "The parameters for MAIL FROM, after checking the server supports what the
message needs."
  (let ((host (connection-host connection))
        (parameters '()))
    (flet ((require-extension (name)
             (unless (nth-value 1 (connection-extension connection name))
               (error 'extension-unsupported :host host :extension name))))
      (multiple-value-bind (size offeredp) (connection-extension connection "SIZE")
        (when offeredp
          (let ((limit (and size (parse-integer (first size) :junk-allowed t))))
            (when (and limit (plusp limit) (> (length octets) limit))
              (error 'message-too-large :host host :size (length octets) :limit limit))
            (push (format nil "SIZE=~d" (length octets)) parameters))))
      (when (or smtputf8 (notevery #'ascii-string-p addresses))
        (require-extension "SMTPUTF8")
        (push "SMTPUTF8" parameters))
      (when (eight-bit-p octets)
        (require-extension "8BITMIME")
        (push "BODY=8BITMIME" parameters)))
    (nreverse parameters)))

(defun send-message (connection from recipients message &key smtputf8)
  "Send MESSAGE from FROM to RECIPIENTS over CONNECTION.

FROM is the envelope sender, an address string; \"\" sends a bounce.
RECIPIENTS is a list of address strings. MESSAGE is the whole message, as a
string or an octet vector. Line endings needn't be CRLF.

SMTPUTF8 true asks for SMTPUTF8 even when every address is ASCII, as a
message with UTF-8 headers needs. A non-ASCII address asks for it anyway.

Return the recipients the server refused, as a list of (ADDRESS . REPLY), and
the server's final reply. If it refuses every recipient, signal
RECIPIENTS-REFUSED instead."
  (check-envelope-address from :allow-empty t)
  (when (null recipients)
    (error 'invalid-address :address recipients :reason "there are no recipients"))
  (mapc #'check-envelope-address recipients)
  (let* ((octets (prepare-data message))
         (parameters (mail-parameters connection octets smtputf8 (cons from recipients)))
         (started nil))
    (handler-bind ((smtp-reply-error
                     (lambda (condition)
                       (declare (ignore condition))
                       ;; Leave the connection clean for the next message.
                       (when started
                         (ignore-errors (exchange connection "RSET"))))))
      (setf started t)
      (command connection (format nil "MAIL FROM:<~a>~{ ~a~}" from parameters)
               :condition 'sender-refused)
      (let ((refused '()))
        (dolist (recipient recipients)
          (let ((reply (exchange connection (format nil "RCPT TO:<~a>" recipient))))
            (unless (member (reply-code reply) '(250 251))
              (push (cons recipient reply) refused))))
        (setf refused (nreverse refused))
        (when (= (length refused) (length recipients))
          (error 'recipients-refused :host (connection-host connection)
                                     :command "RCPT TO"
                                     :reply (cdr (first refused))
                                     :recipients refused))
        (command connection "DATA" :expect '(354) :condition 'message-refused)
        (let ((reply (exchange-octets connection octets)))
          (unless (= 250 (reply-code reply))
            (error 'message-refused :host (connection-host connection)
                                    :command "the message" :reply reply))
          (values refused reply))))))
