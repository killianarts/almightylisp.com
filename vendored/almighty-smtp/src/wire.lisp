(defpackage #:almighty-smtp/wire
  (:use #:cl #:almighty-smtp/conditions)
  (:export #:reply #:make-reply #:reply-code #:reply-lines #:reply-text
           #:reply-class #:positive-reply-p
           #:parse-reply-line #:read-reply #:write-line-octets #:read-line-octets
           #:*transcript* #:*maximum-line-length*
           #:call-with-timeout #:with-timeout))

(in-package #:almighty-smtp/wire)

;;;; The wire: lines of octets ending in CRLF, and replies made of them.
;;;
;;; Everything is read and written as (UNSIGNED-BYTE 8), over a plain
;;; socket or a TLS stream alike. Text is UTF-8.

(defvar *transcript* nil
  "When a character stream, every line sent and received is written to it,
prefixed with C: or S:. Credentials are never written.")

(defvar *maximum-line-length* 8192
  "The longest reply line accepted, in octets. RFC 5321 allows 512; servers
sometimes send more.")

;;; Replies

(defstruct (reply (:constructor make-reply (code lines)))
  "A server reply: a three-digit CODE and its text, one string per line."
  (code 0 :type (integer 0 999))
  (lines '() :type list))

(defun reply-text (reply)
  "The reply's lines, joined with newlines."
  (format nil "~{~a~^~%~}" (reply-lines reply)))

(defun reply-class (reply)
  "The reply code's first digit: 2 for success, 3 for more input, 4 for a
temporary failure, 5 for a permanent one."
  (floor (reply-code reply) 100))

(defun positive-reply-p (reply)
  (<= 2 (reply-class reply) 3))

(defmethod print-object ((reply reply) stream)
  (if *print-escape*
      (print-unreadable-object (reply stream :type t)
        (format stream "~d ~a" (reply-code reply) (first (reply-lines reply))))
      (format stream "~d ~{~a~^ / ~}" (reply-code reply) (reply-lines reply))))

(defun parse-reply-line (line)
  "Parse one reply LINE. Return its code, whether more lines follow, and its
text. Signal SMTP-PROTOCOL-ERROR if LINE isn't a reply line."
  (let ((length (length line)))
    (unless (and (>= length 3)
                 (every #'digit-char-p (subseq line 0 3))
                 (char<= #\2 (char line 0) #\5)
                 (or (= length 3)
                     (member (char line 3) '(#\Space #\-))))
      (error 'smtp-protocol-error :text line))
    (values (parse-integer line :end 3)
            (and (> length 3) (char= (char line 3) #\-))
            (if (> length 4) (subseq line 4) ""))))

;;; Lines

(defun write-line-octets (stream line &key (show line))
  "Write LINE, a string, to STREAM as UTF-8 followed by CRLF, and flush.
SHOW is what the transcript records in its place."
  (when *transcript*
    (format *transcript* "C: ~a~%" show))
  (write-sequence (babel:string-to-octets line :encoding :utf-8) stream)
  (write-byte 13 stream)
  (write-byte 10 stream)
  (force-output stream))

(defun read-line-octets (stream)
  "Read one line from STREAM, up to LF, and return it as a string without its
line ending. Signal SMTP-CONNECTION-ERROR at end of file and
SMTP-PROTOCOL-ERROR past *MAXIMUM-LINE-LENGTH*."
  (let ((octets (make-array 128 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          do (cond ((null byte)
                    (error 'smtp-connection-error
                           :cause "the server closed the connection"))
                   ((= byte 10)
                    (return))
                   ((>= (length octets) *maximum-line-length*)
                    (error 'smtp-protocol-error
                           :text (format nil "a line longer than ~d octets"
                                         *maximum-line-length*)))
                   (t (vector-push-extend byte octets))))
    (when (and (plusp (length octets))
               (= 13 (aref octets (1- (length octets)))))
      (decf (fill-pointer octets)))
    (babel:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                            :encoding :utf-8 :errorp nil)))

(defun read-reply (stream)
  "Read a whole reply, every line of it, from STREAM. Signal
SMTP-PROTOCOL-ERROR if its lines disagree about the code."
  (let ((code nil)
        (texts '()))
    (loop
      (let ((line (read-line-octets stream)))
        (when *transcript*
          (format *transcript* "S: ~a~%" line))
        (multiple-value-bind (line-code more text) (parse-reply-line line)
          (when (and code (/= code line-code))
            (error 'smtp-protocol-error :text line))
          (setf code line-code)
          (push text texts)
          (unless more
            (return (make-reply code (nreverse texts)))))))))

;;; Timeouts

(defun call-with-timeout (seconds function &key host)
  "Call FUNCTION. If SECONDS is a number and the call takes longer, signal
SMTP-TIMEOUT naming HOST. On SBCL, the deadline also covers reads and the
handshake inside TLS. Elsewhere, only the socket's own timeout applies."
  (if (null seconds)
      (funcall function)
      (handler-case
          #+sbcl (sb-sys:with-deadline (:seconds seconds)
                   (funcall function))
          #-sbcl (funcall function)
        #+sbcl (sb-sys:deadline-timeout () (error 'smtp-timeout :host host))
        #+sbcl (sb-sys:io-timeout () (error 'smtp-timeout :host host)))))

(defmacro with-timeout ((seconds &key host) &body body)
  "Run BODY, signalling SMTP-TIMEOUT if it takes longer than SECONDS."
  `(call-with-timeout ,seconds (lambda () ,@body) :host ,host))
