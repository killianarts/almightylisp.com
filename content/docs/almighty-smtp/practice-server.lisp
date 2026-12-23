;;;; A mail server for the snippets in these pages. It listens on this machine,
;;;; takes every message, keeps the last one, and delivers nothing.
;;;;
;;;; Pages load it from a hidden "# RUN:" line. Port 2525 speaks plain SMTP, and
;;;; 4465 speaks TLS with the test certificate in almighty-smtp's t/certs/.

(defvar *last-message* nil)

(defun say (stream line)
  (write-sequence (babel:string-to-octets line :encoding :utf-8) stream)
  (write-sequence #(13 10) stream)
  (force-output stream))

(defun serve-client (stream extensions)
  (flet ((hear () (almighty-smtp:read-line-octets stream)))
    (say stream "220 practice.test ready")
    (loop for line = (hear)
          for verb = (string-upcase (subseq line 0 (min 4 (length line))))
          do (cond ((string= verb "EHLO")
                    (loop for (extension . more) on (cons "practice.test" extensions)
                          do (say stream (format nil "250~:[ ~;-~]~a" more extension))))
                   ((search "gone@" line) (say stream "550 5.1.1 no such mailbox"))
                   ((and (search "busy@" line) (string= verb "RCPT"))
                    (say stream "451 4.3.0 try again later"))
                   ((string= verb "AUTH")
                    (say stream (if (search "AGFkYQBzZWNyZXQ=" line) ; ada, secret
                                    "235 2.7.0 accepted"
                                    "535 5.7.8 bad user name or password")))
                   ((string= verb "DATA")
                    (say stream "354 go on")
                    (setf *last-message*
                          (with-output-to-string (out)
                            (loop for text = (hear)
                                  until (string= text ".")
                                  do (write-line (if (uiop:string-prefix-p "." text)
                                                     (subseq text 1)
                                                     text)
                                                 out))))
                    (say stream "250 2.0.0 queued"))
                   ((string= verb "QUIT") (say stream "221 bye") (return))
                   (t (say stream "250 ok"))))))

(defun start-practice-server (port &key tls (extensions '("SIZE 20000" "8BITMIME" "AUTH PLAIN LOGIN")))
  (let ((listener (usocket:socket-listen "127.0.0.1" port :reuse-address t
                                                          :element-type '(unsigned-byte 8))))
    (bt2:make-thread
     (lambda ()
       (loop
         (let ((socket (usocket:socket-accept listener)))
           (ignore-errors
            (let ((stream (usocket:socket-stream socket)))
              (when tls
                (flet ((file (name)
                         (namestring (asdf:system-relative-pathname
                                      "almighty-smtp" (format nil "t/certs/~a" name)))))
                  (setf stream (cl+ssl:make-ssl-server-stream
                                stream :certificate (file "localhost.pem")
                                       :key (file "localhost.key")))))
              (serve-client stream extensions)
              (close stream)))
           (ignore-errors (usocket:socket-close socket)))))
     :name "practice mail server")
    listener))
