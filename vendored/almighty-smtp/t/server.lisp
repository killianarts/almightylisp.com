(defpackage #:almighty-smtp/t/server
  (:use #:cl)
  (:local-nicknames (#:smtp #:almighty-smtp))
  (:export #:fake-session #:call-with-fake-server #:drain
           #:say #:hear #:expect #:hear-data #:serve-tls #:pause
           #:greet-client #:received #:certificate))

(in-package #:almighty-smtp/t/server)

;;;; A fake SMTP server for the tests: it listens on a free loopback port,
;;;; accepts one connection, and plays a script you write as a function.
;;;; Everything the client sends is kept, so a test can check it after.

(defstruct peer
  stream
  (received '()))

(defun certificate (name)
  "The path of a test certificate or key, such as \"localhost.pem\"."
  (namestring (asdf:system-relative-pathname "almighty-smtp" (format nil "t/certs/~a" name))))

(defun say (peer &rest lines)
  "Send each of LINES, with CRLF."
  (let ((stream (peer-stream peer)))
    (dolist (line lines)
      (write-sequence (babel:string-to-octets line :encoding :utf-8) stream)
      (write-byte 13 stream)
      (write-byte 10 stream))
    (force-output stream)))

(defun hear (peer)
  "Read one line from the client, keep it, and return it."
  (let ((line (smtp:read-line-octets (peer-stream peer))))
    (push line (peer-received peer))
    line))

(defun expect (peer prefix)
  "Read one line, and fail the server unless it starts with PREFIX."
  (let ((line (hear peer)))
    (unless (and (>= (length line) (length prefix))
                 (string-equal prefix line :end2 (length prefix)))
      (error "The fake server expected ~s, and heard ~s." prefix line))
    line))

(defun hear-data (peer)
  "Read the lines of a message up to the closing period. Return them as one
string, each line ending in a newline, exactly as sent."
  (with-output-to-string (out)
    (loop for line = (smtp:read-line-octets (peer-stream peer))
          until (string= line ".")
          do (write-line line out))
    (push "<data>" (peer-received peer))))

(defun serve-tls (peer &optional (name "localhost"))
  "Start TLS as the server, presenting the certificate NAME.pem."
  (setf (peer-stream peer)
        (cl+ssl:make-ssl-server-stream (peer-stream peer)
                                       :certificate (certificate (format nil "~a.pem" name))
                                       :key (certificate (format nil "~a.key" name)))))

(defun pause (seconds)
  (sleep seconds))

(defun greet-client (peer &rest extensions)
  "Send a greeting, hear EHLO, and offer EXTENSIONS."
  (say peer "220 fake.test ESMTP ready")
  (expect peer "EHLO ")
  (apply #'say peer
         (loop for (extension . more) on (cons "fake.test greets you" extensions)
               collect (format nil "250~:[ ~;-~]~a" more extension))))

(defun received (peer)
  "What the client sent, oldest first."
  (reverse (peer-received peer)))

;;; Ending a script by reading until the client hangs up keeps the server
;;; from closing first, which could discard what it sent last.
(defun drain (peer)
  "Read and keep lines until the client closes the connection. Answer QUIT,
as a server does."
  (handler-case (loop (when (string-equal "QUIT" (hear peer))
                        (say peer "221 bye")))
    (error () nil)))

(defun call-with-fake-server (script client)
  "Run SCRIPT, a function of a peer, as the server in a thread. Call CLIENT
with the port. When both are done, return CLIENT's value and the peer.
Signal an error if the script failed."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                       :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port listener))
         (peer (make-peer))
         (failure nil)
         (thread
           (bt2:make-thread
            (lambda ()
              (handler-case
                  (sb-sys:with-deadline (:seconds 15)
                    (when (usocket:wait-for-input listener :timeout 10 :ready-only t)
                      (let ((socket (usocket:socket-accept listener)))
                        (setf (peer-stream peer) (usocket:socket-stream socket))
                        (unwind-protect (funcall script peer)
                          (ignore-errors (close (peer-stream peer)))
                          (ignore-errors (usocket:socket-close socket))))))
                (error (condition)
                  (setf failure condition))))
            :name "almighty-smtp fake server"))
         (result nil))
    (unwind-protect (setf result (funcall client port))
      (bt2:join-thread thread)
      (usocket:socket-close listener))
    (when failure
      (error "The fake server failed: ~a" failure))
    (values result peer)))

(defmacro fake-session ((server-peer &body script) (port &body client))
  "Play SCRIPT as a fake server, with SERVER-PEER bound to its peer, and run
CLIENT with PORT bound to the server's port. Return CLIENT's value and the
peer. Catch the client's errors inside CLIENT to test them."
  `(call-with-fake-server (lambda (,server-peer) (declare (ignorable ,server-peer)) ,@script)
                          (lambda (,port) (declare (ignorable ,port)) ,@client)))
