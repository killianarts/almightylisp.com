(defpackage #:almighty-smtp/connection
  (:use #:cl
        #:almighty-smtp/conditions
        #:almighty-smtp/wire
        #:almighty-smtp/auth)
  (:export #:smtp-connection
           #:connection-host #:connection-port #:connection-security
           #:connection-local-hostname #:connection-timeout #:connection-data-timeout
           #:connection-greeting #:connection-extensions #:connection-extension
           #:connection-tls-p #:connection-open-p
           #:open-connection #:close-connection #:with-connection
           #:command #:exchange #:exchange-octets
           #:reset-connection #:connection-alive-p))

(in-package #:almighty-smtp/connection)

;;;; A connection to an SMTP server: connecting, TLS, EHLO and AUTH.
;;;
;;; OPEN-CONNECTION does the whole handshake, so a connection it returns is
;;; ready for SEND-MESSAGE. One connection can send many messages.

(defclass smtp-connection ()
  ((host :initarg :host :reader connection-host)
   (port :initarg :port :reader connection-port)
   (security :initarg :security :reader connection-security
             :documentation ":STARTTLS, :TLS or :NONE.")
   (verify :initarg :verify :reader connection-verify)
   (ca-file :initarg :ca-file :reader connection-ca-file)
   (local-hostname :initarg :local-hostname :accessor connection-local-hostname)
   (timeout :initarg :timeout :reader connection-timeout
            :documentation "Seconds to wait for each reply.")
   (data-timeout :initarg :data-timeout :reader connection-data-timeout
                 :documentation "Seconds to wait while sending a message and
for its reply.")
   (socket :initform nil :accessor connection-socket)
   (stream :initform nil :accessor connection-stream)
   (tls-p :initform nil :accessor connection-tls-p)
   (greeting :initform nil :accessor connection-greeting)
   (extensions :initform '() :accessor connection-extensions
               :documentation "From the last EHLO: a list of (NAME . PARAMETERS),
NAME upcased, PARAMETERS a list of strings.")))

(defmethod print-object ((connection smtp-connection) stream)
  (print-unreadable-object (connection stream :type t)
    (format stream "~a:~d~:[ closed~;~]~:[~; TLS~]"
            (connection-host connection) (connection-port connection)
            (connection-open-p connection) (connection-tls-p connection))))

(defun connection-open-p (connection)
  (and (connection-stream connection) t))

(defun connection-extension (connection name)
  "Whether the server offered the extension NAME, such as \"SMTPUTF8\". The
first value is its parameters, the second whether it was offered."
  (let ((entry (assoc name (connection-extensions connection) :test #'string-equal)))
    (values (cdr entry) (and entry t))))

;;; Talking

(defmacro with-io ((connection &key (timeout `(connection-timeout ,connection)))
                   &body body)
  "Run BODY under TIMEOUT, turning stream and TLS errors into SMTP errors.
After such an error the conversation is out of step: a late reply would
answer the wrong command. So the connection is abandoned."
  (let ((c (gensym "CONNECTION")))
    `(let ((,c ,connection))
       (handler-bind (((or smtp-connection-error smtp-protocol-error smtp-tls-error)
                        (lambda (condition)
                          (declare (ignore condition))
                          (abandon ,c))))
         (handler-case
             (with-timeout (,timeout :host (connection-host ,c))
               ,@body)
           (stream-error (error)
             (error 'smtp-connection-error :host (connection-host ,c) :cause error))
           (cl+ssl::cl+ssl-error (error)
             (error 'smtp-tls-error :host (connection-host ,c) :cause error)))))))

(defun exchange (connection line &key (show line))
  "Send LINE and return the server's reply, whatever its code. SHOW is what
transcripts and errors say was sent."
  (let ((stream (or (connection-stream connection)
                    (error 'smtp-connection-error :host (connection-host connection)
                                                  :cause "the connection is closed"))))
    (with-io (connection)
      (write-line-octets stream line :show show)
      (read-reply stream))))

(defun exchange-octets (connection octets)
  "Send OCTETS as they are, then return the server's reply. Waits up to the
connection's data timeout."
  (let ((stream (connection-stream connection)))
    (with-io (connection :timeout (connection-data-timeout connection))
      (when *transcript*
        (format *transcript* "C: <~:d octets>~%" (length octets)))
      (write-sequence octets stream)
      (force-output stream)
      (read-reply stream))))

(defun check-reply (connection reply expect condition command &rest arguments)
  (unless (member (reply-code reply) expect)
    (apply #'error condition :host (connection-host connection)
                             :command command :reply reply arguments))
  reply)

(defun command (connection line &key (expect '(250)) (condition 'smtp-reply-error)
                                     (show line))
  "Send LINE and return the reply. Signal CONDITION, an SMTP-REPLY-ERROR, if
the reply's code isn't in EXPECT."
  (check-reply connection (exchange connection line :show show)
               expect condition show))

;;; Connecting

(defun default-port (security)
  (ecase security
    (:starttls 587)
    (:tls 465)
    (:none 25)))

(defun connect-socket (connection connect-timeout)
  (let ((host (connection-host connection)))
    (handler-case
        (usocket:socket-connect host (connection-port connection)
                                :element-type '(unsigned-byte 8)
                                #+sbcl :connection-timeout #-sbcl :timeout
                                connect-timeout)
      (usocket:timeout-error ()
        (error 'smtp-timeout :host host))
      ((or usocket:socket-condition usocket:ns-condition) (error)
        (error 'smtp-connection-error :host host :cause error)))))

(defun domain-name-p (name)
  "Whether NAME looks like a domain with at least one dot."
  (and (find #\. name)
       (every (lambda (char) (or (alphanumericp char) (find char ".-"))) name)
       (every #'alphanumericp (list (char name 0) (char name (1- (length name)))))))

(defun default-local-hostname (socket)
  "This machine's name for EHLO: its domain name when it has one, otherwise
its address in brackets, as RFC 5321 asks."
  (let ((name (machine-instance)))
    (if (and name (domain-name-p name))
        name
        (let ((address (ignore-errors (usocket:get-local-address socket))))
          (cond ((and (vectorp address) (= 4 (length address)))
                 (format nil "[~a]" (usocket:vector-quad-to-dotted-quad address)))
                ((and (vectorp address) (= 16 (length address)))
                 (format nil "[IPv6:~a]" (usocket:vector-to-ipv6-host address)))
                (t "[127.0.0.1]"))))))

;;; TLS

(defvar *tls-contexts* (make-hash-table :test 'equal)
  "One cl+ssl context per CA file, kept for the life of the program.")

(defvar *tls-contexts-lock* (bt2:make-lock :name "almighty-smtp TLS contexts"))

(defun tls-context (ca-file)
  "A context that trusts the certificates in CA-FILE, or NIL for cl+ssl's
default, which trusts the system's."
  (when ca-file
    (let ((key (namestring (truename ca-file))))
      (bt2:with-lock-held (*tls-contexts-lock*)
        (or (gethash key *tls-contexts*)
            (setf (gethash key *tls-contexts*)
                  (cl+ssl:make-context :verify-location key)))))))

(defun start-tls (connection)
  "Wrap the connection's stream in TLS. Unless VERIFY is NIL, check the
certificate's chain and that it names the host."
  (let* ((host (connection-host connection))
         (verify (connection-verify connection))
         (context (tls-context (connection-ca-file connection)))
         (plain (connection-stream connection)))
    (flet ((wrap ()
             (cl+ssl:make-ssl-client-stream plain
                                            :hostname host
                                            :verify (if verify :required nil))))
      (setf (connection-stream connection)
            (handler-case
                (with-timeout ((connection-timeout connection) :host host)
                  (if context
                      (cl+ssl:with-global-context (context) (wrap))
                      (wrap)))
              ((or cl+ssl::cl+ssl-error cl+ssl::hostname-verification-error) (error)
                (error 'smtp-tls-error :host host :cause error))
              (stream-error (error)
                (error 'smtp-connection-error :host host :cause error)))
            (connection-tls-p connection) t))))

;;; Handshake

(defun parse-extensions (reply)
  "The extensions an EHLO REPLY lists, as (NAME . PARAMETERS)."
  (loop for line in (rest (reply-lines reply))
        for words = (split-words line)
        when words
          collect (let ((name (string-upcase (first words))))
                    ;; Some old servers write AUTH=LOGIN as well as AUTH LOGIN.
                    (if (and (> (length name) 5) (string= "AUTH=" name :end2 5))
                        (list* "AUTH" (subseq (first words) 5) (rest words))
                        (cons name (rest words))))))

(defun split-words (line)
  (loop with start = nil
        for i from 0 to (length line)
        for char = (if (< i (length line)) (char line i) #\Space)
        if (and (char= char #\Space) start)
          collect (subseq line start i) and do (setf start nil)
        else if (and (char/= char #\Space) (null start))
               do (setf start i)))

(defun greet (connection allow-helo)
  "Send EHLO and record the extensions. If the server refuses EHLO and
ALLOW-HELO is true, fall back to HELO, which offers no extensions."
  (let* ((line (format nil "EHLO ~a" (connection-local-hostname connection)))
         (reply (exchange connection line)))
    (cond ((= 250 (reply-code reply))
           (setf (connection-extensions connection) (parse-extensions reply)))
          ((and allow-helo (= 5 (reply-class reply)))
           (command connection (format nil "HELO ~a" (connection-local-hostname connection)))
           (setf (connection-extensions connection) '()))
          (t (check-reply connection reply '(250) 'smtp-reply-error line)))))

(defun authenticate (connection credentials allow-insecure-auth)
  (let ((host (connection-host connection)))
    (unless (or (connection-tls-p connection) allow-insecure-auth)
      (restart-case (error 'insecure-authentication :host host)
        (authenticate-anyway ()
          :report "Send the credentials without TLS."
          nil)))
    (multiple-value-bind (offered offeredp) (connection-extension connection "AUTH")
      (unless offeredp
        (error 'mechanism-unsupported :host host
                                      :mechanism (credentials-mechanism credentials)))
      (ecase (choose-mechanism credentials offered)
        (:plain
         (command connection (format nil "AUTH PLAIN ~a" (plain-response credentials))
                  :expect '(235) :condition 'authentication-failed
                  :show "AUTH PLAIN <credentials>"))
        (:login
         (command connection "AUTH LOGIN" :expect '(334) :condition 'authentication-failed)
         (command connection (base64-utf-8 (credentials-user credentials))
                  :expect '(334) :condition 'authentication-failed :show "<user>")
         (command connection (base64-utf-8 (credentials-secret credentials))
                  :expect '(235) :condition 'authentication-failed :show "<password>"))
        (:xoauth2
         (let* ((show "AUTH XOAUTH2 <token>")
                (reply (exchange connection
                                 (format nil "AUTH XOAUTH2 ~a" (xoauth2-response credentials))
                                 :show show)))
           (when (= 334 (reply-code reply))
             ;; The server explains the failure in base64 JSON, then waits
             ;; for an empty line before its final reply.
             (let ((detail (decode-base64-utf-8 (first (reply-lines reply))))
                   (final (exchange connection "")))
               (setf reply (make-reply (reply-code final)
                                       (append (reply-lines final)
                                               (and detail (list detail)))))))
           (check-reply connection reply '(235) 'authentication-failed show)))))))

(defun open-connection (host &key port (security :starttls) (verify t) ca-file
                                  local-hostname credentials allow-insecure-auth
                                  (connect-timeout 10) (timeout 60) (data-timeout 600))
  "Connect to the SMTP server at HOST and do the whole handshake. Return an
SMTP-CONNECTION ready to send messages.

SECURITY is :STARTTLS (port 587), :TLS (port 465) or :NONE (port 25). With
:STARTTLS, a server that doesn't offer STARTTLS signals STARTTLS-UNSUPPORTED.
VERIFY true checks the server's certificate and that it names HOST. CA-FILE
names a PEM file of certificates to trust in place of the system's.

CREDENTIALS is (USER PASSWORD), or a list starting with :PLAIN, :LOGIN or
:XOAUTH2. Without TLS, sending credentials signals INSECURE-AUTHENTICATION
unless ALLOW-INSECURE-AUTH is true, for example for a relay on this machine.

CONNECT-TIMEOUT limits connecting, TIMEOUT each reply, and DATA-TIMEOUT
sending a message, all in seconds."
  (check-type security (member :starttls :tls :none))
  (let* ((credentials (and credentials (parse-credentials credentials)))
         (connection (make-instance 'smtp-connection
                                    :host host
                                    :port (or port (default-port security))
                                    :security security
                                    :verify verify :ca-file ca-file
                                    :local-hostname local-hostname
                                    :timeout timeout :data-timeout data-timeout))
         (ready nil))
    (unwind-protect
         (let ((socket (connect-socket connection connect-timeout)))
           (setf (connection-socket connection) socket
                 (connection-stream connection) (usocket:socket-stream socket))
           (unless local-hostname
             (setf (connection-local-hostname connection) (default-local-hostname socket)))
           (when (eq security :tls)
             (start-tls connection))
           (let ((greeting (with-io (connection) (read-reply (connection-stream connection)))))
             (setf (connection-greeting connection) greeting)
             (check-reply connection greeting '(220) 'smtp-reply-error nil))
           (greet connection (and (eq security :none) (null credentials)))
           (when (eq security :starttls)
             (unless (nth-value 1 (connection-extension connection "STARTTLS"))
               (error 'starttls-unsupported :host host))
             (command connection "STARTTLS" :expect '(220))
             (start-tls connection)
             ;; The server forgets everything at STARTTLS: greet it again.
             (greet connection nil))
           (when credentials
             (authenticate connection credentials allow-insecure-auth))
           (setf ready t)
           connection)
      (unless ready
        (abandon connection)))))

(defun abandon (connection)
  "Close the connection's stream and socket without a word to the server."
  (let ((stream (connection-stream connection))
        (socket (connection-socket connection)))
    (setf (connection-stream connection) nil
          (connection-socket connection) nil)
    (when stream (ignore-errors (close stream)))
    (when socket (ignore-errors (usocket:socket-close socket)))))

(defun close-connection (connection)
  "Say QUIT and close the connection. Never signals: the message, if any, is
already sent."
  (when (connection-open-p connection)
    (ignore-errors
     (let ((*transcript* *transcript*))
       (call-with-timeout (min 5 (or (connection-timeout connection) 5))
                          (lambda () (exchange connection "QUIT"))))))
  (abandon connection)
  nil)

(defmacro with-connection ((var host &rest options) &body body)
  "Run BODY with VAR bound to a connection to HOST, opened with OPTIONS as by
OPEN-CONNECTION, and closed afterwards."
  `(let ((,var (open-connection ,host ,@options)))
     (unwind-protect (progn ,@body)
       (close-connection ,var))))

(defun reset-connection (connection)
  "Send RSET, abandoning any message under way."
  (command connection "RSET"))

(defun connection-alive-p (connection)
  "Whether the server still answers NOOP. Use it before reusing an idle
connection."
  (and (connection-open-p connection)
       (handler-case (progn (command connection "NOOP") t)
         (smtp-error () nil))))
