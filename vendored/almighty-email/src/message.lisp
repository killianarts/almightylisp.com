(defpackage #:almighty-email/message
  (:use #:cl
        #:almighty-email/conditions
        #:almighty-email/policy
        #:almighty-email/encoding
        #:almighty-email/address
        #:almighty-email/header
        #:almighty-email/mime)
  (:export #:message #:make-message
           #:message-from #:message-to #:message-cc #:message-bcc #:message-reply-to
           #:message-subject #:message-date #:message-id
           #:message-text #:message-html #:message-headers
           #:message-attachments #:message-inline-parts
           #:attachment #:attachment-data #:attachment-filename
           #:attachment-content-type #:attachment-charset #:attachment-content-id
           #:add-attachment #:add-inline
           #:envelope-sender #:envelope-recipients
           #:write-message #:message-string #:message-octets
           #:format-date))

(in-package #:almighty-email/message)

;;;; A message: who it's from and to, a subject, a text or HTML body or
;;;; both, attachments, and images the HTML shows. WRITE-MESSAGE turns it
;;;; into the text a mail server receives.

(defclass message ()
  ((from :initarg :from :initform nil :accessor message-from)
   (to :initarg :to :initform '() :accessor message-to)
   (cc :initarg :cc :initform '() :accessor message-cc)
   (bcc :initarg :bcc :initform '() :accessor message-bcc)
   (reply-to :initarg :reply-to :initform '() :accessor message-reply-to)
   (subject :initarg :subject :initform nil :accessor message-subject)
   (date :initarg :date :accessor message-date
         :documentation "A universal time.")
   (message-id :initarg :message-id :initform nil :accessor message-id
               :documentation "Without angle brackets. Made when the message is
first written, if not given.")
   (text :initarg :text :initform nil :accessor message-text)
   (html :initarg :html :initform nil :accessor message-html)
   (headers :initarg :headers :initform '() :accessor message-headers
            :documentation "More headers, as a list of (name . value).")
   (attachments :initform '() :accessor message-attachments)
   (inline-parts :initform '() :accessor message-inline-parts))
  (:documentation "An email message. Make one with MAKE-MESSAGE."))

(defstruct (attachment (:constructor %make-attachment))
  "A file sent with a message: its octets, a file name, a MIME type, and,
for an inline part, the Content-ID the HTML refers to."
  (data #() :type (vector (unsigned-byte 8)))
  (filename nil)
  (content-type "application/octet-stream" :type string)
  (charset nil)
  (content-id nil))

(defparameter *managed-headers*
  '("Date" "From" "Sender" "Reply-To" "To" "Cc" "Bcc" "Subject" "Message-ID"
    "MIME-Version" "Content-Type" "Content-Transfer-Encoding" "Content-Disposition"
    "Content-ID")
  "Headers the message writes itself, from its slots.")

(defun check-extra-headers (headers)
  (loop for (name . value) in headers
        do (check-header-name name)
           (unless (stringp value)
             (error 'header-invalid :name name :value value :reason "the value isn't a string"))
           (check-header-value name value)
           (when (member name *managed-headers* :test #'string-equal)
             (error 'header-invalid
                    :name name :value value
                    :reason (format nil "~a comes from the message itself; set it with ~
MAKE-MESSAGE's own argument" name))))
  headers)

(defun normalize-message-id (id)
  (when id
    (check-header-value "Message-ID" id)
    (string-trim "<>" id)))

(defun make-message (&key from to cc bcc reply-to subject text html headers
                          (date (get-universal-time)) message-id)
  "A message. FROM is one address; TO, CC, BCC and REPLY-TO are each an
address, a string of addresses separated by commas, or a list of them. An
address is an ADDRESS or a string such as \"Yamada Taro <taro@example.jp>\".

TEXT and HTML are the body. Give both, and mail programs show the one they
prefer. HEADERS adds headers, as a list of (name . value).

BCC addresses receive the message, and no header names them."
  (when subject (check-header-value "Subject" subject))
  (make-instance 'message
                 :from (and from (ensure-address from))
                 :to (ensure-addresses to)
                 :cc (ensure-addresses cc)
                 :bcc (ensure-addresses bcc)
                 :reply-to (ensure-addresses reply-to)
                 :subject subject
                 :text text :html html
                 :headers (check-extra-headers headers)
                 :date date
                 :message-id (normalize-message-id message-id)))

;;; Attachments

(defun attachment-octets (data)
  (etypecase data
    ((vector (unsigned-byte 8)) data)
    (string (utf-8-octets data))
    (pathname (with-open-file (in data :element-type '(unsigned-byte 8))
                (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                  (read-sequence octets in)
                  octets)))))

(defun guess-content-type (filename)
  (or (and filename (trivial-mimes:mime-lookup filename))
      "application/octet-stream"))

(defun make-attachment-for (data filename content-type)
  (let* ((filename (or filename (and (pathnamep data) (file-namestring data))))
         (content-type (or content-type (guess-content-type filename))))
    (when filename (check-header-value "Content-Disposition" filename))
    (%make-attachment :data (attachment-octets data)
                      :filename filename
                      :content-type content-type
                      ;; A string is sent as UTF-8, so a text type says so. A
                      ;; file's encoding is unknown, so it says nothing.
                      :charset (and (stringp data)
                                    (eql 0 (search "text/" content-type :test #'char-equal))
                                    "utf-8"))))

(defun add-attachment (message data &key filename content-type)
  "Attach DATA to MESSAGE and return the attachment. DATA is an octet
vector, a string (sent as UTF-8, with charset=utf-8 for a text type) or a
pathname, whose file is read now.
FILENAME defaults to a pathname's name. CONTENT-TYPE defaults to a guess
from FILENAME."
  (let ((attachment (make-attachment-for data filename content-type)))
    (setf (message-attachments message)
          (append (message-attachments message) (list attachment)))
    attachment))

(defun add-inline (message data &key filename content-type)
  "Add DATA, such as an image, for MESSAGE's HTML to show. Return its
Content-ID: write <img src=\"cid:ID\"> in the HTML to show it."
  (let ((attachment (make-attachment-for data filename content-type)))
    (setf (attachment-content-id attachment)
          (format nil "~a@~a" (random-token 12) (id-domain message)))
    (setf (message-inline-parts message)
          (append (message-inline-parts message) (list attachment)))
    (attachment-content-id attachment)))

;;; The envelope

(defun all-recipients (message)
  (append (message-to message) (message-cc message) (message-bcc message)))

(defun envelope-sender (message &optional (policy *policy*))
  "The address to give the SMTP server as the sender: From's mailbox."
  (unless (message-from message)
    (error 'message-invalid :reason "it has no From address"))
  (envelope-mailbox (message-from message) policy))

(defun envelope-recipients (message &optional (policy *policy*))
  "The addresses to give the SMTP server as recipients: To, Cc and Bcc,
each once."
  (remove-duplicates (mapcar (lambda (address) (envelope-mailbox address policy))
                             (all-recipients message))
                     :test #'string-equal :from-end t))

;;; Dates and IDs

(defun format-date (universal-time)
  "UNIVERSAL-TIME as an RFC 5322 date in local time, such as
\"Mon, 14 Dec 2026 12:31:00 +0900\"."
  (multiple-value-bind (second minute hour day month year weekday dst-p zone)
      (decode-universal-time universal-time)
    ;; CL counts zones in hours west of Greenwich; mail, in minutes east.
    (let ((offset (round (* 60 (- (if dst-p 1 0) zone)))))
      (format nil "~a, ~d ~a ~d ~2,'0d:~2,'0d:~2,'0d ~:[+~;-~]~2,'0d~2,'0d"
              (nth weekday '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
              day
              (nth (1- month) '("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                                "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
              year hour minute second
              (minusp offset) (floor (abs offset) 60) (mod (abs offset) 60)))))

(defun id-domain (message)
  "The domain for Message-ID and Content-ID: From's, in ASCII."
  (let ((from (message-from message)))
    (if from
        (let ((domain (address-domain from)))
          (if (ascii-p domain) domain (idna:to-ascii domain)))
        "localhost")))

(defun ensure-message-id (message)
  (or (message-id message)
      (setf (message-id message)
            (format nil "~a@~a" (random-token 16) (id-domain message)))))

;;; Writing

(defun body-part (message policy)
  "The MIME structure of MESSAGE's body, attachments aside."
  (let* ((text (message-text message))
         (html (message-html message))
         (html-part (and html (text-part html "html" policy)))
         (html-body (if (and html-part (message-inline-parts message))
                        (multipart "related"
                                   (cons html-part
                                         (mapcar (lambda (attachment)
                                                   (attachment-part attachment "inline" policy))
                                                 (message-inline-parts message))))
                        html-part)))
    (cond ((and text html-body)
           (multipart "alternative" (list (text-part text "plain" policy) html-body)))
          (html-body html-body)
          (t (text-part (or text "") "plain" policy)))))

(defun attachment-part (attachment disposition policy)
  (binary-part (attachment-data attachment) (attachment-content-type attachment) policy
               :parameters (when (attachment-charset attachment)
                             (list (cons "charset" (attachment-charset attachment))))
               :disposition disposition
               :filename (attachment-filename attachment)
               :content-id (attachment-content-id attachment)))

(defun write-message (message stream &key (policy *policy*))
  "Write MESSAGE to STREAM, a character stream, as POLICY says."
  (unless (message-from message)
    (error 'message-invalid :reason "it has no From address"))
  (when (and (message-inline-parts message) (null (message-html message)))
    (error 'message-invalid :reason "it has inline parts and no HTML to show them"))
  (let ((body (body-part message policy)))
    (when (message-attachments message)
      (setf body (multipart "mixed"
                            (cons body (mapcar (lambda (attachment)
                                                 (attachment-part attachment "attachment" policy))
                                               (message-attachments message))))))
    (write-header stream "Date" (list (format-date (message-date message))) policy)
    (write-address-header stream "From" (list (message-from message)) policy)
    (when (message-reply-to message)
      (write-address-header stream "Reply-To" (message-reply-to message) policy))
    (when (message-to message)
      (write-address-header stream "To" (message-to message) policy))
    (when (message-cc message)
      (write-address-header stream "Cc" (message-cc message) policy))
    (when (message-subject message)
      (write-unstructured-header stream "Subject" (message-subject message) policy))
    (write-header stream "Message-ID" (list (format nil "<~a>" (ensure-message-id message)))
                  policy)
    (loop for (name . value) in (check-extra-headers (message-headers message))
          do (write-unstructured-header stream name value policy))
    (write-header stream "MIME-Version" (list "1.0") policy)
    (write-part body stream policy)
    message))

(defun message-string (message &key (policy *policy*))
  "MESSAGE written as a string."
  (with-output-to-string (out)
    (write-message message out :policy policy)))

(defun message-octets (message &key (policy *policy*))
  "MESSAGE written as UTF-8 octets, ready for an SMTP client."
  (utf-8-octets (message-string message :policy policy)))
