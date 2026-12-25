(defpackage #:almighty-email/address
  (:use #:cl
        #:almighty-email/conditions
        #:almighty-email/policy
        #:almighty-email/encoding)
  (:export #:address #:make-address #:address-display-name #:address-local-part
           #:address-domain #:address-mailbox
           #:parse-address #:parse-address-list #:ensure-address #:ensure-addresses
           #:envelope-mailbox #:address-header-words #:format-address))

(in-package #:almighty-email/address)

;;;; Email addresses: a mailbox (local-part@domain) and an optional display
;;;; name, as in "Yamada Taro <taro@example.jp>".
;;;
;;; The parser accepts the forms people type and programs write. It doesn't
;;; accept every form RFC 5322 allows: no comments, no group syntax, and no
;;; quoted local parts.

(defclass address ()
  ((display-name :initarg :display-name :initform nil :reader address-display-name)
   (local-part :initarg :local-part :reader address-local-part)
   (domain :initarg :domain :reader address-domain))
  (:documentation "An email address. Build one with MAKE-ADDRESS or
PARSE-ADDRESS."))

(defun address-mailbox (address)
  "The address without its display name: local-part@domain."
  (format nil "~a@~a" (address-local-part address) (address-domain address)))

(defmethod print-object ((address address) stream)
  (print-unreadable-object (address stream :type t)
    (format stream "~@[~s ~]~a" (address-display-name address) (address-mailbox address))))

;;; Checking

(defun invalid (text reason)
  (error 'address-invalid :text text :reason reason))

(defun control-char-p (char)
  (or (char< char #\Space) (char= char (code-char 127))))

(defun check-local-part (local-part text)
  (when (string= local-part "")
    (invalid text "the part before @ is empty"))
  (let ((bad (find-if (lambda (char)
                        (or (control-char-p char)
                            (char= char #\Space)
                            (find char "()<>[]:;@\\,\"")))
                      local-part)))
    (when bad
      (invalid text (format nil "~s can't appear before @" bad))))
  (when (or (char= #\. (char local-part 0))
            (char= #\. (char local-part (1- (length local-part))))
            (search ".." local-part))
    (invalid text "a period before @ can't start, end or follow another period")))

(defun check-domain (domain text)
  (when (string= domain "")
    (invalid text "the domain after @ is empty"))
  (unless (and (char= #\[ (char domain 0))
               (char= #\] (char domain (1- (length domain)))))
    (dolist (label (split-on #\. domain))
      (when (string= label "")
        (invalid text "the domain has an empty label"))
      (unless (every (lambda (char) (or (alphanumericp char) (char= char #\-)
                                        (>= (char-code char) 128)))
                     label)
        (invalid text (format nil "the domain label ~s has a character domains can't use"
                              label))))))

(defun split-on (char string)
  (loop for start = 0 then (1+ end)
        for end = (position char string :start start)
        collect (subseq string start end)
        while end))

(defun make-address (mailbox &optional display-name)
  "An address for MAILBOX, local-part@domain, with DISPLAY-NAME. Signal
ADDRESS-INVALID if MAILBOX can't be an address."
  (unless (stringp mailbox)
    (invalid mailbox "it isn't a string"))
  (let ((at (position #\@ mailbox :from-end t)))
    (unless at
      (invalid mailbox "it has no @"))
    (let ((local-part (subseq mailbox 0 at))
          (domain (subseq mailbox (1+ at))))
      (check-local-part local-part mailbox)
      (check-domain domain mailbox)
      (when (and display-name (find-if #'control-char-p display-name))
        (invalid display-name "the display name contains a control character or line break"))
      (make-instance 'address :local-part local-part :domain domain
                              :display-name (and display-name
                                                 (string/= "" display-name)
                                                 display-name)))))

;;; Parsing

(defun unquote (string)
  "STRING without its surrounding double quotes and backslash escapes."
  (if (and (>= (length string) 2)
           (char= #\" (char string 0))
           (char= #\" (char string (1- (length string)))))
      (with-output-to-string (out)
        (loop with i = 1
              while (< i (1- (length string)))
              do (let ((char (char string i)))
                   (when (and (char= char #\\) (< (1+ i) (1- (length string))))
                     (incf i)
                     (setf char (char string i)))
                   (write-char char out)
                   (incf i))))
      string))

(defun parse-address (text)
  "Parse TEXT, such as \"taro@example.jp\", \"<taro@example.jp>\" or
\"Yamada Taro <taro@example.jp>\", into an address."
  (let* ((text (string-trim " 	" text))
         (open (position #\< text :from-end t)))
    (if open
        (let ((close (position #\> text :start open)))
          (unless (and close (= close (1- (length text))))
            (invalid text "it has a < without a closing > at the end"))
          (make-address (subseq text (1+ open) close)
                        (let ((name (string-trim " 	" (subseq text 0 open))))
                          (and (string/= name "") (unquote name)))))
        (make-address text))))

(defun parse-address-list (text)
  "Parse TEXT, addresses separated by commas, into a list of addresses.
Commas inside double quotes or angle brackets don't separate."
  (let ((pieces '())
        (start 0)
        (quoted nil)
        (angle nil))
    (let ((i 0))
      (loop while (< i (length text))
            do (let ((char (char text i)))
                 (cond ((and quoted (char= char #\\)) (incf i)) ; skip the escaped char
                       ((char= char #\") (setf quoted (not quoted)))
                       (quoted)
                       ((char= char #\<) (setf angle t))
                       ((char= char #\>) (setf angle nil))
                       ((and (char= char #\,) (not angle))
                        (push (subseq text start i) pieces)
                        (setf start (1+ i)))))
               (incf i)))
    (push (subseq text start) pieces)
    (loop for piece in (nreverse pieces)
          unless (string= "" (string-trim " 	" piece))
            collect (parse-address piece))))

(defun ensure-address (thing)
  "THING as an address: an address is returned as it is; a string is parsed."
  (etypecase thing
    (address thing)
    (string (parse-address thing))))

(defun ensure-addresses (thing)
  "THING as a list of addresses. THING is NIL, an address, a string of
addresses separated by commas, or a list of addresses and strings."
  (etypecase thing
    (null '())
    (address (list thing))
    (string (parse-address-list thing))
    (list (mapcan (lambda (item) (copy-list (ensure-addresses item))) thing))))

;;; Writing

(defun envelope-mailbox (address &optional (policy *policy*))
  "The mailbox to give the SMTP server. Under an ASCII policy, the domain is
written in IDNA (punycode), and a non-ASCII local part signals
ADDRESS-INVALID, since only SMTPUTF8 can carry it."
  (if (policy-utf-8-p policy)
      (address-mailbox address)
      (let ((local-part (address-local-part address))
            (domain (address-domain address)))
        (unless (ascii-p local-part)
          (invalid (address-mailbox address)
                   "the part before @ isn't ASCII; send it with the SMTPUTF8 policy"))
        (format nil "~a@~a" local-part
                (if (ascii-p domain) domain (idna:to-ascii domain))))))

(defun display-name-needs-quotes-p (name)
  (or (find-if (lambda (char) (find char "()<>[]:;@\\,.\"")) name)
      (char= #\Space (char name 0))
      (char= #\Space (char name (1- (length name))))))

(defun quote-display-name (name)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across name
          do (when (find char "\\\"") (write-char #\\ out))
             (write-char char out))
    (write-char #\" out)))

(defun address-header-words (address &optional (policy *policy*))
  "ADDRESS as a list of words for a header: the display name's words, then
<mailbox>. A header folds only between words."
  (let ((name (address-display-name address))
        (mailbox (format nil "<~a>" (envelope-mailbox address policy))))
    (cond ((null name)
           (list (envelope-mailbox address policy)))
          ((and (not (policy-utf-8-p policy)) (not (ascii-p name)))
           (append (encode-words name) (list mailbox)))
          ((display-name-needs-quotes-p name)
           (list (quote-display-name name) mailbox))
          (t
           (append (split-on #\Space name) (list mailbox))))))

(defun format-address (address &optional (policy *policy*))
  "ADDRESS as it appears in a header, such as \"Yamada Taro <taro@example.jp>\"."
  (format nil "~{~a~^ ~}" (address-header-words address policy)))
