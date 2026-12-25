(defpackage #:almighty-email/mime
  (:use #:cl
        #:almighty-email/conditions
        #:almighty-email/policy
        #:almighty-email/encoding
        #:almighty-email/header)
  (:export #:part #:part-content-type #:part-transfer-encoding #:part-parts
           #:text-part #:binary-part #:multipart
           #:write-part #:format-parameter))

(in-package #:almighty-email/mime)

;;;; MIME parts (RFC 2045, 2046): a body with its Content-Type and transfer
;;;; encoding, or a multipart holding other parts between boundaries.
;;;
;;; A part's body is encoded when the part is made, for one policy, so it
;;; is written exactly as stored.

(defstruct (part (:constructor %make-part))
  (content-type "text/plain" :type string)
  (parameters '() :type list)           ; (name . value), in order
  (transfer-encoding nil)               ; "7bit", "8bit", "quoted-printable", "base64"
  (disposition nil)                     ; NIL, "inline" or "attachment"
  (filename nil)
  (content-id nil)
  (body "" :type string)                ; encoded, lines joined by the policy's newline
  (parts '() :type list))

(defun longest-line (lines)
  (reduce #'max lines :key (lambda (line) (length (utf-8-octets line))) :initial-value 0))

(defun text-part (text subtype policy)
  "A text/SUBTYPE part holding TEXT, in UTF-8. Pure ASCII with short lines
goes as it is (7bit). Otherwise the part is quoted-printable or base64,
whichever is shorter, or 8bit under a UTF-8 policy."
  (let* ((newline (policy-newline policy))
         (lines (split-lines text))
         (short (<= (longest-line lines) 998)))
    (multiple-value-bind (encoding body)
        (cond ((and short (ascii-p text))
               (values "7bit" (format nil (format nil "~~{~~a~~^~a~~}" newline) lines)))
              ((and short (policy-utf-8-p policy))
               (values "8bit" (format nil (format nil "~~{~~a~~^~a~~}" newline) lines)))
              (t
               (let ((quoted (encode-quoted-printable text :newline newline))
                     ;; Base64 carries text in its canonical form, with CRLF.
                     (base64 (encode-base64
                              (utf-8-octets (format nil "~{~a~^~c~c~}"
                                                    (loop for (line . more) on lines
                                                          collect line
                                                          when more
                                                            append (list #\Return #\Newline))))
                              :newline newline)))
                 (if (<= (length quoted) (length base64))
                     (values "quoted-printable" quoted)
                     (values "base64" base64)))))
      (%make-part :content-type (format nil "text/~(~a~)" subtype)
                  :parameters (list (cons "charset" "utf-8"))
                  :transfer-encoding encoding
                  :body body))))

(defun binary-part (octets content-type policy &key parameters disposition filename content-id)
  "A part holding OCTETS as base64, of type CONTENT-TYPE, such as
\"image/png\". PARAMETERS adds Content-Type parameters, as (name . value)."
  (when filename (check-header-value "Content-Disposition" filename))
  (%make-part :content-type content-type
              :parameters parameters
              :transfer-encoding "base64"
              :disposition disposition
              :filename filename
              :content-id content-id
              :body (encode-base64 octets :newline (policy-newline policy))))

(defun multipart (subtype parts)
  "A multipart/SUBTYPE part holding PARTS: \"mixed\" for a body and its
attachments, \"alternative\" for one text in several forms, \"related\" for
HTML and the images it shows."
  (%make-part :content-type (format nil "multipart/~(~a~)" subtype) :parts parts))

;;; Writing

(defun token-p (string)
  "Whether STRING can be a parameter value without quotes."
  (and (plusp (length string))
       (every (lambda (char) (and (char< #\Space char (code-char 127))
                                  (not (find char "()<>@,;:\\\"/[]?="))))
              string)))

(defun format-parameter (name value policy)
  "NAME=VALUE for a header's parameters. A non-ASCII value uses RFC 2231's
NAME*= form, unless POLICY allows UTF-8."
  (cond ((token-p value) (format nil "~a=~a" name value))
        ((or (ascii-p value) (policy-utf-8-p policy))
         (format nil "~a=\"~a\"" name
                 (with-output-to-string (out)
                   (loop for char across value
                         do (when (find char "\\\"") (write-char #\\ out))
                            (write-char char out)))))
        (t (format nil "~a*=~a" name (encode-parameter-value value)))))

(defun parameter-words (type parameters policy)
  "TYPE followed by its PARAMETERS, as header words: \"type;\" \"a=1;\" \"b=2\"."
  (let ((words (cons type (loop for (name . value) in parameters
                                collect (format-parameter name value policy)))))
    (loop for (word . more) on words
          collect (if more (format nil "~a;" word) word))))

(defun all-bodies (part)
  (cons (part-body part) (mapcan #'all-bodies (part-parts part))))

(defun choose-boundary (part)
  "A random boundary that appears in none of PART's bodies."
  (loop for boundary = (format nil "=_~a" (random-token 12))
        unless (some (lambda (body) (search boundary body)) (all-bodies part))
          return boundary))

(defun write-part (part stream policy)
  "Write PART's headers, a blank line and its body to STREAM."
  (let ((newline (policy-newline policy))
        (boundary (and (part-parts part) (choose-boundary part))))
    (write-header stream "Content-Type"
                  (parameter-words (part-content-type part)
                                   (append (part-parameters part)
                                           (when (part-filename part)
                                             (list (cons "name" (part-filename part))))
                                           (when boundary
                                             (list (cons "boundary" boundary))))
                                   policy)
                  policy)
    (when (part-transfer-encoding part)
      (write-header stream "Content-Transfer-Encoding" (list (part-transfer-encoding part))
                    policy))
    (when (part-disposition part)
      (write-header stream "Content-Disposition"
                    (parameter-words (part-disposition part)
                                     (when (part-filename part)
                                       (list (cons "filename" (part-filename part))))
                                     policy)
                    policy))
    (when (part-content-id part)
      (write-header stream "Content-ID" (list (format nil "<~a>" (part-content-id part)))
                    policy))
    (write-string newline stream)
    (cond (boundary
           ;; A child ends with a line ending, which belongs to the next
           ;; boundary line (RFC 2046, section 5.1.1).
           (dolist (child (part-parts part))
             (format stream "--~a~a" boundary newline)
             (write-part child stream policy))
           (format stream "--~a--~a" boundary newline))
          (t
           (write-string (part-body part) stream)
           (write-string newline stream)))))
