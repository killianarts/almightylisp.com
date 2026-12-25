(defpackage #:almighty-email/encoding
  (:use #:cl)
  (:export #:utf-8-octets #:ascii-p #:normalize-newlines #:split-lines
           #:encode-base64 #:encode-quoted-printable
           #:encode-words #:encoded-word-needed-p #:encode-parameter-value
           #:random-token))

(in-package #:almighty-email/encoding)

;;;; The encodings mail needs to carry text and binary data in 7-bit ASCII:
;;;; base64 and quoted-printable for bodies (RFC 2045), encoded-words for
;;;; headers (RFC 2047), and parameter values for file names (RFC 2231).

(defun utf-8-octets (string)
  (babel:string-to-octets string :encoding :utf-8))

(defun ascii-p (string)
  "Whether every character of STRING is ASCII."
  (every (lambda (char) (< (char-code char) 128)) string))

(defun normalize-newlines (string)
  "STRING with every CRLF and every lone CR made a LF."
  (with-output-to-string (out)
    (loop with length = (length string)
          for i from 0 below length
          for char = (char string i)
          do (cond ((char= char #\Return)
                    (write-char #\Newline out)
                    (when (and (< (1+ i) length) (char= #\Newline (char string (1+ i))))
                      (incf i)))
                   (t (write-char char out))))))

(defun split-lines (string)
  "The lines of STRING, split at every line ending. A final line ending
doesn't add an empty line."
  (let* ((text (normalize-newlines string))
         (lines (loop for start = 0 then (1+ end)
                      for end = (position #\Newline text :start start)
                      collect (subseq text start end)
                      while end)))
    (if (and (rest lines) (string= "" (car (last lines))))
        (butlast lines)
        lines)))

;;; Base64

(defun encode-base64 (octets &key (newline (string #\Newline)) (width 76))
  "OCTETS in base64, in lines of WIDTH characters joined by NEWLINE."
  (let ((encoded (cl-base64:usb8-array-to-base64-string octets)))
    (with-output-to-string (out)
      (loop for start from 0 below (length encoded) by width
            do (when (plusp start) (write-string newline out))
               (write-string encoded out :start start
                                         :end (min (length encoded) (+ start width)))))))

;;; Quoted-printable

(defun encode-quoted-printable (text &key (newline (string #\Newline)))
  "TEXT as UTF-8 in quoted-printable (RFC 2045, section 6.7). Lines stay at
most 76 characters, broken with soft line breaks where needed. TEXT's own
line endings become NEWLINE."
  (with-output-to-string (out)
    (loop for (line . more) on (split-lines text)
          do (encode-quoted-printable-line (utf-8-octets line) out newline)
             (when more (write-string newline out)))))

(defun encode-quoted-printable-line (octets out newline)
  (let ((column 0)
        (last (1- (length octets))))
    (flet ((emit (string)
             ;; Leave room for the = of a soft line break.
             (when (> (+ column (length string)) 75)
               (write-char #\= out)
               (write-string newline out)
               (setf column 0))
             (write-string string out)
             (incf column (length string))))
      (loop for i from 0 to last
            for octet = (aref octets i)
            do (emit (if (or (and (<= 33 octet 126) (/= octet 61))
                             ;; Spaces and tabs pass, except at the end of a line.
                             (and (member octet '(9 32)) (< i last)))
                         (string (code-char octet))
                         (format nil "=~2,'0X" octet)))))))

;;; Encoded-words

(defun encoded-word-needed-p (word)
  "Whether WORD must be an encoded-word in a header: it isn't ASCII, or it
could be mistaken for an encoded-word."
  (or (not (ascii-p word)) (search "=?" word)))

(defun encode-words (text)
  "TEXT as a list of RFC 2047 encoded-words, B encoding, UTF-8. Each word is
at most 75 characters, and no character is split between two words."
  ;; =?utf-8?b? and ?= take 12 of the 75 characters, which leaves 63 for
  ;; base64: 15 groups of 4, or 45 octets.
  (let ((words '())
        (chunk (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((flush ()
             (when (plusp (length chunk))
               (push (format nil "=?utf-8?b?~a?="
                             (cl-base64:usb8-array-to-base64-string
                              (coerce chunk '(simple-array (unsigned-byte 8) (*)))))
                     words)
               (setf (fill-pointer chunk) 0))))
      (loop for char across text
            for octets = (utf-8-octets (string char))
            do (when (> (+ (length chunk) (length octets)) 45)
                 (flush))
               (loop for octet across octets do (vector-push-extend octet chunk)))
      (flush))
    (nreverse words)))

;;; Parameter values

(defun encode-parameter-value (value)
  "VALUE as an RFC 2231 extended parameter value: utf-8'' and then every
octet that isn't an attribute character as %XX."
  (with-output-to-string (out)
    (write-string "utf-8''" out)
    (loop for octet across (utf-8-octets value)
          for char = (code-char octet)
          do (if (and (< octet 128)
                      (or (alphanumericp char) (find char "!#$&+-.^_`|~")))
                 (write-char char out)
                 (format out "%~2,'0X" octet)))))

;;; Random tokens

(defun random-token (&optional (octets 12))
  "A random string of 2 × OCTETS hexadecimal digits, from the operating
system's random source."
  (format nil "~(~{~2,'0x~}~)" (coerce (crypto:random-data octets) 'list)))
