(defpackage #:almighty-email/t/suite
  (:use #:cl)
  (:local-nicknames (#:email #:almighty-email))
  (:export #:decode-encoded-words #:decode-quoted-printable #:lines #:header-lines))

(in-package #:almighty-email/t/suite)

;;;; Decoders for the tests: they read back what almighty-email writes, so a
;;;; test can check the text survives, not only its encoded form.

(defun decode-encoded-words (text)
  "TEXT with each =?utf-8?b?...?= decoded, and the space between two of them
dropped, as RFC 2047 says."
  (let ((out (make-string-output-stream))
        (start 0)
        (previous-was-word nil))
    (loop for open = (search "=?utf-8?b?" text :start2 start)
          while open
          do (let* ((close (search "?=" text :start2 (+ open 10)))
                    (between (subseq text start open)))
               (unless (and previous-was-word (string= "" (string-trim " " between)))
                 (write-string between out))
               (write-string (babel:octets-to-string
                              (cl-base64:base64-string-to-usb8-array
                               (subseq text (+ open 10) close))
                              :encoding :utf-8)
                             out)
               (setf start (+ close 2) previous-was-word t)))
    (write-string text out :start start)
    (get-output-stream-string out)))

(defun decode-quoted-printable (text)
  "TEXT, quoted-printable with LF line endings, decoded as UTF-8."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (i 0))
    (loop while (< i (length text))
          do (let ((char (char text i)))
               (cond ((and (char= char #\=) (< (1+ i) (length text))
                           (char= #\Newline (char text (1+ i))))
                      (incf i 2))
                     ((char= char #\=)
                      (vector-push-extend (parse-integer text :start (1+ i) :end (+ i 3) :radix 16)
                                          octets)
                      (incf i 3))
                     (t (vector-push-extend (char-code char) octets)
                        (incf i)))))
    (babel:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                            :encoding :utf-8)))

(defun lines (string)
  "The lines of STRING, split at LF."
  (loop for start = 0 then (1+ end)
        for end = (position #\Newline string :start start)
        collect (subseq string start end)
        while end))

(defun header-lines (message-string)
  "The header section of MESSAGE-STRING, LF line endings, one string per
physical line."
  (let ((end (search (format nil "~%~%") message-string)))
    (lines (subseq message-string 0 end))))
