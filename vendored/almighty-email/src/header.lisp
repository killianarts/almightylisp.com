(defpackage #:almighty-email/header
  (:use #:cl
        #:almighty-email/conditions
        #:almighty-email/policy
        #:almighty-email/encoding
        #:almighty-email/address)
  (:export #:check-header-name #:check-header-value
           #:unstructured-words #:fold-header
           #:write-header #:write-address-header #:write-unstructured-header))

(in-package #:almighty-email/header)

;;;; Header fields: checked, encoded and folded.
;;;
;;; A header's value is a list of words. FOLD-HEADER puts them on one line
;;; and breaks the line before a word when it would pass the policy's
;;; length. An encoded-word is a single word, so it's never broken.

(defun check-header-name (name)
  "Signal HEADER-INVALID unless NAME is printable ASCII without a colon."
  (when (or (string= name "")
            (notevery (lambda (char) (and (char< #\Space char (code-char 127))
                                          (char/= char #\:)))
                      name))
    (error 'header-invalid :name name
                           :reason "a header name is printable ASCII, without spaces or colons"))
  name)

(defun check-header-value (name value)
  "Signal HEADER-INVALID if VALUE contains a line break or a NUL. A line
break would end the header, and could start another, such as Bcc."
  (when (find-if (lambda (char) (member char '(#\Return #\Newline #\Nul))) value)
    (error 'header-invalid :name name :value value
                           :reason "the value contains a line break"))
  value)

(defun unstructured-words (value policy)
  "The words of VALUE, a header's free text such as a subject. Under an ASCII
policy, runs of words that need it become encoded-words."
  (let ((words (loop for start = 0 then (1+ end)
                     for end = (position #\Space value :start start)
                     collect (subseq value start end)
                     while end)))
    (if (policy-utf-8-p policy)
        words
        (let ((result '())
              (run '()))
          (flet ((flush ()
                   ;; The spaces inside a run go inside the encoded text:
                   ;; a decoder drops the space between two encoded-words.
                   (when run
                     (dolist (word (encode-words (format nil "~{~a~^ ~}" (reverse run))))
                       (push word result))
                     (setf run '()))))
            (dolist (word words)
              (if (encoded-word-needed-p word)
                  (push word run)
                  (progn (flush) (push word result))))
            (flush))
          (nreverse result)))))

(defun fold-header (name words policy)
  "The header NAME with WORDS as its value, folded for POLICY. Lines break
only between words. Signal HEADER-INVALID if a line must pass 998
characters."
  (let ((max (policy-max-line-length policy))
        (newline (policy-newline policy))
        (column (1+ (length name))))
    (with-output-to-string (out)
      (write-string name out)
      (write-char #\: out)
      (loop for word in words
            for first = t then nil
            do (when (and (not first) (> (+ column 1 (length word)) max))
                 (write-string newline out)
                 (setf column 0))
               (write-char #\Space out)
               (write-string word out)
               (incf column (1+ (length word)))
               (when (> column 998)
                 (error 'header-invalid :name name
                                        :reason "a word is too long for a header line"))))))

(defun write-header (stream name words policy)
  "Write the header NAME with WORDS, folded, and a line ending."
  (check-header-name name)
  (write-string (fold-header name words policy) stream)
  (write-string (policy-newline policy) stream))

(defun write-unstructured-header (stream name value policy)
  "Write a free-text header, such as Subject."
  (check-header-value name value)
  (write-header stream name (unstructured-words value policy) policy))

(defun write-address-header (stream name addresses policy)
  "Write a header listing ADDRESSES, separated by commas."
  (write-header stream name
                (loop for (address . more) on addresses
                      for words = (address-header-words address policy)
                      append (if more
                                 (append (butlast words)
                                         (list (format nil "~a," (car (last words)))))
                                 words))
                policy))
