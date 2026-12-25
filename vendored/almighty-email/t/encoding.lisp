(defpackage #:almighty-email/t/encoding
  (:use #:cl #:lisp-unit2 #:almighty-email/t/suite)
  (:local-nicknames (#:email #:almighty-email)))

(in-package #:almighty-email/t/encoding)

(define-test base64-lines ()
  (assert-equal "" (email:encode-base64 (email:utf-8-octets "")))
  ;; RFC 4648, section 10.
  (assert-equal "Zm9vYmFy" (email:encode-base64 (email:utf-8-octets "foobar")))
  (let ((lines (lines (email:encode-base64 (make-array 100 :element-type '(unsigned-byte 8)
                                                           :initial-element 0)))))
    (assert-equal '(76 60) (mapcar #'length lines))))

(define-test quoted-printable-escapes ()
  (assert-equal "a=3Db" (email:encode-quoted-printable "a=b"))
  (assert-equal "caf=C3=A9" (email:encode-quoted-printable "café"))
  (assert-equal "tab	inside" (email:encode-quoted-printable "tab	inside")))

(define-test quoted-printable-trailing-space ()
  ;; RFC 2045, section 6.7, rule 3: whitespace at the end of a line is encoded.
  (assert-equal (format nil "end=20~%next=09") (email:encode-quoted-printable (format nil "end ~%next	"))))

(define-test quoted-printable-soft-breaks ()
  (let* ((text (make-string 200 :initial-element #\a))
         (encoded (email:encode-quoted-printable text)))
    (assert-true (every (lambda (line) (<= (length line) 76)) (lines encoded)))
    (assert-equal text (decode-quoted-printable encoded))))

(define-test quoted-printable-never-splits-an-escape ()
  (let* ((text (format nil "~a~a" (make-string 74 :initial-element #\a) "éééé"))
         (encoded (email:encode-quoted-printable text)))
    (dolist (line (lines encoded))
      (assert-true (<= (length line) 76) line)
      ;; A line ends with a soft break or a whole =XX, never a partial one.
      (let ((equals (position #\= line :from-end t)))
        (when equals
          (assert-true (or (= equals (1- (length line))) (<= (+ equals 3) (length line))) line))))
    (assert-equal text (decode-quoted-printable encoded))))

(define-test quoted-printable-round-trip ()
  (let ((text (format nil "こんにちは、世界。~%Line two = 2~%.leading period~%")))
    (assert-equal (string-right-trim '(#\Newline) text)
                  (decode-quoted-printable (email:encode-quoted-printable text)))))

(define-test encoded-words ()
  (assert-equal '("=?utf-8?b?w6k=?=") (email:encode-words "é"))
  (assert-equal "Keld Jørn Simonsen"
                (decode-encoded-words (format nil "~{~a~^ ~}" (email:encode-words "Keld Jørn Simonsen")))))

(define-test encoded-words-stay-short-and-whole ()
  (let* ((text (make-string 100 :initial-element #\あ))
         (words (email:encode-words text)))
    (assert-true (> (length words) 1))
    (assert-true (every (lambda (word) (<= (length word) 75)) words))
    ;; Every word decodes on its own, so no character was split between two.
    (dolist (word words)
      (assert-true (every (lambda (char) (char= char #\あ)) (decode-encoded-words word))))
    (assert-equal text (decode-encoded-words (format nil "~{~a~^ ~}" words)))))

(define-test rfc-2231-values ()
  (assert-equal "utf-8''%E8%AB%8B%E6%B1%82%E6%9B%B8.pdf" (email:encode-parameter-value "請求書.pdf"))
  (assert-equal "utf-8''a%20b%3Bc" (email:encode-parameter-value "a b;c")))

(define-test random-tokens ()
  (assert-eql 24 (length (email:random-token)))
  (assert-false (string= (email:random-token) (email:random-token))))
