(defpackage #:almighty-email/t/header
  (:use #:cl #:lisp-unit2 #:almighty-email/t/suite)
  (:local-nicknames (#:email #:almighty-email)))

(in-package #:almighty-email/t/header)

(defun header (name value &optional (policy email:*display-policy*))
  (with-output-to-string (out)
    (email:write-unstructured-header out name value policy)))

(define-test short-headers-stay-on-one-line ()
  (assert-equal (format nil "Subject: Hello there~%") (header "Subject" "Hello there")))

(define-test long-headers-fold-at-78 ()
  (let* ((value (format nil "~{~a~^ ~}" (loop repeat 30 collect "word")))
         (lines (butlast (lines (header "Subject" value)))))
    (assert-true (> (length lines) 1))
    (assert-true (every (lambda (line) (<= (length line) 78)) lines))
    ;; Each continuation line starts with the space it folded at.
    (assert-true (every (lambda (line) (char= #\Space (char line 0))) (rest lines)))
    ;; Unfolding gives the value back.
    (assert-equal (format nil "Subject: ~a" value)
                  (format nil "~{~a~}" lines))))

(define-test non-ascii-subjects-are-encoded ()
  (let ((written (header "Subject" "パスワードの再設定 (password reset)")))
    (assert-true (email:ascii-p written))
    (assert-equal "Subject: パスワードの再設定 (password reset)"
                  (decode-encoded-words (format nil "~{~a~}" (butlast (lines written)))))))

(define-test encoded-words-keep-the-spaces-between-them ()
  (let ((written (header "Subject" "日本 語 test")))
    (assert-equal "Subject: 日本 語 test"
                  (decode-encoded-words (string-right-trim '(#\Newline) written)))))

(define-test text-that-looks-encoded-is-encoded ()
  (let ((written (header "Subject" "=?utf-8?q?not-really?=")))
    (assert-equal "Subject: =?utf-8?q?not-really?="
                  (decode-encoded-words (string-right-trim '(#\Newline) written)))
    (assert-false (search "?q?" written))))

(define-test utf-8-policy-writes-raw-utf-8 ()
  (assert-equal (format nil "Subject: こんにちは~c~c" #\Return #\Newline)
                (header "Subject" "こんにちは" email:*smtputf8-policy*)))

(define-test line-breaks-are-refused ()
  (dolist (value (list (format nil "Hi~c~cBcc: evil@x.test" #\Return #\Newline)
                       (format nil "Hi~%Bcc: evil@x.test")
                       (format nil "Hi~cBcc: evil@x.test" #\Return)))
    (assert-error 'email:header-invalid (header "Subject" value))))

(define-test bad-header-names ()
  (dolist (name '("" "Bad Name" "Colon:" "Ünicode"))
    (assert-error 'email:header-invalid (email:check-header-name name) name)))
