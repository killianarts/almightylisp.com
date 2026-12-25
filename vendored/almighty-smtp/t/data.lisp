(defpackage #:almighty-smtp/t/data
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:smtp #:almighty-smtp)))

(in-package #:almighty-smtp/t/data)

(defun data (message)
  (babel:octets-to-string (smtp:prepare-data message) :encoding :utf-8))

(defun crlf (&rest lines)
  (format nil "~{~a~c~c~}" (loop for line in lines append (list line #\Return #\Newline))))

(define-test line-endings-become-crlf ()
  (assert-equal (crlf "a" "b" "c" "d" ".")
                (data (format nil "a~c~cb~cc~cd" #\Return #\Newline #\Newline #\Return))))

(define-test the-last-line-gets-a-line-ending ()
  (assert-equal (crlf "no newline" ".") (data "no newline"))
  (assert-equal (crlf "newline" ".") (data (format nil "newline~%"))))

(define-test leading-periods-are-doubled ()
  ;; RFC 5321, section 4.5.2.
  (assert-equal (crlf ".." "..hidden" "a.b" "..." ".")
                (data (format nil ".~%.hidden~%a.b~%..~%"))))

(define-test an-empty-message ()
  (assert-equal (crlf ".") (data "")))

(define-test octets-pass-through ()
  (let ((octets (babel:string-to-octets (format nil "Subject: é~%~%body") :encoding :utf-8)))
    (assert-equal (crlf "Subject: é" "" "body" ".") (data octets))))

(define-test eight-bit-data ()
  (assert-false (smtp:eight-bit-p (smtp:prepare-data "plain")))
  (assert-true (smtp:eight-bit-p (smtp:prepare-data "café"))))
