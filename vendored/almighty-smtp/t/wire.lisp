(defpackage #:almighty-smtp/t/wire
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:smtp #:almighty-smtp)))

(in-package #:almighty-smtp/t/wire)

(defun octet-stream (&rest lines)
  "A binary input stream holding LINES, each ending in CRLF."
  (flexi-streams:make-in-memory-input-stream
   (babel:string-to-octets (format nil "~{~a~c~c~}"
                                   (loop for line in lines
                                         append (list line #\Return #\Newline)))
                           :encoding :utf-8)))

(define-test reply-lines-parse ()
  (assert-equal '(250 nil "OK") (multiple-value-list (smtp:parse-reply-line "250 OK")))
  (assert-equal '(250 t "SIZE 1000") (multiple-value-list (smtp:parse-reply-line "250-SIZE 1000")))
  (assert-equal '(354 nil "") (multiple-value-list (smtp:parse-reply-line "354"))))

(define-test malformed-reply-lines ()
  (dolist (line '("" "25" "hello" "250OK" "abc def" "999 no such class" "100 too low"))
    (assert-error 'smtp:smtp-protocol-error (smtp:parse-reply-line line) line)))

(define-test multi-line-replies ()
  (let ((reply (smtp:read-reply (octet-stream "250-mail.test" "250-PIPELINING" "250 SMTPUTF8"))))
    (assert-eql 250 (smtp:reply-code reply))
    (assert-equal '("mail.test" "PIPELINING" "SMTPUTF8") (smtp:reply-lines reply))
    (assert-eql 2 (smtp:reply-class reply))
    (assert-true (smtp:positive-reply-p reply))))

(define-test replies-must-agree-on-their-code ()
  (assert-error 'smtp:smtp-protocol-error
                (smtp:read-reply (octet-stream "250-first" "550 second"))))

(define-test bare-lf-ends-a-line ()
  (let ((stream (flexi-streams:make-in-memory-input-stream
                 (babel:string-to-octets (format nil "220 hi~%") :encoding :utf-8))))
    (assert-equal '("hi") (smtp:reply-lines (smtp:read-reply stream)))))

(define-test end-of-file-is-a-connection-error ()
  (assert-error 'smtp:smtp-connection-error
                (smtp:read-reply (flexi-streams:make-in-memory-input-stream
                                  (babel:string-to-octets "250-half" :encoding :utf-8)))))

(define-test overlong-lines-are-refused ()
  (let ((smtp:*maximum-line-length* 10))
    (assert-error 'smtp:smtp-protocol-error
                  (smtp:read-reply (octet-stream "250 this line is too long")))))

(define-test utf-8-replies ()
  (assert-equal '("ようこそ")
                (smtp:reply-lines (smtp:read-reply (octet-stream "220 ようこそ")))))
