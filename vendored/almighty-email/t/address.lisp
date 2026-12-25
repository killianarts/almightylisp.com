(defpackage #:almighty-email/t/address
  (:use #:cl #:lisp-unit2 #:almighty-email/t/suite)
  (:local-nicknames (#:email #:almighty-email)))

(in-package #:almighty-email/t/address)

(defun parts (address)
  (list (email:address-display-name address) (email:address-local-part address)
        (email:address-domain address)))

(define-test parsing-the-usual-forms ()
  (assert-equal '(nil "taro" "example.jp") (parts (email:parse-address "taro@example.jp")))
  (assert-equal '(nil "taro" "example.jp") (parts (email:parse-address " <taro@example.jp> ")))
  (assert-equal '("Yamada Taro" "taro" "example.jp")
                (parts (email:parse-address "Yamada Taro <taro@example.jp>")))
  (assert-equal '("Smith, John" "john" "example.com")
                (parts (email:parse-address "\"Smith, John\" <john@example.com>")))
  (assert-equal '("say \"hi\"" "a" "b.test")
                (parts (email:parse-address "\"say \\\"hi\\\"\" <a@b.test>"))))

(define-test address-lists ()
  (assert-equal '("john@example.com" "jane@example.com" "x@y.test")
                (mapcar #'email:address-mailbox
                        (email:parse-address-list
                         "\"Smith, John\" <john@example.com>, jane@example.com,, x@y.test")))
  (assert-equal 3 (length (email:ensure-addresses
                           (list "a@b.test" (email:make-address "c@d.test") "e@f.test, ")))))

(define-test invalid-addresses ()
  (dolist (text '("no-at-sign" "@example.com" "taro@" "two words@example.com"
                  "taro@exa mple.com" "a..b@example.com" ".a@example.com"
                  "taro@example..com" "Name <taro@example.com" "<a@b.test> trailing"))
    (assert-error 'email:address-invalid (email:parse-address text) text)))

(define-test line-breaks-are-not-addresses ()
  (assert-error 'email:address-invalid
                (email:parse-address (format nil "a@b.test~c~cBcc: evil@x.test" #\Return #\Newline)))
  (assert-error 'email:address-invalid
                (email:make-address "a@b.test" (format nil "Name~%Bcc: evil@x.test"))))

(define-test display-names-in-headers ()
  (assert-equal "Yamada Taro <taro@example.jp>"
                (email:format-address (email:parse-address "Yamada Taro <taro@example.jp>")))
  (assert-equal "\"Smith, John\" <john@example.com>"
                (email:format-address (email:make-address "john@example.com" "Smith, John")))
  (assert-equal "\"say \\\"hi\\\"\" <a@b.test>"
                (email:format-address (email:make-address "a@b.test" "say \"hi\"")))
  (assert-equal "taro@example.jp" (email:format-address (email:make-address "taro@example.jp"))))

(define-test only-the-display-name-is-encoded ()
  (let ((formatted (email:format-address (email:make-address "taro@example.jp" "山田 太郎"))))
    (assert-true (search "<taro@example.jp>" formatted))
    (assert-true (email:ascii-p formatted))
    (assert-equal "山田 太郎 <taro@example.jp>" (decode-encoded-words formatted))))

(define-test unicode-domains ()
  (let ((address (email:make-address "taro@例え.jp")))
    (assert-equal "taro@xn--r8jz45g.jp" (email:envelope-mailbox address email:*smtp-policy*))
    (assert-equal "taro@例え.jp" (email:envelope-mailbox address email:*smtputf8-policy*))))

(define-test unicode-local-parts-need-smtputf8 ()
  (let ((address (email:make-address "山田@example.jp")))
    (assert-error 'email:address-invalid (email:envelope-mailbox address email:*smtp-policy*))
    (assert-equal "山田@example.jp" (email:envelope-mailbox address email:*smtputf8-policy*))
    (assert-equal "山田 <山田@example.jp>"
                  (email:format-address (email:make-address "山田@example.jp" "山田")
                                        email:*smtputf8-policy*))))
