(defpackage #:almighty-passwords/t/encoding
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:encoding #:almighty-passwords/encoding)))

(in-package #:almighty-passwords/t/encoding)

(defun bytes (string)
  (coerce (map 'vector #'char-code string) '(simple-array (unsigned-byte 8) (*))))

(define-test base64-matches-rfc-4648 ()
  ;; The vectors of RFC 4648, section 10, without the padding.
  (loop for (plain encoded) in '(("f" "Zg") ("fo" "Zm8") ("foo" "Zm9v") ("foob" "Zm9vYg")
                                 ("fooba" "Zm9vYmE") ("foobar" "Zm9vYmFy"))
        do (assert-equal encoded (encoding:encode-base64 (bytes plain)))
           (assert-equalp (bytes plain) (encoding:decode-base64 encoded))))

(define-test base64-round-trips-every-octet ()
  (let ((octets (coerce (loop for i below 256 collect i) '(simple-array (unsigned-byte 8) (*)))))
    (loop for length from 1 below 12
          for piece = (subseq octets (- 256 length))
          do (assert-equalp piece (encoding:decode-base64 (encoding:encode-base64 piece))))
    (assert-equalp octets (encoding:decode-base64 (encoding:encode-base64 octets)))))

(define-test base64-reads-one-spelling-only ()
  (dolist (text (list "" "Z" "Zg==" "Zm9v=" "Zh" "Zm9vYh" "Zm9v
" " Zm9v" "Zm9v " "Zm 9v" "Zm-v" "Zm_v" "Zm9vÿ" "Ｚm9v"))
    (assert-eq nil (encoding:decode-base64 text) text))
  (assert-equalp (bytes "foo") (encoding:decode-base64 "Zm9v")))

(define-test hex-reads-either-case ()
  (assert-equalp (bytes (list (code-char 0) (code-char 255)))
                 (encoding:decode-hex "00ff"))
  (assert-equalp (encoding:decode-hex "00ff") (encoding:decode-hex "00FF"))
  (dolist (text '("" "0" "abc" "0g" "0x" "00 " " 00" "００"))
    (assert-eq nil (encoding:decode-hex text) text))
  (assert-eq nil (encoding:decode-hex (format nil "00~%"))))

(define-test decimal-reads-plain-digits-only ()
  (assert-eql 0 (encoding:decode-decimal "0"))
  (assert-eql 19456 (encoding:decode-decimal "19456"))
  (assert-eql 9999999999 (encoding:decode-decimal "9999999999"))
  (dolist (text '("" "019456" "00" "-1" "+1" "1.5" "1e3" " 1" "1 " "12345678901" "١٢" "１２"))
    (assert-eq nil (encoding:decode-decimal text) text)))
