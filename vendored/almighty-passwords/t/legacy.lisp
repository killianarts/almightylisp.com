(defpackage #:almighty-passwords/t/legacy
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:almighty-passwords)))

(in-package #:almighty-passwords/t/legacy)

;;;; PBKDF2 hashes from cl-pass: PBKDF2$<digest>:<iterations>$<salt>$<hash>.

;; PBKDF2-HMAC vectors for "password" and the salt "salt" (73616c74). RFC 6070
;; has the SHA-1 ones. The others are the usual ones, and match Python's
;; hashlib.pbkdf2_hmac.
(defparameter *vectors*
  '(("PBKDF2$SHA1:1$73616c74$0c60c80f961f0e71f3a9b524af6012062fe037a6")
    ("PBKDF2$SHA256:1$73616c74$120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b")
    ("PBKDF2$SHA256:2$73616c74$ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43")
    ("PBKDF2$SHA512:1$73616c74$867f70cf1ade02cff3752599a3a53dc4af34c7a669815ae5d513554e1c8cf252c02d470a285a0501bad999bfe943c08f050235d7d68b1da55e63f73b60a57fce")))

(defun lowercase-digest-name (hash)
  "HASH with its digest's name in lowercase, as older Ironclads write it."
  (let ((colon (position #\: hash)))
    (concatenate 'string "PBKDF2$" (string-downcase (subseq hash 7 colon)) (subseq hash colon))))

(define-test known-answers-verify ()
  (dolist (entry *vectors*)
    (let ((hash (first entry)))
      (assert-true (pw:verify-password "password" hash) hash)
      (assert-true (pw:verify-password "password" (lowercase-digest-name hash)) hash)
      (assert-true (pw:verify-password "password" (string-upcase hash)) hash)
      (assert-eq nil (pw:verify-password "Password" hash) hash)
      (assert-eq nil (pw:verify-password "" hash) hash)
      (assert-true (pw:usable-password-p hash) hash))))

(define-test hashes-from-cl-pass-verify ()
  ;; cl-pass calls this Ironclad function, with the password's UTF-8 octets.
  (dolist (digest '(:sha1 :sha256 :sha512))
    (dolist (password '("correct horse" "パスワード🔑" ""))
      (let ((hash (ironclad:pbkdf2-hash-password-to-combined-string
                   (trivial-utf-8:string-to-utf-8-bytes password)
                   :salt (ironclad:hex-string-to-byte-array "000102030405060708090a0b0c0d0e0f")
                   :digest digest :iterations 20000)))
        (assert-equal 0 (search "PBKDF2$" hash))
        (assert-true (pw:verify-password password hash) hash)
        (assert-true (pw:verify-password password (lowercase-digest-name hash)) hash)
        (assert-eq nil (pw:verify-password (concatenate 'string password "x") hash) hash)))))

(define-test hashes-from-cl-pass-need-a-rehash ()
  (dolist (entry *vectors*)
    (assert-true (pw:password-needs-rehash-p (first entry)))
    (assert-true (pw:password-needs-rehash-p (first entry) :memory 64 :iterations 1))))

(define-test signing-in-replaces-a-cl-pass-hash ()
  ;; The flow the README shows.
  (let ((stored (first (first *vectors*)))
        (password "password"))
    (assert-true (pw:verify-password password stored))
    (when (pw:password-needs-rehash-p stored :memory 64 :iterations 1)
      (setf stored (pw:hash-password password :memory 64 :iterations 1)))
    (assert-true (pw:verify-password password stored))
    (assert-eq nil (pw:password-needs-rehash-p stored :memory 64 :iterations 1))))

(define-test a-cut-hash-matches-nothing ()
  ;; PBKDF2 output starts the same whatever its length. A digest cut short must
  ;; not match, or cutting a hash would weaken it.
  (let ((hash (first (second *vectors*))))
    (dotimes (cut 62)
      (when (plusp cut)
        (let ((shorter (subseq hash 0 (- (length hash) cut))))
          (assert-eq nil (pw:verify-password "password" shorter) shorter)
          (assert-eq nil (pw:usable-password-p shorter) shorter))))))

(define-test the-iteration-limit-is-adjustable ()
  (let ((hash (first (first *vectors*))))
    (let ((pw:*max-legacy-iterations* 0))
      (assert-eq nil (pw:verify-password "password" hash)))
    (assert-true (pw:verify-password "password" hash))
    (assert-true (pw:verify-password "password" "PBKDF2$SHA1:1$73616c74$0c60c80f961f0e71f3a9b524af6012062fe037a6"))
    (let ((pw:*max-legacy-iterations* 1))
      (assert-true (pw:verify-password "password" hash))
      (assert-eq nil (pw:verify-password
                      "password"
                      "PBKDF2$SHA256:2$73616c74$ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43")))))
