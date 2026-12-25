(defpackage #:almighty-passwords/t/hashing
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:almighty-passwords)
                    (#:hashing #:almighty-passwords/hashing)))

(in-package #:almighty-passwords/t/hashing)

;;;; Argon2id hashes: making them, checking them, and keeping them current.
;;;; Most tests hash with little memory, to run fast.

(defmacro quickly (&body body)
  `(pw:with-parameters (:memory 64 :iterations 1) ,@body))

(defun with-salt-and-digest (salt-octets digest-octets)
  "An Argon2id hash with m=64 and t=1, a salt of SALT-OCTETS and a digest of
DIGEST-OCTETS, both made from the password \"a\"."
  (let ((salt (ironclad:random-data salt-octets)))
    (format nil "$argon2id$v=19$m=64,t=1,p=1$~A$~A"
            (almighty-passwords/encoding:encode-base64 salt)
            (almighty-passwords/encoding:encode-base64
             (ironclad:derive-key (ironclad:make-kdf :argon2id :block-count 64)
                                  (coerce #(97) '(simple-array (unsigned-byte 8) (*)))
                                  salt 1 digest-octets)))))

(define-test round-trip ()
  (quickly
    (let ((hash (pw:hash-password "correct horse battery staple")))
      (assert-true (stringp hash))
      (assert-true (pw:verify-password "correct horse battery staple" hash))
      (assert-eq nil (pw:verify-password "wrong" hash))
      (assert-eq nil (pw:verify-password "" hash))
      (assert-eq nil (pw:verify-password "correct horse battery stapl" hash)))))

(define-test hashes-have-the-standard-form ()
  (quickly
    (assert-equal 0 (search "$argon2id$v=19$m=64,t=1,p=1$" (pw:hash-password "a"))))
  (let ((hash (pw:hash-password "a" :memory 8 :iterations 3)))
    (assert-equal 0 (search "$argon2id$v=19$m=8,t=3,p=1$" hash))
    ;; An unpadded 16-octet salt is 22 characters, and a 32-octet digest 43.
    (let* ((fields (loop with start = 0
                         for end = (position #\$ hash :start start)
                         collect (subseq hash start end)
                         while end do (setf start (1+ end)))))
      (assert-equal 6 (length fields))
      (assert-equal 22 (length (fifth fields)))
      (assert-equal 43 (length (sixth fields)))
      (assert-false (find #\= (concatenate 'string (fifth fields) (sixth fields)))))))

(define-test the-defaults-are-the-owasp-ones ()
  (assert-equal 19456 pw:*default-memory*)
  (assert-equal 2 pw:*default-iterations*)
  (assert-equal 1024 pw:*max-password-length*)
  (assert-equal 4 (pw:concurrency-limit))
  (assert-equal 0 (search "$argon2id$v=19$m=19456,t=2,p=1$" (pw:hash-password "a"))))

(define-test hashes-are-salted ()
  (quickly
    (let ((one (pw:hash-password "same password"))
          (two (pw:hash-password "same password")))
      (assert-false (string= one two))
      (assert-true (pw:verify-password "same password" one))
      (assert-true (pw:verify-password "same password" two)))))

(define-test hashes-do-not-hold-the-password ()
  (quickly
    (let ((hash (pw:hash-password "hunter2")))
      (assert-false (search "hunter2" hash)))))

(define-test passwords-may-use-any-characters ()
  (quickly
    (dolist (password (list "パスワード🔑" "pässwörd" "a b" (format nil "line~%break")
                            (string (code-char 0)) ""))
      (let ((hash (pw:hash-password password)))
        (assert-true (pw:verify-password password hash) password)
        (assert-eq nil (pw:verify-password (concatenate 'string password "x") hash))))))

;; What the argon2 program, the reference implementation, prints.
(define-test hashes-of-the-reference-implementation-verify ()
  (assert-true (pw:verify-password
                "password"
                "$argon2id$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4"))
  (assert-eq nil (pw:verify-password
                  "Password"
                  "$argon2id$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4"))
  ;; The defaults. Memory that 4 doesn't divide. A 16-octet digest. UTF-8.
  (assert-true (pw:verify-password
                "correct horse"
                "$argon2id$v=19$m=19456,t=2,p=1$c29tZXNhbHQxMjM0$O5zHXCul3QZtk6pDRka0fbON4joEQFzY8FdFFIpEO7k"))
  (assert-true (pw:verify-password
                "correct horse"
                "$argon2id$v=19$m=1001,t=3,p=1$c29tZXNhbHQxMjM0$uSShCY91BmEtkfNnqrjJlUtCREDOqOA+NRLv4jk7Nsg"))
  (assert-true (pw:verify-password
                "パスワード🔑"
                "$argon2id$v=19$m=64,t=1,p=1$YW5vdGhlcnNhbHQ5OQ$dXfvMBrs788Th70StTYlCruWjQI5MoVjqkmTE0fFyDY"))
  (assert-true (pw:verify-password
                "パスワード🔑"
                "$argon2id$v=19$m=64,t=1,p=1$YW5vdGhlcnNhbHQ5OQ$M8d9HFFN/QvxgoBgYSSEGw")))

(define-test odd-memory-sizes-round-trip ()
  (let ((hash (pw:hash-password "a" :memory 1001 :iterations 1)))
    (assert-true (pw:verify-password "a" hash))))

(define-test keyword-arguments-replace-the-defaults ()
  (assert-equal 0 (search "$argon2id$v=19$m=100,t=2,p=1$"
                          (pw:hash-password "a" :memory 100)))
  (assert-equal 0 (search "$argon2id$v=19$m=19456,t=1,p=1$"
                          (pw:hash-password "a" :iterations 1))))

(define-test with-parameters-binds-the-defaults ()
  (pw:with-parameters (:memory 100 :iterations 3)
    (assert-equal 0 (search "$argon2id$v=19$m=100,t=3,p=1$" (pw:hash-password "a")))
    (pw:with-parameters (:iterations 1)
      (assert-equal 0 (search "$argon2id$v=19$m=100,t=1,p=1$" (pw:hash-password "a")))))
  (assert-equal 19456 pw:*default-memory*)
  (assert-equal 2 pw:*default-iterations*))

(define-test hashing-refuses-parameters-out-of-range ()
  (dolist (memory '(0 7 -1 1.5 "64" nil 262145))
    (assert-error 'pw:invalid-parameter-error (pw:hash-password "a" :memory memory :iterations 1)
                  memory))
  (dolist (iterations '(0 -1 21 101 2.0 "1" nil))
    (assert-error 'pw:invalid-parameter-error (pw:hash-password "a" :memory 64 :iterations iterations)
                  iterations))
  (let ((condition (handler-case (pw:hash-password "a" :memory 7)
                     (pw:invalid-parameter-error (condition) condition))))
    (assert-eq :memory (pw:invalid-parameter-error-parameter condition))
    (assert-equal 7 (pw:invalid-parameter-error-value condition))
    (assert-equal 8 (pw:invalid-parameter-error-minimum condition))
    (assert-equal 262144 (pw:invalid-parameter-error-maximum condition))
    (assert-typep 'pw:password-error condition)
    (assert-true (search "memory must be an integer from 8 to 262144, not 7"
                         (princ-to-string condition)))))

(define-test the-limits-default-to-a-gigabyte-at-most ()
  (assert-equal 262144 pw:*max-memory*)
  (assert-equal 20 pw:*max-iterations*)
  (assert-equal 1048576 (* (pw:concurrency-limit) pw:*max-memory*))
  (assert-error 'pw:invalid-parameter-error (pw:hash-password "a" :memory 262145 :iterations 1))
  (assert-error 'pw:invalid-parameter-error (pw:hash-password "a" :memory 64 :iterations 21))
  (assert-eq nil (pw:verify-password
                  "a" "$argon2id$v=19$m=262145,t=1,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4"))
  (assert-eq nil (pw:verify-password
                  "a" "$argon2id$v=19$m=64,t=21,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4")))

(define-test the-limits-are-adjustable ()
  (let ((pw:*max-memory* 128))
    (assert-error 'pw:invalid-parameter-error (pw:hash-password "a" :memory 129 :iterations 1))
    (assert-true (pw:verify-password "a" (pw:hash-password "a" :memory 128 :iterations 1)))))

(define-test hashing-needs-a-string ()
  (assert-error 'type-error (pw:hash-password nil))
  (assert-error 'type-error (pw:hash-password 42))
  (assert-error 'type-error (pw:hash-password #(1 2 3))))

;;; The longest password ---------------------------------------------------------------

(define-test passwords-have-a-greatest-length ()
  (quickly
    (let ((longest (make-string 1024 :initial-element #\語))
          (too-long (make-string 1025 :initial-element #\語)))
      (let ((hash (pw:hash-password longest)))
        (assert-true (pw:verify-password longest hash))
        (assert-eq nil (pw:verify-password too-long hash)))
      (let ((condition (handler-case (pw:hash-password too-long)
                         (pw:password-too-long-error (condition) condition))))
        (assert-typep 'pw:password-too-long-error condition)
        (assert-typep 'pw:password-error condition)
        (assert-equal 1025 (pw:password-too-long-error-length condition))
        (assert-equal 1024 (pw:password-too-long-error-limit condition))
        (assert-true (search "at most 1024 characters" (princ-to-string condition)))))))

(define-test the-greatest-length-is-adjustable ()
  (quickly
    (pw:with-parameters (:max-password-length 5)
      (let ((hash (pw:hash-password "12345")))
        (assert-true (pw:verify-password "12345" hash))
        (assert-eq nil (pw:verify-password "123456" hash))
        (assert-error 'pw:password-too-long-error (pw:hash-password "123456"))))))

(define-test the-greatest-length-counts-characters-not-octets ()
  (quickly
    (pw:with-parameters (:max-password-length 3)
      (assert-true (pw:verify-password "語語語" (pw:hash-password "語語語"))))))

;;; Keeping hashes current -------------------------------------------------------------

(define-test current-hashes-need-no-rehash ()
  (let ((hash (pw:hash-password "a" :memory 64 :iterations 1)))
    (assert-eq nil (pw:password-needs-rehash-p hash :memory 64 :iterations 1))
    (assert-eq nil (pw:with-parameters (:memory 64 :iterations 1)
                     (pw:password-needs-rehash-p hash)))))

(define-test hashes-with-other-parameters-need-a-rehash ()
  (let ((hash (pw:hash-password "a" :memory 64 :iterations 1)))
    (assert-true (pw:password-needs-rehash-p hash :memory 65 :iterations 1))
    (assert-true (pw:password-needs-rehash-p hash :memory 64 :iterations 2))
    ;; The defaults are not 64 and 1.
    (assert-true (pw:password-needs-rehash-p hash))))

(define-test hashes-of-other-sizes-need-a-rehash ()
  ;; The parameters match, so the size alone decides.
  ;; From argon2: m=64, t=1, 16-octet digest and a 13-octet salt.
  (let ((sixteen "$argon2id$v=19$m=64,t=1,p=1$YW5vdGhlcnNhbHQ5OQ$M8d9HFFN/QvxgoBgYSSEGw"))
    (assert-true (pw:verify-password "パスワード🔑" sixteen))
    (assert-true (pw:password-needs-rehash-p sixteen :memory 64 :iterations 1)))
  ;; An 8-octet salt with a 32-octet digest.
  (let ((hash (with-salt-and-digest 8 32)))
    (assert-true (pw:usable-password-p hash))
    (assert-true (pw:password-needs-rehash-p hash :memory 64 :iterations 1)))
  ;; A 16-octet digest with a 16-octet salt, and a 15-octet salt.
  (assert-true (pw:password-needs-rehash-p (with-salt-and-digest 16 16) :memory 64 :iterations 1))
  (assert-true (pw:password-needs-rehash-p (with-salt-and-digest 15 32) :memory 64 :iterations 1))
  ;; A longer digest is not what hash-password makes. A longer salt is as good.
  (assert-true (pw:password-needs-rehash-p (with-salt-and-digest 16 64) :memory 64 :iterations 1))
  (assert-eq nil (pw:password-needs-rehash-p (with-salt-and-digest 32 32) :memory 64 :iterations 1))
  ;; 16 and 32 are current.
  (assert-eq nil (pw:password-needs-rehash-p (with-salt-and-digest 16 32) :memory 64 :iterations 1)))

(define-test hashes-of-the-default-parameters-need-no-rehash ()
  (assert-eq nil (pw:password-needs-rehash-p (pw:hash-password "a")))
  ;; Another program's hash has the defaults' parameters but a 12-octet salt.
  (assert-true (pw:password-needs-rehash-p
                "$argon2id$v=19$m=19456,t=2,p=1$c29tZXNhbHQxMjM0$O5zHXCul3QZtk6pDRka0fbON4joEQFzY8FdFFIpEO7k")))

(define-test damaged-hashes-need-a-rehash ()
  (dolist (hash (list nil "" "!" 42 (pw:make-unusable-password) "$argon2id$v=19$m=64"
                      "$argon2id$v=19$m=64,t=1,p=4$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4"))
    (assert-true (pw:password-needs-rehash-p hash :memory 64 :iterations 1) hash)))

;;; Accounts without a password ---------------------------------------------------------

(define-test unusable-passwords-match-nothing ()
  (let ((one (pw:make-unusable-password))
        (two (pw:make-unusable-password)))
    (assert-true (stringp one))
    (assert-equal 0 (search "!" one))
    (assert-equal 41 (length one))
    (assert-false (string= one two))
    (assert-eq nil (pw:usable-password-p one))
    (dolist (password (list "" "!" one (subseq one 1)))
      (assert-eq nil (pw:verify-password password one) password))))

(define-test usable-passwords-are-valid-hashes ()
  (assert-true (pw:usable-password-p (pw:hash-password "a" :memory 64 :iterations 1)))
  (assert-eq t (pw:usable-password-p "$argon2id$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4"))
  (assert-eq nil (pw:usable-password-p nil))
  (assert-eq nil (pw:usable-password-p "")))

;;; Unknown accounts -------------------------------------------------------------------

(define-test the-dummy-password-matches-nothing ()
  (assert-eq nil (pw:verify-dummy-password "anything" :memory 64 :iterations 1))
  (assert-eq nil (pw:verify-dummy-password "" :memory 64 :iterations 1))
  (assert-eq nil (pw:verify-dummy-password nil :memory 64 :iterations 1))
  (assert-eq nil (pw:verify-dummy-password (make-string 2000 :initial-element #\a)
                                           :memory 64 :iterations 1)))

(define-test the-dummy-hash-follows-the-parameters ()
  (clrhash hashing::*dummy-hashes*)
  (pw:verify-dummy-password "a" :memory 64 :iterations 1)
  (let ((first (gethash '(64 1) hashing::*dummy-hashes*)))
    (assert-true first)
    (assert-equal 0 (search "$argon2id$v=19$m=64,t=1,p=1$" first))
    ;; It is made once for each pair, and kept.
    (pw:verify-dummy-password "b" :memory 64 :iterations 1)
    (assert-eq first (gethash '(64 1) hashing::*dummy-hashes*))
    (pw:verify-dummy-password "a" :memory 72 :iterations 2)
    (assert-equal 0 (search "$argon2id$v=19$m=72,t=2,p=1$"
                            (gethash '(72 2) hashing::*dummy-hashes*)))
    (assert-eq first (gethash '(64 1) hashing::*dummy-hashes*))
    (assert-equal 2 (hash-table-count hashing::*dummy-hashes*))))

(define-test the-dummy-password-uses-the-defaults ()
  (clrhash hashing::*dummy-hashes*)
  (quickly (pw:verify-dummy-password "a"))
  (assert-true (gethash '(64 1) hashing::*dummy-hashes*)))

(define-test the-dummy-password-refuses-parameters-out-of-range ()
  (assert-error 'pw:invalid-parameter-error (pw:verify-dummy-password "a" :memory 0))
  (assert-error 'pw:invalid-parameter-error (pw:verify-dummy-password "a" :iterations 0)))

(define-test the-dummy-password-ignores-a-short-password-limit ()
  ;; The dummy hash has a password of its own, which the limit must not refuse.
  (clrhash hashing::*dummy-hashes*)
  (pw:with-parameters (:max-password-length 5 :memory 64 :iterations 1)
    (assert-eq nil (pw:verify-dummy-password "a"))
    (assert-eq nil (pw:verify-dummy-password "much too long")))
  (assert-true (gethash '(64 1) hashing::*dummy-hashes*)))

(define-test the-dummy-cache-stays-small ()
  (clrhash hashing::*dummy-hashes*)
  (loop for memory from 8 below 30 do (pw:verify-dummy-password "a" :memory memory :iterations 1))
  (assert-true (<= (hash-table-count hashing::*dummy-hashes*) 16)))
