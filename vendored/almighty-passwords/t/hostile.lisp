(defpackage #:almighty-passwords/t/hostile
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:almighty-passwords)))

(in-package #:almighty-passwords/t/hostile)

;;;; Stored hashes that are damaged, or made to cause trouble. Checking
;;;; them never signals, never takes long, and never succeeds.

(defparameter *reference*
  "$argon2id$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4")

(defparameter *legacy*
  "PBKDF2$SHA1:1$73616c74$0c60c80f961f0e71f3a9b524af6012062fe037a6")

(defun with-field (hash index replacement)
  "HASH with the field of INDEX, counting $-separated fields from 0, replaced."
  (let ((fields (loop with start = 0
                      for end = (position #\$ hash :start start)
                      collect (subseq hash start end)
                      while end do (setf start (1+ end)))))
    (setf (nth index fields) replacement)
    (format nil "~{~A~^$~}" fields)))

(defun hostile-hashes ()
  (append
   (list nil t 42 3.5 :keyword 'symbol #\a #(1 2 3) '("a") (make-array 3 :element-type '(unsigned-byte 8))
         "" "!" "$" "$$$" "$$$$$$" "garbage" "PBKDF2" "PBKDF2$" "PBKDF2$$$"
         "$argon2id" "$argon2id$" "argon2id"
         (pw:make-unusable-password)
         ;; Whitespace and stray characters.
         (format nil "~A~%" *reference*) (format nil "~A~C" *reference* #\Return)
         (format nil " ~A" *reference*) (format nil "~A " *reference*)
         (format nil "~A~C" *legacy* #\Newline) (format nil " ~A" *legacy*)
         (concatenate 'string *reference* "=")
         (concatenate 'string *reference* "$")
         (concatenate 'string *reference* "$extra")
         (concatenate 'string "x" *reference*)
         ;; The algorithm and version.
         (with-field *reference* 1 "argon2i") (with-field *reference* 1 "argon2d")
         (with-field *reference* 1 "ARGON2ID") (with-field *reference* 1 "")
         (with-field *reference* 2 "v=16") (with-field *reference* 2 "v=20")
         (with-field *reference* 2 "v=019") (with-field *reference* 2 "")
         ;; The parameters.
         (with-field *reference* 3 "m=0,t=2,p=1") (with-field *reference* 3 "m=7,t=2,p=1")
         (with-field *reference* 3 "m=-256,t=2,p=1") (with-field *reference* 3 "m=1048577,t=2,p=1")
         (with-field *reference* 3 "m=9999999,t=2,p=1")
         (with-field *reference* 3 "m=99999999999999999999,t=2,p=1")
         (with-field *reference* 3 "m=0256,t=2,p=1")
         (with-field *reference* 3 "m=256,t=0,p=1") (with-field *reference* 3 "m=256,t=21,p=1")
         (with-field *reference* 3 "m=256,t=101,p=1") (with-field *reference* 3 "m=262145,t=2,p=1")
         (with-field *reference* 3 "m=256,t=99999999,p=1")
         (with-field *reference* 3 "m=256,t=02,p=1")
         (with-field *reference* 3 "m=256,t=2,p=0") (with-field *reference* 3 "m=256,t=2,p=2")
         (with-field *reference* 3 "m=256,t=2,p=4") (with-field *reference* 3 "m=256,t=2,p=01")
         (with-field *reference* 3 "m=256,t=2") (with-field *reference* 3 "m=256,t=2,p=1,x=1")
         (with-field *reference* 3 "t=2,m=256,p=1") (with-field *reference* 3 "M=256,T=2,P=1")
         (with-field *reference* 3 "m=256, t=2, p=1") (with-field *reference* 3 "m=١٢٣,t=2,p=1")
         (with-field *reference* 3 "m=２５６,t=2,p=1") (with-field *reference* 3 "")
         ;; The salt and the digest.
         (with-field *reference* 4 "") (with-field *reference* 4 "c29tZXNhbHQ=")
         (with-field *reference* 4 "c29tZXNhbH") (with-field *reference* 4 "c29tZXN")
         (with-field *reference* 4 "c29tZXNhbHR") (with-field *reference* 4 "c29t ZXNhbHQ")
         (with-field *reference* 4 "c29tZXNhbHQ-") (with-field *reference* 4 "c29tZXNhbHQ_")
         (with-field *reference* 4 "c29tZXN") (with-field *reference* 4 "c29tZQ")
         (with-field *reference* 5 "") (with-field *reference* 5 "nf65EOgLrQMR")
         (with-field *reference* 5 "nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4=")
         (with-field *reference* 5 "nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/5")
         (with-field *reference* 5 "nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi_4")
         (with-field *reference* 5 (format nil "nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4~%"))
         ;; PBKDF2.
         (with-field *legacy* 0 "pbkdf2") (with-field *legacy* 0 "PBKDF3")
         (with-field *legacy* 1 "SHA1") (with-field *legacy* 1 ":1") (with-field *legacy* 1 "SHA1:")
         (with-field *legacy* 1 "SHA1:0") (with-field *legacy* 1 "SHA1:-1")
         (with-field *legacy* 1 "SHA1:x") (with-field *legacy* 1 "SHA1:01")
         (with-field *legacy* 1 "SHA1:1000001") (with-field *legacy* 1 "SHA1:99999999")
         (with-field *legacy* 1 "SHA1:99999999999999999999") (with-field *legacy* 1 "SHA1:1:1")
         (with-field *legacy* 1 "SHA1 :1") (with-field *legacy* 1 "NOSUCHDIGEST7:1")
         (with-field *legacy* 1 "MD5:1") (with-field *legacy* 1 "SHA384:1")
         (with-field *legacy* 1 "SHA3-256:1") (with-field *legacy* 1 "SHA256:1")
         (with-field *legacy* 2 "") (with-field *legacy* 2 "7") (with-field *legacy* 2 "73616c7")
         (with-field *legacy* 2 "73616c7g") (with-field *legacy* 2 "73 61")
         (with-field *legacy* 3 "") (with-field *legacy* 3 "0c60c80f961f0e71f3a9b524af6012062fe037a")
         (with-field *legacy* 3 "0c60c80f961f0e71f3a9b524af6012062fe037a6ff")
         (with-field *legacy* 3 "0c60c80f961f0e71f3a9b524af6012062fe037a6$")
         (with-field *legacy* 3 "0c60c80f961f0e71f3a9b524af6012062fe037aｇ")
         (concatenate 'string *legacy* "$"))
   ;; Truncations of both forms. A reference hash cut inside its digest keeps
   ;; 22 characters or more is still a hash, of another length, so it is
   ;; tested apart, below.
   (loop for end from 0 below (- (length *reference*) 21) collect (subseq *reference* 0 end))
   (loop for end from 0 below (length *legacy*) collect (subseq *legacy* 0 end))
   ;; Strings too long to be hashes.
   (list (make-string 100000 :initial-element #\a)
         (concatenate 'string "$argon2id$v=19$m=256,t=2,p=1$" (make-string 100000 :initial-element #\A))
         (concatenate 'string "PBKDF2$SHA1:1$73616c74$" (make-string 100000 :initial-element #\0)))))

(define-test hostile-hashes-match-nothing ()
  (dolist (hash (hostile-hashes))
    (let ((shown (if (and (stringp hash) (> (length hash) 100)) (subseq hash 0 100) hash)))
      (assert-eq nil (pw:verify-password "password" hash) shown)
      (assert-eq nil (pw:verify-password "" hash) shown)
      (assert-eq nil (pw:usable-password-p hash) shown)
      (assert-eq t (pw:password-needs-rehash-p hash) shown))))

(define-test a-digest-cut-short-matches-nothing ()
  ;; Argon2 mixes the digest's length into its work, so a shorter digest is
  ;; another hash, and it never matches.
  (loop for end from (- (length *reference*) 21) below (length *reference*)
        for cut = (subseq *reference* 0 end)
        do (assert-eq nil (pw:verify-password "password" cut) cut)))

(define-test the-test-hashes-are-good-ones ()
  ;; Each damaged hash above comes from one that works.
  (assert-true (pw:verify-password "password" *reference*))
  (assert-true (pw:verify-password "password" *legacy*))
  (assert-equal *reference* (with-field *reference* 3 "m=256,t=2,p=1")))

(define-test hostile-hashes-take-no-time ()
  ;; None of them asks for work, so none does any.
  (let ((start (get-internal-real-time)))
    (dolist (hash (hostile-hashes))
      (pw:verify-password "password" hash))
    (assert-true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 2))))

(define-test checking-never-signals ()
  (dolist (plaintext (list nil 42 :keyword #\a #(1) (make-string 1025 :initial-element #\a)))
    (assert-eq nil (pw:verify-password plaintext *reference*) plaintext)
    (assert-eq nil (pw:verify-password plaintext *legacy*) plaintext)
    (assert-eq nil (pw:verify-password plaintext nil) plaintext))
  (assert-eq nil (pw:verify-password nil nil)))

(define-test strings-of-any-kind-are-hashes ()
  (let ((adjustable (make-array (length *reference*) :element-type 'character
                                                    :fill-pointer t :adjustable t
                                                    :initial-contents *reference*))
        (base (coerce *reference* 'base-string)))
    (assert-true (pw:verify-password "password" adjustable))
    (assert-true (pw:verify-password "password" base))
    (assert-true (pw:verify-password (coerce "password" 'base-string) *reference*))))

(define-test unknown-digests-intern-no-keywords ()
  (let ((before (let ((count 0)) (do-all-symbols (symbol) (incf count)) count)))
    (dotimes (index 50)
      (let ((name (format nil "NOSUCHDIGEST~D" index)))
        (pw:verify-password "password" (format nil "PBKDF2$~A:1$73616c74$00" name))
        (pw:verify-password "password" (format nil "PBKDF2$~A:1$73616c74$0c60c80f961f0e71f3a9b524af6012062fe037a6" name))
        (pw:verify-password "password" (format nil "$~A$v=19$m=256,t=2,p=1$c29tZXNhbHQ$nf65EOgLrQMR/uIPnA4rEsF5h7TKyQwu9U1bMCHGi/4" name))
        (pw:usable-password-p (format nil "PBKDF2$~A:1$73616c74$00" name))
        (assert-eq nil (find-symbol name :keyword) name)
        (assert-eq nil (find-symbol (format nil "PBKDF2-~A" name) :keyword) name)))
    (assert-equal before (let ((count 0)) (do-all-symbols (symbol) (incf count)) count))))

(define-test limits-stop-work-before-it-starts ()
  ;; With the limits lowered, a hash that was fine asks for too much.
  (let ((hash (pw:hash-password "a" :memory 64 :iterations 3)))
    (assert-true (pw:verify-password "a" hash))
    (let ((pw:*max-memory* 63))
      (assert-eq nil (pw:verify-password "a" hash))
      (assert-eq nil (pw:usable-password-p hash)))
    (let ((pw:*max-iterations* 2))
      (assert-eq nil (pw:verify-password "a" hash))
      (assert-eq nil (pw:usable-password-p hash)))))
