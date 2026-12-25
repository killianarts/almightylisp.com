(defpackage #:almighty-passwords/parse
  (:use #:cl)
  (:local-nicknames (#:encoding #:almighty-passwords/encoding)
                    (#:parameters #:almighty-passwords/parameters))
  (:export #:parse-hash
           #:stored-hash #:stored-hash-kind #:stored-hash-salt #:stored-hash-digest
           #:stored-hash-memory #:stored-hash-iterations #:stored-hash-digest-name))

(in-package #:almighty-passwords/parse)

;;;; Reading a stored hash. Two forms are known:
;;;;
;;;;   $argon2id$v=19$m=19456,t=2,p=1$<salt>$<digest>          (Argon2id)
;;;;   PBKDF2$SHA256:20000$<hex salt>$<hex digest>             (cl-pass)
;;;;
;;;; The parser works on the characters one field at a time. It interns no
;;;; symbols, and it gives up on a string too long to be either form.

(defstruct (stored-hash (:conc-name stored-hash-))
  (kind nil :type (member :argon2id :pbkdf2))
  (salt nil)
  (digest nil)
  ;; Argon2id only:
  (memory nil)
  ;; Argon2id iterations, or PBKDF2 iterations:
  (iterations nil)
  ;; PBKDF2 only, as an Ironclad digest name:
  (digest-name nil))

(defparameter +longest-hash+ 512
  "No hash of either form is longer than this.")

(defparameter +salt-octets+ '(8 . 64)
  "The fewest and most octets that an Argon2id salt has.")

(defparameter +digest-octets+ '(16 . 64)
  "The fewest and most octets that an Argon2id digest has.")

(defparameter +legacy-salt-octets+ '(1 . 64))

(defparameter +legacy-digests+
  '(("SHA1" :sha1 20) ("SHA256" :sha256 32) ("SHA512" :sha512 64))
  "(NAME DIGEST OCTETS): the digests of PBKDF2 hashes, and how long their
output is. A hash with a shorter output has been cut, and matches nothing.")

(defun split (string separator)
  "The parts of STRING between SEPARATORs, empty ones included."
  (loop for start = 0 then (1+ end)
        for end = (position separator string :start start)
        collect (subseq string start end)
        while end))

(defun within (octets range)
  (and octets (<= (car range) (length octets) (cdr range))))

(defun parse-argon2id (hash)
  (destructuring-bind (&optional empty algorithm version parameters salt digest &rest more)
      (split hash #\$)
    (when (and (equal empty "") (equal algorithm "argon2id") (equal version "v=19")
               salt digest (null more))
      (destructuring-bind (&optional memory iterations lanes &rest more)
          (split parameters #\,)
        (when (and memory iterations lanes (null more)
                   ;; Ironclad hashes with one lane only.
                   (equal lanes "p=1")
                   (eql 0 (search "m=" memory))
                   (eql 0 (search "t=" iterations)))
          (let ((memory (encoding:decode-decimal (subseq memory 2)))
                (iterations (encoding:decode-decimal (subseq iterations 2)))
                (salt (encoding:decode-base64 salt))
                (digest (encoding:decode-base64 digest)))
            (when (and memory iterations
                       (<= parameters:+minimum-memory+ memory parameters:*max-memory*)
                       (<= 1 iterations parameters:*max-iterations*)
                       (within salt +salt-octets+)
                       (within digest +digest-octets+))
              (make-stored-hash :kind :argon2id :salt salt :digest digest
                                :memory memory :iterations iterations))))))))

(defun parse-pbkdf2 (hash)
  (destructuring-bind (&optional prefix algorithm salt digest &rest more)
      (split hash #\$)
    (when (and (equal prefix "PBKDF2") algorithm salt digest (null more))
      (destructuring-bind (&optional name iterations &rest more)
          (split algorithm #\:)
        (let ((known (and name (not more)
                          (find name +legacy-digests+ :key #'first :test #'string-equal)))
              (iterations (and iterations (encoding:decode-decimal iterations)))
              (salt (encoding:decode-hex salt))
              (digest (encoding:decode-hex digest)))
          (when (and known iterations
                     (<= 1 iterations parameters:*max-legacy-iterations*)
                     (within salt +legacy-salt-octets+)
                     (= (length digest) (third known)))
            (make-stored-hash :kind :pbkdf2 :salt salt :digest digest
                              :iterations iterations :digest-name (second known))))))))

(defun parse-hash (hash)
  "A `stored-hash' for HASH. Return NIL when HASH is not a hash of either form,
and when it asks for more work than the limits allow. Never signal."
  (handler-case
      (when (and (stringp hash) (<= (length hash) +longest-hash+))
        (cond ((eql 0 (search "$argon2id$" hash)) (parse-argon2id hash))
              ((eql 0 (search "PBKDF2$" hash)) (parse-pbkdf2 hash))))
    (error () nil)))
