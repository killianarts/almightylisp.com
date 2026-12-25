(defpackage #:almighty-passwords/hashing
  (:use #:cl)
  (:local-nicknames (#:conditions #:almighty-passwords/conditions)
                    (#:parameters #:almighty-passwords/parameters)
                    (#:encoding #:almighty-passwords/encoding)
                    (#:parse #:almighty-passwords/parse))
  (:export #:hash-password
           #:verify-password
           #:verify-dummy-password
           #:password-needs-rehash-p
           #:make-unusable-password
           #:usable-password-p))

(in-package #:almighty-passwords/hashing)

;;;; Hashing and checking.

(defun argon2id (plaintext salt memory iterations length)
  "The Argon2id digest of PLAINTEXT, LENGTH octets long."
  (parameters:call-with-hash-slot
   (lambda ()
     (ironclad:derive-key (ironclad:make-kdf :argon2id :block-count memory)
                          (encoding:octets plaintext) salt iterations length))))

(defun pbkdf2 (plaintext salt digest-name iterations length)
  "The PBKDF2 digest of PLAINTEXT, LENGTH octets long."
  (ironclad:derive-key (ironclad:make-kdf :pbkdf2 :digest digest-name)
                       (encoding:octets plaintext) salt iterations length))

;; The sizes `hash-password' makes: a hash of any other size needs a rehash.
(defconstant +salt-octets+ 16)
(defconstant +digest-octets+ 32)

;; Ironclad's operating-system generator reads /dev/urandom under a lock of its
;; own, so RANDOM-DATA is safe to call from many threads at once.

(defun hash-password (plaintext &key (memory parameters:*default-memory*)
                                  (iterations parameters:*default-iterations*))
  "Hash PLAINTEXT with Argon2id and a random salt. Return a string that holds
the salt and the parameters, such as
$argon2id$v=19$m=19456,t=2,p=1$<salt>$<hash>. With the defaults, hashing takes
about a quarter of a second. MEMORY is in KiB.

Signal `password-too-long-error' when PLAINTEXT has more than
`*max-password-length*' characters. Signal `invalid-parameter-error' when
MEMORY or ITERATIONS is outside its limits."
  (check-type plaintext string)
  (parameters:check-memory memory)
  (parameters:check-iterations iterations)
  (when (> (length plaintext) parameters:*max-password-length*)
    (error 'conditions:password-too-long-error
           :length (length plaintext) :limit parameters:*max-password-length*))
  (let ((salt (ironclad:random-data +salt-octets+)))
    (format nil "$argon2id$v=19$m=~D,t=~D,p=1$~A$~A"
            memory iterations (encoding:encode-base64 salt)
            (encoding:encode-base64 (argon2id plaintext salt memory iterations +digest-octets+)))))

(defun verify-password (plaintext hash)
  "Return T if PLAINTEXT matches HASH, and NIL otherwise. HASH is a string from
`hash-password', or a PBKDF2 hash from cl-pass.

Never signal an error. A HASH that is damaged, unusable, not a string, or
asks for more work than the limits allow matches nothing. So does a
PLAINTEXT that is not a string, or is longer than `*max-password-length*'.
The comparison takes the same time wherever the digests differ."
  (let ((stored (and (stringp plaintext)
                     (<= (length plaintext) parameters:*max-password-length*)
                     (parse:parse-hash hash))))
    (and stored
         (handler-case
             (let* ((digest (parse:stored-hash-digest stored))
                    (computed
                      (ecase (parse:stored-hash-kind stored)
                        (:argon2id (argon2id plaintext (parse:stored-hash-salt stored)
                                             (parse:stored-hash-memory stored)
                                             (parse:stored-hash-iterations stored)
                                             (length digest)))
                        (:pbkdf2 (pbkdf2 plaintext (parse:stored-hash-salt stored)
                                         (parse:stored-hash-digest-name stored)
                                         (parse:stored-hash-iterations stored)
                                         (length digest))))))
               (and (ironclad:constant-time-equal digest computed) t))
           (error () nil)))))

(defun password-needs-rehash-p (hash &key (memory parameters:*default-memory*)
                                       (iterations parameters:*default-iterations*))
  "Return T when HASH is not what `hash-password' would make now with MEMORY
and ITERATIONS. That is the case for a PBKDF2 hash from cl-pass, for an
Argon2id hash with other parameters, and for a hash that is damaged. It is also
the case for an Argon2id hash with a salt of fewer than 16 octets or a digest
of other than 32 octets, such as one that another program made.
Return NIL when HASH is current.

After a successful `verify-password', call this. If it returns T, hash the
password again and store the new hash."
  (let ((stored (parse:parse-hash hash)))
    (not (and stored
              (eq (parse:stored-hash-kind stored) :argon2id)
              (eql (parse:stored-hash-memory stored) memory)
              (eql (parse:stored-hash-iterations stored) iterations)
              (>= (length (parse:stored-hash-salt stored)) +salt-octets+)
              (= (length (parse:stored-hash-digest stored)) +digest-octets+)))))

;;; Accounts without a password ------------------------------------------------------

(defun make-unusable-password ()
  "A string to store in place of a hash, for a user who can't sign in with a
password. An example is a user who signs in with another service. No password
matches it."
  (format nil "!~A" (ironclad:byte-array-to-hex-string (ironclad:random-data 20))))

(defun usable-password-p (hash)
  "Return T when a password could match HASH: when it is a string in a form
that `verify-password' reads, within the limits. Return NIL otherwise."
  (and (parse:parse-hash hash) t))

;;; Unknown accounts --------------------------------------------------------------------

;; One dummy hash for each (MEMORY ITERATIONS). Each is made on first use.
(defvar *dummy-hashes* (make-hash-table :test 'equal))

(defvar *dummy-lock* (bt2:make-lock :name "almighty-passwords dummy hashes"))

(defparameter +most-dummy-hashes+ 16
  "The cache forgets all its hashes when it would hold more than this.")

(defun dummy-hash (memory iterations)
  (let ((key (list memory iterations)))
    (or (bt2:with-lock-held (*dummy-lock*)
          (gethash key *dummy-hashes*))
        ;; Hash outside the lock, which takes time. Two threads may both
        ;; hash on first use. That does no harm.
        (let ((hash (let ((parameters:*max-password-length* 40))
                      ;; The dummy password is 40 characters, whatever limit you set.
                      (hash-password (ironclad:byte-array-to-hex-string
                                      (ironclad:random-data 20))
                                     :memory memory :iterations iterations))))
          (bt2:with-lock-held (*dummy-lock*)
            (when (>= (hash-table-count *dummy-hashes*) +most-dummy-hashes+)
              (clrhash *dummy-hashes*))
            (setf (gethash key *dummy-hashes*) hash))))))

(defun verify-dummy-password (plaintext &key (memory parameters:*default-memory*)
                                          (iterations parameters:*default-iterations*))
  "Do the work of `verify-password' against a hash no password was made for,
and return NIL. Call it when an email address or user name has no account.
Then the answer takes as long as for an account, and a visitor can't tell
which accounts exist.

Pass the MEMORY and ITERATIONS that your accounts' hashes have. The first call
with a pair of values also makes the dummy hash, which takes longer. Signal
`invalid-parameter-error' when MEMORY or ITERATIONS is outside its limits."
  (verify-password plaintext (dummy-hash (parameters:check-memory memory)
                                         (parameters:check-iterations iterations)))
  nil)
