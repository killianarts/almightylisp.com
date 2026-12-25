(defpackage #:almighty-passwords/parameters
  (:use #:cl)
  (:local-nicknames (#:conditions #:almighty-passwords/conditions))
  (:export #:*default-memory* #:*default-iterations* #:*max-password-length*
           #:*max-memory* #:*max-iterations* #:*max-legacy-iterations*
           #:concurrency-limit
           #:with-parameters
           #:+minimum-memory+
           #:check-memory #:check-iterations
           #:call-with-hash-slot))

(in-package #:almighty-passwords/parameters)

;;;; The numbers you can tune.

(defparameter *default-memory* 19456
  "The memory that hashing one password takes, in KiB. More memory makes a
stolen hash harder to crack, and hashing slower. The default is 19 MiB, as
OWASP recommends with two iterations.")

(defparameter *default-iterations* 2
  "How many passes over its memory hashing a password makes.")

(defparameter *max-password-length* 1024
  "The most characters a password may have. Longer passwords make
`hash-password' signal an error, and match nothing in `verify-password'.")

(defparameter *max-memory* 262144
  "The most memory, in KiB, that a hash may ask for. Hashing refuses more.
Checking refuses a stored hash that asks for more, so a damaged hash can't use
up the machine's memory. The default is 256 MiB. With `concurrency-limit' at
its default of 4, hashing then uses at most 1 GiB.")

(defparameter *max-iterations* 20
  "The most Argon2id iterations that a hash may ask for. Hashing and checking
both refuse more.")

(defparameter *max-legacy-iterations* 1000000
  "The most PBKDF2 iterations that checking accepts in a hash from cl-pass.
A stored hash that asks for more matches nothing.")

(defconstant +minimum-memory+ 8
  "The least memory in KiB that Argon2 allows with one lane.")

(defmacro with-parameters ((&key memory iterations max-password-length) &body body)
  "Run BODY with new defaults. MEMORY and ITERATIONS replace
`*default-memory*' and `*default-iterations*'. MAX-PASSWORD-LENGTH replaces
`*max-password-length*'. A parameter you leave out keeps its value.
Tests use this to hash quickly."
  `(let (,@(when memory `((*default-memory* ,memory)))
         ,@(when iterations `((*default-iterations* ,iterations)))
         ,@(when max-password-length `((*max-password-length* ,max-password-length))))
     ,@body))

(defun check-memory (memory)
  "Return MEMORY if it is a memory size that hashing and checking accept.
Otherwise signal `invalid-parameter-error'."
  (unless (and (integerp memory) (<= +minimum-memory+ memory *max-memory*))
    (error 'conditions:invalid-parameter-error
           :parameter :memory :value memory
           :minimum +minimum-memory+ :maximum *max-memory*))
  memory)

(defun check-iterations (iterations)
  "Return ITERATIONS if it is an iteration count that hashing and checking
accept. Otherwise signal `invalid-parameter-error'."
  (unless (and (integerp iterations) (<= 1 iterations *max-iterations*))
    (error 'conditions:invalid-parameter-error
           :parameter :iterations :value iterations
           :minimum 1 :maximum *max-iterations*))
  iterations)

;;; How many hashes run at once ---------------------------------------------------

;; Each Argon2id hash fills its memory, so many at once could use up the
;; machine's. A semaphore lets a few run and makes the rest wait.

(defvar *slots* (bt2:make-semaphore :name "almighty-passwords hashes" :count 4)
  "The semaphore that counts the hashes still allowed to start.")

(defvar *slots-lock* (bt2:make-lock :name "almighty-passwords slots"))

(defvar *concurrency-limit* 4)

(defun concurrency-limit ()
  "How many Argon2id hashes may run at once. The default is 4. Other hashes
wait for one to finish. Use `setf' to change it. A hash already running
finishes under the old limit."
  *concurrency-limit*)

(defun (setf concurrency-limit) (limit)
  (unless (typep limit '(integer 1 1024))
    (error 'conditions:invalid-parameter-error
           :parameter :concurrency-limit :value limit :minimum 1 :maximum 1024))
  (bt2:with-lock-held (*slots-lock*)
    (setf *concurrency-limit* limit
          *slots* (bt2:make-semaphore :name "almighty-passwords hashes" :count limit)))
  limit)

(defun call-with-hash-slot (function)
  "Call FUNCTION once fewer than `concurrency-limit' hashes are running."
  ;; Keep the semaphore we waited on, in case the limit changes meanwhile.
  (let ((slots *slots*))
    (bt2:wait-on-semaphore slots)
    (unwind-protect (funcall function)
      (bt2:signal-semaphore slots))))
