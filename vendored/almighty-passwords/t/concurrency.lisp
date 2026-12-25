(defpackage #:almighty-passwords/t/concurrency
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:pw #:almighty-passwords)
                    (#:parameters #:almighty-passwords/parameters)
                    (#:hashing #:almighty-passwords/hashing)))

(in-package #:almighty-passwords/t/concurrency)

;;;; Hashing from many threads at once.

(defun in-threads (count function)
  "The values of FUNCTION, called with 0 up to COUNT in COUNT threads."
  (let ((threads (loop for index below count
                       collect (let ((index index))
                                 (bt2:make-thread (lambda () (funcall function index)))))))
    (mapcar #'bt2:join-thread threads)))

(defmacro with-concurrency-limit ((limit) &body body)
  `(let ((old (pw:concurrency-limit)))
     (unwind-protect (progn (setf (pw:concurrency-limit) ,limit) ,@body)
       (setf (pw:concurrency-limit) old))))

(define-test many-threads-hash-and-verify ()
  (pw:with-parameters (:memory 64 :iterations 1)
    (let ((results (in-threads 16 (lambda (index)
                                    (let* ((password (format nil "password ~D" index))
                                           (hash (pw:hash-password password)))
                                      (list (pw:verify-password password hash)
                                            (pw:verify-password "another" hash)
                                            hash))))))
      (assert-equal 16 (length results))
      (assert-true (every #'first results))
      (assert-true (notany #'second results))
      ;; Every salt is different.
      (assert-equal 16 (length (remove-duplicates (mapcar #'third results) :test #'string=))))))

(define-test the-limit-holds-back-hashes ()
  (with-concurrency-limit (2)
    (let ((running 0) (most 0) (lock (bt2:make-lock)))
      (in-threads 8 (lambda (index)
                      (declare (ignore index))
                      (parameters:call-with-hash-slot
                       (lambda ()
                         (bt2:with-lock-held (lock)
                           (incf running)
                           (setf most (max most running)))
                         (sleep 0.05)
                         (bt2:with-lock-held (lock)
                           (decf running))))))
      (assert-equal 0 running)
      (assert-equal 2 most))))

(define-test one-slot-runs-hashes-one-at-a-time ()
  (with-concurrency-limit (1)
    (pw:with-parameters (:memory 64 :iterations 1)
      (let ((results (in-threads 6 (lambda (index)
                                     (let ((hash (pw:hash-password (format nil "p~D" index))))
                                       (pw:verify-password (format nil "p~D" index) hash))))))
        (assert-true (every #'identity results))))))

(define-test a-failed-hash-gives-its-slot-back ()
  (with-concurrency-limit (1)
    (dotimes (attempt 3)
      (assert-error 'simple-error
                    (parameters:call-with-hash-slot (lambda () (error "No hash today.")))))
    (assert-equal 7 (parameters:call-with-hash-slot (lambda () 7)))))

(define-test the-limit-is-checked ()
  (assert-equal 4 (pw:concurrency-limit))
  (dolist (limit '(0 -1 1.5 nil "4" 1025))
    (assert-error 'pw:invalid-parameter-error (setf (pw:concurrency-limit) limit) limit)
    (assert-equal 4 (pw:concurrency-limit)))
  (with-concurrency-limit (3)
    (assert-equal 3 (pw:concurrency-limit)))
  (assert-equal 4 (pw:concurrency-limit)))

(define-test a-new-limit-works-while-hashes-run ()
  ;; A hash that started under the old limit gives its slot back to the old semaphore.
  (with-concurrency-limit (1)
    (let* ((started (bt2:make-semaphore))
           (release (bt2:make-semaphore))
           (thread (bt2:make-thread
                    (lambda ()
                      (parameters:call-with-hash-slot
                       (lambda ()
                         (bt2:signal-semaphore started)
                         (bt2:wait-on-semaphore release)))))))
      (bt2:wait-on-semaphore started)
      (setf (pw:concurrency-limit) 2)
      (assert-equal 7 (parameters:call-with-hash-slot (lambda () 7)))
      (bt2:signal-semaphore release)
      (bt2:join-thread thread)
      (assert-equal 7 (parameters:call-with-hash-slot (lambda () 7))))))

(define-test the-dummy-hash-is-made-safely-by-many-threads ()
  (clrhash hashing::*dummy-hashes*)
  (let ((results (in-threads 8 (lambda (index)
                                 (declare (ignore index))
                                 (pw:verify-dummy-password "password" :memory 64 :iterations 1)))))
    (assert-true (every #'null results))
    (assert-equal 1 (hash-table-count hashing::*dummy-hashes*))
    (assert-true (stringp (gethash '(64 1) hashing::*dummy-hashes*)))))

(define-test the-dummy-hash-is-made-safely-for-many-parameters ()
  (clrhash hashing::*dummy-hashes*)
  (let ((results (in-threads 8 (lambda (index)
                                 (pw:verify-dummy-password "password"
                                                           :memory (+ 64 (mod index 3))
                                                           :iterations 1)))))
    (assert-true (every #'null results))
    (assert-equal 3 (hash-table-count hashing::*dummy-hashes*))))
