(defpackage #:almighty-passwords/encoding
  (:use #:cl)
  (:export #:octets #:encode-base64 #:decode-base64 #:decode-hex #:decode-decimal))

(in-package #:almighty-passwords/encoding)

;;;; Text to octets and back. The readers are strict: they accept one
;;;; spelling of each value and answer NIL for anything else. They check
;;;; characters by code, because functions like DIGIT-CHAR-P accept digits
;;;; from other scripts.

(deftype octets ()
  '(simple-array (unsigned-byte 8) (*)))

(defun octets (string)
  "The UTF-8 octets of STRING."
  (coerce (trivial-utf-8:string-to-utf-8-bytes string) 'octets))

(defparameter +alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun encode-base64 (octets)
  "OCTETS in base64 without padding, as the Argon2 text form has it."
  (with-output-to-string (out)
    (loop with accumulator = 0
          with bits = 0
          for octet across octets
          do (setf accumulator (logior (ash accumulator 8) octet))
             (incf bits 8)
             (loop while (>= bits 6)
                   do (decf bits 6)
                      (write-char (char +alphabet+ (ldb (byte 6 bits) accumulator)) out))
             (setf accumulator (ldb (byte bits 0) accumulator))
          finally (when (plusp bits)
                    (write-char (char +alphabet+ (ash accumulator (- 6 bits))) out)))))

(defun decode-base64 (text)
  "The octets of TEXT, which must be unpadded base64 in the standard
alphabet, or NIL. TEXT may not be empty, and must be what `encode-base64'
would write."
  (let ((length (length text)))
    (when (or (zerop length) (= 1 (mod length 4)))
      (return-from decode-base64 nil))
    (let ((result (make-array (floor (* length 6) 8) :element-type '(unsigned-byte 8)))
          (accumulator 0)
          (bits 0)
          (index 0))
      (loop for char across text
            for value = (position char +alphabet+)
            do (unless value (return-from decode-base64 nil))
               (setf accumulator (logior (ash accumulator 6) value))
               (incf bits 6)
               (when (>= bits 8)
                 (decf bits 8)
                 (setf (aref result index) (ldb (byte 8 bits) accumulator))
                 (incf index)
                 (setf accumulator (ldb (byte bits 0) accumulator))))
      ;; Bits left over must be zero, or two texts would decode alike.
      (and (zerop accumulator) result))))

(defun hex-value (char)
  (let ((code (char-code char)))
    (cond ((<= 48 code 57) (- code 48))
          ((<= 97 code 102) (- code 87))
          ((<= 65 code 70) (- code 55)))))

(defun decode-hex (text)
  "The octets of TEXT, hexadecimal in either case, or NIL. TEXT may not be
empty, and must have an even number of digits."
  (let ((length (length text)))
    (when (or (zerop length) (oddp length))
      (return-from decode-hex nil))
    (let ((result (make-array (floor length 2) :element-type '(unsigned-byte 8))))
      (dotimes (index (floor length 2) result)
        (let ((high (hex-value (char text (* 2 index))))
              (low (hex-value (char text (1+ (* 2 index))))))
          (unless (and high low) (return nil))
          (setf (aref result index) (+ (* 16 high) low)))))))

(defun decode-decimal (text)
  "The integer in TEXT, one to ten digits from 0 to 9 with no leading zero,
or NIL."
  (let ((length (length text)))
    (when (and (<= 1 length 10)
               (every (lambda (char) (<= 48 (char-code char) 57)) text)
               (or (= length 1) (char/= (char text 0) #\0)))
      (parse-integer text))))
