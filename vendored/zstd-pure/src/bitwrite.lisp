;;;; src/bitwrite.lisp — the encoder-side bit writer (BIT_CStream).
;;;;
;;;; Bits are packed LSB-first into a forward byte stream; on close a 1-bit
;;;; sentinel is written and the final byte padded.  This is the exact inverse of
;;;; the reverse reader in bitstream.lisp: what the encoder writes first ends up
;;;; lowest in the stream and is read last by the backward decoder.

(in-package #:zstd-pure)

(defstruct (bw (:constructor make-bw (&optional (bytes (make-array 64 :element-type '(unsigned-byte 8)
                                                                      :adjustable t :fill-pointer 0)))))
  (bytes nil)
  ;; Fewer than 8 bits wait here between calls.
  (acc 0 :type (unsigned-byte 40)) (nbits 0 :type (integer 0 40)))

(defun bw-add (bw value n)
  "Append the low N bits of VALUE (LSB-first); N is at most 32."
  (declare (type bw bw) (type (unsigned-byte 62) value) (type (integer 0 32) n)
           (optimize speed))
  (when (plusp n)
    (let ((acc (logior (bw-acc bw) (ash (logand value (1- (ash 1 n))) (bw-nbits bw))))
          (nbits (+ (bw-nbits bw) n))
          (bytes (bw-bytes bw)))
      (declare (type (unsigned-byte 40) acc) (type (integer 0 40) nbits))
      (loop while (>= nbits 8) do
        (vector-push-extend (logand acc #xff) bytes)
        (setf acc (ash acc -8))
        (decf nbits 8))
      (setf (bw-acc bw) acc (bw-nbits bw) nbits))))

(defun bw-finish (bw)
  "Write the 1-bit sentinel and flush the final (partial) byte.  Returns OCTETS."
  (bw-add bw 1 1)
  (when (plusp (bw-nbits bw))
    (vector-push-extend (logand (bw-acc bw) #xff) (bw-bytes bw))
    (setf (bw-acc bw) 0 (bw-nbits bw) 0))
  (u:to-octets (bw-bytes bw)))
