;;;; src/stream.lisp — a streaming zstd compressor that flushes on demand.
;;;;
;;;; One frame spans the whole stream.  MAKE-STREAM-ENCODER fixes the window;
;;;; each COMPRESS-FLUSH compresses the octets it is given into one or more
;;;; non-last blocks and returns them at once, so that a decoder can produce
;;;; everything flushed so far.  Matches may reach back into earlier flushes,
;;;; up to the window, so repeated content across flushes compresses well.
;;;; COMPRESS-FINISH ends the frame with an empty last block.
;;;;
;;;; Repeat offsets and the Huffman table carry from block to block, flushes
;;;; included, as the decoder carries them.  A raw block leaves them alone,
;;;; so the encoder keeps its updated copies only when a compressed block
;;;; goes out (%ENCODE-BLOCK).
;;;;
;;;; Memory per encoder: a buffer of up to twice the window, plus a hash
;;;; table of HASH-WAYS * 2^HASH-LOG fixnums.

(in-package #:zstd-pure)

;; The encoder keeps its history and the bytes being compressed in one
;; buffer, BUF, that grows to at most twice the window.  A flush appends to
;; it in place; when the buffer is full, the last WINDOW-SIZE bytes slide to
;; its start.  A flush larger than the window goes through in window-sized
;; parts, so the buffer never outgrows 2 * window.

(defstruct (stream-encoder (:constructor %make-stream-encoder))
  (window-log 15 :type (integer 10 30))
  (window-size 32768 :type fixnum)
  ;; History, then the bytes being compressed: BUF[0:FILL].
  (buf (u:make-octets 0) :type u:octets)
  (fill 0 :type fixnum)
  ;; Stream positions, absolute, of 4-byte sequences: HASH-WAYS per hash,
  ;; the latest first; -1 for none.
  (hash-log 12 :type (integer 8 20))
  (hash-ways 2 :type (member 1 2 4))
  (table nil :type (or null (simple-array fixnum (*))))
  ;; The stream position of BUF[0], and of BUF[FILL].
  (base 0 :type fixnum)
  (position 0 :type fixnum)
  ;; The decoder's repeat offsets and Huffman table, as of the last
  ;; compressed block.
  (state (make-block-state) :type block-state)
  ;; Scratch for one block, reused: its literals and its payload.
  (lits (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (payload (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (header-sent nil)
  (finished nil))

(defun make-stream-encoder (&key (window-log 15) (hash-log 12) (hash-ways 2))
  "A streaming encoder whose matches reach back at most 2^WINDOW-LOG bytes.
A decoder needs that much memory; 15 is a 32 KiB window.  The match finder
keeps HASH-WAYS (1, 2 or 4) positions for each of 2^HASH-LOG hashes and
takes the longest match among them: more ways find more matches, at some
speed and 8 bytes a position."
  (check-type window-log (integer 10 30))
  (check-type hash-log (integer 8 20))
  (check-type hash-ways (member 1 2 4))
  (%make-stream-encoder :window-log window-log
                        :window-size (ash 1 window-log)
                        :hash-log hash-log
                        :hash-ways hash-ways
                        :table (make-array (* hash-ways (ash 1 hash-log)) :element-type 'fixnum
                                                                          :initial-element -1)))

(defun %stream-frame-header (out window-log)
  "A frame header for a stream: no content size, no checksum, and a window
descriptor instead of the single-segment flag."
  (%push-uint out +zstd-magic+ 4)
  (vector-push-extend 0 out)                            ; FHD: all flags clear
  (vector-push-extend (ash (- window-log 10) 3) out))   ; Window_Descriptor

(defun %stream-room (enc n)
  "Make room in ENC's buffer for N more bytes (N <= the window): grow it, up to
twice the window, or slide the last window's bytes to its start."
  (let* ((buf (stream-encoder-buf enc))
         (fill (stream-encoder-fill enc))
         (window (stream-encoder-window-size enc))
         (cap (* 2 window)))
    (when (> (+ fill n) (length buf))
      (when (> (+ fill n) cap)
        ;; Keep the last window's bytes; nothing older can be matched.
        (let ((drop (- fill window)))
          (replace buf buf :start2 drop :end2 fill)
          (incf (stream-encoder-base enc) drop)
          (setf fill window (stream-encoder-fill enc) window)))
      (when (> (+ fill n) (length buf))
        (let ((new (u:make-octets (min cap (max (+ fill n) (* 2 (length buf)) 4096)))))
          (replace new buf :end2 fill)
          (setf (stream-encoder-buf enc) new))))))

(defun compress-flush (enc octets)
  "Compress OCTETS as the next part of ENC's stream, and return the bytes to
send now: on the first call, the frame header too.  Everything returned so
far decodes without waiting for more."
  (when (stream-encoder-finished enc)
    (zerr "compress-flush after compress-finish"))
  (let* ((input (u:to-octets octets))
         (n (length input))
         (window (stream-encoder-window-size enc))
         ;; Block_Maximum_Size is the smaller of the window and 128 KiB.
         (block-max (min window +block-max+))
         (out (make-array (+ 16 n) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unless (stream-encoder-header-sent enc)
      (%stream-frame-header out (stream-encoder-window-log enc))
      (setf (stream-encoder-header-sent enc) t))
    ;; In parts of at most a window, so that the buffer stays within 2 * window.
    (loop for from from 0 below n by window
          for count = (min window (- n from))
          do (%stream-room enc count)
             (let* ((buf (stream-encoder-buf enc))
                    (fill (stream-encoder-fill enc))
                    (base (stream-encoder-base enc)))
               (replace buf input :start1 fill :start2 from :end2 (+ from count))
               (loop for bs from fill below (+ fill count) by block-max
                     for be = (min (+ fill count) (+ bs block-max))
                     do (let* ((lits (stream-encoder-lits enc))
                               (rep (copy-seq (block-state-rep (stream-encoder-state enc))))
                               (seqs (%match buf bs be base (stream-encoder-table enc)
                                             (stream-encoder-hash-log enc) window lits rep
                                             (stream-encoder-hash-ways enc))))
                          (%encode-block (stream-encoder-state enc) rep buf bs be lits seqs
                                         out nil (stream-encoder-payload enc))))
               (setf (stream-encoder-fill enc) (+ fill count))
               (incf (stream-encoder-position enc) count)))
    (u:to-octets out)))

(defun compress-finish (enc)
  "End ENC's frame with an empty last block, and return the bytes to send."
  (let ((out (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unless (stream-encoder-finished enc)
      (unless (stream-encoder-header-sent enc)
        (%stream-frame-header out (stream-encoder-window-log enc))
        (setf (stream-encoder-header-sent enc) t))
      (%push-uint out 1 3)                              ; last, raw, size 0
      (setf (stream-encoder-finished enc) t
            (stream-encoder-buf enc) (u:make-octets 0)
            (stream-encoder-fill enc) 0
            (stream-encoder-table enc) nil))
    (u:to-octets out)))
