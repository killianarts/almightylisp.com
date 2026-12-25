;;;; src/compress.lisp — a pure-CL zstd compressor.
;;;;
;;;; Produces valid zstd frames: a greedy LZ77 match finder, which tries the
;;;; last offset first, yields sequences; their offsets go as repeat codes when
;;;; they can, and the sequences are FSE-coded with the predefined tables.
;;;; Literals are Huffman-coded when that pays (huff-encode.lisp).
;;;; Incompressible blocks fall back to raw.  Not a ratio champion (greedy,
;;;; predefined sequence tables), but correct: output decodes under both this
;;;; library and libzstd.

(in-package #:zstd-pure)

(defconstant +block-max+ 131072)          ; 1<<17, max regenerated block size
(defconstant +min-match+ 4)               ; 4-byte hashing

(defun %push-uint (out v n)
  (dotimes (i n) (vector-push-extend (logand (ash v (* -8 i)) #xff) out)))

;;; ---- sequence code lookups (value -> code) -----------------------------

(defun %code-for (base value)
  (loop for c from (1- (length base)) downto 0 when (<= (aref base c) value) return c))

;;; Past 63 literals, or 130 bytes of match, the code is the length's
;;; highest bit, offset; below, a table (ZSTD_LLcode, ZSTD_MLcode).
(defparameter +ll-codes+
  (let ((v (make-array 64 :element-type 'fixnum)))
    (dotimes (i 64 v) (setf (aref v i) (%code-for +ll-base+ i)))))
(defparameter +ml-codes+
  (let ((v (make-array 131 :element-type 'fixnum)))
    (loop for i from 3 below 131 do (setf (aref v i) (%code-for +ml-base+ i)))
    v))
(declaim (inline ll-code ml-code))
(defun ll-code (litlen)
  (declare (type fixnum litlen))
  (if (< litlen 64) (aref (the (simple-array fixnum (64)) +ll-codes+) litlen)
      (+ (integer-length litlen) 18)))
(defun ml-code (matchlen)
  (declare (type fixnum matchlen))
  (if (< matchlen 131) (aref (the (simple-array fixnum (131)) +ml-codes+) matchlen)
      (+ (integer-length (- matchlen 3)) 35)))
(defun of-code (offbase) (1- (integer-length offbase)))

;;; ---- the decoder's state, as the encoder tracks it ------------------------

;;; A compressed block leaves the decoder with three repeat offsets and,
;;; after Huffman-coded literals, a table the next block may reuse.  A raw
;;; block leaves both as they were, so the encoder works on copies and keeps
;;; them only when the compressed block goes out.
(defstruct (block-state (:constructor make-block-state))
  (rep (make-array 3 :element-type 'fixnum :initial-contents '(1 4 8))
   :type (simple-array fixnum (3)))
  (huff nil))

(declaim (inline %offbase))
(defun %offbase (rep off ll)
  "The Offset_Value for a match OFF back after LL literals: the repeat code
that names OFF, given the repeat offsets REP, or else OFF + 3."
  (declare (type (simple-array fixnum (3)) rep) (type fixnum off ll))
  (if (plusp ll)
      (cond ((= off (aref rep 0)) 1) ((= off (aref rep 1)) 2) ((= off (aref rep 2)) 3)
            (t (+ off 3)))
      (cond ((= off (aref rep 1)) 1) ((= off (aref rep 2)) 2) ((= off (1- (aref rep 0))) 3)
            (t (+ off 3)))))

;;; ---- greedy match finder ----------------------------------------------

(declaim (inline %hash))
(defun %hash (b i shift mask)
  (declare (type u:octets b) (type fixnum i shift mask)
           (optimize speed (safety 0)))
  (logand (ash (logand (* (logior (aref b i) (ash (aref b (+ i 1)) 8)
                                  (ash (aref b (+ i 2)) 16) (ash (aref b (+ i 3)) 24))
                          2654435761)
                       #xFFFFFFFF)
               (- shift))
          mask))

(defun %match (buf start end base table hash-log window lits rep &optional (ways 1))
  "Greedy LZ77 over BUF[START:END], where BUF[0:START] is history and BUF[0]
is stream position BASE.  TABLE maps 4-byte hashes (HASH-LOG bits) to WAYS
stream positions each, the latest first; matches reach back at most WINDOW
bytes, history included.  At each position the repeat offset comes first,
then the longest match the hash table offers.  REP, the decoder's repeat
offsets, is updated as the decoder will update it.  The literals go to LITS.
Returns a list of (litlen offbase matchlen)."
  (declare (type u:octets buf) (type fixnum start end base hash-log window)
           (type (simple-array fixnum (*)) table) (type (simple-array fixnum (3)) rep)
           (optimize speed))
  (let ((shift (- 32 hash-log)) (mask (1- (ash 1 hash-log)))
        (seqs '()) (i start) (litstart start))
    (declare (type fixnum shift mask i litstart) (type (integer 1 4) ways))
    (setf (fill-pointer lits) 0)
    (flet ((same4 (a b)
             (declare (type fixnum a b))
             (and (= (aref buf a) (aref buf b)) (= (aref buf (+ a 1)) (aref buf (+ b 1)))
                  (= (aref buf (+ a 2)) (aref buf (+ b 2))) (= (aref buf (+ a 3)) (aref buf (+ b 3))))))
      (loop while (<= (+ i +min-match+) end) do
        (let* ((h (* ways (%hash buf i shift mask)))
               (here (+ base i))
               (ll (- i litstart))
               (r (if (plusp ll) (aref rep 0) (aref rep 1)))   ; repeat code 1
               (c (- i r))                               ; in BUF
               (ml 0))
          (declare (type fixnum h here ll r c ml))
          (flet ((extend (c) (declare (type fixnum c))
                   (let ((ml +min-match+)) (declare (type fixnum ml))
                     (loop while (and (< (+ i ml) end) (= (aref buf (+ c ml)) (aref buf (+ i ml))))
                           do (incf ml))
                     ml)))
            (declare (inline extend))
            (if (and (<= r window) (>= c 0) (same4 c i))
                (setf ml (extend c))
                (progn
                  (setf c -1)
                  (dotimes (w ways)
                    (let* ((cand (aref table (+ h w))) (cc (- cand base)))
                      (declare (type fixnum cand cc))
                      (when (and (>= cand base) (< cc i) (<= (- here cand) window) (same4 cc i))
                        (let ((l (extend cc)))
                          (when (> l ml) (setf ml l c cc)))))))))
          (loop for w of-type fixnum from (1- ways) downto 1
                do (setf (aref table (+ h w)) (aref table (+ h w -1))))
          (setf (aref table h) here)
          (if (>= c 0)
              (progn
                (out-append lits buf litstart i)
                (let ((offbase (%offbase rep (- i c) ll)))
                  (push (list ll offbase ml) seqs)
                  (resolve-offset rep offbase ll))
                ;; Index the matched bytes; inside a long match, every 4th
                ;; position and the last few are enough.
                (let ((stop (min (+ i ml) (- end +min-match+ -1))))
                  (declare (type fixnum stop))
                  (flet ((ins (k) (declare (type fixnum k))
                           (let ((hh (* ways (%hash buf k shift mask))))
                             (declare (type fixnum hh))
                             (loop for w of-type fixnum from (1- ways) downto 1
                                   do (setf (aref table (+ hh w)) (aref table (+ hh w -1))))
                             (setf (aref table hh) (+ base k)))))
                    (declare (inline ins))
                    (if (> ml 32)
                        (progn
                          (loop for k of-type fixnum from (1+ i) below stop by 4 do (ins k))
                          (loop for k of-type fixnum from (max (1+ i) (- stop 3)) below stop do (ins k)))
                        (loop for k of-type fixnum from (1+ i) below stop do (ins k)))))
                (incf i ml)
                (setf litstart i))
              (incf i))))
      (out-append lits buf litstart end))
    (nreverse seqs)))

;;; ---- block assembly ----------------------------------------------------

(defun %encode-sequences (seqs)
  "FSE-code SEQS (predefined tables) into the sequences bitstream bytes."
  (let ((bw (make-bw)) (sv (coerce seqs 'vector)) (n (length seqs))
        (llc (ll-ctable)) (ofc (of-ctable)) (mlc (ml-ctable)))
    (flet ((ll (s) (first s)) (off (s) (second s)) (mln (s) (third s)))
      (let* ((last (aref sv (1- n)))
             (lc (ll-code (ll last))) (mc (ml-code (mln last))) (oc (of-code (off last)))
             (sll (init-cstate2 llc lc)) (sof (init-cstate2 ofc oc)) (sml (init-cstate2 mlc mc)))
        (bw-add bw (ll last) (aref +ll-bits+ lc))
        (bw-add bw (- (mln last) 3) (aref +ml-bits+ mc))
        (bw-add bw (off last) oc)
        (loop for k from (- n 2) downto 0 do
          (let* ((s (aref sv k)) (lc (ll-code (ll s))) (mc (ml-code (mln s))) (oc (of-code (off s))))
            (encode-symbol bw sof oc) (encode-symbol bw sml mc) (encode-symbol bw sll lc)
            (bw-add bw (ll s) (aref +ll-bits+ lc))
            (bw-add bw (- (mln s) 3) (aref +ml-bits+ mc))
            (bw-add bw (off s) oc)))
        (flush-cstate bw sml) (flush-cstate bw sof) (flush-cstate bw sll)
        (bw-finish bw)))))

(defun %num-seq-bytes (out nseq)
  (cond ((< nseq 128) (vector-push-extend nseq out))
        ((< nseq #x7f00) (vector-push-extend (+ (ash nseq -8) 128) out) (vector-push-extend (logand nseq #xff) out))
        (t (vector-push-extend 255 out) (let ((v (- nseq #x7f00)))
             (vector-push-extend (logand v #xff) out) (vector-push-extend (ash v -8) out)))))

(defun %encode-block (st rep buf bs be lits seqs out last? payload)
  "Append to OUT a block for BUF[BS:BE]: compressed from LITS and SEQS, or raw
when that is no smaller.  REP holds the repeat offsets after SEQS.  A
compressed block updates ST, the decoder's state, to follow it; a raw block
leaves ST as it was.  PAYLOAD is scratch."
  (setf (fill-pointer payload) 0)
  (let ((huff (%write-literals payload lits (block-state-huff st)))
        (blen (- be bs))
        (last-bit (if last? 1 0)))
    (if (null seqs)
        (vector-push-extend 0 payload)                  ; 0 sequences
        (let ((bits (%encode-sequences seqs)))
          (%num-seq-bytes payload (length seqs))
          (vector-push-extend 0 payload)                ; modes: all Predefined
          (out-append payload bits 0 (length bits))))
    (if (< (fill-pointer payload) blen)
        (progn (%push-uint out (logior last-bit (ash 2 1) (ash (fill-pointer payload) 3)) 3)
               (out-append out payload 0 (fill-pointer payload))
               (replace (block-state-rep st) rep)
               (setf (block-state-huff st) huff))
        (progn (%push-uint out (logior last-bit (ash blen 3)) 3)   ; Raw fallback
               (out-append out buf bs be)))))

(defun compress (input &key checksum)
  "Compress INPUT (octets/sequence) into a zstd frame.  Returns OCTETS."
  (let* ((b (u:to-octets input)) (n (length b))
         (out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (%push-uint out +zstd-magic+ 4)
    ;; single-segment frame header with content size + optional checksum
    (let ((fcs-flag (cond ((<= n 255) 0) ((<= n (+ 65535 256)) 1) ((<= n #xffffffff) 2) (t 3))))
      (vector-push-extend (logior (ash fcs-flag 6) (ash 1 5) (if checksum (ash 1 2) 0)) out)
      (ecase fcs-flag
        (0 (vector-push-extend n out))
        (1 (%push-uint out (- n 256) 2))
        (2 (%push-uint out n 4))
        (3 (%push-uint out n 8))))
    (if (zerop n)
        (%push-uint out 1 3)                                    ; empty: last raw block, size 0
        ;; One frame, one window: matches and repeat offsets span blocks.
        (let* ((hash-log (max 10 (min 15 (1+ (integer-length n)))))
               (table (make-array (ash 1 hash-log) :element-type 'fixnum :initial-element -1))
               (st (make-block-state))
               (lits (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
               (payload (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
          (loop for bs from 0 below n by +block-max+
                for be = (min n (+ bs +block-max+))
                do (let* ((rep (copy-seq (block-state-rep st)))
                          (seqs (%match b bs be 0 table hash-log n lits rep)))
                     (%encode-block st rep b bs be lits seqs out (>= be n) payload)))))
    (when checksum
      (%push-uint out (logand (xxh:xxh64 b) #xffffffff) 4))
    (u:to-octets out)))
