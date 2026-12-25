;;;; src/huff-encode.lisp — Huffman-coded literals for the compressor.
;;;;
;;;; The inverse of huffman.lisp and the literals half of block.lisp: code
;;;; lengths of at most 11 bits, the Huffman_Tree_Description (weights, direct
;;;; or FSE-compressed), and the literals section in one stream or four.  A
;;;; block may instead reuse the previous block's table (Treeless), or send
;;;; its literals raw or as one repeated byte (RLE), whichever is smallest.

(in-package #:zstd-pure)

(defconstant +huf-max-bits+ 11)          ; Max_Number_of_Bits (RFC 8878 4.2.1)
(defconstant +huf-min-literals+ 32)      ; fewer literals than this go raw

;;; An encoding table: each byte's code and its length in bits (0: absent),
;;; and the description that tells a decoder the same table.
(defstruct henc
  (max-bits 0 :type fixnum)
  (nbits (make-array 256 :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (256)))
  (codes (make-array 256 :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (256)))
  (desc nil))

;;; ---- code lengths -------------------------------------------------------

(defun %huff-lengths (freqs lengths)
  "Fill LENGTHS with optimal code lengths for FREQS (256 counts, at least two
nonzero), then limit them to +HUF-MAX-BITS+ keeping the code complete.
Huffman's algorithm with two queues: the leaves sorted by frequency, and
the merged nodes, which come out in nondecreasing order."
  (declare (type (simple-array fixnum (256)) freqs lengths))
  (let* ((k (count-if #'plusp freqs))
         (nodes (1- (* 2 k)))
         (syms (make-array k :element-type 'fixnum))
         (weight (make-array nodes :element-type 'fixnum))
         (parent (make-array nodes :element-type 'fixnum :initial-element 0))
         (depth (make-array nodes :element-type 'fixnum :initial-element 0)))
    (declare (type fixnum k nodes))
    (fill lengths 0)
    ;; Sort by frequency, then symbol: one fixnum key each.
    (let ((i 0))
      (declare (type fixnum i))
      (dotimes (s 256)
        (when (plusp (aref freqs s))
          (setf (aref syms i) (logior (ash (aref freqs s) 8) s)) (incf i))))
    (setf syms (sort syms #'<))
    (dotimes (i k)
      (setf (aref weight i) (ash (aref syms i) -8) (aref syms i) (logand (aref syms i) 255)))
    (let ((leaf 0) (merged k))
      (declare (type fixnum leaf merged))
      (flet ((take (next)
               (declare (type fixnum next))
               (if (and (< leaf k) (or (>= merged next) (<= (aref weight leaf) (aref weight merged))))
                   (prog1 leaf (incf leaf))
                   (prog1 merged (incf merged)))))
        (loop for next of-type fixnum from k below nodes do
          (let ((a (take next)) (b (take next)))
            (setf (aref weight next) (+ (aref weight a) (aref weight b))
                  (aref parent a) next (aref parent b) next)))))
    (loop for i of-type fixnum from (- nodes 2) downto 0
          do (setf (aref depth i) (1+ (aref depth (aref parent i)))))
    (dotimes (i k) (setf (aref lengths (aref syms i)) (aref depth i)))
    (%limit-lengths freqs lengths)
    lengths))

(defun %limit-lengths (freqs lengths)
  "Cap LENGTHS at +HUF-MAX-BITS+, then restore a complete code: lengthen the
rarest codes until the code fits, and shorten the commonest while room is
left.  A decoder needs the code complete: its weights must sum to a power
of two."
  (declare (type (simple-array fixnum (256)) freqs lengths))
  (let* ((max +huf-max-bits+) (one (ash 1 max)) (kraft 0))
    (declare (type fixnum kraft))
    (when (> (reduce #'max lengths) max)
      (dotimes (s 256)
        (when (> (aref lengths s) max) (setf (aref lengths s) max)))
      (dotimes (s 256)
        (when (plusp (aref lengths s)) (incf kraft (ash 1 (- max (aref lengths s))))))
      ;; Over-full: lengthen the rarest of the longest codes below MAX.
      (loop while (> kraft one) do
        (let ((best -1))
          (dotimes (s 256)
            (let ((l (aref lengths s)))
              (when (and (plusp l) (< l max)
                         (or (< best 0) (> l (aref lengths best))
                             (and (= l (aref lengths best)) (< (aref freqs s) (aref freqs best)))))
                (setf best s))))
          (decf kraft (ash 1 (- max (aref lengths best) 1)))
          (incf (aref lengths best))))
      ;; Under-full: shorten the commonest code that still fits.
      (loop while (< kraft one) do
        (let ((best -1))
          (dotimes (s 256)
            (let ((l (aref lengths s)))
              (when (and (> l 1) (<= (ash 1 (- max l)) (- one kraft))
                         (or (< best 0) (> (aref freqs s) (aref freqs best))))
                (setf best s))))
          (incf kraft (ash 1 (- max (aref lengths best))))
          (decf (aref lengths best)))))
    lengths))

;;; ---- codes and the tree description -------------------------------------

(defun %huff-codes (h)
  "Assign H's codes from its lengths as a decoder does (huffman.lisp): by
weight, then symbol, each taking 2^(max-bits - length) table slots; the
code is its first slot's index shifted right by max-bits - length."
  (let* ((nbits (henc-nbits h)) (codes (henc-codes h))
         (mb (reduce #'max nbits)) (pos 0))
    (declare (type fixnum mb pos))
    (setf (henc-max-bits h) mb)
    (fill codes 0)
    (loop for l of-type fixnum from mb downto 1 do
      (dotimes (s 256)
        (when (= (aref nbits s) l)
          (setf (aref codes s) (ash pos (- l mb)))
          (incf pos (ash 1 (- mb l))))))
    h))

(defun %bw-pad (bw)
  "The bytes written to BW, the last one padded with zero bits: no sentinel."
  (when (plusp (bw-nbits bw))
    (vector-push-extend (logand (bw-acc bw) #xff) (bw-bytes bw))
    (setf (bw-acc bw) 0 (bw-nbits bw) 0))
  (u:to-octets (bw-bytes bw)))

(defun %write-ncount (bw norm nsym log)
  "Write the FSE table description for NORM[0:NSYM] (all >= 0, summing to
2^LOG), the inverse of READ-FSE-DISTRIBUTION."
  (bw-add bw (- log 5) 4)
  (let ((remaining (ash 1 log)) (s 0))
    (loop while (and (> remaining 0) (< s nsym)) do
      (let* ((proba (aref norm s)) (value (1+ proba))
             (bits (integer-length (1+ remaining)))
             (threshold (- (1- (ash 1 bits)) (1+ remaining)))
             (half (ash 1 (1- bits))))
        (cond ((< value threshold) (bw-add bw value (1- bits)))
              ((< value half) (bw-add bw value (1- bits)) (bw-add bw 0 1))
              (t (bw-add bw (+ (- value half) threshold) (1- bits)) (bw-add bw 1 1)))
        (decf remaining proba)
        (incf s)
        (when (zerop proba)
          (let ((run 0))
            (loop while (and (< s nsym) (zerop (aref norm s))) do (incf run) (incf s))
            (loop while (>= run 3) do (bw-add bw 3 2) (decf run 3))
            (bw-add bw run 2)))))))

(defun %fse-weights (weights n)
  "WEIGHTS[0:N] as an FSE-compressed description (header byte, table, two
interleaved states), or NIL when that takes 128 bytes or more."
  (let* ((log 6) (size (ash 1 log))
         (maxw (loop for i below n maximize (aref weights i)))
         (nsym (1+ maxw))
         (counts (make-array nsym :element-type 'fixnum :initial-element 0))
         (norm (make-array nsym :element-type 'fixnum :initial-element 0)))
    (dotimes (i n) (incf (aref counts (aref weights i))))
    (when (= (count-if #'plusp counts) 1)
      (return-from %fse-weights nil))     ; one symbol: no state reads a bit
    ;; Every present weight gets at least 1 of SIZE; the commonest absorbs
    ;; the rounding.
    (dotimes (w nsym)
      (when (plusp (aref counts w))
        (setf (aref norm w) (max 1 (floor (* (aref counts w) size) n)))))
    (loop for diff = (- size (reduce #'+ norm))
          until (zerop diff)
          do (let ((big (position (reduce #'max norm) norm)))
               (if (plusp diff)
                   (incf (aref norm big) diff)
                   (decf (aref norm big) (min (- diff) (1- (aref norm big)))))))
    (let ((bw (make-bw)))
      (%write-ncount bw norm nsym log)
      (let* ((table (%bw-pad bw))
             (ct (build-ctable norm nsym log))
             (sw (make-bw)) c1 c2 (k 0))
        ;; FSE_compress_usingCTable: from the end, two states in turn; the
        ;; decoder's first state reads WEIGHTS[0].
        (if (oddp n)
            (setf c1 (init-cstate2 ct (aref weights (- n 1)))
                  c2 (init-cstate2 ct (aref weights (- n 2)))
                  k (- n 3))
            (setf c2 (init-cstate2 ct (aref weights (- n 1)))
                  c1 (init-cstate2 ct (aref weights (- n 2)))
                  k (- n 3)))
        (when (oddp n) (encode-symbol sw c1 (aref weights k)) (decf k))
        (loop while (>= k 1) do
          (encode-symbol sw c2 (aref weights k))
          (encode-symbol sw c1 (aref weights (1- k)))
          (decf k 2))
        (flush-cstate sw c2) (flush-cstate sw c1)
        (let* ((stream (bw-finish sw))
               (total (+ (length table) (length stream))))
          (when (< total 128)
            (let ((out (u:make-octets (1+ total))))
              (setf (aref out 0) total)
              (replace out table :start1 1)
              (replace out stream :start1 (1+ (length table)))
              out)))))))

(defun %direct-weights (weights n)
  "WEIGHTS[0:N] as a direct description, 4 bits each, or NIL past 128."
  (when (<= 1 n 128)
    (let ((out (u:make-octets (1+ (ceiling n 2)))))
      (setf (aref out 0) (+ 127 n))
      (dotimes (s n out)
        (setf (aref out (1+ (ash s -1)))
              (logior (aref out (1+ (ash s -1)))
                      (if (evenp s) (ash (aref weights s) 4) (aref weights s))))))))

(defun %huff-weights (h)
  "H's weights for bytes 0 to the last one present, and that last byte: the
decoder works out its weight from the others."
  (let* ((nbits (henc-nbits h)) (mb (henc-max-bits h))
         (last (position-if #'plusp nbits :from-end t))
         (weights (make-array 256 :element-type 'fixnum :initial-element 0)))
    (dotimes (s last)
      (when (plusp (aref nbits s)) (setf (aref weights s) (- (1+ mb) (aref nbits s)))))
    (values weights last)))

(defun %huff-description (h)
  "Set H's Huffman_Tree_Description: direct (4 bits a weight) or
FSE-compressed, whichever is shorter; NIL when neither can be written."
  (multiple-value-bind (weights last) (%huff-weights h)
    (let ((nbits (henc-nbits h)) (mb (henc-max-bits h))
          (direct (%direct-weights weights last))
          (fse nil))
    (when (>= last 2)
      (setf fse (%fse-weights weights last))
      ;; Read it back as a decoder would; it must give the same weights.
      (when fse
        (setf (aref weights last) (- (1+ mb) (aref nbits last)))
        (multiple-value-bind (got n)
            (ignore-errors (read-huffman-weights (u:make-reader fse 0 (length fse))))
          (unless (and got (= n (1+ last)) (not (mismatch got weights :end1 n :end2 n)))
            (setf fse nil)))))
    (setf (henc-desc h)
          (cond ((and direct fse) (if (< (length fse) (length direct)) fse direct))
                (t (or direct fse))))
    h)))

(defun %build-henc (freqs)
  "An encoding table for literals with FREQS (two or more distinct bytes)."
  (let ((h (make-henc)))
    (%huff-lengths freqs (henc-nbits h))
    (%huff-codes h)
    (%huff-description h)))

;;; ---- the literals section ------------------------------------------------

(defun %write-literals-header (out regen &optional (type 0))
  "Raw (TYPE 0) or RLE (TYPE 1) literals header for REGEN bytes."
  (cond ((< regen 32) (vector-push-extend (logior type (ash regen 3)) out))
        ((< regen 4096)
         (vector-push-extend (logior type #x04 (ash (logand regen #xf) 4)) out)
         (vector-push-extend (ash regen -4) out))
        (t (vector-push-extend (logior type #x0c (ash (logand regen #xf) 4)) out)
           (vector-push-extend (logand (ash regen -4) #xff) out)
           (vector-push-extend (ash regen -12) out))))

(defun %raw-literals-size (n)
  (+ n (cond ((< n 32) 1) ((< n 4096) 2) (t 3))))

(defun %huff-stream (out h lits start end)
  "Append LITS[START:END] coded with H, last to first, to OUT as one
bitstream.  Returns its length."
  (declare (type (vector (unsigned-byte 8)) lits) (type fixnum start end)
           (optimize speed))
  (let ((codes (henc-codes h)) (nbits (henc-nbits h))
        (from (fill-pointer out)) (acc 0) (n 0))
    (declare (type (simple-array fixnum (256)) codes nbits)
             (type (unsigned-byte 32) acc) (type (integer 0 32) n))
    (loop for i of-type fixnum from (1- end) downto start
          do (let ((s (aref lits i)))
               (setf acc (logior acc (the (unsigned-byte 32) (ash (aref codes s) n))))
               (incf n (aref nbits s))
               (loop while (>= n 8) do
                 (vector-push-extend (logand acc #xff) out)
                 (setf acc (ash acc -8))
                 (decf n 8))))
    ;; The 1-bit end mark, then padding.
    (vector-push-extend (logand (logior acc (ash 1 n)) #xff) out)
    (- (fill-pointer out) (the fixnum from))))

(defun %huff-cost (h freqs)
  "Bytes to code literals with FREQS using H, in one stream or four; NIL when
H lacks a code for one of them."
  (let ((bits 0) (n 0) (nbits (henc-nbits h)))
    (dotimes (s 256)
      (let ((f (aref freqs s)))
        (when (plusp f)
          (when (zerop (aref nbits s)) (return-from %huff-cost nil))
          (incf n f)
          (incf bits (* f (aref nbits s))))))
    (if (<= n 1023) (+ 3 (ceiling (1+ bits) 8)) (+ 5 6 4 (ceiling bits 8)))))

(defun %write-huff-literals (out lits h treeless)
  "Write LITS coded with H: a Compressed literals section with H's
description, or with TREELESS, one that reuses the decoder's table.  Returns
NIL, writing nothing, when the sizes don't fit the header."
  ;; The header's size depends on the section's, so write the header's
  ;; largest form, then the rest, and close up the gap.
  (let* ((n (length lits))
         (desc (if treeless #() (henc-desc h)))
         (four (> n 1023))
         (start (fill-pointer out))
         (body (+ start 5)))
    (dotimes (i 5) (vector-push-extend 0 out))
    (out-append out desc 0 (length desc))
    (if four
        (let ((q (ceiling n 4)) (jump (fill-pointer out)))
          (dotimes (i 6) (vector-push-extend 0 out))
          (dotimes (i 4)
            (let ((size (%huff-stream out h lits (* i q) (if (= i 3) n (* (1+ i) q)))))
              (when (< i 3)
                (setf (aref out (+ jump (* 2 i))) (logand size #xff)
                      (aref out (+ jump (* 2 i) 1)) (ash size -8))))))
        (%huff-stream out h lits 0 n))
    (let* ((comp (- (fill-pointer out) body))
           (sf (cond ((not four) 0) ((and (<= n 16383) (<= comp 16383)) 2) (t 3)))
           (type (if treeless 3 2))
           (hsize (case sf (0 3) (2 4) (t 5)))
           (header (ecase sf
                     (0 (logior type (ash n 4) (ash comp 14)))
                     (2 (logior type (ash 2 2) (ash n 4) (ash comp 18)))
                     (3 (logior type (ash 3 2) (ash n 4) (ash comp 22))))))
      (when (and (zerop sf) (> comp 1023))
        (setf (fill-pointer out) start)
        (return-from %write-huff-literals nil))
      (replace out out :start1 (+ start hsize) :start2 body)
      (setf (fill-pointer out) (+ start hsize comp))
      (dotimes (i hsize) (setf (aref out (+ start i)) (ldb (byte 8 (* 8 i)) header)))
      t)))

(defun %write-literals (out lits prev)
  "Append the literals section for LITS to OUT, in the smallest form: raw,
RLE, Huffman-coded with a new table, or with PREV, the decoder's table from
the last compressed literals (Treeless).  Returns the decoder's table after
this section: a new one, or PREV."
  (let ((n (length lits)))
    (when (< n +huf-min-literals+)
      (%write-literals-header out n)
      (out-append out lits 0 n)
      (return-from %write-literals prev))
    (let ((freqs (make-array 256 :element-type 'fixnum :initial-element 0)))
      (loop for x across lits do (incf (aref freqs x)))
      (when (= 1 (count-if #'plusp freqs))
        (%write-literals-header out n 1)
        (vector-push-extend (aref lits 0) out)
        (return-from %write-literals prev))
      (let* ((raw (%raw-literals-size n))
             (new (%build-henc freqs))
             (new-cost (and (henc-desc new)
                            (+ (length (henc-desc new)) (%huff-cost new freqs))))
             (old-cost (and prev (%huff-cost prev freqs)))
             (start (fill-pointer out)))
        (flet ((try (h treeless)
                 ;; Keep the section only if it beats raw literals.
                 (if (and (%write-huff-literals out lits h treeless)
                          (< (- (fill-pointer out) start) raw))
                     t
                     (progn (setf (fill-pointer out) start) nil))))
          (cond ((and old-cost (or (null new-cost) (<= old-cost new-cost)) (< old-cost raw)
                      (try prev t))
                 prev)
                ((and new-cost (< new-cost raw) (try new nil))
                 new)
                (t (%write-literals-header out n)
                   (out-append out lits 0 n)
                   prev)))))))
