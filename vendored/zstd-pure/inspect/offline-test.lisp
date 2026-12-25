;;;; inspect/offline-test.lisp — offline gate (reads committed vectors).
;;;;
;;;; Vectors under inspect/vectors/ were produced by libzstd (python zstandard);
;;;; <name>.raw is the original, <name>.lN.zst the level-N frame.  Decoding each
;;;; .zst must reproduce its .raw byte-for-byte.  XXH64 is checked against known
;;;; answers.  The compressor and the stream encoder round-trip through the
;;;; decoder.  Run: bin/test, or in an image (asdf:test-system "zstd-pure")

(defpackage #:zstd-pure.test
  (:use #:cl)
  (:local-nicknames (#:z #:zstd-pure) (#:u #:zstd-pure.util) (#:xxh #:zstd-pure.xxhash))
  (:export #:run))

(in-package #:zstd-pure.test)

(defvar *pass* 0) (defvar *fail* 0)
(defun ok (name good)
  (if good (progn (incf *pass*) (format t "  ok   ~a~%" name))
      (progn (incf *fail*) (format t "  FAIL ~a~%" name))))

(defun slurp (path)
  (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (when s
      (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
        (read-sequence b s) b))))

(defun vectors-dir ()
  (asdf:system-relative-pathname "zstd-pure" "inspect/vectors/"))

(defun str-octets (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(defun test-xxh64 ()
  (format t "~%XXH64 (known answers):~%")
  (ok "xxh64 \"\""   (= (xxh:xxh64 (str-octets ""))     #xef46db3751d8e999))
  (ok "xxh64 \"a\""  (= (xxh:xxh64 (str-octets "a"))    #xd24ec4f1a98c6e5b))
  (ok "xxh64 test"   (= (xxh:xxh64 (str-octets "test")) #x4fdcca5ddb678139)))

(defun test-vectors ()
  "Decode every committed .zst vector and compare to its .raw original
(byte-for-byte).  The .raw name is the prefix before the first dot."
  (format t "~%decode vs libzstd vectors:~%")
  (dolist (zf (sort (directory (merge-pathnames "*.zst" (vectors-dir)))
                    #'string< :key #'namestring))
    (let* ((nm (pathname-name zf))                       ; e.g. "text.l3"
           (base (subseq nm 0 (position #\. nm)))
           (raw (slurp (merge-pathnames (format nil "~a.raw" base) (vectors-dir)))))
      (when raw
        (ok (format nil "~a (~d B)" nm (length raw))
            (ignore-errors (equalp (z:decompress (slurp zf)) raw)))))))

(defun test-compress ()
  "Round-trip: our compressor's output must decode back to the original."
  (format t "~%compress -> decompress round-trip:~%")
  (flet ((rt (label data)
           (ok (format nil "~a (~d B)" label (length data))
               (ignore-errors (equalp (z:decompress (z:compress data)) data)))))
    (rt "empty" (str-octets ""))
    (rt "tiny" (str-octets "hi"))
    (rt "text" (str-octets (with-output-to-string (s) (dotimes (i 100) (write-string "the quick brown fox. " s)))))
    (rt "repeat" (make-array 5000 :element-type '(unsigned-byte 8) :initial-element 65))
    (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))   ; multi-block, mixed
      (dotimes (i 70000) (setf (aref v i) (if (< (mod i 7) 5) 97 (mod i 256))))
      (rt "mixed-70k" v))
    (rt "checksum" (str-octets "checksummed content here, repeated. "))))

(defun cat-octets (parts)
  (let ((out (make-array (reduce #'+ parts :key #'length) :element-type '(unsigned-byte 8)))
        (i 0))
    (dolist (p parts out) (replace out p :start1 i) (incf i (length p)))))

(defun text-octets (seed n)
  "N bytes of word salad from a small vocabulary: compressible, not periodic."
  (let ((words #("the " "quick " "brown " "fox " "jumps " "over " "lazy " "dog " "<li>" "</li>"))
        (out (make-array n :element-type '(unsigned-byte 8)))
        (x seed) (i 0))
    (loop while (< i n) do
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
      (loop for ch across (aref words (mod (ash x -16) (length words)))
            while (< i n) do (setf (aref out i) (char-code ch)) (incf i)))
    out))

(defun random-octets (seed n)
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n out)
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648)
            (aref out i) (ldb (byte 8 16) x)))))

(defun lcg-octets (seed n fn)
  "N octets, each (FN x) for a fresh pseudo-random 16-bit X."
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n out)
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648)
            (aref out i) (funcall fn (ldb (byte 16 8) x))))))

(defparameter +empty-last-block+
  (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 0 0))
  "A raw block of size 0 with Last_Block set: what COMPRESS-FINISH appends.")

(defun stream-ok-p (inputs &rest keys)
  "Compress INPUTS, one flush each, with a stream encoder made from KEYS.
True when every prefix of flushes, closed with an empty last block, decodes
to the inputs so far, and the finished stream decodes to all of them."
  (let ((enc (apply #'z:make-stream-encoder keys))
        (sent '()) (fed '()))
    (dolist (in inputs)
      (push (z:compress-flush enc in) sent)
      (push in fed)
      (unless (equalp (z:decompress (cat-octets (reverse (cons +empty-last-block+ sent))))
                      (cat-octets (reverse fed)))
        (return-from stream-ok-p nil)))
    (equalp (z:decompress (cat-octets (reverse (cons (z:compress-finish enc) sent))))
            (cat-octets inputs))))

(defun match-offsets (buf window-log &optional (ways 1))
  "The offsets of the stream matcher's sequences over BUF, resolved through
the decoder's repeat-offset rules."
  (let* ((rep (make-array 3 :element-type 'fixnum :initial-contents '(1 4 8)))
         (seqs (z::%match buf 0 (length buf) 0
                          (make-array (* ways 4096) :element-type 'fixnum :initial-element -1) 12
                          (ash 1 window-log)
                          (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
                          (copy-seq rep) ways)))
    (mapcar (lambda (seq) (z::resolve-offset rep (second seq) (first seq))) seqs)))

(defun test-stream ()
  "Streaming: every flush decodes on its own, and matches reach earlier flushes."
  (format t "~%stream encoder (compress-flush / compress-finish):~%")
  (flet ((rt (label inputs &rest keys)
           (ok (format nil "~a (~d flushes, ~d B)" label (length inputs) (reduce #'+ inputs :key #'length))
               (ignore-errors (apply #'stream-ok-p inputs keys)))))
    (rt "no flushes" '())
    (rt "one empty flush" (list (str-octets "")))
    (rt "small events" (loop for i below 40 collect (str-octets (format nil "data: {\"n\":~d,\"msg\":\"hello\"}~%~%" i))))
    (rt "empty flushes between" (list (str-octets "abcdabcdabcd") (str-octets "") (str-octets "abcdabcd") (str-octets "")))
    (rt "text" (loop for s from 1 to 8 collect (text-octets s 3000)))
    (rt "150k flush, multi-block" (list (text-octets 9 150000) (text-octets 10 20000)))
    (rt "window-log 10, repeats farther than the window"
        (let ((a (text-octets 11 1500))) (list a (text-octets 12 1500) a a))
        :window-log 10)
    (rt "window-log 10, 4k flushes" (loop for s from 1 to 6 collect (text-octets s 4096)) :window-log 10)
    ;; Our decoder accepts any offset it has history for, so check the
    ;; window directly: a flush that repeats 2000 random bytes may only
    ;; match within 1024 bytes.
    (let* ((r (random-octets 5 2000))
           (buf (cat-octets (list r r))))
      (rt "window-log 10, a repeat 2000 B back in one flush" (list buf) :window-log 10)
      (ok "window-log 10: no offset beyond 1024"
          (ignore-errors
           (every (lambda (off) (<= off 1024)) (match-offsets buf 10)))))
    (rt "hash-log 8" (loop for s from 1 to 4 collect (text-octets s 5000)) :hash-log 8)
    (dolist (ways '(1 2 4))
      (rt (format nil "hash-ways ~d" ways) (loop for s from 1 to 4 collect (text-octets s 5000))
          :hash-ways ways)
      (let* ((r (random-octets 5 2000)) (buf (cat-octets (list r r))))
        (ok (format nil "window-log 10, hash-ways ~d: no offset beyond 1024" ways)
            (ignore-errors (every (lambda (off) (<= off 1024)) (match-offsets buf 10 ways))))))
    (ok "hash-ways 3 is refused"
        (handler-case (progn (z:make-stream-encoder :hash-ways 3) nil) (error () t)))
    (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))
      (dotimes (i 70000) (setf (aref v i) (if (< (mod i 7) 5) 97 (mod i 256))))
      (rt "mixed-70k, split" (list (subseq v 0 30000) (subseq v 30000))))
    (let ((r (random-octets 1 5000)))
      (rt "random, then repeated" (list r r)))
    ;; Random bytes match nothing but the earlier flush, so the repeat is a
    ;; single sequence reaching back into it.
    (let* ((enc (z:make-stream-encoder))
           (event (random-octets 3 2000))
           (first (length (z:compress-flush enc event)))
           (second (length (z:compress-flush enc event))))
      (ok (format nil "repeat of a 2000 B flush costs ~d B (first ~d B)" second first)
          (< second 40)))
    (ok "flush after finish signals zstd-error"
        (let ((enc (z:make-stream-encoder)))
          (z:compress-finish enc)
          (handler-case (progn (z:compress-flush enc (str-octets "x")) nil)
            (z:zstd-error () t))))
    (ok "finish twice returns no more bytes"
        (let ((enc (z:make-stream-encoder)))
          (z:compress-finish enc)
          (zerop (length (z:compress-finish enc)))))
    ;; One history buffer of at most twice the window: a larger flush goes
    ;; through in window-sized parts.
    (dolist (wlog '(10 15))
      (let* ((window (ash 1 wlog)) (n (floor (* 5 window) 2)))
        (rt (format nil "window-log ~d, flushes of 2.5 windows" wlog)
            (list (text-octets 3 n) (random-octets 4 n) (text-octets 3 n) (text-octets 5 100))
            :window-log wlog)
        (ok (format nil "window-log ~d, the buffer stays within 2 windows" wlog)
            (let ((enc (z:make-stream-encoder :window-log wlog)))
              (dotimes (i 3) (z:compress-flush enc (text-octets i n)))
              (<= (length (z::stream-encoder-buf enc)) (* 2 window))))))))

(defun literals-round-trip (lits &optional (ds (z::make-dstate)) prev)
  "Write LITS with %WRITE-LITERALS (PREV: the table a decoder holds) and read
the section back with DECODE-LITERALS through DS.  Returns (values same-p
literals-type size-format new-table)."
  (let* ((v (make-array (length lits) :element-type '(unsigned-byte 8) :adjustable t
                                      :fill-pointer (length lits) :initial-contents lits))
         (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (table (z::%write-literals out v prev))
         (bytes (coerce out '(simple-array (unsigned-byte 8) (*))))
         (got (z::decode-literals (zstd-pure.util:make-reader bytes 0 (length bytes)) ds)))
    (values (equalp got (coerce lits '(simple-array (unsigned-byte 8) (*))))
            (logand (aref bytes 0) 3) (logand (ash (aref bytes 0) -2) 3) table)))

(defun weighted-octets (seed n weights)
  "N bytes drawn with WEIGHTS, an alist of (byte . weight)."
  (let ((total (reduce #'+ weights :key #'cdr)) (x seed)
        (v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v)
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
      (let ((r (mod (ash x -8) total)))
        (setf (aref v i) (loop for (b . w) in weights
                               when (< r w) return b
                               do (decf r w)))))))

(defun description-reads-back-p (desc h)
  "Does DESC decode, through READ-HUFFMAN-TREE, to H's code?"
  (let ((table (z::read-huffman-tree (zstd-pure.util:make-reader desc 0 (length desc)))))
    (and (= (z::huff-table-max-bits table) (z::henc-max-bits h))
         (loop for s below 256
               for nb = (aref (z::henc-nbits h) s)
               always (or (zerop nb)
                          (let ((slot (ash (aref (z::henc-codes h) s) (- (z::henc-max-bits h) nb))))
                            (and (= (aref (z::huff-table-sym table) slot) s)
                                 (= (aref (z::huff-table-nb table) slot) nb))))))))

(defun test-entropy ()
  "Huffman-coded literals, repeat offsets, and the decoder state they share."
  (format t "~%Huffman literals and repeat offsets:~%")
  (let ((utf8 (sb-ext:string-to-octets
               (with-output-to-string (o)
                 (dotimes (i 3000) (write-string (aref #("東京" "の" "玉文堂" "です。" "<li>" "¥1,200" "書道")
                                                       (mod (* i 7919) 7)) o)))
               :external-format :utf-8)))
    ;; Literals sections, each read back by the decoder.
    (loop for (label lits want-type want-sf) in
          `(("31 bytes go raw" ,(text-octets 1 31) 0 nil)
            ("one byte repeated: RLE" ,(make-array 40 :element-type '(unsigned-byte 8) :initial-element 65) 1 nil)
            ("2 symbols, 1 stream" ,(weighted-octets 1 500 '((65 . 3) (66 . 1))) 2 0)
            ("text, 1023 bytes: 1 stream" ,(text-octets 2 1023) 2 0)
            ("text, 1024 bytes: 4 streams" ,(text-octets 3 1024) 2 2)
            ("text, 16383 bytes: 4 streams, 14-bit sizes" ,(text-octets 4 16383) 2 2)
            ("text, 16384 bytes: 4 streams, 18-bit sizes" ,(text-octets 5 16384) 2 3)
            ("text, 120000 bytes" ,(text-octets 6 120000) 2 3)
            ("UTF-8: bytes past 127, FSE weights" ,(subseq utf8 0 5000) 2 2)
            ("random bytes go raw" ,(random-octets 7 2000) 0 nil))
          do (multiple-value-bind (same type sf) (ignore-errors (literals-round-trip lits))
               (ok (format nil "literals: ~a" label)
                   (and same (= type want-type) (or (null want-sf) (= sf want-sf))))))
    ;; Tree descriptions: direct and FSE weights both read back.
    (loop for (label freqs-of) in
          `(("2 symbols" ((0 . 5) (1 . 3)))
            ("skewed, 40 symbols" ,(loop for b from 60 below 100 collect (cons b (1+ (* (- b 59) (- b 59))))))
            ("128 symbols" ,(loop for b below 128 collect (cons b (1+ (mod (* b 37) 50)))))
            ("past 127: FSE weights only" ,(loop for b from 100 below 230 collect (cons b (1+ (mod b 9))))))
          do (let ((freqs (make-array 256 :element-type 'fixnum :initial-element 0)))
               (loop for (b . f) in freqs-of do (setf (aref freqs b) f))
               (let ((h (z::%build-henc freqs)))
                 (multiple-value-bind (weights last) (z::%huff-weights h)
                   (let ((direct (z::%direct-weights weights last))
                         (fse (z::%fse-weights weights last)))
                     (ok (format nil "tree, ~a: direct ~:[none~;~:*~d B~], FSE ~:[none~;~:*~d B~]"
                                 label (and direct (length direct)) (and fse (length fse)))
                         (and (or direct fse)
                              (or (null direct) (description-reads-back-p direct h))
                              (or (null fse) (description-reads-back-p fse h))
                              (eq (null direct) (> last 128)))))))))
    ;; Fibonacci frequencies need codes longer than 11 bits; the limit keeps
    ;; the code complete.
    (let ((freqs (make-array 256 :element-type 'fixnum :initial-element 0)))
      (loop for s below 30 for a = 1 then b and b = 1 then (+ a b) do (setf (aref freqs s) a))
      (let* ((h (z::%build-henc freqs)) (nb (z::henc-nbits h)))
        (ok "Fibonacci frequencies: codes of at most 11 bits, complete"
            (and (= 11 (reduce #'max nb))
                 (= (ash 1 11) (loop for l across nb when (plusp l) sum (ash 1 (- 11 l))))
                 (description-reads-back-p (z::henc-desc h) h)))))
    ;; Treeless: the next section reuses the table.
    (let ((ds (z::make-dstate)))
      (multiple-value-bind (same1 type1 sf1 table) (literals-round-trip (text-octets 8 3000) ds)
        (declare (ignore sf1))
        (multiple-value-bind (same2 type2) (literals-round-trip (text-octets 9 3000) ds table)
          (ok "treeless literals reuse the previous table" (and same1 same2 (= type1 2) (= type2 3)))))
      (multiple-value-bind (same type) (literals-round-trip (make-array 100 :element-type '(unsigned-byte 8) :initial-element 200)
                                                            ds (z::%build-henc (let ((f (make-array 256 :element-type 'fixnum :initial-element 0))) (setf (aref f 1) 1 (aref f 2) 1) f)))
        (ok "a table without the byte isn't reused" (and same (/= type 3)))))
    ;; Repeat offsets: every repeat code, after literals and after none.
    (let ((seen '()))
      (dolist (buf (list (text-octets 10 20000) utf8
                         ;; text and random bytes in turn: matches alternate
                         ;; between two offsets
                         (cat-octets (list (text-octets 3 300) (random-octets 5 50) (text-octets 3 300)
                                           (random-octets 6 50) (text-octets 3 300)))
                         ;; 100 random bytes, then again with one changed:
                         ;; a match, a literal, and the same offset again
                         (let* ((r (random-octets 13 100)) (r2 (copy-seq r)))
                           (setf (aref r2 50) (logxor (aref r2 50) 1))
                           (cat-octets (list r r2)))))
        (let ((rep (make-array 3 :element-type 'fixnum :initial-contents '(1 4 8))))
          (dolist (seq (z::%match buf 0 (length buf) 0
                                  (make-array 4096 :element-type 'fixnum :initial-element -1) 12
                                  (length buf)
                                  (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
                                  rep))
            (when (<= (second seq) 3) (pushnew (list (second seq) (zerop (first seq))) seen :test #'equal)))))
      (ok (format nil "all 6 repeat codes used: ~s" seen) (= 6 (length seen))))
    ;; One-shot frames: repeat offsets and the table span blocks, across a
    ;; raw block.
    (let* ((a (text-octets 11 140000)) (r (random-octets 12 140000))
           (sandwich (cat-octets (list a r a))))
      (ok "one-shot, text / random (raw block) / text, 420 KB"
          (ignore-errors (equalp (z:decompress (z:compress sandwich)) sandwich)))
      (ok "one-shot, UTF-8" (ignore-errors (equalp (z:decompress (z:compress utf8)) utf8)))))
  ;; Tiny flushes that repeat earlier text: some go raw after their
  ;; compressed form moved the repeat offsets or made a new table, which
  ;; the decoder never sees.
  (let ((raw-after-change 0))
    (dolist (wlog '(15 10))
      (dotimes (seed 40)
        (let* ((x (+ 1000 seed))
               (text (text-octets seed 2000))
               (inputs (loop repeat 60
                             collect (let* ((n (+ 1 (mod (setf x (mod (+ (* x 69069) 1) 4294967296)) 60)))
                                            (at (mod (ash x -8) (- 2000 n))))
                                       (subseq text at (+ at n)))))
               (enc (z:make-stream-encoder :window-log wlog)))
          (dolist (in inputs)
            (let ((out (z:compress-flush enc in)))
              (when (and (plusp (length in)) (= (length out) (+ 3 (length in)
                                                                  (if (eq in (first inputs)) 6 0))))
                (incf raw-after-change))))
          (unless (ignore-errors (stream-ok-p inputs :window-log wlog))
            (ok (format nil "tiny repeating flushes, seed ~d, window-log ~d" seed wlog) nil)))))
    (ok (format nil "80 streams of 60 tiny repeating flushes (~d raw blocks)" raw-after-change) t))
  ;; Short flushes of random bytes over small alphabets: no matches, so
  ;; Huffman literals decide; where they save a byte or two, the block goes
  ;; raw although its literals made a new table.
  (let ((bad 0))
    (dotimes (seed 200)
      (let* ((x (+ 77 seed))
             (inputs (loop repeat 40
                           collect (let* ((n (+ 32 (mod (setf x (mod (+ (* x 69069) 1) 4294967296)) 70)))
                                          (k (+ 2 (mod (ash x -12) 40))))
                                     (lcg-octets x n (lambda (r) (+ 40 (mod r k))))))))
        (unless (ignore-errors (stream-ok-p inputs))
          (incf bad))))
    (ok (format nil "200 streams of short flushes over small alphabets (~d bad)" bad) (zerop bad))))

(defun run ()
  (setf *pass* 0 *fail* 0)
  (format t "~&=== zstd-pure offline gate ===~%")
  (test-xxh64)
  (test-vectors)
  (test-compress)
  (test-stream)
  (test-entropy)
  (format t "~%=== ~d passed, ~d failed ===~%" *pass* *fail*)
  (when (plusp *fail*) (error "zstd-pure: ~d failures" *fail*))
  t)
