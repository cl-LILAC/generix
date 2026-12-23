;;;; PNG decoding is a cold path. Only the premultiplied canvas survives the
;;;; first lookup. Neither decoding nor drawing requires a window system.
(defpackage #:generix.icons
  (:use #:cl #:generix.canvas)
  (:export #:find-icon #:list-icons #:register-icon-file #:icon-width #:icon-height
           #:canvas-draw-icon #:ensure-default-icons-loaded))
(in-package #:generix.icons)

(defun png-error (message) (error "Invalid icon PNG: ~A" message))

(defvar *empty-octets* (make-array 0 :element-type '(unsigned-byte 8)))
(defvar *empty-u32* (make-array 0 :element-type '(unsigned-byte 32)))

(declaim (inline be32))
(defun be32 (bytes pos)
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum pos))
  (logior (ash (aref bytes pos) 24) (ash (aref bytes (+ pos 1)) 16)
          (ash (aref bytes (+ pos 2)) 8) (aref bytes (+ pos 3))))

(defconstant +huffman-fast-bits+ 9)
(defconstant +huffman-fast-size+ 512)
(defconstant +huffman-fast-mask+ 511)

(defstruct (deflate-reader (:conc-name dr-))
  (data *empty-octets* :type (simple-array (unsigned-byte 8) (*)))
  (pos 2 :type fixnum)
  (end 0 :type fixnum)
  (bits 0 :type fixnum)
  (count 0 :type fixnum))

(declaim (inline take-bits))
(defun take-bits (r n)
  ;; Deflate packs integers least-significant bit first. Stored blocks unwind
  ;; whole unread buffered bytes back to DR-POS before byte-aligning.
  (declare (type deflate-reader r) (type (integer 0 24) n) (optimize (speed 3) (safety 1)))
  (let ((bits (dr-bits r))
        (count (dr-count r))
        (pos (dr-pos r))
        (end (dr-end r))
        (data (dr-data r)))
    (declare (type fixnum bits count pos end)
             (type (simple-array (unsigned-byte 8) (*)) data))
    (loop while (< count n) do
      (when (>= pos end) (png-error "truncated DEFLATE block"))
      (setf bits (logior bits (the fixnum (ash (aref data pos) count))))
      (incf count 8)
      (incf pos))
    (let ((val (logand bits (the fixnum (1- (the fixnum (ash 1 n)))))))
      (declare (type fixnum val))
      (setf (dr-bits r) (ash bits (- n))
            (dr-count r) (- count n)
            (dr-pos r) pos)
      val)))

(declaim (inline %reverse-bits))
(defun %reverse-bits (code width)
  (declare (type fixnum code width))
  (let ((rev 0))
    (declare (type fixnum rev))
    (dotimes (i width rev)
      (setf rev (logior (ash rev 1) (logand code 1))
            code (ash code -1)))))

(defstruct (huffman-tree (:conc-name htree-))
  (counts (make-array 16 :element-type 'fixnum :initial-element 0)
          :type (simple-array fixnum (16)))
  (symbols (make-array 0 :element-type 'fixnum)
           :type (simple-array fixnum (*)))
  (fast (make-array +huffman-fast-size+ :element-type 'fixnum :initial-element 0)
        :type (simple-array fixnum (512))))

(defun huffman (lengths)
  (let ((counts (make-array 16 :element-type 'fixnum :initial-element 0))
        (remaining 1)
        (total 0))
    (loop for n across lengths when (plusp n) do
      (incf (aref counts n))
      (incf total))
    (loop for n from 1 to 15 do
      (setf remaining (- (* 2 remaining) (aref counts n)))
      (when (minusp remaining) (png-error "oversubscribed Huffman tree")))
    (let ((symbols (make-array total :element-type 'fixnum))
          (next-off (make-array 16 :element-type 'fixnum :initial-element 0))
          (fast (make-array +huffman-fast-size+ :element-type 'fixnum :initial-element 0)))
      (let ((off 0))
        (loop for n from 1 to 15 do
          (setf (aref next-off n) off)
          (incf off (aref counts n))))
      (loop for size across lengths for sym from 0 when (plusp size) do
        (let ((idx (aref next-off size)))
          (setf (aref symbols idx) sym
                (aref next-off size) (1+ idx))))
      ;; Precompute 9-bit reversed-bit lookup table for all codes of length 1..9.
      (let ((first 0)
            (index 0))
        (loop for len from 1 to +huffman-fast-bits+
              for count = (aref counts len) do
                (let ((step (ash 1 len)))
                  (dotimes (k count)
                    (let* ((code (+ first k))
                           (sym (aref symbols (+ index k)))
                           (rev (%reverse-bits code len))
                           (entry (logior (ash sym 5) len)))
                      (loop for slot from rev below +huffman-fast-size+ by step do
                        (setf (aref fast slot) entry)))))
                (incf index count)
                (setf first (ash (+ first count) 1))))
      (make-huffman-tree :counts counts :symbols symbols :fast fast))))

(defun read-symbol-code (r tree)
  ;; Fast path: single-table lookup for codes of length 1..9 bits.
  ;; Fallback: exact canonical bit-by-bit decode for 10..15 bit codes, EOF boundary, or errors.
  (declare (type deflate-reader r) (type huffman-tree tree) (optimize (speed 3) (safety 1)))
  (let ((bits (dr-bits r))
        (count (dr-count r))
        (pos (dr-pos r))
        (end (dr-end r))
        (data (dr-data r)))
    (declare (type fixnum bits count pos end)
             (type (simple-array (unsigned-byte 8) (*)) data))
    (loop while (and (< count +huffman-fast-bits+) (< pos end)) do
      (setf bits (logior bits (the fixnum (ash (aref data pos) count))))
      (incf count 8)
      (incf pos))
    (setf (dr-bits r) bits
          (dr-count r) count
          (dr-pos r) pos)
    (let* ((entry (aref (htree-fast tree) (logand bits +huffman-fast-mask+)))
           (len (logand entry 31)))
      (declare (type fixnum entry len))
      (when (and (plusp len) (<= len count))
        (setf (dr-bits r) (ash bits (- len))
              (dr-count r) (- count len))
        (return-from read-symbol-code (ash entry -5)))))
  (loop with first fixnum = 0
        with index fixnum = 0
        with code fixnum = 0
        with counts = (htree-counts tree)
        with symbols = (htree-symbols tree)
        for length fixnum from 1 to 15
        for count fixnum = (aref counts length) do
          (setf code (+ (ash code 1) (take-bits r 1)))
          (when (< code (+ first count))
            (return-from read-symbol-code (aref symbols (+ index (- code first)))))
          (incf index count)
          (setf first (ash (+ first count) 1)))
  (png-error "invalid Huffman code"))

(defparameter *fixed-literals*
  (huffman (concatenate 'vector (make-list 144 :initial-element 8) (make-list 112 :initial-element 9)
                        (make-list 24 :initial-element 7) (make-list 8 :initial-element 8))))
(defparameter *fixed-distances* (huffman (make-array 32 :initial-element 5)))

(defparameter *length-bases*
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59
            67 83 99 115 131 163 195 227 258)
          '(simple-array fixnum (29))))

(defun dynamic-trees (r)
  (let* ((nl (+ 257 (take-bits r 5))) (nd (1+ (take-bits r 5))) (nc (+ 4 (take-bits r 4)))
         (order #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))
         (alphabet (make-array 19 :initial-element 0))
         (lengths (make-array (+ nl nd) :initial-element 0)))
    (when (> nl 286) (png-error "reserved literal alphabet size"))
    (dotimes (i nc) (setf (aref alphabet (aref order i)) (take-bits r 3)))
    (loop with tree = (huffman alphabet) with i = 0 while (< i (+ nl nd)) do
          (let ((code (read-symbol-code r tree)))
            (multiple-value-bind (count value)
                (case code
                  (16 (when (zerop i) (png-error "repeat before first code length"))
                      (values (+ 3 (take-bits r 2)) (aref lengths (1- i))))
                  (17 (values (+ 3 (take-bits r 3)) 0))
                  (18 (values (+ 11 (take-bits r 7)) 0))
                  (otherwise (values 1 code)))
              (when (> (+ i count) (length lengths)) (png-error "code length repeat overflow"))
              (fill lengths value :start i :end (+ i count))
              (incf i count))))
    (when (zerop (aref lengths 256)) (png-error "missing end-of-block code"))
    (values (huffman (subseq lengths 0 nl)) (huffman (subseq lengths nl)))))

(declaim (inline match-length match-distance))
(defun match-length (r code)
  (declare (type deflate-reader r) (type fixnum code) (optimize (speed 3) (safety 1)))
  (unless (<= 257 code 285) (png-error "reserved length"))
  (let* ((bases *length-bases*)
         (i (- code 257)))
    (declare (type (simple-array fixnum (29)) bases) (type fixnum i))
    (+ (aref bases i) (take-bits r (if (= code 285) 0 (max 0 (1- (ash i -2))))))))

(defun match-distance (r tree)
  (declare (type deflate-reader r) (type huffman-tree tree) (optimize (speed 3) (safety 1)))
  (let ((code (read-symbol-code r tree)))
    (declare (type fixnum code))
    (when (> code 29) (png-error "reserved distance"))
    (if (< code 4) (1+ code)
        (let* ((extra (1- (ash code -1))) (base (1+ (ash (+ 2 (logand code 1)) extra))))
          (declare (type fixnum extra base))
          (+ base (take-bits r extra))))))

(defun inflate-zlib (data size &key (start 0) (end (length data)))
  (unless (typep data '(simple-array (unsigned-byte 8) (*)))
    (let ((copy (make-array (- end start) :element-type '(unsigned-byte 8))))
      (replace copy data :start2 start :end2 end)
      (setf data copy start 0 end (length copy))))
  (locally (declare (type (simple-array (unsigned-byte 8) (*)) data)
                    (type fixnum size start end))
    (let* ((n (- end start))
           (out (make-array size :element-type '(unsigned-byte 8)))
           (used 0)
           (r (make-deflate-reader :data data :pos (+ start 2) :end (- end 4))))
      (declare (type (simple-array (unsigned-byte 8) (*)) out) (type fixnum n used))
      (unless (and (>= n 6) (= 8 (logand 15 (aref data start))) (<= (ash (aref data start) -4) 7)
                   (zerop (mod (+ (ash (aref data start) 8) (aref data (1+ start))) 31))
                   (not (logbitp 5 (aref data (1+ start)))))
        (png-error "unsupported zlib header"))
      (let ((max-window (ash 256 (ash (aref data start) -4))))
        (declare (type fixnum max-window))
        (labels ((emit (value)
                   (declare (type (unsigned-byte 8) value))
                   (when (>= used size) (png-error "scanline data exceeds IHDR size"))
                   (setf (aref out used) value)
                   (incf used))
                 (compressed (literals distances)
                   (declare (type huffman-tree literals distances) (optimize (speed 3) (safety 1)))
                   (loop for code fixnum = (read-symbol-code r literals) do
                     (cond ((< code 256) (emit code))
                           ((= code 256) (return))
                           (t (let* ((count (match-length r code))
                                     (distance (match-distance r distances)))
                                (declare (type fixnum count distance))
                                (when (> distance (min used max-window))
                                  (png-error "distance outside history"))
                                (when (> (+ used count) size)
                                  (png-error "scanline data exceeds IHDR size"))
                                ;; Forward copying intentionally permits overlapping matches.
                                (let ((src (- used distance)))
                                  (declare (type fixnum src))
                                  (dotimes (j count)
                                    (setf (aref out used) (aref out src))
                                    (incf used)
                                    (incf src)))))))))
          (loop for final = (take-bits r 1) do
            (case (take-bits r 2)
              (0 (decf (dr-pos r) (ash (dr-count r) -3))
                 (setf (dr-count r) 0 (dr-bits r) 0)
                 (let ((len (take-bits r 16)))
                   (unless (= (logxor len #xffff) (take-bits r 16)) (png-error "invalid stored length"))
                   (let ((pos (dr-pos r)))
                     (when (> (+ pos len) (dr-end r)) (png-error "truncated DEFLATE block"))
                     (when (> (+ used len) size) (png-error "scanline data exceeds IHDR size"))
                     (replace out data :start1 used :start2 pos :end2 (+ pos len))
                     (incf used len)
                     (setf (dr-pos r) (+ pos len)))))
              (1 (compressed *fixed-literals* *fixed-distances*))
              (2 (multiple-value-call #'compressed (dynamic-trees r)))
              (3 (png-error "reserved block type")))
            until (= final 1))))
      (let ((effective-pos (- (dr-pos r) (ash (dr-count r) -3))))
        (unless (and (= used size) (= effective-pos (- end 4)))
          (png-error "wrong stream length")))
      (locally (declare (optimize (speed 3) (safety 1)))
        (let ((a 1) (b 0))
          (declare (type (unsigned-byte 32) a b))
          (dotimes (i size)
            (incf a (aref out i))
            (when (>= a 65521) (decf a 65521))
            (incf b a)
            (when (>= b 65521) (decf b 65521)))
          (unless (= (be32 data (- end 4)) (logior (ash b 16) a))
            (png-error "bad Adler-32"))))
      out)))

(declaim (inline paeth))
(defun paeth (a b c)
  (declare (type fixnum a b c))
  (let* ((p (- (+ a b) c))
         (da (abs (- p a)))
         (db (abs (- p b)))
         (dc (abs (- p c))))
    (declare (type fixnum p da db dc))
    (cond ((and (<= da db) (<= da dc)) a) ((<= db dc) b) (t c))))

(defun unfilter (rows width height channels)
  (declare (type (simple-array (unsigned-byte 8) (*)) rows)
           (type fixnum width height channels)
           (optimize (speed 3) (safety 1)))
  (let* ((row-bytes (the fixnum (* width channels)))
         (stride (the fixnum (1+ row-bytes))))
    (dotimes (y height)
      (let* ((start (the fixnum (1+ (the fixnum (* y stride)))))
             (end (the fixnum (+ start row-bytes)))
             (filter (aref rows (1- start))))
        (declare (type fixnum start end) (type (unsigned-byte 8) filter))
        (case filter
          (0 nil)
          (1 (loop for i fixnum from (+ start channels) below end do
               (setf (aref rows i)
                     (logand 255 (+ (aref rows i) (aref rows (- i channels)))))))
          (2 (when (plusp y)
               (loop for i fixnum from start below end do
                 (setf (aref rows i)
                       (logand 255 (+ (aref rows i) (aref rows (- i stride))))))))
          (3 (if (zerop y)
                 (loop for i fixnum from (+ start channels) below end do
                   (setf (aref rows i)
                         (logand 255 (+ (aref rows i) (ash (aref rows (- i channels)) -1)))))
                 (progn
                   (loop for i fixnum from start below (+ start channels) do
                     (setf (aref rows i)
                           (logand 255 (+ (aref rows i) (ash (aref rows (- i stride)) -1)))))
                   (loop for i fixnum from (+ start channels) below end do
                     (setf (aref rows i)
                           (logand 255 (+ (aref rows i)
                                          (ash (+ (aref rows (- i channels))
                                                  (aref rows (- i stride)))
                                               -1))))))))
          (4 (if (zerop y)
                 (loop for i fixnum from (+ start channels) below end do
                   (setf (aref rows i)
                         (logand 255 (+ (aref rows i) (aref rows (- i channels))))))
                 (progn
                   (loop for i fixnum from start below (+ start channels) do
                     (setf (aref rows i)
                           (logand 255 (+ (aref rows i) (aref rows (- i stride))))))
                   (loop for i fixnum from (+ start channels) below end do
                     (setf (aref rows i)
                           (logand 255 (+ (aref rows i)
                                          (paeth (aref rows (- i channels))
                                                 (aref rows (- i stride))
                                                 (aref rows (- i stride channels))))))))))
          (otherwise (png-error "unknown scanline filter")))))))

(defparameter *crc32-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c) (logxor #xedb88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun crc32 (data start end)
  (declare (type fixnum start end))
  (let ((table *crc32-table*)
        (crc #xffffffff))
    (declare (type (simple-array (unsigned-byte 32) (256)) table)
             (type (unsigned-byte 32) crc))
    (if (typep data '(simple-array (unsigned-byte 8) (*)))
        (locally (declare (type (simple-array (unsigned-byte 8) (*)) data)
                          (optimize (speed 3) (safety 1)))
          (loop for i fixnum from start below end do
            (setf crc (logxor (aref table (logand #xff (logxor crc (aref data i))))
                              (ash crc -8)))))
        (loop for i fixnum from start below end do
          (setf crc (logxor (aref table (logand #xff (logxor crc (the (unsigned-byte 8) (aref data i)))))
                            (ash crc -8)))))
    (logxor crc #xffffffff)))

(defun decode-icon (path)
  (let* ((bytes (with-open-file (in path :element-type '(unsigned-byte 8))
                  (let ((size (file-length in)))
                    (when (> size (* 32 1024 1024)) (png-error "icon file exceeds 32 MiB"))
                    (let ((data (make-array size :element-type '(unsigned-byte 8))))
                      (unless (= size (read-sequence data in)) (png-error "short file"))
                      data))))
         (idat-chunks nil) (idat-total 0)
         (width nil) (height nil) (channels nil) (transparent nil) (ended nil))
    (unless (and (>= (length bytes) 8) (null (mismatch bytes #(137 80 78 71 13 10 26 10) :end1 8)))
      (png-error "bad signature"))
    (loop with pos = 8 while (< pos (length bytes)) do
      (when (> (+ pos 12) (length bytes)) (png-error "truncated chunk"))
      (let* ((size (be32 bytes pos)) (start (+ pos 8)) (end (+ start size))
             (kind (be32 bytes (+ pos 4))))
        (when (> (+ end 4) (length bytes)) (png-error "invalid chunk length"))
        (unless (= (crc32 bytes (+ pos 4) end) (be32 bytes end)) (png-error "bad chunk CRC"))
        (unless (or width (= kind #x49484452)) (png-error "missing IHDR"))
        (case kind
          (#x49484452 ; IHDR
           (unless (and (null width) (= size 13)) (png-error "invalid IHDR"))
           (setf width (be32 bytes start) height (be32 bytes (+ start 4))
                 channels (case (aref bytes (+ start 9)) (2 3) (6 4)))
           (unless (and (plusp width) (plusp height) (<= (* width height) (* 4096 4096))
                        channels (= 8 (aref bytes (+ start 8)))
                        (zerop (logior (aref bytes (+ start 10)) (aref bytes (+ start 11))
                                       (aref bytes (+ start 12)))))
             (png-error "expected noninterlaced 8-bit RGB/RGBA icon")))
          (#x49444154 ; IDAT
           (push (cons start end) idat-chunks)
           (incf idat-total size))
          (#x74524e53 ; tRNS, optional RGB transparency key
           (unless (and (= channels 3) (= size 6)
                        (zerop (logior (aref bytes start) (aref bytes (+ start 2)) (aref bytes (+ start 4)))))
             (png-error "invalid transparency key"))
           (setf transparent (+ (ash (aref bytes (+ start 1)) 16)
                                (ash (aref bytes (+ start 3)) 8) (aref bytes (+ start 5)))))
          (#x49454e44 ; IEND
           (unless (and (zerop size) (= (+ end 4) (length bytes))) (png-error "invalid IEND"))
           (setf ended t) (return))
          (otherwise (unless (or (= kind #x504c5445) (logbitp 29 kind))
                       (png-error "unknown critical chunk"))))
        (setf pos (+ end 4))))
    (unless ended (png-error "missing IEND"))
    (let* ((stride (1+ (* width channels)))
           (rows (cond
                   ((null idat-chunks)
                    (inflate-zlib *empty-octets* (* height stride)))
                   ((null (cdr idat-chunks))
                    (inflate-zlib bytes (* height stride)
                                  :start (caar idat-chunks) :end (cdar idat-chunks)))
                   (t
                    (let ((zdata (make-array idat-total :element-type '(unsigned-byte 8)))
                          (off 0))
                      (dolist (slice (nreverse idat-chunks))
                        (let ((s (car slice)) (e (cdr slice)))
                          (replace zdata bytes :start1 off :start2 s :end2 e)
                          (incf off (- e s))))
                      (inflate-zlib zdata (* height stride)))))))
      (unfilter rows width height channels)
      (let ((canvas (make-rgba-canvas width height)))
        (dotimes (y height)
          (loop for x below width for i from (1+ (* y stride)) by channels
                for rgb = (+ (ash (aref rows i) 16) (ash (aref rows (+ i 1)) 8) (aref rows (+ i 2)))
                for alpha = (if (= channels 4) (aref rows (+ i 3)) (if (eql rgb transparent) 0 255))
                do (setf (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y width))))
                         (generix.canvas::%rgba->premul-argb32 (+ (ash rgb 8) alpha)))))
        canvas))))

(defstruct (icon (:constructor %make-icon (id path))) id path (canvas nil :type (or null rgba-canvas)))
(defvar *icons* (make-hash-table :test #'equal :synchronized t))
(defvar *decode-lock* (sb-thread:make-mutex :name "Generix icon cache"))

(defparameter *scaled-icon-cache-max* 128
  "Maximum number of pre-scaled icon rasters kept in the global LRU cache.")
(defvar *scaled-cache-lock* (sb-thread:make-mutex :name "Generix scaled icon cache"))
(defvar *scaled-icon-table* (make-hash-table :test #'eq :synchronized t))
(defvar *scaled-icon-entries* nil)
(defvar *scaled-icon-count* 0)
(defvar *scaled-icon-clock* 0)

(defstruct scaled-icon-entry
  (icon nil)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (pixels *empty-u32* :type (simple-array (unsigned-byte 32) (*)))
  (stamp 0 :type fixnum))

(declaim (inline %next-scaled-clock %find-scaled-entry))
(defun %next-scaled-clock ()
  (declare (optimize (speed 3) (safety 1)))
  (let ((clk (the fixnum *scaled-icon-clock*)))
    (setf *scaled-icon-clock* (if (< clk (1- most-positive-fixnum)) (1+ clk) 1))))

(defun %find-scaled-entry (entries w h)
  (declare (type fixnum w h) (optimize (speed 3) (safety 1)))
  (loop for e in entries
        when (and (= (scaled-icon-entry-width e) w)
                  (= (scaled-icon-entry-height e) h))
          return e))

(defun clear-scaled-icon-cache ()
  (sb-thread:with-mutex (*scaled-cache-lock*)
    (clrhash *scaled-icon-table*)
    (setf *scaled-icon-entries* nil
          *scaled-icon-count* 0))
  t)

(defun %scale-icon-pixels (source w h)
  (declare (type rgba-canvas source) (type fixnum w h) (optimize (speed 3) (safety 1)))
  (let* ((sw (canvas-width source))
         (sh (canvas-height source))
         (src (canvas-sap source))
         (pixels (make-array (the fixnum (* w h)) :element-type '(unsigned-byte 32))))
    (declare (type fixnum sw sh)
             (type (simple-array (unsigned-byte 32) (*)) pixels))
    (loop for dy fixnum from 0 below h
          for sy fixnum = (floor (the fixnum (* dy sh)) h)
          for src-row fixnum = (the fixnum (* sy sw))
          for dst-row fixnum = (the fixnum (* dy w)) do
            (loop for dx fixnum from 0 below w
                  for sx fixnum = (floor (the fixnum (* dx sw)) w) do
                    (setf (aref pixels (+ dst-row dx))
                          (sb-sys:sap-ref-32 src (the fixnum (ash (+ src-row sx) 2))))))
    pixels))

(defun %evict-lru-scaled-icon-locked ()
  (let ((oldest nil)
        (oldest-stamp most-positive-fixnum))
    (dolist (e *scaled-icon-entries*)
      (when (< (scaled-icon-entry-stamp e) oldest-stamp)
        (setf oldest e oldest-stamp (scaled-icon-entry-stamp e))))
    (when oldest
      (setf *scaled-icon-entries* (delete oldest *scaled-icon-entries* :test #'eq :count 1))
      (decf *scaled-icon-count*)
      (let* ((owner (scaled-icon-entry-icon oldest))
             (cur (gethash owner *scaled-icon-table*))
             (next (remove oldest cur :test #'eq :count 1)))
        (if next
            (setf (gethash owner *scaled-icon-table*) next)
            (remhash owner *scaled-icon-table*))))))

(defun %get-scaled-icon-pixels (icon source w h)
  (declare (type icon icon) (type rgba-canvas source) (type fixnum w h))
  (let ((hit (%find-scaled-entry (gethash icon *scaled-icon-table*) w h)))
    (when hit
      (setf (scaled-icon-entry-stamp hit) (%next-scaled-clock))
      (return-from %get-scaled-icon-pixels (scaled-icon-entry-pixels hit))))
  (sb-thread:with-mutex (*scaled-cache-lock*)
    (let ((hit (%find-scaled-entry (gethash icon *scaled-icon-table*) w h)))
      (when hit
        (setf (scaled-icon-entry-stamp hit) (%next-scaled-clock))
        (return-from %get-scaled-icon-pixels (scaled-icon-entry-pixels hit))))
    (let* ((pixels (%scale-icon-pixels source w h))
           (entry (make-scaled-icon-entry :icon icon :width w :height h
                                          :pixels pixels :stamp (%next-scaled-clock))))
      (loop while (and *scaled-icon-entries* (>= *scaled-icon-count* *scaled-icon-cache-max*)) do
        (%evict-lru-scaled-icon-locked))
      (push entry *scaled-icon-entries*)
      (incf *scaled-icon-count*)
      (setf (gethash icon *scaled-icon-table*)
            (cons entry (gethash icon *scaled-icon-table*)))
      pixels)))

(defun register-icon-file (id path)
  "Associate ID with PATH. Existing borrowers can finish painting a replaced icon."
  (let ((file (merge-pathnames path)))
    (sb-thread:with-mutex (*decode-lock*)
      (let ((old (gethash id *icons*)))
        (if (and old (equal file (icon-path old))) old
            (setf (gethash id *icons*) (%make-icon id file)))))))

(defun list-icons ()
  "Return the registered IDs, including icons whose pixels have not yet been needed."
  (sort (loop for id being the hash-keys of *icons* collect id) #'string-lessp))

(defun realize-icon (icon)
  (or (sb-thread:barrier (:read) (icon-canvas icon))
      (sb-thread:with-mutex (*decode-lock*)
        (or (icon-canvas icon)
            (let ((canvas (decode-icon (icon-path icon))))
              ;; A retained old handle (including a draw on another thread)
              ;; keeps its canvas alive across re-registration.
              (sb-ext:finalize icon (lambda () (destroy-rgba-canvas canvas)))
              (setf (icon-canvas icon) (sb-thread:barrier (:write) canvas)))))))

;;; Extended built-in application, Workbench & stock menu icons (lazy-resolved
;;; outside *ICONS* so LIST-ICONS preserves the exact 10-icon core registry).
(defparameter *app-icon-files*
  '((:listener              . "assets/icons/apps/listener.png")
    (:relay                 . "assets/icons/apps/relay.png")
    (:relay-photo           . "assets/icons/apps/relay-photo.png")
    (:relay-chat            . "assets/icons/apps/relay-chat.png")
    (:relay-link            . "assets/icons/apps/relay-link.png")
    (:relay-clip            . "assets/icons/apps/relay-clip.png")
    (:presentation-listener . "assets/icons/apps/listener.png")
    (:inspector             . "assets/icons/apps/inspector.png")
    (:object-inspector      . "assets/icons/apps/inspector.png")
    (:docs-examiner         . "assets/icons/apps/docs-examiner.png")
    (:document-examiner     . "assets/icons/apps/docs-examiner.png")
    (:lisp-editor           . "assets/icons/apps/lisp-editor.png")
    (:bar-customizer        . "assets/icons/apps/bar-customizer.png")
    (:meta-run              . "assets/icons/apps/meta-run.png")
    (:command-palette       . "assets/icons/apps/meta-run.png")
    (:run-launcher          . "assets/icons/apps/meta-run.png")
    (:process-inspector     . "assets/icons/apps/process-inspector.png")
    (:activity-monitor      . "assets/icons/apps/process-inspector.png")
    (:ai-quota              . "assets/icons/apps/ai-quota.png")
    (:nyxt-bridge           . "assets/icons/apps/nyxt-bridge.png")
    (:firefox-bridge        . "assets/icons/apps/nyxt-bridge.png")
    (:browser-desk          . "assets/icons/apps/nyxt-bridge.png")
    (:gbc-studio            . "assets/icons/apps/gbc-studio.png")
    (:image-viewer          . "assets/icons/apps/image-viewer.png")
    (:screenshot-studio     . "assets/icons/apps/screenshot-studio.png")
    (:chroma-visual         . "assets/icons/apps/chroma-visual.png")
    (:chroma-visual-studio  . "assets/icons/apps/chroma-visual.png")
    (:solitaire             . "assets/icons/apps/solitaire.png")
    (:mahjong               . "assets/icons/apps/mahjong.png")
    (:garden                . "assets/icons/apps/garden.png")
    (:calendar              . "assets/icons/apps/calendar.png")
    (:hardware-rack         . "assets/icons/apps/hardware-rack.png")
    (:lispcalc              . "assets/icons/apps/lispcalc.png")
    (:lispamp               . "assets/icons/apps/lispamp.png")
    (:diffusion-studio      . "assets/icons/apps/diffusion-studio.png")
    (:darkroom              . "assets/icons/apps/diffusion-studio.png")
    (:agent-bus             . "assets/icons/apps/agent-bus.png")
    (:irc                   . "assets/icons/apps/llm-chat.png")
    (:llm-chat              . "assets/icons/apps/llm-chat.png")
    (:llm-studio            . "assets/icons/apps/llm-chat.png")
    (:model-lab             . "assets/icons/apps/llm-chat.png")
    (:layout                . "assets/icons/apps/layout.png")
    (:workspaces            . "assets/icons/apps/workspaces.png")
    (:theme                 . "assets/icons/apps/theme.png")
    (:reload                . "assets/icons/apps/reload.png")
    (:quit                  . "assets/icons/apps/quit.png")
    (:epoch                 . "assets/icons/apps/epoch.png")
    (:service-manager       . "assets/icons/apps/service-manager.png")
    (:services              . "assets/icons/apps/service-manager.png")
    (:passwords             . "assets/icons/apps/passwords.png")
    (:switchyard-desk       . "assets/icons/fleet.png")
    (:file-browser          . "assets/icons/files.png")
    (:display-arranger      . "assets/icons/displays.png")
    (:terminal              . "assets/icons/workbench/terminal.png")
    (:lisp-shell            . "assets/icons/workbench/lisp-shell.png")
    (:repl                  . "assets/icons/workbench/repl.png")
    (:docs                  . "assets/icons/workbench/docs.png")
    (:logs                  . "assets/icons/workbench/logs.png")
    (:pin                   . "assets/icons/workbench/pin.png")))

(defvar *app-icons* (make-hash-table :test #'equal :synchronized t))

(defun %resolve-app-icon (id)
  "Lazily resolve ID from *APP-ICON-FILES* into *APP-ICONS* without altering *ICONS*."
  (or (gethash id *app-icons*)
      (let ((rel (cdr (assoc id *app-icon-files* :test #'equal))))
        (when rel
          (let ((file (merge-pathnames (asdf:system-relative-pathname :generix rel))))
            (sb-thread:with-mutex (*decode-lock*)
              (or (gethash id *app-icons*)
                  (setf (gethash id *app-icons*) (%make-icon id file)))))))))

(defun %lookup-icon (id)
  (or (gethash id *icons*)
      (%resolve-app-icon id)))

(defun find-icon (id)
  (let ((icon (%lookup-icon id)))
    (when icon (realize-icon icon) icon)))

(defun icon-width (icon) (canvas-width (realize-icon icon)))
(defun icon-height (icon) (canvas-height (realize-icon icon)))

(defvar *gpu-ui-icon-hook* nil)

(defun canvas-draw-icon (canvas icon-or-id x y &key size (alpha 255))
  "Source-over a cached icon at native dimensions, or into a SIZE-pixel square."
  (declare (type fixnum x y) (type (or null fixnum) size)
           (type (unsigned-byte 8) alpha) (optimize (speed 3) (safety 1)))
  (let ((icon (if (icon-p icon-or-id) icon-or-id (%lookup-icon icon-or-id))))
    (when icon
      (let* ((source (realize-icon icon))
             (sw (canvas-width source))
             (sh (canvas-height source))
             (lw (or size sw))
             (lh (or size sh))
             (sfp (canvas-scale-fp canvas))
             (hi-p (> sfp +canvas-scale-fp-one+))
             (dx (if hi-p (canvas-scale-px x sfp) x))
             (dy (if hi-p (canvas-scale-px y sfp) y))
             (w (if hi-p (max 1 (the fixnum (- (canvas-scale-px (the fixnum (+ x lw)) sfp) dx))) lw))
             (h (if hi-p (max 1 (the fixnum (- (canvas-scale-px (the fixnum (+ y lh)) sfp) dy))) lh))
             (dst (canvas-sap canvas))
             (stride (canvas-pixel-width canvas)))
        (declare (type fixnum sw sh lw lh dx dy w h stride)
                 (type (unsigned-byte 32) sfp))
        (when (and (plusp lw) (plusp lh) (plusp w) (plusp h) (plusp alpha))
          (multiple-value-bind (left top right bottom)
              (if hi-p
                  (generix.canvas::%physical-clip-bounds canvas)
                  (generix.canvas::%clip-bounds canvas))
            (declare (type fixnum left top right bottom))
            (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
              (when (and dl *gpu-ui-icon-hook*
                         (funcall (the function *gpu-ui-icon-hook*)
                                  dl source dx dy w h left top right bottom alpha))
                (return-from canvas-draw-icon t)))
            (let ((y0 (max top dy))
                  (y1 (min bottom (the fixnum (+ dy h))))
                  (x0 (max left dx))
                  (x1 (min right (the fixnum (+ dx w)))))
              (declare (type fixnum y0 y1 x0 x1))
              (when (and (< y0 y1) (< x0 x1))
                (cond
                  ;; Native 1:1 blit directly from source SAP (no divisions, no scaled copy).
                  ((and (= w sw) (= h sh))
                   (let ((src (canvas-sap source)))
                     (loop for py fixnum from y0 below y1
                           for src-row fixnum = (the fixnum (* (- py dy) sw))
                           for dst-row fixnum = (the fixnum (* py stride)) do
                             (loop for px fixnum from x0 below x1
                                   for color of-type (unsigned-byte 32) =
                                     (sb-sys:sap-ref-32 src (the fixnum (ash (+ src-row (- px dx)) 2)))
                                   unless (zerop (ldb (byte 8 24) color)) do
                                     (let ((dest (the fixnum (ash (+ dst-row px) 2))))
                                       (setf (sb-sys:sap-ref-32 dst dest)
                                             (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst dest) alpha)))))))
                  ;; Cached pre-scaled blit for repeated scaled icon sizes.
                  ((and (<= w 512) (<= h 512))
                   (let ((pixels (%get-scaled-icon-pixels icon source w h)))
                     (declare (type (simple-array (unsigned-byte 32) (*)) pixels))
                     (loop for py fixnum from y0 below y1
                           for src-row fixnum = (the fixnum (* (- py dy) w))
                           for dst-row fixnum = (the fixnum (* py stride)) do
                             (loop for px fixnum from x0 below x1
                                   for color of-type (unsigned-byte 32) = (aref pixels (+ src-row (- px dx)))
                                   unless (zerop (ldb (byte 8 24) color)) do
                                     (let ((dest (the fixnum (ash (+ dst-row px) 2))))
                                       (setf (sb-sys:sap-ref-32 dst dest)
                                             (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst dest) alpha)))))))
                  ;; Oversized (> 512px) fallback without polluting the LRU cache.
                  (t
                   (let ((src (canvas-sap source)))
                     (loop for py fixnum from y0 below y1
                           for sy fixnum = (floor (the fixnum (* (- py dy) sh)) h)
                           for src-row fixnum = (the fixnum (* sy sw))
                           for dst-row fixnum = (the fixnum (* py stride)) do
                             (loop for px fixnum from x0 below x1
                                   for sx fixnum = (floor (the fixnum (* (- px dx) sw)) w)
                                   for color of-type (unsigned-byte 32) =
                                     (sb-sys:sap-ref-32 src (the fixnum (ash (+ src-row sx) 2)))
                                   unless (zerop (ldb (byte 8 24) color)) do
                                     (let ((dest (the fixnum (ash (+ dst-row px) 2))))
                                       (setf (sb-sys:sap-ref-32 dst dest)
                                             (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst dest) alpha)))))))))))))
      ;; Keep ownership through the last SAP access even if another thread
      ;; has just replaced the registry entry.
      icon)))

(defparameter *default-ids* '(:lambda :sun :workbench :files :side2 :fleet :displays :notes :settings :lock))
(dolist (id *default-ids*)
  (unless (gethash id *icons*)
    (register-icon-file id (asdf:system-relative-pathname
                            :generix (format nil "assets/icons/~(~A~).png" id)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(reload-icons)))

(defun reload-icons ()
  "Clear cached icon bitmaps and re-register default/app icons from disk (used by reload-generix)."
  (sb-thread:with-mutex (*decode-lock*)
    (clrhash *icons*)
    (clrhash *app-icons*)
    (sb-thread:with-mutex (*scaled-cache-lock*)
      (clrhash *scaled-icon-table*)
      (setf *scaled-icon-entries* nil
            *scaled-icon-count* 0)))
  (dolist (id *default-ids* t)
    (register-icon-file id (asdf:system-relative-pathname
                            :generix (format nil "assets/icons/~(~A~).png" id)))))

(defun ensure-default-icons-loaded ()
  "Warm all ten built-in icon canvases before the first frame."
  (dolist (id *default-ids* t) (find-icon id)))
