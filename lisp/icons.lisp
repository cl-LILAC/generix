;;;; PNG decoding is a cold path. Only the premultiplied canvas survives the
;;;; first lookup. Neither decoding nor drawing requires a window system.
(defpackage #:generix.icons
  (:use #:cl #:generix.canvas)
  (:export #:find-icon #:list-icons #:register-icon-file #:icon-width #:icon-height
           #:canvas-draw-icon #:ensure-default-icons-loaded))
(in-package #:generix.icons)

(defun png-error (message) (error "Invalid icon PNG: ~A" message))
(defun be32 (bytes pos)
  (logior (ash (aref bytes pos) 24) (ash (aref bytes (+ pos 1)) 16)
          (ash (aref bytes (+ pos 2)) 8) (aref bytes (+ pos 3))))

(defstruct bit-reader data (pos 2) end (bits 0) (count 0))
(defun take-bits (r n)
  ;; Deflate packs integers least-significant bit first. Never read ahead
  ;; farther than the current byte, so a stored block can align by discarding it.
  (loop while (< (bit-reader-count r) n) do
    (when (>= (bit-reader-pos r) (bit-reader-end r)) (png-error "truncated DEFLATE block"))
    (incf (bit-reader-bits r) (ash (aref (bit-reader-data r) (bit-reader-pos r)) (bit-reader-count r)))
    (incf (bit-reader-count r) 8)
    (incf (bit-reader-pos r)))
  (prog1 (ldb (byte n 0) (bit-reader-bits r))
    (setf (bit-reader-bits r) (ash (bit-reader-bits r) (- n)))
    (decf (bit-reader-count r) n)))

(defstruct huffman counts symbols)
(defun huffman (lengths)
  (let ((counts (make-array 16 :initial-element 0)) (remaining 1))
    (loop for n across lengths when (plusp n) do (incf (aref counts n)))
    (loop for n from 1 to 15 do
      (setf remaining (- (* 2 remaining) (aref counts n)))
      (when (minusp remaining) (png-error "oversubscribed Huffman tree")))
    (make-huffman :counts counts
                  :symbols (coerce (loop for n from 1 to 15 append
                                    (loop for size across lengths for i from 0 when (= n size) collect i))
                                   'vector))))

(defun read-symbol-code (r tree)
  ;; Canonical codes of a given length occupy one contiguous range. Unlike
  ;; extra bits, Huffman code bits arrive most-significant bit first.
  (loop with first = 0 with index = 0 with code = 0
        for length from 1 to 15 for count = (aref (huffman-counts tree) length) do
          (setf code (+ (* 2 code) (take-bits r 1)))
          (when (< code (+ first count))
            (return-from read-symbol-code (aref (huffman-symbols tree) (+ index (- code first)))))
          (incf index count)
          (setf first (* 2 (+ first count))))
  (png-error "invalid Huffman code"))

(defparameter *fixed-literals*
  (huffman (concatenate 'vector (make-list 144 :initial-element 8) (make-list 112 :initial-element 9)
                        (make-list 24 :initial-element 7) (make-list 8 :initial-element 8))))
(defparameter *fixed-distances* (huffman (make-array 32 :initial-element 5)))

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

(defun match-length (r code)
  (unless (<= 257 code 285) (png-error "reserved length"))
  (let ((bases #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59
                 67 83 99 115 131 163 195 227 258))
        (i (- code 257)))
    (+ (aref bases i) (take-bits r (if (= code 285) 0 (max 0 (1- (floor i 4))))))))

(defun match-distance (r tree)
  (let ((code (read-symbol-code r tree)))
    (when (> code 29) (png-error "reserved distance"))
    (if (< code 4) (1+ code)
        (let* ((extra (1- (floor code 2))) (base (1+ (ash (+ 2 (mod code 2)) extra))))
          (+ base (take-bits r extra))))))

(defun inflate-zlib (data size)
  (let* ((n (length data)) (out (make-array size :element-type '(unsigned-byte 8)))
         (used 0) (r (make-bit-reader :data data :end (- n 4))))
    (unless (and (>= n 6) (= 8 (logand 15 (aref data 0))) (<= (ash (aref data 0) -4) 7)
                 (zerop (mod (+ (ash (aref data 0) 8) (aref data 1)) 31))
                 (not (logbitp 5 (aref data 1))))
      (png-error "unsupported zlib header"))
    (labels ((emit (value)
               (when (>= used size) (png-error "scanline data exceeds IHDR size"))
               (setf (aref out used) value)
               (incf used))
             (compressed (literals distances)
               (loop for code = (read-symbol-code r literals) do
                 (cond ((< code 256) (emit code))
                       ((= code 256) (return))
                       (t (let* ((count (match-length r code))
                                 (distance (match-distance r distances)))
                            (when (> distance (min used (ash 256 (ash (aref data 0) -4))))
                              (png-error "distance outside history"))
                            ;; Forward copying intentionally permits overlapping matches.
                            (dotimes (j count) (emit (aref out (- used distance))))))))))
      (loop for final = (take-bits r 1) do
        (case (take-bits r 2)
          (0 (setf (bit-reader-count r) 0 (bit-reader-bits r) 0)
             (let ((len (take-bits r 16)))
               (unless (= (logxor len #xffff) (take-bits r 16)) (png-error "invalid stored length"))
               (dotimes (j len) (emit (take-bits r 8)))))
          (1 (compressed *fixed-literals* *fixed-distances*))
          (2 (multiple-value-call #'compressed (dynamic-trees r)))
          (3 (png-error "reserved block type")))
        until (= final 1)))
    (unless (and (= used size) (= (bit-reader-pos r) (- n 4))) (png-error "wrong stream length"))
    (loop with a = 1 with b = 0 for octet across out do
      (setf a (mod (+ a octet) 65521) b (mod (+ a b) 65521))
      finally (unless (= (be32 data (- n 4)) (+ (ash b 16) a)) (png-error "bad Adler-32")))
    out))

(defun paeth (a b c)
  (let* ((p (- (+ a b) c)) (da (abs (- p a))) (db (abs (- p b))) (dc (abs (- p c))))
    (cond ((and (<= da db) (<= da dc)) a) ((<= db dc) b) (t c))))

(defun unfilter (rows width height channels)
  (let ((stride (1+ (* width channels))))
    (dotimes (y height)
      (let* ((start (1+ (* y stride))) (filter (aref rows (1- start))))
        (unless (<= 0 filter 4) (png-error "unknown scanline filter"))
        (loop for i from start below (+ start (1- stride))
              for left-p = (>= i (+ start channels))
              for a = (if left-p (aref rows (- i channels)) 0)
              for b = (if (plusp y) (aref rows (- i stride)) 0)
              for c = (if (and left-p (plusp y)) (aref rows (- i stride channels)) 0)
              do (setf (aref rows i)
                       (logand 255 (+ (aref rows i)
                                      (case filter (0 0) (1 a) (2 b) (3 (floor (+ a b) 2)) (4 (paeth a b c)))))))))))

(defun crc32 (data start end)
  (let ((crc #xffffffff))
    (loop for i from start below end do
      (setf crc (logxor crc (aref data i)))
      (dotimes (bit 8)
        (setf crc (logxor (ash crc -1) (if (oddp crc) #xedb88320 0)))))
    (logxor crc #xffffffff)))

(defun decode-icon (path)
  (let* ((bytes (with-open-file (in path :element-type '(unsigned-byte 8))
                  (let ((size (file-length in)))
                    (when (> size (* 32 1024 1024)) (png-error "icon file exceeds 32 MiB"))
                    (let ((data (make-array size :element-type '(unsigned-byte 8))))
                      (unless (= size (read-sequence data in)) (png-error "short file"))
                      data))))
         (payload (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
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
           (loop for i from start below end do (vector-push-extend (aref bytes i) payload)))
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
    (let* ((stride (1+ (* width channels))) (rows (inflate-zlib payload (* height stride))))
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

(defun find-icon (id)
  (let ((icon (gethash id *icons*)))
    (when icon (realize-icon icon) icon)))

(defun icon-width (icon) (canvas-width (realize-icon icon)))
(defun icon-height (icon) (canvas-height (realize-icon icon)))

(defun canvas-draw-icon (canvas icon-or-id x y &key size (alpha 255))
  "Source-over a cached icon at native dimensions, or into a SIZE-pixel square."
  (declare (type fixnum x y) (type (or null fixnum) size)
           (type (unsigned-byte 8) alpha) (optimize (speed 3) (safety 1)))
  (let ((icon (if (icon-p icon-or-id) icon-or-id (gethash icon-or-id *icons*))))
    (when icon
      (let* ((source (realize-icon icon)) (sw (canvas-width source)) (sh (canvas-height source))
             (w (or size sw)) (h (or size sh)) (dst (canvas-sap canvas)) (src (canvas-sap source))
             (stride (canvas-width canvas)))
        (when (and (plusp w) (plusp h) (plusp alpha))
          (multiple-value-bind (left top right bottom) (generix.canvas::%clip-bounds canvas)
            (loop for py fixnum from (max top y) below (min bottom (+ y h))
                  for sy fixnum = (floor (* (- py y) sh) h) do
              (loop for px fixnum from (max left x) below (min right (+ x w))
                    for sx fixnum = (floor (* (- px x) sw) w)
                    for color = (sb-sys:sap-ref-32 src (* 4 (+ (* sy sw) sx)))
                    for dest fixnum = (* 4 (+ (* py stride) px))
                    unless (zerop (ldb (byte 8 24) color)) do
                      (setf (sb-sys:sap-ref-32 dst dest)
                            (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst dest) alpha)))))))
      ;; Keep ownership through the last SAP access even if another thread
      ;; has just replaced the registry entry.
      icon)))

(defparameter *default-ids* '(:lambda :sun :workbench :files :side2 :fleet :displays :notes :settings :lock))
(dolist (id *default-ids*)
  (unless (gethash id *icons*)
    (register-icon-file id (asdf:system-relative-pathname
                            :generix (format nil "assets/icons/~(~A~).png" id)))))

(defun ensure-default-icons-loaded ()
  "Warm all ten built-in icon canvases before the first frame."
  (dolist (id *default-ids* t) (find-icon id)))
