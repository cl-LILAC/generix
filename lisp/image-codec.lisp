;;;; Pure Common Lisp image container, PNG/BMP/PPM codecs, pixel sampling,
;;;; cropping, and non-destructive vector annotation baking.
;;;;
;;;; Explicit non-Lisp exception: JPEG/WebP files optionally shell out to an
;;;; installed system decoder (magick / ffmpeg / djpeg) to emit raw PPM/PNG
;;;; when present on PATH; PNG, BMP, and PPM/PGM are 100% pure Common Lisp.

(defpackage #:generix.image
  (:use #:cl)
  (:export
   #:generix-image
   #:make-generix-image
   #:image-width
   #:image-height
   #:image-rgba
   #:image-path
   #:image-format
   #:image-name
   #:image-pixel-rgba
   #:image-crop
   #:decode-png-octets
   #:decode-bmp-octets
   #:decode-ppm-octets
   #:load-image-file
   #:encode-rgba-png
   #:write-rgba-png
   #:image-annotation
   #:make-image-annotation
   #:image-annotation-kind
   #:image-annotation-x0
   #:image-annotation-y0
   #:image-annotation-x1
   #:image-annotation-y1
   #:image-annotation-rgba
   #:image-annotation-thickness
   #:bake-image-annotations
   #:*external-image-decoder-p*))

(in-package #:generix.image)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; ---------------------------------------------------------------------------
;;; Core Image & Annotation Structures
;;; ---------------------------------------------------------------------------

(defclass generix-image ()
  ((width :initarg :width :reader image-width)
   (height :initarg :height :reader image-height)
   (rgba :initarg :rgba :reader image-rgba)
   (path :initarg :path :initform nil :accessor image-path)
   (format :initarg :format :initform :rgba :accessor image-format)
   (name :initarg :name :initform "Untitled" :accessor image-name)))

(defun make-generix-image (width height rgba &key path (format :rgba) (name "Untitled"))
  (check-type width (integer 1 65535))
  (check-type height (integer 1 65535))
  (let ((buf (if (typep rgba 'octets) rgba (coerce rgba 'octets))))
    (unless (= (length buf) (* 4 width height))
      (error "Expected ~D RGBA octets for ~Dx~D image, got ~D"
             (* 4 width height) width height (length buf)))
    (make-instance 'generix-image
      :width width :height height :rgba buf :path path :format format :name name)))

(declaim (inline image-pixel-rgba))
(defun image-pixel-rgba (image x y)
  "Return (values r g b a) for pixel (X, Y) in IMAGE without consing."
  (declare (type fixnum x y))
  (let* ((w (the fixnum (image-width image)))
         (h (the fixnum (image-height image)))
         (buf (the octets (image-rgba image))))
    (if (and (<= 0 x) (< x w) (<= 0 y) (< y h))
        (let ((off (the fixnum (* 4 (the fixnum (+ x (the fixnum (* y w))))))))
          (values (aref buf off)
                  (aref buf (+ off 1))
                  (aref buf (+ off 2))
                  (aref buf (+ off 3))))
        (values 0 0 0 0))))

(defun image-crop (image x y w h &key name)
  "Return a new GENERIX-IMAGE cropped to rectangle (X, Y, W, H), clamped to bounds."
  (let* ((sw (image-width image))
         (sh (image-height image))
         (x0 (max 0 (min (1- sw) (round x))))
         (y0 (max 0 (min (1- sh) (round y))))
         (x1 (max (1+ x0) (min sw (+ x0 (max 1 (round w))))))
         (y1 (max (1+ y0) (min sh (+ y0 (max 1 (round h))))))
         (cw (- x1 x0))
         (ch (- y1 y0))
         (src (the octets (image-rgba image)))
         (dst (make-array (* 4 cw ch) :element-type '(unsigned-byte 8))))
    (dotimes (row ch)
      (let ((soff (* 4 (+ x0 (* (+ y0 row) sw))))
            (doff (* 4 (* row cw))))
        (replace dst src :start1 doff :start2 soff :end2 (+ soff (* 4 cw)))))
    (make-generix-image cw ch dst
                        :format (image-format image)
                        :name (or name (format nil "~A [~Dx~D]" (image-name image) cw ch)))))

;;; ---------------------------------------------------------------------------
;;; Non-Destructive Vector Annotations & Baking
;;; ---------------------------------------------------------------------------

(defstruct image-annotation
  (kind :box :type keyword)     ; :box | :highlight | :arrow
  (x0 0 :type fixnum)
  (y0 0 :type fixnum)
  (x1 0 :type fixnum)
  (y1 0 :type fixnum)
  (rgba #xFF3355FF :type (unsigned-byte 32))
  (thickness 2 :type fixnum))

(defun blend-pixel-rgba (buf w h x y r g b a)
  (when (and (<= 0 x) (< x w) (<= 0 y) (< y h) (plusp a))
    (let* ((off (* 4 (+ x (* y w))))
           (dr (aref buf off)) (dg (aref buf (+ off 1)))
           (db (aref buf (+ off 2))) (da (aref buf (+ off 3))))
      (if (= a 255)
          (setf (aref buf off) r (aref buf (+ off 1)) g (aref buf (+ off 2)) b (aref buf (+ off 3)) 255)
          (let ((inv (- 255 a)))
            (setf (aref buf off) (ash (+ (* r a) (* dr inv) 127) -8)
                  (aref buf (+ off 1)) (ash (+ (* g a) (* dg inv) 127) -8)
                  (aref buf (+ off 2)) (ash (+ (* b a) (* db inv) 127) -8)
                  (aref buf (+ off 3)) (min 255 (+ a (ash (* da inv) -8)))))))))

(defun draw-line-rgba (buf w h x0 y0 x1 y1 r g b a thickness)
  (let* ((dx (abs (- x1 x0)))
         (dy (abs (- y1 y0)))
         (steps (max 1 dx dy))
         (rad (max 0 (floor thickness 2))))
    (loop for i from 0 to steps
          for px = (round (+ x0 (* (- x1 x0) (/ i steps))))
          for py = (round (+ y0 (* (- y1 y0) (/ i steps)))) do
            (loop for oy from (- rad) to rad do
              (loop for ox from (- rad) to rad do
                (blend-pixel-rgba buf w h (+ px ox) (+ py oy) r g b a))))))

(defun bake-image-annotations (image annotations)
  "Return a new GENERIX-IMAGE with ANNOTATIONS rasterized onto a copy of IMAGE."
  (if (null annotations)
      image
      (let* ((w (image-width image))
             (h (image-height image))
             (out (copy-seq (the octets (image-rgba image)))))
        (dolist (ann annotations)
          (let* ((col (image-annotation-rgba ann))
                 (r (ldb (byte 8 24) col))
                 (g (ldb (byte 8 16) col))
                 (b (ldb (byte 8 8) col))
                 (a (ldb (byte 8 0) col))
                 (x0 (min (image-annotation-x0 ann) (image-annotation-x1 ann)))
                 (y0 (min (image-annotation-y0 ann) (image-annotation-y1 ann)))
                 (x1 (max (image-annotation-x0 ann) (image-annotation-x1 ann)))
                 (y1 (max (image-annotation-y0 ann) (image-annotation-y1 ann)))
                 (th (max 1 (image-annotation-thickness ann))))
            (case (image-annotation-kind ann)
              (:highlight
               (loop for py from (max 0 y0) to (min (1- h) y1) do
                 (loop for px from (max 0 x0) to (min (1- w) x1) do
                   (blend-pixel-rgba out w h px py r g b (min a 110)))))
              (:box
               (dotimes (k th)
                 (loop for px from x0 to x1 do
                   (blend-pixel-rgba out w h px (+ y0 k) r g b a)
                   (blend-pixel-rgba out w h px (- y1 k) r g b a))
                 (loop for py from y0 to y1 do
                   (blend-pixel-rgba out w h (+ x0 k) py r g b a)
                   (blend-pixel-rgba out w h (- x1 k) py r g b a))))
              (:arrow
               (let ((ax0 (image-annotation-x0 ann)) (ay0 (image-annotation-y0 ann))
                     (ax1 (image-annotation-x1 ann)) (ay1 (image-annotation-y1 ann)))
                 (draw-line-rgba out w h ax0 ay0 ax1 ay1 r g b a th)
                 ;; Arrowhead wings
                 (let* ((vx (- ax0 ax1)) (vy (- ay0 ay1))
                        (len (max 1d0 (sqrt (+ (* vx vx) (* vy vy)))))
                        (ux (/ vx len)) (uy (/ vy len))
                        (wing (max 8d0 (* 4d0 th))))
                   (draw-line-rgba out w h ax1 ay1
                                   (round (+ ax1 (* wing (- (* ux 0.85d0) (* uy 0.52d0)))))
                                   (round (+ ay1 (* wing (+ (* uy 0.85d0) (* ux 0.52d0)))))
                                   r g b a th)
                   (draw-line-rgba out w h ax1 ay1
                                   (round (+ ax1 (* wing (+ (* ux 0.85d0) (* uy 0.52d0)))))
                                   (round (+ ay1 (* wing (- (* uy 0.85d0) (* ux 0.52d0)))))
                                   r g b a th)))))))
        (make-generix-image w h out
                            :path (image-path image)
                            :format (image-format image)
                            :name (image-name image)))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp PNG Decoder (Color Types 0, 2, 3 Indexed, 4, 6; 8-bit)
;;; ---------------------------------------------------------------------------

(defun img-error (fmt &rest args)
  (error "Image decode error: ~?" fmt args))

(defun u16le (b pos) (logior (aref b pos) (ash (aref b (1+ pos)) 8)))
(defun u32le (b pos)
  (logior (aref b pos) (ash (aref b (+ pos 1)) 8)
          (ash (aref b (+ pos 2)) 16) (ash (aref b (+ pos 3)) 24)))
(defun s32le (b pos)
  (let ((u (u32le b pos))) (if (logbitp 31 u) (- u #x100000000) u)))
(defun u32be (b pos)
  (logior (ash (aref b pos) 24) (ash (aref b (+ pos 1)) 16)
          (ash (aref b (+ pos 2)) 8) (aref b (+ pos 3))))

(defvar *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun crc32-range (data start end)
  (declare (type octets data) (type fixnum start end) (optimize (speed 2) (safety 1)))
  (let ((table *crc-table*) (crc #xFFFFFFFF))
    (declare (type (simple-array (unsigned-byte 32) (256)) table) (type (unsigned-byte 32) crc))
    (loop for i fixnum from start below end do
      (setf crc (logxor (aref table (logand #xFF (logxor crc (aref data i)))) (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

(defun adler32 (octets)
  (declare (type octets octets) (optimize (speed 3) (safety 1)))
  (let ((a 1) (b 0) (n (length octets)))
    (declare (type (unsigned-byte 32) a b) (type fixnum n))
    (dotimes (i n)
      (incf a (aref octets i))
      (when (>= a 65521) (decf a 65521))
      (incf b a)
      (when (>= b 65521) (decf b 65521)))
    (logior (ash b 16) a)))

(defvar *empty-png-octets* (make-array 0 :element-type '(unsigned-byte 8)))

(defun decode-png-octets (bytes &key path name)
  "Decode an 8-bit non-interlaced PNG (Gray, RGB, Indexed PLTE, Gray+Alpha, RGBA)."
  (let* ((data (if (typep bytes 'octets) bytes (coerce bytes 'octets)))
         (len (length data))
         (idat-chunks nil) (idat-total 0)
         (width nil) (height nil) (color-type nil) (palette nil) (trns nil) (ended nil))
    (unless (and (>= len 8) (null (mismatch data #(137 80 78 71 13 10 26 10) :end1 8)))
      (img-error "bad PNG signature"))
    (loop with pos = 8 while (< pos len) do
      (when (> (+ pos 12) len) (img-error "truncated PNG chunk"))
      (let* ((size (u32be data pos)) (start (+ pos 8)) (end (+ start size))
             (kind (u32be data (+ pos 4))))
        (when (> (+ end 4) len) (img-error "invalid PNG chunk length"))
        (unless (= (crc32-range data (+ pos 4) end) (u32be data end))
          (img-error "bad PNG chunk CRC"))
        (unless (or width (= kind #x49484452)) (img-error "missing IHDR"))
        (case kind
          (#x49484452 ; IHDR
           (unless (and (null width) (= size 13)) (img-error "invalid IHDR"))
           (setf width (u32be data start)
                 height (u32be data (+ start 4))
                 color-type (aref data (+ start 9)))
           (unless (and (plusp width) (plusp height) (<= (* width height) (* 8192 8192))
                        (= 8 (aref data (+ start 8)))
                        (member color-type '(0 2 3 4 6))
                        (zerop (logior (aref data (+ start 10))
                                       (aref data (+ start 11))
                                       (aref data (+ start 12)))))
             (img-error "unsupported PNG format (depth ~D color ~D interlace ~D)"
                        (aref data (+ start 8)) color-type (aref data (+ start 12)))))
          (#x504C5445 ; PLTE
           (when (plusp (mod size 3)) (img-error "invalid PLTE length"))
           (setf palette (subseq data start end)))
          (#x74524E53 ; tRNS
           (setf trns (subseq data start end)))
          (#x49444154 ; IDAT
           (push (cons start end) idat-chunks)
           (incf idat-total size))
          (#x49454E44 ; IEND
           (setf ended t) (return))
          (otherwise
           (unless (logbitp 29 kind) (img-error "unknown critical PNG chunk 0x~8,'0X" kind))))
        (setf pos (+ end 4))))
    (unless ended (img-error "missing IEND"))
    (let* ((channels (ecase color-type (0 1) (2 3) (3 1) (4 2) (6 4)))
           (stride (1+ (* width channels)))
           (rows (cond
                   ((null idat-chunks)
                    (generix.icons::inflate-zlib *empty-png-octets* (* height stride)))
                   ((null (cdr idat-chunks))
                    (generix.icons::inflate-zlib data (* height stride)
                                                 :start (caar idat-chunks) :end (cdar idat-chunks)))
                   (t
                    (let ((zdata (make-array idat-total :element-type '(unsigned-byte 8)))
                          (off 0))
                      (dolist (slice (nreverse idat-chunks))
                        (let ((s (car slice)) (e (cdr slice)))
                          (replace zdata data :start1 off :start2 s :end2 e)
                          (incf off (- e s))))
                      (generix.icons::inflate-zlib zdata (* height stride))))))
           (rgba (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
      (generix.icons::unfilter rows width height channels)
      (when (and (= color-type 3) (or (null palette) (zerop (floor (length palette) 3))))
        (img-error "indexed PNG missing PLTE"))
      (locally (declare (type octets rows rgba) (type fixnum width height stride)
                        (optimize (speed 3) (safety 1)))
        (ecase color-type
          (6
           (let ((row-bytes (the fixnum (* 4 width))))
             (dotimes (y height)
               (let ((row-base (the fixnum (1+ (the fixnum (* y stride)))))
                     (dst-row (the fixnum (* y row-bytes))))
                 (replace rgba rows :start1 dst-row :start2 row-base :end2 (+ row-base row-bytes))))))
          (2
           (let* ((has-trns (and trns (= (length (the octets trns)) 6)))
                  (tr (if has-trns (aref (the octets trns) 1) -1))
                  (tg (if has-trns (aref (the octets trns) 3) -1))
                  (tb (if has-trns (aref (the octets trns) 5) -1)))
             (declare (type fixnum tr tg tb))
             (dotimes (y height)
               (let ((si (the fixnum (1+ (the fixnum (* y stride)))))
                     (di (the fixnum (* 4 (the fixnum (* y width))))))
                 (declare (type fixnum si di))
                 (dotimes (x width)
                   (let ((r (aref rows si))
                         (g (aref rows (+ si 1)))
                         (b (aref rows (+ si 2))))
                     (setf (aref rgba di) r
                           (aref rgba (+ di 1)) g
                           (aref rgba (+ di 2)) b
                           (aref rgba (+ di 3)) (if (and has-trns (= r tr) (= g tg) (= b tb)) 0 255)))
                   (incf si 3)
                   (incf di 4))))))
          (0
           (let ((trns-gray (if (and trns (= (length (the octets trns)) 2))
                                (aref (the octets trns) 1)
                                -1)))
             (declare (type fixnum trns-gray))
             (dotimes (y height)
               (let ((si (the fixnum (1+ (the fixnum (* y stride)))))
                     (di (the fixnum (* 4 (the fixnum (* y width))))))
                 (declare (type fixnum si di))
                 (dotimes (x width)
                   (let ((g (aref rows si)))
                     (setf (aref rgba di) g
                           (aref rgba (+ di 1)) g
                           (aref rgba (+ di 2)) g
                           (aref rgba (+ di 3)) (if (= g trns-gray) 0 255)))
                   (incf si 1)
                   (incf di 4))))))
          (4
           (dotimes (y height)
             (let ((si (the fixnum (1+ (the fixnum (* y stride)))))
                   (di (the fixnum (* 4 (the fixnum (* y width))))))
               (declare (type fixnum si di))
               (dotimes (x width)
                 (let ((g (aref rows si))
                       (a (aref rows (+ si 1))))
                   (setf (aref rgba di) g
                         (aref rgba (+ di 1)) g
                         (aref rgba (+ di 2)) g
                         (aref rgba (+ di 3)) a))
                 (incf si 2)
                 (incf di 4)))))
          (3
           (let* ((pal (the octets palette))
                  (max-pal (the fixnum (1- (floor (length pal) 3))))
                  (trns-vec (if trns (the octets trns) *empty-png-octets*))
                  (trns-len (length trns-vec)))
             (declare (type octets pal trns-vec) (type fixnum max-pal trns-len))
             (dotimes (y height)
               (let ((si (the fixnum (1+ (the fixnum (* y stride)))))
                     (di (the fixnum (* 4 (the fixnum (* y width))))))
                 (declare (type fixnum si di))
                 (dotimes (x width)
                   (let* ((idx (aref rows si))
                          (clamped (min idx max-pal))
                          (poff (the fixnum (* 3 clamped))))
                     (setf (aref rgba di) (aref pal poff)
                           (aref rgba (+ di 1)) (aref pal (+ poff 1))
                           (aref rgba (+ di 2)) (aref pal (+ poff 2))
                           (aref rgba (+ di 3)) (if (< idx trns-len) (aref trns-vec idx) 255)))
                   (incf si 1)
                   (incf di 4))))))))
      (make-generix-image width height rgba
                          :path path :format :png
                          :name (or name (and path (file-namestring path)) "PNG Image")))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp BMP (24/32-bit uncompressed) & PPM/PGM (P6/P5) Decoders
;;; ---------------------------------------------------------------------------

(defun decode-bmp-octets (bytes &key path name)
  "Decode an uncompressed 24-bit or 32-bit Windows BMP."
  (let* ((data (if (typep bytes 'octets) bytes (coerce bytes 'octets)))
         (len (length data)))
    (unless (and (>= len 54) (= (aref data 0) 66) (= (aref data 1) 77))
      (img-error "bad BMP signature"))
    (let* ((pixel-off (u32le data 10))
           (width (s32le data 18))
           (raw-h (s32le data 22))
           (top-down (< raw-h 0))
           (height (abs raw-h))
           (bpp (u16le data 28))
           (comp (u32le data 30)))
      (unless (and (plusp width) (plusp height) (<= (* width height) (* 8192 8192))
                   (member bpp '(24 32)) (member comp '(0 3)))
        (img-error "unsupported BMP (~Dx~D bpp=~D comp=~D)" width height bpp comp))
      (let* ((bytes-per-px (floor bpp 8))
             (row-stride (* 4 (ceiling (* width bytes-per-px) 4)))
             (rgba (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
        (when (> (+ pixel-off (* height row-stride)) len)
          (img-error "truncated BMP pixel data"))
        (dotimes (y height)
          (let* ((src-row (if top-down y (- height 1 y)))
                 (src-base (+ pixel-off (* src-row row-stride)))
                 (dst-base (* 4 y width)))
            (dotimes (x width)
              (let ((si (+ src-base (* x bytes-per-px)))
                    (di (+ dst-base (* 4 x))))
                (setf (aref rgba di) (aref data (+ si 2))
                      (aref rgba (+ di 1)) (aref data (+ si 1))
                      (aref rgba (+ di 2)) (aref data si)
                      (aref rgba (+ di 3)) (if (= bytes-per-px 4) (aref data (+ si 3)) 255))))))
        (make-generix-image width height rgba
                            :path path :format :bmp
                            :name (or name (and path (file-namestring path)) "BMP Image"))))))

(defun decode-ppm-octets (bytes &key path name)
  "Decode binary PPM (P6 RGB) or PGM (P5 Grayscale)."
  (let* ((data (if (typep bytes 'octets) bytes (coerce bytes 'octets)))
         (len (length data))
         (pos 0))
    (labels ((ws-p (b) (member b '(9 10 13 32)))
             (next-token ()
               (loop while (< pos len) do
                 (let ((b (aref data pos)))
                   (cond ((ws-p b) (incf pos))
                         ((= b 35) ; '#' comment
                          (loop while (and (< pos len) (/= (aref data pos) 10)) do (incf pos)))
                         (t (return)))))
               (let ((start pos))
                 (loop while (and (< pos len) (not (ws-p (aref data pos)))) do (incf pos))
                 (when (= start pos) (img-error "truncated PNM header"))
                 (map 'string #'code-char (subseq data start pos)))))
      (let* ((magic (next-token))
             (w (parse-integer (next-token)))
             (h (parse-integer (next-token)))
             (maxval (parse-integer (next-token))))
        (unless (and (member magic '("P6" "P5") :test #'string=)
                     (plusp w) (plusp h) (= maxval 255))
          (img-error "unsupported PNM (~A ~Dx~D max ~D)" magic w h maxval))
        ;; Single whitespace separator after maxval
        (when (and (< pos len) (ws-p (aref data pos))) (incf pos))
        (let* ((ch (if (string= magic "P6") 3 1))
               (need (* w h ch))
               (rgba (if (> (+ pos need) len) (img-error "truncated PNM body")
                         (make-array (* 4 w h) :element-type '(unsigned-byte 8)))))
          (dotimes (i (* w h))
            (let ((di (* 4 i)))
              (if (= ch 3)
                  (let ((si (+ pos (* 3 i))))
                    (setf (aref rgba di) (aref data si)
                          (aref rgba (+ di 1)) (aref data (+ si 1))
                          (aref rgba (+ di 2)) (aref data (+ si 2))
                          (aref rgba (+ di 3)) 255))
                  (let ((g (aref data (+ pos i))))
                    (setf (aref rgba di) g (aref rgba (+ di 1)) g (aref rgba (+ di 2)) g
                          (aref rgba (+ di 3)) 255)))))
          (make-generix-image w h rgba
                              :path path :format :ppm
                              :name (or name (and path (file-namestring path)) "PPM Image")))))))

;;; ---------------------------------------------------------------------------
;;; Unified File Loader (Pure CL PNG/BMP/PPM + Explicit External JPEG/WebP)
;;; ---------------------------------------------------------------------------

(defvar *external-image-decoder-p* t
  "When true, non-native formats (JPEG/WebP/GIF) may decode via magick/ffmpeg/djpeg.")

(defun read-file-octets (path &optional (max-bytes (* 64 1024 1024)))
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((size (file-length in)))
      (when (> size max-bytes)
        (img-error "file ~A exceeds ~D bytes" path max-bytes))
      (let ((buf (make-array size :element-type '(unsigned-byte 8))))
        (unless (= size (read-sequence buf in))
          (img-error "short read on ~A" path))
        buf))))

(defun decode-via-external-helper (path)
  (let* ((native (sb-ext:native-namestring (truename path)))
         (cmd (cond ((generix.protocol:find-executable-in-path "magick")
                     (list "magick" native "png32:-"))
                    ((generix.protocol:find-executable-in-path "convert")
                     (list "convert" native "png32:-"))
                    ((generix.protocol:find-executable-in-path "ffmpeg")
                     (list "ffmpeg" "-v" "error" "-threads" "1" "-i" native "-frames:v" "1"
                           "-threads" "1" "-f" "image2pipe" "-vcodec" "png" "-"))
                    (t nil))))
    (unless cmd
      (img-error "unsupported format for ~A (install magick or ffmpeg for JPEG/WebP)" path))
    (multiple-value-bind (out err code truncated)
        (generix.async:run-bounded-command cmd :binary-output t :timeout 5 :output-limit (* 64 1024 1024))
      (unless (and (zerop code) (not truncated) (plusp (length out)))
        (img-error "external decode failed (~D): ~A" code err))
      (let ((img (decode-png-octets out :path path :name (file-namestring path))))
        ;; Extensionless cache files and unique download suffixes must not
        ;; intern arbitrary names into the keyword package.
        (setf (image-format img) (or (find (pathname-type path) '(:jpg :jpeg :webp :gif)
                                          :test #'string-equal)
                                    :img))
        img))))

(defun load-image-file (path)
  "Load PATH into a GENERIX-IMAGE. PNG, BMP, and PPM/PGM decode in pure Common Lisp."
  (let* ((p (if (pathnamep path) path (sb-ext:parse-native-namestring path)))
         (bytes (read-file-octets p))
         (n (length bytes)))
    (cond
      ((and (>= n 8) (null (mismatch bytes #(137 80 78 71 13 10 26 10) :end1 8)))
       (decode-png-octets bytes :path p))
      ((and (>= n 2) (= (aref bytes 0) 66) (= (aref bytes 1) 77))
       (decode-bmp-octets bytes :path p))
      ((and (>= n 2) (= (aref bytes 0) 80) (member (aref bytes 1) '(53 54)))
       (decode-ppm-octets bytes :path p))
      (*external-image-decoder-p*
       (decode-via-external-helper p))
      (t (img-error "unsupported image format: ~A" p)))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp PNG Encoder (Up Filter + Fixed-Huffman LZ77 DEFLATE)
;;; ---------------------------------------------------------------------------

(defun reverse-bits (value width)
  (let ((result 0))
    (dotimes (i width result)
      (setf result (logior (ash result 1) (ldb (byte 1 i) value))))))

(defvar *literal-codes*
  (let ((codes (make-array 288 :element-type 'fixnum)))
    (dotimes (symbol 288 codes)
      (setf (aref codes symbol)
            (cond ((< symbol 144) (reverse-bits (+ #x30 symbol) 8))
                  ((< symbol 256) (reverse-bits (+ #x190 (- symbol 144)) 9))
                  ((< symbol 280) (reverse-bits (- symbol 256) 7))
                  (t (reverse-bits (+ #xC0 (- symbol 280)) 8)))))))

(defvar *distance-codes*
  (let ((codes (make-array 30 :element-type 'fixnum)))
    (dotimes (code 30 codes) (setf (aref codes code) (reverse-bits code 5)))))

(defvar *length-base*
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
          '(simple-array fixnum (*))))
(defvar *length-extra*
  (coerce '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0) '(simple-array fixnum (*))))
(defvar *distance-base*
  (coerce '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
            4097 6145 8193 12289 16385 24577)
          '(simple-array fixnum (*))))
(defvar *distance-extra*
  (coerce '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13)
          '(simple-array fixnum (*))))
(defvar *length-index*
  (let ((index (make-array 259 :element-type 'fixnum :initial-element 0)))
    (loop for length from 3 to 258
          do (setf (aref index length)
                   (position-if (lambda (base) (<= base length)) *length-base* :from-end t)))
    index))

(defvar *distance-index-small*
  (let ((index (make-array 257 :element-type 'fixnum :initial-element 0)))
    (loop for d from 1 to 256
          do (setf (aref index d)
                   (position-if (lambda (base) (<= base d)) *distance-base* :from-end t)))
    index))

(defun deflate-zlib (data)
  (declare (type octets data) (optimize (speed 3) (safety 1)))
  (let* ((n (length data))
         (out (make-array (+ 16 (ceiling (* 9 n) 8)) :element-type '(unsigned-byte 8)))
         (pos 0) (acc 0) (bits 0)
         (head (make-array 32768 :element-type 'fixnum :initial-element -1))
         (literal-codes *literal-codes*) (distance-codes *distance-codes*)
         (length-base *length-base*) (length-extra *length-extra*)
         (distance-base *distance-base*) (distance-extra *distance-extra*)
         (length-index *length-index*)
         (distance-index-small *distance-index-small*))
    (declare (type fixnum n pos acc bits)
             (type (simple-array fixnum (*)) head literal-codes distance-codes length-base length-extra
                   distance-base distance-extra length-index distance-index-small))
    (labels ((put (value width)
               (declare (type fixnum value width))
               (setf acc (logior acc (the fixnum (ash value bits))))
               (incf bits width)
               (loop while (>= bits 8)
                     do (setf (aref out pos) (logand acc #xFF))
                        (incf pos)
                        (setf acc (ash acc -8))
                        (decf bits 8)))
             (put-symbol (symbol)
               (declare (type fixnum symbol))
               (put (aref literal-codes symbol)
                    (cond ((< symbol 144) 8) ((< symbol 256) 9) ((< symbol 280) 7) (t 8))))
             (hash (i)
               (declare (type fixnum i))
               (logand #x7FFF (logxor (ash (aref data i) 10) (ash (aref data (+ i 1)) 5)
                                      (aref data (+ i 2))))))
      (declare (inline put put-symbol hash))
      (setf (aref out 0) #x78 (aref out 1) #x01 pos 2)
      (put 1 1)
      (put 1 2)
      (let ((i 0))
        (declare (type fixnum i))
        (loop while (< i n)
              do (let ((match 0) (distance 0))
                   (declare (type fixnum match distance))
                   (when (<= (+ i 3) n)
                     (let* ((h (hash i)) (candidate (aref head h)))
                       (declare (type fixnum h candidate))
                       (setf (aref head h) i)
                       (when (and (>= candidate 0) (<= (- i candidate) 32768))
                         (let ((limit (min 258 (- n i))) (length 0))
                           (declare (type fixnum limit length))
                           (loop while (and (< length limit)
                                            (= (aref data (+ candidate length)) (aref data (+ i length))))
                                 do (incf length))
                           (when (>= length 3)
                             (setf match length distance (- i candidate)))))))
                   (cond ((zerop match)
                          (put-symbol (aref data i))
                          (incf i))
                         (t
                          (let ((index (aref length-index match)))
                            (put-symbol (+ 257 index))
                            (put (- match (aref length-base index)) (aref length-extra index)))
                          (let ((code (if (<= distance 256)
                                          (aref distance-index-small distance)
                                          (loop for c of-type fixnum from 29 downto 16
                                                when (<= (aref distance-base c) distance) return c))))
                            (declare (type fixnum code))
                            (put (aref distance-codes code) 5)
                            (put (- distance (aref distance-base code)) (aref distance-extra code)))
                          (loop for j of-type fixnum from (+ i 1) below (min (+ i match) (- n 2))
                                do (setf (aref head (hash j)) j))
                          (incf i match))))))
      (put-symbol 256)
      (when (plusp bits) (put 0 (- 8 bits)))
      (let ((sum (adler32 data)))
        (setf (aref out pos)       (ldb (byte 8 24) sum)
              (aref out (+ pos 1)) (ldb (byte 8 16) sum)
              (aref out (+ pos 2)) (ldb (byte 8 8) sum)
              (aref out (+ pos 3)) (ldb (byte 8 0) sum))
        (incf pos 4))
      (subseq out 0 pos))))

(defun filtered-up-rows (rgba width height)
  (declare (type octets rgba) (type fixnum width height) (optimize (speed 3) (safety 1)))
  (let* ((stride (* 4 width))
         (rows (make-array (* height (+ 1 stride)) :element-type '(unsigned-byte 8))))
    (declare (type fixnum stride))
    (dotimes (y height rows)
      (let ((source (* y stride)) (target (* y (+ 1 stride))))
        (declare (type fixnum source target))
        (setf (aref rows target) 2)
        (if (zerop y)
            (replace rows rgba :start1 (+ target 1) :start2 0 :end2 stride)
            (dotimes (x stride)
              (setf (aref rows (+ target 1 x))
                    (logand #xFF (- (aref rgba (+ source x)) (aref rgba (+ source x (- stride))))))))))))

(defun encode-rgba-png (rgba-octets width height)
  "Encode WIDTH x HEIGHT straight RGBA8888 octets into a PNG byte vector."
  (check-type width (integer 1 65535))
  (check-type height (integer 1 65535))
  (let ((rgba (if (typep rgba-octets 'octets) rgba-octets (coerce rgba-octets 'octets))))
    (unless (= (length rgba) (* 4 width height))
      (error "A ~Dx~D RGBA image has ~D octets, not ~D" width height (* 4 width height) (length rgba)))
    (let* ((idat (deflate-zlib (filtered-up-rows rgba width height)))
           (idat-len (length idat))
           ;; Exact PNG size: 8 sig + 25 IHDR + (12 + idat-len) IDAT + 12 IEND = 57 + idat-len.
           (out (make-array (+ 57 idat-len) :element-type '(unsigned-byte 8)))
           (pos 0))
      (declare (type octets idat out) (type fixnum idat-len pos))
      (flet ((put-u32be (v)
               (declare (type (unsigned-byte 32) v))
               (setf (aref out pos)       (ldb (byte 8 24) v)
                     (aref out (+ pos 1)) (ldb (byte 8 16) v)
                     (aref out (+ pos 2)) (ldb (byte 8 8) v)
                     (aref out (+ pos 3)) (ldb (byte 8 0) v))
               (incf pos 4))
             (put-tag (tag)
               (declare (type simple-string tag))
               (dotimes (i 4)
                 (setf (aref out (+ pos i)) (char-code (char tag i))))
               (incf pos 4)))
        ;; PNG signature (8 bytes)
        (replace out #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) :start1 0)
        (setf pos 8)
        ;; IHDR chunk (25 bytes)
        (put-u32be 13)
        (let ((crc-start pos))
          (put-tag "IHDR")
          (put-u32be width)
          (put-u32be height)
          (setf (aref out pos)       8
                (aref out (+ pos 1)) 6
                (aref out (+ pos 2)) 0
                (aref out (+ pos 3)) 0
                (aref out (+ pos 4)) 0)
          (incf pos 5)
          (put-u32be (crc32-range out crc-start pos)))
        ;; IDAT chunk (12 + idat-len bytes)
        (put-u32be idat-len)
        (let ((crc-start pos))
          (put-tag "IDAT")
          (replace out idat :start1 pos)
          (incf pos idat-len)
          (put-u32be (crc32-range out crc-start pos)))
        ;; IEND chunk (12 bytes)
        (put-u32be 0)
        (let ((crc-start pos))
          (put-tag "IEND")
          (put-u32be (crc32-range out crc-start pos)))
        out))))

(defun write-rgba-png (path rgba-octets width height)
  "Write WIDTH x HEIGHT straight RGBA8888 octets to PATH as an 8-bit RGBA PNG."
  (let ((png (encode-rgba-png rgba-octets width height)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence png out))
    path))
