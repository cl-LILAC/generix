(in-package #:lisp-de.canvas)

;;; ---------------------------------------------------------------------------
;;; Optional FreeType2 Anti-Aliased Font Helper (build/liblispde_font.so)
;;; Renders directly into premultiplied BGRA8888 (zero-swizzle HAL fast path!)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("lispde_font_open" %ft-open)
    sb-sys:system-area-pointer
  (path sb-alien:c-string)
  (px-size sb-alien:int))

(sb-alien:define-alien-routine ("lispde_font_close" %ft-close)
    sb-alien:void
  (font sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("lispde_font_measure_ascii" %ft-measure)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (text sb-alien:c-string))

(sb-alien:define-alien-routine ("lispde_font_draw_ascii_bgra" %ft-draw-bgra)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (bgra-buf sb-sys:system-area-pointer)
  (buf-w sb-alien:int)
  (buf-h sb-alien:int)
  (x sb-alien:int)
  (y sb-alien:int)
  (rgba-u32 (sb-alien:unsigned 32))
  (text sb-alien:c-string))

(defvar *font-lib-loaded* nil)
(defvar *font-regular* nil)
(defvar *font-large* nil)

(defparameter *candidate-mono-fonts*
  '("/usr/share/fonts/TTF/Hack-Regular.ttf"
    "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
    "/usr/share/fonts/TTF/MesloLGLNerdFontMono-Regular.ttf"
    "/usr/share/fonts/TTF/JetBrainsMono-Regular.ttf"))

(defun load-font-library (&optional (path "build/liblispde_font.so"))
  (handler-case
      (let ((truename (namestring (truename path))))
        (unless *font-lib-loaded*
          (sb-alien:load-shared-object truename :dont-save t)
          (setf *font-lib-loaded* t))
        t)
    (error () nil)))

(defun ensure-fonts-loaded (&optional (lib-path "build/liblispde_font.so"))
  (when (and (not *font-regular*) (load-font-library lib-path))
    (let ((ttf (find-if #'probe-file *candidate-mono-fonts*)))
      (when ttf
        (let ((f13 (%ft-open ttf 13))
              (f15 (%ft-open ttf 15)))
          (unless (sb-sys:sap= f13 (sb-sys:int-sap 0))
            (setf *font-regular* f13))
          (unless (sb-sys:sap= f15 (sb-sys:int-sap 0))
            (setf *font-large* f15))))))
  (not (null *font-regular*)))

;;; ---------------------------------------------------------------------------
;;; Off-Heap Premultiplied BGRA8888 Canvas (Zero GC heap, Zero C swizzle!)
;;; ---------------------------------------------------------------------------

(defstruct (rgba-canvas (:constructor %make-rgba-canvas)
                        (:conc-name canvas-))
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (alien nil)
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer))

(defun make-rgba-canvas (width height)
  (let* ((nbytes (* width height 4))
         (alien (sb-alien:make-alien (sb-alien:unsigned 8) nbytes)))
    (%make-rgba-canvas :width width
                       :height height
                       :alien alien
                       :sap (sb-alien:alien-sap alien))))

(defun destroy-rgba-canvas (canvas)
  (when (canvas-alien canvas)
    (sb-alien:free-alien (canvas-alien canvas))
    (setf (canvas-alien canvas) nil)))

(declaim (inline %rgba->premul-argb32))
(defun %rgba->premul-argb32 (rgba)
  (declare (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 0)))
  (let* ((r (ldb (byte 8 24) rgba))
         (g (ldb (byte 8 16) rgba))
         (b (ldb (byte 8 8) rgba))
         (a (ldb (byte 8 0) rgba))
         (pr (truncate (+ (* r a) 127) 255))
         (pg (truncate (+ (* g a) 127) 255))
         (pb (truncate (+ (* b a) 127) 255)))
    (logior (ash a 24) (ash pr 16) (ash pg 8) pb)))

(defun canvas-fill-rect (canvas x y w h rgba)
  "Fill rect using 32-bit packed premultiplied ARGB8888 (little-endian BGRA) stores."
  (declare (type rgba-canvas canvas)
           (type fixnum x y w h)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let* ((cw (the fixnum (canvas-width canvas)))
         (ch (the fixnum (canvas-height canvas)))
         (sap (canvas-sap canvas))
         (x0 (max 0 x))
         (y0 (max 0 y))
         (x1 (min cw (+ x w)))
         (y1 (min ch (+ y h)))
         (px32 (%rgba->premul-argb32 rgba)))
    (declare (type fixnum cw ch x0 y0 x1 y1)
             (type (unsigned-byte 32) px32))
    (loop for py fixnum from y0 below y1 do
      (let ((row-off (the fixnum (* (the fixnum (* py cw)) 4))))
        (declare (type fixnum row-off))
        (loop for px fixnum from x0 below x1 do
          (setf (sb-sys:sap-ref-32 sap (the fixnum (+ row-off (the fixnum (* px 4)))))
                px32))))))

(defun canvas-clear (canvas rgba)
  (canvas-fill-rect canvas 0 0 (canvas-width canvas) (canvas-height canvas) rgba))

(defun canvas-stroke-rect (canvas x y w h thickness rgba)
  (canvas-fill-rect canvas x y w thickness rgba)
  (canvas-fill-rect canvas x (+ y (- h thickness)) w thickness rgba)
  (canvas-fill-rect canvas x y thickness h rgba)
  (canvas-fill-rect canvas (+ x (- w thickness)) y thickness h rgba))

;;; ---------------------------------------------------------------------------
;;; Built-In 8x8 Fallback Bitmap Font (Used if FreeType2 is unavailable)
;;; ---------------------------------------------------------------------------

(defparameter *font-8x8*
  (let ((tbl (make-hash-table :test #'eql)))
    (dolist (entry
             '((#\Space #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
               (#\!     #x18 #x18 #x18 #x18 #x18 #x00 #x18 #x00)
               (#\"     #x66 #x66 #x24 #x00 #x00 #x00 #x00 #x00)
               (#\#     #x36 #x7F #x36 #x36 #x7F #x36 #x00 #x00)
               (#\$     #x18 #x3E #x60 #x3C #x06 #x7C #x18 #x00)
               (#\%     #x62 #x64 #x08 #x10 #x26 #x46 #x00 #x00)
               (#\&     #x38 #x44 #x38 #x72 #x4C #x4C #x3A #x00)
               (#\'     #x18 #x18 #x30 #x00 #x00 #x00 #x00 #x00)
               (#\(     #x0C #x18 #x30 #x30 #x30 #x18 #x0C #x00)
               (#\)     #x30 #x18 #x0C #x0C #x0C #x18 #x30 #x00)
               (#\*     #x00 #x66 #x3C #xFF #x3C #x66 #x00 #x00)
               (#\+     #x00 #x18 #x18 #x7E #x18 #x18 #x00 #x00)
               (#\,     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x30)
               (#\-     #x00 #x00 #x00 #x7E #x00 #x00 #x00 #x00)
               (#\.     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x00)
               (#\/     #x02 #x04 #x08 #x10 #x20 #x40 #x00 #x00)
               (#\0     #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00)
               (#\1     #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00)
               (#\2     #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00)
               (#\3     #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00)
               (#\4     #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00)
               (#\5     #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00)
               (#\6     #x1C #x30 #x60 #x7C #x66 #x66 #x3C #x00)
               (#\7     #x7E #x66 #x0C #x18 #x18 #x18 #x18 #x00)
               (#\8     #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00)
               (#\9     #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00)
               (#\:     #x00 #x18 #x18 #x00 #x18 #x18 #x00 #x00)
               (#\;     #x00 #x18 #x18 #x00 #x18 #x18 #x30 #x00)
               (#\<     #x0C #x18 #x30 #x60 #x30 #x18 #x0C #x00)
               (#\=     #x00 #x00 #x7E #x00 #x7E #x00 #x00 #x00)
               (#\>     #x30 #x18 #x0C #x06 #x0C #x18 #x30 #x00)
               (#\?     #x3C #x66 #x06 #x1C #x18 #x00 #x18 #x00)
               (#\@     #x3C #x66 #x6E #x6A #x6E #x60 #x3C #x00)
               (#\A     #x18 #x3C #x66 #x66 #x7E #x66 #x66 #x00)
               (#\B     #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00)
               (#\C     #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00)
               (#\D     #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00)
               (#\E     #x7E #x60 #x60 #x7C #x60 #x60 #x7E #x00)
               (#\F     #x7E #x60 #x60 #x7C #x60 #x60 #x60 #x00)
               (#\G     #x3C #x66 #x60 #x6E #x66 #x66 #x3E #x00)
               (#\H     #x66 #x66 #x66 #x7E #x66 #x66 #x66 #x00)
               (#\I     #x3C #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\J     #x1E #x0C #x0C #x0C #x6C #x6C #x38 #x00)
               (#\K     #x66 #x6C #x78 #x70 #x78 #x6C #x66 #x00)
               (#\L     #x60 #x60 #x60 #x60 #x60 #x60 #x7E #x00)
               (#\M     #x63 #x77 #x7F #x6B #x63 #x63 #x63 #x00)
               (#\N     #x66 #x76 #x7E #x7E #x6E #x66 #x66 #x00)
               (#\O     #x3C #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\P     #x7C #x66 #x66 #x7C #x60 #x60 #x60 #x00)
               (#\Q     #x3C #x66 #x66 #x66 #x6A #x6C #x36 #x00)
               (#\R     #x7C #x66 #x66 #x7C #x6C #x66 #x66 #x00)
               (#\S     #x3C #x66 #x60 #x3C #x06 #x66 #x3C #x00)
               (#\T     #x7E #x18 #x18 #x18 #x18 #x18 #x18 #x00)
               (#\U     #x66 #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\V     #x66 #x66 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\W     #x63 #x63 #x63 #x6B #x7F #x77 #x63 #x00)
               (#\X     #x66 #x66 #x3C #x18 #x3C #x66 #x66 #x00)
               (#\Y     #x66 #x66 #x66 #x3C #x18 #x18 #x18 #x00)
               (#\Z     #x7E #x06 #x0C #x18 #x30 #x60 #x7E #x00)
               (#\[     #x3C #x30 #x30 #x30 #x30 #x30 #x3C #x00)
               (#\\     #x40 #x20 #x10 #x08 #x04 #x02 #x00 #x00)
               (#\]     #x3C #x0C #x0C #x0C #x0C #x0C #x3C #x00)
               (#\^     #x18 #x3C #x66 #x00 #x00 #x00 #x00 #x00)
               (#\_     #x00 #x00 #x00 #x00 #x00 #x00 #x7E #x00)
               (#\{     #x0E #x18 #x18 #x70 #x18 #x18 #x0E #x00)
               (#\|     #x18 #x18 #x18 #x00 #x18 #x18 #x18 #x00)
               (#\}     #x70 #x18 #x18 #x0E #x18 #x18 #x70 #x00)
               (#\~     #x36 #x6C #x00 #x00 #x00 #x00 #x00 #x00)
               (#\a     #x00 #x00 #x3C #x06 #x3E #x66 #x3E #x00)
               (#\b     #x60 #x60 #x7C #x66 #x66 #x66 #x7C #x00)
               (#\c     #x00 #x00 #x3C #x66 #x60 #x66 #x3C #x00)
               (#\d     #x06 #x06 #x3E #x66 #x66 #x66 #x3E #x00)
               (#\e     #x00 #x00 #x3C #x66 #x7E #x60 #x3C #x00)
               (#\f     #x1C #x30 #x7C #x30 #x30 #x30 #x30 #x00)
               (#\g     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x3C)
               (#\h     #x60 #x60 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\i     #x18 #x00 #x38 #x18 #x18 #x18 #x3C #x00)
               (#\j     #x0C #x00 #x1C #x0C #x0C #x0C #x6C #x38)
               (#\k     #x60 #x60 #x66 #x6C #x78 #x6C #x66 #x00)
               (#\l     #x38 #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\m     #x00 #x00 #x66 #x7F #x7F #x6B #x63 #x00)
               (#\n     #x00 #x00 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\o     #x00 #x00 #x3C #x66 #x66 #x66 #x3C #x00)
               (#\p     #x00 #x00 #x7C #x66 #x66 #x7C #x60 #x60)
               (#\q     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x06)
               (#\r     #x00 #x00 #x6E #x70 #x60 #x60 #x60 #x00)
               (#\s     #x00 #x00 #x3E #x60 #x3C #x06 #x7C #x00)
               (#\t     #x30 #x30 #x7C #x30 #x30 #x30 #x1C #x00)
               (#\u     #x00 #x00 #x66 #x66 #x66 #x66 #x3E #x00)
               (#\v     #x00 #x00 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\w     #x00 #x00 #x63 #x6B #x7F #x3E #x36 #x00)
               (#\x     #x00 #x00 #x66 #x3C #x18 #x3C #x66 #x00)
               (#\y     #x00 #x00 #x66 #x66 #x66 #x3E #x06 #x3C)
               (#\z     #x00 #x00 #x7E #x0C #x18 #x30 #x7E #x00)))
      (setf (gethash (car entry) tbl)
            (make-array 8 :element-type '(unsigned-byte 8)
                          :initial-contents (cdr entry))))
    tbl))

(defun %draw-char-bitmap (canvas ch x y scale rgba)
  (let ((glyph (or (gethash ch *font-8x8*)
                   (gethash (char-upcase ch) *font-8x8*)
                   (gethash #\? *font-8x8*))))
    (dotimes (row 8)
      (let ((bits (aref glyph row)))
        (dotimes (col 8)
          (when (logbitp (- 7 col) bits)
            (canvas-fill-rect canvas
                              (+ x (* col scale))
                              (+ y (* row scale))
                              scale scale rgba)))))))

(defun measure-text (text &key (scale 1))
  (let ((font (if (>= scale 2) *font-large* *font-regular*)))
    (if font
        (%ft-measure font text)
        (* (length text) 8 scale))))

(defun truncate-text (s max-chars)
  (if (> (length s) max-chars)
      (concatenate 'string (subseq s 0 (max 0 (- max-chars 2))) "..")
      s))

(defun canvas-draw-text (canvas text x y rgba &key (scale 1))
  "Draw TEXT using crisp anti-aliased FreeType2 (BGRA fast path) or 8x8 bitmap fallback."
  (let ((font (if (>= scale 2) *font-large* *font-regular*)))
    (if font
        (%ft-draw-bgra font (canvas-sap canvas)
                       (canvas-width canvas) (canvas-height canvas)
                       x y rgba text)
        (let ((cx x)
              (step (* 8 scale)))
          (loop for ch across text do
            (%draw-char-bitmap canvas ch cx y scale rgba)
            (incf cx step))
          (- cx x)))))

;;; ---------------------------------------------------------------------------
;;; Core Presentation Hit-Box & Listener Entry Data Structures
;;; ---------------------------------------------------------------------------

(defstruct presentation-box
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (object nil)
  (ptype t :type symbol)
  (label "" :type simple-string)
  (action-fn nil))

(defstruct listener-entry
  (input "" :type simple-string)
  (output-label "" :type simple-string)
  (objects nil :type list)
  (error-p nil :type boolean))
