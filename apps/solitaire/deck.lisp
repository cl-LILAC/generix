(in-package #:generix.solitaire)

;; The FASL carries the approved artwork, including in a dumped desktop
;; without the source tree. Decode once, on the first actual game.
(defparameter *lilac-png*
  #.(with-open-file (stream (merge-pathnames "lilac.png" (or *compile-file-truename* *load-truename*))
                            :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
        (read-sequence bytes stream) bytes)))
(defparameter *deck-pixels* nil)

(defun deck-pixels ()
  (or *deck-pixels*
      (let* ((image (generix.image:decode-png-octets *lilac-png*))
             (src (generix.image:image-rgba image))
             (pixels (make-array (* 2160 2352) :element-type '(unsigned-byte 32))))
        (assert (and (= 2160 (generix.image:image-width image))
                     (= 2352 (generix.image:image-height image))))
        (locally (declare (type (simple-array (unsigned-byte 8) (*)) src))
          (loop for i below (length pixels) for j from 0 by 4 do
            (setf (aref pixels i)
                  (generix.canvas::%rgba->premul-argb32
                   (logior (ash (aref src j) 24) (ash (aref src (+ j 1)) 16)
                           (ash (aref src (+ j 2)) 8) (aref src (+ j 3)))))))
        (setf *deck-pixels* pixels))))

(declaim (inline average-pair))
(defun average-pair (a b)
  (declare (type (unsigned-byte 32) a b))
  (+ (logand a b) (ash (logand (logxor a b) #xfefefefe) -1)))

(defun paint-card (canvas pixels tile x y w h)
  ;; Sample a cell of the nine-column sheet. Respect the actual backing
  ;; scale and damage clip, including a drag partially outside the table.
  (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
           (type fixnum tile x y w h) (optimize (speed 3) (safety 1)))
  (let* ((scale (canvas-scale-fp canvas))
         (left (canvas-scale-px x scale)) (top (canvas-scale-px y scale))
         (width (- (canvas-scale-px (+ x w) scale) left))
         (height (- (canvas-scale-px (+ y h) scale) top))
         (offset (+ (* (mod tile 9) 240) (* (floor tile 9) 336 2160)))
         (dst (canvas-sap canvas))
         (stride (canvas-pixel-width canvas)))
    (declare (type fixnum left top width height offset stride))
    (multiple-value-bind (x0 y0 x1 y1) (generix.canvas::%physical-clip-bounds canvas)
      (declare (type fixnum x0 y0 x1 y1))
      (loop for py fixnum from (max top y0) below (min y1 (+ top height))
            for sy fixnum = (min 334 (floor (* (- py top) 336) height))
            for row fixnum = (+ offset (* 2160 sy))
            for out fixnum = (* stride py) do
        (loop for px fixnum from (max left x0) below (min x1 (+ left width))
              for i fixnum = (+ row (min 238 (floor (* (- px left) 240) width)))
              for a of-type (unsigned-byte 32) = (aref pixels i)
              for color of-type (unsigned-byte 32) =
                (if (> width 160) a
                    (average-pair (average-pair a (aref pixels (1+ i)))
                                  (average-pair (aref pixels (+ i 2160))
                                                (aref pixels (+ i 2161)))))
              for j fixnum = (* 4 (+ out px)) do
                (setf (sb-sys:sap-ref-32 dst j)
                      (if (>= color #xff000000) color
                          (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst j) 255))))))))
