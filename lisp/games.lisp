;;;; Small facilities shared by Solitaire and Mahjong. Rules, layout, save
;;;; formats and the lifetimes of the loaded atlases belong to each game.
(uiop:define-package #:generix.games
  (:use #:cl #:generix.canvas)
  (:export #:make-history #:history-p #:history-current #:history-past #:history-future
           #:record-step #:step-back #:step-forward #:state-file
           #:load-sheet #:paint-sprite
           #:make-sprite-cache #:clear-sprite-cache #:paint-cached-sprite))
(in-package #:generix.games)

(defstruct (history (:conc-name %history-) (:predicate nil) (:constructor %history (current)))
  current past future)

(defun make-history (&key current)
  "Begin a reversible game at the immutable snapshot CURRENT."
  (%history current))

(defun history-p (object)
  "Is OBJECT a game history?"
  (typep object 'history))

(defun history-current (h)
  "Return the snapshot at the cursor."
  (%history-current h))

(defun history-past (h)
  "Return prior snapshots, newest first. Treat the list as read-only."
  (%history-past h))

(defun history-future (h)
  "Return redo snapshots, nearest first. Treat the list as read-only."
  (%history-future h))

(defun record-step (h state)
  "Record an accepted STATE and discard redo. NIL leaves the history untouched."
  (when state
    (push (%history-current h) (%history-past h))
    (setf (%history-future h) nil (%history-current h) state)))

(defun step-back (h)
  "Undo one action, returning the new current state or NIL at the beginning."
  (when (%history-past h)
    (push (%history-current h) (%history-future h))
    (setf (%history-current h) (pop (%history-past h)))))

(defun step-forward (h)
  "Redo one action, returning the new current state or NIL at the end."
  (when (%history-future h)
    (push (%history-current h) (%history-past h))
    (setf (%history-current h) (pop (%history-future h)))))

(defun state-file (relative-path)
  "Resolve RELATIVE-PATH under the local XDG state directory."
  (let ((dir (uiop:getenv "XDG_STATE_HOME")))
    (merge-pathnames relative-path
                     (if (and dir (uiop:absolute-pathname-p dir))
                         (uiop:ensure-directory-pathname dir)
                         (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defstruct sheet
  (pixels (make-array 0 :element-type '(unsigned-byte 32)) :type (simple-array (unsigned-byte 32) (*)))
  half
  (width 0 :type fixnum) (height 0 :type fixnum)
  (columns 0 :type fixnum) (rows 0 :type fixnum) (count 0 :type fixnum))

(declaim (inline average-pair))
(defun average-pair (a b)
  (declare (type (unsigned-byte 32) a b))
  (+ (logand a b) (ash (logand (logxor a b) #xfefefefe) -1)))

(defun half-sheet (pixels w h columns rows)
  ;; Filter once at load time. Large sheets reduced to small tabletop
  ;; sprites would otherwise discard most of the fine engraved strokes.
  (let ((half (make-array (/ (* w h) 4) :element-type '(unsigned-byte 32))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (type fixnum w h))
    (loop for y below h by 2 for row from 0 by (ash w -1) do
      (loop for x below w by 2 for src = (+ (* w y) x) for dst from row do
        (setf (aref half dst)
              (average-pair (average-pair (aref pixels src) (aref pixels (+ src 1)))
                            (average-pair (aref pixels (+ src w)) (aref pixels (+ src w 1)))))))
    (make-sheet :pixels half :width (/ w columns 2) :height (/ h rows 2)
                :columns columns :rows rows :count (* columns rows))))

(defun load-sheet (octets columns rows &key half-size)
  "Decode PNG OCTETS into a grid of equally sized premultiplied sprites."
  (let* ((image (generix.image:decode-png-octets octets))
         (src (generix.image:image-rgba image))
         (w (generix.image:image-width image)) (h (generix.image:image-height image))
         (pixels (make-array (* w h) :element-type '(unsigned-byte 32))))
    (assert (and (plusp columns) (plusp rows) (zerop (mod w columns)) (zerop (mod h rows))
                 (>= w (* 2 columns)) (>= h (* 2 rows))))
    (locally (declare (type (simple-array (unsigned-byte 8) (*)) src))
      (loop for i below (length pixels) for j from 0 by 4 do
        (setf (aref pixels i)
              (generix.canvas::%rgba->premul-argb32
               (logior (ash (aref src j) 24) (ash (aref src (+ j 1)) 16)
                       (ash (aref src (+ j 2)) 8) (aref src (+ j 3)))))))
    (when half-size (assert (and (zerop (mod w (* 2 columns))) (zerop (mod h (* 2 rows)))
                                 (>= w (* 4 columns)) (>= h (* 4 rows)))))
    (make-sheet :pixels pixels :half (when half-size (half-sheet pixels w h columns rows))
                :width (/ w columns) :height (/ h rows)
                :columns columns :rows rows :count (* columns rows))))

(defun %paint-sprite-gpu (dl sheet tile left top width height x0 y0 x1 y1)
  (declare (type sheet sheet)
           (type fixnum tile left top width height x0 y0 x1 y1)
           (optimize (speed 3) (safety 1)))
  (let ((hook generix.canvas::*gpu-ui-sprite-hook*))
    (when (and hook (plusp width) (plusp height) (< x0 x1) (< y0 y1))
      (let* ((use-sheet (if (and (sheet-half sheet) (<= (* 2 width) (sheet-width sheet)))
                            (sheet-half sheet) sheet))
             (sw (sheet-width use-sheet))
             (sh (sheet-height use-sheet))
             (cols (sheet-columns use-sheet))
             (rows (sheet-rows use-sheet))
             (tex-w (the fixnum (* sw cols)))
             (tex-h (the fixnum (* sh rows)))
             (inv-w (/ 1.0f0 (float tex-w 1.0f0)))
             (inv-h (/ 1.0f0 (float tex-h 1.0f0)))
             (col (mod tile cols))
             (row (floor tile cols))
             ;; Half-texel inset prevents linear-filter bleed across adjacent tiles in a grid.
             (half-u (if (> cols 1) (* 0.5f0 inv-w) 0.0f0))
             (half-v (if (> rows 1) (* 0.5f0 inv-h) 0.0f0))
             (u0 (+ (* (float (the fixnum (* col sw)) 1.0f0) inv-w) half-u))
             (v0 (+ (* (float (the fixnum (* row sh)) 1.0f0) inv-h) half-v))
             (u1 (- (* (float (the fixnum (* (1+ col) sw)) 1.0f0) inv-w) half-u))
             (v1 (- (* (float (the fixnum (* (1+ row) sh)) 1.0f0) inv-h) half-v)))
        (funcall (the function hook)
                 dl (sheet-pixels use-sheet) tex-w tex-h
                 u0 v0 u1 v1 left top width height x0 y0 x1 y1 t)
        t))))

(defun paint-sprite (canvas sheet tile x y w h)
  "Scale a row-major sprite to logical bounds, respecting backing scale and damage.
Uses batched GPU textured quads when CANVAS has an attached GPU display list, or
a zero-allocation fixed-point DDA software rasterizer with transparent-pixel skip otherwise."
  (declare (type sheet sheet) (type fixnum tile x y w h)
           (optimize (speed 3) (safety 1)))
  (unless (< -1 tile (sheet-count sheet)) (error "No sprite ~D in sheet" tile))
  (let* ((scale (canvas-scale-fp canvas))
         (left (canvas-scale-px x scale)) (top (canvas-scale-px y scale))
         (width (- (canvas-scale-px (+ x w) scale) left))
         (height (- (canvas-scale-px (+ y h) scale) top)))
    (declare (type fixnum left top width height))
    (when (or (<= width 0) (<= height 0))
      (return-from paint-sprite nil))
    (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds canvas)
      (declare (type fixnum cx0 cy0 cx1 cy1))
      (let ((x0 (max left cx0))
            (y0 (max top cy0))
            (x1 (min cx1 (+ left width)))
            (y1 (min cy1 (+ top height))))
        (declare (type fixnum x0 y0 x1 y1))
        (when (or (>= x0 x1) (>= y0 y1))
          (return-from paint-sprite nil))
        (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
          (when (and dl (%paint-sprite-gpu dl sheet tile left top width height x0 y0 x1 y1))
            (return-from paint-sprite nil)))
        (let* ((sheet (if (and (sheet-half sheet) (<= (* 3 width) (sheet-width sheet)))
                          (sheet-half sheet) sheet))
               (pixels (sheet-pixels sheet))
               (sw (sheet-width sheet)) (sh (sheet-height sheet)) (cols (sheet-columns sheet))
               (pitch (* sw cols))
               (offset (+ (* (mod tile cols) sw) (* (floor tile cols) sh pitch)))
               (filter-p (<= (* width 3) (* sw 2)))
               (max-x (- sw (if filter-p 2 1))) (max-y (- sh (if filter-p 2 1)))
               (step-x (the fixnum (floor (the fixnum (ash sw 24)) width)))
               (start-sx (the fixnum (floor (the fixnum (ash (the fixnum (* (the fixnum (- x0 left)) sw)) 24)) width)))
               (dst (canvas-sap canvas)) (stride (canvas-pixel-width canvas)))
          (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
                   (type fixnum sw sh cols pitch offset max-x max-y step-x start-sx stride)
                   (type sb-sys:system-area-pointer dst))
          (if filter-p
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (min max-y (the fixnum (floor (the fixnum (* (the fixnum (- py top)) sh)) height)))
                    for row fixnum = (the fixnum (+ offset (the fixnum (* pitch sy))))
                    for out fixnum = (the fixnum (* stride py)) do
                      (loop for px fixnum from x0 below x1
                            for sx-fp fixnum = start-sx then (the fixnum (+ sx-fp step-x))
                            for i fixnum = (the fixnum (+ row (min max-x (the fixnum (ash sx-fp -24)))))
                            for a of-type (unsigned-byte 32) = (aref pixels i)
                            for b of-type (unsigned-byte 32) = (aref pixels (the fixnum (1+ i)))
                            for c of-type (unsigned-byte 32) = (aref pixels (the fixnum (+ i pitch)))
                            for d of-type (unsigned-byte 32) = (aref pixels (the fixnum (+ i pitch 1)))
                            unless (zerop (logior a b c d)) do
                              (let ((color (average-pair (average-pair a b) (average-pair c d)))
                                    (j (the fixnum (ash (the fixnum (+ out px)) 2))))
                                (declare (type (unsigned-byte 32) color) (type fixnum j))
                                (unless (zerop color)
                                  (setf (sb-sys:sap-ref-32 dst j)
                                        (if (>= color #xff000000) color
                                            (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst j) 255)))))))
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (min max-y (the fixnum (floor (the fixnum (* (the fixnum (- py top)) sh)) height)))
                    for row fixnum = (the fixnum (+ offset (the fixnum (* pitch sy))))
                    for out fixnum = (the fixnum (* stride py)) do
                      (loop for px fixnum from x0 below x1
                            for sx-fp fixnum = start-sx then (the fixnum (+ sx-fp step-x))
                            for i fixnum = (the fixnum (+ row (min max-x (the fixnum (ash sx-fp -24)))))
                            for color of-type (unsigned-byte 32) = (aref pixels i)
                            unless (zerop color) do
                              (let ((j (the fixnum (ash (the fixnum (+ out px)) 2))))
                                (declare (type fixnum j))
                                (setf (sb-sys:sap-ref-32 dst j)
                                      (if (>= color #xff000000) color
                                          (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst j) 255))))))))))))

;;; ---------------------------------------------------------------------------
;;; Pre-Scaled CPU Sprite Cache (0 B steady-state, tight non-zero alpha bbox)
;;; ---------------------------------------------------------------------------

(defstruct (scaled-sprite (:conc-name ss-))
  (pixels (make-array 0 :element-type '(unsigned-byte 32)) :type (simple-array (unsigned-byte 32) (*)))
  (w 0 :type fixnum) (h 0 :type fixnum)
  (bx0 0 :type fixnum) (by0 0 :type fixnum)
  (bx1 0 :type fixnum) (by1 0 :type fixnum)
  (opaque-p nil :type boolean))

(defstruct (sprite-cache (:conc-name sc-) (:constructor %make-sprite-cache))
  (sheet nil)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (entries (make-array 0) :type simple-vector))

(defun make-sprite-cache (sheet)
  "Create a reusable pre-scaled sprite cache for SHEET. Tiles are scaled lazily on first
draw at the current physical dimensions and automatically invalidated on size change."
  (declare (type sheet sheet))
  (%make-sprite-cache :sheet sheet :entries (make-array (sheet-count sheet) :initial-element nil)))

(defun clear-sprite-cache (cache)
  "Discard all cached pre-scaled sprites in CACHE."
  (when cache
    (fill (sc-entries cache) nil)
    (setf (sc-width cache) 0 (sc-height cache) 0))
  cache)

(defun %build-scaled-sprite (sheet tile width height)
  (declare (type sheet sheet) (type fixnum tile width height)
           (optimize (speed 3) (safety 1)))
  (let* ((use-sheet (if (and (sheet-half sheet) (<= (* 3 width) (sheet-width sheet)))
                        (sheet-half sheet) sheet))
         (pixels (sheet-pixels use-sheet))
         (sw (sheet-width use-sheet)) (sh (sheet-height use-sheet))
         (cols (sheet-columns use-sheet))
         (pitch (* sw cols))
         (offset (+ (* (mod tile cols) sw) (* (floor tile cols) sh pitch)))
         (filter-p (<= (* width 3) (* sw 2)))
         (max-x (- sw (if filter-p 2 1))) (max-y (- sh (if filter-p 2 1)))
         (step-x (the fixnum (floor (the fixnum (ash sw 24)) width)))
         (buf (make-array (the fixnum (* width height)) :element-type '(unsigned-byte 32)))
         (bx0 width) (by0 height) (bx1 0) (by1 0) (opaque-p t))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels buf)
             (type fixnum sw sh cols pitch offset max-x max-y step-x bx0 by0 bx1 by1))
    (loop for py fixnum from 0 below height
          for sy fixnum = (min max-y (the fixnum (floor (the fixnum (* py sh)) height)))
          for srow fixnum = (the fixnum (+ offset (the fixnum (* pitch sy))))
          for drow fixnum = (the fixnum (* py width)) do
            (loop for px fixnum from 0 below width
                  for sx-fp fixnum = 0 then (the fixnum (+ sx-fp step-x))
                  for i fixnum = (the fixnum (+ srow (min max-x (the fixnum (ash sx-fp -24)))))
                  for color of-type (unsigned-byte 32) =
                    (if filter-p
                        (let ((a (aref pixels i))
                              (b (aref pixels (the fixnum (1+ i))))
                              (c (aref pixels (the fixnum (+ i pitch))))
                              (d (aref pixels (the fixnum (+ i pitch 1)))))
                          (if (zerop (logior a b c d)) 0
                              (average-pair (average-pair a b) (average-pair c d))))
                        (aref pixels i))
                  do (setf (aref buf (the fixnum (+ drow px))) color)
                     (when (< color #xff000000) (setf opaque-p nil))
                     (unless (zerop color)
                       (when (< px bx0) (setf bx0 px))
                       (when (< py by0) (setf by0 py))
                       (when (>= px bx1) (setf bx1 (1+ px)))
                       (when (>= py by1) (setf by1 (1+ py))))))
    (when (> bx0 bx1) (setf bx0 0 by0 0 bx1 0 by1 0))
    (make-scaled-sprite :pixels buf :w width :h height
                        :bx0 bx0 :by0 by0 :bx1 bx1 :by1 by1
                        :opaque-p opaque-p)))

(defun paint-cached-sprite (canvas cache tile x y w h)
  "Paint TILE from CACHE's sheet at logical rect (X, Y, W, H). Uses batched GPU quads
when CANVAS has an attached GPU display list; on CPU, lazily pre-scales TILE once per
physical size and blits only its tight non-zero alpha bounding box (0 B steady-state)."
  (declare (type sprite-cache cache) (type fixnum tile x y w h)
           (optimize (speed 3) (safety 1)))
  (let ((sheet (sc-sheet cache)))
    (declare (type sheet sheet))
    (unless (< -1 tile (sheet-count sheet)) (error "No sprite ~D in sheet" tile))
    (let* ((scale (canvas-scale-fp canvas))
           (left (canvas-scale-px x scale)) (top (canvas-scale-px y scale))
           (width (- (canvas-scale-px (+ x w) scale) left))
           (height (- (canvas-scale-px (+ y h) scale) top)))
      (declare (type fixnum left top width height))
      (when (or (<= width 0) (<= height 0))
        (return-from paint-cached-sprite nil))
      (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds canvas)
        (declare (type fixnum cx0 cy0 cx1 cy1))
        (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
          (when dl
            (let ((gx0 (max left cx0)) (gy0 (max top cy0))
                  (gx1 (min cx1 (+ left width))) (gy1 (min cy1 (+ top height))))
              (declare (type fixnum gx0 gy0 gx1 gy1))
              (when (and (< gx0 gx1) (< gy0 gy1)
                         (%paint-sprite-gpu dl sheet tile left top width height gx0 gy0 gx1 gy1))
                (return-from paint-cached-sprite nil)))))
        (unless (and (= width (sc-width cache)) (= height (sc-height cache)))
          (fill (sc-entries cache) nil)
          (setf (sc-width cache) width (sc-height cache) height))
        (let* ((entries (sc-entries cache))
               (ss (or (svref entries tile)
                       (setf (svref entries tile) (%build-scaled-sprite sheet tile width height)))))
          (declare (type scaled-sprite ss))
          (let ((x0 (max cx0 (the fixnum (+ left (ss-bx0 ss)))))
                (y0 (max cy0 (the fixnum (+ top (ss-by0 ss)))))
                (x1 (min cx1 (the fixnum (+ left (ss-bx1 ss)))))
                (y1 (min cy1 (the fixnum (+ top (ss-by1 ss))))))
            (declare (type fixnum x0 y0 x1 y1))
            (when (and (< x0 x1) (< y0 y1))
              (let ((src (ss-pixels ss))
                    (sw (ss-w ss))
                    (dst (canvas-sap canvas))
                    (stride (canvas-pixel-width canvas)))
                (declare (type (simple-array (unsigned-byte 32) (*)) src)
                         (type fixnum sw stride)
                         (type sb-sys:system-area-pointer dst))
                (if (ss-opaque-p ss)
                    (sb-sys:with-pinned-objects (src)
                      (let ((src-sap (sb-sys:vector-sap src))
                            (sx0-b (the fixnum (ash (the fixnum (- x0 left)) 2)))
                            (dx0-b (the fixnum (ash x0 2)))
                            (row-b (the fixnum (ash (the fixnum (- x1 x0)) 2)))
                            (sstride (the fixnum (ash sw 2)))
                            (dstride (the fixnum (ash stride 2))))
                        (declare (type fixnum sx0-b dx0-b row-b sstride dstride))
                        (loop for py fixnum from y0 below y1
                              for sy fixnum = (the fixnum (- py top))
                              do (generix.canvas::%sap-memcpy
                                  (sb-sys:sap+ dst (the fixnum (+ (the fixnum (* py dstride)) dx0-b)))
                                  (sb-sys:sap+ src-sap (the fixnum (+ (the fixnum (* sy sstride)) sx0-b)))
                                  row-b))))
                    (loop for py fixnum from y0 below y1
                          for srow fixnum = (the fixnum (* (the fixnum (- py top)) sw))
                          for out fixnum = (the fixnum (* stride py)) do
                            (loop for px fixnum from x0 below x1
                                  for color of-type (unsigned-byte 32) = (aref src (the fixnum (+ srow (the fixnum (- px left)))))
                                  unless (zerop color) do
                                    (let ((j (the fixnum (ash (the fixnum (+ out px)) 2))))
                                      (declare (type fixnum j))
                                      (setf (sb-sys:sap-ref-32 dst j)
                                            (if (>= color #xff000000) color
                                                (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst j) 255)))))))))))))))
