;;;; HiDPI-native analytic anti-aliased vector graphics for Generix Epoch.
;;;; Icons are defined in a 48x48 vector artboard and rasterized directly at
;;;; physical pixel resolution into a bounded off-heap sprite cache (0 B steady-state).
(in-package #:generix.epoch)

;;; ---------------------------------------------------------------------------
;;; 1. Zero-Alloc Off-Heap Physical-Pixel Sprite Cache
;;; ---------------------------------------------------------------------------

(defstruct epoch-sprite
  (kind nil :type symbol)
  (size 0 :type fixnum)
  (scale-fp 0 :type (unsigned-byte 32))
  (theme-gen 0 :type fixnum)
  (surface :well :type symbol)
  (accent 0 :type (unsigned-byte 32))
  (canvas nil :type (or null rgba-canvas))
  (stamp 0 :type fixnum))

(defconstant +sprite-cache-slots+ 96)
(defvar *sprite-cache* (make-array +sprite-cache-slots+ :initial-element nil))
(defvar *sprite-clock* 0)
(defvar *sprite-last-theme-gen* -1)

(declaim (inline %next-sprite-stamp))
(defun %next-sprite-stamp ()
  (declare (optimize (speed 3) (safety 1)))
  (let ((c (the fixnum *sprite-clock*)))
    (setf *sprite-clock* (if (< c (1- most-positive-fixnum)) (1+ c) 1))))

(defun %purge-stale-sprites (theme-gen)
  "Destroy off-heap canvases from earlier theme generations to keep memory bounded."
  (unless (= theme-gen *sprite-last-theme-gen*)
    (setf *sprite-last-theme-gen* theme-gen)
    (let ((cache *sprite-cache*))
      (dotimes (i +sprite-cache-slots+)
        (let ((entry (svref cache i)))
          (when (and entry (/= (epoch-sprite-theme-gen entry) theme-gen))
            (when (epoch-sprite-canvas entry)
              (destroy-rgba-canvas (epoch-sprite-canvas entry)))
            (setf (svref cache i) nil)))))))

(defun %lookup-sprite (kind size scale-fp theme-gen surface accent)
  (declare (type symbol kind surface) (type fixnum size theme-gen)
           (type (unsigned-byte 32) scale-fp accent)
           (optimize (speed 3) (safety 1)))
  (let ((cache *sprite-cache*))
    (dotimes (i +sprite-cache-slots+ nil)
      (let ((e (svref cache i)))
        (when (and e
                   (eq (epoch-sprite-kind e) kind)
                   (= (epoch-sprite-size e) size)
                   (= (epoch-sprite-scale-fp e) scale-fp)
                   (= (epoch-sprite-theme-gen e) theme-gen)
                   (eq (epoch-sprite-surface e) surface)
                   (= (epoch-sprite-accent e) accent))
          (setf (epoch-sprite-stamp e) (%next-sprite-stamp))
          (return (epoch-sprite-canvas e)))))))

(defun %store-sprite (kind size scale-fp theme-gen surface accent canvas)
  (let ((cache *sprite-cache*)
        (slot nil)
        (oldest-slot 0)
        (oldest-stamp most-positive-fixnum))
    (dotimes (i +sprite-cache-slots+)
      (let ((e (svref cache i)))
        (cond
          ((null e)
           (setf slot i)
           (return))
          ((< (epoch-sprite-stamp e) oldest-stamp)
           (setf oldest-stamp (epoch-sprite-stamp e)
                 oldest-slot i)))))
    (unless slot
      (let ((old (svref cache oldest-slot)))
        (when (and old (epoch-sprite-canvas old))
          (destroy-rgba-canvas (epoch-sprite-canvas old))))
      (setf slot oldest-slot))
    (setf (svref cache slot)
          (make-epoch-sprite :kind kind :size size :scale-fp scale-fp
                             :theme-gen theme-gen :surface surface
                             :accent accent :canvas canvas
                             :stamp (%next-sprite-stamp)))
    canvas))

;;; ---------------------------------------------------------------------------
;;; 2. Analytic Anti-Aliased Vector Rasterization Primitives (Cold Path)
;;; ---------------------------------------------------------------------------

(declaim (inline %cov->u8 %blend-cov %smoothstep))

(defun %cov->u8 (cov)
  (declare (type single-float cov) (optimize (speed 3) (safety 0)))
  (cond ((<= cov 0.0f0) 0)
        ((>= cov 1.0f0) 255)
        (t (the (unsigned-byte 8) (round (* cov 255.0f0))))))

(defun %smoothstep (d)
  "Map signed distance D (positive inside, negative outside) over [-0.55, +0.55] px to [0, 1]."
  (declare (type single-float d) (optimize (speed 3) (safety 0)))
  (let ((tval (/ (+ d 0.55f0) 1.10f0)))
    (cond ((<= tval 0.0f0) 0.0f0)
          ((>= tval 1.0f0) 1.0f0)
          (t (* tval tval (- 3.0f0 (* 2.0f0 tval)))))))

(defun %blend-cov (sap cw px py px32 cov)
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw px py)
           (type (unsigned-byte 32) px32)
           (type single-float cov)
           (optimize (speed 3) (safety 0)))
  (let ((op (%cov->u8 cov)))
    (when (plusp op)
      (let ((off (the fixnum (ash (the fixnum (+ (the fixnum (* py cw)) px)) 2))))
        (setf (sb-sys:sap-ref-32 sap off)
              (generix.canvas::pixel-over px32 (sb-sys:sap-ref-32 sap off) op))))))

(defun v-fill-circle (canvas cx cy r rgba)
  (let* ((cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (fcx (float cx 1.0f0)) (fcy (float cy 1.0f0)) (fr (float r 1.0f0))
         (x0 (max 0 (floor (- fcx fr 1.0f0))))
         (y0 (max 0 (floor (- fcy fr 1.0f0))))
         (x1 (min cw (ceiling (+ fcx fr 1.0f0))))
         (y1 (min ch (ceiling (+ fcy fr 1.0f0)))))
    (loop for py from y0 below y1
          for dy = (- (+ (float py 1.0f0) 0.5f0) fcy) do
            (loop for px from x0 below x1
                  for dx = (- (+ (float px 1.0f0) 0.5f0) fcx)
                  for d = (- fr (sqrt (+ (* dx dx) (* dy dy))))
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

(defun v-stroke-circle (canvas cx cy r sw rgba)
  (let* ((cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (fcx (float cx 1.0f0)) (fcy (float cy 1.0f0))
         (fr (float r 1.0f0)) (hw (* 0.5f0 (float sw 1.0f0)))
         (outer (+ fr hw 1.0f0))
         (x0 (max 0 (floor (- fcx outer))))
         (y0 (max 0 (floor (- fcy outer))))
         (x1 (min cw (ceiling (+ fcx outer))))
         (y1 (min ch (ceiling (+ fcy outer)))))
    (loop for py from y0 below y1
          for dy = (- (+ (float py 1.0f0) 0.5f0) fcy) do
            (loop for px from x0 below x1
                  for dx = (- (+ (float px 1.0f0) 0.5f0) fcx)
                  for d = (- hw (abs (- (sqrt (+ (* dx dx) (* dy dy))) fr)))
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

(defun v-fill-rrect (canvas x0 y0 x1 y1 radius rgba)
  (let* ((cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (fx0 (float x0 1.0f0)) (fy0 (float y0 1.0f0))
         (fx1 (float x1 1.0f0)) (fy1 (float y1 1.0f0))
         (cx (* 0.5f0 (+ fx0 fx1))) (cy (* 0.5f0 (+ fy0 fy1)))
         (hx (* 0.5f0 (- fx1 fx0))) (hy (* 0.5f0 (- fy1 fy0)))
         (rad (max 0.0f0 (min (float radius 1.0f0) hx hy)))
         (bx (- hx rad)) (by (- hy rad))
         (ix0 (max 0 (floor (- fx0 1.0f0))))
         (iy0 (max 0 (floor (- fy0 1.0f0))))
         (ix1 (min cw (ceiling (+ fx1 1.0f0))))
         (iy1 (min ch (ceiling (+ fy1 1.0f0)))))
    (loop for py from iy0 below iy1
          for qy = (- (abs (- (+ (float py 1.0f0) 0.5f0) cy)) by) do
            (loop for px from ix0 below ix1
                  for qx = (- (abs (- (+ (float px 1.0f0) 0.5f0) cx)) bx)
                  for ox = (max qx 0.0f0)
                  for oy = (max qy 0.0f0)
                  for sd = (+ (sqrt (+ (* ox ox) (* oy oy))) (min (max qx qy) 0.0f0) (- rad))
                  for d = (- sd)
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

(defun v-stroke-rrect (canvas x0 y0 x1 y1 radius sw rgba)
  (let* ((cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (fx0 (float x0 1.0f0)) (fy0 (float y0 1.0f0))
         (fx1 (float x1 1.0f0)) (fy1 (float y1 1.0f0))
         (cx (* 0.5f0 (+ fx0 fx1))) (cy (* 0.5f0 (+ fy0 fy1)))
         (hx (* 0.5f0 (- fx1 fx0))) (hy (* 0.5f0 (- fy1 fy0)))
         (rad (max 0.0f0 (min (float radius 1.0f0) hx hy)))
         (hw (* 0.5f0 (float sw 1.0f0)))
         (bx (- hx rad)) (by (- hy rad))
         (pad (+ hw 1.0f0))
         (ix0 (max 0 (floor (- fx0 pad))))
         (iy0 (max 0 (floor (- fy0 pad))))
         (ix1 (min cw (ceiling (+ fx1 pad))))
         (iy1 (min ch (ceiling (+ fy1 pad)))))
    (loop for py from iy0 below iy1
          for qy = (- (abs (- (+ (float py 1.0f0) 0.5f0) cy)) by) do
            (loop for px from ix0 below ix1
                  for qx = (- (abs (- (+ (float px 1.0f0) 0.5f0) cx)) bx)
                  for ox = (max qx 0.0f0)
                  for oy = (max qy 0.0f0)
                  for sd = (+ (sqrt (+ (* ox ox) (* oy oy))) (min (max qx qy) 0.0f0) (- rad))
                  for d = (- hw (abs sd))
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

(defun v-stroke-seg (canvas ax ay bx by sw rgba)
  (let* ((cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (fax (float ax 1.0f0)) (fay (float ay 1.0f0))
         (fbx (float bx 1.0f0)) (fby (float by 1.0f0))
         (hw (* 0.5f0 (float sw 1.0f0)))
         (pad (+ hw 1.0f0))
         (x0 (max 0 (floor (- (min fax fbx) pad))))
         (y0 (max 0 (floor (- (min fay fby) pad))))
         (x1 (min cw (ceiling (+ (max fax fbx) pad))))
         (y1 (min ch (ceiling (+ (max fay fby) pad)))))
    (loop for py from y0 below y1
          for fy = (+ (float py 1.0f0) 0.5f0) do
            (loop for px from x0 below x1
                  for fx = (+ (float px 1.0f0) 0.5f0)
                  for d = (- hw (sqrt (generix.canvas::%seg-dist-sq fx fy fax fay fbx fby)))
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

(defun v-stroke-arc (canvas cx cy r a0 a1 sw rgba &key (steps 16))
  "Stroke a circular arc from angle A0 to A1 (radians) using smooth joined segments."
  (let* ((n (max 4 steps))
         (da (/ (- (float a1 1.0f0) (float a0 1.0f0)) (float n 1.0f0)))
         (fcx (float cx 1.0f0)) (fcy (float cy 1.0f0)) (fr (float r 1.0f0)))
    (dotimes (i n)
      (let* ((t0 (+ (float a0 1.0f0) (* i da)))
             (t1 (+ t0 da)))
        (v-stroke-seg canvas
                      (+ fcx (* fr (cos t0))) (+ fcy (* fr (sin t0)))
                      (+ fcx (* fr (cos t1))) (+ fcy (* fr (sin t1)))
                      sw rgba)))))

(defun v-fill-convex (canvas pts rgba)
  "Analytic anti-aliased convex polygon fill. PTS is a list of (x . y) pairs."
  (let ((n (length pts)))
    (when (< n 3) (return-from v-fill-convex nil))
    (let* ((xs (make-array n :element-type 'single-float))
           (ys (make-array n :element-type 'single-float))
           (min-x 1.0f9) (min-y 1.0f9) (max-x -1.0f9) (max-y -1.0f9)
           (area2 0.0f0))
      (loop for (px . py) in pts for i from 0
            for fx = (float px 1.0f0) for fy = (float py 1.0f0) do
              (setf (aref xs i) fx (aref ys i) fy
                    min-x (min min-x fx) min-y (min min-y fy)
                    max-x (max max-x fx) max-y (max max-y fy)))
      ;; Compute twice signed area (positive in screen coords = clockwise).
      (dotimes (i n)
        (let ((j (mod (1+ i) n)))
          (incf area2 (- (* (aref xs i) (aref ys j)) (* (aref xs j) (aref ys i))))))
      (when (< (abs area2) 1.0f-4) (return-from v-fill-convex nil))
      (let* ((sign (if (plusp area2) 1.0f0 -1.0f0))
             ;; Precompute inward unit normals and offsets for each edge.
             (nx (make-array n :element-type 'single-float))
             (ny (make-array n :element-type 'single-float))
             (cw (canvas-width canvas)) (ch (canvas-height canvas))
             (sap (canvas-sap canvas))
             (px32 (generix.canvas::%rgba->premul-argb32 rgba))
             (ix0 (max 0 (floor (- min-x 1.0f0))))
             (iy0 (max 0 (floor (- min-y 1.0f0))))
             (ix1 (min cw (ceiling (+ max-x 1.0f0))))
             (iy1 (min ch (ceiling (+ max-y 1.0f0)))))
        (dotimes (i n)
          (let* ((j (mod (1+ i) n))
                 (ex (- (aref xs j) (aref xs i)))
                 (ey (- (aref ys j) (aref ys i)))
                 (len (max 1.0f-5 (sqrt (+ (* ex ex) (* ey ey))))))
            ;; Inward normal for clockwise screen-space polygon is (-ey, ex).
            (setf (aref nx i) (* sign (/ (- ey) len))
                  (aref ny i) (* sign (/ ex len)))))
        (loop for py from iy0 below iy1
              for fy = (+ (float py 1.0f0) 0.5f0) do
                (loop for px from ix0 below ix1
                      for fx = (+ (float px 1.0f0) 0.5f0) do
                        (let ((min-d 1.0f9))
                          (dotimes (i n)
                            (let ((d (+ (* (- fx (aref xs i)) (aref nx i))
                                        (* (- fy (aref ys i)) (aref ny i)))))
                              (when (< d min-d) (setf min-d d))))
                          (when (> min-d -0.55f0)
                            (%blend-cov sap cw px py px32 (%smoothstep min-d))))))))))

(defun v-stroke-poly (canvas pts sw rgba &key closed)
  (loop for rest on pts while (cdr rest)
        for (ax . ay) = (car rest)
        for (bx . by) = (cadr rest)
        do (v-stroke-seg canvas ax ay bx by sw rgba))
  (when (and closed (cddr pts))
    (let ((a (car (last pts))) (b (first pts)))
      (v-stroke-seg canvas (car a) (cdr a) (car b) (cdr b) sw rgba))))

(defun v-fill-leaf (canvas ax ay bx by width-ratio rgba)
  "Fill a smooth pointed botanical leaf between base (AX,AY) and tip (BX,BY)."
  (let* ((fax (float ax 1.0f0)) (fay (float ay 1.0f0))
         (fbx (float bx 1.0f0)) (fby (float by 1.0f0))
         (mx (* 0.5f0 (+ fax fbx))) (my (* 0.5f0 (+ fay fby)))
         (vx (- fbx fax)) (vy (- fby fay))
         (half-l (* 0.5f0 (max 1.0f-3 (sqrt (+ (* vx vx) (* vy vy))))))
         (ux (/ vx (* 2.0f0 half-l))) (uy (/ vy (* 2.0f0 half-l)))
         (pxv (- uy)) (pyv ux)
         (w (* half-l (float width-ratio 1.0f0)))
         ;; Two intersecting circles of radius R whose chord is 2*half-l and width is 2*w.
         (h (/ (- (* half-l half-l) (* w w)) (max 1.0f-3 (* 2.0f0 w))))
         (rad (+ h w))
         (c1x (+ mx (* h pxv))) (c1y (+ my (* h pyv)))
         (c2x (- mx (* h pxv))) (c2y (- my (* h pyv)))
         (cw (canvas-width canvas)) (ch (canvas-height canvas))
         (sap (canvas-sap canvas))
         (px32 (generix.canvas::%rgba->premul-argb32 rgba))
         (pad (+ w 2.0f0))
         (ix0 (max 0 (floor (- (min fax fbx) pad))))
         (iy0 (max 0 (floor (- (min fay fby) pad))))
         (ix1 (min cw (ceiling (+ (max fax fbx) pad))))
         (iy1 (min ch (ceiling (+ (max fay fby) pad)))))
    (loop for py from iy0 below iy1
          for fy = (+ (float py 1.0f0) 0.5f0) do
            (loop for px from ix0 below ix1
                  for fx = (+ (float px 1.0f0) 0.5f0)
                  for d1 = (- rad (sqrt (+ (expt (- fx c1x) 2) (expt (- fy c1y) 2))))
                  for d2 = (- rad (sqrt (+ (expt (- fx c2x) 2) (expt (- fy c2y) 2))))
                  for d = (min d1 d2)
                  when (> d -0.55f0) do
                    (%blend-cov sap cw px py px32 (%smoothstep d))))))

;;; ---------------------------------------------------------------------------
;;; 3. Surface-Aware Palette & Architectural Isometric Helpers
;;; ---------------------------------------------------------------------------

(defun %icon-surface-info (theme surface)
  "Return (VALUES light-p base-bg ink-fg) for SURFACE (:WELL or :CHROME)."
  (if (eq surface :chrome)
      (values (theme-chrome-light-p theme)
              (theme-chrome-base theme)
              (bevel-ramp-fg (theme-chrome-ramp theme)))
      (values (theme-well-light-p theme)
              (theme-well-base theme)
              (theme-well-fg theme))))

(defun %icon-facets (color light-p)
  "Return (VALUES top-rgba left-rgba right-rgba rim-rgba outline-rgba) for COLOR."
  (if light-p
      (values (mix-rgba color #xFFFFFFFF 0.24f0)
              (mix-rgba color #x14181EFF 0.08f0)
              (mix-rgba color #x14181EFF 0.34f0)
              (mix-rgba color #xFFFFFFFF 0.55f0)
              #x1B2028FF)
      (values (mix-rgba color #xFFFFFFFF 0.26f0)
              (mix-rgba color #x0A0E14FF 0.14f0)
              (mix-rgba color #x080B10FF 0.44f0)
              (mix-rgba color #xFFFFFFFF 0.52f0)
              #x0B0F15FF)))

(defun %v-iso-slab (canvas s cx cy rx ry depth color light-p &key (outline-p t))
  "Draw a razor-sharp anti-aliased isometric hexagonal slab at (CX,CY) in 48x48 space."
  (flet ((pt (x y) (cons (* s x) (* s y))))
    (multiple-value-bind (top-c left-c right-c rim-c out-c) (%icon-facets color light-p)
      (let ((p-top   (pt cx (- cy ry)))
            (p-right (pt (+ cx rx) cy))
            (p-bot   (pt cx (+ cy ry)))
            (p-left  (pt (- cx rx) cy))
            (p-rb    (pt (+ cx rx) (+ cy depth)))
            (p-bb    (pt cx (+ cy ry depth)))
            (p-lb    (pt (- cx rx) (+ cy depth)))
            (sw (max 0.85f0 (* s 1.05f0))))
        ;; Left side face
        (v-fill-convex canvas (list p-left p-bot p-bb p-lb) left-c)
        ;; Right side face
        (v-fill-convex canvas (list p-bot p-right p-rb p-bb) right-c)
        ;; Top diamond face
        (v-fill-convex canvas (list p-top p-right p-bot p-left) top-c)
        ;; Crisp specular rim along upper edges of top face
        (v-stroke-seg canvas (car p-left) (cdr p-left) (car p-top) (cdr p-top) (max 0.7f0 (* s 0.85f0)) rim-c)
        (v-stroke-seg canvas (car p-top) (cdr p-top) (car p-right) (cdr p-right) (max 0.7f0 (* s 0.85f0)) rim-c)
        ;; Subtle front ridge seam
        (v-stroke-seg canvas (car p-bot) (cdr p-bot) (car p-bb) (cdr p-bb) (max 0.65f0 (* s 0.75f0)) out-c)
        ;; Crisp perimeter outline
        (when outline-p
          (v-stroke-poly canvas (list p-top p-right p-rb p-bb p-lb p-left) sw out-c :closed t))))))

(defun %v-iso-lambda (canvas s cx cy ink)
  "Draw a crisp, properly proportioned isometric lambda glyph on top of a desktop slab."
  (let ((sw (max 1.3f0 (* s 2.25f0))))
    ;; Clean tilted lambda: left-to-right main diagonal stroke + back-left leg
    (v-stroke-seg canvas (* s (- cx 4.2f0)) (* s (- cy 3.2f0))
                  (* s (- cx 0.8f0)) (* s (- cy 4.0f0)) sw ink)
    (v-stroke-seg canvas (* s (- cx 0.8f0)) (* s (- cy 4.0f0))
                  (* s (+ cx 5.4f0)) (* s (+ cy 3.2f0)) sw ink)
    (v-stroke-seg canvas (* s (+ cx 1.2f0)) (* s (- cy 0.5f0))
                  (* s (- cx 5.6f0)) (* s (+ cy 2.6f0)) sw ink)))

(defun %v-padlock (canvas s x y w h body-c shackle-c out-c cutout-c)
  "Draw a crisp rounded padlock centered horizontally at X, body top at Y."
  (let* ((bx0 (* s (- x (* 0.5f0 w))))
         (by0 (* s y))
         (bx1 (* s (+ x (* 0.5f0 w))))
         (by1 (* s (+ y h)))
         (rad (* s 2.2f0))
         (sh-r (* s (* 0.30f0 w)))
         (sh-sw (max 1.2f0 (* s 2.1f0)))
         (out-sw (max 0.85f0 (* s 1.15f0))))
    ;; Halo cutout behind lock for instant silhouette separation
    (when cutout-c
      (v-stroke-arc canvas (* s x) by0 sh-r pi (* 2.0f0 pi) (+ sh-sw (* s 2.2f0)) cutout-c)
      (v-fill-rrect canvas (- bx0 (* s 1.4f0)) (- by0 (* s 1.4f0))
                    (+ bx1 (* s 1.4f0)) (+ by1 (* s 1.4f0)) (+ rad (* s 1.2f0)) cutout-c))
    ;; Semi-circular shackle with dark rim
    (v-stroke-arc canvas (* s x) by0 sh-r pi (* 2.0f0 pi) (+ sh-sw (* s 0.9f0)) out-c)
    (v-stroke-arc canvas (* s x) by0 sh-r pi (* 2.0f0 pi) sh-sw shackle-c)
    ;; Body fill + subtle highlight + outline
    (v-fill-rrect canvas bx0 by0 bx1 by1 rad body-c)
    (v-stroke-rrect canvas bx0 by0 bx1 by1 rad out-sw out-c)
    ;; Crisp keyhole
    (v-fill-circle canvas (* s x) (* s (+ y (* 0.42f0 h))) (max 1.0f0 (* s 1.6f0)) out-c)
    (v-stroke-seg canvas (* s x) (* s (+ y (* 0.46f0 h)))
                  (* s x) (* s (+ y (* 0.72f0 h))) (max 1.0f0 (* s 1.5f0)) out-c)))

;;; ---------------------------------------------------------------------------
;;; 4. Crisp Epoch Vector Icon Library (48x48 Artboard)
;;; ---------------------------------------------------------------------------

(defun %icon-semantic-color (theme kind surface)
  "Pick vibrant, figure-ground-clear fill color for vector icons across all 8 themes.
Light paper surfaces use rich archival ink tones; dark/medium surfaces use luminous jewel tones."
  (let* ((light-paper-p
           (if (eq surface :chrome)
               (> (rgba-relative-luminance (theme-chrome-base theme)) 0.62f0)
               (theme-well-light-p theme)))
         (surf (if light-paper-p
                   (if (eq surface :chrome) :chrome :well)
                   :well)))
    (flet ((tok (role)
             (let ((c (theme-semantic-fg theme role :surface surf)))
               (if (and light-paper-p (eq surface :chrome) (eq role :def))
                   (theme-semantic-fg theme :accent :surface :chrome)
                   c))))
      (case kind
        ((:desktop :transfer-desktop) (tok :def))
        ((:child :package)            (tok :kw))
        ((:herbarium :package-remote :event-ok :check-badge) (tok :ok))
        ((:fork :point :transfer-replica :event-warn :status-trial) (tok :warn))
        (:event-err                   (tok :err))
        ((:os :boot :volume-boot :status-os :status-next) (tok :kw))
        (:home                        (tok :err))
        (:volume-store                (tok :accent))
        ((:make :transfer-source)     (tok :accent))
        (:status-desktop              (tok :ok))
        (otherwise                    (tok :accent))))))

(defun %render-vector-icon (canvas theme kind surface accent-override)
  "Rasterize KIND onto fresh physical-pixel CANVAS using analytic AA primitives."
  (multiple-value-bind (light-p bg fg) (%icon-surface-info theme surface)
    (let* ((pw (canvas-width canvas))
           (s (/ (float pw 1.0f0) 48.0f0))
           (accent (if (plusp accent-override)
                       accent-override
                       (%icon-semantic-color theme kind surface)))
           (slate (if light-p #x7D8A99FF #x5D6B7BFF))
           (ink (if light-p #x1B2028FF #x0B0F15FF))
           (hi-ink (if light-p #x2C3440FF #xEEF3FAFF))
           (sw-thin (max 0.9f0 (* s 1.25f0)))
           (sw-med  (max 1.2f0 (* s 1.85f0)))
           (sw-bold (max 1.6f0 (* s 2.6f0))))
      (case kind
        ;; -----------------------------------------------------------------
        ;; :DESKTOP — 2-tier isometric Lisp generation slab with crisp lambda
        ;; -----------------------------------------------------------------
        (:desktop
         (%v-iso-slab canvas s 24.0f0 27.5f0 17.0f0 8.5f0 5.5f0 slate light-p)
         (%v-iso-slab canvas s 24.0f0 18.0f0 17.0f0 8.5f0 5.5f0 accent light-p)
         (%v-iso-lambda canvas s 24.0f0 18.0f0 ink))

        ;; -----------------------------------------------------------------
        ;; :CHILD — Saved child generation: cyan/accent slab + lineage spark
        ;; -----------------------------------------------------------------
        (:child
         (%v-iso-slab canvas s 24.0f0 27.5f0 17.0f0 8.5f0 5.5f0
                      (%icon-semantic-color theme :desktop surface) light-p)
         (%v-iso-slab canvas s 24.0f0 18.0f0 17.0f0 8.5f0 5.5f0 accent light-p)
         (%v-iso-lambda canvas s 24.0f0 18.0f0 ink)
         ;; Small bright lineage badge dot on upper-left vertex
         (v-fill-circle canvas (* s 9.5f0) (* s 13.5f0) (* s 3.2f0) bg)
         (v-fill-circle canvas (* s 9.5f0) (* s 13.5f0) (* s 2.2f0)
                        (%icon-semantic-color theme :herbarium surface)))

        ;; -----------------------------------------------------------------
        ;; :HERBARIUM — Signed botanical registry: faceted plinth + twin leaves
        ;; -----------------------------------------------------------------
        (:herbarium
         (let* ((base-col (%icon-semantic-color theme :os surface))
                (leaf-hi  (mix-rgba accent #xFFFFFFFF 0.22f0))
                (leaf-lo  (mix-rgba accent #x0B1018FF 0.18f0)))
           (%v-iso-slab canvas s 24.0f0 31.5f0 17.5f0 8.2f0 5.2f0 base-col light-p)
           ;; Stem shadow + crisp botanical stem
           (v-stroke-seg canvas (* s 24.0f0) (* s 30.5f0) (* s 24.0f0) (* s 14.5f0)
                         (+ sw-med (* s 1.1f0)) ink)
           (v-stroke-seg canvas (* s 24.0f0) (* s 30.0f0) (* s 24.0f0) (* s 15.0f0)
                         sw-med leaf-hi)
           ;; Left and right curved botanical leaves
           (v-fill-leaf canvas (* s 23.5f0) (* s 22.0f0) (* s 10.5f0) (* s 12.0f0) 0.44f0 leaf-lo)
           (v-fill-leaf canvas (* s 24.5f0) (* s 20.0f0) (* s 37.5f0) (* s 8.5f0) 0.44f0 accent)
           ;; Subtle midrib vein highlights
           (v-stroke-seg canvas (* s 22.5f0) (* s 21.0f0) (* s 13.5f0) (* s 14.0f0)
                         (max 0.7f0 (* s 0.9f0)) leaf-hi)
           (v-stroke-seg canvas (* s 25.5f0) (* s 19.0f0) (* s 34.5f0) (* s 11.0f0)
                         (max 0.7f0 (* s 0.9f0)) leaf-hi)
           ;; Crisp crown bud
           (v-fill-circle canvas (* s 24.0f0) (* s 11.5f0) (* s 2.2f0) leaf-hi)))

        ;; -----------------------------------------------------------------
        ;; :PACKAGE — Tier 2 Live Overlay Package: isometric parcel cube + bolt
        ;; -----------------------------------------------------------------
        (:package
         (flet ((pt (x y) (cons (* s x) (* s y))))
           (multiple-value-bind (top-c left-c right-c rim-c out-c) (%icon-facets accent light-p)
             (let ((p-top (pt 24 8)) (p-right (pt 39 16)) (p-bot (pt 24 24)) (p-left (pt 9 16))
                   (p-rb (pt 39 33)) (p-bb (pt 24 41)) (p-lb (pt 9 33))
                   (band-c (%icon-semantic-color theme :herbarium surface)))
               (v-fill-convex canvas (list p-left p-bot p-bb p-lb) left-c)
               (v-fill-convex canvas (list p-bot p-right p-rb p-bb) right-c)
               (v-fill-convex canvas (list p-top p-right p-bot p-left) top-c)
               ;; Crisp diagonal package seam ribbon across top & down right face
               (v-fill-convex canvas (list (pt 16.5 12) (pt 20.5 9.8) (pt 35.5 17.8) (pt 31.5 20))
                              (mix-rgba band-c #xFFFFFFFF 0.2f0))
               (v-fill-convex canvas (list (pt 31.5 20) (pt 35.5 17.8) (pt 35.5 26) (pt 31.5 28.2))
                              band-c)
               ;; Specular top ridge + perimeter ink
               (v-stroke-seg canvas (car p-left) (cdr p-left) (car p-top) (cdr p-top) sw-thin rim-c)
               (v-stroke-seg canvas (car p-top) (cdr p-top) (car p-right) (cdr p-right) sw-thin rim-c)
               (v-stroke-seg canvas (car p-bot) (cdr p-bot) (car p-bb) (cdr p-bb) sw-thin out-c)
               (v-stroke-poly canvas (list p-top p-right p-rb p-bb p-lb p-left) sw-thin out-c :closed t)))))

        ;; -----------------------------------------------------------------
        ;; :PACKAGE-REMOTE — Signed Herbarium package cube with emerald seal
        ;; -----------------------------------------------------------------
        (:package-remote
         (flet ((pt (x y) (cons (* s x) (* s y))))
           (let ((cube-col (%icon-semantic-color theme :herbarium surface)))
             (multiple-value-bind (top-c left-c right-c rim-c out-c) (%icon-facets cube-col light-p)
               (let ((p-top (pt 24 9)) (p-right (pt 38.5 16.5)) (p-bot (pt 24 24)) (p-left (pt 9.5 16.5))
                     (p-rb (pt 38.5 32.5)) (p-bb (pt 24 40)) (p-lb (pt 9.5 32.5)))
                 (v-fill-convex canvas (list p-left p-bot p-bb p-lb) left-c)
                 (v-fill-convex canvas (list p-bot p-right p-rb p-bb) right-c)
                 (v-fill-convex canvas (list p-top p-right p-bot p-left) top-c)
                 ;; Crisp center seal chevron on top face
                 (v-stroke-seg canvas (* s 17.5f0) (* s 16.5f0) (* s 24.0f0) (* s 13.0f0) sw-med out-c)
                 (v-stroke-seg canvas (* s 24.0f0) (* s 13.0f0) (* s 30.5f0) (* s 16.5f0) sw-med out-c)
                 (v-stroke-seg canvas (car p-left) (cdr p-left) (car p-top) (cdr p-top) sw-thin rim-c)
                 (v-stroke-seg canvas (car p-top) (cdr p-top) (car p-right) (cdr p-right) sw-thin rim-c)
                 (v-stroke-seg canvas (car p-bot) (cdr p-bot) (car p-bb) (cdr p-bb) sw-thin out-c)
                 (v-stroke-poly canvas (list p-top p-right p-rb p-bb p-lb p-left) sw-thin out-c :closed t))))))

        ;; -----------------------------------------------------------------
        ;; :FORK — Editable Working Copy: isometric code sheet + crisp stylus
        ;; -----------------------------------------------------------------
        (:fork
         (let* ((sheet-col (%icon-semantic-color theme :os surface))
                (pen-col accent)
                (pen-hi (mix-rgba pen-col #xFFFFFFFF 0.32f0)))
           (%v-iso-slab canvas s 22.0f0 27.5f0 16.0f0 8.0f0 4.5f0 sheet-col light-p)
           ;; Three clean isometric code lines on the sheet
           (v-stroke-seg canvas (* s 13.5f0) (* s 26.5f0) (* s 22.0f0) (* s 22.2f0) sw-thin ink)
           (v-stroke-seg canvas (* s 17.0f0) (* s 29.0f0) (* s 26.5f0) (* s 24.2f0) sw-thin ink)
           (v-stroke-seg canvas (* s 20.5f0) (* s 31.2f0) (* s 27.0f0) (* s 28.0f0) sw-thin ink)
           ;; Crisp angled drafting stylus (dark halo, body, highlight stripe, sharp nib)
           (v-stroke-seg canvas (* s 25.0f0) (* s 26.0f0) (* s 39.5f0) (* s 10.5f0) (* s 6.8f0) ink)
           (v-stroke-seg canvas (* s 26.2f0) (* s 24.7f0) (* s 39.0f0) (* s 11.0f0) (* s 4.6f0) pen-col)
           (v-stroke-seg canvas (* s 27.5f0) (* s 22.5f0) (* s 38.0f0) (* s 11.2f0) (* s 1.4f0) pen-hi)
           ;; Sharp triangular nib tip pointing at sheet
           (v-fill-convex canvas
                          (list (cons (* s 21.5f0) (* s 29.5f0))
                                (cons (* s 24.2f0) (* s 23.8f0))
                                (cons (* s 27.4f0) (* s 26.8f0)))
                          hi-ink)))

        ;; -----------------------------------------------------------------
        ;; :MAKE — Create Fork / Build: dashed isometric frame + crisp (+) disc
        ;; -----------------------------------------------------------------
        (:make
         (flet ((pt (x y) (cons (* s x) (* s y))))
           (let ((frame-c (mix-rgba accent fg 0.35f0)))
             (v-stroke-poly canvas (list (pt 24 14) (pt 41 23) (pt 24 32) (pt 7 23))
                            sw-med frame-c :closed t)
             (v-fill-circle canvas (* s 24.0f0) (* s 21.0f0) (* s 10.0f0)
                            (mix-rgba bg accent 0.24f0))
             (v-stroke-circle canvas (* s 24.0f0) (* s 21.0f0) (* s 10.0f0) sw-med accent)
             (v-stroke-seg canvas (* s 24.0f0) (* s 15.5f0) (* s 24.0f0) (* s 26.5f0) sw-bold fg)
             (v-stroke-seg canvas (* s 18.5f0) (* s 21.0f0) (* s 29.5f0) (* s 21.0f0) sw-bold fg))))

        ;; -----------------------------------------------------------------
        ;; :OS / :BOOT — Bootable OS Root: 3-tier hardware/kernel stack + core diamond
        ;; -----------------------------------------------------------------
        ((:os :boot)
         (%v-iso-slab canvas s 24.0f0 31.0f0 17.0f0 7.5f0 4.5f0 slate light-p)
         (%v-iso-slab canvas s 24.0f0 23.0f0 17.0f0 7.5f0 4.5f0 (mix-rgba slate accent 0.45f0) light-p)
         (%v-iso-slab canvas s 24.0f0 15.0f0 17.0f0 7.5f0 4.5f0 accent light-p)
         ;; Crisp nested core diamond on top plane
         (flet ((pt (x y) (cons (* s x) (* s y))))
           (v-stroke-poly canvas (list (pt 24 11) (pt 31.5 15) (pt 24 19) (pt 16.5 15))
                          sw-med ink :closed t)
           (v-fill-convex canvas (list (pt 24 13) (pt 27.5 15) (pt 24 17) (pt 20.5 15)) ink)))

        ;; -----------------------------------------------------------------
        ;; :POINT — Sealed Btrfs Restore Point: archival slab + crisp padlock
        ;; -----------------------------------------------------------------
        (:point
         (%v-iso-slab canvas s 21.0f0 27.0f0 16.0f0 7.8f0 5.0f0 slate light-p)
         (%v-iso-slab canvas s 21.0f0 18.5f0 16.0f0 7.8f0 5.0f0 accent light-p)
         (%v-padlock canvas s 33.5f0 26.5f0 15.0f0 12.5f0
                     (mix-rgba accent #xFFFFFFFF 0.15f0)
                     hi-ink ink bg))

        ;; -----------------------------------------------------------------
        ;; :HOME — User /home Volume: clean architectural house silhouette
        ;; -----------------------------------------------------------------
        (:home
         (let* ((wall-c (if light-p #xEFEAE0FF #xDCE4EEFF))
                (roof-c accent)
                (door-c (if light-p #x353D48FF #x263140FF)))
           ;; House body
           (v-fill-rrect canvas (* s 12.0f0) (* s 21.0f0) (* s 36.0f0) (* s 40.0f0) (* s 1.8f0) wall-c)
           (v-stroke-rrect canvas (* s 12.0f0) (* s 21.0f0) (* s 36.0f0) (* s 40.0f0) (* s 1.8f0) sw-thin ink)
           ;; Doorway
           (v-fill-rrect canvas (* s 20.2f0) (* s 28.5f0) (* s 27.8f0) (* s 40.0f0) (* s 1.4f0) door-c)
           ;; Crisp pitched roof with slight overhang
           (v-fill-convex canvas
                          (list (cons (* s 24.0f0) (* s 8.0f0))
                                (cons (* s 41.0f0) (* s 22.8f0))
                                (cons (* s 7.0f0)  (* s 22.8f0)))
                          roof-c)
           (v-stroke-poly canvas
                          (list (cons (* s 24.0f0) (* s 8.0f0))
                                (cons (* s 41.0f0) (* s 22.8f0))
                                (cons (* s 7.0f0)  (* s 22.8f0)))
                          sw-thin ink :closed t)))

        ;; -----------------------------------------------------------------
        ;; :VOLUME-STORE — /var/lib/lilac Generations Vault (stacked disks)
        ;; -----------------------------------------------------------------
        (:volume-store
         (multiple-value-bind (top-c left-c right-c rim-c out-c) (%icon-facets accent light-p)
           (declare (ignore left-c))
           (dolist (yy '(30.0f0 21.5f0 13.0f0))
             (v-fill-rrect canvas (* s 9.0f0) (* s yy) (* s 39.0f0) (* s (+ yy 7.0f0)) (* s 2.2f0)
                           (if (= yy 13.0f0) top-c right-c))
             (v-stroke-rrect canvas (* s 9.0f0) (* s yy) (* s 39.0f0) (* s (+ yy 7.0f0)) (* s 2.2f0)
                             sw-thin out-c)
             (v-fill-circle canvas (* s 14.5f0) (* s (+ yy 3.5f0)) (* s 1.4f0)
                            (if (= yy 13.0f0) out-c rim-c))
             (v-stroke-seg canvas (* s 20.0f0) (* s (+ yy 3.5f0))
                           (* s 34.0f0) (* s (+ yy 3.5f0)) sw-thin
                           (if (= yy 13.0f0) out-c rim-c)))))

        ;; -----------------------------------------------------------------
        ;; :VOLUME-BOOT — /boot EFI Partition (chip + boot chevron)
        ;; -----------------------------------------------------------------
        (:volume-boot
         (multiple-value-bind (top-c left-c right-c rim-c out-c) (%icon-facets accent light-p)
           (declare (ignore right-c rim-c))
           ;; Side pins
           (dolist (pos '(16.0f0 24.0f0 32.0f0))
             (v-stroke-seg canvas (* s pos) (* s 7.0f0) (* s pos) (* s 41.0f0) sw-med slate)
             (v-stroke-seg canvas (* s 7.0f0) (* s pos) (* s 41.0f0) (* s pos) sw-med slate))
           ;; Chip enclosure
           (v-fill-rrect canvas (* s 11.5f0) (* s 11.5f0) (* s 36.5f0) (* s 36.5f0) (* s 3.2f0) left-c)
           (v-fill-rrect canvas (* s 14.5f0) (* s 14.5f0) (* s 33.5f0) (* s 33.5f0) (* s 1.8f0) top-c)
           (v-stroke-rrect canvas (* s 11.5f0) (* s 11.5f0) (* s 36.5f0) (* s 36.5f0) (* s 3.2f0) sw-thin out-c)
           ;; Upward boot chevron
           (v-stroke-seg canvas (* s 19.0f0) (* s 27.0f0) (* s 24.0f0) (* s 20.0f0) sw-bold out-c)
           (v-stroke-seg canvas (* s 24.0f0) (* s 20.0f0) (* s 29.0f0) (* s 27.0f0) sw-bold out-c)))

        ;; -----------------------------------------------------------------
        ;; :TRANSFER-DESKTOP / :TRANSFER-REPLICA / :TRANSFER-SOURCE
        ;; -----------------------------------------------------------------
        (:transfer-desktop
         (%v-iso-slab canvas s 20.0f0 27.0f0 14.5f0 7.2f0 4.8f0 accent light-p)
         (%v-iso-lambda canvas s 20.0f0 27.0f0 ink)
         ;; Clean outgoing upward-right send arrow
         (let ((arr-c (theme-semantic-fg theme :ok :surface surface)))
           (v-stroke-seg canvas (* s 25.0f0) (* s 20.0f0) (* s 38.0f0) (* s 9.5f0) sw-bold arr-c)
           (v-stroke-seg canvas (* s 30.0f0) (* s 9.5f0) (* s 38.0f0) (* s 9.5f0) sw-bold arr-c)
           (v-stroke-seg canvas (* s 38.0f0) (* s 9.5f0) (* s 38.0f0) (* s 17.5f0) sw-bold arr-c)))

        (:transfer-replica
         (%v-iso-slab canvas s 20.0f0 28.0f0 15.0f0 7.5f0 4.8f0 slate light-p)
         (%v-iso-slab canvas s 20.0f0 19.5f0 15.0f0 7.5f0 4.8f0 accent light-p)
         (%v-padlock canvas s 33.5f0 26.0f0 15.0f0 12.5f0
                     (mix-rgba accent #xFFFFFFFF 0.15f0) hi-ink ink bg))

        (:transfer-source
         ;; Two crisp side-by-side comparison panes with diff bars
         (let ((left-c (mix-rgba bg fg 0.14f0))
               (add-c (theme-semantic-fg theme :ok :surface surface))
               (del-c (theme-semantic-fg theme :err :surface surface)))
           (v-fill-rrect canvas (* s 7.0f0) (* s 10.0f0) (* s 22.5f0) (* s 38.0f0) (* s 2.2f0) left-c)
           (v-fill-rrect canvas (* s 25.5f0) (* s 10.0f0) (* s 41.0f0) (* s 38.0f0) (* s 2.2f0) left-c)
           (v-stroke-rrect canvas (* s 7.0f0) (* s 10.0f0) (* s 22.5f0) (* s 38.0f0) (* s 2.2f0) sw-thin accent)
           (v-stroke-rrect canvas (* s 25.5f0) (* s 10.0f0) (* s 41.0f0) (* s 38.0f0) (* s 2.2f0) sw-thin accent)
           (v-stroke-seg canvas (* s 10.5f0) (* s 17.0f0) (* s 19.0f0) (* s 17.0f0) sw-med fg)
           (v-stroke-seg canvas (* s 10.5f0) (* s 23.5f0) (* s 18.0f0) (* s 23.5f0) sw-med del-c)
           (v-stroke-seg canvas (* s 10.5f0) (* s 30.0f0) (* s 19.0f0) (* s 30.0f0) sw-med fg)
           (v-stroke-seg canvas (* s 29.0f0) (* s 17.0f0) (* s 37.5f0) (* s 17.0f0) sw-med fg)
           (v-stroke-seg canvas (* s 29.0f0) (* s 23.5f0) (* s 37.0f0) (* s 23.5f0) sw-med add-c)
           (v-stroke-seg canvas (* s 29.0f0) (* s 30.0f0) (* s 36.0f0) (* s 30.0f0) sw-med add-c)))

        ;; -----------------------------------------------------------------
        ;; Status Strip & Activity Semantic Glyphs
        ;; -----------------------------------------------------------------
        (:status-desktop
         ;; Sleek workstation monitor with stand
         (v-stroke-rrect canvas (* s 7.0f0) (* s 9.0f0) (* s 41.0f0) (* s 33.0f0) (* s 3.2f0) sw-bold accent)
         (v-stroke-seg canvas (* s 24.0f0) (* s 33.0f0) (* s 24.0f0) (* s 40.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 15.0f0) (* s 40.0f0) (* s 33.0f0) (* s 40.0f0) sw-bold accent)
         ;; Tiny crisp screen bar
         (v-stroke-seg canvas (* s 13.5f0) (* s 18.0f0) (* s 25.0f0) (* s 18.0f0) sw-med accent)
         (v-stroke-seg canvas (* s 13.5f0) (* s 24.0f0) (* s 32.0f0) (* s 24.0f0) sw-thin (mix-rgba accent bg 0.45f0)))

        (:status-os
         ;; Crisp twin OS blades with status dots
         (v-stroke-rrect canvas (* s 7.0f0) (* s 9.0f0) (* s 41.0f0) (* s 22.0f0) (* s 2.6f0) sw-bold accent)
         (v-stroke-rrect canvas (* s 7.0f0) (* s 26.0f0) (* s 41.0f0) (* s 39.0f0) (* s 2.6f0) sw-bold accent)
         (v-fill-circle canvas (* s 14.5f0) (* s 15.5f0) (* s 2.4f0) accent)
         (v-fill-circle canvas (* s 14.5f0) (* s 32.5f0) (* s 2.4f0) accent)
         (v-stroke-seg canvas (* s 21.5f0) (* s 15.5f0) (* s 35.0f0) (* s 15.5f0) sw-med accent)
         (v-stroke-seg canvas (* s 21.5f0) (* s 32.5f0) (* s 35.0f0) (* s 32.5f0) sw-med accent))

        (:status-next
         ;; Crisp circular next-state arrow
         (v-stroke-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 17.0f0) sw-med (mix-rgba accent bg 0.45f0))
         (v-stroke-seg canvas (* s 14.0f0) (* s 24.0f0) (* s 33.0f0) (* s 24.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 25.0f0) (* s 16.0f0) (* s 33.5f0) (* s 24.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 25.0f0) (* s 32.0f0) (* s 33.5f0) (* s 24.0f0) sw-bold accent))

        (:status-trial
         ;; Crisp amber trial ring with inner forward arrow
         (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 17.5f0) (mix-rgba bg accent 0.22f0))
         (v-stroke-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 17.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 15.0f0) (* s 24.0f0) (* s 32.5f0) (* s 24.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 25.0f0) (* s 16.5f0) (* s 33.0f0) (* s 24.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 25.0f0) (* s 31.5f0) (* s 33.0f0) (* s 24.0f0) sw-bold accent))

        (:check-badge
         ;; Smooth known-good seal badge
         (let ((ok-c (theme-semantic-fg theme :ok :surface surface)))
           (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 22.0f0) bg)
           (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 18.0f0) ok-c)
           (v-stroke-seg canvas (* s 15.0f0) (* s 24.5f0) (* s 21.5f0) (* s 31.0f0) (* s 4.4f0) bg)
           (v-stroke-seg canvas (* s 21.5f0) (* s 31.0f0) (* s 33.5f0) (* s 17.5f0) (* s 4.4f0) bg)))

        (:event-ok
         (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 15.5f0) (mix-rgba bg accent 0.20f0))
         (v-stroke-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 15.5f0) sw-med accent)
         (v-stroke-seg canvas (* s 16.5f0) (* s 24.5f0) (* s 22.0f0) (* s 30.0f0) sw-bold accent)
         (v-stroke-seg canvas (* s 22.0f0) (* s 30.0f0) (* s 32.0f0) (* s 18.5f0) sw-bold accent))

        (:event-warn
         (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 15.5f0) (mix-rgba bg accent 0.20f0))
         (v-stroke-arc canvas (* s 24.0f0) (* s 24.0f0) (* s 15.5f0) -0.8f0 3.9f0 sw-bold accent)
         (v-fill-circle canvas (* s 24.0f0) (* s 24.0f0) (* s 3.2f0) accent))

        (:event-err
         (let ((p1 (cons (* s 24.0f0) (* s 9.5f0)))
               (p2 (cons (* s 40.0f0) (* s 37.5f0)))
               (p3 (cons (* s 8.0f0)  (* s 37.5f0))))
           (v-fill-convex canvas (list p1 p2 p3) (mix-rgba bg accent 0.22f0))
           (v-stroke-poly canvas (list p1 p2 p3) sw-med accent :closed t)
           (v-stroke-seg canvas (* s 24.0f0) (* s 18.5f0) (* s 24.0f0) (* s 28.0f0) sw-bold accent)
           (v-fill-circle canvas (* s 24.0f0) (* s 33.0f0) (* s 2.1f0) accent)))

        (:arrow-right
         (v-fill-convex canvas
                        (list (cons (* s 12.0f0) (* s 9.0f0))
                              (cons (* s 39.0f0) (* s 24.0f0))
                              (cons (* s 12.0f0) (* s 39.0f0))
                              (cons (* s 19.0f0) (* s 24.0f0)))
                        accent))

        (:arrow-left
         (v-fill-convex canvas
                        (list (cons (* s 36.0f0) (* s 9.0f0))
                              (cons (* s 9.0f0)  (* s 24.0f0))
                              (cons (* s 36.0f0) (* s 39.0f0))
                              (cons (* s 29.0f0) (* s 24.0f0)))
                        accent))

        (otherwise
         (%v-iso-slab canvas s 24.0f0 24.0f0 16.0f0 8.0f0 5.0f0 accent light-p))))))

;;; ---------------------------------------------------------------------------
;;; 5. Zero-Alloc Physical-Pixel Blit & Public Drawing Helpers
;;; ---------------------------------------------------------------------------

(defun %blit-sprite (dst sprite cx cy)
  "Blit physical-pixel SPRITE centered at logical (CX, CY) onto DST with 0 B GC."
  (declare (type rgba-canvas dst sprite) (type fixnum cx cy)
           (optimize (speed 3) (safety 1)))
  (let* ((sfp (canvas-scale-fp dst))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (sw (the fixnum (canvas-width sprite)))
         (sh (the fixnum (canvas-height sprite)))
         (pcx (if hi-p (canvas-scale-px cx sfp) cx))
         (pcy (if hi-p (canvas-scale-px cy sfp) cy))
         (dx (the fixnum (- pcx (ash sw -1))))
         (dy (the fixnum (- pcy (ash sh -1))))
         (dst-sap (canvas-sap dst))
         (src-sap (canvas-sap sprite))
         (stride (the fixnum (canvas-pixel-width dst))))
    (declare (type fixnum sw sh pcx pcy dx dy stride)
             (type (unsigned-byte 32) sfp))
    (multiple-value-bind (left top right bottom)
        (if hi-p
            (generix.canvas::%physical-clip-bounds dst)
            (generix.canvas::%clip-bounds dst))
      (declare (type fixnum left top right bottom))
      (let ((y0 (max top dy))
            (y1 (min bottom (the fixnum (+ dy sh))))
            (x0 (max left dx))
            (x1 (min right (the fixnum (+ dx sw)))))
        (declare (type fixnum y0 y1 x0 x1))
        (when (and (< y0 y1) (< x0 x1))
          (loop for py fixnum from y0 below y1
                for src-row fixnum = (the fixnum (* (the fixnum (- py dy)) sw))
                for dst-row fixnum = (the fixnum (* py stride)) do
                  (loop for px fixnum from x0 below x1
                        for color of-type (unsigned-byte 32) =
                          (sb-sys:sap-ref-32 src-sap
                                             (the fixnum (ash (the fixnum (+ src-row (the fixnum (- px dx)))) 2)))
                        unless (zerop (ldb (byte 8 24) color)) do
                          (let ((dest (the fixnum (ash (the fixnum (+ dst-row px)) 2))))
                            (setf (sb-sys:sap-ref-32 dst-sap dest)
                                  (generix.canvas::pixel-over color (sb-sys:sap-ref-32 dst-sap dest) 255))))))))))

(defun draw-epoch-icon (canvas theme kind cx cy &key (size 48) (surface :well) (accent 0))
  "Draw a HiDPI-native anti-aliased Epoch vector icon centered at logical (CX, CY).
Caches physical-pixel sprites per (KIND, SIZE, SCALE-FP, THEME-GEN, SURFACE, ACCENT)
for 0 B steady-state render allocation."
  (declare (type rgba-canvas canvas) (type symbol kind surface)
           (type fixnum cx cy size) (type (unsigned-byte 32) accent))
  (let* ((sfp (canvas-scale-fp canvas))
         (tgen (theme-generation))
         (sprite (%lookup-sprite kind size sfp tgen surface accent)))
    (unless sprite
      (%purge-stale-sprites tgen)
      (let* ((pw (max 8 (canvas-scale-px size sfp)))
             (buf (make-rgba-canvas pw pw)))
        ;; Initialize sprite buffer transparent (0x00000000)
        (let ((sap (canvas-sap buf))
              (total (* pw pw)))
          (dotimes (i total)
            (setf (sb-sys:sap-ref-32 sap (ash i 2)) 0)))
        (%render-vector-icon buf theme kind surface accent)
        (setf sprite (%store-sprite kind size sfp tgen surface accent buf))))
    (%blit-sprite canvas sprite cx cy)
    nil))

(defun draw-aa-pill (canvas theme x y w h label fg-rgba bg-rgba &key (font :mono-small) (dot-p nil) (border-rgba 0))
  "Draw a crisp status pill/chip at (X, Y, W, H) with 0 B heap allocation."
  (declare (ignore theme))
  (when (and (> w 4) (> h 4))
    (let ((bcol (if (plusp border-rgba) border-rgba (mix-rgba bg-rgba fg-rgba 0.35f0))))
      (canvas-fill-rect canvas x y w h bg-rgba)
      (canvas-stroke-rect canvas x y w h 1 bcol)
      (let ((tx (+ x (if dot-p 15 8)))
            (ty (+ y (max 1 (floor (- h 12) 2)))))
        (when dot-p
          (canvas-fill-disc canvas (+ x 8) (+ y (floor h 2)) 2 fg-rgba))
        (with-widget-clip (canvas (+ x 2) (+ y 1) (max 0 (- w 4)) (max 0 (- h 2)))
          (canvas-draw-text canvas label tx ty fg-rgba :font font))))))
