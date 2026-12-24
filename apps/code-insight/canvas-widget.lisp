;;;; Zero-allocation cached Isometric Architecture Map widget (UI-INSIGHT-MAP).
;;;; Renders deterministic 2:1 isometric subsystem pads, shaded module prisms,
;;;; on-demand curved incoming/outgoing/cycle dependency arcs, and labels into
;;;; a cached offscreen BGRA canvas so steady-state ui-render allocates 0 B.

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Fast Scanline Convex Quad Rasterizer (Directly into Offscreen Canvas)
;;; ---------------------------------------------------------------------------

(defun %rgba-scale (rgba factor)
  "Scale RGB channels of packed #xRRGGBBAA RGBA by single-float FACTOR, preserving alpha."
  (let* ((r (min 255 (max 0 (round (* (ldb (byte 8 24) rgba) factor)))))
         (g (min 255 (max 0 (round (* (ldb (byte 8 16) rgba) factor)))))
         (b (min 255 (max 0 (round (* (ldb (byte 8 8) rgba) factor)))))
         (a (ldb (byte 8 0) rgba)))
    (logior (ash r 24) (ash g 16) (ash b 8) a)))

(defun %fill-convex-quad (canvas x0 y0 x1 y1 x2 y2 x3 y3 rgba)
  "Fill a 4-vertex convex polygon onto CANVAS using horizontal 1px scanline spans."
  (let* ((cw (canvas-width canvas))
         (ch (canvas-height canvas))
         (miny (max 0 (min y0 y1 y2 y3)))
         (maxy (min (1- ch) (max y0 y1 y2 y3))))
    (when (> miny maxy) (return-from %fill-convex-quad nil))
    (let ((xs (make-array 4 :element-type 'fixnum :initial-contents (list x0 x1 x2 x3)))
          (ys (make-array 4 :element-type 'fixnum :initial-contents (list y0 y1 y2 y3))))
      (declare (dynamic-extent xs ys))
      (loop for y fixnum from miny to maxy do
        (let ((xmin cw)
              (xmax -1))
          (dotimes (i 4)
            (let* ((j (mod (1+ i) 4))
                   (ay (aref ys i))
                   (by (aref ys j)))
              (when (or (and (<= ay y) (> by y))
                        (and (<= by y) (> ay y)))
                (let* ((ax (aref xs i))
                       (bx (aref xs j))
                       (ix (+ ax (truncate (* (- y ay) (- bx ax)) (- by ay)))))
                  (when (< ix xmin) (setf xmin ix))
                  (when (> ix xmax) (setf xmax ix))))))
          (let ((sx0 (max 0 xmin))
                (sx1 (min (1- cw) xmax)))
            (when (<= sx0 sx1)
              (canvas-fill-rect canvas sx0 y (1+ (- sx1 sx0)) 1 rgba))))))))

(defun %stroke-quad (canvas x0 y0 x1 y1 x2 y2 x3 y3 rgba &key (thickness 1))
  (canvas-draw-line canvas x0 y0 x1 y1 rgba :thickness thickness)
  (canvas-draw-line canvas x1 y1 x2 y2 rgba :thickness thickness)
  (canvas-draw-line canvas x2 y2 x3 y3 rgba :thickness thickness)
  (canvas-draw-line canvas x3 y3 x0 y0 rgba :thickness thickness))

(defun %draw-quad-bezier (canvas x0 y0 mx my x1 y1 rgba &key (thickness 2) dashed-p)
  "Draw a smooth quadratic Bezier arc in 12 integer segments."
  (let ((px x0) (py y0))
    (loop for step from 1 to 12
          for tt = (/ (float step 1.0f0) 12.0f0)
          for u = (- 1.0f0 tt)
          for nx = (round (+ (* u u x0) (* 2.0f0 u tt mx) (* tt tt x1)))
          for ny = (round (+ (* u u y0) (* 2.0f0 u tt my) (* tt tt y1)))
          do (when (or (not dashed-p) (oddp step))
               (canvas-draw-line canvas px py nx ny rgba :thickness thickness))
             (setf px nx py ny))))

(defun %point-in-poly-p (px py xs ys n)
  (let ((inside nil))
    (loop for i from 0 below n
          for j = (if (zerop i) (1- n) (1- i))
          for xi = (aref xs i) for yi = (aref ys i)
          for xj = (aref xs j) for yj = (aref ys j)
          do (when (and (not (eq (> yi py) (> yj py)))
                        (< px (+ xi (/ (* (- xj xi) (- py yi))
                                       (let ((dy (- yj yi))) (if (zerop dy) 1 dy))))))
               (setf inside (not inside))))
    inside))

;;; ---------------------------------------------------------------------------
;;; 2. UI-INSIGHT-MAP Widget Class
;;; ---------------------------------------------------------------------------

(defstruct %hit-entry
  (kind :module :type keyword)
  (id "" :type string)
  (xs (make-array 6 :element-type 'fixnum :initial-element 0))
  (ys (make-array 6 :element-type 'fixnum :initial-element 0)))

(defclass ui-insight-map (ui-node)
  ((graph :initarg :graph :initform nil :accessor insight-map-graph)
   (overlay :initarg :overlay :initform :layers :accessor insight-map-overlay)
   (selected-id :initarg :selected-id :initform nil :accessor insight-map-selected-id)
   (hover-id :initform nil :accessor insight-map-hover-id)
   (diff-slice :initform :all :accessor insight-map-diff-slice)
   (highlight-ids :initform nil :accessor insight-map-highlight-ids)
   (rotation :initform 0 :accessor insight-map-rotation)
   (zoom :initform 0.72f0 :accessor insight-map-zoom)
   (cam-x :initform 0.0f0 :accessor %map-cam-x)
   (cam-y :initform 40.0f0 :accessor %map-cam-y)
   (show-tests-p :initform t :accessor insight-map-show-tests-p)
   (show-flow-p :initform nil :accessor insight-map-show-flow-p)
   (dirty-p :initform t :accessor insight-map-dirty-p)
   (cache-canvas :initform nil :accessor %map-cache-canvas)
   (cache-w :initform 0 :accessor %map-cache-w)
   (cache-h :initform 0 :accessor %map-cache-h)
   (cache-theme :initform nil :accessor %map-cache-theme)
   (hit-list :initform nil :accessor %map-hit-list)
   ;; Pointer drag / click tracking
   (dragging-p :initform nil :accessor %map-dragging-p)
   (moved-p :initform nil :accessor %map-moved-p)
   (drag-x :initform 0 :accessor %map-drag-x)
   (drag-y :initform 0 :accessor %map-drag-y)
   (last-click-id :initform nil :accessor %map-last-click-id)
   (last-click-ms :initform 0 :accessor %map-last-click-ms)
   ;; Callbacks
   (on-select :initarg :on-select :initform nil :accessor %map-on-select)
   (on-activate :initarg :on-activate :initform nil :accessor %map-on-activate)
   (on-toggle-focus :initarg :on-toggle-focus :initform nil :accessor %map-on-toggle-focus))
  (:default-initargs :id :insight-map :focusable-p t :min-w 300 :min-h 200 :weight 1)
  (:documentation "Interactive zero-alloc cached isometric Architecture Map canvas widget."))

(defun make-insight-map (&key graph on-select on-activate on-toggle-focus)
  "Construct a UI-INSIGHT-MAP widget displaying GRAPH."
  (make-instance 'ui-insight-map
                 :graph graph
                 :on-select on-select
                 :on-activate on-activate
                 :on-toggle-focus on-toggle-focus))

(defun insight-map-invalidate (map)
  "Mark MAP's offscreen cached canvas dirty and request a widget repaint."
  (setf (insight-map-dirty-p map) t)
  (ui-invalidate map)
  map)

(defun insight-map-fit (map)
  "Reset MAP camera pan and zoom to frame the full architecture diamond cleanly."
  (let* ((w (max 400 (ui-w map)))
         (h (max 300 (ui-h map)))
         (zx (/ (float w 1.0f0) 1520.0f0))
         (zy (/ (float h 1.0f0) 800.0f0)))
    (setf (%map-cam-x map) 28.0f0
          (%map-cam-y map) 38.0f0
          (insight-map-zoom map) (max 0.40f0 (min 1.10f0 (min zx zy))))
    (insight-map-invalidate map)))

(defun insight-map-rotate (map &optional (delta 1))
  "Rotate MAP's isometric projection by DELTA * 90 degrees."
  (setf (insight-map-rotation map) (mod (+ (insight-map-rotation map) delta) 4))
  (insight-map-invalidate map))

(defun insight-map-set-graph (map graph)
  "Attach GRAPH to MAP, recompute layout, fit camera, and invalidate cache."
  (setf (insight-map-graph map) graph
        (insight-map-highlight-ids map) nil)
  (when graph
    (compute-architecture-layout graph :show-tests-p (insight-map-show-tests-p map)))
  (insight-map-fit map))

(defun insight-map-select (map module-id &key notify-p)
  "Select MODULE-ID in MAP, redrawing on-demand dependency arcs."
  (unless (equal (insight-map-selected-id map) module-id)
    (setf (insight-map-selected-id map) module-id)
    (insight-map-invalidate map))
  (when (and notify-p (%map-on-select map))
    (funcall (%map-on-select map) module-id))
  module-id)

;;; ---------------------------------------------------------------------------
;;; 3. Isometric Projection & Theme-Aware Overlay Palette
;;; ---------------------------------------------------------------------------

(defun %rot-world (map wx wy)
  (let* ((g (insight-map-graph map))
         (half (* 0.5f0 (if g (insight-graph-world-size g) 132.0f0)))
         (cx (- wx half))
         (cy (- wy half)))
    (case (insight-map-rotation map)
      (1 (values (- cy) cx))
      (2 (values (- cx) (- cy)))
      (3 (values cy (- cx)))
      (t (values cx cy)))))

(defun %iso-project (map wx wy wz cw ch)
  (multiple-value-bind (rx ry) (%rot-world map wx wy)
    (let* ((z (insight-map-zoom map))
           (scale (* 5.4f0 z))
           (sx (round (+ (* (- rx ry) scale) (* 0.5f0 cw) (%map-cam-x map))))
           (sy (round (+ (* (+ rx ry) 0.5f0 scale) (- (* wz 2.8f0 z)) (* 0.5f0 ch) (%map-cam-y map)))))
      (values sx sy))))

(defun insight-map-center-on (map module-id)
  "Center MAP's camera smoothly on MODULE-ID."
  (let* ((g (insight-map-graph map))
         (m (and g (find-insight-module g module-id))))
    (when (and m (plusp (insight-module-ww m)))
      (let* ((cx (+ (insight-module-wx m) (* 0.5f0 (insight-module-ww m))))
             (cy (+ (insight-module-wy m) (* 0.5f0 (insight-module-wh m))))
             (z (max 0.85f0 (insight-map-zoom map)))
             (scale (* 5.4f0 z)))
        (multiple-value-bind (rx ry) (%rot-world map cx cy)
          (setf (insight-map-zoom map) z
                (%map-cam-x map) (- (* (- rx ry) scale))
                (%map-cam-y map) (+ 22.0f0 (- (* (+ rx ry) 0.5f0 scale))))
          (insight-map-invalidate map))))))

(defun %module-prism-colors (map m theme diff-set)
  "Resolve theme-aware (VALUES TOP LEFT RIGHT STROKE LIT-P BEACON-RGBA DIM-P)."
  (let* ((accent (theme-semantic-fg theme :accent :surface :well))
         (ok     (theme-semantic-fg theme :ok :surface :well))
         (warn   (theme-semantic-fg theme :warn :surface :well))
         (err    (theme-semantic-fg theme :err :surface :well))
         (kw     (theme-semantic-fg theme :kw :surface :well))
         (defc   (theme-semantic-fg theme :def :surface :well))
         (muted  (theme-semantic-fg theme :muted :surface :well))
         (well   (theme-well-base theme))
         (ov     (insight-map-overlay map))
         (base   muted)
         (lit-p  nil)
         (beacon nil)
         (dim-p  nil))
    (case ov
      (:layers
       (setf base (case (insight-module-role m)
                    (:core (mix-rgba defc (theme-semantic-fg theme :str :surface :well) 0.25f0))
                    (:app accent)
                    (:studio (mix-rgba kw accent 0.42f0))
                    (:hal warn)
                    (:test ok)
                    (t muted))
             lit-p (member (insight-module-live-state m) '(:loaded :redefined))
             beacon (when (eq (insight-module-live-state m) :redefined) warn)))
      (:churn
       (let ((c7 (insight-module-commits-7d m)))
         (setf base (cond ((>= c7 12) err)
                          ((>= c7 5) warn)
                          ((>= c7 1) (mix-rgba warn defc 0.45f0))
                          ((plusp (insight-module-commits-30d m)) (mix-rgba defc well 0.45f0))
                          (t (mix-rgba muted well 0.55f0)))
               beacon (when (>= c7 6) warn))))
      (:live
       (case (insight-module-live-state m)
         (:redefined (setf base warn lit-p t beacon warn))
         (:loaded    (setf base ok lit-p t))
         (:tier2     (setf base defc lit-p t))
         (t          (setf base (mix-rgba muted well 0.62f0)))))
      (:coupling
       (let ((score (+ (* 1.4f0 (insight-module-fan-in m)) (insight-module-fan-out m))))
         (cond
           ((or (insight-module-cycle-p m) (plusp (length (insight-module-boundary-warn m))))
            (setf base err beacon err))
           ((>= score 18.0f0) (setf base warn beacon warn))
           ((>= score 8.0f0)  (setf base defc))
           (t                 (setf base (mix-rgba muted well 0.52f0))))))
      (:docs
       (cond
         ((plusp (length (insight-module-handbook-topic m))) (setf base ok lit-p t))
         ((> (length (insight-module-doc m)) 12)              (setf base defc))
         (t                                                   (setf base (mix-rgba err well 0.48f0))))))
    ;; Highlight / Diff Blast Radius dimming
    (let ((hl (insight-map-highlight-ids map)))
      (cond
        ((and hl (hash-table-p hl))
         (if (gethash (insight-module-id m) hl)
             (setf beacon warn lit-p t)
             (setf dim-p t)))
        ((and diff-set (hash-table-p diff-set))
         (if (gethash (insight-module-id m) diff-set)
             (setf beacon warn lit-p t)
             (setf dim-p t)))))
    (let* ((eff (if dim-p (mix-rgba base well 0.72f0) base))
           (light-bg-p (theme-chrome-light-p theme))
           (top   (%rgba-scale eff (if light-bg-p 1.08f0 1.15f0)))
           (left  (%rgba-scale eff 0.84f0))
           (right (%rgba-scale eff 0.62f0))
           (stroke (if dim-p (mix-rgba well muted 0.25f0) (theme-hairline theme))))
      (values top left right stroke (and lit-p (not dim-p)) (unless dim-p beacon) dim-p))))

;;; ---------------------------------------------------------------------------
;;; 4. Cached Offscreen Isometric Renderer
;;; ---------------------------------------------------------------------------

(defun %draw-iso-prism (map canvas wx wy ww wh z0 z1 cw ch top left right stroke
                        &key selected-p hovered-p lit-p windows-p record-kind record-id)
  (multiple-value-bind (b0x b0y) (%iso-project map wx wy z0 cw ch)
    (multiple-value-bind (b1x b1y) (%iso-project map (+ wx ww) wy z0 cw ch)
      (multiple-value-bind (b2x b2y) (%iso-project map (+ wx ww) (+ wy wh) z0 cw ch)
        (multiple-value-bind (b3x b3y) (%iso-project map wx (+ wy wh) z0 cw ch)
          (multiple-value-bind (t0x t0y) (%iso-project map wx wy z1 cw ch)
            (multiple-value-bind (t1x t1y) (%iso-project map (+ wx ww) wy z1 cw ch)
              (multiple-value-bind (t2x t2y) (%iso-project map (+ wx ww) (+ wy wh) z1 cw ch)
                (multiple-value-bind (t3x t3y) (%iso-project map wx (+ wy wh) z1 cw ch)
                  (let* ((bx (vector b0x b1x b2x b3x))
                         (by (vector b0y b1y b2y b3y))
                         (tx (vector t0x t1x t2x t3x))
                         (ty (vector t0y t1y t2y t3y))
                         (fi 0))
                    ;; Front-most corner = highest screen Y
                    (dotimes (i 4)
                      (when (> (svref by i) (svref by fi)) (setf fi i)))
                    (let* ((pi1 (mod (+ fi 3) 4))
                           (ni1 (mod (+ fi 1) 4))
                           (bi  (mod (+ fi 2) 4))
                           (li  (if (< (svref bx pi1) (svref bx ni1)) pi1 ni1))
                           (ri  (if (= li pi1) ni1 pi1)))
                      ;; Left visible wall
                      (%fill-convex-quad canvas
                                         (svref bx li) (svref by li)
                                         (svref bx fi) (svref by fi)
                                         (svref tx fi) (svref ty fi)
                                         (svref tx li) (svref ty li)
                                         left)
                      ;; Right visible wall
                      (%fill-convex-quad canvas
                                         (svref bx fi) (svref by fi)
                                         (svref bx ri) (svref by ri)
                                         (svref tx ri) (svref ty ri)
                                         (svref tx fi) (svref ty fi)
                                         right)
                      ;; Subtle horizontal floor strips for tall live modules
                      (when (and windows-p (> (- z1 z0) 3.0f0) (>= (insight-map-zoom map) 0.58f0))
                        (let ((rows (min 5 (floor (- z1 z0) 3.2f0)))
                              (wcol (if lit-p #xFFE890CC #xFFFFFF24)))
                          (loop for r from 1 to rows
                                for frac = (/ (float r 1.0f0) (float (1+ rows) 1.0f0))
                                for lwx = (round (+ (svref bx li) (* (- (svref tx li) (svref bx li)) frac)))
                                for lwy = (round (+ (svref by li) (* (- (svref ty li) (svref by li)) frac)))
                                for fwx = (round (+ (svref bx fi) (* (- (svref tx fi) (svref bx fi)) frac)))
                                for fwy = (round (+ (svref by fi) (* (- (svref ty fi) (svref by fi)) frac)))
                                for rwx = (round (+ (svref bx ri) (* (- (svref tx ri) (svref bx ri)) frac)))
                                for rwy = (round (+ (svref by ri) (* (- (svref ty ri) (svref by ri)) frac)))
                                do (canvas-draw-line canvas lwx lwy fwx fwy wcol :thickness 1)
                                   (canvas-draw-line canvas fwx fwy rwx rwy wcol :thickness 1))))
                      ;; Roof face
                      (%fill-convex-quad canvas
                                         (svref tx bi) (svref ty bi)
                                         (svref tx ri) (svref ty ri)
                                         (svref tx fi) (svref ty fi)
                                         (svref tx li) (svref ty li)
                                         top)
                      ;; Outline
                      (let ((outline (cond (selected-p #xFFFFFFFF)
                                           (hovered-p  #x55E0F0FF)
                                           (t stroke)))
                            (thick (if selected-p 2 1)))
                        (%stroke-quad canvas
                                      (svref tx bi) (svref ty bi)
                                      (svref tx ri) (svref ty ri)
                                      (svref tx fi) (svref ty fi)
                                      (svref tx li) (svref ty li)
                                      outline :thickness thick))
                      ;; Record hit hull
                      (when record-id
                        (let ((h (make-%hit-entry :kind record-kind :id record-id)))
                          (setf (aref (%hit-entry-xs h) 0) (svref tx bi)
                                (aref (%hit-entry-ys h) 0) (svref ty bi)
                                (aref (%hit-entry-xs h) 1) (svref tx ri)
                                (aref (%hit-entry-ys h) 1) (svref ty ri)
                                (aref (%hit-entry-xs h) 2) (svref bx ri)
                                (aref (%hit-entry-ys h) 2) (svref by ri)
                                (aref (%hit-entry-xs h) 3) (svref bx fi)
                                (aref (%hit-entry-ys h) 3) (svref by fi)
                                (aref (%hit-entry-xs h) 4) (svref bx li)
                                (aref (%hit-entry-ys h) 4) (svref by li)
                                (aref (%hit-entry-xs h) 5) (svref tx li)
                                (aref (%hit-entry-ys h) 5) (svref ty li))
                          (push h (%map-hit-list map)))))))))))))))

(defun %rebuild-map-cache (map theme w h)
  "Render the isometric architecture map into MAP's offscreen cache canvas."
  (when (or (<= w 4) (<= h 4)) (return-from %rebuild-map-cache nil))
  (when (or (null (%map-cache-canvas map))
            (/= (%map-cache-w map) w)
            (/= (%map-cache-h map) h))
    (when (%map-cache-canvas map)
      (ignore-errors (destroy-rgba-canvas (%map-cache-canvas map))))
    (setf (%map-cache-canvas map) (make-rgba-canvas w h)
          (%map-cache-w map) w
          (%map-cache-h map) h))
  (let* ((c (%map-cache-canvas map))
         (g (insight-map-graph map))
         (bg (theme-well-base theme))
         (grid-col (mix-rgba (theme-hairline theme) bg 0.65f0))
         (pad-top (theme-well-dim-bg theme))
         (pad-left (%rgba-scale pad-top 0.84f0))
         (pad-right (%rgba-scale pad-top 0.66f0))
         (fg (theme-well-fg theme))
         (in-col (theme-semantic-fg theme :def :surface :well))
         (out-col (theme-semantic-fg theme :warn :surface :well))
         (err-col (theme-semantic-fg theme :err :surface :well)))
    (setf (%map-hit-list map) nil)
    (canvas-clear c bg)
    (unless g
      (canvas-draw-text c "No repository loaded. Select a repo or Refresh." 20 (floor h 2) fg :font :ui)
      (setf (insight-map-dirty-p map) nil
            (%map-cache-theme map) theme)
      (return-from %rebuild-map-cache c))
    ;; Ground grid
    (let ((ws (insight-graph-world-size g)))
      (loop for v from 0.0f0 to ws by 12.0f0 do
        (multiple-value-bind (ax ay) (%iso-project map v 0.0f0 0.0f0 w h)
          (multiple-value-bind (bx by) (%iso-project map v ws 0.0f0 w h)
            (canvas-draw-line c ax ay bx by grid-col :thickness 1)))
        (multiple-value-bind (cx cy) (%iso-project map 0.0f0 v 0.0f0 w h)
          (multiple-value-bind (dx dy) (%iso-project map ws v 0.0f0 w h)
            (canvas-draw-line c cx cy dx dy grid-col :thickness 1)))))
    ;; Subsystem pads sorted back-to-front
    (let* ((subs (remove-if-not (lambda (s) (plusp (insight-subsystem-ww s)))
                                (insight-graph-subsystems g)))
           (sorted-subs
             (sort (copy-list subs) #'<
                   :key (lambda (s)
                          (multiple-value-bind (rx ry)
                              (%rot-world map (+ (insight-subsystem-wx s) (* 0.5f0 (insight-subsystem-ww s)))
                                          (+ (insight-subsystem-wy s) (* 0.5f0 (insight-subsystem-wh s))))
                            (+ rx ry))))))
      (dolist (s sorted-subs)
        (%draw-iso-prism map c
                         (insight-subsystem-wx s) (insight-subsystem-wy s)
                         (insight-subsystem-ww s) (insight-subsystem-wh s)
                         0.0f0 1.0f0 w h
                         pad-top pad-left pad-right (theme-hairline theme)
                         :record-kind :subsystem :record-id (insight-subsystem-id s))))
    ;; Optional Subsystem Flow overlay
    (when (insight-map-show-flow-p map)
      (let ((flow (make-hash-table :test #'equal)))
        (dolist (e (insight-graph-edges g))
          (let ((sm (find-insight-module g (insight-edge-source e)))
                (tm (find-insight-module g (insight-edge-target e))))
            (when (and sm tm (plusp (insight-module-ww sm)) (plusp (insight-module-ww tm))
                       (not (string= (insight-module-subsystem sm) (insight-module-subsystem tm))))
              (incf (gethash (cons (insight-module-subsystem sm) (insight-module-subsystem tm)) flow 0)))))
        (maphash (lambda (pair cnt)
                   (when (>= cnt 2)
                     (let ((sa (find-insight-subsystem g (car pair)))
                           (sb (find-insight-subsystem g (cdr pair))))
                       (when (and sa sb (plusp (insight-subsystem-ww sa)) (plusp (insight-subsystem-ww sb)))
                         (multiple-value-bind (x0 y0)
                             (%iso-project map (+ (insight-subsystem-wx sa) (* 0.5f0 (insight-subsystem-ww sa)))
                                           (+ (insight-subsystem-wy sa) (* 0.5f0 (insight-subsystem-wh sa))) 2.5f0 w h)
                           (multiple-value-bind (x1 y1)
                               (%iso-project map (+ (insight-subsystem-wx sb) (* 0.5f0 (insight-subsystem-ww sb)))
                                             (+ (insight-subsystem-wy sb) (* 0.5f0 (insight-subsystem-wh sb))) 2.5f0 w h)
                             (%draw-quad-bezier c x0 y0 (floor (+ x0 x1) 2) (- (min y0 y1) 28)
                                                x1 y1 (mix-rgba in-col bg 0.45f0) :thickness 2)))))))
                 flow)))
    ;; Modules sorted strictly back-to-front
    (let* ((diff-set (diff-slice-module-set g (insight-map-diff-slice map)))
           (mods (remove-if-not (lambda (m) (plusp (insight-module-ww m)))
                                (insight-graph-modules g)))
           (sorted-mods
             (sort (copy-list mods) #'<
                   :key (lambda (m)
                          (multiple-value-bind (rx ry)
                              (%rot-world map (+ (insight-module-wx m) (* 0.5f0 (insight-module-ww m)))
                                          (+ (insight-module-wy m) (* 0.5f0 (insight-module-wh m))))
                            (+ rx ry))))))
      (dolist (m sorted-mods)
        (let* ((id (insight-module-id m))
               (sel-p (equal id (insight-map-selected-id map)))
               (hov-p (equal id (insight-map-hover-id map)))
               (z1 (+ 1.0f0 (if (eq (insight-module-role m) :test)
                                (min 1.9f0 (* (insight-module-stories m) 0.25f0))
                                (insight-module-stories m)))))
          (multiple-value-bind (top left right stroke lit-p beacon dim-p)
              (%module-prism-colors map m theme diff-set)
            (declare (ignore dim-p))
            (%draw-iso-prism map c
                             (insight-module-wx m) (insight-module-wy m)
                             (insight-module-ww m) (insight-module-wh m)
                             1.0f0 z1 w h
                             top left right stroke
                             :selected-p sel-p :hovered-p hov-p
                             :lit-p lit-p :windows-p (not (eq (insight-module-role m) :test))
                             :record-kind :module :record-id id)
            (when beacon
              (multiple-value-bind (rx ry)
                  (%iso-project map (+ (insight-module-wx m) (* 0.5f0 (insight-module-ww m)))
                                (+ (insight-module-wy m) (* 0.5f0 (insight-module-wh m))) z1 w h)
                (canvas-fill-disc c rx (- ry 3) 3 beacon))))))
      ;; On-demand anti-hairball curved dependency arcs for focused/hovered module
      (let* ((focus-id (or (insight-map-hover-id map) (insight-map-selected-id map)))
             (fm (and focus-id (find-insight-module g focus-id))))
        (when (and fm (plusp (insight-module-ww fm)))
          (let ((fz (+ 1.0f0 (if (eq (insight-module-role fm) :test) 1.5f0 (insight-module-stories fm)))))
            (multiple-value-bind (fx fy)
                (%iso-project map (+ (insight-module-wx fm) (* 0.5f0 (insight-module-ww fm)))
                              (+ (insight-module-wy fm) (* 0.5f0 (insight-module-wh fm))) fz w h)
              (flet ((draw-arc (other dir cycle-p warn-str)
                       (when (and other (plusp (insight-module-ww other)))
                         (let ((oz (+ 1.0f0 (if (eq (insight-module-role other) :test) 1.5f0 (insight-module-stories other)))))
                           (multiple-value-bind (ox oy)
                               (%iso-project map (+ (insight-module-wx other) (* 0.5f0 (insight-module-ww other)))
                                             (+ (insight-module-wy other) (* 0.5f0 (insight-module-wh other))) oz w h)
                             (let* ((sx (if (eq dir :in) ox fx))
                                    (sy (if (eq dir :in) oy fy))
                                    (ex (if (eq dir :in) fx ox))
                                    (ey (if (eq dir :in) fy oy))
                                    (dist (round (sqrt (float (+ (* (- ex sx) (- ex sx)) (* (- ey sy) (- ey sy))) 1.0f0))))
                                    (lift (min 96 (+ 18 (floor dist 4))))
                                    (mx (floor (+ sx ex) 2))
                                    (my (- (min sy ey) lift))
                                    (alert-p (or cycle-p (plusp (length warn-str))))
                                    (col (cond (alert-p err-col)
                                               ((eq dir :in) in-col)
                                               (t out-col))))
                               (%draw-quad-bezier c sx sy mx my ex ey col
                                                  :thickness 2 :dashed-p alert-p)
                               (canvas-fill-disc c ex ey 3 col)))))))
                (loop for e in (module-incoming-edges g focus-id) for i below 24 do
                  (draw-arc (find-insight-module g (insight-edge-source e)) :in
                            (insight-edge-cycle-p e) (insight-edge-warning e)))
                (loop for e in (module-outgoing-edges g focus-id) for i below 24 do
                  (draw-arc (find-insight-module g (insight-edge-target e)) :out
                            (insight-edge-cycle-p e) (insight-edge-warning e))))))))
      ;; Subsystem sign labels
      (dolist (s (insight-graph-subsystems g))
        (when (plusp (insight-subsystem-ww s))
          (multiple-value-bind (lx ly)
              (%iso-project map (+ (insight-subsystem-wx s) (* 0.5f0 (insight-subsystem-ww s)))
                            (+ (insight-subsystem-wy s) (insight-subsystem-wh s)) 1.1f0 w h)
            (let* ((txt (insight-subsystem-cached-upper-name s))
                   (tw (+ 8 (canvas-measure-text c txt :font :mono-small)))
                   (bx (- lx (floor tw 2)))
                   (by (- ly 7)))
              (canvas-fill-rect c bx by tw 14 bg)
              (canvas-stroke-rect c bx by tw 14 1 (theme-hairline theme))
              (canvas-draw-text c txt (+ bx 4) (+ by 2) fg :font :mono-small)))))
      ;; Selected + tallest module labels
      (dolist (m sorted-mods)
        (let* ((id (insight-module-id m))
               (sel-p (equal id (insight-map-selected-id map)))
               (hov-p (equal id (insight-map-hover-id map))))
          (when (or sel-p hov-p (>= (insight-module-loc m) 2600))
            (let ((z1 (+ 1.0f0 (if (eq (insight-module-role m) :test) 1.5f0 (insight-module-stories m)))))
              (multiple-value-bind (lx ly)
                  (%iso-project map (+ (insight-module-wx m) (* 0.5f0 (insight-module-ww m)))
                                (+ (insight-module-wy m) (* 0.5f0 (insight-module-wh m))) (+ z1 1.2f0) w h)
                (let* ((txt (insight-module-cached-short-label m))
                       (tw (+ 8 (canvas-measure-text c txt :font :mono-small)))
                       (bx (- lx (floor tw 2)))
                       (by (- ly 10))
                       (lbg (if sel-p (theme-semantic-fg theme :accent :surface :well) bg))
                       (lfg (if sel-p (auto-contrast-fg lbg) fg)))
                  (canvas-fill-rect c bx by tw 13 lbg)
                  (canvas-draw-text c txt (+ bx 4) (+ by 2) lfg :font :mono-small))))))))
    ;; Reverse hit-list so front-most items are tested first
    (setf (insight-map-dirty-p map) nil
          (%map-cache-theme map) theme)
    c))

;;; ---------------------------------------------------------------------------
;;; 5. UI-NODE Lifecycle (0 B Idle Render + Pointer & Keyboard Ergonomics)
;;; ---------------------------------------------------------------------------

(defmethod ui-layout :after ((map ui-insight-map) x y w h)
  (declare (ignore x y))
  (when (or (/= w (%map-cache-w map)) (/= h (%map-cache-h map)))
    (setf (insight-map-dirty-p map) t)))

(defmethod ui-render ((map ui-insight-map) c theme root)
  ;; Strictly 0 B allocation on steady-state frames when clean!
  (let ((x (ui-draw-x map root))
        (y (ui-draw-y map root))
        (w (ui-w map))
        (h (ui-h map)))
    (when (and (plusp w) (plusp h))
      (when (or (insight-map-dirty-p map)
                (null (%map-cache-canvas map))
                (/= (%map-cache-w map) w)
                (/= (%map-cache-h map) h)
                (not (eq (%map-cache-theme map) theme)))
        (%rebuild-map-cache map theme w h))
      (with-widget-clip (c x y w h)
        (when (%map-cache-canvas map)
          (canvas-blit-bgra-canvas c (%map-cache-canvas map) x y w h))
        (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))))

(defun %map-hit-test (map lx ly)
  ;; %map-hit-list is pushed in back-to-front order, so its head is front-most!
  (dolist (h (%map-hit-list map))
    (when (%point-in-poly-p lx ly (%hit-entry-xs h) (%hit-entry-ys h) 6)
      (return-from %map-hit-test h)))
  nil)

(defmethod ui-handle-pointer ((map ui-insight-map) phase x y button mods)
  (declare (ignore mods))
  (let ((root (ui-root-of map)))
    (unless root (return-from ui-handle-pointer nil))
    (let ((lx (- x (ui-draw-x map root)))
          (ly (- y (ui-draw-y map root))))
    (case phase
      (:down
       (when (eql button 272)
         (when root (ui-focus root map))
         (setf (%map-dragging-p map) t
               (%map-moved-p map) nil
               (%map-drag-x map) x
               (%map-drag-y map) y)
         t))
      (:move
       (if (%map-dragging-p map)
           (let ((dx (- x (%map-drag-x map)))
                 (dy (- y (%map-drag-y map))))
             (when (> (+ (abs dx) (abs dy)) 2)
               (setf (%map-moved-p map) t))
             (incf (%map-cam-x map) (float dx 1.0f0))
             (incf (%map-cam-y map) (float dy 1.0f0))
             (setf (%map-drag-x map) x (%map-drag-y map) y)
             (insight-map-invalidate map)
             t)
           (let* ((hit (%map-hit-test map lx ly))
                  (hid (and hit (eq (%hit-entry-kind hit) :module) (%hit-entry-id hit))))
             (unless (equal hid (insight-map-hover-id map))
               (setf (insight-map-hover-id map) hid)
               (insight-map-invalidate map))
             nil)))
      (:up
       (when (%map-dragging-p map)
         (let ((was-moved (%map-moved-p map)))
           (setf (%map-dragging-p map) nil (%map-moved-p map) nil)
           (unless was-moved
             (let ((hit (%map-hit-test map lx ly)))
               (when hit
                 (let* ((g (insight-map-graph map))
                        (mod-id (cond
                                  ((eq (%hit-entry-kind hit) :module) (%hit-entry-id hit))
                                  ((and g (eq (%hit-entry-kind hit) :subsystem))
                                   (let ((m (find (%hit-entry-id hit) (insight-graph-modules g)
                                                  :key #'insight-module-subsystem :test #'string=)))
                                     (and m (insight-module-id m)))))))
                   (when mod-id
                     (let ((now (truncate (* (get-internal-real-time) 1000)
                                          internal-time-units-per-second)))
                       (if (and (equal mod-id (%map-last-click-id map))
                                (< (- now (%map-last-click-ms map)) 420))
                           (progn
                             (setf (%map-last-click-id map) nil)
                             (insight-map-select map mod-id :notify-p t)
                             (when (%map-on-toggle-focus map)
                               (funcall (%map-on-toggle-focus map) mod-id)))
                           (progn
                             (setf (%map-last-click-id map) mod-id
                                   (%map-last-click-ms map) now)
                             (insight-map-select map mod-id :notify-p t))))))))))
         t))
      (t nil)))))

(defmethod ui-handle-scroll ((map ui-insight-map) dx dy discrete)
  (declare (ignore dx))
  (let ((step (if (not (zerop discrete)) discrete (if (plusp dy) 1 -1))))
    (setf (insight-map-zoom map)
          (max 0.38f0 (min 2.8f0 (* (insight-map-zoom map) (if (minusp step) 1.14f0 0.88f0)))))
    (insight-map-invalidate map)
    t))

(defmethod ui-handle-key ((map ui-insight-map) kc ks mods state)
  (declare (ignore kc mods))
  (when (eq state :pressed)
    (case ks
      ((#x72 #x52) (insight-map-rotate map 1) t)      ; r / R
      ((#x66 #x46) (insight-map-fit map) t)           ; f / F
      ((#x2b #x3d) (setf (insight-map-zoom map) (min 2.8f0 (* (insight-map-zoom map) 1.16f0)))
                   (insight-map-invalidate map) t)    ; + / =
      ((#x2d)      (setf (insight-map-zoom map) (max 0.38f0 (* (insight-map-zoom map) 0.86f0)))
                   (insight-map-invalidate map) t)    ; -
      (#xff09                                         ; Tab -> toggle Architecture / Focus
       (when (%map-on-toggle-focus map)
         (funcall (%map-on-toggle-focus map) (insight-map-selected-id map))
         t))
      (#xff0d                                         ; Return -> Jump to Code
       (when (and (%map-on-activate map) (insight-map-selected-id map))
         (funcall (%map-on-activate map) (insight-map-selected-id map))
         t))
      (t nil))))
