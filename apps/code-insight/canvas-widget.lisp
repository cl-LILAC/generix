;;;; Zero-allocation cached 2D Architectural Blueprint + 4-Level Continuous
;;;; Semantic Zoom + Optional 2.5D Elevation canvas widget (UI-INSIGHT-MAP).
;;;;
;;;; Semantic Zoom Continuum (mouse wheel anchored around cursor, or +/-/Fit):
;;;;   Level 0 (:workspace,  zoom < 0.62): ~/Repos multi-repo blueprint cards
;;;;   Level 1 (:subsystems, 0.62..1.32):  Clean 2D Subsystem Blueprint Cards
;;;;   Level 2 (:files,      1.32..2.25):  Nested proportional File Tiles
;;;;   Level 3 (:symbols,    zoom >= 2.25): Unfolded File Detail + inline Top-Level Forms
;;;;
;;;; Steady-state ui-render blits the cached offscreen BGRA canvas at strictly 0 B.

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Fast Scanline & Text Helpers (Directly into Offscreen Canvas)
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

(defun %truncate-to-px (canvas text max-w &key (font :mono-small))
  "Truncate TEXT with ASCII '..' so it fits cleanly inside MAX-W pixels."
  (when (or (null text) (<= max-w 12)) (return-from %truncate-to-px ""))
  (when (<= (canvas-measure-text canvas text :font font) max-w)
    (return-from %truncate-to-px text))
  (let* ((len (length text))
         (lo 0)
         (hi len))
    (loop while (< lo hi) do
      (let* ((mid (ceiling (+ lo hi) 2))
             (cand (concatenate 'string (subseq text 0 mid) "..")))
        (if (<= (canvas-measure-text canvas cand :font font) max-w)
            (setf lo mid)
            (setf hi (1- mid)))))
    (if (> lo 1)
        (concatenate 'string (subseq text 0 lo) "..")
        "")))

(defun %disambiguated-file-name (mod siblings)
  "Return MOD's basename, or 'parent/basename' if another sibling shares the same basename."
  (let* ((nm (insight-module-name mod))
         (dup-p (loop for s in siblings
                      count (string= (insight-module-name s) nm) into cnt
                      finally (return (> cnt 1)))))
    (if (not dup-p)
        nm
        (let* ((id (insight-module-id mod))
               (slash2 (position #\/ id :from-end t))
               (slash1 (and slash2 (plusp slash2) (position #\/ id :from-end t :end slash2))))
          (if slash2
              (subseq id (if slash1 (1+ slash1) 0))
              nm)))))

;;; ---------------------------------------------------------------------------
;;; 2. Hit Records (Keep %hit-entry layout intact for v0.1 hot-load compat!)
;;; ---------------------------------------------------------------------------

(defstruct %hit-entry
  (kind :module :type keyword)
  (id "" :type string)
  (xs (make-array 6 :element-type 'fixnum :initial-element 0))
  (ys (make-array 6 :element-type 'fixnum :initial-element 0)))

(defstruct %rect-hit
  "2D Blueprint hit-testing rectangle for repos, subsystems, modules, and inline symbols."
  (kind :subsystem :type keyword)
  (id "" :type string)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (line 1 :type fixnum))

;;; ---------------------------------------------------------------------------
;;; 3. UI-INSIGHT-MAP Widget Class
;;; ---------------------------------------------------------------------------

(defconstant +bp-world-w+ 1040.0f0)
(defconstant +bp-world-h+ 620.0f0)

(defclass ui-insight-map (ui-node)
  ((graph :initarg :graph :initform nil :accessor insight-map-graph)
   (workspace :initarg :workspace :initform nil :accessor insight-map-workspace)
   ;; Legacy overlay slot kept for backwards compatibility; kept in sync with lens
   (overlay :initarg :overlay :initform :layers :accessor insight-map-overlay)
   ;; v0.2 Question Lens: :structure | :changed | :health | :live
   (lens :initarg :lens :initform :structure :accessor insight-map-lens)
   ;; v0.2 View mode: NIL = 2D Blueprint Cards + Semantic Zoom (default!), T = 2.5D Elevation
   (mode-25d-p :initarg :mode-25d-p :initform nil :accessor insight-map-mode-25d-p)
   ;; Calm 0-arc default: nothing selected on load!
   (selected-kind :initform nil :accessor insight-map-selected-kind)
   (selected-id :initarg :selected-id :initform nil :accessor insight-map-selected-id)
   (hover-kind :initform nil :accessor insight-map-hover-kind)
   (hover-id :initform nil :accessor insight-map-hover-id)
   ;; Contextual lens filters
   (diff-slice :initform :all :accessor insight-map-diff-slice)
   (health-filter :initform :all :accessor insight-map-health-filter) ; :all :monoliths :cycles :leaks :undoc
   (live-filter :initform :all :accessor insight-map-live-filter)     ; :all :drift
   (highlight-ids :initform nil :accessor insight-map-highlight-ids)
   ;; Split anti-hairball dependency trace toggles (capped cleanly)
   (trace-callers-p :initform t :accessor insight-map-trace-callers-p)
   (trace-deps-p :initform t :accessor insight-map-trace-deps-p)
   (trace-cap :initform 8 :accessor %map-trace-cap)
   ;; Camera & 4-level semantic zoom
   (rotation :initform 0 :accessor insight-map-rotation)
   (zoom :initform 1.0f0 :accessor insight-map-zoom)
   (cam-x :initform 0.0f0 :accessor %map-cam-x)
   (cam-y :initform 0.0f0 :accessor %map-cam-y)
   (show-tests-p :initform t :accessor insight-map-show-tests-p)
   (show-flow-p :initform nil :accessor insight-map-show-flow-p)
   ;; Cached 2D blueprint layout & rolled-up subsystem edges
   (bp-sub-rects :initform nil :accessor %map-bp-sub-rects)   ; hash sub-id -> (x y w h)
   (bp-mod-rects :initform nil :accessor %map-bp-mod-rects)   ; hash mod-id -> (x y w h)
   (sub-edges :initform nil :accessor %map-sub-edges)
   ;; Offscreen BGRA cache (strictly 0 B idle render!)
   (needs-fit-p :initform t :accessor %map-needs-fit-p)
   (dirty-p :initform t :accessor insight-map-dirty-p)
   (cache-canvas :initform nil :accessor %map-cache-canvas)
   (cache-w :initform 0 :accessor %map-cache-w)
   (cache-h :initform 0 :accessor %map-cache-h)
   (cache-theme :initform nil :accessor %map-cache-theme)
   (hit-list :initform nil :accessor %map-hit-list)
   (rect-hits :initform nil :accessor %map-rect-hits)
   ;; Pointer drag / click / cursor anchor tracking
   (dragging-p :initform nil :accessor %map-dragging-p)
   (moved-p :initform nil :accessor %map-moved-p)
   (drag-x :initform 0 :accessor %map-drag-x)
   (drag-y :initform 0 :accessor %map-drag-y)
   (hover-lx :initform 0 :accessor %map-hover-lx)
   (hover-ly :initform 0 :accessor %map-hover-ly)
   (last-click-id :initform nil :accessor %map-last-click-id)
   (last-click-ms :initform 0 :accessor %map-last-click-ms)
   ;; Callbacks
   (on-select :initarg :on-select :initform nil :accessor %map-on-select)
   (on-select-item :initarg :on-select-item :initform nil :accessor %map-on-select-item)
   (on-activate :initarg :on-activate :initform nil :accessor %map-on-activate)
   (on-open-repo :initarg :on-open-repo :initform nil :accessor %map-on-open-repo)
   (on-zoom-change :initarg :on-zoom-change :initform nil :accessor %map-on-zoom-change)
   (on-toggle-focus :initarg :on-toggle-focus :initform nil :accessor %map-on-toggle-focus))
  (:default-initargs :id :insight-map :focusable-p t :min-w 300 :min-h 200 :weight 1)
  (:documentation "Interactive zero-alloc cached 2D Architectural Blueprint + 4-level
continuous semantic zoom (~/Repos <-> Subsystems <-> Files <-> Symbols) + optional 2.5D Elevation canvas."))

(defun make-insight-map (&key graph workspace on-select on-select-item on-activate
                              on-open-repo on-zoom-change on-toggle-focus)
  "Construct a UI-INSIGHT-MAP widget displaying GRAPH and optional WORKSPACE."
  (make-instance 'ui-insight-map
                 :graph graph
                 :workspace workspace
                 :on-select on-select
                 :on-select-item on-select-item
                 :on-activate on-activate
                 :on-open-repo on-open-repo
                 :on-zoom-change on-zoom-change
                 :on-toggle-focus on-toggle-focus))

(defun insight-map-invalidate (map)
  "Mark MAP's offscreen cached canvas dirty and request a widget repaint."
  (setf (insight-map-dirty-p map) t)
  (ui-invalidate map)
  map)

(defun insight-map-zoom-level (map)
  "Return the active semantic zoom level keyword for MAP:
:workspace (~/Repos), :subsystems, :files, or :symbols."
  (let ((z (insight-map-zoom map)))
    (cond
      ((and (not (insight-map-mode-25d-p map))
            (insight-map-workspace map)
            (< z 0.62f0))
       :workspace)
      ((< z 1.32f0) :subsystems)
      ((< z 2.25f0) :files)
      (t :symbols))))

(defun %notify-zoom-change (map)
  (when (%map-on-zoom-change map)
    (funcall (%map-on-zoom-change map) (insight-map-zoom map) (insight-map-zoom-level map))))

;;; ---------------------------------------------------------------------------
;;; 4. 2D Blueprint Layout Computation (Spacious Architectural Rooms & Tiles)
;;; ---------------------------------------------------------------------------

(defun %rebuild-2d-blueprint-layout (map)
  "Compute crisp 2D Blueprint coordinates (1040x620 world) for subsystems and nested files."
  (let* ((g (insight-map-graph map))
         (sub-rects (make-hash-table :test #'equal))
         (mod-rects (make-hash-table :test #'equal)))
    (setf (%map-bp-sub-rects map) sub-rects
          (%map-bp-mod-rects map) mod-rects
          (%map-sub-edges map) (and g (compute-subsystem-edges g)))
    (unless g (return-from %rebuild-2d-blueprint-layout nil))
    (let ((by-sub (make-hash-table :test #'equal))
          (sub-items nil))
      (dolist (m (insight-graph-modules g))
        (when (or (insight-map-show-tests-p map) (not (eq (insight-module-role m) :test)))
          (push m (gethash (insight-module-subsystem m) by-sub))))
      (dolist (s (insight-graph-subsystems g))
        (let ((mods (gethash (insight-subsystem-id s) by-sub)))
          (when mods
            (let ((w (max 4200.0f0
                          (loop for m in mods
                                sum (expt (float (max 160 (insight-module-loc m)) 1.0f0) 0.76f0)))))
              (push (cons s w) sub-items)))))
      (dolist (sr (%squarify-rects sub-items 12.0f0 12.0f0 (- +bp-world-w+ 24.0f0) (- +bp-world-h+ 24.0f0)))
        (destructuring-bind (s rx ry rw rh) sr
          (let* ((gap 8.0f0)
                 (sx (+ rx gap))
                 (sy (+ ry gap))
                 (sw (max 64.0f0 (- rw (* 2.0f0 gap))))
                 (sh (max 50.0f0 (- rh (* 2.0f0 gap))))
                 (hdr-h (min 26.0f0 (* sh 0.22f0)))
                 (pad 6.0f0)
                 (mods (gethash (insight-subsystem-id s) by-sub))
                 (m-items (loop for m in mods
                                collect (cons m
                                              (max 85.0f0
                                                   (+ (* (expt (float (+ (insight-module-form-count m) 10) 1.0f0) 0.68f0) 6.0f0)
                                                      (* (sqrt (float (max 90 (insight-module-loc m)) 1.0f0)) 2.2f0)))))))
            (setf (gethash (insight-subsystem-id s) sub-rects) (list sx sy sw sh))
            (dolist (mr (%squarify-rects m-items
                                         (+ sx pad) (+ sy hdr-h pad)
                                         (max 20.0f0 (- sw (* 2.0f0 pad)))
                                         (max 18.0f0 (- sh hdr-h (* 2.0f0 pad)))))
              (destructuring-bind (m bx by bw bh) mr
                (let* ((mg (min 3.2f0 (* bw 0.08f0) (* bh 0.08f0)))
                       (mx (+ bx mg))
                       (my (+ by mg))
                       (mw (max 8.0f0 (- bw (* 2.0f0 mg))))
                       (mh (max 8.0f0 (- bh (* 2.0f0 mg)))))
                  (setf (gethash (insight-module-id m) mod-rects) (list mx my mw mh)))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Camera & Navigation API
;;; ---------------------------------------------------------------------------

(defun insight-map-fit (map)
  "Reset MAP camera pan and zoom to frame the active repository cleanly at Subsystem Card level."
  (let ((w (max 400 (ui-w map)))
        (h (max 300 (ui-h map))))
    (if (insight-map-mode-25d-p map)
        (let ((zx (/ (float w 1.0f0) 1520.0f0))
              (zy (/ (float h 1.0f0) 800.0f0)))
          (setf (%map-cam-x map) 28.0f0
                (%map-cam-y map) 38.0f0
                (insight-map-zoom map) (max 0.45f0 (min 1.05f0 (min zx zy)))))
        (let ((zx (/ (float w 1.0f0) (+ +bp-world-w+ 24.0f0)))
              (zy (/ (float h 1.0f0) (+ +bp-world-h+ 24.0f0))))
          (setf (%map-cam-x map) 0.0f0
                (%map-cam-y map) 0.0f0
                (insight-map-zoom map) (max 0.64f0 (min 1.18f0 (min zx zy))))))
    (setf (%map-needs-fit-p map) nil)
    (%notify-zoom-change map)
    (insight-map-invalidate map)))

(defun insight-map-zoom-to-workspace (map)
  "Zoom MAP out to the top-level ~/Repos workspace overview."
  (setf (insight-map-mode-25d-p map) nil
        (%map-cam-x map) 0.0f0
        (%map-cam-y map) 0.0f0
        (insight-map-zoom map) 0.50f0)
  (%notify-zoom-change map)
  (insight-map-invalidate map))

(defun insight-map-zoom-to-subsystem (map subsystem-id)
  "Zoom MAP cleanly into SUBSYSTEM-ID so its individual File Tiles are legible."
  (let* ((rects (%map-bp-sub-rects map))
         (r (and rects (gethash subsystem-id rects))))
    (when r
      (destructuring-bind (sx sy sw sh) r
        (let* ((w (max 420 (ui-w map)))
               (h (max 300 (ui-h map)))
               (cx (+ sx (* 0.5f0 sw)))
               (cy (+ sy (* 0.5f0 sh)))
               (z (max 1.68f0 (min 2.15f0 (min (/ (- w 60.0f0) (+ sw 30.0f0))
                                               (/ (- h 60.0f0) (+ sh 30.0f0)))))))
          (setf (insight-map-mode-25d-p map) nil
                (insight-map-zoom map) z
                (%map-cam-x map) (- (* (- cx (* 0.5f0 +bp-world-w+)) z))
                (%map-cam-y map) (- (* (- cy (* 0.5f0 +bp-world-h+)) z)))
          (%notify-zoom-change map)
          (insight-map-invalidate map))))))

(defun insight-map-zoom-to-module (map module-id &key detail-p)
  "Zoom MAP cleanly onto MODULE-ID; when DETAIL-P is true, zooms into inline File Symbols."
  (if (insight-map-mode-25d-p map)
      (insight-map-center-on map module-id)
      (let* ((rects (%map-bp-mod-rects map))
             (r (and rects (gethash module-id rects))))
        (when r
          (destructuring-bind (mx my mw mh) r
            (let* ((cx (+ mx (* 0.5f0 mw)))
                   (cy (+ my (* 0.5f0 mh)))
                   (target-z (if detail-p
                                 (max 2.85f0 (min 4.6f0 (/ 260.0f0 (max 40.0f0 mw))))
                                 (max 1.85f0 (insight-map-zoom map)))))
              (setf (insight-map-zoom map) target-z
                    (%map-cam-x map) (- (* (- cx (* 0.5f0 +bp-world-w+)) target-z))
                    (%map-cam-y map) (- (* (- cy (* 0.5f0 +bp-world-h+)) target-z)))
              (%notify-zoom-change map)
              (insight-map-invalidate map)))))))

(defun insight-map-rotate (map &optional (delta 1))
  "Rotate MAP's 2.5D isometric projection by DELTA * 90 degrees."
  (setf (insight-map-rotation map) (mod (+ (insight-map-rotation map) delta) 4))
  (insight-map-invalidate map))

(defun insight-map-set-workspace (map workspace)
  "Attach a ~/Repos INSIGHT-WORKSPACE to MAP for top-level zoom-out navigation."
  (setf (insight-map-workspace map) workspace)
  (when workspace (compute-workspace-layout workspace))
  (insight-map-invalidate map))

(defun insight-map-set-graph (map graph)
  "Attach GRAPH to MAP, recompute 2D & 2.5D layouts, fit camera, and clear selection for a calm 0-arc overview."
  (setf (insight-map-graph map) graph
        (insight-map-highlight-ids map) nil
        (insight-map-selected-kind map) nil
        (insight-map-selected-id map) nil
        (insight-map-hover-kind map) nil
        (insight-map-hover-id map) nil)
  (when graph
    (compute-architecture-layout graph :show-tests-p (insight-map-show-tests-p map)))
  (%rebuild-2d-blueprint-layout map)
  (if (and (> (ui-w map) 60) (> (ui-h map) 60))
      (insight-map-fit map)
      (progn
        (setf (%map-needs-fit-p map) t)
        (insight-map-invalidate map))))

(defun insight-map-select-item (map kind id &key notify-p)
  "Select item of KIND (:repo, :subsystem, :module, or NIL) and ID in MAP."
  (unless (and (eq (insight-map-selected-kind map) kind)
               (equal (insight-map-selected-id map) id))
    (setf (insight-map-selected-kind map) kind
          (insight-map-selected-id map) id)
    (insight-map-invalidate map))
  (when notify-p
    (cond
      ((%map-on-select-item map)
       (funcall (%map-on-select-item map) kind id))
      ((and (eq kind :module) (%map-on-select map))
       (funcall (%map-on-select map) id))))
  id)

(defun insight-map-select (map module-id &key notify-p)
  "Select MODULE-ID in MAP, redrawing on-demand dependency arcs."
  (insight-map-select-item map (if module-id :module nil) module-id :notify-p notify-p))

(defun insight-map-clear-selection (map &key notify-p)
  "Clear MAP selection, returning to the calm 0-arc overview."
  (insight-map-select-item map nil nil :notify-p notify-p))

;;; ---------------------------------------------------------------------------
;;; 6. Coordinate Projections & Theme-Aware Lens Colors
;;; ---------------------------------------------------------------------------

(defun %world-to-screen-2d (map wx wy cw ch)
  (let* ((z (insight-map-zoom map))
         (sx (round (+ (* (- wx (* 0.5f0 +bp-world-w+)) z) (* 0.5f0 cw) (%map-cam-x map))))
         (sy (round (+ (* (- wy (* 0.5f0 +bp-world-h+)) z) (* 0.5f0 ch) (%map-cam-y map)))))
    (values sx sy)))

(defun %ws-to-screen-2d (map wx wy cw ch)
  "Project ~/Repos workspace world coords (1040x620) to fit cleanly at workspace zoom."
  (let* ((ws (insight-map-workspace map))
         (ww (if ws (insight-workspace-world-w ws) +bp-world-w+))
         (wh (if ws (insight-workspace-world-h ws) +bp-world-h+))
         (fit-z (min (/ (float (max 400 (- cw 28)) 1.0f0) ww)
                     (/ (float (max 280 (- ch 44)) 1.0f0) wh)))
         ;; Scale gently with zoom inside [0.30..0.62) so wheel zoom feels alive
         (rel (max 0.72f0 (min 1.16f0 (/ (insight-map-zoom map) 0.50f0))))
         (z (* fit-z rel))
         (sx (round (+ (* (- wx (* 0.5f0 ww)) z) (* 0.5f0 cw) (%map-cam-x map))))
         (sy (round (+ (* (- wy (* 0.5f0 wh)) z) (* 0.5f0 ch) (%map-cam-y map)))))
    (values sx sy z)))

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
  (if (not (insight-map-mode-25d-p map))
      (insight-map-zoom-to-module map module-id :detail-p nil)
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
              (insight-map-invalidate map)))))))

(defun %role-color (role theme)
  (let ((accent (theme-semantic-fg theme :accent :surface :well))
        (ok     (theme-semantic-fg theme :ok :surface :well))
        (warn   (theme-semantic-fg theme :warn :surface :well))
        (kw     (theme-semantic-fg theme :kw :surface :well))
        (defc   (theme-semantic-fg theme :def :surface :well))
        (strc   (theme-semantic-fg theme :str :surface :well))
        (muted  (theme-semantic-fg theme :muted :surface :well)))
    (case role
      (:core   (mix-rgba defc strc 0.25f0))
      (:app    accent)
      (:studio (mix-rgba kw accent 0.42f0))
      (:hal    warn)
      (:test   ok)
      (t       muted))))

(defun %module-matches-health-p (m health-filter)
  (case health-filter
    (:monoliths (>= (insight-module-loc m) 1500))
    (:cycles    (insight-module-cycle-p m))
    (:leaks     (plusp (length (insight-module-boundary-warn m))))
    (:undoc     (< (length (insight-module-doc m)) 12))
    (t          (or (insight-module-cycle-p m)
                    (plusp (length (insight-module-boundary-warn m)))
                    (>= (insight-module-loc m) 2000)
                    (>= (+ (* 1.4f0 (insight-module-fan-in m))
                           (insight-module-fan-out m))
                        22.0f0)))))

(defun %module-changed-p (m diff-set slice)
  (cond
    ((and diff-set (hash-table-p diff-set))
     (not (null (gethash (insight-module-id m) diff-set))))
    ((eq slice :all)
     (plusp (insight-module-commits-7d m)))
    (t nil)))

(defun %module-lens-visual (map m theme diff-set)
  "Return (VALUES ACCENT-RGBA DIM-P BADGE-STR) for module M under the active Question Lens."
  (let* ((ok    (theme-semantic-fg theme :ok :surface :well))
         (warn  (theme-semantic-fg theme :warn :surface :well))
         (err   (theme-semantic-fg theme :err :surface :well))
         (defc  (theme-semantic-fg theme :def :surface :well))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (lens  (insight-map-lens map))
         (col   (%role-color (insight-module-role m) theme))
         (dim-p nil)
         (badge ""))
    (case lens
      (:structure
       (setf col (%role-color (insight-module-role m) theme))
       (when (eq (insight-module-live-state m) :redefined)
         (setf badge "DRIFT")))
      (:changed
       (if (%module-changed-p m diff-set (insight-map-diff-slice map))
           (let ((c7 (insight-module-commits-7d m)))
             (setf col (cond ((>= c7 12) err)
                             ((>= c7 5) warn)
                             (t (mix-rgba warn ok 0.25f0)))
                   badge (if (plusp c7) (format nil "+~Dc" c7) "CHG")))
           (setf dim-p t col muted)))
      (:health
       (let ((hf (insight-map-health-filter map)))
         (cond
           ((and (or (eq hf :all) (eq hf :cycles) (eq hf :leaks))
                 (or (insight-module-cycle-p m)
                     (plusp (length (insight-module-boundary-warn m)))))
            (setf col err
                  badge (if (plusp (length (insight-module-boundary-warn m))) "LEAK" "CYCLE")))
           ((and (or (eq hf :all) (eq hf :monoliths))
                 (>= (insight-module-loc m) (if (eq hf :monoliths) 1500 2000)))
            (setf col warn
                  badge (format nil "~,1Fk" (/ (float (insight-module-loc m) 1.0f0) 1000.0f0))))
           ((and (eq hf :undoc) (< (length (insight-module-doc m)) 12))
            (setf col err badge "NODOC"))
           ((%module-matches-health-p m hf)
            (setf col warn badge "HUB"))
           (t
            (setf dim-p t col muted)))))
      (:live
       (let ((lf (insight-map-live-filter map)))
         (case (insight-module-live-state m)
           (:redefined (setf col warn badge "DRIFT"))
           (:loaded    (setf col ok
                             dim-p (eq lf :drift)
                             badge (unless (eq lf :drift) "LIVE")))
           (:tier2     (setf col defc
                             dim-p (eq lf :drift)
                             badge (unless (eq lf :drift) "PKG")))
           (t          (setf dim-p t col muted))))))
    ;; Explicit MCP highlight spotlight overrides dimming
    (let ((hl (insight-map-highlight-ids map)))
      (when (and hl (hash-table-p hl))
        (if (gethash (insight-module-id m) hl)
            (setf dim-p nil col warn)
            (setf dim-p t))))
    (values col dim-p (or badge ""))))

(defun %sub-lens-visual (map sub mods theme diff-set)
  "Return (VALUES ACCENT-RGBA DIM-P PILL-STR PILL-COL) for subsystem SUB."
  (let* ((ok    (theme-semantic-fg theme :ok :surface :well))
         (warn  (theme-semantic-fg theme :warn :surface :well))
         (err   (theme-semantic-fg theme :err :surface :well))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (lens  (insight-map-lens map))
         (col   (%role-color (insight-subsystem-role sub) theme))
         (dim-p nil)
         (pill  (format nil "~D files | ~,1Fk"
                        (insight-subsystem-file-count sub)
                        (/ (float (insight-subsystem-loc sub) 1.0f0) 1000.0f0)))
         (pcol  col))
    (case lens
      (:changed
       (let ((touched (count-if (lambda (m) (%module-changed-p m diff-set (insight-map-diff-slice map))) mods)))
         (if (plusp touched)
             (setf col (if (>= (insight-subsystem-commits-7d sub) 40) err warn)
                   pill (format nil "~D/~D touched | ~Dc/7d" touched (length mods) (insight-subsystem-commits-7d sub))
                   pcol warn)
             (setf dim-p t col muted pill "Unchanged" pcol muted))))
      (:health
       (let* ((hf (insight-map-health-filter map))
              (issues (count-if (lambda (m) (%module-matches-health-p m hf)) mods))
              (cycles (count-if #'insight-module-cycle-p mods)))
         (if (plusp issues)
             (setf col (if (plusp cycles) err warn)
                   pill (if (plusp cycles)
                            (format nil "~D issues | ~D cycle" issues cycles)
                            (format nil "~D callout~:P" issues))
                   pcol col)
             (setf dim-p t col muted pill "Clean" pcol ok))))
      (:live
       (let ((redef (insight-subsystem-redefined-count sub))
             (loaded (insight-subsystem-loaded-count sub)))
         (cond
           ((plusp redef)
            (setf col warn pill (format nil "~D DRIFT | ~D loaded" redef loaded) pcol warn))
           ((plusp loaded)
            (setf col ok
                  dim-p (eq (insight-map-live-filter map) :drift)
                  pill (format nil "~D/~D loaded in SBCL" loaded (length mods))
                  pcol ok))
           (t
            (setf dim-p t col muted pill "Disk only" pcol muted))))))
    (values col dim-p pill pcol)))

;;; ---------------------------------------------------------------------------
;;; 7. 2D Blueprint + 4-Level Continuous Semantic Zoom Renderer
;;; ---------------------------------------------------------------------------

(defun %draw-clean-arc-2d (c x0 y0 x1 y1 col &key (thickness 2) dashed-p)
  (let* ((dx (- x1 x0))
         (dy (- y1 y0))
         (dist (max 1.0f0 (sqrt (float (+ (* dx dx) (* dy dy)) 1.0f0))))
         (lift (min 72.0f0 (* dist 0.18f0)))
         (nx (/ (- (float dy 1.0f0)) dist))
         (ny (/ (float dx 1.0f0) dist))
         (mx (round (+ (* 0.5f0 (+ x0 x1)) (* nx lift))))
         (my (round (+ (* 0.5f0 (+ y0 y1)) (* ny lift)))))
    (%draw-quad-bezier c x0 y0 mx my x1 y1 col :thickness thickness :dashed-p dashed-p)
    (canvas-fill-disc c x1 y1 3 col)))

(defun %render-workspace-2d (map c theme w h)
  "Render Semantic Zoom Level 0: ~/Repos multi-repo blueprint constellation."
  (let* ((ws (insight-map-workspace map))
         (g (insight-map-graph map))
         (active-root (and g (insight-graph-repo-root g)))
         (active-id (and g (insight-graph-repo-id g)))
         (bg (theme-well-base theme))
         (card-bg (theme-well-dim-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (warn (theme-semantic-fg theme :warn :surface :well))
         (ok (theme-semantic-fg theme :ok :surface :well))
         (defc (theme-semantic-fg theme :def :surface :well))
         (accent (theme-semantic-fg theme :accent :surface :well))
         (hair (theme-hairline theme))
         (repos (and ws (insight-workspace-repos ws)))
         (max-files (max 1 (loop for r in repos maximize (insight-repo-card-file-count r)))))
    (canvas-clear c bg)
    ;; Top workspace hint ribbon
    (canvas-draw-text c (format nil "~A (~D repositories) - Double-click or scroll-zoom in on any repo to enter"
                                (if ws (insight-workspace-root-label ws) "~/Repos")
                                (length repos))
                      14 10 muted :font :mono-small)
    (dolist (rc repos)
      (multiple-value-bind (sx sy z) (%ws-to-screen-2d map (insight-repo-card-wx rc) (insight-repo-card-wy rc) w h)
        (let* ((sw (round (* (insight-repo-card-ww rc) z)))
               (sh (round (* (insight-repo-card-wh rc) z))))
          (when (and (> (+ sx sw) -10) (< sx (+ w 10))
                     (> (+ sy sh) -10) (< sy (+ h 10)))
            (let* ((id (insight-repo-card-id rc))
                   (active-p (or (and active-root (string= active-root (insight-repo-card-path rc)))
                                 (and active-id (string= active-id id))))
                   (sel-p (and (eq (insight-map-selected-kind map) :repo)
                               (equal (insight-map-selected-id map) id)))
                   (hov-p (and (eq (insight-map-hover-kind map) :repo)
                               (equal (insight-map-hover-id map) id)))
                   (col (if (and (eq (insight-map-lens map) :changed)
                                 (plusp (insight-repo-card-commits-7d rc)))
                            warn
                            (%role-color (insight-repo-card-role rc) theme)))
                   (border (cond (sel-p fg)
                                 (active-p accent)
                                 (hov-p defc)
                                 (t (mix-rgba col hair 0.45f0))))
                   (bthick (if (or sel-p active-p) 2 1)))
              (canvas-fill-rect c sx sy sw sh card-bg)
              (canvas-fill-rect c (1+ sx) (1+ sy) (max 0 (- sw 2)) 4 col)
              (canvas-stroke-rect c sx sy sw sh bthick border)
              ;; Repo title + ACTIVE badge
              (let ((title (%truncate-to-px c (insight-repo-card-name rc) (- sw 18) :font :ui-bold)))
                (canvas-draw-text c title (+ sx 8) (+ sy 10) fg :font :ui-bold))
              (when (and active-p (> sw 120))
                (let* ((tag "OPEN")
                       (tw (+ 8 (canvas-measure-text c tag :font :mono-small)))
                       (tx (- (+ sx sw) tw 6)))
                  (canvas-fill-rect c tx (+ sy 9) tw 13 accent)
                  (canvas-draw-text c tag (+ tx 4) (+ sy 10) (auto-contrast-fg accent) :font :mono-small)))
              ;; Metadata line
              (when (and (> sh 44) (> sw 80))
                (canvas-draw-text c (%truncate-to-px c (insight-repo-card-cached-meta rc) (- sw 16) :font :mono-small)
                                  (+ sx 8) (+ sy 28)
                                  (if (plusp (insight-repo-card-commits-7d rc)) warn col)
                                  :font :mono-small))
              ;; Proportional file-count bar
              (when (and (> sh 64) (> sw 70))
                (let* ((bw (max 16 (- sw 16)))
                       (fw (max 5 (round (* bw (/ (float (insight-repo-card-file-count rc) 1.0f0)
                                                  (float max-files 1.0f0)))))))
                  (canvas-fill-rect c (+ sx 8) (+ sy 44) bw 4 bg)
                  (canvas-fill-rect c (+ sx 8) (+ sy 44) fw 4 col)))
              ;; Branch line
              (when (and (> sh 82) (> sw 100))
                (canvas-draw-text c (%truncate-to-px c (insight-repo-card-cached-branch rc) (- sw 16) :font :mono-small)
                                  (+ sx 8) (+ sy 56) (if (string= (insight-repo-card-branch rc) "main") ok muted)
                                  :font :mono-small))
              (push (make-%rect-hit :kind :repo :id id :x sx :y sy :w sw :h sh)
                    (%map-rect-hits map)))))))))

(defun %draw-selection-traces-2d (map c theme w h)
  "Draw calm on-demand split Callers (cyan) / Deps (amber) / Cycle (dashed red) arcs."
  (let* ((g (insight-map-graph map))
         (kind (insight-map-selected-kind map))
         (sel-id (insight-map-selected-id map))
         (in-col (theme-semantic-fg theme :def :surface :well))
         (out-col (theme-semantic-fg theme :warn :surface :well))
         (err-col (theme-semantic-fg theme :err :surface :well))
         (cap (%map-trace-cap map)))
    (unless (and g sel-id) (return-from %draw-selection-traces-2d nil))
    (cond
      ((eq kind :subsystem)
       (let ((sr (and (%map-bp-sub-rects map) (gethash sel-id (%map-bp-sub-rects map)))))
         (when sr
           (multiple-value-bind (fx fy)
               (%world-to-screen-2d map (+ (first sr) (* 0.5f0 (third sr)))
                                    (+ (second sr) (* 0.5f0 (fourth sr))) w h)
             (when (insight-map-trace-callers-p map)
               (let ((cnt 0))
                 (dolist (se (%map-sub-edges map))
                   (when (and (< cnt cap) (string= (insight-subsystem-edge-target se) sel-id))
                     (let ((orct (gethash (insight-subsystem-edge-source se) (%map-bp-sub-rects map))))
                       (when orct
                         (incf cnt)
                         (multiple-value-bind (ox oy)
                             (%world-to-screen-2d map (+ (first orct) (* 0.5f0 (third orct)))
                                                  (+ (second orct) (* 0.5f0 (fourth orct))) w h)
                           (let ((alert-p (or (insight-subsystem-edge-cycle-p se)
                                              (plusp (length (insight-subsystem-edge-warning se))))))
                             (%draw-clean-arc-2d c ox oy fx fy (if alert-p err-col in-col)
                                                 :thickness 2 :dashed-p alert-p)))))))))
             (when (insight-map-trace-deps-p map)
               (let ((cnt 0))
                 (dolist (se (%map-sub-edges map))
                   (when (and (< cnt cap) (string= (insight-subsystem-edge-source se) sel-id))
                     (let ((orct (gethash (insight-subsystem-edge-target se) (%map-bp-sub-rects map))))
                       (when orct
                         (incf cnt)
                         (multiple-value-bind (ox oy)
                             (%world-to-screen-2d map (+ (first orct) (* 0.5f0 (third orct)))
                                                  (+ (second orct) (* 0.5f0 (fourth orct))) w h)
                           (let ((alert-p (or (insight-subsystem-edge-cycle-p se)
                                              (plusp (length (insight-subsystem-edge-warning se))))))
                             (%draw-clean-arc-2d c fx fy ox oy (if alert-p err-col out-col)
                                                 :thickness 2 :dashed-p alert-p)))))))))))))
      ((eq kind :module)
       (let ((mr (and (%map-bp-mod-rects map) (gethash sel-id (%map-bp-mod-rects map)))))
         (when mr
           (multiple-value-bind (fx fy)
               (%world-to-screen-2d map (+ (first mr) (* 0.5f0 (third mr)))
                                    (+ (second mr) (* 0.5f0 (fourth mr))) w h)
             (when (insight-map-trace-callers-p map)
               (loop for e in (module-incoming-edges g sel-id)
                     for i below cap
                     for orct = (gethash (insight-edge-source e) (%map-bp-mod-rects map))
                     when orct do
                       (multiple-value-bind (ox oy)
                           (%world-to-screen-2d map (+ (first orct) (* 0.5f0 (third orct)))
                                                (+ (second orct) (* 0.5f0 (fourth orct))) w h)
                         (let ((alert-p (or (insight-edge-cycle-p e) (plusp (length (insight-edge-warning e))))))
                           (%draw-clean-arc-2d c ox oy fx fy (if alert-p err-col in-col)
                                               :thickness 2 :dashed-p alert-p)))))
             (when (insight-map-trace-deps-p map)
               (loop for e in (module-outgoing-edges g sel-id)
                     for i below cap
                     for orct = (gethash (insight-edge-target e) (%map-bp-mod-rects map))
                     when orct do
                       (multiple-value-bind (ox oy)
                           (%world-to-screen-2d map (+ (first orct) (* 0.5f0 (third orct)))
                                                (+ (second orct) (* 0.5f0 (fourth orct))) w h)
                         (let ((alert-p (or (insight-edge-cycle-p e) (plusp (length (insight-edge-warning e))))))
                           (%draw-clean-arc-2d c fx fy ox oy (if alert-p err-col out-col)
                                               :thickness 2 :dashed-p alert-p))))))))))))

(defun %render-blueprint-2d (map c theme w h)
  "Render 2D Architectural Blueprint across Semantic Zoom Levels 1 (Subsystems),
2 (File Tiles), and 3 (Unfolded File Symbols)."
  (let* ((g (insight-map-graph map))
         (level (insight-map-zoom-level map))
         (z (insight-map-zoom map))
         (bg (theme-well-base theme))
         (card-bg (theme-well-dim-bg theme))
         (tile-bg (mix-rgba card-bg bg 0.42f0))
         (fg (theme-well-fg theme))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (warn (theme-semantic-fg theme :warn :surface :well))
         (defc (theme-semantic-fg theme :def :surface :well))
         (err (theme-semantic-fg theme :err :surface :well))
         (hair (theme-hairline theme))
         (diff-set (diff-slice-module-set g (insight-map-diff-slice map)))
         (sub-rects (%map-bp-sub-rects map))
         (mod-rects (%map-bp-mod-rects map))
         (by-sub (make-hash-table :test #'equal))
         (max-sub-loc (max 1 (loop for s in (insight-graph-subsystems g) maximize (insight-subsystem-loc s)))))
    (canvas-clear c bg)
    ;; Subtle blueprint dot grid
    (let ((step (max 18 (round (* 36.0f0 (min 1.8f0 z))))))
      (let ((dot-col (mix-rgba hair bg 0.72f0))
            (ox (mod (round (+ (* 0.5f0 w) (%map-cam-x map))) step))
            (oy (mod (round (+ (* 0.5f0 h) (%map-cam-y map))) step)))
        (loop for gx from ox below w by step do
          (loop for gy from oy below h by step do
            (canvas-fill-rect c gx gy 2 2 dot-col)))))
    ;; Group visible modules by subsystem
    (dolist (m (insight-graph-modules g))
      (when (and mod-rects (gethash (insight-module-id m) mod-rects))
        (push m (gethash (insight-module-subsystem m) by-sub))))
    ;; 1. Subsystem Blueprint Cards (Level 1) OR Titled Rooms (Levels 2 & 3)
    (dolist (s (insight-graph-subsystems g))
      (let ((sr (and sub-rects (gethash (insight-subsystem-id s) sub-rects))))
        (when sr
          (destructuring-bind (wx wy ww wh) sr
            (multiple-value-bind (sx sy) (%world-to-screen-2d map wx wy w h)
              (let ((sw (round (* ww z)))
                    (sh (round (* wh z))))
                (when (and (> (+ sx sw) -12) (< sx (+ w 12))
                           (> (+ sy sh) -12) (< sy (+ h 12)))
                  (let* ((sid (insight-subsystem-id s))
                         (smods (gethash sid by-sub))
                         (sel-p (and (eq (insight-map-selected-kind map) :subsystem)
                                     (equal (insight-map-selected-id map) sid)))
                         (hov-p (and (eq (insight-map-hover-kind map) :subsystem)
                                     (equal (insight-map-hover-id map) sid))))
                    (multiple-value-bind (col dim-p pill-str pill-col)
                        (%sub-lens-visual map s smods theme diff-set)
                      (let* ((eff-bg (if (and dim-p (not sel-p)) (mix-rgba card-bg bg 0.55f0) card-bg))
                             (eff-col (if (and dim-p (not sel-p)) (mix-rgba col bg 0.60f0) col))
                             (border (cond (sel-p fg)
                                           (hov-p defc)
                                           (dim-p hair)
                                           (t (mix-rgba eff-col hair 0.35f0))))
                             (bthick (if sel-p 2 1)))
                        (canvas-fill-rect c sx sy sw sh eff-bg)
                        (canvas-fill-rect c (1+ sx) (1+ sy) (max 0 (- sw 2)) 4 eff-col)
                        (canvas-stroke-rect c sx sy sw sh bthick border)
                        ;; Room Header (always crisp and non-overlapping!)
                        (let ((title (%truncate-to-px c (insight-subsystem-name s) (- sw 16) :font :ui-bold)))
                          (canvas-draw-text c title (+ sx 8) (+ sy 9)
                                            (if (and dim-p (not sel-p)) muted fg) :font :ui-bold))
                        ;; LEVEL 1: Spacious Subsystem Card content
                        (when (and (eq level :subsystems) (> sh 42) (> sw 76))
                          (canvas-draw-text c (%truncate-to-px c pill-str (- sw 16) :font :mono-small)
                                            (+ sx 8) (+ sy 26)
                                            (if (and dim-p (not sel-p)) muted pill-col)
                                            :font :mono-small)
                          ;; Proportional LOC bar
                          (when (> sh 64)
                            (let* ((bw (max 16 (- sw 16)))
                                   (fw (max 5 (round (* bw (/ (float (insight-subsystem-loc s) 1.0f0)
                                                              (float max-sub-loc 1.0f0)))))))
                              (canvas-fill-rect c (+ sx 8) (+ sy 41) bw 4 bg)
                              (canvas-fill-rect c (+ sx 8) (+ sy 41) fw 4 eff-col)))
                          ;; 1-line deterministic summary blurb
                          (when (and (> sh 92) (> sw 125))
                            (canvas-draw-text c (%truncate-to-px c (subsystem-blurb s) (- sw 16) :font :ui-small)
                                              (+ sx 8) (+ sy 51) muted :font :ui-small))
                          ;; Top-3 hottest/largest file preview chips
                          (when (and (> sh 118) (> sw 120))
                            (let* ((top-files
                                     (subseq (sort (copy-list smods) #'>
                                                   :key (lambda (m) (+ (* (insight-module-commits-7d m) 250)
                                                                       (insight-module-loc m))))
                                             0 (min 3 (length smods))))
                                   (cy (+ sy 70)))
                              (dolist (tf top-files)
                                (when (> (+ cy 16) (- (+ sy sh) 6)) (return))
                                (canvas-fill-rect c (+ sx 8) cy (- sw 16) 15 tile-bg)
                                (let* ((rtxt (if (eq (insight-map-lens map) :changed)
                                                 (format nil "~Dc" (insight-module-commits-7d tf))
                                                 (format nil "~,1Fk" (/ (float (insight-module-loc tf) 1.0f0) 1000.0f0))))
                                       (rw-px (canvas-measure-text c rtxt :font :mono-small))
                                       (dname (%disambiguated-file-name tf top-files))
                                       (ltxt (%truncate-to-px c dname (- sw rw-px 30) :font :mono-small)))
                                  (canvas-draw-text c ltxt (+ sx 12) (+ cy 2)
                                                    (if (and dim-p (not sel-p)) muted fg) :font :mono-small)
                                  (canvas-draw-text c rtxt (- (+ sx sw) rw-px 12) (+ cy 2)
                                                    (if (>= (insight-module-commits-7d tf) 6) warn muted)
                                                    :font :mono-small))
                                (incf cy 18)))))
                        ;; Record subsystem hit box at Level 1 (or header strip at Levels 2 & 3!)
                        (if (eq level :subsystems)
                            (push (make-%rect-hit :kind :subsystem :id sid :x sx :y sy :w sw :h sh)
                                  (%map-rect-hits map))
                            (push (make-%rect-hit :kind :subsystem :id sid :x sx :y sy :w sw :h 26)
                                  (%map-rect-hits map)))))))))))))
    ;; 2. LEVELS 2 & 3: Nested Proportional File Tiles (+ Inline Symbols at Level 3!)
    (when (member level '(:files :symbols))
      (dolist (m (insight-graph-modules g))
        (let ((mr (and mod-rects (gethash (insight-module-id m) mod-rects))))
          (when mr
            (destructuring-bind (wx wy ww wh) mr
              (multiple-value-bind (mx my) (%world-to-screen-2d map wx wy w h)
                (let ((mw (round (* ww z)))
                      (mh (round (* wh z))))
                  (when (and (> (+ mx mw) -12) (< mx (+ w 12))
                             (> (+ my mh) -12) (< my (+ h 12)))
                    (let* ((mid (insight-module-id m))
                           (sel-p (and (eq (insight-map-selected-kind map) :module)
                                       (equal (insight-map-selected-id map) mid)))
                           (hov-p (and (eq (insight-map-hover-kind map) :module)
                                       (equal (insight-map-hover-id map) mid))))
                      (multiple-value-bind (col dim-p badge)
                          (%module-lens-visual map m theme diff-set)
                        (let* ((eff-bg (if (and dim-p (not sel-p)) (mix-rgba tile-bg bg 0.58f0) tile-bg))
                               (eff-col (if (and dim-p (not sel-p)) (mix-rgba col bg 0.65f0) col))
                               (border (cond (sel-p fg)
                                             (hov-p defc)
                                             (t (mix-rgba hair bg 0.35f0)))))
                          (canvas-fill-rect c mx my mw mh eff-bg)
                          (canvas-fill-rect c (1+ mx) (1+ my) (min 4 (max 2 (floor mw 18))) (max 0 (- mh 2)) eff-col)
                          (canvas-stroke-rect c mx my mw mh (if sel-p 2 1) border)
                          ;; File header label
                          (when (and (> mw 42) (> mh 15))
                            (let ((hdr (if (and (eq level :symbols) (> mw 150))
                                           (if (plusp (length (insight-module-package-name m)))
                                               (format nil "~A | :~A" (insight-module-name m) (insight-module-package-name m))
                                               (insight-module-name m))
                                           (insight-module-stem m))))
                              (canvas-draw-text c (%truncate-to-px c hdr (- mw 12) :font :mono-small)
                                                (+ mx 7) (+ my 3)
                                                (if (and dim-p (not sel-p)) muted fg) :font :mono-small)))
                          ;; Metric / badge subline
                          (when (and (> mw 56) (> mh 29))
                            (let ((sub (if (plusp (length badge))
                                           (format nil "~A | ~DL" badge (insight-module-loc m))
                                           (format nil "~DL | ~Dc" (insight-module-loc m) (insight-module-commits-7d m)))))
                              (canvas-draw-text c (%truncate-to-px c sub (- mw 12) :font :mono-small)
                                                (+ mx 7) (+ my 16)
                                                (if (plusp (length badge)) eff-col muted) :font :mono-small)))
                          ;; Record module hit box BEFORE inline symbol rows so symbol rows take hit priority!
                          (push (make-%rect-hit :kind :module :id mid :x mx :y my :w mw :h mh)
                                (%map-rect-hits map))
                          ;; LEVEL 3 (:symbols): Unfold inline file docstring + clickable Top-Level Forms!
                          (when (and (eq level :symbols) (> mw 110) (> mh 54))
                            (let ((iy (+ my 31)))
                              ;; Optional 1-line file docstring strip
                              (when (and (> mh 76) (plusp (length (insight-module-doc m))))
                                (canvas-draw-text c (%truncate-to-px c (insight-module-doc m) (- mw 14) :font :ui-small)
                                                  (+ mx 7) iy muted :font :ui-small)
                                (incf iy 15))
                              (canvas-draw-line c (+ mx 6) iy (- (+ mx mw) 6) iy hair :thickness 1)
                              (incf iy 4)
                              (dolist (sym (insight-module-symbols m))
                                (when (> (+ iy 15) (- (+ my mh) 4)) (return))
                                (let* ((kstr (string-upcase (symbol-name (insight-symbol-kind sym))))
                                       (lstr (format nil ":~D" (insight-symbol-line sym)))
                                       (lw-px (canvas-measure-text c lstr :font :mono-small))
                                       (row-txt (format nil "~A ~A" kstr (insight-symbol-name sym))))
                                  (canvas-fill-rect c (+ mx 7) iy (- mw 14) 14 card-bg)
                                  (canvas-draw-text c (%truncate-to-px c row-txt (- mw lw-px 24) :font :mono-small)
                                                    (+ mx 10) (+ iy 1)
                                                    (if (member (insight-symbol-kind sym) '(:defclass :defstruct :command))
                                                        warn fg)
                                                    :font :mono-small)
                                  (canvas-draw-text c lstr (- (+ mx mw) lw-px 10) (+ iy 1) muted :font :mono-small)
                                  (push (make-%rect-hit :kind :symbol :id mid
                                                        :x (+ mx 7) :y iy :w (- mw 14) :h 14
                                                        :line (insight-symbol-line sym))
                                        (%map-rect-hits map)))
                                (incf iy 16)))))))))))))))
    ;; 3. Optional Subsystem Flow overlay (only when explicitly enabled AND nothing selected)
    (when (and (insight-map-show-flow-p map) (null (insight-map-selected-id map)))
      (dolist (se (%map-sub-edges map))
        (when (>= (insight-subsystem-edge-weight se) 3)
          (let ((sa (gethash (insight-subsystem-edge-source se) sub-rects))
                (sb (gethash (insight-subsystem-edge-target se) sub-rects)))
            (when (and sa sb)
              (multiple-value-bind (x0 y0)
                  (%world-to-screen-2d map (+ (first sa) (* 0.5f0 (third sa)))
                                       (+ (second sa) (* 0.5f0 (fourth sa))) w h)
                (multiple-value-bind (x1 y1)
                    (%world-to-screen-2d map (+ (first sb) (* 0.5f0 (third sb)))
                                         (+ (second sb) (* 0.5f0 (fourth sb))) w h)
                  (%draw-clean-arc-2d c x0 y0 x1 y1
                                      (if (insight-subsystem-edge-cycle-p se)
                                          (mix-rgba err bg 0.35f0)
                                          (mix-rgba defc bg 0.45f0))
                                      :thickness 2 :dashed-p (insight-subsystem-edge-cycle-p se)))))))))
    ;; 4. Calm On-Demand Dependency Traces (ONLY when a subsystem or module is selected!)
    (when (insight-map-selected-id map)
      (%draw-selection-traces-2d map c theme w h))))

;;; ---------------------------------------------------------------------------
;;; 8. Optional 2.5D Elevation Renderer (Exact same Lens + Split Traces!)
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
                    (dotimes (i 4)
                      (when (> (svref by i) (svref by fi)) (setf fi i)))
                    (let* ((pi1 (mod (+ fi 3) 4))
                           (ni1 (mod (+ fi 1) 4))
                           (bi  (mod (+ fi 2) 4))
                           (li  (if (< (svref bx pi1) (svref bx ni1)) pi1 ni1))
                           (ri  (if (= li pi1) ni1 pi1)))
                      (%fill-convex-quad canvas
                                         (svref bx li) (svref by li)
                                         (svref bx fi) (svref by fi)
                                         (svref tx fi) (svref ty fi)
                                         (svref tx li) (svref ty li)
                                         left)
                      (%fill-convex-quad canvas
                                         (svref bx fi) (svref by fi)
                                         (svref bx ri) (svref by ri)
                                         (svref tx ri) (svref ty ri)
                                         (svref tx fi) (svref ty fi)
                                         right)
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
                      (%fill-convex-quad canvas
                                         (svref tx bi) (svref ty bi)
                                         (svref tx ri) (svref ty ri)
                                         (svref tx fi) (svref ty fi)
                                         (svref tx li) (svref ty li)
                                         top)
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

(defun %render-elevation-25d (map c theme w h)
  "Render optional 2.5D Isometric Elevation using the exact same Question Lens & split traces."
  (let* ((g (insight-map-graph map))
         (bg (theme-well-base theme))
         (grid-col (mix-rgba (theme-hairline theme) bg 0.65f0))
         (pad-top (theme-well-dim-bg theme))
         (pad-left (%rgba-scale pad-top 0.84f0))
         (pad-right (%rgba-scale pad-top 0.66f0))
         (fg (theme-well-fg theme))
         (in-col (theme-semantic-fg theme :def :surface :well))
         (out-col (theme-semantic-fg theme :warn :surface :well))
         (err-col (theme-semantic-fg theme :err :surface :well))
         (diff-set (diff-slice-module-set g (insight-map-diff-slice map)))
         (light-p (theme-chrome-light-p theme)))
    (canvas-clear c bg)
    ;; Ground grid
    (let ((ws (insight-graph-world-size g)))
      (loop for v from 0.0f0 to ws by 12.0f0 do
        (multiple-value-bind (ax ay) (%iso-project map v 0.0f0 0.0f0 w h)
          (multiple-value-bind (bx by) (%iso-project map v ws 0.0f0 w h)
            (canvas-draw-line c ax ay bx by grid-col :thickness 1)))
        (multiple-value-bind (cx cy) (%iso-project map 0.0f0 v 0.0f0 w h)
          (multiple-value-bind (dx dy) (%iso-project map ws v 0.0f0 w h)
            (canvas-draw-line c cx cy dx dy grid-col :thickness 1)))))
    ;; Subsystem pads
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
                         :selected-p (and (eq (insight-map-selected-kind map) :subsystem)
                                          (equal (insight-map-selected-id map) (insight-subsystem-id s)))
                         :record-kind :subsystem :record-id (insight-subsystem-id s))))
    ;; Modules back-to-front
    (let* ((mods (remove-if-not (lambda (m) (plusp (insight-module-ww m)))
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
               (sel-p (and (eq (insight-map-selected-kind map) :module)
                           (equal id (insight-map-selected-id map))))
               (hov-p (and (eq (insight-map-hover-kind map) :module)
                           (equal id (insight-map-hover-id map))))
               (z1 (+ 1.0f0 (if (eq (insight-module-role m) :test)
                                (min 1.9f0 (* (insight-module-stories m) 0.25f0))
                                (insight-module-stories m)))))
          (multiple-value-bind (col dim-p badge) (%module-lens-visual map m theme diff-set)
            (declare (ignore badge))
            (let* ((eff (if dim-p (mix-rgba col bg 0.72f0) col))
                   (top (%rgba-scale eff (if light-p 1.08f0 1.15f0)))
                   (left (%rgba-scale eff 0.84f0))
                   (right (%rgba-scale eff 0.62f0))
                   (stroke (if dim-p (mix-rgba bg (theme-hairline theme) 0.35f0) (theme-hairline theme))))
              (%draw-iso-prism map c
                               (insight-module-wx m) (insight-module-wy m)
                               (insight-module-ww m) (insight-module-wh m)
                               1.0f0 z1 w h
                               top left right stroke
                               :selected-p sel-p :hovered-p hov-p
                               :lit-p (and (not dim-p) (member (insight-module-live-state m) '(:loaded :redefined)))
                               :windows-p (not (eq (insight-module-role m) :test))
                               :record-kind :module :record-id id)))))
      ;; Calm on-demand split Callers/Deps arcs in 2.5D (ONLY when selected!)
      (when (and (eq (insight-map-selected-kind map) :module) (insight-map-selected-id map))
        (let* ((fid (insight-map-selected-id map))
               (fm (find-insight-module g fid))
               (cap (%map-trace-cap map)))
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
                                 (%draw-quad-bezier c sx sy mx my ex ey col :thickness 2 :dashed-p alert-p)
                                 (canvas-fill-disc c ex ey 3 col)))))))
                  (when (insight-map-trace-callers-p map)
                    (loop for e in (module-incoming-edges g fid) for i below cap do
                      (draw-arc (find-insight-module g (insight-edge-source e)) :in
                                (insight-edge-cycle-p e) (insight-edge-warning e))))
                  (when (insight-map-trace-deps-p map)
                    (loop for e in (module-outgoing-edges g fid) for i below cap do
                      (draw-arc (find-insight-module g (insight-edge-target e)) :out
                                (insight-edge-cycle-p e) (insight-edge-warning e))))))))))
      ;; Subsystem labels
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
      ;; Selected / tallest module labels
      (dolist (m sorted-mods)
        (let* ((id (insight-module-id m))
               (sel-p (and (eq (insight-map-selected-kind map) :module)
                           (equal id (insight-map-selected-id map))))
               (hov-p (and (eq (insight-map-hover-kind map) :module)
                           (equal id (insight-map-hover-id map)))))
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
                  (canvas-draw-text c txt (+ bx 4) (+ by 2) lfg :font :mono-small))))))))))

;;; ---------------------------------------------------------------------------
;;; 9. Offscreen Cache Dispatcher & UI-NODE Lifecycle (0 B Idle Render!)
;;; ---------------------------------------------------------------------------

(defun %rebuild-map-cache (map theme w h)
  "Render active 2D Blueprint / ~/Repos Workspace / 2.5D Elevation into offscreen cache."
  (when (or (<= w 4) (<= h 4)) (return-from %rebuild-map-cache nil))
  (when (or (null (%map-cache-canvas map))
            (/= (%map-cache-w map) w)
            (/= (%map-cache-h map) h))
    (when (%map-cache-canvas map)
      (ignore-errors (destroy-rgba-canvas (%map-cache-canvas map))))
    (setf (%map-cache-canvas map) (make-rgba-canvas w h)
          (%map-cache-w map) w
          (%map-cache-h map) h))
  (let ((c (%map-cache-canvas map)))
    (setf (%map-hit-list map) nil
          (%map-rect-hits map) nil)
    (cond
      ((and (not (insight-map-mode-25d-p map))
            (eq (insight-map-zoom-level map) :workspace)
            (insight-map-workspace map))
       (%render-workspace-2d map c theme w h))
      ((null (insight-map-graph map))
       (canvas-clear c (theme-well-base theme))
       (canvas-draw-text c "Indexing repository... (Scroll out to browse ~/Repos)"
                         20 (floor h 2) (theme-well-fg theme) :font :ui))
      ((insight-map-mode-25d-p map)
       (%render-elevation-25d map c theme w h))
      (t
       (%render-blueprint-2d map c theme w h)))
    (setf (insight-map-dirty-p map) nil
          (%map-cache-theme map) theme)
    c))

(defmethod ui-layout :after ((map ui-insight-map) x y w h)
  (declare (ignore x y))
  (when (and (%map-needs-fit-p map) (> w 60) (> h 60) (insight-map-graph map))
    (insight-map-fit map))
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

;;; ---------------------------------------------------------------------------
;;; 10. Hit-Testing, Zoom-Around-Cursor, and Keyboard Ergonomics
;;; ---------------------------------------------------------------------------

(defun %map-hit-test (map lx ly)
  "Return (VALUES KIND ID LINE) for local canvas point (LX, LY), or NIL."
  (if (insight-map-mode-25d-p map)
      (dolist (h (%map-hit-list map))
        (when (%point-in-poly-p lx ly (%hit-entry-xs h) (%hit-entry-ys h) 6)
          (return-from %map-hit-test (values (%hit-entry-kind h) (%hit-entry-id h) 1))))
      ;; %map-rect-hits has last-drawn (highest priority: symbols > files > subsystems > repos) at head!
      (dolist (h (%map-rect-hits map))
        (when (and (>= lx (%rect-hit-x h)) (<= lx (+ (%rect-hit-x h) (%rect-hit-w h)))
                   (>= ly (%rect-hit-y h)) (<= ly (+ (%rect-hit-y h) (%rect-hit-h h))))
          (return-from %map-hit-test (values (%rect-hit-kind h) (%rect-hit-id h) (%rect-hit-line h))))))
  (values nil nil 1))

(defun %zoom-at-point (map factor lx ly)
  "Zoom MAP by FACTOR anchored smoothly around local point (LX, LY)."
  (let* ((old-z (insight-map-zoom map))
         (old-lvl (insight-map-zoom-level map))
         (min-z (if (and (not (insight-map-mode-25d-p map)) (insight-map-workspace map)) 0.36f0 0.42f0))
         (max-z (if (insight-map-mode-25d-p map) 2.8f0 5.0f0))
         (new-z (max min-z (min max-z (* old-z factor)))))
    (unless (= new-z old-z)
      ;; Check workspace -> repo dive when zooming IN past 0.62 over a repo card!
      (when (and (eq old-lvl :workspace) (>= new-z 0.62f0))
        (multiple-value-bind (hk hid) (%map-hit-test map lx ly)
          (when (and (eq hk :repo) hid (%map-on-open-repo map))
            (let ((g (insight-map-graph map)))
              (unless (and g (string= (insight-graph-repo-id g) hid))
                (funcall (%map-on-open-repo map) hid)
                (return-from %zoom-at-point t))))))
      (if (or (insight-map-mode-25d-p map)
              (eq old-lvl :workspace)
              (< new-z 0.62f0))
          ;; Reset pan cleanly when crossing into ~/Repos workspace overview
          (progn
            (setf (insight-map-zoom map) new-z)
            (when (and (not (eq old-lvl :workspace)) (< new-z 0.62f0))
              (setf (%map-cam-x map) 0.0f0 (%map-cam-y map) 0.0f0)))
          ;; Anchor 2D Blueprint zoom around cursor (LX, LY)
          (let* ((cw (max 1 (ui-w map)))
                 (ch (max 1 (ui-h map)))
                 (rel-x (- (float lx 1.0f0) (* 0.5f0 cw) (%map-cam-x map)))
                 (rel-y (- (float ly 1.0f0) (* 0.5f0 ch) (%map-cam-y map)))
                 (ratio (/ new-z old-z)))
            (setf (insight-map-zoom map) new-z
                  (%map-cam-x map) (- (float lx 1.0f0) (* 0.5f0 cw) (* rel-x ratio))
                  (%map-cam-y map) (- (float ly 1.0f0) (* 0.5f0 ch) (* rel-y ratio)))))
      (%notify-zoom-change map)
      (insight-map-invalidate map))))

(defmethod ui-handle-pointer ((map ui-insight-map) phase x y button mods)
  (declare (ignore mods))
  (let ((root (ui-root-of map)))
    (unless root (return-from ui-handle-pointer nil))
    (let ((lx (- x (ui-draw-x map root)))
          (ly (- y (ui-draw-y map root))))
      (setf (%map-hover-lx map) lx (%map-hover-ly map) ly)
      (case phase
        (:down
         (when (eql button 272)
           (ui-focus root map)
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
             (multiple-value-bind (hk hid) (%map-hit-test map lx ly)
               (let ((eff-k (if (eq hk :symbol) :module hk)))
                 (unless (and (eq eff-k (insight-map-hover-kind map))
                              (equal hid (insight-map-hover-id map)))
                   (setf (insight-map-hover-kind map) eff-k
                         (insight-map-hover-id map) hid)
                   (insight-map-invalidate map)))
               nil)))
        (:up
         (when (%map-dragging-p map)
           (let ((was-moved (%map-moved-p map)))
             (setf (%map-dragging-p map) nil (%map-moved-p map) nil)
             (unless was-moved
               (multiple-value-bind (hk hid hline) (%map-hit-test map lx ly)
                 (cond
                   ((null hk)
                    (insight-map-clear-selection map :notify-p t))
                   ;; Clicking an unfolded Level-3 symbol row jumps straight to that line!
                   ((eq hk :symbol)
                    (insight-map-select-item map :module hid :notify-p t)
                    (when (%map-on-activate map)
                      (funcall (%map-on-activate map) hid hline)))
                   (t
                    (let* ((now (truncate (* (get-internal-real-time) 1000)
                                          internal-time-units-per-second))
                           (dbl-p (and (equal hid (%map-last-click-id map))
                                       (< (- now (%map-last-click-ms map)) 420))))
                      (setf (%map-last-click-id map) (if dbl-p nil hid)
                            (%map-last-click-ms map) now)
                      (cond
                        ((and dbl-p (eq hk :repo))
                         (when (%map-on-open-repo map)
                           (funcall (%map-on-open-repo map) hid)))
                        ((and dbl-p (eq hk :subsystem))
                         (insight-map-select-item map :subsystem hid :notify-p t)
                         (insight-map-zoom-to-subsystem map hid))
                        ((and dbl-p (eq hk :module))
                         (insight-map-select-item map :module hid :notify-p t)
                         (if (and (not (insight-map-mode-25d-p map))
                                  (not (eq (insight-map-zoom-level map) :symbols)))
                             (insight-map-zoom-to-module map hid :detail-p t)
                             (when (%map-on-toggle-focus map)
                               (funcall (%map-on-toggle-focus map) hid))))
                        (t
                         (insight-map-select-item map hk hid :notify-p t)))))))))
           t))
        (t nil)))))

(defmethod ui-handle-scroll ((map ui-insight-map) dx dy discrete)
  (declare (ignore dx))
  (let* ((step (if (not (zerop discrete)) discrete (if (plusp dy) 1 -1)))
         (factor (if (minusp step) 1.16f0 0.86f0))
         (lx (if (plusp (%map-hover-lx map)) (%map-hover-lx map) (floor (max 1 (ui-w map)) 2)))
         (ly (if (plusp (%map-hover-ly map)) (%map-hover-ly map) (floor (max 1 (ui-h map)) 2))))
    (%zoom-at-point map factor lx ly)
    t))

(defmethod ui-handle-key ((map ui-insight-map) kc ks mods state)
  (declare (ignore kc mods))
  (when (eq state :pressed)
    (case ks
      (#xff1b                                         ; Escape -> clear selection & close drawer
       (insight-map-clear-selection map :notify-p t) t)
      ((#x72 #x52)                                    ; r / R -> rotate in 2.5D
       (when (insight-map-mode-25d-p map)
         (insight-map-rotate map 1) t))
      ((#x66 #x46) (insight-map-fit map) t)           ; f / F -> Fit repo
      ((#x2b #x3d)                                    ; + / = -> Zoom in
       (%zoom-at-point map 1.20f0 (floor (max 1 (ui-w map)) 2) (floor (max 1 (ui-h map)) 2)) t)
      ((#x2d)                                         ; - -> Zoom out (all the way to ~/Repos!)
       (%zoom-at-point map 0.83f0 (floor (max 1 (ui-w map)) 2) (floor (max 1 (ui-h map)) 2)) t)
      (#xff09                                         ; Tab -> toggle Blueprint / Focus
       (when (%map-on-toggle-focus map)
         (funcall (%map-on-toggle-focus map) (insight-map-selected-id map))
         t))
      (#xff0d                                         ; Return -> Jump to Code / Open Repo / Zoom Sub
       (let ((k (insight-map-selected-kind map))
             (id (insight-map-selected-id map)))
         (cond
           ((and (eq k :repo) id (%map-on-open-repo map))
            (funcall (%map-on-open-repo map) id) t)
           ((and (eq k :subsystem) id)
            (insight-map-zoom-to-subsystem map id) t)
           ((and (eq k :module) id (%map-on-activate map))
            (funcall (%map-on-activate map) id 1) t))))
      (t nil))))
