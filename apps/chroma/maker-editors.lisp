;;;; CHROMA Wave 5 Track 1: Metasprite + Animator + Hitbox Studio (SPR)
;;;; & Multi-Paradigm Map / UI Layout Editor (MAP/UI).
;;;;
;;;; Provides native Generix Motif widgets with 0-B idle allocation and
;;;; zero-reset live VRAM hot-patching:
;;;;   - UI-CHROMA-METASPRITE-EDITOR
;;;;       * 8x8 (1 tile), 8x16 (1x2 tiles), 16x16 (2x2 tiles) size modes
;;;;       * Up to 4 animation frames (F0..F3 + +FRM clone button)
;;;;       * Interactive sprite-local hitbox overlay (x y w h) + HB toggle
;;;;       * Clickable zoom pixel painter + 4-color OBJ palette bar
;;;;       * Live zero-reset VRAM tile hot-patch via CHROMA-HOT-PATCH-TILE
;;;;       * EXPORT-METASPRITE-LISP -> parseable (DEFTILE ...) + (DEFMETASPRITE ...)
;;;;   - UI-CHROMA-LAYOUT-EDITOR
;;;;       * :ROOM (20x18 top-down room + '#' solid collision + actors/exits)
;;;;       * :STRIP (32x18 scrolling shmup/platformer BG strip + scroll-x pan)
;;;;       * :TERMINAL (20x18 BG/Window HUD & Drug-Wars/Space-Traders table stamps)
;;;;       * Live zero-reset BG VRAM hot-patch via CHROMA-HOT-PATCH-TILEMAP
;;;;       * EXPORT-LAYOUT-LISP -> parseable (DEFSCENE ...) / (DEFMAP ...)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Shared Constants & Machine Resolution (Zero-Alloc Static Labels)
;;; ---------------------------------------------------------------------------

(defparameter *%spr-mode-keywords* #(:8x8 :8x16 :16x16))
(defparameter *%spr-mode-labels*   #("8x8" "8x16" "16x16"))
(defparameter *%spr-frame-labels*  #("F0" "F1" "F2" "F3"))
(defparameter *%spr-swatch-labels* #("C0 ." "C1 1" "C2 2" "C3 3"))

(defparameter *%lay-mode-keywords* #(:room :strip :terminal))
(defparameter *%lay-mode-labels*   #("ROOM" "STRIP" "TERM"))
(defparameter *%lay-room-tools*    #("TILE" "SOLID" "FLR" "WAL" "PTH"))
(defparameter *%lay-strip-tools*   #("<<" "<" ">" ">>" "T0" "T3" "T4"))
(defparameter *%lay-term-tools*    #("BDR" "HDR" "ROW" "VAL" "HUD"))
(defparameter *%lay-term-stamps*   #(:border :header :row :value))

;; Preview colors for terminal cell roles (indexed by CGB BG palette / tile)
(defparameter *%lay-term-tile-rgba*
  #(#x182234FF  ; 0: row cell (deep slate)
    #x385880FF  ; 1: accent
    #x284860FF  ; 2: sub-panel
    #x90A8C8FF  ; 3: border frame (crisp steel)
    #xD89838FF  ; 4: header bar (amber gold)
    #x38D090FF  ; 5: value cell (emerald green)
    #x6880A0FF  ; 6: divider
    #xE06078FF) ; 7: alert
  "Preview RGBA colors for terminal HUD/table cells in UI-CHROMA-LAYOUT-EDITOR.")

(defun %maker-resolve-machine (explicit-machine app)
  "Resolve live GBC machine from EXPLICIT-MACHINE, (GBC:STUDIO-MACHINE APP),
or GBC:*ACTIVE-GBC-STUDIO*."
  (or explicit-machine
      (and app (fboundp 'gbc:studio-machine) (ignore-errors (gbc:studio-machine app)))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (ignore-errors (gbc:studio-machine gbc:*active-gbc-studio*)))))

;;; ---------------------------------------------------------------------------
;;; 2. Widget 1: UI-CHROMA-METASPRITE-EDITOR (SPR Studio)
;;; ---------------------------------------------------------------------------

(defun %make-metasprite-frame-buf ()
  "Allocate a 16x16 (256-byte) pixel buffer for one metasprite animation frame."
  (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defun %metasprite-mode-dims (mode)
  "Return (VALUES spr-w spr-h tiles-x tiles-y) for SIZE-MODE."
  (ecase mode
    (:8x8   (values  8  8 1 1))
    (:8x16  (values  8 16 1 2))
    (:16x16 (values 16 16 2 2))))

(defun %metasprite-clamp-hitbox (hb mode)
  "Normalize and clamp hitbox (X Y W H) to sprite-local pixel bounds of MODE."
  (multiple-value-bind (sw sh) (%metasprite-mode-dims mode)
    (let* ((raw-x (if (and (consp hb) (integerp (first hb))) (first hb) 1))
           (raw-y (if (and (consp hb) (integerp (second hb))) (second hb) 1))
           (raw-w (if (and (consp hb) (integerp (third hb))) (third hb) (max 1 (- sw 2))))
           (raw-h (if (and (consp hb) (integerp (fourth hb))) (fourth hb) (max 1 (- sh 2))))
           (x (max 0 (min (1- sw) raw-x)))
           (y (max 0 (min (1- sh) raw-y)))
           (w (max 1 (min (- sw x) raw-w)))
           (h (max 1 (min (- sh y) raw-h))))
      (list x y w h))))

(defclass ui-chroma-metasprite-editor (generix.ui:ui-node)
  ((app              :initarg :app              :initform nil
                     :accessor metasprite-editor-app)
   (live-machine     :initarg :machine          :initform nil
                     :accessor metasprite-editor-machine)
   (live-patch-p     :initarg :live-patch-p     :initform t
                     :accessor metasprite-editor-live-patch-p)
   (sprite-name      :initarg :sprite-name      :initform "hero-ship"
                     :accessor metasprite-editor-name)
   (size-mode        :initarg :size-mode        :initform :16x16
                     :reader metasprite-editor-size-mode)
   (frames           :initarg :frames           :initform nil
                     :accessor metasprite-editor-frames)
   (active-frame     :initarg :active-frame     :initform 0
                     :reader metasprite-editor-active-frame)
   (hitbox           :initarg :hitbox           :initform (list 2 2 12 12)
                     :reader metasprite-editor-hitbox)
   (hitbox-visible-p :initarg :hitbox-visible-p :initform t
                     :reader metasprite-editor-hitbox-visible-p)
   (hitbox-edit-p    :initarg :hitbox-edit-p    :initform nil
                     :accessor metasprite-editor-hitbox-edit-p)
   (active-color     :initarg :active-color     :initform 3
                     :accessor metasprite-editor-active-color)
   (tile-base        :initarg :tile-base        :initform 1
                     :accessor metasprite-editor-tile-base)
   (vram-bank        :initarg :vram-bank        :initform 0
                     :accessor metasprite-editor-vram-bank)
   (obj-palette-idx  :initarg :obj-palette      :initform 0
                     :accessor metasprite-editor-obj-palette)
   (preview-palette  :initarg :palette
                     :initform (make-array 4 :element-type '(unsigned-byte 16)
                                             :initial-contents '(#x0000 #x7F98 #x2E7D #x1084))
                     :accessor metasprite-editor-palette)
   (on-change        :initarg :on-change        :initform nil
                     :accessor metasprite-editor-on-change)
   ;; Pre-allocated / cached fields for strictly 0-B idle rendering
   (tile-scratch     :initform (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
                     :reader %metasprite-tile-scratch)
   (cached-header    :initform "" :accessor %metasprite-cached-header)
   (cached-hb-label  :initform "" :accessor %metasprite-cached-hb-label))
  (:default-initargs :focusable-p t :min-w 340 :min-h 260 :weight 1)
  (:documentation "Interactive Motif metasprite, multi-frame animator (up to 4 frames),
and hitbox editor with 8x8/8x16/16x16 modes, live VRAM hot-patch, and 0-B idle allocation."))

(defun %metasprite-refresh-cache (ed)
  "Recompute cached header & hitbox display strings (only called on state mutation)."
  (let* ((mode (metasprite-editor-size-mode ed))
         (nframes (length (metasprite-editor-frames ed)))
         (af (metasprite-editor-active-frame ed))
         (hb (metasprite-editor-hitbox ed)))
    (setf (%metasprite-cached-header ed)
          (format nil "SPR: ~A [~A F~D/~D T#$~2,'0X B~D ~:[OFF~;LIVE~]]"
                  (metasprite-editor-name ed)
                  (ecase mode (:8x8 "8x8") (:8x16 "8x16") (:16x16 "16x16"))
                  af nframes
                  (metasprite-editor-tile-base ed)
                  (metasprite-editor-vram-bank ed)
                  (metasprite-editor-live-patch-p ed))
          (%metasprite-cached-hb-label ed)
          (format nil "HB ~:[OFF~;ON ~]: ~D,~D ~Dx~D"
                  (metasprite-editor-hitbox-visible-p ed)
                  (first hb) (second hb) (third hb) (fourth hb))))
  ed)

(defun %normalize-metasprite-frames (raw)
  "Normalize RAW frames sequence into a simple-vector of 1..4 256-byte u8 buffers."
  (let ((lst (cond
               ((null raw) (list (%make-metasprite-frame-buf)))
               ((vectorp raw) (coerce raw 'list))
               ((listp raw) raw)
               (t (list (%make-metasprite-frame-buf))))))
    (let* ((trimmed (subseq lst 0 (min 4 (max 1 (length lst)))))
           (vec (make-array (length trimmed))))
      (loop for f in trimmed for i from 0 do
        (setf (aref vec i)
              (if (and (typep f '(simple-array (unsigned-byte 8) (*)))
                       (= (length f) 256))
                  f
                  (let ((buf (%make-metasprite-frame-buf)))
                    (when (or (vectorp f) (listp f))
                      (let ((n (min 256 (length f))))
                        (if (listp f)
                            (loop for b in f for k from 0 below n
                                  do (setf (aref buf k) (logand b 3)))
                            (dotimes (k n)
                              (setf (aref buf k) (logand (aref f k) 3))))))
                    buf))))
      vec)))

(defmethod initialize-instance :after ((ed ui-chroma-metasprite-editor) &key)
  (let ((mode (slot-value ed 'size-mode)))
    (unless (member mode '(:8x8 :8x16 :16x16))
      (setf (slot-value ed 'size-mode) :16x16)))
  (setf (slot-value ed 'frames) (%normalize-metasprite-frames (slot-value ed 'frames)))
  (let ((max-f (1- (length (slot-value ed 'frames)))))
    (setf (slot-value ed 'active-frame)
          (max 0 (min max-f (or (slot-value ed 'active-frame) 0)))))
  (setf (slot-value ed 'hitbox)
        (%metasprite-clamp-hitbox (slot-value ed 'hitbox) (slot-value ed 'size-mode))
        (slot-value ed 'hitbox-visible-p)
        (and (slot-value ed 'hitbox-visible-p) t))
  (%metasprite-refresh-cache ed))

(defun %metasprite-active-buf (ed)
  (let* ((frames (metasprite-editor-frames ed))
         (idx (max 0 (min (1- (length frames)) (metasprite-editor-active-frame ed)))))
    (aref frames idx)))

(defun %metasprite-encode-subtile (frame-buf tile-x tile-y &optional out16)
  "Encode the 8x8 sub-tile at (TILE-X*8, TILE-Y*8) in 16x16 FRAME-BUF into 16 GB 2bpp bytes."
  (let ((out (or out16 (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
        (ox (* tile-x 8))
        (oy (* tile-y 8)))
    (dotimes (y 8 out)
      (let ((lo 0) (hi 0)
            (row-off (* (+ oy y) 16)))
        (dotimes (x 8)
          (let ((c (logand (aref frame-buf (+ row-off ox x)) 3))
                (bit-pos (- 7 x)))
            (when (logbitp 0 c) (setf lo (logior lo (ash 1 bit-pos))))
            (when (logbitp 1 c) (setf hi (logior hi (ash 1 bit-pos))))))
        (setf (aref out (* y 2)) lo
              (aref out (1+ (* y 2))) hi)))))

(defun %metasprite-subtile-index (mode tile-x tile-y)
  "Return linear sub-tile offset (0..3) within MODE for sub-tile (TILE-X, TILE-Y)."
  (ecase mode
    (:8x8   0)
    (:8x16  tile-y)
    (:16x16 (+ (* tile-y 2) tile-x))))

(defun %metasprite-patch-subtile-live (ed tile-x tile-y)
  "Live-patch a single 8x8 sub-tile of ED's active frame into VRAM via CHROMA-HOT-PATCH-TILE."
  (when (metasprite-editor-live-patch-p ed)
    (let ((m (%maker-resolve-machine (metasprite-editor-machine ed)
                                     (metasprite-editor-app ed))))
      (when (and m (gbc:gbc-open-p m))
        (let* ((mode (metasprite-editor-size-mode ed))
               (sub-idx (%metasprite-subtile-index mode tile-x tile-y))
               (vram-idx (+ (metasprite-editor-tile-base ed) sub-idx))
               (bytes16 (%metasprite-encode-subtile (%metasprite-active-buf ed)
                                                    tile-x tile-y
                                                    (%metasprite-tile-scratch ed))))
          (when (<= 0 vram-idx 383)
            (ignore-errors
              (chroma-hot-patch-tile m vram-idx bytes16
                                     :vram-bank (max 0 (min 1 (metasprite-editor-vram-bank ed))))))))))
  ed)

(defun %metasprite-patch-all-live (ed)
  "Live-patch all active sub-tiles (1, 2, or 4) of ED's current frame into VRAM."
  (when (metasprite-editor-live-patch-p ed)
    (multiple-value-bind (sw sh tx-count ty-count)
        (%metasprite-mode-dims (metasprite-editor-size-mode ed))
      (declare (ignore sw sh))
      (dotimes (ty ty-count)
        (dotimes (tx tx-count)
          (%metasprite-patch-subtile-live ed tx ty)))))
  ed)

(defmethod (setf metasprite-editor-size-mode) (mode (ed ui-chroma-metasprite-editor))
  (unless (member mode '(:8x8 :8x16 :16x16))
    (error 'chroma-error
           :format-control "Invalid metasprite size-mode ~S (expected :8x8, :8x16, or :16x16)."
           :format-arguments (list mode)))
  (setf (slot-value ed 'size-mode) mode
        (slot-value ed 'hitbox) (%metasprite-clamp-hitbox (slot-value ed 'hitbox) mode))
  (%metasprite-refresh-cache ed)
  (%metasprite-patch-all-live ed)
  (when (metasprite-editor-on-change ed)
    (funcall (metasprite-editor-on-change ed) ed))
  (generix.ui:ui-invalidate ed)
  mode)

(defmethod (setf metasprite-editor-active-frame) (idx (ed ui-chroma-metasprite-editor))
  (let* ((n (length (metasprite-editor-frames ed)))
         (clamped (max 0 (min (1- n) idx))))
    (setf (slot-value ed 'active-frame) clamped)
    (%metasprite-refresh-cache ed)
    (%metasprite-patch-all-live ed)
    (when (metasprite-editor-on-change ed)
      (funcall (metasprite-editor-on-change ed) ed))
    (generix.ui:ui-invalidate ed)
    clamped))

(defmethod (setf metasprite-editor-hitbox) (hb (ed ui-chroma-metasprite-editor))
  (let ((clamped (%metasprite-clamp-hitbox hb (metasprite-editor-size-mode ed))))
    (setf (slot-value ed 'hitbox) clamped)
    (%metasprite-refresh-cache ed)
    (when (metasprite-editor-on-change ed)
      (funcall (metasprite-editor-on-change ed) ed))
    (generix.ui:ui-invalidate ed)
    clamped))

(defmethod (setf metasprite-editor-hitbox-visible-p) (val (ed ui-chroma-metasprite-editor))
  (let ((flag (and val t)))
    (setf (slot-value ed 'hitbox-visible-p) flag)
    (%metasprite-refresh-cache ed)
    (generix.ui:ui-invalidate ed)
    flag))

(defun %metasprite-add-frame (ed)
  "Clone ED's active frame into a new animation frame (up to 4 frames) and select it."
  (let* ((old (metasprite-editor-frames ed))
         (n (length old)))
    (when (< n 4)
      (let ((next (make-array (1+ n)))
            (copy (%make-metasprite-frame-buf)))
        (dotimes (i n)
          (setf (aref next i) (aref old i)))
        (replace copy (%metasprite-active-buf ed))
        (setf (aref next n) copy
              (metasprite-editor-frames ed) next
              (slot-value ed 'active-frame) n)
        (%metasprite-refresh-cache ed)
        (%metasprite-patch-all-live ed)
        (when (metasprite-editor-on-change ed)
          (funcall (metasprite-editor-on-change ed) ed))
        (generix.ui:ui-invalidate ed))))
  (metasprite-editor-active-frame ed))

(defun %metasprite-get-pixel (ed px py &optional frame-idx)
  (let* ((frames (metasprite-editor-frames ed))
         (fi (if frame-idx
                 (max 0 (min (1- (length frames)) frame-idx))
                 (metasprite-editor-active-frame ed)))
         (buf (aref frames fi)))
    (if (and (<= 0 px 15) (<= 0 py 15))
        (aref buf (+ (* py 16) px))
        0)))

(defun %metasprite-set-pixel (ed px py color-idx)
  "Paint pixel (PX, PY) in ED's active frame, live-patch its VRAM sub-tile, and invalidate."
  (multiple-value-bind (sw sh) (%metasprite-mode-dims (metasprite-editor-size-mode ed))
    (when (and (<= 0 px (1- sw)) (<= 0 py (1- sh)))
      (let ((buf (%metasprite-active-buf ed)))
        (setf (aref buf (+ (* py 16) px)) (logand color-idx 3)))
      (%metasprite-patch-subtile-live ed (ash px -3) (ash py -3))
      (when (metasprite-editor-on-change ed)
        (funcall (metasprite-editor-on-change ed) ed))
      (generix.ui:ui-invalidate ed)))
  ed)

;; --- Layout Metrics for UI-CHROMA-METASPRITE-EDITOR (0-B allocation) ---

(defun %metasprite-pill-rect (node idx)
  "Return (VALUES px py pw ph) for toolbar pill IDX:
0..2 = 8x8/8x16/16x16, 3..6 = F0..F3, 7 = +FRM, 8 = HB."
  (declare (ignore node))
  (case idx
    (0 (values  10 22 30 18))
    (1 (values  43 22 36 18))
    (2 (values  82 22 42 18))
    (3 (values 130 22 24 18))
    (4 (values 156 22 24 18))
    (5 (values 182 22 24 18))
    (6 (values 208 22 24 18))
    (7 (values 238 22 38 18))
    (8 (values 280 22 28 18))
    (otherwise (values 0 0 0 0))))

(defun %metasprite-grid-metrics (node)
  "Return (VALUES gx gy cell spr-w spr-h) for the zoom pixel canvas."
  (multiple-value-bind (sw sh) (%metasprite-mode-dims (metasprite-editor-size-mode node))
    (let* ((avail-w (max 96 (- (generix.ui:ui-w node) 136)))
           (avail-h (max 96 (- (generix.ui:ui-h node) 58)))
           (cell (max 8 (min 28 (floor avail-w sw) (floor avail-h sh)))))
      (values 10 48 cell sw sh))))

(defun %metasprite-swatch-rect (node color-idx)
  "Return (VALUES sx sy sw sh) for 4-color OBJ palette bar entry COLOR-IDX (0..3)."
  (multiple-value-bind (gx gy cell sw sh) (%metasprite-grid-metrics node)
    (declare (ignore sh))
    (let ((sx (+ gx (* sw cell) 16))
          (sy (+ gy (* color-idx 28))))
      (values sx sy 92 24))))

(defmethod generix.ui:ui-render ((node ui-chroma-metasprite-editor) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (mode (metasprite-editor-size-mode node))
         (frames (metasprite-editor-frames node))
         (nframes (length frames))
         (af (metasprite-editor-active-frame node))
         (buf (aref frames af))
         (pal (metasprite-editor-palette node))
         (acol (metasprite-editor-active-color node))
         (hb (metasprite-editor-hitbox node))
         (hb-vis (metasprite-editor-hitbox-visible-p node)))
    ;; Background well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme) hi lo
     :bevel 2 :sunken-p t)
    ;; Cached header line (0 B)
    (generix.canvas:canvas-draw-text
     canvas (%metasprite-cached-header node)
     (+ dx 10) (+ dy 6) (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; Toolbar row: 8x8 | 8x16 | 16x16
    (dotimes (i 3)
      (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node i)
        (let ((active (eq mode (svref *%spr-mode-keywords* i))))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph
           (if active #x385888FF #x222A38FF) hi lo :bevel 1 :sunken-p active)
          (generix.canvas:canvas-draw-text
           canvas (svref *%spr-mode-labels* i) (+ dx px 4) (+ dy py 4)
           (if active #xFFF8D0FF #xB8C4D4FF) :font :mono-small))))
    ;; Frame selector pills F0..F3
    (dotimes (f 4)
      (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node (+ 3 f))
        (let ((exists (< f nframes))
              (active (= f af)))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph
           (cond (active #x387858FF) (exists #x263240FF) (t #x181E28FF))
           hi lo :bevel 1 :sunken-p active)
          (generix.canvas:canvas-draw-text
           canvas (svref *%spr-frame-labels* f) (+ dx px 4) (+ dy py 4)
           (cond (active #xF8FFF8FF) (exists #xC0D0E0FF) (t #x586474FF))
           :font :mono-small))))
    ;; +FRM button
    (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node 7)
      (let ((can-add (< nframes 4)))
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx px) (+ dy py) pw ph
         (if can-add #x2C3E54FF #x1A202AFF) hi lo :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas "+FRM" (+ dx px 4) (+ dy py 4)
         (if can-add #xD8F0FFFF #x586474FF) :font :mono-small)))
    ;; HB toggle pill
    (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node 8)
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx px) (+ dy py) pw ph
       (if hb-vis #x286878FF #x222A38FF) hi lo :bevel 1 :sunken-p hb-vis)
      (generix.canvas:canvas-draw-text
       canvas "HB" (+ dx px 6) (+ dy py 4)
       (if hb-vis #x80FFF8FF #x909CA8FF) :font :mono-small))
    ;; Zoom pixel canvas
    (multiple-value-bind (gx gy cell sw sh) (%metasprite-grid-metrics node)
      (dotimes (py sh)
        (let ((row-off (* py 16)))
          (dotimes (px sw)
            (let* ((ci (logand (aref buf (+ row-off px)) 3))
                   (rgba (if (zerop ci)
                             (if (zerop (logand (+ px py) 1)) #x202634FF #x283040FF)
                             (%rgb555->rgba32 (aref pal ci))))
                   (rx (+ dx gx (* px cell)))
                   (ry (+ dy gy (* py cell))))
              (generix.canvas:canvas-fill-rect canvas rx ry cell cell rgba)
              (generix.canvas:canvas-stroke-rect canvas rx ry cell cell 1 #x323C4AFF)))))
      ;; Subtle 8x8 tile seam lines when > 8px wide or tall
      (when (> sw 8)
        (generix.canvas:canvas-fill-rect
         canvas (+ dx gx (* 8 cell)) (+ dy gy) 1 (* sh cell) #x98B8E0FF))
      (when (> sh 8)
        (generix.canvas:canvas-fill-rect
         canvas (+ dx gx) (+ dy gy (* 8 cell)) (* sw cell) 1 #x98B8E0FF))
      ;; Hitbox overlay rectangle
      (when hb-vis
        (let ((hx (+ dx gx (* (first hb) cell)))
              (hy (+ dy gy (* (second hb) cell)))
              (hw (* (third hb) cell))
              (hh (* (fourth hb) cell)))
          (generix.canvas:canvas-stroke-rect canvas hx hy hw hh 2 #x40F8D8FF)))
      ;; 4-color OBJ palette bar on right
      (dotimes (c 4)
        (multiple-value-bind (sx sy sw-w sw-h) (%metasprite-swatch-rect node c)
          (let ((px (+ dx sx))
                (py (+ dy sy)))
            (generix.canvas:canvas-fill-bevel-rect
             canvas px py sw-w sw-h
             (if (zerop c) #x242C38FF (%rgb555->rgba32 (aref pal c)))
             hi lo :bevel 1)
            (when (= c acol)
              (generix.canvas:canvas-stroke-rect
               canvas (- px 2) (- py 2) (+ sw-w 4) (+ sw-h 4) 2
               (generix.theme:theme-warn-fg theme)))
            (generix.canvas:canvas-draw-text
             canvas (svref *%spr-swatch-labels* c) (+ px 8) (+ py 4)
             (if (or (zerop c) (> c 1)) #xF8F8FFFF #x101018FF)
             :font :mono-small))))
      ;; Live 4x (or 2x) sprite preview + cached hitbox readout below swatches
      (let* ((pvx (+ dx gx (* sw cell) 16))
             (pvy (+ dy gy 120))
             (pscale (if (and (>= (- (+ dy h) pvy) (+ (* sh 4) 28))
                              (>= (- (+ dx w) pvx) (+ (* sw 4) 12)))
                         4 2)))
        (generix.canvas:canvas-stroke-rect
         canvas (- pvx 1) (- pvy 1) (+ (* sw pscale) 2) (+ (* sh pscale) 2) 1 hi)
        (dotimes (py sh)
          (let ((row-off (* py 16)))
            (dotimes (px sw)
              (let* ((ci (logand (aref buf (+ row-off px)) 3))
                     (rgba (if (zerop ci) #x181E28FF (%rgb555->rgba32 (aref pal ci)))))
                (generix.canvas:canvas-fill-rect
                 canvas (+ pvx (* px pscale)) (+ pvy (* py pscale)) pscale pscale rgba)))))
        (generix.canvas:canvas-draw-text
         canvas (%metasprite-cached-hb-label node)
         pvx (+ pvy (* sh pscale) 8) #x80E8D8FF :font :mono-small)))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-metasprite-editor) (button (eql 272)))
  (values :edit "Paint metasprite pixel (live VRAM patch), switch size/frame, or toggle hitbox"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-metasprite-editor) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (or (= button 272) (= button 273)))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; Toolbar pills on left-click
      (when (= button 272)
        ;; Size modes 8x8 / 8x16 / 16x16
        (dotimes (i 3)
          (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node i)
            (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
              (setf (metasprite-editor-size-mode node) (svref *%spr-mode-keywords* i))
              (return-from generix.ui:ui-handle-pointer t))))
        ;; Frame selector pills F0..F3
        (dotimes (f 4)
          (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node (+ 3 f))
            (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
              (when (< f (length (metasprite-editor-frames node)))
                (setf (metasprite-editor-active-frame node) f))
              (return-from generix.ui:ui-handle-pointer t))))
        ;; +FRM clone frame button
        (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node 7)
          (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
            (%metasprite-add-frame node)
            (return-from generix.ui:ui-handle-pointer t)))
        ;; HB toggle button
        (multiple-value-bind (px py pw ph) (%metasprite-pill-rect node 8)
          (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
            (setf (metasprite-editor-hitbox-visible-p node)
                  (not (metasprite-editor-hitbox-visible-p node)))
            (return-from generix.ui:ui-handle-pointer t)))
        ;; 4-color OBJ palette swatches
        (dotimes (c 4)
          (multiple-value-bind (sx sy sw-w sw-h) (%metasprite-swatch-rect node c)
            (when (and (<= sx lx) (< lx (+ sx sw-w)) (<= sy ly) (< ly (+ sy sw-h)))
              (setf (metasprite-editor-active-color node) c)
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; Zoom pixel grid
      (multiple-value-bind (gx gy cell sw sh) (%metasprite-grid-metrics node)
        (let ((px (floor (- lx gx) cell))
              (py (floor (- ly gy) cell)))
          (when (and (<= 0 px (1- sw)) (<= 0 py (1- sh)))
            (cond
              ((metasprite-editor-hitbox-edit-p node)
               (let ((hb (metasprite-editor-hitbox node)))
                 (if (= button 272)
                     (setf (metasprite-editor-hitbox node)
                           (list px py (third hb) (fourth hb)))
                     (setf (metasprite-editor-hitbox node)
                           (list (first hb) (second hb)
                                 (max 1 (1+ (- px (first hb))))
                                 (max 1 (1+ (- py (second hb)))))))))
              (t
               (%metasprite-set-pixel node px py
                                      (if (= button 273) 0 (metasprite-editor-active-color node)))))
            (return-from generix.ui:ui-handle-pointer t)))))))

(defun %metasprite-subtile-rows (frame-buf tile-x tile-y)
  "Return 8 ASCII row strings (\".123\") for the 8x8 sub-tile at (TILE-X*8, TILE-Y*8)."
  (let ((ox (* tile-x 8))
        (oy (* tile-y 8)))
    (loop for y from 0 below 8
          collect (let ((row (make-string 8))
                        (row-off (* (+ oy y) 16)))
                    (dotimes (x 8 row)
                      (setf (char row x)
                            (char ".123" (logand (aref frame-buf (+ row-off ox x)) 3))))))))

(defun export-metasprite-lisp (editor &key (name 'hero-ship name-supplied-p))
  "Export a UI-CHROMA-METASPRITE-EDITOR as valid, parseable CHROMA Lisp
containing (DEFTILE ...) definitions for every sub-tile across all animation
frames plus (DEFMETASPRITE ...) definitions with OAM offsets, palette, and bank."
  (check-type editor ui-chroma-metasprite-editor)
  (let* ((base-name (normalize-symbol-name
                     (if name-supplied-p
                         name
                         (or (and (metasprite-editor-name editor)
                                  (plusp (length (string (metasprite-editor-name editor))))
                                  (metasprite-editor-name editor))
                             'hero-ship))))
         (mode (metasprite-editor-size-mode editor))
         (frames (metasprite-editor-frames editor))
         (nframes (length frames))
         (tile-base (metasprite-editor-tile-base editor))
         (vbank (metasprite-editor-vram-bank editor))
         (pal (metasprite-editor-obj-palette editor))
         (hb (metasprite-editor-hitbox editor)))
    (multiple-value-bind (sw sh tx-count ty-count) (%metasprite-mode-dims mode)
      (declare (ignore sw sh))
      (let ((tiles-per-frame (* tx-count ty-count)))
        (with-output-to-string (out)
          (format out ";; CHROMA Metasprite ~A (~A, ~D frame~:P, hitbox ~S)~%(progn"
                  base-name (ecase mode (:8x8 "8x8") (:8x16 "8x16") (:16x16 "16x16"))
                  nframes hb)
          ;; Emit (deftile ...) for every frame & sub-tile
          (dotimes (fi nframes)
            (let ((buf (aref frames fi)))
              (dotimes (ty ty-count)
                (dotimes (tx tx-count)
                  (let* ((sub-idx (%metasprite-subtile-index mode tx ty))
                         (tname (format nil "~A-F~D-T~D" base-name fi sub-idx))
                         (rows (%metasprite-subtile-rows buf tx ty)))
                    (format out "~%  (deftile '~A~%    '(" tname)
                    (loop for r in rows for ri from 0
                          do (when (plusp ri) (format out "~%      "))
                             (format out "~S" r))
                    (format out ")~%    :bank :rom0)"))))))
          ;; Emit (defmetasprite ...) for frame 0 (under base-name) and frames 1..N-1
          (dotimes (fi nframes)
            (let ((mname (if (zerop fi) base-name (format nil "~A-F~D" base-name fi)))
                  (frame-tile-base (+ tile-base (* fi tiles-per-frame))))
              (format out "~%  (defmetasprite '~A~%    '(" mname)
              (let ((first-entry t))
                (dotimes (ty ty-count)
                  (dotimes (tx tx-count)
                    (let* ((sub-idx (%metasprite-subtile-index mode tx ty))
                           (dy (* ty 8))
                           (dx (* tx 8))
                           (tid (+ frame-tile-base sub-idx)))
                      (unless first-entry (format out "~%      "))
                      (setf first-entry nil)
                      (format out "(~D ~D ~D :pal ~D :bank ~D)" dy dx tid pal vbank)))))
              (format out ")~%    :bank :rom0)")))
          (format out ")"))))))

;;; ---------------------------------------------------------------------------
;;; 3. Widget 2: UI-CHROMA-LAYOUT-EDITOR (Multi-Paradigm MAP / UI Layout)
;;; ---------------------------------------------------------------------------

(defun %terminal-stamp-spec (stamp)
  "Return (VALUES tile-id attr-pal) for terminal layout STAMP."
  (ecase stamp
    (:border (values 3 2))
    (:header (values 4 5))
    (:row    (values 0 0))
    (:value  (values 5 6))))

(defclass ui-chroma-layout-editor (generix.ui:ui-node)
  ((app            :initarg :app            :initform nil
                   :accessor layout-editor-app)
   (live-machine   :initarg :machine        :initform nil
                   :accessor layout-editor-machine)
   (live-patch-p   :initarg :live-patch-p   :initform t
                   :accessor layout-editor-live-patch-p)
   (layout-name    :initarg :layout-name    :initform "sector-map"
                   :accessor layout-editor-name)
   (mode           :initarg :mode           :initform :room
                   :reader layout-editor-mode)
   (scroll-x       :initarg :scroll-x       :initform 0
                   :reader layout-editor-scroll-x)
   ;; Backing 32x18 grid (stride 32): cols 0..19 for :room/:terminal, cols 0..31 for :strip
   (tiles          :initarg :tiles
                   :initform (make-array (* 32 18) :element-type '(unsigned-byte 8) :initial-element 0)
                   :accessor layout-editor-tiles)
   (attrs          :initarg :attrs
                   :initform (make-array (* 32 18) :element-type '(unsigned-byte 8) :initial-element 0)
                   :accessor layout-editor-attrs)
   (collision      :initarg :collision
                   :initform (make-array (* 32 18) :element-type '(unsigned-byte 8) :initial-element 0)
                   :accessor layout-editor-collision)
   (paint-layer    :initarg :paint-layer    :initform :tile
                   :accessor layout-editor-paint-layer)
   (active-tile    :initarg :active-tile    :initform 3
                   :accessor layout-editor-active-tile)
   (active-attr    :initarg :active-attr    :initform 0
                   :accessor layout-editor-active-attr)
   (terminal-stamp :initarg :terminal-stamp :initform :border
                   :accessor layout-editor-terminal-stamp)
   (actors         :initarg :actors         :initform nil
                   :accessor layout-editor-actors)
   (triggers       :initarg :triggers       :initform nil
                   :accessor layout-editor-triggers)
   (bg-palette     :initarg :bg-palette     :initform 0
                   :accessor layout-editor-bg-palette)
   (map-base       :initarg :map-base       :initform #x9800
                   :accessor layout-editor-map-base)
   (on-change      :initarg :on-change      :initform nil
                   :accessor layout-editor-on-change)
   ;; Pre-allocated 20x18 viewport scratch buffers & cached header (0-B idle render)
   (viewport-tiles :initform (make-array 360 :element-type '(unsigned-byte 8) :initial-element 0)
                   :reader %layout-viewport-tiles)
   (viewport-attrs :initform (make-array 360 :element-type '(unsigned-byte 8) :initial-element 0)
                   :reader %layout-viewport-attrs)
   (cached-header  :initform "" :accessor %layout-cached-header))
  (:default-initargs :focusable-p t :min-w 340 :min-h 300 :weight 1)
  (:documentation "Interactive Motif multi-paradigm BG layout editor supporting :ROOM (20x18 + collision),
:STRIP (32x18 scrolling BG strip with scroll-x pan), and :TERMINAL (20x18 HUD/table layout),
with live zero-reset VRAM tilemap hot-patch and 0-B idle allocation."))

(defun %layout-active-dims (ed)
  "Return (VALUES width height) of the active backing layout for ED's current mode."
  (ecase (layout-editor-mode ed)
    (:room     (values 20 18))
    (:strip    (values 32 18))
    (:terminal (values 20 18))))

(defun %layout-refresh-cache (ed)
  "Recompute cached header string for UI-CHROMA-LAYOUT-EDITOR (only on state change)."
  (let ((mode (layout-editor-mode ed)))
    (setf (%layout-cached-header ed)
          (ecase mode
            (:room
             (format nil "MAP: ~A [ROOM 20x18 ~A T~D $~4,'0X ~:[OFF~;LIVE~]]"
                     (layout-editor-name ed)
                     (if (eq (layout-editor-paint-layer ed) :collision) "SOLID" "TILE")
                     (layout-editor-active-tile ed)
                     (layout-editor-map-base ed)
                     (layout-editor-live-patch-p ed)))
            (:strip
             (format nil "MAP: ~A [STRIP 32x18 X+~D T~D $~4,'0X ~:[OFF~;LIVE~]]"
                     (layout-editor-name ed)
                     (layout-editor-scroll-x ed)
                     (layout-editor-active-tile ed)
                     (layout-editor-map-base ed)
                     (layout-editor-live-patch-p ed)))
            (:terminal
             (format nil "UI: ~A [TERM 20x18 ~A $~4,'0X ~:[OFF~;LIVE~]]"
                     (layout-editor-name ed)
                     (string-upcase (symbol-name (layout-editor-terminal-stamp ed)))
                     (layout-editor-map-base ed)
                     (layout-editor-live-patch-p ed))))))
  ed)

(defmethod initialize-instance :after ((ed ui-chroma-layout-editor) &key)
  (unless (member (slot-value ed 'mode) '(:room :strip :terminal))
    (setf (slot-value ed 'mode) :room))
  (setf (slot-value ed 'scroll-x)
        (if (eq (slot-value ed 'mode) :strip)
            (max 0 (min 12 (or (slot-value ed 'scroll-x) 0)))
            0))
  (%layout-refresh-cache ed))

(defun %layout-idx (tx ty)
  (+ (* ty 32) tx))

(defun %layout-get-tile (ed tx ty)
  (if (and (<= 0 tx 31) (<= 0 ty 17))
      (aref (layout-editor-tiles ed) (%layout-idx tx ty))
      0))

(defun %layout-get-attr (ed tx ty)
  (if (and (<= 0 tx 31) (<= 0 ty 17))
      (aref (layout-editor-attrs ed) (%layout-idx tx ty))
      0))

(defun %layout-get-collision (ed tx ty)
  (if (and (<= 0 tx 31) (<= 0 ty 17))
      (aref (layout-editor-collision ed) (%layout-idx tx ty))
      0))

(defun %layout-extract-viewport (ed)
  "Fill ED's pre-allocated 20x18 VIEWPORT-TILES and VIEWPORT-ATTRS from the backing grid at SCROLL-X."
  (let ((sx (if (eq (layout-editor-mode ed) :strip) (layout-editor-scroll-x ed) 0))
        (src-t (layout-editor-tiles ed))
        (src-a (layout-editor-attrs ed))
        (dst-t (%layout-viewport-tiles ed))
        (dst-a (%layout-viewport-attrs ed)))
    (dotimes (y 18)
      (let ((srow (+ (* y 32) sx))
            (drow (* y 20)))
        (dotimes (x 20)
          (setf (aref dst-t (+ drow x)) (aref src-t (+ srow x))
                (aref dst-a (+ drow x)) (aref src-a (+ srow x)))))))
  (values (%layout-viewport-tiles ed) (%layout-viewport-attrs ed)))

(defun %layout-apply-live (ed &optional tx ty)
  "Push ED's visible 20x18 tilemap + CGB attributes live to BG VRAM via CHROMA-HOT-PATCH-TILEMAP."
  (when (layout-editor-live-patch-p ed)
    (let ((m (%maker-resolve-machine (layout-editor-machine ed)
                                     (layout-editor-app ed))))
      (when (and m (gbc:gbc-open-p m))
        (ignore-errors
          (cond
            ((and (eq (layout-editor-mode ed) :room)
                  (eq (layout-editor-paint-layer ed) :collision))
             (when (and tx ty (<= 0 tx 19) (<= 0 ty 17) *active-chroma-program*)
               (let ((coll-sym (%lookup-symbol "wSceneCollBuf"
                                               (program-symbols *active-chroma-program*) nil)))
                 (when coll-sym
                   (gbc:gbc-write-u8 m (+ (csym-address coll-sym) (+ (* ty 20) tx))
                                     (%layout-get-collision ed tx ty))))))
            (t
             (multiple-value-bind (vt va) (%layout-extract-viewport ed)
               (chroma-hot-patch-tilemap m vt
                                         :map-base (layout-editor-map-base ed)
                                         :vram-bank 0
                                         :attrs-20x18 va))))))))
  ed)

(defmethod (setf layout-editor-mode) (new-mode (ed ui-chroma-layout-editor))
  (unless (member new-mode '(:room :strip :terminal))
    (error 'chroma-error
           :format-control "Invalid layout-editor-mode ~S (expected :room, :strip, or :terminal)."
           :format-arguments (list new-mode)))
  (setf (slot-value ed 'mode) new-mode)
  (unless (eq new-mode :strip)
    (setf (slot-value ed 'scroll-x) 0))
  (unless (eq new-mode :room)
    (setf (layout-editor-paint-layer ed) :tile))
  (%layout-refresh-cache ed)
  (%layout-apply-live ed)
  (when (layout-editor-on-change ed)
    (funcall (layout-editor-on-change ed) ed))
  (generix.ui:ui-invalidate ed)
  new-mode)

(defmethod (setf layout-editor-scroll-x) (val (ed ui-chroma-layout-editor))
  (let ((clamped (if (eq (layout-editor-mode ed) :strip)
                     (max 0 (min 12 val))
                     0)))
    (setf (slot-value ed 'scroll-x) clamped)
    (%layout-refresh-cache ed)
    (%layout-apply-live ed)
    (when (layout-editor-on-change ed)
      (funcall (layout-editor-on-change ed) ed))
    (generix.ui:ui-invalidate ed)
    clamped))

(defun %layout-stamp-terminal-hud (ed)
  "Stamp a complete 20x18 Drug-Wars / Space-Traders bordered market HUD table into ED
and live-patch BG VRAM."
  (let ((tiles (layout-editor-tiles ed))
        (attrs (layout-editor-attrs ed)))
    (multiple-value-bind (bdr-t bdr-a) (%terminal-stamp-spec :border)
      (multiple-value-bind (hdr-t hdr-a) (%terminal-stamp-spec :header)
        (multiple-value-bind (row-t row-a) (%terminal-stamp-spec :row)
          (multiple-value-bind (val-t val-a) (%terminal-stamp-spec :value)
            (dotimes (y 18)
              (dotimes (x 20)
                (let ((idx (%layout-idx x y)))
                  (cond
                    ;; Outer border frame & bottom status divider
                    ((or (= y 0) (= y 17) (= x 0) (= x 19) (= y 2) (= y 15))
                     (setf (aref tiles idx) bdr-t (aref attrs idx) bdr-a))
                    ;; Title / column header row
                    ((= y 1)
                     (setf (aref tiles idx) hdr-t (aref attrs idx) hdr-a))
                    ;; Right-aligned numeric price/quantity value columns (cols 13..18)
                    ((and (<= 3 y 14) (<= 13 x 18))
                     (setf (aref tiles idx) val-t (aref attrs idx) val-a))
                    ;; Bottom status bar (row 16)
                    ((= y 16)
                     (setf (aref tiles idx) hdr-t (aref attrs idx) hdr-a))
                    ;; Standard market row label cells
                    (t
                     (setf (aref tiles idx) row-t (aref attrs idx) row-a)))))))))))
  (%layout-apply-live ed)
  (when (layout-editor-on-change ed)
    (funcall (layout-editor-on-change ed) ed))
  (generix.ui:ui-invalidate ed)
  ed)

(defun %layout-paint-cell (ed vx vy &optional erase-p)
  "Paint viewport cell (VX, VY) (0..19, 0..17) in ED, applying mode-specific tile/attr/collision
semantics, live-patching VRAM, and invalidating."
  (when (and (<= 0 vx 19) (<= 0 vy 17))
    (let* ((mode (layout-editor-mode ed))
           (sx (if (eq mode :strip) (layout-editor-scroll-x ed) 0))
           (tx (+ vx sx))
           (idx (%layout-idx tx vy)))
      (cond
        (erase-p
         (setf (aref (layout-editor-tiles ed) idx) 0
               (aref (layout-editor-attrs ed) idx) (logand (layout-editor-bg-palette ed) 7)
               (aref (layout-editor-collision ed) idx) 0))
        ((and (eq mode :room) (eq (layout-editor-paint-layer ed) :collision))
         (setf (aref (layout-editor-collision ed) idx)
               (if (zerop (aref (layout-editor-collision ed) idx)) 1 0)))
        ((eq mode :terminal)
         (multiple-value-bind (tid attr) (%terminal-stamp-spec (layout-editor-terminal-stamp ed))
           (setf (aref (layout-editor-tiles ed) idx) tid
                 (aref (layout-editor-attrs ed) idx) attr)))
        (t
         (let ((tid (logand (layout-editor-active-tile ed) #xFF)))
           (setf (aref (layout-editor-tiles ed) idx) tid
                 (aref (layout-editor-attrs ed) idx)
                 (if (or (= tid 3) (= tid 6))
                     2
                     (logand (layout-editor-active-attr ed) 7))))))
      (%layout-apply-live ed tx vy)
      (when (layout-editor-on-change ed)
        (funcall (layout-editor-on-change ed) ed))
      (generix.ui:ui-invalidate ed)))
  ed)

;; --- Layout Metrics for UI-CHROMA-LAYOUT-EDITOR (0-B allocation) ---

(defun %layout-mode-pill-rect (node idx)
  "Return (VALUES px py pw ph) for mode pills 0=ROOM, 1=STRIP, 2=TERM."
  (declare (ignore node))
  (case idx
    (0 (values  10 22 40 18))
    (1 (values  53 22 44 18))
    (2 (values 100 22 40 18))
    (otherwise (values 0 0 0 0))))

(defun %layout-tool-pill-rect (node idx)
  "Return (VALUES px py pw ph) for mode-specific toolbar button IDX (0..6)."
  (let ((mode (layout-editor-mode node)))
    (ecase mode
      (:room
       (case idx
         (0 (values 148 22 34 18))  ; TILE
         (1 (values 185 22 42 18))  ; SOLID
         (2 (values 230 22 28 18))  ; FLR
         (3 (values 261 22 28 18))  ; WAL
         (4 (values 292 22 28 18))  ; PTH
         (otherwise (values 0 0 0 0))))
      (:strip
       (case idx
         (0 (values 148 22 22 18))  ; <<
         (1 (values 173 22 18 18))  ; <
         (2 (values 194 22 18 18))  ; >
         (3 (values 215 22 22 18))  ; >>
         (4 (values 242 22 22 18))  ; T0
         (5 (values 267 22 22 18))  ; T3
         (6 (values 292 22 22 18))  ; T4
         (otherwise (values 0 0 0 0))))
      (:terminal
       (case idx
         (0 (values 148 22 30 18))  ; BDR
         (1 (values 181 22 30 18))  ; HDR
         (2 (values 214 22 30 18))  ; ROW
         (3 (values 247 22 30 18))  ; VAL
         (4 (values 282 22 34 18))  ; HUD
         (otherwise (values 0 0 0 0)))))))

(defun %layout-grid-metrics (node)
  "Return (VALUES gx gy cell) for the 20x18 visible tilemap canvas."
  (let* ((cell (max 8 (min 18
                           (floor (- (generix.ui:ui-w node) 20) 20)
                           (floor (- (generix.ui:ui-h node) 56) 18)))))
    (values 10 46 cell)))

(defmethod generix.ui:ui-render ((node ui-chroma-layout-editor) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (mode (layout-editor-mode node))
         (sx (if (eq mode :strip) (layout-editor-scroll-x node) 0))
         (tiles (layout-editor-tiles node))
         (coll (layout-editor-collision node))
         (layer (layout-editor-paint-layer node))
         (atile (layout-editor-active-tile node))
         (tstamp (layout-editor-terminal-stamp node)))
    ;; Background well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme) hi lo
     :bevel 2 :sunken-p t)
    ;; Cached header line (0 B)
    (generix.canvas:canvas-draw-text
     canvas (%layout-cached-header node)
     (+ dx 10) (+ dy 6) (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; Mode selector pills: ROOM | STRIP | TERM
    (dotimes (i 3)
      (multiple-value-bind (px py pw ph) (%layout-mode-pill-rect node i)
        (let ((active (eq mode (svref *%lay-mode-keywords* i))))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph
           (if active #x385888FF #x222A38FF) hi lo :bevel 1 :sunken-p active)
          (generix.canvas:canvas-draw-text
           canvas (svref *%lay-mode-labels* i) (+ dx px 4) (+ dy py 4)
           (if active #xFFF8D0FF #xB8C4D4FF) :font :mono-small))))
    ;; Mode-specific tool pills
    (ecase mode
      (:room
       (dotimes (i 5)
         (multiple-value-bind (px py pw ph) (%layout-tool-pill-rect node i)
           (let ((active (case i
                           (0 (eq layer :tile))
                           (1 (eq layer :collision))
                           (2 (and (eq layer :tile) (= atile 0)))
                           (3 (and (eq layer :tile) (= atile 3)))
                           (4 (and (eq layer :tile) (= atile 4))))))
             (generix.canvas:canvas-fill-bevel-rect
              canvas (+ dx px) (+ dy py) pw ph
              (if active #x387858FF #x222A38FF) hi lo :bevel 1 :sunken-p active)
             (generix.canvas:canvas-draw-text
              canvas (svref *%lay-room-tools* i) (+ dx px 3) (+ dy py 4)
              (if active #xF8FFF8FF #xB8C4D4FF) :font :mono-small)))))
      (:strip
       (dotimes (i 7)
         (multiple-value-bind (px py pw ph) (%layout-tool-pill-rect node i)
           (let ((active (case i
                           (4 (= atile 0))
                           (5 (= atile 3))
                           (6 (= atile 4))
                           (otherwise nil))))
             (generix.canvas:canvas-fill-bevel-rect
              canvas (+ dx px) (+ dy py) pw ph
              (if active #x387858FF #x263242FF) hi lo :bevel 1 :sunken-p active)
             (generix.canvas:canvas-draw-text
              canvas (svref *%lay-strip-tools* i) (+ dx px 3) (+ dy py 4)
              (if active #xF8FFF8FF #xD0E4F8FF) :font :mono-small)))))
      (:terminal
       (dotimes (i 5)
         (multiple-value-bind (px py pw ph) (%layout-tool-pill-rect node i)
           (let ((active (and (< i 4) (eq tstamp (svref *%lay-term-stamps* i)))))
             (generix.canvas:canvas-fill-bevel-rect
              canvas (+ dx px) (+ dy py) pw ph
              (cond (active #x387858FF) ((= i 4) #x404E68FF) (t #x222A38FF))
              hi lo :bevel 1 :sunken-p active)
             (generix.canvas:canvas-draw-text
              canvas (svref *%lay-term-tools* i) (+ dx px 3) (+ dy py 4)
              (if (or active (= i 4)) #xFFF8D0FF #xB8C4D4FF) :font :mono-small))))))
    ;; 20x18 Visible Tilemap Grid
    (multiple-value-bind (gx gy cell) (%layout-grid-metrics node)
      (let ((palette-vec (if (eq mode :terminal) *%lay-term-tile-rgba* *%room-tile-rgba*)))
        (dotimes (vy 18)
          (let ((row-off (* vy 32)))
            (dotimes (vx 20)
              (let* ((idx (+ row-off sx vx))
                     (tid (aref tiles idx))
                     (rgba (svref palette-vec (logand tid 7)))
                     (rx (+ dx gx (* vx cell)))
                     (ry (+ dy gy (* vy cell))))
                (generix.canvas:canvas-fill-rect canvas rx ry cell cell rgba)
                (generix.canvas:canvas-stroke-rect canvas rx ry cell cell 1 #x242C38FF)
                (when (and (eq mode :room) (not (zerop (aref coll idx))))
                  (generix.canvas:canvas-stroke-rect
                   canvas (+ rx 1) (+ ry 1) (max 1 (- cell 2)) (max 1 (- cell 2)) 1
                   #xF05050FF)))))))
      ;; In :room mode, render actors & exit/dialog triggers
      (when (eq mode :room)
        (dolist (a (layout-editor-actors node))
          (let ((tx (ash (or (getf a :x) 0) -3))
                (ty (ash (or (getf a :y) 0) -3)))
            (when (and (<= 0 tx 19) (<= 0 ty 17))
              (generix.canvas:canvas-fill-rect
               canvas (+ dx gx (* tx cell) 2) (+ dy gy (* ty cell) 2)
               (max 4 (- cell 4)) (max 4 (- cell 4)) #x40F080FF))))
        (dolist (tr (layout-editor-triggers node))
          (let ((tx (or (getf tr :x) 0))
                (ty (or (getf tr :y) 0)))
            (when (and (<= 0 tx 19) (<= 0 ty 17))
              (generix.canvas:canvas-stroke-rect
               canvas (+ dx gx (* tx cell) 2) (+ dy gy (* ty cell) 2)
               (max 4 (- cell 4)) (max 4 (- cell 4)) 1
               (if (eq (getf tr :kind) :exit) #x40D8F8FF #xF8D840FF))))))
      ;; In :strip mode, render compact 32-column scroll-bar indicator under the grid
      (when (eq mode :strip)
        (let* ((bar-x (+ dx gx))
               (bar-y (+ dy gy (* 18 cell) 4))
               (bar-w (* 20 cell))
               (thumb-x (+ bar-x (floor (* sx bar-w) 32)))
               (thumb-w (max 16 (floor (* 20 bar-w) 32))))
          (generix.canvas:canvas-fill-rect canvas bar-x bar-y bar-w 6 #x18202CFF)
          (generix.canvas:canvas-fill-rect canvas thumb-x bar-y thumb-w 6 #x48A8E8FF))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-layout-editor) (button (eql 272)))
  (values :edit "Click mode/tool pills or paint 20x18 BG tilemap (live-patching VRAM)"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-layout-editor) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (or (= button 272) (= button 273)))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node)))
          (mode (layout-editor-mode node)))
      (when (= button 272)
        ;; Mode pills ROOM / STRIP / TERM
        (dotimes (i 3)
          (multiple-value-bind (px py pw ph) (%layout-mode-pill-rect node i)
            (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
              (setf (layout-editor-mode node) (svref *%lay-mode-keywords* i))
              (return-from generix.ui:ui-handle-pointer t))))
        ;; Mode-specific tool pills
        (let ((ntools (ecase mode (:room 5) (:strip 7) (:terminal 5))))
          (dotimes (i ntools)
            (multiple-value-bind (px py pw ph) (%layout-tool-pill-rect node i)
              (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
                (ecase mode
                  (:room
                   (case i
                     (0 (setf (layout-editor-paint-layer node) :tile))
                     (1 (setf (layout-editor-paint-layer node) :collision))
                     (2 (setf (layout-editor-paint-layer node) :tile
                              (layout-editor-active-tile node) 0))
                     (3 (setf (layout-editor-paint-layer node) :tile
                              (layout-editor-active-tile node) 3))
                     (4 (setf (layout-editor-paint-layer node) :tile
                              (layout-editor-active-tile node) 4)))
                   (%layout-refresh-cache node)
                   (generix.ui:ui-invalidate node))
                  (:strip
                   (case i
                     (0 (setf (layout-editor-scroll-x node) (- (layout-editor-scroll-x node) 4)))
                     (1 (setf (layout-editor-scroll-x node) (- (layout-editor-scroll-x node) 1)))
                     (2 (setf (layout-editor-scroll-x node) (+ (layout-editor-scroll-x node) 1)))
                     (3 (setf (layout-editor-scroll-x node) (+ (layout-editor-scroll-x node) 4)))
                     (4 (setf (layout-editor-active-tile node) 0)
                        (%layout-refresh-cache node)
                        (generix.ui:ui-invalidate node))
                     (5 (setf (layout-editor-active-tile node) 3)
                        (%layout-refresh-cache node)
                        (generix.ui:ui-invalidate node))
                     (6 (setf (layout-editor-active-tile node) 4)
                        (%layout-refresh-cache node)
                        (generix.ui:ui-invalidate node))))
                  (:terminal
                   (case i
                     ((0 1 2 3)
                      (setf (layout-editor-terminal-stamp node) (svref *%lay-term-stamps* i))
                      (%layout-refresh-cache node)
                      (generix.ui:ui-invalidate node))
                     (4
                      (%layout-stamp-terminal-hud node)))))
                (return-from generix.ui:ui-handle-pointer t))))))
      ;; 20x18 tile grid paint/erase
      (multiple-value-bind (gx gy cell) (%layout-grid-metrics node)
        (let ((vx (floor (- lx gx) cell))
              (vy (floor (- ly gy) cell)))
          (when (and (<= 0 vx 19) (<= 0 vy 17))
            (%layout-paint-cell node vx vy (= button 273))
            (return-from generix.ui:ui-handle-pointer t)))))))

(defun export-layout-lisp (editor &key (name 'sector-map name-supplied-p))
  "Export a UI-CHROMA-LAYOUT-EDITOR as valid, parseable CHROMA Lisp:
  - :ROOM     -> (DEFSCENE <name> (:width 20 :height 18 ...) (:tiles ...) (:collision ...) ...)
  - :STRIP    -> (DEFMAP '<NAME> 32 18 '(...) :attrs '(...) :bank :rom0)
  - :TERMINAL -> (DEFMAP '<NAME> 20 18 '(...) :attrs '(...) :bank :rom0)"
  (check-type editor ui-chroma-layout-editor)
  (let* ((raw-name (if name-supplied-p
                       name
                       (or (and (layout-editor-name editor)
                                (plusp (length (string (layout-editor-name editor))))
                                (layout-editor-name editor))
                           'sector-map)))
         (norm-name (normalize-symbol-name raw-name))
         (mode (layout-editor-mode editor))
         (tiles (layout-editor-tiles editor))
         (attrs (layout-editor-attrs editor))
         (coll (layout-editor-collision editor)))
    (ecase mode
      (:room
       (with-output-to-string (out)
         (format out "(defscene ~A (:width 20 :height 18 :bank :auto :bg-palette ~D)~%"
                 (string-downcase norm-name) (layout-editor-bg-palette editor))
         (format out "  (:tiles~%   (")
         (dotimes (ty 18)
           (when (plusp ty) (format out "~%    "))
           (let ((row (make-string 20)))
             (dotimes (tx 20)
               (setf (char row tx) (%tile-id->scene-char (aref tiles (%layout-idx tx ty)))))
             (format out "~S" row)))
         (format out "))~%  (:collision~%   (")
         (dotimes (ty 18)
           (when (plusp ty) (format out "~%    "))
           (let ((row (make-string 20)))
             (dotimes (tx 20)
               (setf (char row tx) (if (zerop (aref coll (%layout-idx tx ty))) #\. #\#)))
             (format out "~S" row)))
         (format out "))")
         (dolist (a (layout-editor-actors editor))
           (format out "~%  (:actor ~A :x ~D :y ~D :tile ~D :palette ~D~@[ :dialog ~A~] :behavior ~S)"
                   (string-downcase (normalize-symbol-name (getf a :name)))
                   (or (getf a :x) 64) (or (getf a :y) 64)
                   (or (getf a :tile) 2) (or (getf a :palette) 1)
                   (getf a :dialog) (or (getf a :behavior) :idle)))
         (dolist (tr (layout-editor-triggers editor))
           (case (getf tr :kind)
             (:exit
              (format out "~%  (:trigger :x ~D :y ~D :exit ~A :spawn-x ~D :spawn-y ~D)"
                      (or (getf tr :x) 0) (or (getf tr :y) 0)
                      (string-downcase (normalize-symbol-name (getf tr :exit)))
                      (or (getf tr :spawn-x) 40) (or (getf tr :spawn-y) 64)))
             (:dialog
              (format out "~%  (:trigger :x ~D :y ~D :dialog ~A)"
                      (or (getf tr :x) 0) (or (getf tr :y) 0)
                      (getf tr :dialog)))))
         (format out ")")))
      ((:strip :terminal)
       (let ((w (if (eq mode :strip) 32 20))
             (h 18))
         (with-output-to-string (out)
           (format out ";; CHROMA ~A Layout (~Dx~D)~%(defmap '~A ~D ~D~%  '("
                   (if (eq mode :strip) "Scrolling Strip" "Terminal HUD/Table")
                   w h norm-name w h)
           (dotimes (ty h)
             (when (plusp ty) (format out "~%    "))
             (format out "(")
             (dotimes (tx w)
               (when (plusp tx) (write-char #\Space out))
               (format out "~D" (aref tiles (%layout-idx tx ty))))
             (format out ")"))
           (format out ")~%  :attrs~%  '(")
           (dotimes (ty h)
             (when (plusp ty) (format out "~%    "))
             (format out "(")
             (dotimes (tx w)
               (when (plusp tx) (write-char #\Space out))
               (format out "~D" (aref attrs (%layout-idx tx ty))))
             (format out ")"))
           (format out ")~%  :bank :rom0)")))))))
