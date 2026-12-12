(in-package #:generix.theme)

;;; ---------------------------------------------------------------------------
;;; 1. Parametric CDE / Motif Color Math & 5-Tone Bevel Ramps
;;; ---------------------------------------------------------------------------

(defstruct bevel-ramp
  (base #x7E8F9CFF :type (unsigned-byte 32))
  (hi   #xB0C1CEFF :type (unsigned-byte 32))
  (lo   #x48535BFF :type (unsigned-byte 32))
  (sel  #x6B7985FF :type (unsigned-byte 32))
  (fg   #x12171DFF :type (unsigned-byte 32)))

(defun %clamp-u8 (v)
  (max 0 (min 255 (round v))))

(defun adjust-rgba-luma (rgba delta)
  "Mathematically lighten (DELTA > 0, blending toward white) or darken (DELTA < 0)
an 0xRRGGBBAA color while preserving alpha."
  (let* ((r (float (ldb (byte 8 24) rgba) 1.0f0))
         (g (float (ldb (byte 8 16) rgba) 1.0f0))
         (b (float (ldb (byte 8  8) rgba) 1.0f0))
         (a (ldb (byte 8 0) rgba))
         (d (float delta 1.0f0)))
    (multiple-value-bind (nr ng nb)
        (if (>= d 0.0f0)
            (values (+ r (* (- 255.0f0 r) d))
                    (+ g (* (- 255.0f0 g) d))
                    (+ b (* (- 255.0f0 b) d)))
            (let ((f (max 0.0f0 (+ 1.0f0 d))))
              (values (* r f) (* g f) (* b f))))
      (logior (ash (%clamp-u8 nr) 24)
              (ash (%clamp-u8 ng) 16)
              (ash (%clamp-u8 nb) 8)
              a))))

(defun rgba-relative-luminance (rgba)
  "Compute WCAG perceptual luminance in [0.0, 1.0] from an 0xRRGGBBAA color."
  (let ((r (/ (float (ldb (byte 8 24) rgba) 1.0f0) 255.0f0))
        (g (/ (float (ldb (byte 8 16) rgba) 1.0f0) 255.0f0))
        (b (/ (float (ldb (byte 8  8) rgba) 1.0f0) 255.0f0)))
    (+ (* 0.2126f0 r) (* 0.7152f0 g) (* 0.0722f0 b))))

(defun auto-contrast-fg (rgba)
  "Choose high-contrast dark ink (#x12171DFF) or bright ivory (#xF2F6FAFF) for RGBA."
  (if (> (rgba-relative-luminance rgba) 0.48f0)
      #x12171DFF
      #xF2F6FAFF))

(defun compute-bevel-ramp (base-rgba)
  "Derive a complete 5-tone CDE/Motif bevel ramp (hi, base, sel, lo, auto-fg) from BASE-RGBA."
  (make-bevel-ramp :base base-rgba
                   :hi   (adjust-rgba-luma base-rgba  0.38f0)
                   :lo   (adjust-rgba-luma base-rgba -0.42f0)
                   :sel  (adjust-rgba-luma base-rgba -0.15f0)
                   :fg   (auto-contrast-fg base-rgba)))

;;; ---------------------------------------------------------------------------
;;; 2. Formal THEME-PROTOCOL & Open Genera Pointer-Action Discovery Generic
;;; ---------------------------------------------------------------------------

(define-protocol theme-protocol
  "Live hot-swappable visual grammar & unified foreign/native window decorator contract."
  (:generic theme-name (theme)
   "Return the keyword identifier of THEME.")
  (:generic theme-chrome-ramp (theme)
   "Return the 5-tone BEVEL-RAMP for standard window chrome & Front Panel surfaces.")
  (:generic theme-active-ramp (theme)
   "Return the 5-tone BEVEL-RAMP for focused window frames and active accents.")
  (:generic theme-backdrop-base (theme)
   "Return the base 0xRRGGBBAA backdrop color of THEME.")
  (:generic theme-well-base (theme)
   "Return the sunken code/data well background 0xRRGGBBAA color of THEME.")
  (:generic theme-backdrop-pattern (theme)
   "Return the procedural backdrop tile pattern keyword (:weave, :grid, :stipple, :parens, :linen, :solid).")
  (:generic theme-backdrop-contrast (theme)
   "Return the procedural backdrop tile contrast factor.")
  (:generic draw-window-frame (theme canvas width height title &key focused-p hovered-p badge floating-p)
   "Render unified 5px Motif frame + titlebar for both native panes and foreign Wayland SSD clients.")
  (:generic render-backdrop-canvas (theme canvas)
   "Tile THEME's procedural backdrop pattern into a cached off-heap BGRA canvas."))

(defgeneric describe-pointer-actions (object)
  (:documentation "Return (VALUES OBJECT-LABEL LEFT-HINT MID-HINT RIGHT-HINT) for the Genera Mouse-Doc Strip."))

(defmethod describe-pointer-actions ((obj t))
  (multiple-value-bind (pt lbl) (present-object obj)
    (declare (ignore pt))
    (values (or lbl (format nil "~S" obj))
            "Inspect Object"
            "Splice into Listener"
            "Context Actions")))

(defmethod describe-pointer-actions ((obj null))
  (values "#<DESKTOP-SESSION>"
          "Focus / Interact"
          "Splice into Listener"
          "Window / Context Actions"))

;;; ---------------------------------------------------------------------------
;;; 3. Motif / CDE Parametric Theme Class (CLOS)
;;; ---------------------------------------------------------------------------

(defvar *theme-generation* 1)

(defun theme-generation ()
  *theme-generation*)

(defun %bump-theme-generation ()
  (incf *theme-generation*))

(defclass motif-theme ()
  ((name              :initarg :name              :initform :motif-crimson :accessor theme-name)
   (documentation     :initarg :documentation     :initform ""             :accessor theme-documentation)
   (active-base       :initarg :active-base       :initform #xB24D58FF     :accessor theme-active-base)
   (chrome-base       :initarg :chrome-base       :initform #x7E8F9CFF     :accessor theme-chrome-base)
   (backdrop-base     :initarg :backdrop-base     :initform #x3C5E69FF     :accessor theme-backdrop-base)
   (well-base         :initarg :well-base         :initform #x1A2128FF     :accessor theme-well-base)
   (backdrop-pattern  :initarg :backdrop-pattern  :initform :weave         :accessor theme-backdrop-pattern)
   (backdrop-contrast :initarg :backdrop-contrast :initform 0.08f0         :accessor theme-backdrop-contrast)
   (frame-border-w    :initarg :frame-border-w    :initform 5              :accessor theme-frame-border-w)
   (titlebar-h        :initarg :titlebar-h        :initform 24             :accessor theme-titlebar-h)
   ;; Derived parametric bevel ramps (auto-computed!)
   (chrome-ramp       :initform nil :accessor theme-chrome-ramp)
   (active-ramp       :initform nil :accessor theme-active-ramp)
   ;; Derived code/data well palette (auto-adapts to dark vs light well!)
   (well-light-p      :initform nil        :accessor theme-well-light-p)
   (well-fg           :initform #xE3E8F2FF :accessor theme-well-fg)
   (gutter-bg         :initform #x141A20FF :accessor theme-gutter-bg)
   (cur-line-bg       :initform #x25303BFF :accessor theme-cur-line-bg)
   (muted-fg          :initform #x7C899EFF :accessor theme-muted-fg)
   (syn-def           :initform #xE9A0B4FF :accessor theme-syn-def)
   (syn-kw            :initform #x7ED0E6FF :accessor theme-syn-kw)
   (syn-str           :initform #x9BD996FF :accessor theme-syn-str)
   (syn-com           :initform #x778599FF :accessor theme-syn-com)
   (syn-num           :initform #xF2BE74FF :accessor theme-syn-num)
   (search-bg         :initform #x59411BFF :accessor theme-search-bg)
   (search-border     :initform #xF2BE74FF :accessor theme-search-border)
   (ok-fg             :initform #x9BD996FF :accessor theme-ok-fg)
   (warn-fg           :initform #xF2BE74FF :accessor theme-warn-fg)
   (err-fg            :initform #xF27988FF :accessor theme-err-fg))
  (:documentation "Parametric Motif/CDE theme computing 5-tone bevel ramps and syntax tones from 4 base colors."))

(defun %recompute-theme-derived (theme)
  (let* ((well (theme-well-base theme))
         (light-p (> (rgba-relative-luminance well) 0.52f0)))
    (setf (theme-chrome-ramp theme) (compute-bevel-ramp (theme-chrome-base theme))
          (theme-active-ramp theme) (compute-bevel-ramp (theme-active-base theme))
          (theme-well-light-p theme) light-p
          (theme-well-fg theme) (if light-p #x181B22FF #xE3E8F2FF)
          (theme-gutter-bg theme) (if light-p
                                      (adjust-rgba-luma well -0.08f0)
                                      (adjust-rgba-luma well -0.22f0))
          (theme-cur-line-bg theme) (if light-p
                                        (adjust-rgba-luma well -0.07f0)
                                        (adjust-rgba-luma well  0.09f0))
          (theme-muted-fg theme) (if light-p #x626A7AFF #x7C899EFF)
          (theme-syn-def theme)  (if light-p #x7A2356FF #xE9A0B4FF)
          (theme-syn-kw theme)   (if light-p #x0D5C85FF #x7ED0E6FF)
          (theme-syn-str theme)  (if light-p #x1E6E35FF #x9BD996FF)
          (theme-syn-com theme)  (if light-p #x727885FF #x778599FF)
          (theme-syn-num theme)  (if light-p #xA8510CFF #xF2BE74FF)
          (theme-search-bg theme)     (if light-p #xFFE688FF #x59411BFF)
          (theme-search-border theme) (if light-p #x9C6600FF #xF2BE74FF)
          (theme-ok-fg theme)   (if light-p #x166830FF #x7EE29FFF)
          (theme-warn-fg theme) (if light-p #x9C6600FF #xF2BE74FF)
          (theme-err-fg theme)  (if light-p #xA62134FF #xF7768EFF))
    (%bump-theme-generation)
    theme))

(defmethod initialize-instance :after ((theme motif-theme) &key)
  (%recompute-theme-derived theme))

(defmethod (setf theme-active-base) :after (val (theme motif-theme))
  (declare (ignore val))
  (%recompute-theme-derived theme))

(defmethod (setf theme-chrome-base) :after (val (theme motif-theme))
  (declare (ignore val))
  (%recompute-theme-derived theme))

(defmethod (setf theme-well-base) :after (val (theme motif-theme))
  (declare (ignore val))
  (%recompute-theme-derived theme))

(defmethod (setf theme-backdrop-base) :after (val (theme motif-theme))
  (declare (ignore val))
  (%bump-theme-generation))

(defmethod (setf theme-backdrop-pattern) :after (val (theme motif-theme))
  (declare (ignore val))
  (%bump-theme-generation))

(defmethod (setf theme-backdrop-contrast) :after (val (theme motif-theme))
  (declare (ignore val))
  (%bump-theme-generation))

(defmethod present-object ((theme motif-theme))
  (values 'presentation-object
          (format nil "#<MOTIF-THEME ~S (~S)>"
                  (theme-name theme) (theme-backdrop-pattern theme))))

(defmethod describe-pointer-actions ((theme motif-theme))
  (values (format nil "#<MOTIF-THEME ~S>" (theme-name theme))
          "Activate / Inspect Theme"
          "Splice Theme into Listener"
          "Edit Theme Source"))

;;; ---------------------------------------------------------------------------
;;; 4. Unified 5px Motif Window Frame Decorator (Native Panes + Wayland SSD!)
;;; ---------------------------------------------------------------------------

(defgeneric frame-content-geometry (theme width height)
  (:documentation "Return the content origin and extent shared by frame painting and input."))
(defmethod frame-content-geometry ((theme motif-theme) width height)
  (let ((inset (1+ (theme-frame-border-w theme))) (title (1+ (theme-titlebar-h theme))))
    (values inset (+ inset title) (max 20 (- width (* 2 inset)))
            (max 16 (- (max 20 (- height (* 2 inset))) title)))))

(defmethod draw-window-frame ((theme motif-theme) canvas w h title
                              &key focused-p hovered-p badge floating-p)
  "Render the full 5px chiseled Motif outer frame with 4 corner resize grip notches
and 24px Motif titlebar (menu bar, bold title + optional badge, float gadget, close x).
Returns (VALUES CONTENT-X CONTENT-Y CONTENT-W CONTENT-H MENU-RECT TITLE-RECT FLOAT-RECT CLOSE-RECT)."
  (let* ((fw (theme-frame-border-w theme))  ;; 5px outer Motif frame
         (th (theme-titlebar-h theme))      ;; 24px titlebar
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (fr (cond (hovered-p (compute-bevel-ramp #xC8943EFF))
                   (focused-p ar)
                   (t cr)))
         (f-base (bevel-ramp-base fr))
         (f-hi   (bevel-ramp-hi fr))
         (f-lo   (bevel-ramp-lo fr))
         (f-fg   (bevel-ramp-fg fr))
         (dark-line #x161B20FF)
         ;; Inner frame coordinates inside 5px outer frame + 1px dark outline
         (ix (+ fw 1))
         (iy (+ fw 1))
         (iw (max 20 (- w (* 2 (+ fw 1)))))
         (ih (max 20 (- h (* 2 (+ fw 1)))))
         (btn-w 24)
         (menu-x ix)
         (close-x (- (+ ix iw) btn-w))
         (float-x (- close-x btn-w))
         (title-x (+ menu-x btn-w))
         (title-w (max 20 (- float-x title-x))))
    ;; 1) Outer 1px crisp dark border + 5px chiseled Motif frame
    (canvas-fill-rect canvas 0 0 w h dark-line)
    (canvas-fill-bevel-rect canvas 1 1 (- w 2) (- h 2) f-base f-hi f-lo :bevel 2)

    ;; 2) Authentic CDE corner resize grip notches (16px from each corner on outer frame)
    (let ((notch 16))
      (when (and (> w (* 2 notch)) (> h (* 2 notch)))
        ;; Top-left & Top-right vertical notches on top edge
        (canvas-draw-groove canvas notch 1 fw :orientation :vertical :hi-rgba f-hi :lo-rgba f-lo)
        (canvas-draw-groove canvas (- w notch 2) 1 fw :orientation :vertical :hi-rgba f-hi :lo-rgba f-lo)
        ;; Bottom-left & Bottom-right vertical notches on bottom edge
        (canvas-draw-groove canvas notch (- h fw 1) fw :orientation :vertical :hi-rgba f-hi :lo-rgba f-lo)
        (canvas-draw-groove canvas (- w notch 2) (- h fw 1) fw :orientation :vertical :hi-rgba f-hi :lo-rgba f-lo)
        ;; Left & Right horizontal notches near top/bottom corners
        (canvas-draw-groove canvas 1 notch fw :orientation :horizontal :hi-rgba f-hi :lo-rgba f-lo)
        (canvas-draw-groove canvas 1 (- h notch 2) fw :orientation :horizontal :hi-rgba f-hi :lo-rgba f-lo)
        (canvas-draw-groove canvas (- w fw 1) notch fw :orientation :horizontal :hi-rgba f-hi :lo-rgba f-lo)
        (canvas-draw-groove canvas (- w fw 1) (- h notch 2) fw :orientation :horizontal :hi-rgba f-hi :lo-rgba f-lo)))

    ;; 3) Inner 1px recessed cavity outline & chrome plate background
    (canvas-stroke-rect canvas fw fw (- w (* 2 fw)) (- h (* 2 fw)) 1 dark-line)
    (canvas-fill-rect canvas ix iy iw ih (bevel-ramp-base cr))

    ;; 4) Motif Titlebar row (menu button | raised title bar | float gadget | close x)
    ;; Left window-menu button (`---` bar)
    (canvas-fill-bevel-rect canvas menu-x iy btn-w th f-base f-hi f-lo :bevel 2)
    (canvas-fill-rect canvas (+ menu-x 6) (+ iy 10) 12 4 f-lo)
    (canvas-fill-rect canvas (+ menu-x 7) (+ iy 11) 10 2 f-hi)
    (canvas-fill-rect canvas (+ menu-x btn-w -1) iy 1 th dark-line)

    ;; Center title block
    (canvas-fill-bevel-rect canvas title-x iy title-w th f-base f-hi f-lo :bevel 2)
    (let* ((badge-str (or badge (when floating-p "FLOAT")))
           (badge-w (if badge-str (+ (measure-text badge-str :font :mono-small) 12) 0))
           (avail-w (max 24 (- title-w badge-w 16)))
           (max-ch (max 6 (truncate avail-w 7)))
           (shown (truncate-text (or title "") max-ch)))
      (canvas-draw-text canvas shown (+ title-x 8) (+ iy 5) f-fg :font :ui-bold)
      (when (and badge-str (> title-w (+ badge-w 40)))
        (let ((bx (- (+ title-x title-w) badge-w 6)))
          (canvas-fill-rect canvas bx (+ iy 4) badge-w (- th 8) #x181F29FF)
          (canvas-stroke-rect canvas bx (+ iy 4) badge-w (- th 8) 1 f-hi)
          (canvas-draw-text canvas badge-str (+ bx 6) (+ iy 6) #xF5D79BFF :font :mono-small))))

    ;; Right float/tile gadget (`[]` square or inner dot when floating)
    (canvas-fill-rect canvas float-x iy 1 th dark-line)
    (canvas-fill-bevel-rect canvas (1+ float-x) iy (1- btn-w) th f-base f-hi f-lo :bevel 2)
    (if floating-p
        (canvas-fill-bevel-rect canvas (+ float-x 8) (+ iy 8) 8 8 f-base f-hi f-lo :bevel 1 :sunken-p t)
        (canvas-stroke-rect canvas (+ float-x 7) (+ iy 7) 10 10 1 f-fg))

    ;; Far-right close gadget (`x`)
    (canvas-fill-rect canvas close-x iy 1 th dark-line)
    (canvas-fill-bevel-rect canvas (1+ close-x) iy (1- btn-w) th f-base f-hi f-lo :bevel 2)
    (canvas-draw-text canvas "x" (+ close-x 9) (+ iy 4) f-fg :font :ui-bold)

    ;; Bottom titlebar separator line
    (canvas-fill-rect canvas ix (+ iy th) iw 1 dark-line)

    (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
      (values cx cy cw ch
            (list menu-x iy btn-w th)
            (list title-x iy title-w th)
            (list float-x iy btn-w th)
            (list close-x iy btn-w th)))))

;;; ---------------------------------------------------------------------------
;;; 5. Cached Procedural BGRA Backdrop Tile Renderer (0 B GC Steady State!)
;;; ---------------------------------------------------------------------------

(declaim (inline %pack-premul-bgra32))
(defun %pack-premul-bgra32 (rgba)
  (declare (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 0)))
  (let* ((r (ldb (byte 8 24) rgba))
         (g (ldb (byte 8 16) rgba))
         (b (ldb (byte 8  8) rgba))
         (a (ldb (byte 8  0) rgba))
         (pr (truncate (+ (* r a) 127) 255))
         (pg (truncate (+ (* g a) 127) 255))
         (pb (truncate (+ (* b a) 127) 255)))
    (logior (ash a 24) (ash pr 16) (ash pg 8) pb)))

(defun %build-pattern-tile (pattern base-rgba contrast)
  "Build a small procedural BGRA tile array for PATTERN and return (VALUES TILE-VEC TILE-SIZE)."
  (let* ((c (max 0.0f0 (min 0.30f0 (float contrast 1.0f0))))
         (p-base (%pack-premul-bgra32 base-rgba))
         (p-hi   (%pack-premul-bgra32 (adjust-rgba-luma base-rgba (* c 1.4f0))))
         (p-lo   (%pack-premul-bgra32 (adjust-rgba-luma base-rgba (* (- c) 1.5f0))))
         (sz (case pattern
               (:weave 8)
               (:grid 24)
               (:stipple 4)
               (:parens 16)
               (:linen 4)
               (otherwise 1)))
         (tile (make-array (* sz sz) :element-type '(unsigned-byte 32)
                                     :initial-element p-base)))
    (flet ((put (x y px)
             (setf (aref tile (+ (* (mod y sz) sz) (mod x sz))) px)))
      (case pattern
        (:weave
         ;; Classic CDE 8x8 diagonal workstation tweed weave
         (dotimes (y sz)
           (dotimes (x sz)
             (let ((m (mod (+ x y) 4)))
               (cond ((= m 0) (put x y p-hi))
                     ((= m 2) (put x y p-lo)))))))
        (:grid
         ;; SGI 24x24 etched blueprint drafting grid with subtle center crosshair
         (dotimes (i sz)
           (put i 0 p-lo) (put 0 i p-lo)
           (put i 1 p-hi) (put 1 i p-hi))
         (put 12 11 p-hi) (put 12 12 p-hi) (put 12 13 p-hi)
         (put 11 12 p-hi) (put 13 12 p-hi))
        (:stipple
         ;; Crisp X11 / NeXT 4x4 architectural stipple
         (put 0 0 p-lo) (put 2 2 p-lo)
         (put 1 0 p-hi) (put 3 2 p-hi))
        (:parens
         ;; Symbolics 16x16 subtle architectural `( )` chevron lattice
         (dolist (pt '((4 . 2) (3 . 3) (2 . 5) (2 . 6) (3 . 8) (4 . 9)
                       (11 . 2) (12 . 3) (13 . 5) (13 . 6) (12 . 8) (11 . 9)))
           (put (car pt) (cdr pt) p-lo)
           (put (1+ (car pt)) (1+ (cdr pt)) p-hi)))
        (:linen
         ;; Subtle 4x4 horizontal CRT/linen scan texture
         (dotimes (x sz)
           (put x 0 p-lo)
           (put x 2 p-hi)))))
    (values tile sz)))

(defmethod render-backdrop-canvas ((theme motif-theme) canvas)
  "Tile the procedural backdrop pattern into CANVAS once (fast sap-ref-32 loop)."
  (let* ((w (the fixnum (canvas-width canvas)))
         (h (the fixnum (canvas-height canvas)))
         (sap (canvas-sap canvas))
         (pat (theme-backdrop-pattern theme))
         (base (theme-backdrop-base theme)))
    (if (eq pat :solid)
        (canvas-clear canvas base)
        (multiple-value-bind (tile sz)
            (%build-pattern-tile pat base (theme-backdrop-contrast theme))
          (declare (type (simple-array (unsigned-byte 32) (*)) tile)
                   (type fixnum w h sz)
                   (optimize (speed 3) (safety 1)))
          (loop for py fixnum from 0 below h do
            (let* ((ty (mod py sz))
                   (trow (the fixnum (* ty sz)))
                   (crow (the fixnum (* (the fixnum (* py w)) 4))))
              (declare (type fixnum ty trow crow))
              (loop for px fixnum from 0 below w do
                (setf (sb-sys:sap-ref-32 sap (the fixnum (+ crow (the fixnum (* px 4)))))
                      (aref tile (the fixnum (+ trow (mod px sz)))))))))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; 6. Theme Registry, All 5 Bundled Motif Presets & Live Settings
;;; ---------------------------------------------------------------------------

(defvar *themes* (make-hash-table :test #'eq)
  "Registry of live desktop themes keyed by keyword name.")

(defvar *active-theme* nil
  "Currently active THEME-PROTOCOL instance.")

(defun define-theme (name &key (class 'motif-theme)
                            active-base chrome-base backdrop-base well-base
                            (backdrop-pattern :weave) (backdrop-contrast 0.08f0)
                            (frame-border-w 5) (titlebar-h 24)
                            (documentation ""))
  (let ((th (make-instance class
                           :name name
                           :documentation documentation
                           :active-base active-base
                           :chrome-base chrome-base
                           :backdrop-base backdrop-base
                           :well-base well-base
                           :backdrop-pattern backdrop-pattern
                           :backdrop-contrast backdrop-contrast
                           :frame-border-w frame-border-w
                           :titlebar-h titlebar-h)))
    (setf (gethash name *themes*) th)
    th))

(defun find-theme (name)
  (gethash name *themes*))

(defun list-themes ()
  (let ((out '()))
    (maphash (lambda (k v) (declare (ignore k)) (push v out)) *themes*)
    (sort out #'string< :key (lambda (th) (symbol-name (theme-name th))))))

(defun active-theme ()
  (or *active-theme*
      (setf *active-theme* (find-theme :motif-crimson))))

(defun set-active-theme (name-or-theme)
  (let ((th (if (typep name-or-theme 'motif-theme)
                name-or-theme
                (find-theme name-or-theme))))
    (unless th
      (error "Unknown theme: ~S" name-or-theme))
    (setf *active-theme* th)
    (%bump-theme-generation)
    th))

;; Bundle all 5 curated Motif / CDE Workstation presets (Crimson & Slate = Default!)
(define-theme :motif-crimson
  :active-base      #xB24D58FF
  :chrome-base      #x7E8F9CFF
  :backdrop-base    #x3C5E69FF
  :well-base        #x1A2128FF
  :backdrop-pattern :weave
  :documentation "Classic CDE Crimson & Slate workstation palette (default flagship theme).")

(define-theme :motif-indigo
  :active-base      #x5A5EA6FF
  :chrome-base      #x98A2AEFF
  :backdrop-base    #x33475EFF
  :well-base        #x171B26FF
  :backdrop-pattern :grid
  :documentation "SGI Indigo Magic workstation palette with etched blueprint drafting backdrop.")

(define-theme :motif-obsidian
  :active-base      #xB56A3AFF
  :chrome-base      #x3B4554FF
  :backdrop-base    #x1A2029FF
  :well-base        #x10141BFF
  :backdrop-pattern :parens
  :documentation "Dark Obsidian Motif night-coding workstation with burnished copper active chrome.")

(define-theme :motif-broica
  :active-base      #x2D7A7EFF
  :chrome-base      #x99988FFF
  :backdrop-base    #x385250FF
  :well-base        #x18201FFF
  :backdrop-pattern :weave
  :documentation "Sun Solaris Broica Teal & warm stone-grey workstation palette.")

(define-theme :motif-parchment
  :active-base      #x7D3B56FF
  :chrome-base      #xB8B1A5FF
  :backdrop-base    #x484554FF
  :well-base        #xF5F1E6FF
  :backdrop-pattern :linen
  :documentation "Symbolics Warm Parchment light-paper code wells with plum/linen Motif chrome.")

(setf *active-theme* (find-theme :motif-crimson))

;; Live observable desktop settings wired into Settings Studio & ~/.config/generix/config.lisp!
(define-setting :active-theme
  (member :motif-crimson :motif-indigo :motif-obsidian :motif-broica :motif-parchment)
  :motif-crimson
  "Active Motif / CDE desktop color theme preset (hot-swappable live).")

(define-setting :backdrop-pattern
  (member :weave :grid :stipple :parens :linen :solid)
  :weave
  "Procedural cached BGRA backdrop tile pattern (0 B GC per frame).")

(define-setting :chrome-mode
  (member :front-panel :front-panel+top-strip)
  :front-panel
  "Pure bottom CDE Front Panel (:front-panel) or Front Panel + slim top status strip.")

(define-setting :ui-font-mode
  (member :sans :mono)
  :sans
  "Dual Sans UI + Mono Code pairing (:sans) or uniform monospace everywhere (:mono).")
