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
   "Draw chrome and return content bounds, then menu, title, float and close rectangles.
Native frames supply :BADGE (possibly NIL). Foreign SSDs supply :FLOATING-P without
:BADGE and require the compositor's fixed menu, float and close positions.")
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
   (chrome-light-p    :initform t          :accessor theme-chrome-light-p)
   (well-fg           :initform #xE3E8F2FF :accessor theme-well-fg)
   (well-dim-bg       :initform #x28323CFF :accessor theme-well-dim-bg)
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
   (err-fg            :initform #xF27988FF :accessor theme-err-fg)
   ;; Surface-aware chrome semantic tokens (auto-adapt to chrome-base luminance!)
   (chrome-muted-fg   :initform #x2B343EFF :accessor theme-chrome-muted-fg)
   (chrome-ok-fg      :initform #x0E5A28FF :accessor theme-chrome-ok-fg)
   (chrome-warn-fg    :initform #x7D4A00FF :accessor theme-chrome-warn-fg)
   (chrome-err-fg     :initform #x8F182BFF :accessor theme-chrome-err-fg)
   (chrome-accent-fg  :initform #x0B4B6EFF :accessor theme-chrome-accent-fg)
   ;; Subtle status pill fills matched to well-light-p
   (ok-bg             :initform #x163122FF :accessor theme-ok-bg)
   (warn-bg           :initform #x352B14FF :accessor theme-warn-bg)
   (err-bg            :initform #x461A22FF :accessor theme-err-bg)
   ;; Parametric diff tokens (row washes, intraline highlights, hunk headers)
   (diff-add-bg       :initform #x183024FF :accessor theme-diff-add-bg)
   (diff-add-fg       :initform #x7EE29FFF :accessor theme-diff-add-fg)
   (diff-add-word-bg  :initform #x225638FF :accessor theme-diff-add-word-bg)
   (diff-del-bg       :initform #x381D24FF :accessor theme-diff-del-bg)
   (diff-del-fg       :initform #xF7768EFF :accessor theme-diff-del-fg)
   (diff-del-word-bg  :initform #x622634FF :accessor theme-diff-del-word-bg)
   (diff-hunk-bg      :initform #x1B2E42FF :accessor theme-diff-hunk-bg)
   (diff-hunk-fg      :initform #x7ED0E6FF :accessor theme-diff-hunk-fg)
   (hairline          :initform #x12161CFF :accessor theme-hairline))
  (:documentation "Parametric Motif/CDE theme computing 5-tone bevel ramps and syntax tones from 4 base colors."))

(dolist (pair '((theme-chrome-light-p  . "True when THEME's chrome base surface uses dark ink.")
                (theme-well-dim-bg     . "Dimmed inactive fill color inside THEME's sunken well.")
                (theme-chrome-muted-fg . "Contrast-checked muted ink for THEME's chrome surfaces.")
                (theme-chrome-ok-fg    . "Contrast-checked positive/OK semantic ink on THEME's chrome.")
                (theme-chrome-warn-fg  . "Contrast-checked warning semantic ink on THEME's chrome.")
                (theme-chrome-err-fg   . "Contrast-checked error/critical semantic ink on THEME's chrome.")
                (theme-chrome-accent-fg . "Contrast-checked accent semantic ink on THEME's chrome.")
                (theme-ok-bg           . "Subtle positive/OK status pill background matching THEME.")
                (theme-warn-bg         . "Subtle warning status pill background matching THEME.")
                (theme-err-bg          . "Subtle error status pill background matching THEME.")
                (theme-diff-add-bg     . "Subtle row wash background for added diff lines in THEME.")
                (theme-diff-add-fg     . "Contrast-checked indicator/accent foreground for added diff lines in THEME.")
                (theme-diff-add-word-bg . "Emphasized intraline highlight background for added diff word spans in THEME.")
                (theme-diff-del-bg     . "Subtle row wash background for deleted diff lines in THEME.")
                (theme-diff-del-fg     . "Contrast-checked indicator/accent foreground for deleted diff lines in THEME.")
                (theme-diff-del-word-bg . "Emphasized intraline highlight background for deleted diff word spans in THEME.")
                (theme-diff-hunk-bg    . "Header strip background for @@ diff hunk bars in THEME.")
                (theme-diff-hunk-fg    . "Contrast-checked foreground for @@ diff hunk bars in THEME.")
                (theme-hairline        . "Crisp 1px structural hairline border color for THEME.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defclass genera-beos-theme (motif-theme) ()
  (:documentation "Left-anchored document tabs on a charcoal presentation desktop."))

(defclass amiga-wb3-theme (motif-theme) ()
  (:documentation "Workbench steel, cobalt, and single-pixel light and shadow pens."))

;;; Safe generic accessors on MOTIF-THEME for Chroma Lithograph tokens (0 B GC)
(defgeneric theme-signal-accent (theme)
  (:documentation "High-visibility signal accent color for alerts, live indicators and focus highlights."))
(defmethod theme-signal-accent ((theme motif-theme)) (theme-active-base theme))

(defgeneric theme-rule-muted (theme)
  (:documentation "Muted structural divider/border rule color for inactive frames and secondary rules."))
(defmethod theme-rule-muted ((theme motif-theme)) (bevel-ramp-lo (theme-chrome-ramp theme)))

(defgeneric theme-shadow-rgba (theme)
  (:documentation "Hard graphic offset shadow color for floating windows and popups."))
(defmethod theme-shadow-rgba ((theme motif-theme)) #x030509B0)

(defgeneric theme-inactive-flag-bg (theme)
  (:documentation "Title flag fill color for unfocused windows."))
(defmethod theme-inactive-flag-bg ((theme motif-theme)) (bevel-ramp-sel (theme-chrome-ramp theme)))

(defgeneric theme-inactive-flag-fg (theme)
  (:documentation "Title flag ink color for unfocused windows."))
(defmethod theme-inactive-flag-fg ((theme motif-theme)) (theme-chrome-muted-fg theme))

(defgeneric theme-wholine-bg (theme)
  (:documentation "Bottom who-line / status strip background color."))
(defmethod theme-wholine-bg ((theme motif-theme)) (theme-well-base theme))

(defgeneric theme-wholine-fg (theme)
  (:documentation "Bottom who-line / status strip primary ink color."))
(defmethod theme-wholine-fg ((theme motif-theme)) (theme-well-fg theme))

(defgeneric theme-wholine-dim (theme)
  (:documentation "Bottom who-line / status strip secondary muted ink color."))
(defmethod theme-wholine-dim ((theme motif-theme)) (theme-muted-fg theme))

(defgeneric theme-disabled-fg (theme)
  (:documentation "Contrast-checked ink color for disabled controls."))
(defmethod theme-disabled-fg ((theme motif-theme)) (theme-chrome-muted-fg theme))

(defgeneric theme-surface-0 (theme)
  (:documentation "Recessed / tray chrome surface tone (below chrome-base)."))
(defmethod theme-surface-0 ((theme motif-theme)) (bevel-ramp-sel (theme-chrome-ramp theme)))

(defgeneric theme-surface-2 (theme)
  (:documentation "Elevated / card chrome surface tone (above chrome-base)."))
(defmethod theme-surface-2 ((theme motif-theme)) (bevel-ramp-hi (theme-chrome-ramp theme)))

(defclass litho-theme (motif-theme)
  ((frame-border-w             :initform 2)
   (titlebar-h                 :initform 28)
   (signal-accent              :initarg :signal-accent    :initform #xD44D28FF :accessor theme-signal-accent)
   (rule-muted                 :initarg :rule-muted       :initform #xBFB8A6FF :accessor theme-rule-muted)
   (shadow-rgba                :initarg :shadow-rgba      :initform #x161614FF :accessor theme-shadow-rgba)
   (inactive-flag-bg           :initarg :inactive-flag-bg :initform #xE2DDD0FF :accessor theme-inactive-flag-bg)
   (inactive-flag-fg           :initarg :inactive-flag-fg :initform #x5C5950FF :accessor theme-inactive-flag-fg)
   (wholine-bg                 :initarg :wholine-bg       :initform #x161614FF :accessor theme-wholine-bg)
   (wholine-fg                 :initarg :wholine-fg       :initform #xF5F2E8FF :accessor theme-wholine-fg)
   (wholine-dim                :initarg :wholine-dim      :initform #xA8A395FF :accessor theme-wholine-dim)
   (disabled-fg-seed           :initarg :disabled-fg      :initform #x78746AFF :accessor litho-disabled-fg-seed)
   (disabled-fg                :initform #x78746AFF       :accessor theme-disabled-fg)
   (surface-0                  :initarg :surface-0        :initform #xE8E3D5FF :accessor theme-surface-0)
   (surface-2                  :initarg :surface-2        :initform #xFAF8F0FF :accessor theme-surface-2)
   (ink-strong                 :initarg :hairline :initarg :ink-strong :initform #x161614FF :accessor litho-ink-strong)
   (cobalt                     :initarg :cobalt           :initform #x2157B0FF :accessor litho-cobalt)
   (jade                       :initarg :jade             :initform #x1B7D4CFF :accessor litho-jade)
   (amber                      :initarg :amber            :initform #xB8730BFF :accessor litho-amber)
   (lilac                      :initarg :lilac            :initform #x723EB0FF :accessor litho-lilac)
   (err-accent                 :initarg :err              :initform #xC92A2AFF :accessor litho-err)
   ;; Precomputed 0-B-GC derived tokens (refreshed in %recompute-theme-derived)
   (signal-accent-fg           :initform #xF5F2E8FF        :accessor litho-signal-accent-fg)
   (badge-accent-fg            :initform #xD44D28FF        :accessor litho-badge-accent-fg)
   (shadow-inactive-rgba       :initform #x16161460        :accessor litho-shadow-inactive-rgba)
   (spine-stripe-rgba          :initform #xC4BEB1FF        :accessor litho-spine-stripe-rgba)
   (spine-stripe-inactive-rgba :initform #xD6D0C2FF        :accessor litho-spine-stripe-inactive-rgba))
  (:documentation "Chroma Lithograph architectural print theme: crisp ink rules, flat tonal surfaces,
solid-ink title flags, stippled spines, and hard graphic offset shadows."))

(defun litho-theme-p (theme)
  "Return T when THEME is a Chroma Lithograph LITHO-THEME instance."
  (typep theme 'litho-theme))

(defclass mono-theme (motif-theme)
  ((frame-border-w        :initform 1)
   (titlebar-h            :initform 22)
   (mono-ink              :initarg :mono-ink        :initform #x1A2116FF :accessor theme-mono-ink)
   (mono-ground           :initarg :mono-ground     :initform #xC4CCB0FF :accessor theme-mono-ground)
   (mono-surface          :initarg :mono-surface    :initform #xB8C2A4FF :accessor theme-mono-surface)
   (mono-muted            :initarg :mono-muted      :initform #x56604BFF :accessor theme-mono-muted)
   (rule-muted            :initarg :rule-muted      :initform #x8A947BFF :accessor theme-rule-muted)
   (mono-ansi-palette     :initform nil             :accessor %mono-ansi-palette)
   (mono-color-palette    :initform nil             :accessor %mono-color-palette))
  (:documentation "Monochrome Casio LCD / E-Ink theme: strict 4-tone ink/ground ramp, 1px solid hairlines,
inverted focus blocks, zero shadows, zero gradients, and zero backdrop shaders."))

(dolist (pair '((theme-mono-ink     . "Primary high-contrast ink RGBA32 for a MONO-THEME.")
                (theme-mono-ground  . "Primary bright LCD/e-paper ground RGBA32 for a MONO-THEME.")
                (theme-mono-surface . "Secondary recessed/panel ground RGBA32 for a MONO-THEME.")
                (theme-mono-muted   . "Contrast-checked muted/off-segment ink RGBA32 for a MONO-THEME.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun mono-theme-p (theme)
  "Return T when THEME is a monochrome Casio LCD / E-Ink MONO-THEME instance."
  (typep theme 'mono-theme))

(defun mono-allow-content-color-p ()
  "Return T when :MONO-ALLOW-CONTENT-COLOR permits subtle muted syntax/ANSI hues inside mono themes."
  (let ((s (find-setting :mono-allow-content-color)))
    (and s (not (null (setting-value :mono-allow-content-color))))))

(defmethod theme-signal-accent ((theme mono-theme)) (theme-mono-ink theme))
(defmethod theme-shadow-rgba ((theme mono-theme)) #x00000000)
(defmethod theme-inactive-flag-bg ((theme mono-theme)) (theme-mono-surface theme))
(defmethod theme-inactive-flag-fg ((theme mono-theme)) (theme-mono-muted theme))
(defmethod theme-wholine-bg ((theme mono-theme)) (theme-mono-ink theme))
(defmethod theme-wholine-fg ((theme mono-theme)) (theme-mono-ground theme))
(defmethod theme-wholine-dim ((theme mono-theme))
  (mix-rgba (theme-mono-ground theme) (theme-mono-ink theme) 0.35f0))
(defmethod theme-disabled-fg ((theme mono-theme)) (theme-mono-muted theme))
(defmethod theme-surface-0 ((theme mono-theme)) (theme-mono-surface theme))
(defmethod theme-surface-2 ((theme mono-theme)) (theme-mono-ground theme))

(defmethod theme-presentation-accent ((theme mono-theme) ptype)
  (declare (ignore ptype))
  (theme-mono-ink theme))

(defmethod theme-bevel-ramp ((theme mono-theme) base)
  (let* ((ink (theme-mono-ink theme))
         (ground (theme-mono-ground theme))
         (surface (theme-mono-surface theme))
         (rule (theme-rule-muted theme))
         (light-p (> (rgba-relative-luminance base) 0.42f0))
         (fg (%ensure-contrast-on (if light-p ink ground) base 4.5f0)))
    (make-bevel-ramp :base base
                     :hi   (if light-p ground rule)
                     :lo   (if light-p ink ground)
                     :sel  (if light-p surface ink)
                     :fg   fg)))

(defun %ptype-accent-bucket (ptype)
  "Classify presentation type symbol/keyword PTYPE into :AMBER, :JADE, :LILAC, :SIGNAL, or :COBALT (0 B GC)."
  (case ptype
    ((:amber :file :pathname :buffer :source) :amber)
    ((:jade :agent :worker :process :session) :jade)
    ((:lilac :command :protocol :setting) :lilac)
    ((:signal :activity :window :surface) :signal)
    (:cobalt :cobalt)
    (otherwise
     (if (symbolp ptype)
         (let ((name (symbol-name ptype)))
           (cond
             ((or (string-equal name "FILE")
                  (string-equal name "PATHNAME")
                  (string-equal name "BUFFER")
                  (string-equal name "SOURCE"))
              :amber)
             ((or (string-equal name "AGENT")
                  (string-equal name "WORKER")
                  (string-equal name "WORKER-HANDLE")
                  (string-equal name "WORKER-RESULT")
                  (string-equal name "PROCESS")
                  (string-equal name "SESSION"))
              :jade)
             ((or (string-equal name "COMMAND")
                  (string-equal name "DESKTOP-COMMAND")
                  (string-equal name "PROTOCOL")
                  (string-equal name "DESKTOP-PROTOCOL")
                  (string-equal name "SETTING")
                  (string-equal name "DESKTOP-SETTING"))
              :lilac)
             ((or (string-equal name "ACTIVITY")
                  (string-equal name "DESKTOP-ACTIVITY")
                  (string-equal name "WINDOW")
                  (string-equal name "DESKTOP-WINDOW")
                  (string-equal name "SURFACE"))
              :signal)
             (t :cobalt)))
         :cobalt))))

(defgeneric theme-presentation-accent (theme ptype)
  (:documentation "Map presentation type keyword/symbol PTYPE to a theme accent RGBA32 (0 B GC)."))

(defmethod theme-presentation-accent ((theme motif-theme) ptype)
  (case (%ptype-accent-bucket ptype)
    (:amber  (theme-warn-fg theme))
    (:jade   (theme-ok-fg theme))
    (:lilac  (theme-syn-def theme))
    (:signal (theme-signal-accent theme))
    (otherwise (theme-syn-kw theme))))

(defmethod theme-presentation-accent ((theme litho-theme) ptype)
  (case (%ptype-accent-bucket ptype)
    (:amber  (litho-amber theme))
    (:jade   (litho-jade theme))
    (:lilac  (litho-lilac theme))
    (:signal (theme-signal-accent theme))
    (otherwise (litho-cobalt theme))))

(defgeneric theme-bevel-ramp (theme base))

(defmethod theme-bevel-ramp ((theme motif-theme) base)
  (compute-bevel-ramp base))

(defmethod theme-bevel-ramp ((theme genera-beos-theme) base)
  (make-bevel-ramp :base base :hi (adjust-rgba-luma base 0.24)
                   :lo (adjust-rgba-luma base -0.52) :sel (adjust-rgba-luma base -0.15)
                   :fg (auto-contrast-fg base)))

(defmethod theme-bevel-ramp ((theme amiga-wb3-theme) base)
  (make-bevel-ramp :base base :hi #xffffffff :lo #x101418ff
                   :sel (adjust-rgba-luma base -0.20)
                   :fg (if (> (rgba-relative-luminance base) 0.52) #x101418ff #xffffffff)))

(defun mix-rgba (a b ratio)
  "Linearly blend packed RGBA32 colors A and B by RATIO in [0.0, 1.0]."
  (let* ((f (max 0.0f0 (min 1.0f0 (float ratio 1.0f0))))
         (inv (- 1.0f0 f))
         (r (round (+ (* inv (ldb (byte 8 24) a)) (* f (ldb (byte 8 24) b)))))
         (g (round (+ (* inv (ldb (byte 8 16) a)) (* f (ldb (byte 8 16) b)))))
         (bl (round (+ (* inv (ldb (byte 8 8) a)) (* f (ldb (byte 8 8) b)))))
         (al (round (+ (* inv (ldb (byte 8 0) a)) (* f (ldb (byte 8 0) b))))))
    (logior (ash (max 0 (min 255 r)) 24)
            (ash (max 0 (min 255 g)) 16)
            (ash (max 0 (min 255 bl)) 8)
            (max 0 (min 255 al)))))

(defparameter *ansi-16-dark-palette*
  #(#x1A1B26FF #xF7768EFF #x9ECE6AFF #xE0AF68FF
    #x7AA2F7FF #xBB9AF7FF #x7DCFFFFF #xC0CAF5FF
    #x565F89FF #xFF899DFF #xB9F27CFF #xFFCB6BFF
    #x89B4FAFF #xCBA6F7FF #x89DCEBFF #xEEF2FFFF)
  "16-color ANSI palette tuned for dark well themes.")

(defparameter *ansi-16-light-palette*
  #(#x2A2F3AFF #xA62134FF #x166830FF #x945D00FF
    #x1B4B9CFF #x6E2C8AFF #x0B5C78FF #x4A5260FF
    #x687080FF #xC4283EFF #x1F7D3EFF #xAD6C00FF
    #x225CC2FF #x8237A3FF #x0E7091FF #x181B22FF)
  "16-color ANSI palette tuned for light well themes (e.g. Symbolics Parchment).")

(defun theme-ansi-palette (theme)
  "Return a 16-color RGBA vector matching THEME's well luminance (or strict mono ramp for MONO-THEME)."
  (cond
    ((mono-theme-p theme)
     (if (mono-allow-content-color-p)
         (or (%mono-color-palette theme) *ansi-16-light-palette*)
         (or (%mono-ansi-palette theme) *ansi-16-light-palette*)))
    ((theme-well-light-p theme) *ansi-16-light-palette*)
    (t *ansi-16-dark-palette*)))

(defun theme-semantic-fg (theme role &key (surface :well))
  "Resolve semantic color ROLE (:fg :ok :warn :err :muted :kw :num :str :def :accent :well)
with guaranteed contrast on SURFACE (:well, :chrome, or :active)."
  (let ((on-light (ecase surface
                    (:well (theme-well-light-p theme))
                    (:chrome (theme-chrome-light-p theme))
                    (:active (> (rgba-relative-luminance (theme-active-base theme)) 0.42f0)))))
    (case surface
      (:chrome
       (case role
         (:ok (theme-chrome-ok-fg theme))
         (:warn (theme-chrome-warn-fg theme))
         (:err (theme-chrome-err-fg theme))
         (:muted (theme-chrome-muted-fg theme))
         ((:kw :accent) (theme-chrome-accent-fg theme))
         (:num (theme-chrome-warn-fg theme))
         (:str (theme-chrome-ok-fg theme))
         (:def (theme-chrome-err-fg theme))
         (:well (theme-well-fg theme))
         (otherwise (bevel-ramp-fg (theme-chrome-ramp theme)))))
      (:active
       (case role
         (:muted (if on-light #x2B343EFF #xD6DCE6FF))
         (:ok (if on-light #x0E5A28FF #xB8F5CBFF))
         (:warn (if on-light #x7D4A00FF #xFFE09EFF))
         (:err (if on-light #x8F182BFF #xFFC2CBFF))
         (otherwise (bevel-ramp-fg (theme-active-ramp theme)))))
      (otherwise
       (case role
         (:ok (theme-ok-fg theme))
         (:warn (theme-warn-fg theme))
         (:err (theme-err-fg theme))
         (:kw (theme-syn-kw theme))
         (:num (theme-syn-num theme))
         (:str (theme-syn-str theme))
         (:def (theme-syn-def theme))
         (:muted (theme-muted-fg theme))
         (:accent (if on-light (theme-syn-def theme) (theme-syn-kw theme)))
         ((:well :fg) (theme-well-fg theme))
         (otherwise (theme-well-fg theme)))))))

(defun %luma-contrast-ratio (fg bg)
  (let* ((l1 (rgba-relative-luminance fg))
         (l2 (rgba-relative-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05f0) (+ lo 0.05f0))))

(defun %ensure-contrast-on (fg bg &optional (min-ratio 3.6f0))
  "Nudge FG toward dark ink or bright ivory (preserving hue) until contrast vs BG >= MIN-RATIO."
  (if (>= (%luma-contrast-ratio fg bg) min-ratio)
      fg
      (let* ((bg-luma (rgba-relative-luminance bg))
             (pole (if (> bg-luma 0.48f0) #x080B10FF #xF7FAFFFF)))
        (loop for step from 1 to 12
              for cand = (mix-rgba fg pole (/ (float step 1.0f0) 12.0f0))
              when (>= (%luma-contrast-ratio cand bg) min-ratio)
                return cand
              finally (return pole)))))

(defmethod theme-bevel-ramp ((theme litho-theme) base)
  (let* ((light-p (> (rgba-relative-luminance base) 0.48f0))
         (dark-ink (if (< (rgba-relative-luminance (litho-ink-strong theme)) 0.25f0)
                       (litho-ink-strong theme)
                       #x131411FF))
         (light-ink (if (> (rgba-relative-luminance (theme-wholine-fg theme)) 0.80f0)
                        (theme-wholine-fg theme)
                        #xF5F2E8FF))
         (fg (%ensure-contrast-on (if light-p dark-ink light-ink) base 4.2f0)))
    (if (= base (theme-chrome-base theme))
        (make-bevel-ramp :base base
                         :hi   (theme-surface-2 theme)
                         :lo   (theme-rule-muted theme)
                         :sel  (theme-surface-0 theme)
                         :fg   fg)
        (make-bevel-ramp :base base
                         :hi   (adjust-rgba-luma base  0.22f0)
                         :lo   (adjust-rgba-luma base -0.36f0)
                         :sel  (adjust-rgba-luma base -0.14f0)
                         :fg   fg))))

;; Pre-Litho live images defined %recompute-theme-derived as an ordinary DEFUN.
;; Clear a non-generic binding right before DEFGENERIC on hot-reload so
;; reload-generix upgrades cleanly instead of signaling a redefinition error.
(eval-when (:load-toplevel :execute)
  (when (and (fboundp '%recompute-theme-derived)
             (not (typep (fdefinition '%recompute-theme-derived) 'generic-function)))
    (fmakunbound '%recompute-theme-derived)))

(defgeneric %recompute-theme-derived (theme))

(defmethod %recompute-theme-derived ((theme motif-theme))
  (let* ((well (theme-well-base theme))
         (chrome (theme-chrome-base theme))
         (light-p (> (rgba-relative-luminance well) 0.52f0))
         (chrome-ramp (theme-bevel-ramp theme chrome))
         (active-ramp (theme-bevel-ramp theme (theme-active-base theme)))
         (chrome-light-p (< (rgba-relative-luminance (bevel-ramp-fg chrome-ramp)) 0.5f0)))
    (setf (theme-chrome-ramp theme) chrome-ramp
          (theme-active-ramp theme) active-ramp
          (theme-well-light-p theme) light-p
          (theme-chrome-light-p theme) chrome-light-p
          (theme-well-fg theme) (%ensure-contrast-on (if light-p #x181B22FF #xE3E8F2FF) well 5.0f0)
          (theme-well-dim-bg theme) (if light-p
                                        (adjust-rgba-luma well -0.14f0)
                                        (adjust-rgba-luma well  0.14f0))
          (theme-gutter-bg theme) (if light-p
                                      (adjust-rgba-luma well -0.08f0)
                                      (adjust-rgba-luma well -0.22f0))
          (theme-cur-line-bg theme) (if light-p
                                        (adjust-rgba-luma well -0.07f0)
                                        (adjust-rgba-luma well  0.09f0))
          (theme-muted-fg theme) (%ensure-contrast-on (if light-p #x5A6270FF #x8B98AEFF) well 3.3f0)
          (theme-syn-def theme)  (%ensure-contrast-on (if light-p #x7A2356FF #xE9A0B4FF) well 3.6f0)
          (theme-syn-kw theme)   (%ensure-contrast-on (if light-p #x0D5C85FF #x7ED0E6FF) well 3.6f0)
          (theme-syn-str theme)  (%ensure-contrast-on (if light-p #x1E6E35FF #x9BD996FF) well 3.6f0)
          (theme-syn-com theme)  (%ensure-contrast-on (if light-p #x727885FF #x778599FF) well 3.1f0)
          (theme-syn-num theme)  (%ensure-contrast-on (if light-p #xA8510CFF #xF2BE74FF) well 3.6f0)
          (theme-search-bg theme)     (if light-p #xFFE688FF #x59411BFF)
          (theme-search-border theme) (if light-p #x9C6600FF #xF2BE74FF)
          (theme-ok-fg theme)   (%ensure-contrast-on (if light-p #x166830FF #x7EE29FFF) well 3.6f0)
          (theme-warn-fg theme) (%ensure-contrast-on (if light-p #x9C6600FF #xF2BE74FF) well 3.6f0)
          (theme-err-fg theme)  (%ensure-contrast-on (if light-p #xA62134FF #xF7768EFF) well 3.6f0)
          (theme-chrome-muted-fg theme)  (%ensure-contrast-on (if chrome-light-p #x2C3540FF #xA8B5C8FF) chrome 3.4f0)
          (theme-chrome-ok-fg theme)     (%ensure-contrast-on (if chrome-light-p #x0D5225FF #x82E6A2FF) chrome 3.6f0)
          (theme-chrome-warn-fg theme)   (%ensure-contrast-on (if chrome-light-p #x6B3F00FF #xF5C276FF) chrome 3.6f0)
          (theme-chrome-err-fg theme)    (%ensure-contrast-on (if chrome-light-p #x821426FF #xFF8A9BFF) chrome 3.6f0)
          (theme-chrome-accent-fg theme) (%ensure-contrast-on (if chrome-light-p #x0A4263FF #x82D8EEFF) chrome 3.6f0)
          (theme-ok-bg theme)   (if light-p #xD4F0DCFF #x163122FF)
          (theme-warn-bg theme) (if light-p #xF8E8C2FF #x352B14FF)
          (theme-err-bg theme)  (if light-p #xF7D4DAFF #x461A22FF)
          (theme-hairline theme) (if chrome-light-p #x242A32FF #x0A0D12FF))
    (let* ((add-bg (mix-rgba well (if light-p #xC4EED0FF #x0C341DFF) (if light-p 0.42f0 0.42f0)))
           (add-wbg (mix-rgba well (if light-p #x8CE0A6FF #x1C5A34FF) (if light-p 0.58f0 0.62f0)))
           (del-bg (mix-rgba well (if light-p #xF6C4CCFF #x42121CFF) (if light-p 0.42f0 0.42f0)))
           (del-wbg (mix-rgba well (if light-p #xEB96A4FF #x6E1F2EFF) (if light-p 0.55f0 0.60f0)))
           (hunk-bg (mix-rgba well (if light-p #xC8DEF6FF #x102840FF) (if light-p 0.48f0 0.48f0))))
      (setf (theme-diff-add-bg theme) add-bg
            (theme-diff-add-fg theme) (%ensure-contrast-on (if light-p #x14642EFF #x7EE29FFF) add-bg 4.5f0)
            (theme-diff-add-word-bg theme) add-wbg
            (theme-diff-del-bg theme) del-bg
            (theme-diff-del-fg theme) (%ensure-contrast-on (if light-p #x9E1E30FF #xF7768EFF) del-bg 4.5f0)
            (theme-diff-del-word-bg theme) del-wbg
            (theme-diff-hunk-bg theme) hunk-bg
            (theme-diff-hunk-fg theme) (%ensure-contrast-on (if light-p #x0E5280FF #x7ED0E6FF) hunk-bg 4.5f0)))
    (%bump-theme-generation)
    theme))

(defmethod %recompute-theme-derived ((theme litho-theme))
  (let* ((well (theme-well-base theme))
         (chrome (theme-chrome-base theme))
         (light-p (> (rgba-relative-luminance well) 0.52f0))
         (chrome-ramp (theme-bevel-ramp theme chrome))
         (active-ramp (theme-bevel-ramp theme (theme-active-base theme)))
         (chrome-light-p (< (rgba-relative-luminance (bevel-ramp-fg chrome-ramp)) 0.5f0))
         (ink (litho-ink-strong theme))
         (cobalt (litho-cobalt theme))
         (jade (litho-jade theme))
         (amber (litho-amber theme))
         (lilac (litho-lilac theme))
         (err (litho-err theme))
         (sig (theme-signal-accent theme)))
    (setf (theme-chrome-ramp theme) chrome-ramp
          (theme-active-ramp theme) active-ramp
          (theme-well-light-p theme) light-p
          (theme-chrome-light-p theme) chrome-light-p
          (theme-well-fg theme) (%ensure-contrast-on (if light-p #x161614FF #xF0ECE0FF) well 5.0f0)
          (theme-well-dim-bg theme) (if light-p
                                        (theme-surface-0 theme)
                                        (adjust-rgba-luma well 0.12f0))
          (theme-gutter-bg theme) (if light-p
                                      (theme-surface-0 theme)
                                      (adjust-rgba-luma well 0.06f0))
          (theme-cur-line-bg theme) (if light-p
                                        (mix-rgba well (theme-surface-0 theme) 0.55f0)
                                        (adjust-rgba-luma well 0.10f0))
          (theme-muted-fg theme) (%ensure-contrast-on (if light-p #x5C5950FF #x8C887BFF) well 3.3f0)
          (theme-syn-def theme)  (%ensure-contrast-on lilac well 3.6f0)
          (theme-syn-kw theme)   (%ensure-contrast-on cobalt well 3.6f0)
          (theme-syn-str theme)  (%ensure-contrast-on jade well 3.6f0)
          (theme-syn-com theme)  (%ensure-contrast-on (if light-p #x68645AFF #x8B8779FF) well 3.1f0)
          (theme-syn-num theme)  (%ensure-contrast-on amber well 3.6f0)
          (theme-search-bg theme)     (if light-p #xF6E3A6FF #x4A3A18FF)
          (theme-search-border theme) amber
          (theme-ok-fg theme)   (%ensure-contrast-on jade well 3.6f0)
          (theme-warn-fg theme) (%ensure-contrast-on amber well 3.6f0)
          (theme-err-fg theme)  (%ensure-contrast-on err well 3.6f0)
          (theme-chrome-muted-fg theme)  (%ensure-contrast-on (theme-inactive-flag-fg theme) chrome 3.4f0)
          (theme-chrome-ok-fg theme)     (%ensure-contrast-on jade chrome 3.6f0)
          (theme-chrome-warn-fg theme)   (%ensure-contrast-on amber chrome 3.6f0)
          (theme-chrome-err-fg theme)    (%ensure-contrast-on err chrome 3.6f0)
          (theme-chrome-accent-fg theme) (%ensure-contrast-on cobalt chrome 3.6f0)
          (theme-disabled-fg theme)      (%ensure-contrast-on (litho-disabled-fg-seed theme) chrome 3.0f0)
          (theme-ok-bg theme)   (if light-p #xD6F0E0FF #x163122FF)
          (theme-warn-bg theme) (if light-p #xF8E8C2FF #x352B14FF)
          (theme-err-bg theme)  (if light-p #xF7D4DAFF #x461A22FF)
          (slot-value theme 'hairline) ink
          (litho-signal-accent-fg theme) (%ensure-contrast-on
                                          (if (> (rgba-relative-luminance sig) 0.48f0) #x131411FF #xF5F2E8FF)
                                          sig 3.6f0)
          (litho-badge-accent-fg theme) (%ensure-contrast-on sig well 3.6f0)
          (litho-shadow-inactive-rgba theme) (logior (logand (theme-shadow-rgba theme) #xFFFFFF00) 96)
          (litho-spine-stripe-rgba theme) (mix-rgba chrome ink (if chrome-light-p 0.16f0 0.28f0))
          (litho-spine-stripe-inactive-rgba theme) (mix-rgba chrome (theme-rule-muted theme) 0.45f0))
    (let* ((add-tint (if light-p jade (adjust-rgba-luma jade -0.62f0)))
           (del-tint (if light-p err (adjust-rgba-luma err -0.60f0)))
           (hunk-tint (if light-p cobalt (adjust-rgba-luma cobalt -0.60f0)))
           (add-bg (mix-rgba well add-tint (if light-p 0.16f0 0.36f0)))
           (add-wbg (mix-rgba well (if light-p jade (adjust-rgba-luma jade -0.45f0)) (if light-p 0.30f0 0.52f0)))
           (del-bg (mix-rgba well del-tint (if light-p 0.15f0 0.36f0)))
           (del-wbg (mix-rgba well (if light-p err (adjust-rgba-luma err -0.42f0)) (if light-p 0.28f0 0.52f0)))
           (hunk-bg (mix-rgba well hunk-tint (if light-p 0.16f0 0.38f0))))
      (setf (theme-diff-add-bg theme) add-bg
            (theme-diff-add-fg theme) (%ensure-contrast-on jade add-bg 4.5f0)
            (theme-diff-add-word-bg theme) add-wbg
            (theme-diff-del-bg theme) del-bg
            (theme-diff-del-fg theme) (%ensure-contrast-on err del-bg 4.5f0)
            (theme-diff-del-word-bg theme) del-wbg
            (theme-diff-hunk-bg theme) hunk-bg
            (theme-diff-hunk-fg theme) (%ensure-contrast-on cobalt hunk-bg 4.5f0)))
    (%bump-theme-generation)
    theme))

(defmethod (setf theme-hairline) :after (val (theme litho-theme))
  (setf (litho-ink-strong theme) val)
  (%bump-theme-generation))

(defmethod (setf theme-shadow-rgba) :after (val (theme litho-theme))
  (setf (litho-shadow-inactive-rgba theme) (logior (logand val #xFFFFFF00) 96))
  (%bump-theme-generation))

(defmethod (setf theme-signal-accent) :after (val (theme litho-theme))
  (declare (ignore val))
  (%recompute-theme-derived theme))

(defmethod (setf theme-rule-muted) :after (val (theme litho-theme))
  (declare (ignore val))
  (%recompute-theme-derived theme))

(defmethod %recompute-theme-derived ((theme mono-theme))
  (let* ((ink (theme-mono-ink theme))
         (ground (theme-mono-ground theme))
         (surface (theme-mono-surface theme))
         (muted (%ensure-contrast-on (theme-mono-muted theme) ground 3.6f0))
         (mid-ink (%ensure-contrast-on (mix-rgba ink ground 0.22f0) ground 4.5f0))
         (dim-bg (mix-rgba ground ink 0.12f0))
         (cur-bg (mix-rgba ground ink 0.08f0))
         (search-bg (mix-rgba ground ink 0.20f0))
         (well (theme-well-base theme))
         (chrome (theme-chrome-base theme))
         (light-p (> (rgba-relative-luminance well) 0.42f0))
         (chrome-ramp (theme-bevel-ramp theme chrome))
         (active-ramp (theme-bevel-ramp theme (theme-active-base theme)))
         (chrome-light-p (< (rgba-relative-luminance (bevel-ramp-fg chrome-ramp)) 0.5f0))
         (allow-color (mono-allow-content-color-p)))
    (setf (theme-chrome-ramp theme) chrome-ramp
          (theme-active-ramp theme) active-ramp
          (theme-well-light-p theme) light-p
          (theme-chrome-light-p theme) chrome-light-p
          (theme-well-fg theme) ink
          (theme-well-dim-bg theme) surface
          (theme-gutter-bg theme) surface
          (theme-cur-line-bg theme) cur-bg
          (theme-muted-fg theme) muted
          ;; Content syntax tokens: strict monochrome by default, optional subtle hues via setting
          (theme-syn-def theme)  (if allow-color (%ensure-contrast-on #x5A2A48FF well 4.2f0) ink)
          (theme-syn-kw theme)   (if allow-color (%ensure-contrast-on #x164B6BFF well 4.2f0) ink)
          (theme-syn-str theme)  (if allow-color (%ensure-contrast-on #x1D5935FF well 4.2f0) mid-ink)
          (theme-syn-com theme)  muted
          (theme-syn-num theme)  (if allow-color (%ensure-contrast-on #x784414FF well 4.2f0) mid-ink)
          (theme-search-bg theme)     search-bg
          (theme-search-border theme) ink
          (theme-ok-fg theme)   (if allow-color (%ensure-contrast-on #x1A5930FF well 4.2f0) ink)
          (theme-warn-fg theme) (if allow-color (%ensure-contrast-on #x7A4808FF well 4.2f0) ink)
          (theme-err-fg theme)  (if allow-color (%ensure-contrast-on #x8A1E2AFF well 4.2f0) ink)
          ;; Chrome tokens: ALWAYS strictly monochrome (Casio LCD / E-Ink)
          (theme-chrome-muted-fg theme)  muted
          (theme-chrome-ok-fg theme)     ink
          (theme-chrome-warn-fg theme)   ink
          (theme-chrome-err-fg theme)    ink
          (theme-chrome-accent-fg theme) ink
          (theme-ok-bg theme)   surface
          (theme-warn-bg theme) dim-bg
          (theme-err-bg theme)  ink
          (slot-value theme 'hairline) ink
          (theme-diff-add-bg theme) cur-bg
          (theme-diff-add-fg theme) ink
          (theme-diff-add-word-bg theme) search-bg
          (theme-diff-del-bg theme) dim-bg
          (theme-diff-del-fg theme) ink
          (theme-diff-del-word-bg theme) search-bg
          (theme-diff-hunk-bg theme) surface
          (theme-diff-hunk-fg theme) ink)
    ;; Precompute 16-entry monochrome & muted-color ANSI palettes (0 B GC in terminal paint)
    (let ((ink-hi ink)
          (ink-md mid-ink)
          (ink-mu muted))
      (setf (%mono-ansi-palette theme)
            (vector ink-hi ink-hi ink-md ink-md
                    ink-hi ink-md ink-md ink-mu
                    ink-mu ink-hi ink-hi ink-hi
                    ink-hi ink-hi ink-hi ink-hi)
            (%mono-color-palette theme)
            (vector ink
                    (%ensure-contrast-on #x8A202CFF well 4.2f0)
                    (%ensure-contrast-on #x1D5C32FF well 4.2f0)
                    (%ensure-contrast-on #x7A4C0AFF well 4.2f0)
                    (%ensure-contrast-on #x1C4678FF well 4.2f0)
                    (%ensure-contrast-on #x5B2E6EFF well 4.2f0)
                    (%ensure-contrast-on #x145668FF well 4.2f0)
                    muted
                    muted
                    (%ensure-contrast-on #x9E1E2EFF well 4.5f0)
                    (%ensure-contrast-on #x166830FF well 4.5f0)
                    (%ensure-contrast-on #x8A5200FF well 4.5f0)
                    (%ensure-contrast-on #x164E94FF well 4.5f0)
                    (%ensure-contrast-on #x6A2E84FF well 4.5f0)
                    (%ensure-contrast-on #x0E5E76FF well 4.5f0)
                    ink)))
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
          (format nil "#<~A ~S (~S)>"
                  (class-name (class-of theme)) (theme-name theme) (theme-backdrop-pattern theme))))

(defmethod describe-pointer-actions ((theme motif-theme))
  (values (format nil "#<~A ~S>" (class-name (class-of theme)) (theme-name theme))
          "Activate / Inspect Theme"
          "Splice Theme into Listener"
          "Edit Theme Source"))

;;; ---------------------------------------------------------------------------
;;; 4. Unified 5px Motif Window Frame Decorator (Native Panes + Wayland SSD!)
;;; ---------------------------------------------------------------------------

(defvar *minimal-session-p* nil
  "When T, the active Generix session runs in minimal WM mode (flat chrome, zero hover full-repaints, zero shaders).")

(defvar *show-window-titlebars* t
  "When NIL, hide window management/decorator titlebars globally across all windows.")

(defvar *force-draw-window-titlebar* nil
  "Dynamically bound to T while painting or measuring a shaded window so its titlebar strip stays visible.")

(defun show-window-titlebars-p ()
  "Return non-NIL when window titlebars should be drawn (0 B GC).
Automatically suppressed during --minimal sessions unless forced for a shaded window."
  (or *force-draw-window-titlebar*
      (and *show-window-titlebars* (not *minimal-session-p*))))

(defun set-show-window-titlebars (on-p)
  "Toggle global window titlebar visibility and bump theme generation when changed."
  (let ((next (not (null on-p))))
    (unless (eq *show-window-titlebars* next)
      (setf *show-window-titlebars* next)
      (%bump-theme-generation))
    *show-window-titlebars*))

(defgeneric frame-content-geometry (theme width height)
  (:documentation "Return the content origin and extent shared by frame painting and input."))
(defmethod frame-content-geometry ((theme motif-theme) width height)
  (let ((inset (1+ (theme-frame-border-w theme))))
    (if (show-window-titlebars-p)
        (let ((title (1+ (theme-titlebar-h theme))))
          (values inset (+ inset title) (max 20 (- width (* 2 inset)))
                  (max 16 (- (max 20 (- height (* 2 inset))) title))))
        (values inset inset (max 20 (- width (* 2 inset)))
                (max 16 (- height (* 2 inset)))))))

(defparameter *hovered-window-bevel-ramp* (compute-bevel-ramp #xC8943EFF)
  "Cached amber bevel ramp used for hovered/probe-highlighted window frames.")

(defun opaque-window-frame-p (theme)
  "Only the built-in painters guarantee coverage of the entire native window clip."
  (member (class-name (class-of theme)) '(motif-theme genera-beos-theme amiga-wb3-theme litho-theme mono-theme)))

(defmethod frame-content-geometry ((theme mono-theme) width height)
  "Crisp 1px monochrome window frame geometry: zero bevel padding, optional 22px titlebar."
  (let ((inset (max 1 (theme-frame-border-w theme))))
    (if (show-window-titlebars-p)
        (let ((title (1+ (theme-titlebar-h theme))))
          (values inset (+ inset title)
                  (max 20 (- width (* 2 inset)))
                  (max 16 (- (max 20 (- height (* 2 inset))) title))))
        (values inset inset
                (max 20 (- width (* 2 inset)))
                (max 16 (- height (* 2 inset)))))))

(defmethod draw-window-frame ((theme mono-theme) canvas w h title
                              &key focused-p hovered-p badge floating-p)
  "Render a crisp 1px monochrome frame (Casio LCD / E-Ink paper) with zero bevels or shadows.
When titlebars are enabled, paints an inverted ink bar for focused windows and a ruled
surface bar for inactive windows; when suppressed (--minimal), paints only the 1px border."
  (let* ((bw (max 1 (theme-frame-border-w theme)))
         (th (theme-titlebar-h theme))
         (ink (theme-mono-ink theme))
         (ground (theme-mono-ground theme))
         (surface (theme-mono-surface theme))
         (muted (theme-mono-muted theme))
         (border-col (if (or focused-p hovered-p) ink muted))
         (ix bw)
         (iy bw)
         (iw (max 20 (- w (* 2 bw)))))
    (when (and (plusp w) (plusp h))
      (canvas-fill-rect canvas 0 0 w h surface)
      (canvas-stroke-rect canvas 0 0 w h bw border-col))
    (unless (show-window-titlebars-p)
      (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))
    (let* ((btn-w 22)
           (menu-x ix)
           (close-x (- (+ ix iw) btn-w))
           (float-x (- close-x btn-w))
           (title-x (+ menu-x btn-w))
           (title-w (max 20 (- float-x title-x)))
           (bar-bg (if focused-p ink surface))
           (bar-fg (if focused-p ground ink)))
      (canvas-fill-rect canvas ix iy iw th bar-bg)
      (canvas-fill-rect canvas ix (+ iy th) iw 1 ink)
      ;; Left menu indicator (3 crisp horizontal lines)
      (canvas-fill-rect canvas (+ menu-x 5) (+ iy 6) 11 1 bar-fg)
      (canvas-fill-rect canvas (+ menu-x 5) (+ iy 10) 11 1 bar-fg)
      (canvas-fill-rect canvas (+ menu-x 5) (+ iy 14) 11 1 bar-fg)
      (canvas-fill-rect canvas (+ menu-x btn-w -1) iy 1 th (if focused-p ground ink))
      ;; Centered/left title text
      (let ((label (if (and (stringp badge) (plusp (length badge)))
                       (format nil "~A  [~A]" title badge)
                       (or title ""))))
        (with-canvas-clip (canvas (+ title-x 6) iy (max 0 (- title-w 12)) th)
          (canvas-draw-text canvas label (+ title-x 6) (+ iy 4) bar-fg
                            :font (if focused-p :ui-bold :ui))))
      ;; Float / Tile toggle glyph
      (canvas-fill-rect canvas float-x iy 1 th (if focused-p ground ink))
      (if floating-p
          (canvas-fill-rect canvas (+ float-x 7) (+ iy 7) 8 8 bar-fg)
          (canvas-stroke-rect canvas (+ float-x 7) (+ iy 7) 8 8 1 bar-fg))
      ;; Close gadget (`x`)
      (canvas-fill-rect canvas close-x iy 1 th (if focused-p ground ink))
      (canvas-draw-text canvas "x" (+ close-x 7) (+ iy 3) bar-fg :font :mono-bold)
      (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
        (values cx cy cw ch
                (list menu-x iy btn-w th)
                (list title-x iy title-w th)
                (list float-x iy btn-w th)
                (list close-x iy btn-w th))))))

(defmethod draw-window-frame ((theme motif-theme) canvas w h title
                              &key focused-p hovered-p badge floating-p)
  "Render the full 5px chiseled Motif outer frame with 4 corner resize grip notches
and 24px Motif titlebar (menu bar, bold title + optional badge, float gadget, close x).
Returns (VALUES CONTENT-X CONTENT-Y CONTENT-W CONTENT-H MENU-RECT TITLE-RECT FLOAT-RECT CLOSE-RECT)."
  (let* ((fw (theme-frame-border-w theme))  ;; 5px outer Motif frame
         (th (theme-titlebar-h theme))      ;; 24px titlebar
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (fr (cond (hovered-p *hovered-window-bevel-ramp*)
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
    ;; The chrome plate below covers the interior. Paint only the outline
    ;; and frame here instead of overwriting the whole backing store twice.
    (when (and (plusp w) (plusp h))
      (canvas-stroke-rect canvas 0 0 w h 1 dark-line))
    (when (and (> w 2) (> h 2))
      (canvas-stroke-rect canvas 1 1 (- w 2) (- h 2) (min fw (- w 2) (- h 2)) f-base)
      (canvas-fill-bevel-rect canvas 1 1 (- w 2) (- h 2) nil f-hi f-lo :bevel 2))
    ;; 1b) Jewel Hybrid crisp 2px luminous top bevel accent on focused windows
    (when (and focused-p (eq (theme-chrome-finish) :jewel-hybrid) (> w 4))
      (canvas-fill-rect canvas 1 1 (- w 2) 2 f-hi))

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

    (unless (show-window-titlebars-p)
      (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))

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
;;; Native PANE-HEADER supplies :BADGE even for an unbadged app; the foreign
;;; SSD renderer supplies only its floating state. Its compositor hit targets
;;; are fixed at left/menu, right/float, far-right/close. Preserve these until
;;; the foreign input path can consume the decorator's returned gadget rects.
(defun frame-gadget (canvas rect icon fill hi lo ink)
  (destructuring-bind (x y w h) rect
    (with-canvas-clip (canvas x y w h)
      (canvas-fill-bevel-rect canvas x y w h fill hi lo :bevel 1)
      (let ((cx (+ x (floor w 2))) (cy (+ y (floor h 2))))
        (ecase icon
          (:inspect
           (canvas-stroke-rect canvas (- cx 5) (- cy 5) 10 10 1 ink)
           (canvas-fill-rect canvas (- cx 2) (1- cy) 5 1 ink)
           (canvas-fill-rect canvas (- cx 2) (+ cy 2) 3 1 ink))
          (:close
           (canvas-stroke-rect canvas (- cx 5) (- cy 5) 10 10 1 ink)
           (canvas-fill-bevel-rect canvas (- cx 4) (- cy 4) 8 8 fill hi lo :bevel 1))
          (:zoom
           (canvas-stroke-rect canvas (- cx 6) (- cy 5) 12 10 1 ink)
           (canvas-stroke-rect canvas (- cx 5) (- cy 4) 6 5 1 ink))
          (:depth
           (canvas-stroke-rect canvas (- cx 6) (- cy 5) 9 7 1 ink)
           (canvas-fill-rect canvas (- cx 2) (- cy 2) 9 7 fill)
           (canvas-stroke-rect canvas (- cx 2) (- cy 2) 9 7 1 ink)))))))

(defun frame-caption (canvas rect text ink &key (font :ui-bold))
  (destructuring-bind (x y w h) rect
    (with-canvas-clip (canvas (+ x 3) y (max 0 (- w 6)) h)
      (canvas-draw-text canvas text (+ x 5) (+ y (max 0 (floor (- h 16) 2))) ink :font font))))

(defun tab-button (canvas target icon fill hi lo ink)
  ;; Keep a full-height mouse target but inset the little square Be-style control.
  (destructuring-bind (x y w h) target
    (let* ((side (min w h 16))
           (square (list (+ x (floor (- w side) 2)) (+ y (floor (- h side) 2)) side side)))
      (frame-gadget canvas square icon fill hi lo ink))))

(defmethod draw-window-frame ((theme genera-beos-theme) canvas w h title
                              &key focused-p hovered-p (badge nil badge-p) (floating-p nil floating-state-p))
  (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
    (unless (show-window-titlebars-p)
      (let* ((chrome (theme-chrome-ramp theme))
             (body (bevel-ramp-base chrome))
             (edge (bevel-ramp-lo chrome))
             (accent (if (or focused-p hovered-p) #x68c5bdff #x526369ff)))
        (canvas-fill-bevel-rect canvas 0 0 w h body (bevel-ramp-hi chrome) edge :bevel 1)
        (when (or focused-p hovered-p)
          (canvas-fill-rect canvas 1 1 (max 1 (- w 2)) 2 accent))
        (canvas-fill-rect canvas cx cy cw ch body)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))
    (let* ((external (and floating-state-p (not badge-p)))
           (chrome (theme-chrome-ramp theme)) (tab (theme-active-ramp theme))
           (body (bevel-ramp-base chrome)) (edge (bevel-ramp-lo chrome))
           (face (if focused-p (bevel-ramp-base tab) #x596875ff))
           (light (if focused-p (bevel-ramp-hi tab) #x89969fff))
           (shadow (if focused-p (bevel-ramp-lo tab) #x323d47ff))
           (ink (if focused-p (bevel-ramp-fg tab) #xf0f2eeff))
           (accent (if (or focused-p hovered-p) #x68c5bdff #x526369ff))
           (y cx) (th (- cy y 1)) (gw (min 24 (floor cw 4)))
           (tab-w (min (- cw gw (if external gw 0))
                       (max (+ (* 2 gw) 8)
                            (min (floor (* 2 cw) 3)
                                 (+ (measure-text (or title "") :font :ui-bold) (* 2 gw) 14)))))
           (last-x (- (+ cx cw) gw))
           (menu (list (if external cx last-x) y gw th))
           (close (list (if external last-x cx) y gw th))
           (zoom (list (if external (- last-x gw) (- (+ cx tab-w) gw)) y gw th))
           (caption (list (+ cx gw) y (- tab-w (* gw (if external 1 2))) th)))
      (canvas-fill-bevel-rect canvas 0 0 w h body (bevel-ramp-hi chrome) edge :bevel 1)
      ;; Recessed rail behind the short, stepped tab. Keep it visibly draggable.
      (canvas-fill-rect canvas cx y cw th #x252d32ff)
      (canvas-fill-rect canvas cx (+ cy -2) cw 1 edge)
      ;; Stepped shoulders and a gold lip distinguish the tab from the flat rail.
      (canvas-fill-rect canvas cx (+ y 2) tab-w (- th 2) shadow)
      (canvas-fill-rect canvas (+ cx 1) (1+ y) (- tab-w 2) (- th 2) face)
      (canvas-fill-rect canvas (+ cx 3) y (- tab-w 6) 1 light)
      (canvas-fill-rect canvas cx (+ y 3) 1 (- th 4) light)
      (frame-caption canvas caption (or title "") ink)
      (tab-button canvas close :close (if external body face)
                    (if external (bevel-ramp-hi chrome) light) edge
                    (if external (bevel-ramp-fg chrome) ink))
      (tab-button canvas zoom :zoom (if external body face)
                    (if external (bevel-ramp-hi chrome) light) edge
                    (if external (bevel-ramp-fg chrome) ink))
      (tab-button canvas menu :inspect (if external face body)
                    (if external light (bevel-ramp-hi chrome)) edge (if external ink accent))
      (let ((tag (or badge (when floating-p "FLOAT"))))
        (when tag
          (let ((start (+ cx tab-w 8)) (end (if external (first zoom) (first menu))))
            (frame-caption canvas (list start y (max 0 (- end start)) th) tag accent :font :mono-small))))
      (canvas-fill-rect canvas cx (1- cy) tab-w 1 accent)
      (values cx cy cw ch menu caption zoom close))))

(defmethod draw-window-frame ((theme amiga-wb3-theme) canvas w h title
                              &key focused-p hovered-p (badge nil badge-p) (floating-p nil floating-state-p))
  (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
    (unless (show-window-titlebars-p)
      (let* ((chrome (theme-chrome-ramp theme))
             (active (theme-active-ramp theme))
             (steel (bevel-ramp-base chrome))
             (white (bevel-ramp-hi chrome))
             (black (bevel-ramp-lo chrome))
             (bar (if focused-p (bevel-ramp-base active) steel)))
        (canvas-fill-bevel-rect canvas 0 0 w h steel white black :bevel 1)
        (when focused-p
          (canvas-fill-rect canvas 1 1 (max 1 (- w 2)) 2 bar))
        (canvas-stroke-rect canvas (1- cx) (1- cy) (+ cw 2) (+ ch 2) 1 black)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))
    (let* ((external (and floating-state-p (not badge-p)))
           (chrome (theme-chrome-ramp theme)) (active (theme-active-ramp theme))
           (steel (bevel-ramp-base chrome)) (white (bevel-ramp-hi chrome)) (black (bevel-ramp-lo chrome))
           (bar (if focused-p (bevel-ramp-base active) steel))
           (ink (if focused-p (bevel-ramp-fg active) (bevel-ramp-fg chrome)))
           (y cx) (th (- cy y 1)) (gw (min 24 (floor cw 4)))
           (last-x (- (+ cx cw) gw)) (middle-x (- last-x gw))
           (depth (list (if external cx last-x) y gw th))
           (zoom (list middle-x y gw th)) (close (list (if external last-x cx) y gw th))
           (caption (list (+ cx gw) y (- cw (* 3 gw)) th))
           (tag (or badge (when floating-p "FLOAT"))))
      (canvas-fill-bevel-rect canvas 0 0 w h steel white black :bevel 1)
      (canvas-stroke-rect canvas (1- cx) (1- y) (+ cw 2) (+ th 2) 1 black)
      (canvas-fill-rect canvas cx y cw th bar)
      ;; Draw the title on a solid cartouche, leaving ruled drag space beyond it.
      (let* ((label (or title "")) (left (first caption)) (room (third caption))
             (label-w (min room (+ 12 (measure-text label :font :ui-bold))))
             (tag-w (if tag (+ 12 (measure-text tag :font :mono-small)) 0))
             (show-tag (and tag (> (- room label-w) (+ tag-w 24))))
             (end (- middle-x (if show-tag tag-w 0)))
             (start (+ left label-w 2)))
        (loop for sy from (+ y 4) below (- (+ y th) 3) by 4 do
          (canvas-fill-rect canvas start sy (max 0 (- end start 3)) 1
                            (if focused-p #x93b5daff (bevel-ramp-sel chrome))))
        (frame-caption canvas (list left y label-w th) label ink)
        (when show-tag (frame-caption canvas (list end y tag-w th) tag ink :font :mono-small)))
      (frame-gadget canvas depth (if external :inspect :depth) bar white black ink)
      (frame-gadget canvas zoom :zoom bar white black ink)
      (frame-gadget canvas close :close bar white black ink)
      ;; Black recessed content border and the bottom-right sizing ridges.
      (canvas-stroke-rect canvas (1- cx) (1- cy) (+ cw 2) (+ ch 2) 1 black)
      (loop for dx from 3 to 9 by 3 do
        (canvas-fill-rect canvas (- w dx 1) (- h 4) 1 2 (if hovered-p white black)))
      (values cx cy cw ch depth caption zoom close))))

(defmethod frame-content-geometry ((theme mono-theme) width height)
  (let ((fw (theme-frame-border-w theme)))
    (if (show-window-titlebars-p)
        (let ((header-span (+ (theme-titlebar-h theme) 1)))
          (values fw (+ fw header-span)
                  (max 20 (- width (* 2 fw)))
                  (max 16 (- (max 20 (- height (* 2 fw))) header-span))))
        (values fw fw
                (max 20 (- width (* 2 fw)))
                (max 16 (- height (* 2 fw)))))))

(defmethod draw-window-frame ((theme mono-theme) canvas w h title
                              &key focused-p hovered-p badge floating-p)
  "Render crisp 1px Casio LCD / E-Ink monochrome window chrome with inverted solid focus header."
  (let* ((fw (theme-frame-border-w theme))
         (th (theme-titlebar-h theme))
         (ink (theme-mono-ink theme))
         (ground (theme-mono-ground theme))
         (surface (theme-mono-surface theme))
         (muted (theme-mono-muted theme))
         (rule (if (or focused-p hovered-p) ink (theme-rule-muted theme)))
         (ix fw)
         (iy fw)
         (iw (max 20 (- w (* 2 fw))))
         (ih (max 20 (- h (* 2 fw))))
         (btn-w (min 22 (max 14 (truncate iw 5))))
         (menu-x ix)
         (close-x (- (+ ix iw) btn-w))
         (float-x (- close-x btn-w))
         (title-x (+ menu-x btn-w))
         (title-w (max 20 (- float-x title-x))))
    (canvas-fill-rect canvas ix iy iw ih ground)
    (canvas-stroke-rect canvas 0 0 w h fw rule)

    (unless (show-window-titlebars-p)
      (when (or focused-p hovered-p)
        (canvas-fill-rect canvas 0 0 w (max 2 fw) ink))
      (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))

    ;; Solid inverted header bar when focused/hovered; flat surface + muted ink when unfocused
    (let* ((hdr-bg (if (or focused-p hovered-p) ink surface))
           (hdr-fg (if (or focused-p hovered-p) ground muted))
           (sep-col (if (or focused-p hovered-p) ground (theme-rule-muted theme)))
           (tag (or badge (when floating-p "FLT")))
           (shown (truncate-text (or title "") (max 6 (truncate (max 16 (- title-w 16)) 8))))
           (text-y (+ iy (max 1 (truncate (- th 14) 2)))))
      (canvas-fill-rect canvas ix iy iw th hdr-bg)
      ;; Left menu gadget
      (generix.canvas:canvas-draw-window-glyph
       canvas :menu (+ menu-x (truncate btn-w 2)) (+ iy (truncate th 2)) 9 hdr-fg)
      (canvas-fill-rect canvas (+ menu-x btn-w -1) iy 1 th sep-col)
      ;; Title + optional badge
      (canvas-draw-text canvas shown (+ title-x 6) text-y hdr-fg :font :mono-bold)
      (when (and tag (> title-w 120))
        (let* ((tw (measure-text tag :font :mono-small))
               (bx (- float-x tw 10)))
          (when (> bx (+ title-x 40))
            (canvas-stroke-rect canvas bx (+ iy 3) (+ tw 6) (max 12 (- th 6)) 1 hdr-fg)
            (canvas-draw-text canvas tag (+ bx 3) (+ iy (max 1 (truncate (- th 12) 2)))
                              hdr-fg :font :mono-small))))
      ;; Float/tile + close gadgets
      (canvas-fill-rect canvas float-x iy 1 th sep-col)
      (generix.canvas:canvas-draw-window-glyph
       canvas (if floating-p :float :tile)
       (+ float-x (truncate btn-w 2)) (+ iy (truncate th 2)) 9 hdr-fg :bg-rgba hdr-bg)
      (canvas-fill-rect canvas close-x iy 1 th sep-col)
      (generix.canvas:canvas-draw-window-glyph
       canvas :close (+ close-x (truncate btn-w 2)) (+ iy (truncate th 2)) 9 hdr-fg)
      ;; Crisp 1px bottom rule
      (canvas-fill-rect canvas ix (+ iy th) iw 1 rule))

    (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
      (values cx cy cw ch
              (list menu-x iy btn-w th)
              (list title-x iy title-w th)
              (list float-x iy btn-w th)
              (list close-x iy btn-w th)))))

(defmethod frame-content-geometry ((theme litho-theme) width height)
  (let ((fw (theme-frame-border-w theme)))
    (if (show-window-titlebars-p)
        (let ((header-span (+ (theme-titlebar-h theme) 2)))
          (values fw (+ fw header-span)
                  (max 20 (- width (* 2 fw)))
                  (max 16 (- (max 20 (- height (* 2 fw))) header-span))))
        (values fw fw
                (max 20 (- width (* 2 fw)))
                (max 16 (- height (* 2 fw)))))))

(defmethod draw-window-frame ((theme litho-theme) canvas w h title
                              &key focused-p hovered-p badge floating-p)
  "Render Chroma Lithograph window chrome: crisp 2px ink outer frame, 28px header bar,
left 26px menu gadget, solid-ink Title Flag, stippled architectural spine + framed badge pill,
right 26px float/tile gadget, and far-right 26px close gadget.
Returns (VALUES CONTENT-X CONTENT-Y CONTENT-W CONTENT-H MENU-RECT TITLE-RECT FLOAT-RECT CLOSE-RECT)."
  (let* ((fw (theme-frame-border-w theme))
         (th (theme-titlebar-h theme))
         (chrome (theme-chrome-base theme))
         (ink (theme-hairline theme))
         (muted-rule (theme-rule-muted theme))
         (active-p (or focused-p hovered-p))
         (rule-col (if active-p ink muted-rule))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (gadget-ink (if active-p (bevel-ramp-fg cr) (theme-inactive-flag-fg theme)))
         (ix fw)
         (iy fw)
         (iw (max 20 (- w (* 2 fw))))
         (ih (max 20 (- h (* 2 fw))))
         (btn-w (min 26 (max 16 (truncate iw 4))))
         (menu-x ix)
         (close-x (- (+ ix iw) btn-w))
         (float-x (- close-x btn-w))
         (title-x (+ menu-x btn-w))
         (title-w (max 20 (- float-x title-x))))
    ;; 1) Flat chrome interior + crisp 2px outer ink border (zero Motif bevels or corner grooves)
    (canvas-fill-rect canvas ix iy iw ih chrome)
    (canvas-stroke-rect canvas 0 0 w h fw (if hovered-p (theme-signal-accent theme) rule-col))

    (unless (show-window-titlebars-p)
      (when (or focused-p hovered-p)
        (canvas-fill-rect canvas 0 0 w fw (theme-signal-accent theme)))
      (multiple-value-bind (cx cy cw ch) (frame-content-geometry theme w h)
        (return-from draw-window-frame
          (values cx cy cw ch '(0 0 0 0) '(0 0 0 0) '(0 0 0 0) '(0 0 0 0)))))

    ;; 2) Left 26px menu gadget (HiDPI-native physical-pixel vector bars) + 1px ink divider
    (generix.canvas:canvas-draw-window-glyph
     canvas :menu (+ menu-x (truncate btn-w 2)) (+ iy (truncate th 2)) 10 gadget-ink)
    (canvas-fill-rect canvas (+ menu-x btn-w -1) iy 1 th rule-col)

    ;; 3) Solid-ink Active Title Flag + 2px ink rule + Stippled Header Spine + framed badge pill
    (let* ((badge-str (or badge (when floating-p "FLOAT")))
           (badge-w (if badge-str (+ (measure-text badge-str :font :mono-small) 12) 0))
           (show-badge-p (and badge-str (> title-w (+ badge-w 64))))
           (avail-w (max 24 (- title-w (if show-badge-p (+ badge-w 14) 2))))
           (max-ch (max 6 (truncate (max 16 (- avail-w 22)) 7)))
           (shown (truncate-text (or title "") max-ch))
           (text-w (measure-text shown :font :ui-bold))
           (flag-w (max 24 (min avail-w (+ 22 text-w))))
           (flag-bg (cond (hovered-p (theme-signal-accent theme))
                          (focused-p (theme-active-base theme))
                          (t (theme-inactive-flag-bg theme))))
           (flag-fg (cond (hovered-p (litho-signal-accent-fg theme))
                          (focused-p (bevel-ramp-fg ar))
                          (t (theme-inactive-flag-fg theme))))
           (text-y (+ iy (max 2 (truncate (- th 16) 2))))
           (sep-x (+ title-x flag-w))
           (spine-x (+ sep-x 2))
           (spine-w (- float-x spine-x)))
      ;; Title Flag block
      (canvas-fill-rect canvas title-x iy flag-w th flag-bg)
      (if (> (+ 16 text-w) flag-w)
          (with-canvas-clip (canvas (+ title-x 6) iy (max 4 (- flag-w 12)) th)
            (canvas-draw-text canvas shown (+ title-x 11) text-y flag-fg :font :ui-bold))
          (canvas-draw-text canvas shown (+ title-x 11) text-y flag-fg :font :ui-bold))
      ;; Crisp 2px ink rule closing the Title Flag
      (when (<= (+ sep-x 2) float-x)
        (canvas-fill-rect canvas sep-x iy 2 th rule-col))
      ;; Stippled Header Spine filling remaining width up to right gadgets
      (when (> spine-w 4)
        (canvas-fill-stipple-rect canvas (+ spine-x 2) iy (- spine-w 4) th
                                  chrome
                                  (if active-p
                                      (litho-spine-stripe-rgba theme)
                                      (litho-spine-stripe-inactive-rgba theme))
                                  :step 6 :stripe-w 2))
      ;; Optional crisp framed rectangular badge pill on right side of spine
      (when (and show-badge-p (>= spine-w (+ badge-w 8)))
        (let* ((bx (- float-x badge-w 6))
               (by (+ iy 4))
               (bh (max 12 (- th 8)))
               (badge-fg (if (or active-p floating-p)
                             (litho-badge-accent-fg theme)
                             (theme-well-fg theme))))
          (canvas-fill-rect canvas bx by badge-w bh (theme-well-base theme))
          (canvas-stroke-rect canvas bx by badge-w bh 1 rule-col)
          (canvas-draw-text canvas badge-str (+ bx 6) (+ by (max 1 (truncate (- bh 13) 2)))
                            badge-fg :font :mono-small))))

    ;; 4) Right 26px float/tile gadget (HiDPI-native physical-pixel vector icon)
    (canvas-fill-rect canvas float-x iy 1 th rule-col)
    (generix.canvas:canvas-draw-window-glyph
     canvas (if floating-p :float :tile)
     (+ float-x (truncate btn-w 2)) (+ iy (truncate th 2)) 10 gadget-ink
     :bg-rgba chrome)

    ;; 5) Far-right 26px close gadget (HiDPI-native SDF anti-aliased vector cross)
    (canvas-fill-rect canvas close-x iy 1 th rule-col)
    (generix.canvas:canvas-draw-window-glyph
     canvas :close
     (+ close-x (truncate btn-w 2)) (+ iy (truncate th 2)) 10 gadget-ink)

    ;; 6) Bottom header ink rule (2px ink when focused/hovered; 1px muted rule when inactive)
    (canvas-fill-rect canvas ix (+ iy th) iw (if active-p 2 1) rule-col)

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

(defgeneric theme-backdrop-tile (theme)
  (:documentation "Build the repeating BGRA cell when the backdrop cache is invalidated."))

(defmethod theme-backdrop-tile ((theme motif-theme))
  (%build-pattern-tile (theme-backdrop-pattern theme) (theme-backdrop-base theme)
                       (theme-backdrop-contrast theme)))

(defmethod theme-backdrop-tile ((theme genera-beos-theme))
  (if (eq (theme-backdrop-pattern theme) :stipple)
      ;; Sparse, staggered pairs of mineral flecks in otherwise flat slate.
      (let* ((base (theme-backdrop-base theme))
             (grain (%pack-premul-bgra32 (adjust-rgba-luma base (theme-backdrop-contrast theme))))
             (tile (make-array 256 :element-type '(unsigned-byte 32)
                                   :initial-element (%pack-premul-bgra32 base))))
        (setf (aref tile 18) grain (aref tile 19) grain (aref tile 155) grain)
        (values tile 16))
      (call-next-method)))

(defmethod theme-backdrop-tile ((theme amiga-wb3-theme))
  (if (eq (theme-backdrop-pattern theme) :linen)
      ;; A two-pen Workbench screen pattern: alternating two-pixel stitches.
      (let* ((base (theme-backdrop-base theme))
             (thread (%pack-premul-bgra32 (adjust-rgba-luma base (theme-backdrop-contrast theme))))
             (tile (make-array 16 :element-type '(unsigned-byte 32)
                                  :initial-element (%pack-premul-bgra32 base))))
        (setf (aref tile 0) thread (aref tile 1) thread
              (aref tile 10) thread (aref tile 11) thread)
        (values tile 4))
      (call-next-method)))

(defmethod theme-backdrop-tile ((theme mono-theme))
  (let* ((pat (theme-backdrop-pattern theme))
         (base (theme-backdrop-base theme))
         (p-base (%pack-premul-bgra32 base))
         (c (max 0.02f0 (min 0.25f0 (float (theme-backdrop-contrast theme) 1.0f0))))
         (p-dot (%pack-premul-bgra32 (adjust-rgba-luma base (- c)))))
    (case pat
      (:grid
       ;; Subtle 8x8 Casio reflective LCD sub-grid
       (let ((tile (make-array 64 :element-type '(unsigned-byte 32) :initial-element p-base)))
         (dotimes (i 8)
           (setf (aref tile i) p-dot
                 (aref tile (* i 8)) p-dot))
         (values tile 8)))
      (:stipple
       ;; Crisp 4x4 1-bit E-Ink paper dot grain
       (let ((tile (make-array 16 :element-type '(unsigned-byte 32) :initial-element p-base)))
         (setf (aref tile 0) p-dot
               (aref tile 10) p-dot)
         (values tile 4)))
      (otherwise (call-next-method)))))

(defmethod theme-backdrop-tile ((theme litho-theme))
  (if (eq (theme-backdrop-pattern theme) :stipple)
      ;; Clean 14x14 archival print dot-stipple tile (1px subtle dot per 14x14 cell).
      (let* ((base (theme-backdrop-base theme))
             (c (max 0.02f0 (min 0.30f0 (float (theme-backdrop-contrast theme) 1.0f0))))
             (light-p (> (rgba-relative-luminance base) 0.20f0))
             (dot (%pack-premul-bgra32 (adjust-rgba-luma base (if light-p (- c) c))))
             (tile (make-array (* 14 14) :element-type '(unsigned-byte 32)
                                         :initial-element (%pack-premul-bgra32 base))))
        (setf (aref tile (+ 7 (* 7 14))) dot)
        (values tile 14))
      (call-next-method)))

(defun %tile-backdrop-sap (sap w h tile sz)
  (declare (type sb-sys:system-area-pointer sap)
           (type (simple-array (unsigned-byte 32) (*)) tile)
           (type (integer 1 32768) w h)
           (type (integer 1 256) sz)
           (optimize (speed 3) (safety 0)))
  (let ((row-bytes (the fixnum (ash w 2)))
        (ty 0)
        (trow 0)
        (crow 0))
    (declare (type fixnum row-bytes ty trow crow))
    (dotimes (py h)
      (declare (ignorable py))
      (let ((dst crow)
            (px 0))
        (declare (type fixnum dst px))
        (loop while (<= (the fixnum (+ px sz)) w) do
          (let ((ti trow))
            (declare (type fixnum ti))
            (dotimes (k sz)
              (declare (ignorable k))
              (setf (sb-sys:sap-ref-32 sap dst) (aref tile ti))
              (incf dst 4)
              (incf ti)))
          (incf px sz))
        (let ((rem (the fixnum (- w px)))
              (ti trow))
          (declare (type fixnum rem ti))
          (dotimes (k rem)
            (declare (ignorable k))
            (setf (sb-sys:sap-ref-32 sap dst) (aref tile ti))
            (incf dst 4)
            (incf ti))))
      (incf crow row-bytes)
      (incf ty)
      (incf trow sz)
      (when (= ty sz)
        (setf ty 0 trow 0)))))

(defmethod render-backdrop-canvas ((theme motif-theme) canvas)
  "Tile the procedural backdrop pattern into CANVAS once (fast division-free sap-ref-32 loop)."
  (let* ((w (the fixnum (canvas-width canvas)))
         (h (the fixnum (canvas-height canvas)))
         (sap (canvas-sap canvas))
         (pat (theme-backdrop-pattern theme))
         (base (theme-backdrop-base theme)))
    (if (eq pat :solid)
        (canvas-clear canvas base)
        (multiple-value-bind (tile sz)
            (theme-backdrop-tile theme)
          (when (and (typep w '(integer 1 32768))
                     (typep h '(integer 1 32768))
                     (typep sz '(integer 1 256))
                     (typep tile '(simple-array (unsigned-byte 32) (*)))
                     (>= (length tile) (* sz sz)))
            (%tile-backdrop-sap sap w h tile sz)))))
  canvas)

;;; ---------------------------------------------------------------------------
;;; 6. Theme Registry, Bundled Families & Live Settings
;;; ---------------------------------------------------------------------------

(defvar *themes* (make-hash-table :test #'eq)
  "Registry of live desktop themes keyed by keyword name.")

(defvar *active-theme* nil
  "Currently active THEME-PROTOCOL instance.")

(defun %plist-without-keys (plist keys)
  (loop for (k v) on plist by #'cddr
        unless (member k keys :test #'eq)
          collect k and collect v))

(defun define-theme (name &rest initargs
                     &key (class 'motif-theme)
                          active-base chrome-base backdrop-base well-base
                          (backdrop-pattern :weave) (backdrop-contrast 0.08f0)
                          (frame-border-w nil frame-border-w-p)
                          (titlebar-h nil titlebar-h-p)
                          (documentation "")
                     &allow-other-keys)
  (let* ((extra (%plist-without-keys
                 initargs
                 '(:class :name :documentation :active-base :chrome-base
                   :backdrop-base :well-base :backdrop-pattern :backdrop-contrast
                   :frame-border-w :titlebar-h)))
         (base-args (list :name name :documentation documentation
                          :active-base active-base :chrome-base chrome-base
                          :backdrop-base backdrop-base :well-base well-base
                          :backdrop-pattern backdrop-pattern :backdrop-contrast backdrop-contrast))
         (old (gethash name *themes*)))
    ;; A live Inspector or the desktop may hold this very instance.
    (if old
        (progn
          (unless (eq (class-of old) (if (symbolp class) (find-class class) class))
            (change-class old class))
          (let ((args (append base-args
                              (list :frame-border-w (if frame-border-w-p
                                                        frame-border-w
                                                        (cond ((typep old 'mono-theme) 1)
                                                              ((typep old 'litho-theme) 2)
                                                              (t 5)))
                                    :titlebar-h (if titlebar-h-p
                                                    titlebar-h
                                                    (cond ((typep old 'mono-theme) 22)
                                                          ((typep old 'litho-theme) 28)
                                                          (t 24))))
                              extra)))
            (apply #'reinitialize-instance old args))
          old)
        (let ((args (append base-args
                            (when frame-border-w-p (list :frame-border-w frame-border-w))
                            (when titlebar-h-p (list :titlebar-h titlebar-h))
                            extra)))
          (setf (gethash name *themes*) (apply #'make-instance class args))))))

(defmethod reinitialize-instance :after ((theme motif-theme) &key)
  (%recompute-theme-derived theme))

(defun find-theme (name)
  (gethash name *themes*))

(defun list-themes ()
  (let ((out '()))
    (maphash (lambda (k v) (declare (ignore k)) (push v out)) *themes*)
    (sort out #'string< :key (lambda (th) (symbol-name (theme-name th))))))

(defun active-theme ()
  (or *active-theme*
      (setf *active-theme* (find-theme :motif-crimson))))

(declaim (special generix.tier1:*floating-shadow-params-fn*
                  generix.tier1::*tiled-shadow-enabled*
                  generix.tier1::*litho-min-window-gap*))

(defun %sync-tier1-litho-flags (th)
  "Sync Tier-1 tiled shadow and minimum paper-margin flags with TH (0 B GC)."
  (if (litho-theme-p th)
      (setf generix.tier1::*tiled-shadow-enabled* t
            generix.tier1::*litho-min-window-gap* 10)
      (setf generix.tier1::*tiled-shadow-enabled* nil
            generix.tier1::*litho-min-window-gap* 0))
  nil)

(defun set-active-theme (name-or-theme)
  (let ((th (if (typep name-or-theme 'motif-theme)
                name-or-theme
                (find-theme name-or-theme))))
    (unless th
      (error "Unknown theme: ~S" name-or-theme))
    (setf *active-theme* th)
    (%sync-tier1-litho-flags th)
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

(define-theme :genera-beos :class 'genera-beos-theme
  :active-base #xf2bc51ff :chrome-base #x353e44ff
  :backdrop-base #x25343eff :well-base #x171e23ff
  :backdrop-pattern :stipple :backdrop-contrast 0.047f0
  :documentation "Charcoal workstation with amber document tabs and a teal presentation rule.")

(define-theme :amiga-wb3 :class 'amiga-wb3-theme
  :active-base #x27599fff :chrome-base #xabaeb1ff
  :backdrop-base #x506981ff :well-base #x232c39ff
  :backdrop-pattern :linen :backdrop-contrast 0.045f0
  :documentation "Workbench steel and cobalt with ruled title bars and black-and-white gadget pens.")

(define-theme :litho-stone :class 'litho-theme
  :backdrop-base #xA59F91FF :backdrop-pattern :stipple :backdrop-contrast 0.16f0
  :chrome-base #xEFEADDFF :well-base #xFDFBF5FF :active-base #x161614FF
  :signal-accent #xD44D28FF :hairline #x161614FF :rule-muted #xBFB8A6FF :shadow-rgba #x161614FF
  :inactive-flag-bg #xE2DDD0FF :inactive-flag-fg #x5C5950FF
  :surface-0 #xE8E3D5FF :surface-2 #xFAF8F0FF
  :wholine-bg #x161614FF :wholine-fg #xF5F2E8FF :wholine-dim #xA8A395FF
  :disabled-fg #x78746AFF
  :cobalt #x2157B0FF :jade #x1B7D4CFF :amber #xB8730BFF :lilac #x723EB0FF :err #xC92A2AFF
  :documentation "Chroma Lithograph Warm Stone: archival cream paper, deep carbon ink, and vermilion signal accents.")

(define-theme :litho-botanical :class 'litho-theme
  :backdrop-base #x8B9988FF :backdrop-pattern :stipple :backdrop-contrast 0.16f0
  :chrome-base #xECECE2FF :well-base #xFCFCF8FF :active-base #x234539FF
  :signal-accent #xCC4E28FF :hairline #x1C2B23FF :rule-muted #xB8BFB3FF :shadow-rgba #x1C2B23FF
  :inactive-flag-bg #xDFE2D8FF :inactive-flag-fg #x556159FF
  :surface-0 #xE5E5DAFF :surface-2 #xFBFAF5FF
  :wholine-bg #x182620FF :wholine-fg #xF2F3EBFF :wholine-dim #x9AA89FFF
  :disabled-fg #x727D75FF
  :cobalt #x275C8FFF :jade #x1C7A4CFF :amber #xB3750EFF :lilac #x6E459CFF :err #xC4302BFF
  :documentation "Chroma Lithograph Botanical: sage drafting paper, deep pine ink, and terracotta accents.")

(define-theme :litho-charcoal :class 'litho-theme
  :backdrop-base #x33352FFF :backdrop-pattern :stipple :backdrop-contrast 0.14f0
  :chrome-base #x242521FF :well-base #x131411FF :active-base #xF0673EFF
  :signal-accent #xF0673EFF :hairline #x6F7064FF :rule-muted #x3E4038FF :shadow-rgba #x070705FF
  :inactive-flag-bg #x292A25FF :inactive-flag-fg #xACA799FF
  :surface-0 #x171815FF :surface-2 #x2C2D28FF
  :wholine-bg #x0C0D0BFF :wholine-fg #xF0ECE0FF :wholine-dim #x8B8779FF
  :disabled-fg #x6E6B5FFF
  :cobalt #x6CA6F5FF :jade #x4CD48CFF :amber #xF0B643FF :lilac #xC496F5FF :err #xF56C6CFF
  :documentation "Chroma Lithograph Charcoal: dark mineral slate, warm ivory ink, and ember vermilion focus.")

(define-theme :casio-lcd :class 'mono-theme
  :backdrop-base #xB8C2A4FF :backdrop-pattern :grid :backdrop-contrast 0.06f0
  :chrome-base #xB8C2A4FF :well-base #xC4CCB0FF :active-base #x1A2116FF
  :mono-ink #x1A2116FF :mono-ground #xC4CCB0FF :mono-surface #xB8C2A4FF
  :mono-muted #x4F5844FF :rule-muted #x848F74FF
  :documentation "Casio PB-1000 / Pocket reflective sage-olive LCD: crisp 1px ink rules, zero shadows or gradients.")

(define-theme :eink-mono :class 'mono-theme
  :backdrop-base #xE8E5DCFF :backdrop-pattern :stipple :backdrop-contrast 0.08f0
  :chrome-base #xEAE7DDFF :well-base #xF2F0E8FF :active-base #x141414FF
  :mono-ink #x141414FF :mono-ground #xF2F0E8FF :mono-surface #xEAE7DDFF
  :mono-muted #x52504AFF :rule-muted #xB0ACA0FF
  :documentation "Archival E-Ink Paper: warm matte white ground, pure charcoal ink, 1-bit stipple fills, inverted focus.")

(unless *active-theme* (setf *active-theme* (find-theme :motif-crimson)))
;; Source reload may follow a live backdrop override without a saved config.
(when (and (find-setting :backdrop-pattern) (find-setting :active-theme)
           (eq (setting-value :active-theme) (theme-name *active-theme*)))
  (setf (theme-backdrop-pattern *active-theme*) (setting-value :backdrop-pattern)))

;; Live observable desktop settings persisted by Studio in generix/settings.lisp.
(define-setting :active-theme
  (member :motif-crimson :motif-indigo :motif-obsidian :motif-broica :motif-parchment
          :genera-beos :amiga-wb3
          :litho-stone :litho-botanical :litho-charcoal
          :casio-lcd :eink-mono)
  :motif-crimson
  "Active desktop frame, control palette, and backdrop (hot-swappable live).")

(define-setting :mono-allow-content-color
  boolean
  nil
  "When T, :casio-lcd and :eink-mono allow subtle muted syntax/ANSI hues in code & terminals while keeping chrome strictly monochrome.")

(defun %mono-content-color-changed (name value)
  (declare (ignore name value))
  (maphash (lambda (k th)
             (declare (ignore k))
             (when (mono-theme-p th)
               (%recompute-theme-derived th)))
           *themes*)
  (%bump-theme-generation))
(register-setting-observer :mono-allow-content-color '%mono-content-color-changed)

(define-command switch-theme ((target presentation-object)) ()
  "Select a theme by name or object. A NIL target cycles through Settings Studio's choices."
  (let* ((choices (rest (setting-value-type (find-setting :active-theme))))
         (name (typecase target
                 (null (or (second (member (setting-value :active-theme) choices)) (first choices)))
                 (motif-theme (theme-name target))
                 (t target)))
         (theme (or (find-theme name) (error "Unknown desktop theme ~S" name))))
    (setf (setting-value :active-theme :by :command) name)
    ;; Interactive sessions apply the change through their setting observer.
    (unless (eq theme (active-theme)) (set-active-theme theme))
    (dolist (pkg-name '(:generix.nyxt-bridge :generix.firefox-bridge))
      (let ((pkg (find-package pkg-name)))
        (when pkg
          (let ((fn (find-symbol "ON-GENERIX-THEME-SWITCHED" pkg)))
            (when (and fn (fboundp fn))
              (ignore-errors (funcall fn name)))))))
    theme))

(export 'switch-theme)

(define-setting :backdrop-pattern
  (member :weave :grid :stipple :parens :linen :solid)
  :weave
  "Procedural cached BGRA backdrop tile pattern (0 B GC per frame).")

(define-setting :chrome-mode
  (member :front-panel :front-panel+top-strip)
  :front-panel
  "Pure bottom CDE Front Panel (:front-panel) or Front Panel + slim top status strip.")

(define-setting :top-bar-outputs (member :all :panel) :all
  "When the top strip is enabled, show it on every display or only above the Front Panel.")

(define-setting :ui-font-mode
  (member :sans :mono)
  :sans
  "Dual Sans UI + Mono Code pairing (:sans) or uniform monospace everywhere (:mono).")

(define-setting :ui-font-size
  (integer 9 22)
  13
  "Base pixel size for UI labels, buttons, menus and tables (9..22 px).")

(defun ui-font-size-changed (name value)
  (declare (ignore name))
  (generix.canvas:set-ui-font-size value)
  (%bump-theme-generation))
(register-setting-observer :ui-font-size 'ui-font-size-changed)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(theme-chrome-finish theme-jewel-color litho-signal-accent-fg)))

(define-setting :ui-chrome-finish (member :jewel-hybrid :sgi-machined :flat-motif) :jewel-hybrid
  "Chrome surface finish for controls, bars and window furniture.")

(defun chrome-finish-changed (name value)
  (declare (ignore name value))
  (%bump-theme-generation))
(register-setting-observer :ui-chrome-finish 'chrome-finish-changed)

(defun theme-chrome-finish ()
  "Return the active chrome finish keyword, forcing :FLAT-MOTIF during minimal sessions or mono themes."
  (if (or *minimal-session-p* (mono-theme-p (active-theme)))
      :flat-motif
      (setting-value :ui-chrome-finish)))

(defun theme-paint-bevel (canvas x y w h base hi lo
                          &key (bevel 2) sunken-p (hairline-p t) (sheen-p t) accent-top-rgba)
  "Draw a beveled control honoring THEME-CHROME-FINISH (:jewel-hybrid, :sgi-machined, or :flat-motif),
flat 1px monochrome ink chrome for MONO-THEME, or print chrome for LITHO-THEME, with 0 B allocation."
  (let ((th (active-theme)))
    (cond
      ((mono-theme-p th)
       (when (and (plusp w) (plusp h))
         (canvas-fill-rect canvas x y w h base)
         (when hairline-p
           (canvas-stroke-rect canvas x y w h 1
                               (if sunken-p (theme-rule-muted th) (theme-hairline th))))
         (when (and accent-top-rgba (not sunken-p) (> w 2) (> h 3))
           (let ((inset (if hairline-p 1 0)))
             (canvas-fill-rect canvas (+ x inset) (+ y inset)
                               (max 1 (- w (* 2 inset))) (min 2 (max 1 (- h (* 2 inset))))
                               (theme-hairline th))))))
      ((litho-theme-p th)
       (when (and (plusp w) (plusp h))
         (canvas-fill-rect canvas x y w h base)
         (when hairline-p
           (canvas-stroke-rect canvas x y w h 1
                               (if sunken-p (theme-rule-muted th) (theme-hairline th))))
         (when (and accent-top-rgba (not sunken-p) (> w 2) (> h 3))
           (let ((inset (if hairline-p 1 0)))
             (canvas-fill-rect canvas (+ x inset) (+ y inset)
                               (max 1 (- w (* 2 inset))) (min 2 (max 1 (- h (* 2 inset))))
                               accent-top-rgba)))))
      ((eq (theme-chrome-finish) :flat-motif)
       (canvas-fill-bevel-rect canvas x y w h base hi lo :bevel bevel :sunken-p sunken-p)
       (when (and accent-top-rgba (not sunken-p) (> w 2) (> h 3))
         (canvas-fill-rect canvas (1+ x) (1+ y) (- w 2) 2 accent-top-rgba)))
      (t
       (canvas-fill-machined-bevel canvas x y w h base hi lo
                                   :bevel bevel :sunken-p sunken-p
                                   :hairline-p hairline-p :sheen-p sheen-p
                                   :accent-top-rgba accent-top-rgba)))))

(defvar *last-synced-shadow-theme* nil)
(defvar *last-synced-shadow-gen* -1)

(defun %sync-tier1-floating-shadow (offsets colors)
  "Keep Tier-1 shadow arrays and Litho tiled/margin flags synced with ACTIVE-THEME (0 B GC)."
  (declare (type (simple-array single-float (4)) offsets)
           (type (simple-array (unsigned-byte 32) (2)) colors)
           (optimize (speed 3) (safety 1)))
  (let ((th (active-theme))
        (gen *theme-generation*))
    (unless (and (eq th *last-synced-shadow-theme*)
                 (eql gen *last-synced-shadow-gen*))
      (setf *last-synced-shadow-theme* th
            *last-synced-shadow-gen* gen)
      (%sync-tier1-litho-flags th)
      (let ((wcols generix.tier1::*window-chrome-colors*)
            (wwidths generix.tier1::*window-chrome-widths*))
        (declare (type (simple-array (unsigned-byte 32) (5)) wcols)
                 (type (simple-array single-float (3)) wwidths))
        (cond
          ((mono-theme-p th)
           (let ((ink (the (unsigned-byte 32) (theme-mono-ink th)))
                 (surf (the (unsigned-byte 32) (theme-mono-surface th)))
                 (muted (the (unsigned-byte 32) (theme-rule-muted th))))
             (setf (aref offsets 0) 0.0f0
                   (aref offsets 1) 0.0f0
                   (aref offsets 2) 0.0f0
                   (aref offsets 3) 0.0f0
                   (aref colors 0) #x00000000
                   (aref colors 1) #x00000000
                   (aref wcols 0) surf
                   (aref wcols 1) ink
                   (aref wcols 2) ink
                   (aref wcols 3) muted
                   (aref wcols 4) muted
                   (aref wwidths 0) 2.0f0
                   (aref wwidths 1) 1.0f0
                   (aref wwidths 2) 1.0f0)))
          ((litho-theme-p th)
           (setf (aref offsets 0) 4.0f0
                 (aref offsets 1) 4.0f0
                 (aref offsets 2) 2.0f0
                 (aref offsets 3) 2.0f0
                 (aref colors 0) (the (unsigned-byte 32) (theme-shadow-rgba th))
                 (aref colors 1) (the (unsigned-byte 32) (litho-shadow-inactive-rgba th))
                 (aref wcols 0) #x1A1F2CFF
                 (aref wcols 1) #xE0AF68FF
                 (aref wcols 2) #x7DCFFFFF
                 (aref wcols 3) #xBB9AF7FF
                 (aref wcols 4) #x64B5F6FF
                 (aref wwidths 0) 4.0f0
                 (aref wwidths 1) 3.0f0
                 (aref wwidths 2) 2.0f0))
          (t
           (setf (aref offsets 0) 8.0f0
                 (aref offsets 1) 8.0f0
                 (aref offsets 2) 8.0f0
                 (aref offsets 3) 8.0f0
                 (aref colors 0) #x030509B0
                 (aref colors 1) #x030509B0
                 (aref wcols 0) #x1A1F2CFF
                 (aref wcols 1) #xE0AF68FF
                 (aref wcols 2) #x7DCFFFFF
                 (aref wcols 3) #xBB9AF7FF
                 (aref wcols 4) #x64B5F6FF
                 (aref wwidths 0) 4.0f0
                 (aref wwidths 1) 3.0f0
                 (aref wwidths 2) 2.0f0))))))
  nil)

(setf generix.tier1:*floating-shadow-params-fn* #'%sync-tier1-floating-shadow)
(%sync-tier1-litho-flags (active-theme))

(defun theme-jewel-color (activity-name &optional (theme (active-theme)))
  "Stable activity identity color, shared across chrome themes (monochrome ink on MONO-THEME)."
  (when (mono-theme-p theme)
    (return-from theme-jewel-color (theme-hairline theme)))
  (case activity-name
    (:dev #xd94a64ff) (:web #x4b9cf5ff) (:kernel #xf5b942ff) (:docs #x52d17aff)
    (t (let ((name (string activity-name)) (hash 0)
             (palette #(#x59ccbcff #xe781adff #xa895f4ff #xf19a66ff #x6fc6e6ff #xc8d574ff #xd181e0ff)))
         ;; Hash the spelling rather than an interned symbol's image-dependent SXHASH.
         (loop for char across name do
           (setf hash (logand #xffffff (+ (* 31 hash) (char-code (char-upcase char))))))
         (svref palette (mod hash (length palette)))))))
