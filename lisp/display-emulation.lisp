;;;; Whole-Output Display Emulation Presets & HAL Synchronization
;;;; (GENERIX.DISPLAY-EMULATION / GX.DISPLAY)
;;;;
;;;; Manages curated CRT, LCD, Dot-Matrix/Plasma/VFD, and E-Ink display presets
;;;; and pushes live post-process parameters to libhal_kms.so via
;;;; GX.SHADER-HAL:HAL-SET-DISPLAY-FILTER (0 FBO / 0 B overhead when :OFF).

(defpackage #:generix.display-emulation
  (:nicknames #:gx.display)
  (:use #:cl)
  (:import-from #:generix.protocol
                #:setting-value)
  (:export
   #:display-preset
   #:display-preset-id
   #:display-preset-name
   #:display-preset-subtitle
   #:display-preset-family
   #:display-preset-mask-type
   #:display-preset-mono-p
   #:display-preset-scanline
   #:display-preset-mask
   #:display-preset-pitch
   #:display-preset-curvature
   #:display-preset-convergence
   #:display-preset-bloom
   #:display-preset-persistence
   #:display-preset-vignette
   #:display-preset-tint-amt
   #:display-preset-tint-rgb
   #:display-preset-bg-rgb
   #:list-display-presets
   #:find-display-preset
   #:apply-display-preset
   #:reset-display-preset-tunables
   #:sync-display-emulation-to-backend
   #:default-display-profile #:profile-with-preset #:apply-default-display-profile
   #:display-profile-path #:load-display-library #:save-display-preset
   #:display-output-key #:display-heads #:output-profile #:set-output-profile
   #:sync-output-profiles
   #:next-display-preset
   #:*last-active-display-preset*))

(in-package #:generix.display-emulation)

(defstruct (display-preset (:conc-name display-preset-))
  "Immutable curated display emulation preset for whole-output KMS post-processing."
  (id          :off          :type keyword)
  (name        "Off (Bypass)" :type string)
  (subtitle    "0 FBO · raw" :type string)
  (family      0             :type fixnum)   ; 0=off, 1=CRT, 2=LCD, 3=DotMatrix, 4=E-Ink
  (mask-type   0             :type fixnum)
  (mono-p      nil           :type boolean)
  (scanline    0             :type fixnum)   ; 0..100
  (mask        0             :type fixnum)   ; 0..100
  (pitch       3.0f0         :type single-float)
  (curvature   0.0f0         :type single-float)
  (convergence 0             :type fixnum)   ; 0..100
  (bloom       0             :type fixnum)   ; 0..100
  (persistence 0             :type fixnum)   ; 0..92
  (vignette    0             :type fixnum)   ; 0..100
  (tint-amt    0             :type fixnum)   ; 0..100
  (tint-rgb    #(1.0f0 1.0f0 1.0f0))
  (bg-rgb      #(0.0f0 0.0f0 0.0f0)))

(dolist (pair '((display-preset-id          . "Return the keyword ID of a DISPLAY-PRESET.")
                (display-preset-name        . "Return the human-readable display name of a DISPLAY-PRESET.")
                (display-preset-subtitle    . "Return the compact family/mask subtitle of a DISPLAY-PRESET.")
                (display-preset-family      . "Return the numeric display family code (0=off, 1=CRT, 2=LCD, 3=DotMatrix, 4=E-Ink).")
                (display-preset-mask-type   . "Return the sub-mask variant index (0..2) of a DISPLAY-PRESET.")
                (display-preset-mono-p      . "Return T when a DISPLAY-PRESET maps luminance onto a monochrome phosphor/ink ramp.")
                (display-preset-scanline    . "Return the default scanline strength percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-mask        . "Return the default mask/grid/grain strength percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-pitch       . "Return the default cell/triad pitch in physical pixels (1.5..6.0).")
                (display-preset-curvature   . "Return the default barrel curvature percentage (0.0..10.0) of a DISPLAY-PRESET.")
                (display-preset-convergence . "Return the default CRT RGB convergence percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-bloom       . "Return the default halation/bloom percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-persistence . "Return the default temporal persistence/ghosting percentage (0..92) of a DISPLAY-PRESET.")
                (display-preset-vignette    . "Return the default vignette percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-tint-amt    . "Return the default phosphor/paper tint blend percentage (0..100) of a DISPLAY-PRESET.")
                (display-preset-tint-rgb    . "Return the 3-element single-float RGB tint vector of a DISPLAY-PRESET.")
                (display-preset-bg-rgb      . "Return the 3-element single-float unlit/ink background RGB vector of a DISPLAY-PRESET.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defparameter *display-presets*
  (list
   (make-display-preset
    :id :off :name "Off (Bypass)" :subtitle "0 FBO · raw"
    :family 0 :mask-type 0 :mono-p nil
    :scanline 0 :mask 0 :pitch 3.0f0 :curvature 0.0f0
    :convergence 0 :bloom 0 :persistence 0 :vignette 0 :tint-amt 0
    :tint-rgb #(1.0f0 1.0f0 1.0f0) :bg-rgb #(0.0f0 0.0f0 0.0f0))
   (make-display-preset
    :id :sony-pvm :name "Sony PVM" :subtitle "CRT · Grille"
    :family 1 :mask-type 0 :mono-p nil
    :scanline 52 :mask 36 :pitch 3.0f0 :curvature 0.0f0
    :convergence 22 :bloom 44 :persistence 52 :vignette 26 :tint-amt 100
    :tint-rgb #(1.02f0 1.00f0 0.98f0) :bg-rgb #(0.01f0 0.01f0 0.02f0))
   (make-display-preset
    :id :trinitron :name "Trinitron WS" :subtitle "CRT · Fine"
    :family 1 :mask-type 1 :mono-p nil
    :scanline 30 :mask 28 :pitch 2.25f0 :curvature 0.0f0
    :convergence 14 :bloom 28 :persistence 36 :vignette 20 :tint-amt 100
    :tint-rgb #(1.00f0 1.01f0 1.03f0) :bg-rgb #(0.01f0 0.01f0 0.02f0))
   (make-display-preset
    :id :shadow-mask :name "Shadow Mask" :subtitle "CRT · Triad"
    :family 1 :mask-type 2 :mono-p nil
    :scanline 62 :mask 50 :pitch 3.5f0 :curvature 0.0f0
    :convergence 36 :bloom 60 :persistence 62 :vignette 38 :tint-amt 100
    :tint-rgb #(1.04f0 0.99f0 0.94f0) :bg-rgb #(0.02f0 0.01f0 0.01f0))
   (make-display-preset
    :id :casio-lcd :name "Casio LCD" :subtitle "LCD · Reflect"
    :family 2 :mask-type 0 :mono-p t
    :scanline 18 :mask 44 :pitch 2.75f0 :curvature 0.0f0
    :convergence 0 :bloom 10 :persistence 58 :vignette 18 :tint-amt 100
    :tint-rgb #(0.76f0 0.83f0 0.67f0) :bg-rgb #(0.11f0 0.15f0 0.10f0))
   (make-display-preset
    :id :dmg-lcd :name "Game Boy DMG" :subtitle "LCD · Pea-Grn"
    :family 2 :mask-type 1 :mono-p t
    :scanline 22 :mask 58 :pitch 3.75f0 :curvature 0.0f0
    :convergence 0 :bloom 12 :persistence 72 :vignette 24 :tint-amt 100
    :tint-rgb #(0.64f0 0.77f0 0.30f0) :bg-rgb #(0.06f0 0.14f0 0.04f0))
   (make-display-preset
    :id :thinkpad-dstn :name "ThinkPad DSTN" :subtitle "LCD · Passive"
    :family 2 :mask-type 2 :mono-p nil
    :scanline 14 :mask 34 :pitch 2.5f0 :curvature 0.0f0
    :convergence 8 :bloom 16 :persistence 64 :vignette 14 :tint-amt 75
    :tint-rgb #(0.95f0 0.98f0 1.03f0) :bg-rgb #(0.03f0 0.04f0 0.06f0))
   (make-display-preset
    :id :amber-plasma :name "Amber Plasma" :subtitle "Dot · Gas"
    :family 3 :mask-type 0 :mono-p t
    :scanline 28 :mask 72 :pitch 3.25f0 :curvature 0.0f0
    :convergence 0 :bloom 68 :persistence 74 :vignette 32 :tint-amt 100
    :tint-rgb #(1.00f0 0.56f0 0.12f0) :bg-rgb #(0.04f0 0.015f0 0.0f0))
   (make-display-preset
    :id :vfd-cyan :name "VFD Cyan" :subtitle "Dot · Glow"
    :family 3 :mask-type 1 :mono-p t
    :scanline 20 :mask 68 :pitch 3.5f0 :curvature 0.0f0
    :convergence 0 :bloom 74 :persistence 60 :vignette 26 :tint-amt 100
    :tint-rgb #(0.28f0 0.98f0 0.86f0) :bg-rgb #(0.01f0 0.04f0 0.05f0))
   (make-display-preset
    :id :eink-carta :name "E-Ink Carta" :subtitle "Paper · Matte"
    :family 4 :mask-type 0 :mono-p t
    :scanline 0 :mask 42 :pitch 2.0f0 :curvature 0.0f0
    :convergence 0 :bloom 0 :persistence 48 :vignette 10 :tint-amt 100
    :tint-rgb #(0.93f0 0.91f0 0.86f0) :bg-rgb #(0.12f0 0.12f0 0.11f0)))
  "Ordered list of curated display emulation presets.")

(defvar *last-active-display-preset* :sony-pvm
  "Most recently selected non-:OFF display emulation preset, restored by TOGGLE-DISPLAY-EMULATION.")

(defvar *applying-display-preset-p* nil
  "Bound to T while batch-updating preset tunables so the HAL receives one clean update.")

(defun list-display-presets ()
  "Return the ordered list of curated DISPLAY-PRESET structs."
  *display-presets*)

(defun find-display-preset (id)
  "Look up a DISPLAY-PRESET by keyword ID, defaulting to the :OFF preset."
  (or (find id *display-presets* :key #'display-preset-id :test #'eq)
      (first *display-presets*)))

(defun next-display-preset (&optional (current (setting-value :display-emulation)))
  "Return the keyword ID of the next display emulation preset after CURRENT."
  (let* ((ids (mapcar #'display-preset-id *display-presets*))
         (pos (position current ids :test #'eq)))
    (nth (mod (1+ (or pos 0)) (length ids)) ids)))

(defun %quality-code (q)
  (case q
    (:light 0)
    (:ultra 2)
    (otherwise 1)))

(defun sync-display-emulation-to-backend (backend &key output-id profile)
  "Push the current display emulation preset, quality tier, and fine tunables
to BACKEND. With OUTPUT-ID, apply PROFILE to that display alone. Otherwise
update the default shared by displays without overrides. Return T on success."
  (when (and backend (gx.shader-hal:hal-display-filter-supported-p backend))
    (flet ((value (key) (if profile (getf profile key) (setting-value key))))
      (let* ((pid (or (value :display-emulation) :off))
             (p (find-display-preset pid))
             (fam (display-preset-family p))
             (tint (display-preset-tint-rgb p))
             (bg (display-preset-bg-rgb p)))
        (when (and (not output-id) (plusp fam))
          (setf *last-active-display-preset* pid))
        (gx.shader-hal:hal-set-display-filter
         backend :output-id output-id
         :family fam
         :mask-type (display-preset-mask-type p)
         :quality (%quality-code (value :display-quality))
         :mono (if (display-preset-mono-p p) 1 0)
         :scanline (* 0.01f0 (float (value :display-scanline) 1.0f0))
         :mask (* 0.01f0 (float (value :display-mask) 1.0f0))
         :pitch (float (value :display-pitch) 1.0f0)
         :curvature (* 0.01f0 (float (value :display-curvature) 1.0f0))
         :convergence (* 0.01f0 (float (value :display-convergence) 1.0f0))
         :bloom (* 0.01f0 (float (value :display-bloom) 1.0f0))
         :persistence (* 0.01f0 (float (value :display-persistence) 1.0f0))
         :vignette (* 0.01f0 (float (value :display-vignette) 1.0f0))
         :tint-amt (* 0.01f0 (float (value :display-tint-amount) 1.0f0))
         :ab-split (* 0.01f0 (float (value :display-ab-split) 1.0f0))
         :tint-r (aref tint 0) :tint-g (aref tint 1) :tint-b (aref tint 2)
         :bg-r (aref bg 0) :bg-g (aref bg 1) :bg-b (aref bg 2))))))

(defun preset-tunables (p)
  (list :display-scanline (display-preset-scanline p)
        :display-mask (display-preset-mask p)
        :display-pitch (display-preset-pitch p)
        :display-curvature (display-preset-curvature p)
        :display-convergence (display-preset-convergence p)
        :display-bloom (display-preset-bloom p)
        :display-persistence (display-preset-persistence p)
        :display-vignette (display-preset-vignette p)
        :display-tint-amount (display-preset-tint-amt p)))

(defun reset-display-preset-tunables (&optional (preset-id (setting-value :display-emulation)) &key (by :command))
  "Load PRESET-ID's default tunable parameters into the live display settings."
  (let ((p (find-display-preset preset-id))
        (*applying-display-preset-p* t))
    (loop for (key value) on (preset-tunables p) by #'cddr do
      (setf (setting-value key :by by) value))
    p))

(defun apply-display-preset (preset-id &key (by :command))
  "Activate curated display emulation PRESET-ID, populate its default tunables,
and trigger live KMS compositor synchronization."
  (let ((p (find-display-preset preset-id)))
    (unless (eq (display-preset-id p) :off)
      (setf *last-active-display-preset* (display-preset-id p))
      (reset-display-preset-tunables (display-preset-id p) :by by))
    (setf (setting-value :display-emulation :by by) (display-preset-id p))
    p))
