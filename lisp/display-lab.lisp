;;;; Live Interactive Display Lab Tuner Window & Desktop Commands
;;;; (GENERIX.DISPLAY-LAB)
;;;;
;;;; Provides a native UI-WINDOW-APP for live tuning of whole-output KMS display
;;;; emulation (CRT / LCD / Dot-Matrix / E-Ink, Light / Rich / Ultra, A/B split)
;;;; and decoupled GPU-UI pointer highlight controls (style, diameter, intensity).

(defpackage #:generix.display-lab
  (:nicknames #:gx.display-lab)
  (:use #:cl #:generix.ui #:generix.protocol #:generix.windows #:generix.session
        #:generix.display-emulation)
  (:export
   #:display-lab-app
   #:open-display-lab
   #:toggle-display-emulation
   #:cycle-display-preset))

(in-package #:generix.display-lab)

(defclass display-lab-app (ui-window-app)
  ((body :initform (ui-col :gap 6 :padding 8) :reader lab-body))
  (:default-initargs :title "Display Lab")
  (:documentation "Live whole-output display emulation & pointer highlight shader tuner."))

(defun %clamp-int (v lo hi)
  (max lo (min hi v)))

(defun %clamp-float (v lo hi)
  (max (float lo 1.0f0) (min (float hi 1.0f0) (float v 1.0f0))))

(defun %lab-choice (app id label active-fn on-click &optional hint)
  (ui-btn label
          (lambda ()
            (funcall on-click)
            (%rebuild-display-lab app))
          :id id
          :active-fn active-fn
          :hint hint))

(defun %lab-stepper-row (app label id value-str on-dec on-inc &optional hint)
  (ui-row :gap 6 :padding 1
    (ui-lbl label :font :ui :color-role :fg :min-w 155)
    (ui-btn "-" (lambda () (funcall on-dec) (%rebuild-display-lab app))
            :id (intern (format nil "~A-DEC" id) :keyword) :min-w 28 :hint hint)
    (make-instance 'ui-badge :caption value-str :surface :sunken-well :color-role :accent :min-w 68)
    (ui-btn "+" (lambda () (funcall on-inc) (%rebuild-display-lab app))
            :id (intern (format nil "~A-INC" id) :keyword) :min-w 28 :hint hint)))

(defun %rebuild-display-lab (app)
  (let* ((cur-preset (or (setting-value :display-emulation) :off))
         (cur-qual (or (setting-value :display-quality) :rich))
         (pstyle (or (setting-value :gpu-ui-pointer-style) :auto))
         (pdiam (setting-value :gpu-ui-pointer-diameter))
         (pint (setting-value :gpu-ui-pointer-intensity))
         (be (and *active-session* (session-backend *active-session*)))
         (kms-ok (and be (generix.shader-hal:hal-display-filter-supported-p be)))
         (presets (list-display-presets))
         (row1 (subseq presets 0 (min 5 (length presets))))
         (row2 (if (> (length presets) 5) (subseq presets 5) nil))
         (children
           (list
            (ui-row :gap 8 :padding 2
              (ui-lbl "DISPLAY EMULATION & POINTER LAB" :font :ui-bold :color-role :accent :weight 1)
              (make-instance 'ui-badge
                             :caption (if kms-ok "KMS Post-Process LIVE" "KMS Backend Required")
                             :surface :chrome
                             :color-role (if kms-ok :ok :warn)))
            (ui-lbl "Presets (whole-output compositor post-process; :off = 0 FBO overhead)"
                    :font :ui-small :color-role :muted)
            (apply #'ui-row :gap 4 :padding 1
                   (loop for p in row1
                         for pid = (display-preset-id p)
                         collect (%lab-choice app (intern (format nil "DLAB-PRESET-~A" pid) :keyword)
                                              (display-preset-name p)
                                              (let ((id pid)) (lambda () (eq cur-preset id)))
                                              (let ((id pid)) (lambda () (apply-display-preset id :by :display-lab)))
                                              (display-preset-subtitle p))))
            (apply #'ui-row :gap 4 :padding 1
                   (loop for p in row2
                         for pid = (display-preset-id p)
                         collect (%lab-choice app (intern (format nil "DLAB-PRESET-~A" pid) :keyword)
                                              (display-preset-name p)
                                              (let ((id pid)) (lambda () (eq cur-preset id)))
                                              (let ((id pid)) (lambda () (apply-display-preset id :by :display-lab)))
                                              (display-preset-subtitle p))))
            (ui-row :gap 6 :padding 2
              (ui-lbl "Quality Tier" :font :ui-bold :color-role :fg :min-w 110)
              (%lab-choice app :dlab-qual-light "Light (GLES2)"
                           (lambda () (eq cur-qual :light))
                           (lambda () (setf (setting-value :display-quality :by :display-lab) :light))
                           "Single-pass GLES 2.0 (MNT Reform Vivante GC7000L friendly)")
              (%lab-choice app :dlab-qual-rich "Rich (1-Pass)"
                           (lambda () (eq cur-qual :rich))
                           (lambda () (setf (setting-value :display-quality :by :display-lab) :rich))
                           "Adds curvature, RGB convergence, and fast 1-pass bloom")
              (%lab-choice app :dlab-qual-ultra "Ultra (Multi-Pass)"
                           (lambda () (eq cur-qual :ultra))
                           (lambda () (setf (setting-value :display-quality :by :display-lab) :ultra))
                           "Multi-pass half-res Gaussian halation + 360ms bounded temporal persistence -> 0 Hz idle")
              (ui-btn "Reset Preset"
                      (lambda ()
                        (reset-display-preset-tunables cur-preset :by :display-lab)
                        (setf (setting-value :display-ab-split :by :display-lab) 0)
                        (when *active-session*
                          (sync-display-emulation-to-backend (session-backend *active-session*)))
                        (%rebuild-display-lab app))
                      :id :dlab-reset))
            (%lab-stepper-row app "A/B Split Compare" :dlab-split
                              (format nil "~D%" (setting-value :display-ab-split))
                              (lambda () (setf (setting-value :display-ab-split :by :display-lab)
                                               (%clamp-int (- (setting-value :display-ab-split) 10) 0 100)))
                              (lambda () (setf (setting-value :display-ab-split :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-ab-split) 10) 0 100)))
                              "Raw left vs emulated right (0% = full emulated)")
            (%lab-stepper-row app "Scanlines" :dlab-scanline
                              (format nil "~D%" (setting-value :display-scanline))
                              (lambda () (setf (setting-value :display-scanline :by :display-lab)
                                               (%clamp-int (- (setting-value :display-scanline) 5) 0 100)))
                              (lambda () (setf (setting-value :display-scanline :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-scanline) 5) 0 100))))
            (%lab-stepper-row app "Mask / Pixel Grid" :dlab-mask
                              (format nil "~D%" (setting-value :display-mask))
                              (lambda () (setf (setting-value :display-mask :by :display-lab)
                                               (%clamp-int (- (setting-value :display-mask) 5) 0 100)))
                              (lambda () (setf (setting-value :display-mask :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-mask) 5) 0 100))))
            (%lab-stepper-row app "Cell Pitch (px)" :dlab-pitch
                              (format nil "~,2F px" (setting-value :display-pitch))
                              (lambda () (setf (setting-value :display-pitch :by :display-lab)
                                               (%clamp-float (- (setting-value :display-pitch) 0.25f0) 1.5f0 6.0f0)))
                              (lambda () (setf (setting-value :display-pitch :by :display-lab)
                                               (%clamp-float (+ (setting-value :display-pitch) 0.25f0) 1.5f0 6.0f0))))
            (%lab-stepper-row app "CRT Curvature" :dlab-curv
                              (format nil "~,1F%" (setting-value :display-curvature))
                              (lambda () (setf (setting-value :display-curvature :by :display-lab)
                                               (%clamp-float (- (setting-value :display-curvature) 0.5f0) 0.0f0 10.0f0)))
                              (lambda () (setf (setting-value :display-curvature :by :display-lab)
                                               (%clamp-float (+ (setting-value :display-curvature) 0.5f0) 0.0f0 10.0f0)))
                              "Opt-in CRT barrel curvature with matched inverse pointer warp (0% = flat)")
            (%lab-stepper-row app "RGB Convergence" :dlab-conv
                              (format nil "~D%" (setting-value :display-convergence))
                              (lambda () (setf (setting-value :display-convergence :by :display-lab)
                                               (%clamp-int (- (setting-value :display-convergence) 5) 0 100)))
                              (lambda () (setf (setting-value :display-convergence :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-convergence) 5) 0 100))))
            (%lab-stepper-row app "Bloom / Halation" :dlab-bloom
                              (format nil "~D%" (setting-value :display-bloom))
                              (lambda () (setf (setting-value :display-bloom :by :display-lab)
                                               (%clamp-int (- (setting-value :display-bloom) 5) 0 100)))
                              (lambda () (setf (setting-value :display-bloom :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-bloom) 5) 0 100))))
            (%lab-stepper-row app "Persistence / Lag" :dlab-persist
                              (format nil "~D%" (setting-value :display-persistence))
                              (lambda () (setf (setting-value :display-persistence :by :display-lab)
                                               (%clamp-int (- (setting-value :display-persistence) 5) 0 92)))
                              (lambda () (setf (setting-value :display-persistence :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-persistence) 5) 0 92)))
                              "Ultra multi-pass phosphor afterglow / passive LCD ghosting")
            (%lab-stepper-row app "Vignette" :dlab-vig
                              (format nil "~D%" (setting-value :display-vignette))
                              (lambda () (setf (setting-value :display-vignette :by :display-lab)
                                               (%clamp-int (- (setting-value :display-vignette) 5) 0 100)))
                              (lambda () (setf (setting-value :display-vignette :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-vignette) 5) 0 100))))
            (%lab-stepper-row app "Tint / Contrast" :dlab-tint
                              (format nil "~D%" (setting-value :display-tint-amount))
                              (lambda () (setf (setting-value :display-tint-amount :by :display-lab)
                                               (%clamp-int (- (setting-value :display-tint-amount) 10) 0 100)))
                              (lambda () (setf (setting-value :display-tint-amount :by :display-lab)
                                               (%clamp-int (+ (setting-value :display-tint-amount) 10) 0 100))))
            (ui-lbl "POINTER HIGHLIGHT (DECOUPLED FROM SURFACE MATERIALS)"
                    :font :ui-bold :color-role :accent)
            (ui-row :gap 4 :padding 1
              (ui-lbl "Pointer Style" :font :ui :color-role :fg :min-w 110)
              (%lab-choice app :dlab-ptr-auto "Auto"
                           (lambda () (eq pstyle :auto))
                           (lambda () (setf (setting-value :gpu-ui-pointer-style :by :display-lab) :auto)))
              (%lab-choice app :dlab-ptr-off "Off"
                           (lambda () (eq pstyle :off))
                           (lambda () (setf (setting-value :gpu-ui-pointer-style :by :display-lab) :off)))
              (%lab-choice app :dlab-ptr-white "White"
                           (lambda () (eq pstyle :white))
                           (lambda () (setf (setting-value :gpu-ui-pointer-style :by :display-lab) :white)))
              (%lab-choice app :dlab-ptr-warm "Warm"
                           (lambda () (eq pstyle :warm))
                           (lambda () (setf (setting-value :gpu-ui-pointer-style :by :display-lab) :warm)))
              (%lab-choice app :dlab-ptr-prism "Prismatic"
                           (lambda () (eq pstyle :prismatic))
                           (lambda () (setf (setting-value :gpu-ui-pointer-style :by :display-lab) :prismatic))))
            (%lab-stepper-row app "Pointer Diameter" :dlab-ptr-diam
                              (format nil "~D px" pdiam)
                              (lambda () (setf (setting-value :gpu-ui-pointer-diameter :by :display-lab)
                                               (%clamp-int (- (setting-value :gpu-ui-pointer-diameter) 20) 60 720)))
                              (lambda () (setf (setting-value :gpu-ui-pointer-diameter :by :display-lab)
                                               (%clamp-int (+ (setting-value :gpu-ui-pointer-diameter) 20) 60 720))))
            (%lab-stepper-row app "Pointer Intensity" :dlab-ptr-int
                              (format nil "~D%" pint)
                              (lambda () (setf (setting-value :gpu-ui-pointer-intensity :by :display-lab)
                                               (%clamp-int (- (setting-value :gpu-ui-pointer-intensity) 10) 0 200)))
                              (lambda () (setf (setting-value :gpu-ui-pointer-intensity :by :display-lab)
                                               (%clamp-int (+ (setting-value :gpu-ui-pointer-intensity) 10) 0 200)))))))
    (ui-rebuild-children (lab-body app) children)
    (ui-invalidate (ui-app-root app))))

(defmethod initialize-instance :after ((app display-lab-app) &key)
  (ui-attach (ui-app-root app) (make-instance 'ui-scroll-view :children (list (lab-body app))))
  (%rebuild-display-lab app))

(define-application display-lab (:title "Display Lab" :default-activity :dev)
  "Live whole-output display emulation (CRT/LCD/Dot-Matrix/E-Ink) and pointer highlight tuner."
  (make-instance 'display-lab-app))

(define-command open-display-lab () ()
  "Open the live Display Lab shader tuner window for CRT/LCD/Dot-Matrix/E-Ink emulation and pointer highlight controls."
  (open-session-tool 'display-lab))

(define-command toggle-display-emulation () ()
  "Toggle whole-output KMS display emulation between :OFF and the last active curated preset."
  (if (eq (setting-value :display-emulation) :off)
      (apply-display-preset (or *last-active-display-preset* :sony-pvm) :by :command)
      (apply-display-preset :off :by :command)))

(define-command cycle-display-preset () ()
  "Cycle through all curated whole-output display emulation presets (Off, PVM, Trinitron, Shadow Mask, Casio LCD, DMG, DSTN, Amber Plasma, VFD Cyan, E-Ink)."
  (apply-display-preset (next-display-preset) :by :command))
