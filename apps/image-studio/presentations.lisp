;;;; Typed Genera presentations & shared visual widgets for Image Viewer and
;;;; Screenshot Studio (generix-image, generix-screenshot, color-swatch).

(defpackage #:generix.image-studio
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme #:generix.image)
  (:export
   ;; Presentations
   #:generix-screenshot #:screenshot-mode #:screenshot-source-title
   #:screenshot-captured-at #:screenshot-saved-path
   #:color-swatch #:make-color-swatch #:swatch-r #:swatch-g #:swatch-b #:swatch-a
   #:swatch-rgba32 #:swatch-argb32 #:swatch-hex #:swatch-x #:swatch-y
   ;; Commands & Applications
   #:image-viewer #:image-viewer-app #:open-image-viewer #:view-image
   #:make-image-viewer-panel
   #:screenshot-studio #:screenshot-studio-app #:open-screenshot-studio
   #:open-screenshot-studio-with-capture
   #:capture-full-screen #:capture-active-window #:capture-region
   #:copy-swatch-hex #:splice-swatch-color #:inspect-motif-ramp
   ;; Configuration & testable hooks
   #:*screenshots-dir* #:*screenshot-capture-fn* #:*switchyard-publish-fn*
   #:save-screenshot-png #:capture-output-image #:capture-window-image
   #:publish-screenshot-switchyard #:present-screenshot-to-agent
   #:copy-screenshot-png-to-clipboard))

(in-package #:generix.image-studio)

;;; ---------------------------------------------------------------------------
;;; Presentations: generix-image, generix-screenshot, color-swatch
;;; ---------------------------------------------------------------------------

(define-presentation-type generix-image (presentation-object)
  "An in-memory RGBA image with dimensions, pixel access, and optional path.")

(defmethod present-object ((img generix-image))
  (values 'generix-image
          (format nil "~A (~Dx~D)" (image-name img) (image-width img) (image-height img))))

(defmethod inspect-object ((img generix-image) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Image: ~A" (image-name img))
          (format nil "Dimensions: ~D x ~D (~:D pixels)"
                  (image-width img) (image-height img) (* (image-width img) (image-height img)))
          (format nil "Format: ~A   Buffer: ~:D bytes"
                  (image-format img) (length (image-rgba img)))
          (format nil "Path: ~A" (or (image-path img) "(in-memory)")))))

(defclass generix-screenshot (generix-image)
  ((mode :initarg :mode :initform :output :reader screenshot-mode)
   (source-title :initarg :source-title :initform "Output" :reader screenshot-source-title)
   (captured-at :initarg :captured-at :initform (get-universal-time) :reader screenshot-captured-at)
   (saved-path :initarg :saved-path :initform nil :accessor screenshot-saved-path)))

(define-presentation-type generix-screenshot (generix-image)
  "A screenshot captured directly from the Generix compositor.")

(defmethod present-object ((shot generix-screenshot))
  (values 'generix-screenshot
          (format nil "Screenshot [~A ~Dx~D]"
                  (screenshot-mode shot) (image-width shot) (image-height shot))))

(defmethod inspect-object ((shot generix-screenshot) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Screenshot: ~A" (image-name shot))
          (format nil "Mode: ~A   Source: ~A" (screenshot-mode shot) (screenshot-source-title shot))
          (format nil "Dimensions: ~D x ~D" (image-width shot) (image-height shot))
          (format nil "Saved Path: ~A" (or (screenshot-saved-path shot) "(unsaved)")))))

(defclass color-swatch ()
  ((r :initarg :r :reader swatch-r)
   (g :initarg :g :reader swatch-g)
   (b :initarg :b :reader swatch-b)
   (a :initarg :a :initform 255 :reader swatch-a)
   (x :initarg :x :initform nil :reader swatch-x)
   (y :initarg :y :initform nil :reader swatch-y)))

(defun make-color-swatch (r g b &optional (a 255) x y)
  (make-instance 'color-swatch
    :r (logand #xFF r) :g (logand #xFF g) :b (logand #xFF b) :a (logand #xFF a) :x x :y y))

(defun swatch-rgba32 (s)
  (logior (ash (swatch-r s) 24) (ash (swatch-g s) 16) (ash (swatch-b s) 8) (swatch-a s)))

(defun swatch-argb32 (s)
  (logior (ash (swatch-a s) 24) (ash (swatch-r s) 16) (ash (swatch-g s) 8) (swatch-b s)))

(defun swatch-hex (s)
  (format nil "#~2,'0X~2,'0X~2,'0X" (swatch-r s) (swatch-g s) (swatch-b s)))

(define-presentation-type color-swatch (presentation-object)
  "A sampled RGBA color presentation compatible with generix.theme and the REPL.")

(defun restore-swatch (components)
  (apply #'make-color-swatch components))

(defmethod generix.shelf:record-use ((object color-swatch) session)
  (generix.shelf:remember-object object :session session))

(defmethod generix.shelf:describe-item ((s color-swatch))
  ;; The loupe mutates one hover swatch. Never retain it or its parent image.
  (generix.shelf:value-item "RGB" (swatch-hex s) (swatch-rgba32 s)
                            (list (swatch-r s) (swatch-g s) (swatch-b s) (swatch-a s)
                                  (swatch-x s) (swatch-y s))
                            :detail (format nil "Alpha ~D" (swatch-a s))
                            :resolver 'restore-swatch :color (swatch-rgba32 s)))

(defmethod present-object ((s color-swatch))
  (values 'color-swatch
          (format nil "~A (rgb ~D,~D,~D)" (swatch-hex s) (swatch-r s) (swatch-g s) (swatch-b s))))

(defmethod inspect-object ((s color-swatch) (body generix.apps::item-list))
  (let* ((rgba (swatch-rgba32 s))
         (lum (rgba-relative-luminance rgba))
         (ramp (compute-bevel-ramp rgba)))
    (generix.apps::show-rows body
      (list (format nil "Hex: ~A   Lisp ARGB: #x~8,'0X   RGBA: #x~8,'0X"
                    (swatch-hex s) (swatch-argb32 s) rgba)
            (format nil "Channels: R=~D  G=~D  B=~D  A=~D"
                    (swatch-r s) (swatch-g s) (swatch-b s) (swatch-a s))
            (format nil "WCAG Luminance: ~,3F   Auto-FG: #x~8,'0X"
                    lum (auto-contrast-fg rgba))
            (format nil "Derived Motif Ramp -> Hi:#x~8,'0X  Lo:#x~8,'0X  Sel:#x~8,'0X"
                    (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) (bevel-ramp-sel ramp))
            (if (and (swatch-x s) (swatch-y s))
                (format nil "Sampled at pixel (~D, ~D)" (swatch-x s) (swatch-y s))
                "Synthesized swatch")))))

;;; ---------------------------------------------------------------------------
;;; Shared Helpers (Clipboard, Listener Splice, Agentic, Dark LCD Panel)
;;; ---------------------------------------------------------------------------

(defun copy-text-to-clipboard (text &key (history :native))
  (let ((s generix.session:*active-session*))
    (generix.hal:copy-clipboard-text (and s (generix.session:session-backend s)) text :history history)))

(defun inspect-target (obj)
  (when obj
    (invoke-command 'open-inspector nil)
    (invoke-command 'inspect-anything obj)))

(defun splice-target (obj &optional label)
  (when obj
    (let ((s generix.session:*active-session*))
      (when s
        (let ((win (invoke-command 'open-listener nil)))
          (when win
            (multiple-value-bind (pt lbl) (present-object obj)
              (declare (ignore pt))
              (generix.apps:listener-app-splice-object
               (generix.windows:native-window-app win) obj (or label lbl (princ-to-string obj)))
              (ui-play-sound :eval))))))))

(define-command copy-swatch-hex ((swatch color-swatch)) ()
  "Copy this swatch's #RRGGBB string. Return the string on acceptance or NIL on failure."
  (let ((hex (swatch-hex swatch)))
    (when (copy-text-to-clipboard hex :history nil)
      (generix.shelf:remember-object swatch)
      (ui-play-sound :click)
      hex)))

(defun swatch-copy-message (swatch)
  "Try the copy once and give every viewer a consistent status."
  (if (copy-swatch-hex swatch)
      (format nil "Copied ~A" (swatch-hex swatch))
      (format nil "Copy failed — ~A" (swatch-hex swatch))))

(define-command splice-swatch-color ((swatch color-swatch)) ()
  "Splice this swatch's #xAARRGGBB integer color into the Listener."
  (splice-target (swatch-argb32 swatch) (format nil "#x~8,'0X" (swatch-argb32 swatch))))

(define-command inspect-motif-ramp ((swatch color-swatch)) ()
  "Compute a 5-tone Motif/CDE bevel ramp from this swatch and open it in the Object Inspector."
  (let ((ramp (compute-bevel-ramp (swatch-rgba32 swatch))))
    (inspect-target ramp)
    (ui-play-sound :eval)
    ramp))

;;; ---------------------------------------------------------------------------
;;; Shared Visual Widgets: Dark LCD Info Card & Live Color Swatch Display
;;; ---------------------------------------------------------------------------

(defclass lcd-card (ui-node)
  ((lines :initarg :lines :initform nil :accessor lcd-lines))
  (:default-initargs :min-w 160 :min-h 54))

(defmethod (setf lcd-lines) :after (val (n lcd-card))
  (declare (ignore val))
  (ui-invalidate n))

(defmethod ui-measure ((n lcd-card) w h)
  (declare (ignore h))
  (values (max (ui-min-w n) w) (max (ui-min-h n) (+ 12 (* 15 (max 2 (length (lcd-lines n))))))))

(defmethod ui-render ((n lcd-card) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
        (r (theme-chrome-ramp theme)))
    (paint-bevel c x y w h (theme-well-base theme) (bevel-ramp-hi r) (bevel-ramp-lo r)
                 :bevel 1 :sunken-p t)
    (with-widget-clip (c (+ x 5) (+ y 4) (max 0 (- w 10)) (max 0 (- h 8)))
      (loop for entry in (lcd-lines n) for row from 0
            for text = (if (consp entry) (car entry) entry)
            for role = (if (consp entry) (cdr entry) :well)
            for col = (theme-semantic-fg theme role :surface :well)
            do (canvas-draw-text c text (+ x 6) (+ y 5 (* row 15)) col :font :mono-small)))))

(defclass swatch-display (ui-node)
  ((swatch :initarg :swatch :initform (make-color-swatch 124 38 59 255) :accessor display-swatch))
  (:default-initargs :min-w 180 :min-h 92))

(defmethod (setf display-swatch) :after (val (n swatch-display))
  (declare (ignore val))
  (ui-invalidate n))

(defmethod ui-measure ((n swatch-display) w h)
  (declare (ignore h))
  (values (max 180 w) 92))

(defmethod ui-render ((n swatch-display) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
         (r (theme-chrome-ramp theme))
         (s (display-swatch n))
         (rgba (swatch-rgba32 s))
         (lum (rgba-relative-luminance rgba))
         (chip-w 56) (chip-h (- h 12)))
    (paint-bevel c x y w h (theme-well-base theme) (bevel-ramp-hi r) (bevel-ramp-lo r)
                 :bevel 1 :sunken-p t)
    ;; Big color chip
    (canvas-fill-rect c (+ x 6) (+ y 6) chip-w chip-h (logior (logand rgba #xFFFFFF00) #xFF))
    (canvas-fill-rect c (+ x 6) (+ y 6) chip-w 1 (bevel-ramp-hi r))
    ;; RGBA channel bars + hex readouts (cached format only on paint of small fixed widget)
    (let ((tx (+ x chip-w 14))
          (tw (max 40 (- w chip-w 20))))
      (with-widget-clip (c tx (+ y 4) tw (- h 8))
        (canvas-draw-text c (swatch-hex s) tx (+ y 6) (theme-syn-kw theme) :font :mono)
        (canvas-draw-text c (format nil "#x~8,'0X" (swatch-argb32 s)) tx (+ y 24) (theme-well-fg theme) :font :mono-small)
        (canvas-draw-text c (format nil "R:~3D G:~3D B:~3D" (swatch-r s) (swatch-g s) (swatch-b s))
                          tx (+ y 40) (theme-syn-num theme) :font :mono-small)
        (canvas-draw-text c (format nil "A:~3D  Lum:~,2F" (swatch-a s) lum)
                          tx (+ y 55) (theme-muted-fg theme) :font :mono-small)
        (when (and (swatch-x s) (swatch-y s))
          (canvas-draw-text c (format nil "Pixel (~D, ~D)" (swatch-x s) (swatch-y s))
                            tx (+ y 70) (theme-ok-fg theme) :font :mono-small))))))

(defun action-btn (label fn &key primary hint active-fn)
  (make-instance 'ui-button :text label :primary primary :hint hint
                 :active-fn active-fn :on-click fn))

(defun scroller (child &key (weight 1) (min-h 80))
  (make-instance 'ui-scroll-view :weight weight :min-h min-h :children (list child)))
