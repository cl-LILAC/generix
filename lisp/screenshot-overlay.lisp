;;;; Compositor-Native Screenshot Region Overlay & Direct Capture
;;;;
;;;; Triggered by Print / Super+Shift+S (interactive region overlay),
;;;; Super+Print (active window direct capture), and Shift+Print (full screen
;;;; direct capture). Captures a frozen compositor framebuffer, renders a dimmed
;;;; scrim with a bright un-dimmed selection cutout, Motif corner reticles,
;;;; sunken-well coordinate/dimension readout, and a clamped floating Motif
;;;; mini-action pill immediately after drag release.

(in-package #:generix.screenshot-overlay)

;;; ---------------------------------------------------------------------------
;;; 1. Domain Presentation: SCREENSHOT-SELECTION
;;; ---------------------------------------------------------------------------

(defclass screenshot-selection ()
  ((x          :initarg :x          :initform 0       :reader selection-x)
   (y          :initarg :y          :initform 0       :reader selection-y)
   (width      :initarg :width      :initform 0       :reader selection-width)
   (height     :initarg :height     :initform 0       :reader selection-height)
   (mode       :initarg :mode       :initform :region :reader selection-mode)
   (screenshot :initarg :screenshot :initform nil     :accessor selection-screenshot)
   (png-bytes  :initarg :png-bytes  :initform nil     :accessor selection-png-bytes)
   (copied-p   :initarg :copied-p   :initform nil     :accessor selection-copied-p)
   (saved-path :initarg :saved-path :initform nil     :accessor selection-saved-path))
  (:documentation "First-class presentation for a compositor screenshot selection and its PNG bytes."))

(defun make-screenshot-selection (&key (x 0) (y 0) (width 0) (height 0) (mode :region)
                                       screenshot png-bytes copied-p saved-path)
  (make-instance 'screenshot-selection
                 :x x :y y :width width :height height :mode mode
                 :screenshot screenshot :png-bytes png-bytes
                 :copied-p copied-p :saved-path saved-path))

(define-presentation-type screenshot-selection (presentation-object)
  "A compositor screenshot region selection with its cropped image and PNG clipboard bytes.")

(defmethod present-object ((sel screenshot-selection))
  (values 'screenshot-selection
          (format nil "Screenshot Selection [~A ~D,~D ~Dx~D~A]"
                  (selection-mode sel)
                  (selection-x sel) (selection-y sel)
                  (selection-width sel) (selection-height sel)
                  (if (selection-copied-p sel) " copied" ""))))

;;; ---------------------------------------------------------------------------
;;; 2. Overlay State Machine (0 B GC when :INACTIVE)
;;; ---------------------------------------------------------------------------

(defconstant +min-selection-size+ 4)
(defconstant +pill-height+ 36)
(defconstant +pill-btn-h+ 24)
(defconstant +pill-pad-x+ 7)
(defconstant +pill-pad-y+ 6)
(defconstant +pill-gap+ 6)
(defconstant +screen-margin+ 10)

(defclass screenshot-overlay-state ()
  ((phase          :initform :inactive :accessor screenshot-overlay-phase)
   (dirty-p        :initform nil       :accessor screenshot-overlay-dirty-p)
   (output-x       :initform 0         :accessor %ov-output-x)
   (output-y       :initform 0         :accessor %ov-output-y)
   (output-w       :initform 0         :accessor %ov-output-w)
   (output-h       :initform 0         :accessor %ov-output-h)
   (backdrop-rgba  :initform nil       :accessor %ov-backdrop-rgba)
   (backdrop-w     :initform 0         :accessor %ov-backdrop-w)
   (backdrop-h     :initform 0         :accessor %ov-backdrop-h)
   (pointer-x      :initform 0         :accessor %ov-pointer-x)
   (pointer-y      :initform 0         :accessor %ov-pointer-y)
   (anchor-x       :initform 0         :accessor %ov-anchor-x)
   (anchor-y       :initform 0         :accessor %ov-anchor-y)
   (sel-x          :initform 0         :accessor %ov-sel-x)
   (sel-y          :initform 0         :accessor %ov-sel-y)
   (sel-w          :initform 0         :accessor %ov-sel-w)
   (sel-h          :initform 0         :accessor %ov-sel-h)
   (selection      :initform nil       :accessor screenshot-overlay-selection)
   (pill-x         :initform 0         :accessor %ov-pill-x)
   (pill-y         :initform 0         :accessor %ov-pill-y)
   (pill-w         :initform 0         :accessor %ov-pill-w)
   (pill-h         :initform 0         :accessor %ov-pill-h)
   (pill-buttons   :initform nil       :accessor screenshot-overlay-pill-buttons)
   (hovered-button :initform nil       :accessor screenshot-overlay-hovered-button)
   (status-label   :initform "Copied ✓" :accessor %ov-status-label))
  (:documentation "State for the compositor-native interactive screenshot region overlay."))

(defun make-screenshot-overlay-state ()
  (make-instance 'screenshot-overlay-state))

(declaim (inline screenshot-overlay-active-p))
(defun screenshot-overlay-active-p (state)
  "Zero-cons check whether STATE is currently open in any interactive phase."
  (and state (not (eq (screenshot-overlay-phase state) :inactive))))

(defun screenshot-overlay-output-rect (state)
  "Return (VALUES X Y W H) of the captured output in desktop coordinates."
  (values (%ov-output-x state) (%ov-output-y state)
          (%ov-output-w state) (%ov-output-h state)))

(defun screenshot-overlay-selection-rect (state)
  "Return (VALUES X Y W H) of the selection in desktop coordinates, or NIL when none."
  (when (and (member (screenshot-overlay-phase state) '(:selecting :pill))
             (plusp (%ov-sel-w state)) (plusp (%ov-sel-h state)))
    (values (+ (%ov-output-x state) (%ov-sel-x state))
            (+ (%ov-output-y state) (%ov-sel-y state))
            (%ov-sel-w state)
            (%ov-sel-h state))))

(defun screenshot-overlay-pill-rect (state)
  "Return (VALUES X Y W H) of the floating mini-action pill in desktop coordinates, or NIL."
  (when (and (eq (screenshot-overlay-phase state) :pill)
             (plusp (%ov-pill-w state)) (plusp (%ov-pill-h state)))
    (values (+ (%ov-output-x state) (%ov-pill-x state))
            (+ (%ov-output-y state) (%ov-pill-y state))
            (%ov-pill-w state)
            (%ov-pill-h state))))

(defun screenshot-overlay-pill-button-rect (state action)
  "Return (VALUES X Y W H) of pill button ACTION in desktop coordinates, or NIL."
  (let ((entry (assoc action (screenshot-overlay-pill-buttons state))))
    (when entry
      (destructuring-bind (act bx by bw bh label) entry
        (declare (ignore act label))
        (values (+ (%ov-output-x state) bx)
                (+ (%ov-output-y state) by)
                bw bh)))))

;;; ---------------------------------------------------------------------------
;;; 3. Dynamic Image-Studio & Agentic Bridges (Core loads before Image-Studio)
;;; ---------------------------------------------------------------------------

(defun %studio-symbol (name)
  (let ((pkg (find-package :generix.image-studio)))
    (and pkg (find-symbol name pkg))))

(defun %synthesize-fallback-rgba (w h)
  "Generate a clean Motif-themed RGBA backdrop when headless/mock HAL has no pixel readback."
  (let* ((rw (max 64 w))
         (rh (max 64 h))
         (buf (make-array (* 4 rw rh) :element-type '(unsigned-byte 8)))
         (th (active-theme))
         (base (theme-backdrop-base th))
         (br (ldb (byte 8 24) base))
         (bg (ldb (byte 8 16) base))
         (bb (ldb (byte 8 8) base))
         (gr (min 255 (+ br 18)))
         (gg (min 255 (+ bg 18)))
         (gb (min 255 (+ bb 20))))
    (dotimes (y rh)
      (let ((gy (zerop (mod y 32))))
        (dotimes (x rw)
          (let* ((off (* 4 (+ x (* y rw))))
                 (grid (or gy (zerop (mod x 32)))))
            (setf (aref buf off) (if grid gr br)
                  (aref buf (+ off 1)) (if grid gg bg)
                  (aref buf (+ off 2)) (if grid gb bb)
                  (aref buf (+ off 3)) 255)))))
    (values buf rw rh)))

(defun %valid-capture-list-p (res)
  (and (consp res)
       (let ((buf (first res)) (bw (second res)) (bh (third res)))
         (and buf (integerp bw) (integerp bh) (plusp bw) (plusp bh)
              (= (length buf) (* 4 bw bh))))))

(defvar *capture-output-id* nil
  "Physical output requested by the current one-argument screenshot hook.")

(defun %capture-output (engine &optional entry)
  (when engine
    (or (engine-find-output engine (if entry (surface-entry-output-id entry)
                                       (engine-focused-output-id engine)))
        (engine-find-output engine (engine-output-id engine))
        (first (engine-list-outputs engine)))))

(defun %orient-capture (pixels width height transform)
  "Map physical scanout to upright pixels before applying logical coordinates.
TRANSFORM is the wl_output transform, including its optional horizontal flip."
  (declare (type (simple-array (unsigned-byte 8) (*)) pixels)
           (type fixnum width height))
  (when (zerop transform)
    (return-from %orient-capture (values (copy-seq pixels) width height)))
  (let* ((w (if (oddp transform) height width))
         (h (if (oddp transform) width height))
         (dst (make-array (length pixels) :element-type '(unsigned-byte 8))))
    (declare (type fixnum w h))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((u (if (>= transform 4) (- w x 1) x))
               (source (case (mod transform 4)
                         (0 (+ u (* y width)))
                         (1 (+ y (* (- height u 1) width)))
                         (2 (+ (- width u 1) (* (- height y 1) width)))
                         (3 (+ (- width y 1) (* u width)))))
               (from (* 4 source)) (to (* 4 (+ x (* y w)))))
          (dotimes (k 4) (setf (aref dst (+ to k)) (aref pixels (+ from k)))))))
    (values dst w h)))

(defun capture-compositor-rgba (session backend engine &key width height output (fallback-p t))
  "Read OUTPUT (defaulting to the focused display) in upright pixel coordinates.
Pass :FALLBACK-P NIL to require a real frame instead of the headless test grid."
  (let* ((out (or output (%capture-output engine)))
         (*capture-output-id* (if out (output-entry-id out) (and engine (engine-output-id engine))))
         (hook-sym (%studio-symbol "*SCREENSHOT-CAPTURE-FN*"))
         (hook-fn (and hook-sym (boundp hook-sym) (symbol-value hook-sym)))
         (hook (when (and session hook-fn (functionp hook-fn))
                 (ignore-errors (multiple-value-list (funcall hook-fn session)))))
         (raw (if (%valid-capture-list-p hook) hook
                  (when (and backend *capture-output-id* (/= *capture-output-id* +hal-handle-null+))
                    (ignore-errors (multiple-value-list
                                    (backend-capture-rgba backend *capture-output-id*)))))))
    (cond ((%valid-capture-list-p raw)
           (let ((head (and backend out
                            (find *capture-output-id* (ignore-errors (backend-probe-outputs backend))
                                  :key (lambda (h) (getf h :id))))))
             (%orient-capture (first raw) (second raw) (third raw) (or (getf head :transform) 0))))
          (fallback-p
           (%synthesize-fallback-rgba
            (or width (and out (output-entry-width out)) (and engine (engine-output-width engine)) 1280)
            (or height (and out (output-entry-height out)) (and engine (engine-output-height engine)) 720)))
          (t (error "No complete RGBA frame from output ~A." *capture-output-id*)))))

(defun screenshot-pixel-rect (x y width height logical-w logical-h pixel-w pixel-h)
  "Map an output-local logical rectangle to a clipped pixel X, Y, WIDTH, HEIGHT.
Scale both edges so partially off-screen windows never pull in extra desktop."
  (flet ((axis (origin extent logical pixels)
           (let ((lo (max 0 (min (1- pixels) (floor (* origin pixels) (max 1 logical)))))
                 (hi (min pixels (ceiling (* (+ origin extent) pixels) (max 1 logical)))))
             (values lo (max 1 (- hi lo))))))
    (multiple-value-bind (px w) (axis x width logical-w pixel-w)
      (multiple-value-bind (py h) (axis y height logical-h pixel-h)
        (values px py w h)))))

(defun build-screenshot-object (rgba width height &key (mode :region) (source-title "Region") name)
  "Construct a GENERIX-SCREENSHOT when generix.image-studio is loaded, else a GENERIX-IMAGE."
  (let* ((buf (if (typep rgba '(simple-array (unsigned-byte 8) (*)))
                  (copy-seq rgba)
                  (coerce rgba '(simple-array (unsigned-byte 8) (*)))))
         (lbl (or name (format nil "~A (~Dx~D)" source-title width height)))
         (cls-sym (%studio-symbol "GENERIX-SCREENSHOT")))
    (if (and cls-sym (find-class cls-sym nil))
        (make-instance cls-sym
                       :width width :height height :rgba buf
                       :format :png :mode mode :source-title source-title
                       :name lbl)
        (generix.image:make-generix-image width height buf :format :png :name lbl))))

(defun copy-png-to-clipboard (backend png-bytes)
  "True only if BACKEND accepted the complete nonempty PNG as image/png."
  (and backend png-bytes (plusp (length png-bytes))
       (handler-case
           (eql (length png-bytes) (backend-clipboard-set-data backend "image/png" png-bytes))
         (error () nil))))

(defun copy-image-png-to-clipboard (backend image)
  "Return encoded PNG bytes and whether BACKEND accepted the complete image.
The first value remains available for saving or retrying after a failed copy."
  (let ((png (generix.image:encode-rgba-png (generix.image:image-rgba image)
                                             (generix.image:image-width image)
                                             (generix.image:image-height image))))
    (values png (copy-png-to-clipboard backend png))))

(defun %capture-selection (backend shot mode x y)
  (multiple-value-bind (png copied) (copy-image-png-to-clipboard backend shot)
    (let ((sel (make-screenshot-selection :x x :y y :mode mode
                                         :width (generix.image:image-width shot)
                                         :height (generix.image:image-height shot)
                                         :screenshot shot :png-bytes png :copied-p copied)))
      (ignore-errors (generix.sound:play-ui-sound :eval))
      (values sel shot png))))

(defun %default-screenshot-path (prefix)
  (let* ((dir-sym (%studio-symbol "*SCREENSHOTS-DIR*"))
         (override (and dir-sym (boundp dir-sym) (symbol-value dir-sym)))
         (dir (uiop:ensure-directory-pathname
               (or override (merge-pathnames #P"Pictures/Screenshots/" (user-homedir-pathname))))))
    (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
      (merge-pathnames (format nil "~A-~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D.png"
                               prefix yr mon day hr min sec)
                       dir))))

(defun write-screenshot-png (image &key path (prefix "generix-shot"))
  "Save IMAGE to an explicit PATH or a new timestamped PNG. Return its actual pathname.
Default names are never reused, even for captures made within the same second."
  (let* ((base (or path (%default-screenshot-path prefix)))
         (bytes (generix.image:encode-rgba-png (generix.image:image-rgba image)
                                               (generix.image:image-width image)
                                               (generix.image:image-height image))))
    (ensure-directories-exist base)
    ;; Let OPEN choose the winner across simultaneous savers. Do not probe
    ;; first or re-encode the image when retrying an occupied name.
    (loop for n from 0
          for file = (if (zerop n) base
                         (make-pathname :name (format nil "~A-~D" (pathname-name base) n)
                                        :defaults base))
          when (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                         :if-does-not-exist :create :if-exists (and path :supersede))
                 (when out (write-sequence bytes out)))
            return file)))

(defun save-selection-png (sel &key path)
  "Write SEL's screenshot as a PNG to ~/Pictures/Screenshots/ (or *SCREENSHOTS-DIR* / PATH)."
  (when (and sel (selection-screenshot sel))
    (let* ((shot (selection-screenshot sel))
           (save-fn (%studio-symbol "SAVE-SCREENSHOT-PNG"))
           (dest (if (and save-fn (fboundp save-fn)
                          (let ((cls (%studio-symbol "GENERIX-SCREENSHOT")))
                            (and cls (typep shot cls))))
                     (funcall save-fn shot :path path)
                     (setf (generix.image:image-path shot)
                           (write-screenshot-png shot :path path :prefix "generix-region")))))
      (setf (selection-saved-path sel) dest)
      dest)))

(defun open-selection-in-studio (sel &optional session)
  "Open Screenshot Studio preloaded with SEL's exact GENERIX-SCREENSHOT presentation."
  (when (and sel (selection-screenshot sel))
    (let ((fn (%studio-symbol "OPEN-SCREENSHOT-STUDIO-WITH-CAPTURE")))
      (when (and fn (fboundp fn))
        (if session
            (funcall fn (selection-screenshot sel) :mode :pan :session session)
            (funcall fn (selection-screenshot sel) :mode :pan))))))

(defun publish-selection-switchyard (sel)
  "Publish SEL's screenshot via generix.image-studio's Switchyard publish helper."
  (when (and sel (selection-screenshot sel))
    (let* ((shot (selection-screenshot sel))
           (pub-fn (%studio-symbol "PUBLISH-SCREENSHOT-SWITCHYARD")))
      (if (and pub-fn (fboundp pub-fn))
          (let ((res (funcall pub-fn shot :path (selection-saved-path sel))))
            (let ((sp-fn (%studio-symbol "SCREENSHOT-SAVED-PATH")))
              (when (and sp-fn (fboundp sp-fn))
                (setf (selection-saved-path sel) (funcall sp-fn shot))))
            res)
          (let* ((dest (or (selection-saved-path sel) (save-selection-png sel)))
                 (native (sb-ext:native-namestring dest))
                 (slug (format nil "generix-shot-~D" (mod (get-universal-time) 1000000))))
            (generix.async:submit-async-job
             (lambda ()
               (generix.async:run-bounded-command
                (list "switchyard" "artifact" "publish" slug native "--title" (generix.image:image-name shot))
                :timeout 15 :ignore-error-status t))
             :name "Publish screenshot artifact")
            slug)))))

(defun present-selection-to-agent (sel)
  "Save SEL if needed and dispatch SEL's screenshot to the active agent via PRESENT-TO-AGENT."
  (when (and sel (selection-screenshot sel))
    (unless (selection-saved-path sel)
      (save-selection-png sel))
    (let* ((shot (selection-screenshot sel))
           (fn (%studio-symbol "PRESENT-SCREENSHOT-TO-AGENT")))
      (if (and fn (fboundp fn))
          (funcall fn shot)
          (let* ((pkg (find-package :generix.agentic))
                 (pfn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
            (when (and pfn (fboundp pfn))
              (funcall pfn shot)))))))

;;; ---------------------------------------------------------------------------
;;; 4. Lifecycle: Open, Close, Cancel & Pill Geometry Layout
;;; ---------------------------------------------------------------------------

(defun %clamp-fix (v lo hi)
  (max lo (min hi v)))

(defun %update-normalized-selection (state)
  (let* ((ow (%ov-output-w state))
         (oh (%ov-output-h state))
         (ax (%clamp-fix (%ov-anchor-x state) 0 ow))
         (ay (%clamp-fix (%ov-anchor-y state) 0 oh))
         (px (%clamp-fix (%ov-pointer-x state) 0 ow))
         (py (%clamp-fix (%ov-pointer-y state) 0 oh))
         (x0 (min ax px))
         (y0 (min ay py))
         (x1 (max ax px))
         (y1 (max ay py)))
    (setf (%ov-sel-x state) x0
          (%ov-sel-y state) y0
          (%ov-sel-w state) (- x1 x0)
          (%ov-sel-h state) (- y1 y0))))

(defun %compute-pill-layout (state)
  "Compute floating Motif mini-action pill bounds and button rectangles, clamped inside screen."
  (let* ((ow (%ov-output-w state))
         (oh (%ov-output-h state))
         (sx (%ov-sel-x state))
         (sy (%ov-sel-y state))
         (sw (%ov-sel-w state))
         (sh (%ov-sel-h state))
         (specs (list (cons :copied (%ov-status-label state))
                      (cons :save "Save")
                      (cons :annotate "Annotate in Studio")
                      (cons :switchyard "Switchyard")
                      (cons :agent "Agent")))
         (btn-widths
           (loop for (act . lbl) in specs
                 for font = (if (eq act :copied) :mono-bold
                                (if (member act '(:save :annotate)) :ui-bold :ui))
                 for tw = (measure-text lbl :font font)
                 collect (max 56 (+ tw 18))))
         ;; 8px extra divider space between [Copied ✓] well and action buttons
         (divider-extra 8)
         (total-w (+ (* 2 +pill-pad-x+)
                     (reduce #'+ btn-widths)
                     (* +pill-gap+ (1- (length btn-widths)))
                     divider-extra))
         (pill-w (min (max 200 (- ow (* 2 +screen-margin+))) total-w))
         (pill-h +pill-height+)
         ;; Prefer 10px below selection, then 10px above, then clamped inside screen
         (below-y (+ sy sh 10))
         (above-y (- sy pill-h 10))
         (pill-y (cond
                   ((<= (+ below-y pill-h +screen-margin+) oh) below-y)
                   ((>= above-y +screen-margin+) above-y)
                   (t (%clamp-fix (- (+ sy sh) pill-h 10)
                                  +screen-margin+
                                  (max +screen-margin+ (- oh pill-h +screen-margin+))))))
         (pill-x (%clamp-fix sx +screen-margin+
                             (max +screen-margin+ (- ow pill-w +screen-margin+))))
         (cx (+ pill-x +pill-pad-x+))
         (cy (+ pill-y +pill-pad-y+))
         (buttons nil))
    (loop for (act . lbl) in specs
          for bw in btn-widths
          for idx from 0 do
            (push (list act cx cy bw +pill-btn-h+ lbl) buttons)
            (incf cx (+ bw +pill-gap+ (if (zerop idx) divider-extra 0))))
    (setf (%ov-pill-x state) pill-x
          (%ov-pill-y state) pill-y
          (%ov-pill-w state) pill-w
          (%ov-pill-h state) pill-h
          (screenshot-overlay-pill-buttons state) (nreverse buttons))))

(defun screenshot-overlay-open (state session backend engine &key output-x output-y output-w output-h)
  "Capture the current compositor framebuffer and enter interactive region selection mode."
  (let* ((out (%capture-output engine))
         (ox (or output-x (if out (output-entry-x out) 0)))
         (oy (or output-y (if out (output-entry-y out) 0)))
         (ow (max 64 (or output-w (if out (output-entry-width out) (engine-output-width engine)))))
         (oh (max 64 (or output-h (if out (output-entry-height out) (engine-output-height engine)))))
         (px (if engine (%clamp-fix (- (truncate (engine-pointer-x engine)) ox) 0 (1- ow)) (floor ow 2)))
         (py (if engine (%clamp-fix (- (truncate (engine-pointer-y engine)) oy) 0 (1- oh)) (floor oh 2))))
    (multiple-value-bind (rgba bw bh)
        (capture-compositor-rgba session backend engine :width ow :height oh :output out)
      (setf (screenshot-overlay-phase state) :ready
            (screenshot-overlay-dirty-p state) t
            (%ov-output-x state) ox
            (%ov-output-y state) oy
            (%ov-output-w state) ow
            (%ov-output-h state) oh
            (%ov-backdrop-rgba state) rgba
            (%ov-backdrop-w state) bw
            (%ov-backdrop-h state) bh
            (%ov-pointer-x state) px
            (%ov-pointer-y state) py
            (%ov-anchor-x state) px
            (%ov-anchor-y state) py
            (%ov-sel-x state) 0
            (%ov-sel-y state) 0
            (%ov-sel-w state) 0
            (%ov-sel-h state) 0
            (screenshot-overlay-selection state) nil
            (%ov-pill-x state) 0
            (%ov-pill-y state) 0
            (%ov-pill-w state) 0
            (%ov-pill-h state) 0
            (screenshot-overlay-pill-buttons state) nil
            (screenshot-overlay-hovered-button state) nil
            (%ov-status-label state) "Copied ✓")
      (ignore-errors (generix.sound:play-ui-sound :click))
      state)))

(defun screenshot-overlay-close (state)
  "Dismiss the screenshot overlay and release its frozen backdrop buffer."
  (when (screenshot-overlay-active-p state)
    (setf (screenshot-overlay-phase state) :inactive
          (screenshot-overlay-dirty-p state) nil
          (%ov-backdrop-rgba state) nil
          (%ov-backdrop-w state) 0
          (%ov-backdrop-h state) 0
          (screenshot-overlay-pill-buttons state) nil
          (screenshot-overlay-hovered-button state) nil)
    t))

(defun screenshot-overlay-cancel (state)
  "Cancel the screenshot overlay cleanly with zero side effects."
  (when (screenshot-overlay-active-p state)
    (setf (screenshot-overlay-selection state) nil)
    (screenshot-overlay-close state)
    t))

;;; ---------------------------------------------------------------------------
;;; 5. Visual Renderer: Dimmed Scrim, Un-Dimmed Cutout, Motif Reticles & Pill
;;; ---------------------------------------------------------------------------

(defun %blit-frozen-backdrop (canvas src bw bh cut-p sx sy sw sh)
  "Render frozen RGBA backdrop into premultiplied BGRA CANVAS in one tight pass:
dimmed scrim outside logical (SX, SY, SW, SH) and full-brightness cutout inside.
Honors CANVAS's HiDPI scale-fp and physical backing dimensions."
  (declare (type rgba-canvas canvas)
           (type (simple-array (unsigned-byte 8) (*)) src)
           (type fixnum bw bh sx sy sw sh)
           (optimize (speed 3) (safety 1)))
  (let* ((sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (cw (the fixnum (canvas-pixel-width canvas)))
         (ch (the fixnum (canvas-pixel-height canvas)))
         (dst (canvas-sap canvas))
         (x0 (max 0 (if hi-p (canvas-scale-px sx sfp) sx)))
         (y0 (max 0 (if hi-p (canvas-scale-px sy sfp) sy)))
         (x1 (min cw (if hi-p (canvas-scale-px (the fixnum (+ sx sw)) sfp) (the fixnum (+ sx sw)))))
         (y1 (min ch (if hi-p (canvas-scale-px (the fixnum (+ sy sh)) sfp) (the fixnum (+ sy sh)))))
         (same-size (and (= bw cw) (= bh ch))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum cw ch x0 y0 x1 y1))
    (if same-size
        (loop for py fixnum from 0 below ch
              for in-y = (and cut-p (>= py y0) (< py y1))
              for row-base fixnum = (the fixnum (* py cw)) do
                (loop for px fixnum from 0 below cw
                      for off fixnum = (the fixnum (* 4 (the fixnum (+ row-base px))))
                      for r of-type (unsigned-byte 8) = (aref src off)
                      for g of-type (unsigned-byte 8) = (aref src (+ off 1))
                      for b of-type (unsigned-byte 8) = (aref src (+ off 2)) do
                        (if (and in-y (>= px x0) (< px x1))
                            (setf (sb-sys:sap-ref-32 dst off)
                                  (logior #xFF000000 (ash r 16) (ash g 8) b))
                            ;; Cool slate 54% dimmed scrim: preserves desktop legibility
                            (let ((dr (the (unsigned-byte 8) (+ 5 (ash (* r 116) -8))))
                                  (dg (the (unsigned-byte 8) (+ 7 (ash (* g 116) -8))))
                                  (db (the (unsigned-byte 8) (+ 11 (ash (* b 120) -8)))))
                              (setf (sb-sys:sap-ref-32 dst off)
                                    (logior #xFF000000 (ash dr 16) (ash dg 8) db))))))
        (loop for py fixnum from 0 below ch
              for in-y = (and cut-p (>= py y0) (< py y1))
              for iy fixnum = (min (1- bh) (the fixnum (floor (the fixnum (* py bh)) ch)))
              for src-row fixnum = (the fixnum (* iy bw))
              for dst-row fixnum = (the fixnum (* py cw)) do
                (loop for px fixnum from 0 below cw
                      for ix fixnum = (min (1- bw) (the fixnum (floor (the fixnum (* px bw)) cw)))
                      for soff fixnum = (the fixnum (* 4 (the fixnum (+ src-row ix))))
                      for doff fixnum = (the fixnum (* 4 (the fixnum (+ dst-row px))))
                      for r of-type (unsigned-byte 8) = (aref src soff)
                      for g of-type (unsigned-byte 8) = (aref src (+ soff 1))
                      for b of-type (unsigned-byte 8) = (aref src (+ soff 2)) do
                        (if (and in-y (>= px x0) (< px x1))
                            (setf (sb-sys:sap-ref-32 dst doff)
                                  (logior #xFF000000 (ash r 16) (ash g 8) b))
                            (let ((dr (the (unsigned-byte 8) (+ 5 (ash (* r 116) -8))))
                                  (dg (the (unsigned-byte 8) (+ 7 (ash (* g 116) -8))))
                                  (db (the (unsigned-byte 8) (+ 11 (ash (* b 120) -8)))))
                              (setf (sb-sys:sap-ref-32 dst doff)
                                    (logior #xFF000000 (ash dr 16) (ash dg 8) db)))))))))

(defun %draw-corner-reticles (canvas theme x y w h accent-rgba)
  "Draw crisp Motif L-shaped corner reticles + midpoint ticks around (X, Y, W, H)."
  (let* ((arm (min 14 (max 5 (floor (min w h) 3))))
         (th 3)
         (dark (theme-hairline theme))
         (bright #xF2F6FAFF)
         (x1 (+ x w))
         (y1 (+ y h)))
    ;; Outer dark contrast keyline + crimson active frame + crisp inner highlight
    (canvas-stroke-rect canvas (- x 2) (- y 2) (+ w 4) (+ h 4) 1 dark)
    (canvas-stroke-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) 2 accent-rgba)
    (when (and (>= w 8) (>= h 8))
      (canvas-stroke-rect canvas x y w h 1 bright))
    ;; Four L-shaped corner reticles (dark backing + bright ivory core)
    (flet ((bracket (bx by bw bh)
             (canvas-fill-rect canvas (- bx 1) (- by 1) (+ bw 2) (+ bh 2) dark)
             (canvas-fill-rect canvas bx by bw bh bright)))
      ;; Top-left
      (bracket (- x 2) (- y 2) arm th)
      (bracket (- x 2) (- y 2) th arm)
      ;; Top-right
      (bracket (- x1 arm -2) (- y 2) arm th)
      (bracket (- x1 1) (- y 2) th arm)
      ;; Bottom-left
      (bracket (- x 2) (- y1 1) arm th)
      (bracket (- x 2) (- y1 arm -2) th arm)
      ;; Bottom-right
      (bracket (- x1 arm -2) (- y1 1) arm th)
      (bracket (- x1 1) (- y1 arm -2) th arm))
    ;; Midpoint edge ticks for larger regions
    (when (>= w 48)
      (let ((mx (+ x (floor w 2) -4)))
        (canvas-fill-rect canvas mx (- y 2) 8 2 accent-rgba)
        (canvas-fill-rect canvas mx y1 8 2 accent-rgba)))
    (when (>= h 48)
      (let ((my (+ y (floor h 2) -4)))
        (canvas-fill-rect canvas (- x 2) my 2 8 accent-rgba)
        (canvas-fill-rect canvas x1 my 2 8 accent-rgba)))))

(defun %draw-crosshair (canvas theme px py cw ch accent-rgba)
  "Draw full-screen Motif crosshair guides and reticle centered at (PX, PY)."
  (let ((guide-dark (theme-hairline theme))
        (guide-lite #xCBD7E6FF)
        (arm 14)
        (gap 4))
    ;; Full-screen thin orthogonal guides with 1px shadow for contrast over any backdrop
    (canvas-fill-rect canvas 0 (+ py 1) cw 1 guide-dark)
    (canvas-fill-rect canvas 0 py cw 1 guide-lite)
    (canvas-fill-rect canvas (+ px 1) 0 1 ch guide-dark)
    (canvas-fill-rect canvas px 0 1 ch guide-lite)
    ;; Highlighted center reticle arms
    (canvas-fill-rect canvas (- px arm) (- py 1) (- arm gap) 3 accent-rgba)
    (canvas-fill-rect canvas (+ px gap) (- py 1) (- arm gap) 3 accent-rgba)
    (canvas-fill-rect canvas (- px 1) (- py arm) 3 (- arm gap) accent-rgba)
    (canvas-fill-rect canvas (- px 1) (+ py gap) 3 (- arm gap) accent-rgba)
    ;; Center 2x2 ivory pip
    (canvas-fill-rect canvas (- px 1) (- py 1) 2 2 #xF2F6FAFF)))

(defun %draw-sunken-well-badge (canvas theme x y segments)
  "Render a high-contrast sunken well (THEME-WELL-BASE) containing colored text SEGMENTS.
Each segment is (TEXT . COLOR-ROLE) resolved via THEME-SEMANTIC-FG for guaranteed contrast."
  (let* ((cr (theme-chrome-ramp theme))
         (pad-x 9)
         (h 22)
         (text-w (loop for seg in segments
                       sum (measure-text (car seg) :font :mono-bold)))
         (w (+ (* 2 pad-x) text-w)))
    ;; Drop shadow + outer keyline + sunken finish-aware well
    (canvas-fill-rect canvas (+ x 3) (+ y 3) w h #x070A10FF)
    (canvas-fill-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) (theme-hairline theme))
    (theme-paint-bevel canvas x y w h
                       (theme-well-base theme) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                       :bevel 1 :sunken-p t :hairline-p nil :sheen-p nil)
    (let ((tx (+ x pad-x))
          (ty (+ y 4)))
      (dolist (seg segments)
        (let* ((txt (car seg))
               (role (cdr seg))
               (col (theme-semantic-fg theme role :surface :well)))
          (canvas-draw-text canvas txt tx ty col :font :mono-bold)
          (incf tx (measure-text txt :font :mono-bold)))))
    (values w h)))

(defun %draw-mini-action-pill (state canvas theme)
  "Render the floating Motif mini-action pill with sunken [Copied ✓] well & raised buttons."
  (let* ((px (%ov-pill-x state))
         (py (%ov-pill-y state))
         (pw (%ov-pill-w state))
         (ph (%ov-pill-h state))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (hov (screenshot-overlay-hovered-button state)))
    (when (and (plusp pw) (plusp ph))
      ;; Crisp drop shadow + 1px hairline + raised finish-aware chrome frame
      (canvas-fill-rect canvas (+ px 5) (+ py 5) pw ph #x070A10FF)
      (canvas-fill-rect canvas (- px 1) (- py 1) (+ pw 2) (+ ph 2) (theme-hairline theme))
      (theme-paint-bevel canvas px py pw ph
                         (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                         :bevel 2 :hairline-p nil)
      ;; Render each pill item
      (loop for (act bx by bw bh label) in (screenshot-overlay-pill-buttons state)
            for hovered-p = (eq act hov) do
              (cond
                ;; Keep the failure and retry affordance in the same sunken well.
                ((eq act :copied)
                 (theme-paint-bevel canvas bx by bw bh
                                    (theme-well-base theme)
                                    (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                    :bevel 1 :sunken-p t :hairline-p nil :sheen-p nil)
                 (let* ((tw (measure-text label :font :mono-bold))
                        (tx (+ bx (max 4 (floor (- bw tw) 2))))
                        (ty (+ by 5)))
                   (canvas-draw-text canvas label tx ty
                                     (theme-semantic-fg
                                      theme (if (selection-copied-p (screenshot-overlay-selection state))
                                                :ok :warn)
                                      :surface :well)
                                     :font :mono-bold))
                 ;; Etched vertical Motif groove separating status badge from action buttons
                 (canvas-draw-groove canvas (+ bx bw 6) (+ py 5) (- ph 10)
                                     :orientation :vertical
                                     :hi-rgba (bevel-ramp-hi cr)
                                     :lo-rgba (bevel-ramp-lo cr)))
                ;; [Annotate in Studio]: Primary active button with guaranteed contrast ink
                ((eq act :annotate)
                 (let ((fill (if hovered-p (adjust-rgba-luma (bevel-ramp-base ar) 0.14f0)
                                 (bevel-ramp-base ar))))
                   (theme-paint-bevel canvas bx by bw bh
                                      fill (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                                      :bevel 2
                                      :accent-top-rgba (when hovered-p (bevel-ramp-hi ar)))
                   (let* ((tw (measure-text label :font :ui-bold))
                          (tx (+ bx (max 5 (floor (- bw tw) 2))))
                          (ty (+ by 4)))
                     (canvas-draw-text canvas label tx ty (auto-contrast-fg fill) :font :ui-bold))))
                ;; Standard chrome buttons ([Save], [Switchyard], [Agent])
                (t
                 (let* ((font (if (eq act :save) :ui-bold :ui))
                        (fill (if hovered-p (adjust-rgba-luma (bevel-ramp-base cr) 0.12f0)
                                  (bevel-ramp-base cr)))
                        (tw (measure-text label :font font))
                        (tx (+ bx (max 5 (floor (- bw tw) 2))))
                        (ty (+ by 4)))
                   (theme-paint-bevel canvas bx by bw bh
                                      fill (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 2)
                   (canvas-draw-text canvas label tx ty (auto-contrast-fg fill) :font font))))))))

(defun screenshot-overlay-render (state canvas theme)
  "Render the full screenshot region overlay into CANVAS using THEME."
  (let* ((cw (canvas-width canvas))
         (ch (canvas-height canvas))
         (phase (screenshot-overlay-phase state))
         (src (%ov-backdrop-rgba state))
         (bw (%ov-backdrop-w state))
         (bh (%ov-backdrop-h state))
         (sx (%ov-sel-x state))
         (sy (%ov-sel-y state))
         (sw (%ov-sel-w state))
         (sh (%ov-sel-h state))
         (cut-p (and (member phase '(:selecting :pill)) (plusp sw) (plusp sh)))
         (ar (theme-active-ramp theme))
         (accent (bevel-ramp-base ar)))
    ;; 1. Frozen backdrop with dimmed scrim & bright un-dimmed selection cutout
    (if (and src (plusp bw) (plusp bh))
        (%blit-frozen-backdrop canvas src bw bh cut-p sx sy sw sh)
        (canvas-clear canvas #x141A22FF))

    ;; 2. Phase-specific overlays
    (case phase
      (:ready
       (let ((px (%ov-pointer-x state))
             (py (%ov-pointer-y state)))
         (%draw-crosshair canvas theme px py cw ch accent)
         ;; Top-center dark sunken-well instruction pill
         (let* ((segs '(("SCREENSHOT REGION" . :kw)
                        ("  ·  " . :muted)
                        ("Drag to select" . :well)
                        ("  ·  " . :muted)
                        ("Esc cancel" . :warn)))
                (tw (+ 18 (loop for seg in segs
                                sum (measure-text (car seg) :font :mono-bold))))
                (hx (%clamp-fix (floor (- cw tw) 2) +screen-margin+ (max +screen-margin+ (- cw tw +screen-margin+)))))
           (%draw-sunken-well-badge canvas theme hx 14 segs))
         ;; Live pointer coordinate readout in sunken well near cursor
         (let* ((coord-str (format nil "~D,~D" px py))
                (bw-est (+ 18 (measure-text coord-str :font :mono-bold)))
                (bx (if (< (+ px 16 bw-est +screen-margin+) cw) (+ px 16) (max +screen-margin+ (- px bw-est 14))))
                (by (if (< (+ py 16 22 +screen-margin+) ch) (+ py 16) (max +screen-margin+ (- py 34)))))
           (%draw-sunken-well-badge canvas theme bx by (list (cons coord-str :kw))))))

      ((:selecting :pill)
       ;; Subtle orthogonal guide lines during active drag
       (when (eq phase :selecting)
         (canvas-fill-rect canvas 0 sy cw 1 #x4E5C6EFF)
         (canvas-fill-rect canvas 0 (+ sy sh) cw 1 #x4E5C6EFF)
         (canvas-fill-rect canvas sx 0 1 ch #x4E5C6EFF)
         (canvas-fill-rect canvas (+ sx sw) 0 1 ch #x4E5C6EFF))
       ;; Crisp Motif selection frame + corner reticles
       (%draw-corner-reticles canvas theme sx sy sw sh accent)
       ;; Live sunken-well coordinate & dimensions readout (X,Y · W×H)
       (let* ((xy-str (format nil "~D,~D" (+ (%ov-output-x state) sx) (+ (%ov-output-y state) sy)))
              (wh-str (format nil "~D×~D" sw sh))
              (segs (list (cons xy-str :kw)
                          (cons " · " :muted)
                          (cons wh-str :ok)))
              (badge-w (+ 18 (loop for seg in segs
                                   sum (measure-text (car seg) :font :mono-bold))))
              (bx (%clamp-fix sx +screen-margin+ (max +screen-margin+ (- cw badge-w +screen-margin+))))
              (above-y (- sy 28))
              (by (if (>= above-y +screen-margin+) above-y (+ sy 8))))
         (%draw-sunken-well-badge canvas theme bx by segs))
       ;; Floating Motif mini-action pill in :PILL phase
       (when (eq phase :pill)
         (%draw-mini-action-pill state canvas theme))))

    (setf (screenshot-overlay-dirty-p state) nil)
    t))

;;; ---------------------------------------------------------------------------
;;; 6. Input Handling: Pointer Motion, Drag Release -> Copy + Pill, Keys
;;; ---------------------------------------------------------------------------

(defun %pill-button-at (state lx ly)
  (dolist (entry (screenshot-overlay-pill-buttons state))
    (destructuring-bind (act bx by bw bh label) entry
      (declare (ignore label))
      (when (and (<= bx lx) (< lx (+ bx bw))
                 (<= by ly) (< ly (+ by bh)))
        (return-from %pill-button-at act))))
  nil)

(defun %point-in-pill-p (state lx ly)
  (and (eq (screenshot-overlay-phase state) :pill)
       (<= (%ov-pill-x state) lx) (< lx (+ (%ov-pill-x state) (%ov-pill-w state)))
       (<= (%ov-pill-y state) ly) (< ly (+ (%ov-pill-y state) (%ov-pill-h state)))))

(defun %point-in-selection-p (state lx ly)
  (and (<= (%ov-sel-x state) lx) (< lx (+ (%ov-sel-x state) (%ov-sel-w state)))
       (<= (%ov-sel-y state) ly) (< ly (+ (%ov-sel-y state) (%ov-sel-h state)))))

(defun %refresh-copy-badge (state sel)
  (setf (%ov-status-label state) (if (selection-copied-p sel) "Copied ✓" "Copy failed · Retry")
        (screenshot-overlay-dirty-p state) t)
  ;; Hit testing and rendering both use the cached label and its measured width.
  (%compute-pill-layout state))

(defun %finalize-region-selection (state backend)
  "Crop frozen backdrop to current selection, encode PNG, copy image/png immediately,
and open the floating Motif mini-action pill."
  (let* ((sx (%ov-sel-x state))
         (sy (%ov-sel-y state))
         (sw (%ov-sel-w state))
         (sh (%ov-sel-h state))
         (ow (%ov-output-w state))
         (oh (%ov-output-h state))
         (bw (%ov-backdrop-w state))
         (bh (%ov-backdrop-h state))
         (rgba (%ov-backdrop-rgba state))
         (full-img (generix.image:make-generix-image bw bh rgba :format :png :name "Frozen Output"))
         (cropped (multiple-value-bind (x y w h) (screenshot-pixel-rect sx sy sw sh ow oh bw bh)
                    (generix.image:image-crop full-img x y w h)))
         (shot (build-screenshot-object (generix.image:image-rgba cropped)
                                        (generix.image:image-width cropped)
                                        (generix.image:image-height cropped)
                                        :mode :region
                                        :source-title (format nil "Region @(~D,~D)"
                                                              (+ (%ov-output-x state) sx)
                                                              (+ (%ov-output-y state) sy))
                                        :name (format nil "Region (~Dx~D)"
                                                      (generix.image:image-width cropped)
                                                      (generix.image:image-height cropped))))
         (sel (%capture-selection backend shot :region
                                  (+ (%ov-output-x state) sx) (+ (%ov-output-y state) sy))))
    (setf (screenshot-overlay-selection state) sel
          (screenshot-overlay-phase state) :pill
          (screenshot-overlay-hovered-button state) nil)
    (%refresh-copy-badge state sel)
    sel))

(defun screenshot-overlay-handle-pointer-motion (state abs-x abs-y)
  "Handle pointer motion in desktop coordinates. Returns T when consumed."
  (when (screenshot-overlay-active-p state)
    (let ((lx (%clamp-fix (- (truncate abs-x) (%ov-output-x state)) 0 (max 0 (1- (%ov-output-w state)))))
          (ly (%clamp-fix (- (truncate abs-y) (%ov-output-y state)) 0 (max 0 (1- (%ov-output-h state))))))
      (case (screenshot-overlay-phase state)
        (:ready
         (when (or (/= lx (%ov-pointer-x state)) (/= ly (%ov-pointer-y state)))
           (setf (%ov-pointer-x state) lx
                 (%ov-pointer-y state) ly
                 (screenshot-overlay-dirty-p state) t)))
        (:selecting
         (when (or (/= lx (%ov-pointer-x state)) (/= ly (%ov-pointer-y state)))
           (setf (%ov-pointer-x state) lx
                 (%ov-pointer-y state) ly)
           (%update-normalized-selection state)
           (setf (screenshot-overlay-dirty-p state) t)))
        (:pill
         (let ((hov (%pill-button-at state lx ly)))
           (unless (eq hov (screenshot-overlay-hovered-button state))
             (setf (screenshot-overlay-hovered-button state) hov
                   (screenshot-overlay-dirty-p state) t))))))
    t))

(defun screenshot-overlay-handle-pointer-button (state abs-x abs-y button press-state
                                                 &key backend on-save on-annotate
                                                      on-switchyard on-agent on-copy on-dismiss)
  "Handle pointer button press/release while overlay is active. Returns T when consumed."
  (when (screenshot-overlay-active-p state)
    (let ((lx (%clamp-fix (- (truncate abs-x) (%ov-output-x state)) 0 (max 0 (1- (%ov-output-w state)))))
          (ly (%clamp-fix (- (truncate abs-y) (%ov-output-y state)) 0 (max 0 (1- (%ov-output-h state))))))
      (cond
        ;; Right click cancels cleanly at any stage
        ((and (= button 273) (= press-state 1))
         (screenshot-overlay-cancel state)
         (when on-dismiss (funcall on-dismiss :cancel)))

        ;; Left press in :READY starts drag selection
        ((and (eq (screenshot-overlay-phase state) :ready) (= button 272) (= press-state 1))
         (setf (%ov-anchor-x state) lx
               (%ov-anchor-y state) ly
               (%ov-pointer-x state) lx
               (%ov-pointer-y state) ly
               (%ov-sel-x state) lx
               (%ov-sel-y state) ly
               (%ov-sel-w state) 0
               (%ov-sel-h state) 0
               (screenshot-overlay-phase state) :selecting
               (screenshot-overlay-dirty-p state) t))

        ;; Left release in :SELECTING commits drag (min 4x4) -> copy PNG + show pill
        ((and (eq (screenshot-overlay-phase state) :selecting) (= button 272) (zerop press-state))
         (setf (%ov-pointer-x state) lx
               (%ov-pointer-y state) ly)
         (%update-normalized-selection state)
         (if (and (>= (%ov-sel-w state) +min-selection-size+)
                  (>= (%ov-sel-h state) +min-selection-size+))
             (%finalize-region-selection state backend)
             ;; Drag smaller than 4x4 -> reset cleanly to :READY without side effects
             (setf (screenshot-overlay-phase state) :ready
                   (%ov-sel-w state) 0
                   (%ov-sel-h state) 0
                   (screenshot-overlay-dirty-p state) t)))

        ;; Left press in :PILL: dispatch pill action or dismiss if outside selection & pill
        ((and (eq (screenshot-overlay-phase state) :pill) (= button 272) (= press-state 1))
         (let ((act (%pill-button-at state lx ly))
               (sel (screenshot-overlay-selection state)))
           (cond
             (act
              (case act
                (:copied
                 (when (and sel (selection-png-bytes sel))
                   (setf (selection-copied-p sel) (copy-png-to-clipboard backend (selection-png-bytes sel)))
                   (%refresh-copy-badge state sel)
                   (when (selection-copied-p sel)
                     (ignore-errors (generix.sound:play-ui-sound :click))
                     (when on-copy (funcall on-copy sel)))))
                (:save
                 (when sel
                   (let ((dest (if on-save (funcall on-save sel) (save-selection-png sel))))
                     (setf (selection-saved-path sel) dest
                           (%ov-status-label state) "Saved ✓")
                     (ignore-errors (generix.sound:play-ui-sound :eval))
                     (screenshot-overlay-close state)
                     (when on-dismiss (funcall on-dismiss :save)))))
                (:annotate
                 (when sel
                   (screenshot-overlay-close state)
                   (if on-annotate
                       (funcall on-annotate sel)
                       (open-selection-in-studio sel))
                   (when on-dismiss (funcall on-dismiss :annotate))))
                (:switchyard
                 (when sel
                   (screenshot-overlay-close state)
                   (if on-switchyard
                       (funcall on-switchyard sel)
                       (publish-selection-switchyard sel))
                   (ignore-errors (generix.sound:play-ui-sound :eval))
                   (when on-dismiss (funcall on-dismiss :switchyard))))
                (:agent
                 (when sel
                   (screenshot-overlay-close state)
                   (if on-agent
                       (funcall on-agent sel)
                       (present-selection-to-agent sel))
                   (ignore-errors (generix.sound:play-ui-sound :eval))
                   (when on-dismiss (funcall on-dismiss :agent))))))
             ((or (%point-in-pill-p state lx ly) (%point-in-selection-p state lx ly))
              nil)
             (t
              ;; Click outside both selection and pill dismisses overlay cleanly
              (screenshot-overlay-close state)
              (when on-dismiss (funcall on-dismiss :outside))))))))
    t))

(defun screenshot-overlay-handle-key (state keysym mods key-state &key on-dismiss)
  "Handle keyboard events while overlay is active. Esc cancels; Return dismisses pill."
  (declare (ignore mods))
  (when (screenshot-overlay-active-p state)
    (when (= key-state +hal-key-pressed+)
      (cond
        ((= keysym #xFF1B) ; Escape -> cancel cleanly at any stage
         (if (eq (screenshot-overlay-phase state) :pill)
             (screenshot-overlay-close state)
             (screenshot-overlay-cancel state))
         (when on-dismiss (funcall on-dismiss :escape)))
        ((and (= keysym #xFF0D) (eq (screenshot-overlay-phase state) :pill)) ; Return -> dismiss pill
         (screenshot-overlay-close state)
         (when on-dismiss (funcall on-dismiss :enter)))))
    t))

;;; ---------------------------------------------------------------------------
;;; 7. Direct Captures (Super+Print Active Window, Shift+Print Full Screen)
;;; ---------------------------------------------------------------------------

(defun capture-full-screen-direct (session backend engine)
  "Capture the focused output. Return the selection, screenshot and PNG bytes."
  (let ((out (%capture-output engine)))
    (multiple-value-bind (rgba w h) (capture-compositor-rgba session backend engine :output out)
      (%capture-selection backend (build-screenshot-object rgba w h :mode :output :source-title "Full Screen")
                          :output (if out (output-entry-x out) 0) (if out (output-entry-y out) 0)))))

(defun capture-window-screenshot (session backend engine entry &key (fallback-p t))
  "Crop ENTRY from its own output at physical resolution, without touching the clipboard."
  (let ((out (%capture-output engine entry)))
    (multiple-value-bind (rgba bw bh)
        (capture-compositor-rgba session backend engine :output out :fallback-p fallback-p)
      (multiple-value-bind (x y w h)
          (screenshot-pixel-rect (- (surface-entry-x entry) (if out (output-entry-x out) 0))
                                 (- (surface-entry-y entry) (if out (output-entry-y out) 0))
                                 (surface-entry-width entry) (surface-entry-height entry)
                                 (if out (output-entry-width out) bw) (if out (output-entry-height out) bh)
                                 bw bh)
        (let* ((title (or (and (plusp (length (surface-entry-title entry))) (surface-entry-title entry))
                          (and (plusp (length (surface-entry-app-id entry))) (surface-entry-app-id entry))
                          "Window"))
               (full (generix.image:make-generix-image bw bh rgba :format :png :name title))
               (crop (generix.image:image-crop full x y w h)))
          (build-screenshot-object (generix.image:image-rgba crop) w h :mode :window :source-title title))))))

(defun capture-active-window-direct (session backend engine surface-entry)
  "Capture the active window or the focused output and offer its PNG to the clipboard.
Return the selection, screenshot and PNG bytes."
  (if surface-entry
      (%capture-selection backend (capture-window-screenshot session backend engine surface-entry)
                          :window (surface-entry-x surface-entry) (surface-entry-y surface-entry))
      (capture-full-screen-direct session backend engine)))
