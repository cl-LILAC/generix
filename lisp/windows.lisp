(in-package #:generix.windows)

;;; ---------------------------------------------------------------------------
;;; Formal Protocols: Unified Window & Native Application Interfaces
;;; ---------------------------------------------------------------------------

(define-protocol window-protocol
  "Unified interface shared by native Common Lisp windows and foreign Wayland surfaces."
  (:generic window-title (window)
   "Return the human-readable title of WINDOW.")
  (:generic window-geometry (window)
   "Return (VALUES X Y WIDTH HEIGHT) for WINDOW.")
  (:generic window-activity (window)
   "Return the Activity/workspace symbol WINDOW belongs to.")
  (:generic window-close-request (window engine)
   "Politely request WINDOW to close.")
  (:generic window-render-content (window engine)
   "Re-render WINDOW's native content if dirty and upload to GPU.")
  (:generic window-handle-key (window engine keycode keysym modifiers state)
   "Deliver a keyboard event to WINDOW. Returns T if consumed.")
  (:generic window-handle-click (window engine screen-x screen-y button)
   "Deliver a pointer click at screen coordinates to WINDOW. Returns hit box or T if consumed.")
  (:generic window-handle-pointer-button (window engine sx sy button state mods)
   "Dispatch a raw button sequence. A second return value requests capture of that target.")
  (:generic window-handle-pointer-motion (window engine sx sy)
   "Dispatch motion in screen coordinates.")
  (:generic window-handle-hover (window engine screen-x screen-y)
   "Deliver pointer motion to WINDOW for presentation hover feedback.")
  (:generic window-handle-scroll (window engine dx dy discrete)
   "Deliver pointer scroll axis deltas to WINDOW. Returns T if consumed."))

(define-protocol application-protocol
  "Minimal Genera-style application protocol hosted inside a NATIVE-LISP-WINDOW."
  (:generic app-title (app)
   "Return the title displayed in the native window header.")
  (:generic app-render (app pane)
   "Draw APP's interface into PANE using the pane toolkit primitives.")
  (:generic app-handle-key (app window engine keycode keysym modifiers state)
   "Handle a key press when WINDOW is focused. Return T if consumed.")
  (:generic app-handle-click (app window engine hit-box)
   "Handle a click on HIT-BOX inside WINDOW.")
  (:generic app-handle-scroll (app window engine dx dy discrete)
   "Handle pointer scroll events inside WINDOW. Return T if consumed."))

(defgeneric app-pointer-button (app window engine sx sy button state mods))
(defgeneric app-pointer-motion (app window engine sx sy))
(defgeneric app-wants-keyboard-grab-p (app))
(defgeneric app-capturing-chords-p (app))
(defgeneric app-repeat-target (app))
(defgeneric app-repeatable-key-p (app keysym mods))
(defgeneric app-content-uploaded (app))
(defgeneric app-window-closing (app window))
(defmethod app-wants-keyboard-grab-p (app) nil)
(defmethod app-capturing-chords-p (app) nil)
(defmethod app-repeat-target (app) app)
(defmethod app-repeatable-key-p (app ks mods)
  (and (not (logtest mods #x4c))
       (or (<= #x20 ks #x7e) (member ks '(#xff08 #xffff #xff51 #xff52 #xff53 #xff54)))))
(defmethod app-content-uploaded (app) nil)
(defmethod app-window-closing (app window) nil)

;;; ---------------------------------------------------------------------------
;;; Unified CLOS Window Hierarchy
;;; ---------------------------------------------------------------------------

(defclass desktop-window-base ()
  ((entry :initarg :entry :reader window-entry)))

(defmethod window-title ((w desktop-window-base))
  (surface-entry-title (window-entry w)))

(defmethod window-geometry ((w desktop-window-base))
  (let ((e (window-entry w)))
    (values (surface-entry-x e) (surface-entry-y e)
            (surface-entry-width e) (surface-entry-height e))))

(defmethod window-activity ((w desktop-window-base))
  (surface-entry-activity (window-entry w)))

(defclass foreign-wayland-window (desktop-window-base) ())

(defmethod window-close-request ((w foreign-wayland-window) engine)
  (backend-close-surface (engine-backend engine) (surface-entry-id (window-entry w))))

(defmethod window-render-content ((w foreign-wayland-window) engine)
  (declare (ignore w engine))
  nil)

(defmethod window-handle-key ((w foreign-wayland-window) engine kc ks mods st)
  (declare (ignore w engine kc ks mods st))
  nil)

(defmethod window-handle-click ((w foreign-wayland-window) engine sx sy btn)
  (declare (ignore w engine sx sy btn))
  nil)

(defmethod window-handle-hover ((w foreign-wayland-window) engine sx sy)
  (declare (ignore w engine sx sy))
  nil)

(defmethod window-handle-scroll ((w foreign-wayland-window) engine dx dy discrete)
  (declare (ignore w engine dx dy discrete))
  nil)

(defun normalize-scroll-steps (dy discrete)
  "Normalize Wayland pointer-axis DY / DISCRETE (handling both raw wlroots value120
multiples of 120 and unit detents, plus smooth touchpad deltas) into integer wheel steps."
  (cond
    ((/= discrete 0)
     (if (>= (abs discrete) 60)
         (let ((q (truncate discrete 120)))
           (if (zerop q) (if (plusp discrete) 1 -1) q))
         discrete))
    ((> dy 0.0f0) 1)
    ((< dy 0.0f0) -1)
    (t 0)))

(defun native-window-scroll-by (win delta)
  "Adjust WIN's scroll offset by DELTA, clamped to [0, MAX-SCROLL], and mark dirty."
  (let* ((max-s (max 0 (%native-window-max-scroll win)))
         (cur (native-window-scroll-offset win))
         (next (max 0 (if (> max-s 0) (min max-s (+ cur delta)) (+ cur delta)))))
    (setf (native-window-scroll-offset win) next
          (native-window-dirty-p win) t)
    next))

(defmethod app-handle-scroll (app win engine dx dy discrete)
  "Default scroll handler for native applications: adjusts NATIVE-WINDOW-SCROLL-OFFSET."
  (declare (ignore app engine dx))
  (let ((steps (normalize-scroll-steps dy discrete)))
    (when (/= steps 0)
      (native-window-scroll-by win steps)
      t)))

;;; ---------------------------------------------------------------------------
;;; Native Lisp Window (First-Class Peer to Foreign Wayland Surfaces!)
;;; ---------------------------------------------------------------------------

(defclass native-lisp-window (desktop-window-base)
  ((app           :initarg :app :accessor native-window-app)
   (canvas        :initform nil :accessor native-window-canvas)
   (tex-w         :initform 0 :accessor %native-window-tex-w)
   (tex-h         :initform 0 :accessor %native-window-tex-h)
   (scale-fp      :initform 65536 :accessor %native-window-scale-fp)
   (hit-boxes     :initform nil :accessor native-window-hit-boxes)
   (hovered-box   :initform nil :accessor %native-window-hovered-box)
   (scroll-offset :initform 0 :accessor native-window-scroll-offset)
   (max-scroll    :initform 0 :accessor %native-window-max-scroll)
   (dirty-p       :initform t :accessor native-window-dirty-p)
   ;; When dirty, NIL means the entire backing store. Otherwise these are
   ;; half-open content coordinates, independent of the window's screen position.
   (damage :initform nil :accessor window-damage)
   (painted-theme :initform nil :accessor window-painted-theme)
   ;; Phase A GPU shader-drawn UI backing (NIL | :TIER0-SHARED | :EGL)
   (gpu-dl        :initform nil :accessor %native-window-gpu-dl)
   (gpu-target-id :initform 0   :accessor %native-window-gpu-target-id)
   (gpu-mode      :initform nil :accessor %native-window-gpu-mode)
   (gpu-ptr-x     :initform -10000.0f0 :type single-float :accessor %native-window-gpu-ptr-x)
   (gpu-ptr-y     :initform -10000.0f0 :type single-float :accessor %native-window-gpu-ptr-y)
   (gpu-profile   :initform nil :accessor %native-window-gpu-profile)
   ;; Per-window fault isolation state (0 B steady-state when healthy)
   (fault-count           :initform 0   :accessor native-window-fault-count)
   (input-fault-streak    :initform 0   :accessor %native-window-input-fault-streak)
   (motion-cooldown-until :initform 0   :accessor %native-window-motion-cooldown-until)
   (render-faulted-p      :initform nil :accessor native-window-render-faulted-p)
   (last-fault-message    :initform nil :accessor native-window-last-fault-message)))

(setf (documentation #'native-window-fault-count 'function)
      "Return the cumulative number of isolated input/render faults recorded on this NATIVE-LISP-WINDOW."
      (documentation #'native-window-render-faulted-p 'function)
      "Return T when this NATIVE-LISP-WINDOW is quarantined from automatic repaints after a render fault."
      (documentation #'native-window-last-fault-message 'function)
      "Return the most recent isolated fault message recorded on this NATIVE-LISP-WINDOW, or NIL.")

(defun reset-native-window-faults (win &key clear-count-p)
  "Clear render quarantine and high-frequency input cooldown on NATIVE-LISP-WINDOW WIN.
When CLEAR-COUNT-P is true, also resets NATIVE-WINDOW-FAULT-COUNT to 0."
  (when (typep win 'native-lisp-window)
    (setf (%native-window-input-fault-streak win) 0
          (%native-window-motion-cooldown-until win) 0
          (native-window-render-faulted-p win) nil
          (native-window-last-fault-message win) nil)
    (when clear-count-p
      (setf (native-window-fault-count win) 0)))
  win)

(defun native-window-motion-throttled-p (win &optional now)
  "Return T when high-frequency pointer/hover dispatch to WIN is temporarily throttled after a fault (0 B)."
  (when (typep win 'native-lisp-window)
    (let ((until (%native-window-motion-cooldown-until win)))
      (and (plusp until)
           (< (or now (get-internal-real-time)) until)))))

(defun note-native-window-input-fault (win message &key motion-p)
  "Record an isolated input fault on WIN and engage bounded motion backoff when appropriate."
  (when (typep win 'native-lisp-window)
    (incf (native-window-fault-count win))
    (setf (native-window-last-fault-message win) message)
    (let ((streak (incf (%native-window-input-fault-streak win))))
      (when (or motion-p (>= streak 3))
        (let* ((secs (min 5 (ash 1 (min 2 (max 0 (1- streak))))))
               (until (+ (get-internal-real-time)
                         (* secs internal-time-units-per-second))))
          (setf (%native-window-motion-cooldown-until win) until)))))
  win)

(defun note-native-window-input-ok (win)
  "Clear any consecutive input-fault streak on WIN after a clean callback (0 B when healthy)."
  (when (and (typep win 'native-lisp-window)
             (not (zerop (%native-window-input-fault-streak win))))
    (setf (%native-window-input-fault-streak win) 0
          (%native-window-motion-cooldown-until win) 0))
  nil)

(defun note-native-window-render-fault (win message)
  "Record an isolated render fault on WIN and quarantine automatic repaints until reload or force."
  (when (typep win 'native-lisp-window)
    (incf (native-window-fault-count win))
    (setf (native-window-last-fault-message win) message
          (native-window-render-faulted-p win) t))
  win)

(defmethod (setf native-window-dirty-p) :after (value (win native-lisp-window))
  (declare (ignore value))
  ;; Existing callers that set the dirty bit request a complete repaint.
  (setf (window-damage win) nil))

(defun invalidate-content-rect (win left top right bottom)
  (when (and (< left right) (< top bottom))
    (let ((old (window-damage win)))
      (cond (old
             (destructuring-bind (x0 y0 x1 y1) old
               (setf (window-damage win)
                     (list (min x0 left) (min y0 top) (max x1 right) (max y1 bottom)))))
            ((not (native-window-dirty-p win))
             (setf (native-window-dirty-p win) t
                   (window-damage win) (list left top right bottom)))))))

(defun make-native-lisp-window (engine app &key title (app-id "generix")
                                                (activity (engine-active-activity engine)))
  "Create a first-class tileable NATIVE-LISP-WINDOW hosting APP."
  (let* ((win (make-instance 'native-lisp-window :app app))
         (resolved-title (or title (app-title app)))
         (entry (engine-register-native-window engine resolved-title
                                               :app-id app-id
                                               :activity activity
                                               :peer win)))
    (setf (slot-value win 'entry) entry)
    win))

(defun native-window-live-p (win)
  "Return T iff WIN is a currently open NATIVE-LISP-WINDOW whose SURFACE-ENTRY slot
has NOT been closed or recycled by another window (foreign or native)."
  (and (typep win 'native-lisp-window)
       (let ((entry (window-entry win)))
         (and (typep entry 'surface-entry)
              (surface-entry-active-p entry)
              (eq (surface-entry-kind entry) :native)
              (eq (surface-entry-peer entry) win)))))

(defvar *on-native-window-destroyed* nil
  "Optional callback (FUNCTION (WIN ENGINE)) invoked by DESTROY-NATIVE-LISP-WINDOW.")

(defun destroy-native-lisp-window (win engine)
  (app-window-closing (native-window-app win) win)
  (let ((entry (window-entry win)))
    (when (and entry (eq (surface-entry-peer entry) win))
      (surface-entry-clear-gpu-quads entry)
      (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
        (ignore-errors (backend-destroy-texture (engine-backend engine)
                                                (surface-entry-texture-id entry)))
        (setf (surface-entry-texture-id entry) +hal-handle-null+))
      (engine-unregister-window engine (surface-entry-id entry)))
    (when (native-window-canvas win)
      (generix.canvas::attach-canvas-gpu-dl (native-window-canvas win) nil)
      (destroy-rgba-canvas (native-window-canvas win))
      (setf (native-window-canvas win) nil))
    (when (plusp (%native-window-gpu-target-id win))
      (ignore-errors (generix.shader-hal:egl-shader-target-destroy (%native-window-gpu-target-id win)))
      (setf (%native-window-gpu-target-id win) 0))
    (when (%native-window-gpu-dl win)
      (ignore-errors (generix.gpu-ui:gpu-dl-destroy (%native-window-gpu-dl win)))
      (setf (%native-window-gpu-dl win) nil))
    (setf (%native-window-gpu-mode win) nil)
    (setf (native-window-hit-boxes win) nil
          (%native-window-hovered-box win) nil)
    (when *on-native-window-destroyed*
      (funcall *on-native-window-destroyed* win engine))))

(defun %output-scale-fp-for-id (engine oid)
  "Look up active output OID's clamped 16.16 scale-fp (falling back to primary output), 0 B GC."
  (declare (type tier1-engine engine)
           (type (unsigned-byte 64) oid)
           (optimize (speed 3) (safety 1)))
  (let* ((outputs (engine-outputs engine))
         (n (engine-output-count engine))
         (primary-id (engine-output-id engine))
         (fallback +output-scale-fp-one+))
    (declare (type simple-vector outputs)
             (type fixnum n)
             (type (unsigned-byte 64) primary-id)
             (type (unsigned-byte 32) fallback))
    (dotimes (i n fallback)
      (let ((o (the output-entry (svref outputs i))))
        (when (output-entry-active-p o)
          (let* ((id (output-entry-id o))
                 (sfp (output-entry-scale-fp o))
                 (clamped (if (> sfp +output-scale-fp-one+) sfp +output-scale-fp-one+)))
            (declare (type (unsigned-byte 64) id)
                     (type (unsigned-byte 32) sfp clamped))
            (when (and (not (zerop oid)) (= id oid))
              (return-from %output-scale-fp-for-id clamped))
            (when (= id primary-id)
              (setf fallback clamped))))))))

(defun %ensure-native-backing (win engine)
  (let* ((entry (window-entry win))
         (w (max 64 (surface-entry-width entry)))
         (h (max 64 (surface-entry-height entry)))
         (scale-fp (%output-scale-fp-for-id engine (surface-entry-output-id entry)))
         (backend (engine-backend engine))
         (want-mode (cond
                      ((not generix.gpu-ui:*gpu-ui-enabled-p*) nil)
                      ((generix.gpu-ui:gpu-ui-tier0-available-p backend) :tier0-shared)
                      ((generix.gpu-ui:gpu-ui-available-p backend) :egl)
                      (t nil)))
         (have-mode (%native-window-gpu-mode win)))
    (when (or (null (native-window-canvas win))
              (/= w (%native-window-tex-w win))
              (/= h (%native-window-tex-h win))
              (/= scale-fp (%native-window-scale-fp win))
              (not (eq want-mode have-mode)))
      (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
        (backend-destroy-texture backend (surface-entry-texture-id entry))
        (setf (surface-entry-texture-id entry) +hal-handle-null+))
      (when (plusp (%native-window-gpu-target-id win))
        (ignore-errors (generix.shader-hal:egl-shader-target-destroy (%native-window-gpu-target-id win)))
        (setf (%native-window-gpu-target-id win) 0))
      (when (%native-window-gpu-dl win)
        (ignore-errors (generix.gpu-ui:gpu-dl-destroy (%native-window-gpu-dl win)))
        (setf (%native-window-gpu-dl win) nil))
      (setf (%native-window-gpu-mode win) nil)
      (when (native-window-canvas win)
        (generix.canvas::attach-canvas-gpu-dl (native-window-canvas win) nil)
        (destroy-rgba-canvas (native-window-canvas win)))
      (let* ((canvas (make-rgba-canvas w h :scale-fp scale-fp))
             (pw (canvas-pixel-width canvas))
             (ph (canvas-pixel-height canvas))
             (tex +hal-handle-null+))
        (case want-mode
          (:tier0-shared
           ;; Primary path: shared wlroots EGL context (zero second Mesa context, zero DMA-BUF!)
           (let ((t0-tex (generix.shader-hal:hal-shader-target-create backend pw ph))
                 (dl (generix.gpu-ui:make-gpu-display-list)))
             (if (and dl t0-tex (plusp t0-tex))
                 (progn
                   (setf tex t0-tex
                         (%native-window-gpu-dl win) dl
                         (%native-window-gpu-mode win) :tier0-shared)
                   (generix.canvas::attach-canvas-gpu-dl canvas dl))
                 (progn
                   (when (and t0-tex (plusp t0-tex))
                     (ignore-errors (backend-destroy-texture backend t0-tex)))
                   (when dl (ignore-errors (generix.gpu-ui:gpu-dl-destroy dl)))))))
          (:egl
           ;; Fallback path: standalone glisp/egl offscreen FBO + readback (Pixman / mock / parity)
           (let ((dl (generix.gpu-ui:make-gpu-display-list))
                 (tid (generix.shader-hal:egl-shader-target-create pw ph :filter :nearest)))
             (if (and dl tid (plusp tid))
                 (progn
                   (setf (%native-window-gpu-dl win) dl
                         (%native-window-gpu-target-id win) tid
                         (%native-window-gpu-mode win) :egl)
                   (generix.canvas::attach-canvas-gpu-dl canvas dl))
                 (progn
                   (when (and tid (plusp tid))
                     (ignore-errors (generix.shader-hal:egl-shader-target-destroy tid)))
                   (when dl (ignore-errors (generix.gpu-ui:gpu-dl-destroy dl))))))))
        (when (= tex +hal-handle-null+)
          (setf tex (backend-create-texture backend pw ph)))
        (setf (native-window-canvas win) canvas
              (surface-entry-texture-id entry) tex
              (%native-window-tex-w win) w
              (%native-window-tex-h win) h
              (%native-window-scale-fp win) scale-fp
              (native-window-dirty-p win) t)))))

(defun native-window-hit-test (win sx sy)
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b (native-window-hit-boxes win))
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from native-window-hit-test b)))
    nil))

;;; ---------------------------------------------------------------------------
;;; Minimal Reusable Pane Toolkit (No manual pixel arithmetic inside apps!)
;;; ---------------------------------------------------------------------------

(defstruct pane-ctx
  (window nil)
  (engine nil)
  (canvas nil)
  (screen-x 0 :type fixnum)
  (screen-y 0 :type fixnum)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (content-x 6 :type fixnum)
  (content-y 31 :type fixnum)
  (content-w 0 :type fixnum)
  (content-h 0 :type fixnum)
  (pad 12 :type fixnum)
  (cursor-y 0 :type fixnum)
  (hovered-obj nil)
  (hovered-label nil)
  (boxes nil :type list))

(defgeneric %app-covers-pane-p (app theme)
  (:documentation "True only when APP overwrites the complete pane under THEME before drawing content.")
  (:method (app theme) nil))

(defun pane-begin (win engine &key bg-rgba (clear-p t))
  "Prepare WIN's pane. Clear the clip to BG-RGBA or the theme background unless CLEAR-P is NIL."
  (let* ((canvas (native-window-canvas win))
         (entry (window-entry win))
         (w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (hb (%native-window-hovered-box win)))
    (when clear-p (canvas-clear canvas (or bg-rgba (bevel-ramp-base cr))))
    (make-pane-ctx :window win
                   :engine engine
                   :canvas canvas
                   :screen-x (surface-entry-x entry)
                   :screen-y (surface-entry-y entry)
                   :width w
                   :height h
                   :content-x 6
                   :content-y 31
                   :content-w (max 20 (- w 12))
                   :content-h (max 20 (- h 37))
                   :pad 12
                   :cursor-y 36
                   :hovered-obj (and hb (presentation-box-object hb))
                   :hovered-label (and hb (presentation-box-label hb)))))

(defun pane-end (pane)
  (setf (native-window-hit-boxes (pane-ctx-window pane))
        (nreverse (pane-ctx-boxes pane)))
  pane)

(defun %pane-record-box (pane lx ly bw bh obj ptype label &optional action-fn)
  (push (make-presentation-box :x (+ (pane-ctx-screen-x pane) lx)
                               :y (+ (pane-ctx-screen-y pane) ly)
                               :w bw :h bh
                               :object obj :ptype ptype
                               :label label :action-fn action-fn)
        (pane-ctx-boxes pane)))

(defun pane-record-box (pane lx ly bw bh obj ptype label &optional action-fn)
  "Public helper for custom native pane rows to register a clickable presentation hit-box."
  (%pane-record-box pane lx ly bw bh obj ptype label action-fn))

(defun pane-header (pane title &key badge bg-rgba accent-rgba)
  "Draw the unified 5px Motif chiseled window frame + 24px titlebar via THEME-PROTOCOL."
  (declare (ignore bg-rgba accent-rgba))
  (let* ((c (pane-ctx-canvas pane))
         (w (pane-ctx-width pane))
         (h (pane-ctx-height pane))
         (win (pane-ctx-window pane))
         (eng (pane-ctx-engine pane))
         (entry (window-entry win))
         (sid (surface-entry-id entry))
         (foc-p (= sid (engine-focused-surface-id eng)))
         (hl-p (= sid (engine-highlighted-surface-id eng)))
         (th (active-theme)))
    (multiple-value-bind (cx cy cw ch menu-r title-r float-r close-r)
        (draw-window-frame th c w h title
                           :focused-p foc-p
                           :hovered-p hl-p
                           :badge badge
                           :floating-p (surface-entry-floating-p entry))
      (declare (ignore title-r))
      (setf (pane-ctx-content-x pane) cx
            (pane-ctx-content-y pane) cy
            (pane-ctx-content-w pane) cw
            (pane-ctx-content-h pane) ch
            (pane-ctx-pad pane) (+ cx 6)
            (pane-ctx-cursor-y pane) (+ cy 5))
      ;; The session owns the transient action menu for this window.
      (when (and (> (third menu-r) 0) (> (fourth menu-r) 0))
        (%pane-record-box pane (first menu-r) (second menu-r) (third menu-r) (fourth menu-r)
                          entry 'desktop-window "[MENU]"
                          (lambda (hh e)
                            (declare (ignore hh e))
                            (invoke-command 'generix.session::open-window-menu entry))))
      ;; Float / Tile toggle gadget (`[]`)
      (when (and (> (third float-r) 0) (> (fourth float-r) 0))
        (%pane-record-box pane (first float-r) (second float-r) (third float-r) (fourth float-r)
                          entry 'desktop-window "[FLOAT]"
                          (lambda (hh e)
                            (declare (ignore hh e))
                            (invoke-command 'toggle-floating entry))))
      ;; Close gadget (`x`)
      (when (and (> (third close-r) 0) (> (fourth close-r) 0))
        (%pane-record-box pane (first close-r) (second close-r) (third close-r) (fourth close-r)
                          win 'presentation-object "[CLOSE]"
                          (lambda (hh e)
                            (declare (ignore hh))
                            (window-close-request win e)))))))

(defun pane-divider (pane &optional rgba)
  (declare (ignore rgba))
  (let* ((y (pane-ctx-cursor-y pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (cx (pane-ctx-content-x pane))
         (cw (pane-ctx-content-w pane)))
    (if (litho-theme-p th)
        (canvas-fill-rect (pane-ctx-canvas pane) (+ cx 2) y (max 4 (- cw 4)) 1
                          (theme-rule-muted th))
        (canvas-draw-groove (pane-ctx-canvas pane) (+ cx 2) y (max 4 (- cw 4))
                            :orientation :horizontal
                            :hi-rgba (bevel-ramp-hi cr)
                            :lo-rgba (bevel-ramp-lo cr)))
    (incf (pane-ctx-cursor-y pane) 7)))

(defun pane-text-line (pane text &key color (scale 1) (indent 0) (font :ui))
  (let* ((y (pane-ctx-cursor-y pane))
         (x (+ (pane-ctx-pad pane) indent))
         (avail (- (+ (pane-ctx-content-x pane) (pane-ctx-content-w pane)) x 6))
         (max-ch (max 10 (truncate avail (if (>= scale 2) 9 7))))
         (cr (theme-chrome-ramp (active-theme)))
         (col (or color (bevel-ramp-fg cr))))
    (when (< y (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 14))
      (canvas-draw-text (pane-ctx-canvas pane)
                        (truncate-text text max-ch)
                        x y col :scale scale :font font)
      (incf (pane-ctx-cursor-y pane) (if (>= scale 2) 22 17)))))

(defun pane-pill (pane label obj ptype &key border-rgba bg-rgba fg-rgba (indent 0) action-fn (font :mono))
  "Draw a full-row tactile Motif raised-bevel presentation button and advance cursor-y."
  (declare (ignore border-rgba bg-rgba fg-rgba))
  (let* ((y (pane-ctx-cursor-y pane))
         (x (+ (pane-ctx-pad pane) indent))
         (max-w (- (+ (pane-ctx-content-x pane) (pane-ctx-content-w pane)) x 6))
         (limit-y (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 22))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th)))
    (when (< y limit-y)
      (let* ((hl (or (and obj (eq obj (pane-ctx-hovered-obj pane)))
                     (equal label (pane-ctx-hovered-label pane))))
             (tlbl (truncate-text label (max 12 (truncate (- max-w 16) 7))))
             (bw (min max-w (+ (measure-text tlbl :font font) 18)))
             (ramp (if hl ar cr)))
        (if (litho-theme-p th)
            (let* ((c (pane-ctx-canvas pane))
                   (lift-p (and hl (> bw 5)))
                   (fw (if lift-p (- bw 2) bw))
                   (fh (if lift-p 20 22))
                   (bg (if hl
                           (if (theme-well-light-p th) (theme-well-base th) (theme-surface-2 th))
                           (theme-surface-2 th)))
                   (border (if hl (theme-hairline th) (theme-rule-muted th)))
                   (fg (bevel-ramp-fg cr))
                   (accent (theme-presentation-accent th ptype)))
              (when lift-p
                (let ((sh (theme-shadow-rgba th)))
                  (canvas-fill-rect c (+ x fw) (+ y 2) 2 20 sh)
                  (canvas-fill-rect c (+ x 2) (+ y fh) (- bw 2) 2 sh)))
              (canvas-fill-rect c x y fw fh bg)
              (canvas-stroke-rect c x y fw fh 1 border)
              (when (> fw 5)
                (canvas-fill-rect c (+ x 1) (+ y 1) 3 (- fh 2) accent))
              (canvas-draw-text c tlbl (+ x 9) (+ y (if lift-p 3 4)) fg :font font))
            (progn
              (canvas-fill-bevel-rect (pane-ctx-canvas pane) x y bw 22
                                      (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                      :bevel 2 :sunken-p hl)
              (canvas-draw-text (pane-ctx-canvas pane) tlbl (+ x 9) (+ y 4)
                                (bevel-ramp-fg ramp) :font font)))
        (%pane-record-box pane x y bw 22 obj ptype label action-fn)
        (incf (pane-ctx-cursor-y pane) 26)))))

(defun pane-pill-row (pane specs &key (indent 0) (font :ui) wrap-p)
  "Draw a horizontal row of Motif beveled buttons (wrapping to next line when WRAP-P is T)."
  (let* ((y (pane-ctx-cursor-y pane))
         (start-x (+ (pane-ctx-pad pane) indent))
         (x start-x)
         (limit (- (+ (pane-ctx-content-x pane) (pane-ctx-content-w pane)) 22))
         (limit-y (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 22))
         (th (active-theme))
         (litho-p (litho-theme-p th))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th)))
    (when (< y limit-y)
      (dolist (spec specs)
        (destructuring-bind (label obj ptype border-rgba &optional action-fn) spec
          (let* ((hl (or (and obj (eq obj (pane-ctx-hovered-obj pane)))
                         (equal label (pane-ctx-hovered-label pane))))
                 (active-tab-p (and (integerp border-rgba)
                                    (member border-rgba '(#x7DCFFFFF #xBB9AF7FF #x9ECE6AFF))))
                 (active (or active-tab-p hl))
                 (ramp (cond (hl ar) (active-tab-p ar) (t cr)))
                 (bw (+ (measure-text label :font font) 16)))
            (when (and wrap-p (> x start-x) (>= (+ x bw) limit))
              (setf x start-x)
              (incf y 25))
            (when (and (< (+ x bw) limit) (< y limit-y))
              (if litho-p
                  (let* ((c (pane-ctx-canvas pane))
                         (lift-p (and hl (not active-tab-p) (> bw 5)))
                         (fw (if lift-p (- bw 2) bw))
                         (fh (if lift-p 20 22))
                         (bg (cond (active-tab-p
                                    (if (theme-well-light-p th) (theme-hairline th) (theme-surface-2 th)))
                                   (hl (if (theme-well-light-p th) (theme-well-base th) (theme-surface-2 th)))
                                   (t (theme-surface-2 th))))
                         (border (if active (theme-hairline th) (theme-rule-muted th)))
                         (fg (cond (active-tab-p
                                    (if (theme-well-light-p th) (theme-surface-2 th) (theme-well-fg th)))
                                   (t (bevel-ramp-fg cr))))
                         (accent (theme-presentation-accent th ptype)))
                    (when lift-p
                      (let ((sh (theme-shadow-rgba th)))
                        (canvas-fill-rect c (+ x fw) (+ y 2) 2 20 sh)
                        (canvas-fill-rect c (+ x 2) (+ y fh) (- bw 2) 2 sh)))
                    (canvas-fill-rect c x y fw fh bg)
                    (canvas-stroke-rect c x y fw fh 1 border)
                    (when (> fw 5)
                      (canvas-fill-rect c (+ x 1) (+ y 1) 3 (- fh 2) accent))
                    (when (and active-tab-p (> fw 5))
                      (canvas-fill-rect c (+ x 4) (+ y fh -3) (- fw 5) 2 (theme-signal-accent th)))
                    (canvas-draw-text c label (+ x 9) (+ y (if lift-p 3 4)) fg :font font))
                  (progn
                    (canvas-fill-bevel-rect (pane-ctx-canvas pane) x y bw 22
                                            (if active (bevel-ramp-base ramp) (bevel-ramp-base cr))
                                            (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                            :bevel 2 :sunken-p hl)
                    (canvas-draw-text (pane-ctx-canvas pane) label (+ x 8) (+ y 4)
                                      (bevel-ramp-fg ramp) :font font)))
              (%pane-record-box pane x y bw 22 obj ptype label action-fn)
              (incf x (+ bw 5))))))
      (setf (pane-ctx-cursor-y pane) (+ y 27)))))

(defun pane-input-box (pane prompt text &key focused-p action-fn)
  "Draw an authentic Motif sunken data input well with active focus highlight."
  (let* ((y (pane-ctx-cursor-y pane))
         (x (pane-ctx-pad pane))
         (bw (- (+ (pane-ctx-content-x pane) (pane-ctx-content-w pane)) x 6))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (full (format nil "~A~A~A" prompt text (if focused-p "_" ""))))
    (if (litho-theme-p th)
        (let ((c (pane-ctx-canvas pane)))
          (canvas-fill-rect c x y bw 26 (theme-well-base th))
          (canvas-stroke-rect c x y bw 26 (if focused-p 2 1)
                              (if focused-p (theme-signal-accent th) (theme-hairline th))))
        (progn
          (canvas-fill-bevel-rect (pane-ctx-canvas pane) x y bw 26
                                  (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                  :bevel 2 :sunken-p t)
          (when focused-p
            (canvas-stroke-rect (pane-ctx-canvas pane) (1- x) (1- y) (+ bw 2) 28 1 (bevel-ramp-base ar)))))
    (canvas-draw-text (pane-ctx-canvas pane)
                      (truncate-text full (max 16 (truncate (- bw 14) 8)))
                      (+ x 8) (+ y 6) (theme-well-fg th) :font :mono)
    (%pane-record-box pane x y bw 26 :prompt 'presentation-object "[PROMPT]" action-fn)
    (incf (pane-ctx-cursor-y pane) 32)))

(defun pane-draw-scrollbar (pane x y w h total visible offset)
  "Render an interactive scrollbar (sleek arrowless 8px track under Litho; Motif recessed with arrows otherwise)."
  (let* ((win (pane-ctx-window pane))
         (th (active-theme))
         (litho-p (litho-theme-p th))
         (cr (theme-chrome-ramp th))
         (tot (max 1 total))
         (vis (max 1 (min tot visible)))
         (max-off (max 0 (- tot vis)))
         (clamped-off (max 0 (min max-off offset))))
    (setf (%native-window-max-scroll win) max-off)
    (when (/= (native-window-scroll-offset win) clamped-off)
      (setf (native-window-scroll-offset win) clamped-off))
    (if litho-p
        (when (and (>= w 6) (>= h 20))
          (let* ((c (pane-ctx-canvas pane))
                 (denom (max 1 max-off))
                 (thumb-h (max 14 (min h (truncate (* h vis) tot))))
                 (thumb-y (+ y (if (<= tot vis)
                                   0
                                   (truncate (* (- h thumb-h) clamped-off) denom))))
                 (page-step (max 1 (- vis 2)))
                 (ho (pane-ctx-hovered-obj pane))
                 (hovered-p (or (eq ho :scroll-thumb) (eq ho :scroll-page-up) (eq ho :scroll-page-down)))
                 (rule (theme-rule-muted th))
                 (thumb-col (if hovered-p (theme-hairline th) rule))
                 (thumb-x (+ x 2))
                 (thumb-w (max 2 (- w 4)))
                 (ty (max (+ y 2) thumb-y))
                 (ty2 (min (+ y h -2) (+ thumb-y thumb-h)))
                 (draw-h (max 4 (- ty2 ty))))
            ;; Sleek flat arrowless track + 1px inner rule-muted edge + 2px-inset rectangular thumb
            (canvas-fill-rect c x y w h (theme-surface-0 th))
            (canvas-fill-rect c x y 1 h rule)
            (canvas-fill-rect c thumb-x ty thumb-w draw-h thumb-col)
            ;; Track above thumb -> page up
            (when (> thumb-y y)
              (%pane-record-box pane x y w (- thumb-y y)
                                :scroll-page-up 'presentation-object "[PAGE-UP]"
                                (lambda (hh e)
                                  (declare (ignore hh e))
                                  (native-window-scroll-by win (- page-step)))))
            ;; Thumb itself -> informative hit-box
            (%pane-record-box pane x thumb-y w thumb-h
                              :scroll-thumb 'presentation-object "[SCROLL]"
                              (lambda (hh e) (declare (ignore hh e)) nil))
            ;; Track below thumb -> page down
            (let ((below-y (+ thumb-y thumb-h))
                  (track-end (+ y h)))
              (when (< below-y track-end)
                (%pane-record-box pane x below-y w (- track-end below-y)
                                  :scroll-page-down 'presentation-object "[PAGE-DOWN]"
                                  (lambda (hh e)
                                    (declare (ignore hh e))
                                    (native-window-scroll-by win page-step)))))))
        (when (and (>= w 10) (>= h 36))
          (let* ((btn-h (min 14 (truncate (- h 12) 2)))
                 (top-y (+ y 2))
                 (bot-y (- (+ y h) btn-h 2))
                 (track-y (+ top-y btn-h 2))
                 (track-h (max 8 (- bot-y track-y 2)))
                 (denom (max 1 max-off))
                 (thumb-h (max 14 (min track-h (truncate (* track-h vis) tot))))
                 (thumb-y (+ track-y (if (<= tot vis)
                                         0
                                         (truncate (* (- track-h thumb-h) clamped-off) denom))))
                 (page-step (max 1 (- vis 2))))
            (canvas-draw-scrollbar (pane-ctx-canvas pane) x y w h tot vis clamped-off
                                   (bevel-ramp-base cr) (bevel-ramp-hi cr)
                                   (bevel-ramp-lo cr) (bevel-ramp-sel cr)
                                   (bevel-ramp-fg cr))
            ;; Up arrow button
            (%pane-record-box pane x y w (+ btn-h 4) :scroll-up 'presentation-object "[SCROLL-UP]"
                              (lambda (hh e)
                                (declare (ignore hh e))
                                (native-window-scroll-by win -2)))
            ;; Track above thumb -> page up
            (when (> thumb-y track-y)
              (%pane-record-box pane x track-y w (- thumb-y track-y)
                                :scroll-page-up 'presentation-object "[PAGE-UP]"
                                (lambda (hh e)
                                  (declare (ignore hh e))
                                  (native-window-scroll-by win (- page-step)))))
            ;; Thumb itself -> informative hit-box
            (%pane-record-box pane x thumb-y w thumb-h
                              :scroll-thumb 'presentation-object
                              (format nil "[SCROLL ~D-~D/~D]" (1+ clamped-off) (min tot (+ clamped-off vis)) tot)
                              (lambda (hh e) (declare (ignore hh e)) nil))
            ;; Track below thumb -> page down
            (let ((below-y (+ thumb-y thumb-h))
                  (track-end (+ track-y track-h)))
              (when (< below-y track-end)
                (%pane-record-box pane x below-y w (- track-end below-y)
                                  :scroll-page-down 'presentation-object "[PAGE-DOWN]"
                                  (lambda (hh e)
                                    (declare (ignore hh e))
                                    (native-window-scroll-by win page-step)))))
            ;; Down arrow button
            (%pane-record-box pane x (- bot-y 2) w (+ btn-h 4) :scroll-down 'presentation-object "[SCROLL-DOWN]"
                              (lambda (hh e)
                                (declare (ignore hh e))
                                (native-window-scroll-by win 2))))))))

(defun pane-scroll-list (pane items render-item-fn &key (bottom-margin 10) (min-row-h 24))
  "Render scrollable ITEMS inside a recessed Motif well with an interactive proportional scrollbar."
  (let* ((win (pane-ctx-window pane))
         (start-y (pane-ctx-cursor-y pane))
         (end-y (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) bottom-margin))
         (list-h (max 36 (- end-y start-y)))
         (sb-w (if (litho-theme-p (active-theme)) 8 15))
         (sb-x (- (+ (pane-ctx-content-x pane) (pane-ctx-content-w pane)) sb-w 4))
         (total (length items))
         (max-s (max 0 (%native-window-max-scroll win)))
         (off (max 0 (min (max 0 (1- total))
                          (if (> max-s 0)
                              (min max-s (native-window-scroll-offset win))
                              (native-window-scroll-offset win)))))
         (visible (nthcdr (min off total) items))
         (shown 0))
    (dolist (item visible)
      (when (>= (pane-ctx-cursor-y pane) (- end-y min-row-h))
        (return))
      (funcall render-item-fn pane item)
      (incf shown))
    (when (and (> total 0) (>= list-h 40))
      (pane-draw-scrollbar pane sb-x start-y sb-w list-h total (max 1 shown) off))))

;;; ---------------------------------------------------------------------------
;;; Native Window Protocol Methods & Launch Helper
;;; ---------------------------------------------------------------------------

(defmethod window-close-request ((w native-lisp-window) engine)
  (destroy-native-lisp-window w engine))

(defun repaint-native-region (win engine canvas x y width height)
  (let ((dl (%native-window-gpu-dl win))
        (mode (%native-window-gpu-mode win)))
    (when (and dl mode)
      (let ((w (canvas-width canvas))
            (h (canvas-height canvas))
            (backend (engine-backend engine))
            (tex-id (surface-entry-texture-id (window-entry win))))
        (generix.gpu-ui:gpu-dl-reset dl)
        (with-canvas-clip (canvas 0 0 w h)
          (let* ((app (native-window-app win))
                 (pane (pane-begin win engine :clear-p (not (%app-covers-pane-p app (active-theme))))))
            (app-render app pane)
            (pane-end pane)))
        ;; The spotlight is baked into this window's texture, before the
        ;; final KMS pass. Keep its dynamic bindings local to the draw.
        (let* ((px (%native-window-gpu-ptr-x win))
               (py (%native-window-gpu-ptr-y win))
               (profile (%native-window-gpu-profile win))
               (generix.gpu-ui:*gpu-ui-pointer-style*
                 (getf profile :gpu-ui-pointer-style generix.gpu-ui:*gpu-ui-pointer-style*))
               (generix.gpu-ui:*gpu-ui-pointer-diameter*
                 (getf profile :gpu-ui-pointer-diameter generix.gpu-ui:*gpu-ui-pointer-diameter*))
               (generix.gpu-ui:*gpu-ui-pointer-intensity*
                 (getf profile :gpu-ui-pointer-intensity generix.gpu-ui:*gpu-ui-pointer-intensity*)))
          (ecase mode
            (:tier0-shared
             (generix.gpu-ui:gpu-dl-flush-to-hal dl backend tex-id :clear-p t
                                                 :pointer-x px :pointer-y py))
            (:egl
             (let ((tid (%native-window-gpu-target-id win)))
               (when (plusp tid)
                 (generix.gpu-ui:gpu-dl-flush-to-target dl tid :pointer-x px :pointer-y py)
                 (when (generix.shader-hal:egl-shader-readback-to-canvas tid canvas)
                   (backend-upload-texture backend tex-id
                                           0 0 (canvas-pixel-width canvas) (canvas-pixel-height canvas)
                                           (canvas-sap canvas) (canvas-stride canvas)))))))))
      (app-content-uploaded (native-window-app win))
      (engine-mark-dirty engine)
      (return-from repaint-native-region nil)))
  (with-canvas-clip (canvas x y width height)
    (let* ((app (native-window-app win))
           (pane (pane-begin win engine :clear-p (not (%app-covers-pane-p app (active-theme))))))
      (app-render app pane)
      (pane-end pane)))
  (let* ((sfp (canvas-scale-fp canvas))
         (pw (canvas-pixel-width canvas))
         (ph (canvas-pixel-height canvas))
         (stride (canvas-stride canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (px (if hi-p (max 0 (min pw (canvas-scale-px x sfp))) x))
         (py (if hi-p (max 0 (min ph (canvas-scale-px y sfp))) y))
         (px1 (if hi-p (max px (min pw (canvas-scale-px (+ x width) sfp))) (+ x width)))
         (py1 (if hi-p (max py (min ph (canvas-scale-px (+ y height) sfp))) (+ y height)))
         (upw (- px1 px))
         (uph (- py1 py)))
    (when (and (plusp upw) (plusp uph))
      ;; HAL x/y address the destination only. Each source row starts at
      ;; sub-sap + row*stride, including when the rectangle is a single column.
      (backend-upload-texture (engine-backend engine) (surface-entry-texture-id (window-entry win))
                              px py upw uph
                              (sb-sys:sap+ (canvas-sap canvas) (+ (* py stride) (* 4 px))) stride)))
  (app-content-uploaded (native-window-app win))
  (engine-mark-dirty engine))

(defmethod window-render-content ((w native-lisp-window) engine)
  (%ensure-native-backing w engine)
  (when (%native-window-gpu-mode w)
    (let* ((out (engine-find-output engine (surface-entry-output-id (window-entry w))))
           (profile (and out (getf (output-entry-ext out) :display-profile))))
      (unless (eq profile (%native-window-gpu-profile w))
        (setf (%native-window-gpu-profile w) profile
              (native-window-dirty-p w) t))))
  (let ((generation (theme-generation)))
    (unless (eql generation (window-painted-theme w))
      (setf (native-window-dirty-p w) t))
    (when (native-window-dirty-p w)
      (let* ((canvas (native-window-canvas w)) (width (canvas-width canvas))
             (height (canvas-height canvas)) (damage (window-damage w)) (completed nil))
        ;; Detach this batch first. Invalidations from app-render belong to the next one.
        (setf (native-window-dirty-p w) nil)
        (unwind-protect
             (progn
               (if damage
                   (multiple-value-bind (cx cy cw ch) (frame-content-geometry (active-theme) width height)
                     (destructuring-bind (left top right bottom) damage
                       (let ((x (max 0 cx (+ cx left))) (y (max 0 cy (+ cy top)))
                             (r (min width (+ cx cw) (+ cx right)))
                             (b (min height (+ cy ch) (+ cy bottom))))
                         (when (and (< x r) (< y b))
                           (repaint-native-region w engine canvas x y (- r x) (- b y))))))
                   (repaint-native-region w engine canvas 0 0 width height))
               (setf (window-painted-theme w) generation completed t))
          (unless completed (setf (native-window-dirty-p w) t)))))))

(defun native-window-sync (w engine &key force)
  (when force (setf (native-window-dirty-p w) t))
  (window-render-content w engine))

(defun render-native-window-fault-fallback (win engine message)
  "Paint a guaranteed-safe fallback frame for a render-faulted NATIVE-LISP-WINDOW WIN
without calling any methods on its broken application object, preserving live titlebar gadgets."
  (when (native-window-live-p win)
    (%ensure-native-backing win engine)
    (let* ((canvas (native-window-canvas win))
           (entry (window-entry win))
           (title (or (and entry (surface-entry-title entry)) "Faulted Window"))
           (msg (or message "Application render fault"))
           (w (canvas-width canvas))
           (h (canvas-height canvas))
           (dl (%native-window-gpu-dl win))
           (mode (%native-window-gpu-mode win))
           (backend (engine-backend engine))
           (tex-id (surface-entry-texture-id entry))
           (th (active-theme)))
      (flet ((paint ()
               (with-canvas-clip (canvas 0 0 w h)
                 (let ((pane (pane-begin win engine :clear-p t)))
                   (pane-header pane title :badge "FAULT")
                   (pane-text-line pane "App render fault caught (desktop kept alive)"
                                   :color (theme-chrome-err-fg th) :font :ui)
                   (pane-divider pane)
                   (pane-text-line pane msg :color (theme-chrome-warn-fg th) :font :mono)
                   (pane-text-line pane "Fix code & Super+Shift+R to reload, or close window."
                                   :color (theme-chrome-muted-fg th) :font :ui)
                   (pane-end pane)))))
        (if (and dl mode)
            (progn
              (generix.gpu-ui:gpu-dl-reset dl)
              (paint)
              (ecase mode
                (:tier0-shared
                 (generix.gpu-ui:gpu-dl-flush-to-hal dl backend tex-id :clear-p t
                                                     :pointer-x -10000.0f0 :pointer-y -10000.0f0))
                (:egl
                 (let ((tid (%native-window-gpu-target-id win)))
                   (when (plusp tid)
                     (generix.gpu-ui:gpu-dl-flush-to-target dl tid
                                                            :pointer-x -10000.0f0 :pointer-y -10000.0f0)
                     (when (generix.shader-hal:egl-shader-readback-to-canvas tid canvas)
                       (backend-upload-texture backend tex-id
                                               0 0 (canvas-pixel-width canvas) (canvas-pixel-height canvas)
                                               (canvas-sap canvas) (canvas-stride canvas))))))))
            (progn
              (paint)
              (backend-upload-texture backend tex-id
                                      0 0 (canvas-pixel-width canvas) (canvas-pixel-height canvas)
                                      (canvas-sap canvas) (canvas-stride canvas)))))
      (engine-mark-dirty engine)
      t)))

(defmethod window-handle-hover ((w native-lisp-window) engine sx sy)
  (let* ((box (native-window-hit-test w sx sy))
         (prev (%native-window-hovered-box w)))
    (setf (%native-window-hovered-box w) box)
    (let ((new-hl (if (and box (eq (presentation-box-ptype box) 'desktop-window)
                           (typep (presentation-box-object box) 'surface-entry))
                      (surface-entry-id (presentation-box-object box))
                      +hal-handle-null+)))
      (when (/= new-hl (engine-highlighted-surface-id engine))
        (setf (engine-highlighted-surface-id engine) new-hl)
        (engine-mark-dirty engine)))
    (unless (or generix.theme:*minimal-session-p* (eq box prev))
      (setf (native-window-dirty-p w) t))
    box))

(defmethod window-handle-click ((w native-lisp-window) engine sx sy btn)
  (declare (ignore btn))
  (let ((box (native-window-hit-test w sx sy)))
    (when box
      (cond
        ((functionp (presentation-box-action-fn box))
         (funcall (presentation-box-action-fn box) nil engine))
        (t
         (app-handle-click (native-window-app w) w engine box)))
      (setf (native-window-dirty-p w) t))
    box))

(defmethod window-handle-key ((w native-lisp-window) engine kc ks mods st)
  (let ((handled (app-handle-key (native-window-app w) w engine kc ks mods st)))
    (when (and handled (not (native-window-dirty-p w)))
      (setf (native-window-dirty-p w) t))
    handled))

(defmethod window-handle-scroll ((w native-lisp-window) engine dx dy discrete)
  (let ((handled (app-handle-scroll (native-window-app w) w engine dx dy discrete)))
    (when (and handled (not (native-window-dirty-p w)))
      (setf (native-window-dirty-p w) t))
    handled))

(defun launch-application (app-name engine &key activity)
  "Instantiate a registered DEFINE-APPLICATION as a tileable NATIVE-LISP-WINDOW
in ACTIVITY (defaulting to ENGINE's currently active Activity)."
  (let ((desc (or (find-application app-name)
                  (error "Unknown application: ~S" app-name))))
    (let ((app (funcall (application-constructor desc))))
      (make-native-lisp-window engine app
                               :title (application-title desc)
                               :app-id (string-downcase (symbol-name app-name))
                               :activity (or activity (engine-active-activity engine))))))

(defmethod window-handle-pointer-button ((win foreign-wayland-window) engine x y button state mods)
  nil)
(defmethod window-handle-pointer-motion ((win foreign-wayland-window) engine x y) nil)
(defmethod window-handle-pointer-button ((win native-lisp-window) engine x y button state mods)
  (app-pointer-button (native-window-app win) win engine x y button state mods))
(defmethod window-handle-pointer-motion ((win native-lisp-window) engine x y)
  (let* ((mat generix.gpu-ui:*gpu-ui-materials-mode*)
         (profile (%native-window-gpu-profile win))
         (pstyle (getf profile :gpu-ui-pointer-style generix.gpu-ui:*gpu-ui-pointer-style*))
         (pint (getf profile :gpu-ui-pointer-intensity generix.gpu-ui:*gpu-ui-pointer-intensity*))
         (th (active-theme))
         (want-ptr (and (%native-window-gpu-mode win)
                        (plusp pint)
                        (not (eq pstyle :off))
                        (or (not (eq pstyle :auto))
                            (and (not (eq mat :off))
                                 (or (eq mat :insane)
                                     (and (eq mat :rich) (not (mono-theme-p th)))
                                     (and (not (litho-theme-p th)) (not (mono-theme-p th)))))))))
    (when want-ptr
      (let* ((c (native-window-canvas win))
             (sfp (if c (canvas-scale-fp c) +canvas-scale-fp-one+))
             (px (float (if (> sfp +canvas-scale-fp-one+) (canvas-scale-px (truncate x) sfp) (truncate x)) 1.0f0))
             (py (float (if (> sfp +canvas-scale-fp-one+) (canvas-scale-px (truncate y) sfp) (truncate y)) 1.0f0))
             (dx (abs (- px (%native-window-gpu-ptr-x win))))
             (dy (abs (- py (%native-window-gpu-ptr-y win))))
             (thresh (cond ((or (eq mat :insane) (eq pstyle :prismatic)) 2.0f0)
                           ((or (eq mat :rich) (not (eq pstyle :auto)))  4.0f0)
                           (t                                            6.0f0))))
        (when (or (>= dx thresh) (>= dy thresh))
          (setf (%native-window-gpu-ptr-x win) px
                (%native-window-gpu-ptr-y win) py
                (native-window-dirty-p win) t)))))
  (app-pointer-motion (native-window-app win) win engine x y))
(defmethod app-pointer-button (app win engine x y button state mods)
  (when (and (= button 272) (= state 1))
    (window-handle-click win engine x y button)))
(defmethod app-pointer-motion (app win engine x y)
  (window-handle-hover win engine x y))
