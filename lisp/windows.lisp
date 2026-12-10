(in-package #:lisp-de.windows)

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

(defmethod app-handle-scroll (app win engine dx dy discrete)
  "Default scroll handler for native applications: adjusts NATIVE-WINDOW-SCROLL-OFFSET."
  (declare (ignore app engine dx))
  (let ((delta (cond ((/= discrete 0) discrete)
                     ((> dy 0.0f0) 1)
                     ((< dy 0.0f0) -1)
                     (t 0))))
    (when (/= delta 0)
      (setf (native-window-scroll-offset win)
            (max 0 (+ (native-window-scroll-offset win) delta))
            (native-window-dirty-p win) t)
      t)))

;;; ---------------------------------------------------------------------------
;;; Native Lisp Window (First-Class Peer to Foreign Wayland Surfaces!)
;;; ---------------------------------------------------------------------------

(defclass native-lisp-window (desktop-window-base)
  ((app           :initarg :app :accessor native-window-app)
   (canvas        :initform nil :accessor native-window-canvas)
   (tex-w         :initform 0 :accessor %native-window-tex-w)
   (tex-h         :initform 0 :accessor %native-window-tex-h)
   (hit-boxes     :initform nil :accessor native-window-hit-boxes)
   (hovered-box   :initform nil :accessor %native-window-hovered-box)
   (scroll-offset :initform 0 :accessor native-window-scroll-offset)
   (dirty-p       :initform t :accessor native-window-dirty-p)))

(defun make-native-lisp-window (engine app &key title (app-id "lisp-de")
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

(defun destroy-native-lisp-window (win engine)
  (let ((entry (window-entry win)))
    (when (and entry (/= (surface-entry-texture-id entry) +hal-handle-null+))
      (ignore-errors (backend-destroy-texture (engine-backend engine)
                                              (surface-entry-texture-id entry)))
      (setf (surface-entry-texture-id entry) +hal-handle-null+))
    (when (native-window-canvas win)
      (destroy-rgba-canvas (native-window-canvas win))
      (setf (native-window-canvas win) nil))
    (when entry
      (engine-unregister-window engine (surface-entry-id entry)))))

(defun %ensure-native-backing (win engine)
  (let* ((entry (window-entry win))
         (w (max 64 (surface-entry-width entry)))
         (h (max 64 (surface-entry-height entry)))
         (backend (engine-backend engine)))
    (when (or (null (native-window-canvas win))
              (/= w (%native-window-tex-w win))
              (/= h (%native-window-tex-h win)))
      (when (/= (surface-entry-texture-id entry) +hal-handle-null+)
        (backend-destroy-texture backend (surface-entry-texture-id entry)))
      (when (native-window-canvas win)
        (destroy-rgba-canvas (native-window-canvas win)))
      (setf (native-window-canvas win) (make-rgba-canvas w h)
            (surface-entry-texture-id entry) (backend-create-texture backend w h)
            (%native-window-tex-w win) w
            (%native-window-tex-h win) h
            (native-window-dirty-p win) t))))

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
  (pad 10 :type fixnum)
  (cursor-y 0 :type fixnum)
  (hovered-obj nil)
  (hovered-label nil)
  (boxes nil :type list))

(defun pane-begin (win engine &key (bg-rgba #x0D1119FF))
  (let* ((canvas (native-window-canvas win))
         (entry (window-entry win))
         (w (canvas-width canvas))
         (h (canvas-height canvas))
         (hb (%native-window-hovered-box win)))
    (canvas-clear canvas bg-rgba)
    (make-pane-ctx :window win
                   :engine engine
                   :canvas canvas
                   :screen-x (surface-entry-x entry)
                   :screen-y (surface-entry-y entry)
                   :width w
                   :height h
                   :cursor-y 0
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

(defun pane-header (pane title &key badge (bg-rgba #x171F30FF) (accent-rgba #x7DCFFFFF))
  "Draw a crisp Genera-style window titlebar with optional right badge and close [x] pill."
  (let* ((c (pane-ctx-canvas pane))
         (w (pane-ctx-width pane))
         (win (pane-ctx-window pane))
         (entry (window-entry win))
         (foc-p (= (surface-entry-id entry) (engine-focused-surface-id (pane-ctx-engine pane)))))
    (canvas-fill-rect c 0 0 w 28 (if foc-p #x1D2840FF bg-rgba))
    (canvas-fill-rect c 0 28 w 2 (if foc-p accent-rgba #x344363FF))
    (canvas-draw-text c (truncate-text title (max 14 (truncate (- w 120) 8)))
                      10 6 (if foc-p #xFFFFFFFF #xC0CAF5FF) :scale 2)
    ;; Close [x] presentation pill
    (let ((cx (- w 28)))
      (canvas-fill-rect c cx 4 22 20 #x2A1822FF)
      (canvas-stroke-rect c cx 4 22 20 1 #xF7768EFF)
      (canvas-draw-text c "x" (+ cx 7) 7 #xFFD0D8FF :scale 1)
      (%pane-record-box pane cx 4 22 20 win 'presentation-object "[CLOSE]"
                        (lambda (h eng)
                          (declare (ignore h))
                          (window-close-request win eng))))
    (when badge
      (let* ((bw (+ (measure-text badge :scale 1) 12))
             (bx (- w 34 bw)))
        (canvas-fill-rect c bx 5 bw 18 #x101521FF)
        (canvas-stroke-rect c bx 5 bw 18 1 #x7AA2F7FF)
        (canvas-draw-text c badge (+ bx 6) 7 #x9AA5CEFF :scale 1)))
    (setf (pane-ctx-cursor-y pane) 36)))

(defun pane-divider (pane &optional (rgba #x2C3854FF))
  (let ((y (pane-ctx-cursor-y pane)))
    (canvas-fill-rect (pane-ctx-canvas pane) (pane-ctx-pad pane) y
                      (- (pane-ctx-width pane) (* 2 (pane-ctx-pad pane))) 1 rgba)
    (incf (pane-ctx-cursor-y pane) 6)))

(defun pane-text-line (pane text &key (color #xE0E8FFFF) (scale 1) (indent 0))
  (let* ((y (pane-ctx-cursor-y pane))
         (x (+ (pane-ctx-pad pane) indent))
         (avail (- (pane-ctx-width pane) x (pane-ctx-pad pane)))
         (max-ch (max 10 (truncate avail (if (>= scale 2) 9 8)))))
    (when (< y (- (pane-ctx-height pane) 14))
      (canvas-draw-text (pane-ctx-canvas pane)
                        (truncate-text text max-ch)
                        x y color :scale scale)
      (incf (pane-ctx-cursor-y pane) (if (>= scale 2) 22 17)))))

(defun pane-pill (pane label obj ptype &key (border-rgba #xBB9AF7FF) (bg-rgba #x192235FF)
                                            (fg-rgba #xE6ECFFFF) (indent 0) action-fn)
  "Draw a full-row clickable presentation pill and advance cursor-y."
  (let* ((y (pane-ctx-cursor-y pane))
         (x (+ (pane-ctx-pad pane) indent))
         (max-w (- (pane-ctx-width pane) x (pane-ctx-pad pane))))
    (when (< y (- (pane-ctx-height pane) 22))
      (let* ((hl (or (and obj (eq obj (pane-ctx-hovered-obj pane)))
                     (equal label (pane-ctx-hovered-label pane))))
             (tlbl (truncate-text label (max 12 (truncate (- max-w 16) 8))))
             (bw (min max-w (+ (measure-text tlbl :scale 1) 16))))
        (canvas-fill-rect (pane-ctx-canvas pane) x y bw 22 (if hl #x322818FF bg-rgba))
        (canvas-stroke-rect (pane-ctx-canvas pane) x y bw 22 (if hl 2 1) (if hl #xE0AF68FF border-rgba))
        (canvas-draw-text (pane-ctx-canvas pane) tlbl (+ x 8) (+ y 4) (if hl #xFFE5B4FF fg-rgba) :scale 1)
        (%pane-record-box pane x y bw 22 obj ptype label action-fn)
        (incf (pane-ctx-cursor-y pane) 26)))))

(defun pane-pill-row (pane specs &key (indent 0))
  "Draw a horizontal row of clickable pills. Each spec is (LABEL OBJ PTYPE BORDER-RGBA &OPTIONAL ACTION-FN)."
  (let* ((y (pane-ctx-cursor-y pane))
         (x (+ (pane-ctx-pad pane) indent))
         (limit (- (pane-ctx-width pane) (pane-ctx-pad pane))))
    (when (< y (- (pane-ctx-height pane) 22))
      (dolist (spec specs)
        (destructuring-bind (label obj ptype border-rgba &optional action-fn) spec
          (let* ((hl (or (and obj (eq obj (pane-ctx-hovered-obj pane)))
                         (equal label (pane-ctx-hovered-label pane))))
                 (bw (+ (measure-text label :scale 1) 14)))
            (when (< (+ x bw) limit)
              (canvas-fill-rect (pane-ctx-canvas pane) x y bw 22 (if hl #x322818FF #x192235FF))
              (canvas-stroke-rect (pane-ctx-canvas pane) x y bw 22 (if hl 2 1)
                                  (if hl #xE0AF68FF border-rgba))
              (canvas-draw-text (pane-ctx-canvas pane) label (+ x 7) (+ y 4)
                                (if hl #xFFE5B4FF #xE6ECFFFF) :scale 1)
              (%pane-record-box pane x y bw 22 obj ptype label action-fn)
              (incf x (+ bw 6))))))
      (incf (pane-ctx-cursor-y pane) 28))))

(defun pane-input-box (pane prompt text &key focused-p action-fn)
  (let* ((y (pane-ctx-cursor-y pane))
         (x (pane-ctx-pad pane))
         (bw (- (pane-ctx-width pane) (* 2 x)))
         (full (format nil "~A~A~A" prompt text (if focused-p "_" ""))))
    (canvas-fill-rect (pane-ctx-canvas pane) x y bw 26 (if focused-p #x1B263BFF #x131926FF))
    (canvas-stroke-rect (pane-ctx-canvas pane) x y bw 26 1 (if focused-p #x7DCFFFFF #x2F3B57FF))
    (canvas-draw-text (pane-ctx-canvas pane)
                      (truncate-text full (max 16 (truncate (- bw 12) 8)))
                      (+ x 8) (+ y 5) #x7DCFFFFF :scale 2)
    (%pane-record-box pane x y bw 26 :prompt 'presentation-object "[PROMPT]" action-fn)
    (incf (pane-ctx-cursor-y pane) 32)))

(defun pane-scroll-list (pane items render-item-fn)
  "Render scrollable ITEMS starting at the window's scroll offset until pane bottom."
  (let* ((off (max 0 (native-window-scroll-offset (pane-ctx-window pane))))
         (visible (nthcdr (min off (length items)) items)))
    (dolist (item visible)
      (when (>= (pane-ctx-cursor-y pane) (- (pane-ctx-height pane) 26))
        (return))
      (funcall render-item-fn pane item))))

;;; ---------------------------------------------------------------------------
;;; Native Window Protocol Methods & Launch Helper
;;; ---------------------------------------------------------------------------

(defmethod window-close-request ((w native-lisp-window) engine)
  (destroy-native-lisp-window w engine))

(defmethod window-render-content ((w native-lisp-window) engine)
  (%ensure-native-backing w engine)
  (when (native-window-dirty-p w)
    (let ((pane (pane-begin w engine)))
      (app-render (native-window-app w) pane)
      (pane-end pane))
    (let* ((c (native-window-canvas w))
           (entry (window-entry w)))
      (backend-upload-texture (engine-backend engine)
                              (surface-entry-texture-id entry)
                              0 0 (canvas-width c) (canvas-height c)
                              (canvas-sap c) (* (canvas-width c) 4)))
    (setf (native-window-dirty-p w) nil)
    (engine-mark-dirty engine)
    t))

(defun native-window-sync (w engine &key force)
  (when force (setf (native-window-dirty-p w) t))
  (window-render-content w engine))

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
    (unless (eq box prev)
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
    (when handled
      (setf (native-window-dirty-p w) t))
    handled))

(defmethod window-handle-scroll ((w native-lisp-window) engine dx dy discrete)
  (let ((handled (app-handle-scroll (native-window-app w) w engine dx dy discrete)))
    (when handled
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
