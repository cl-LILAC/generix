(in-package #:generix.session)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defvar *active-session* nil
  "The currently running interactive DESKTOP-SESSION.")

(defstruct %eval-request
  (form nil)
  (done-p nil :type boolean)
  (values nil :type list)
  (error-string nil))

(defvar *inspection-mode-p* nil)

(defvar *privacy-hooks* nil
  "Functions called synchronously on lock and shutdown, before rendering or disposing of SESSION.")

(defun clear-private-state (session)
  (dolist (fn *privacy-hooks*) (ignore-errors (funcall fn session))))

(defstruct (output-backing (:conc-name ob-))
  "Per-output cached BGRA canvas + GPU texture backing for backdrop, lock screen, or overview."
  (output-id 0 :type (unsigned-byte 64))
  (canvas nil)
  (texture +hal-handle-null+ :type (unsigned-byte 64))
  (logical-w 0 :type fixnum)
  (logical-h 0 :type fixnum)
  (scale-fp +output-scale-fp-one+ :type (unsigned-byte 32))
  (theme-gen -1 :type fixnum)
  (empty-p :uninitialized)
  (primary-p nil :type boolean)
  (seen-p nil :type boolean)
  (shader-name nil)
  (shader-rev -1 :type fixnum)
  (shader-scale 1.0f0 :type single-float)
  (gpu-target-p nil :type boolean)
  (egl-target-id 0 :type fixnum)
  (egl-target-w 0 :type fixnum)
  (egl-target-h 0 :type fixnum)
  (egl-pbo-prog 0 :type fixnum))

(defclass desktop-session ()
  ((shelf :initform (generix.shelf:make-shelf) :reader generix.shelf:session-shelf)
   (backend            :initarg :backend            :initform nil :accessor session-backend)
   (engine             :initarg :engine             :initform nil :accessor session-engine)
   (display-library    :initform nil :accessor session-display-library)
   (display-output-gen :initform -1 :accessor %display-output-gen)
   (canvas             :initarg :canvas             :initform nil :accessor session-canvas)
   (hud                :initarg :hud                :initform nil :accessor session-hud)
   (overlay-tex        :initarg :overlay-tex        :initform +hal-handle-null+ :accessor session-overlay-tex)
   ;; Milestone 2 Unified Workspace Mode slots
   (workspace-mode     :initarg :workspace-mode     :initform :hud :accessor session-workspace-mode)
   (top-bar-canvas     :initarg :top-bar-canvas     :initform nil :accessor session-top-bar-canvas)
   (top-bar-tex        :initarg :top-bar-tex        :initform +hal-handle-null+ :accessor session-top-bar-tex)
   (top-bar-dirty-p    :initarg :top-bar-dirty-p    :initform t :accessor session-top-bar-dirty-p)
   ;; Motif / CDE Backdrop, Bottom Front Panel & Pop-Up Subpanel Drawers
   (backdrop-canvas    :initarg :backdrop-canvas    :initform nil :accessor %session-backdrop-canvas)
   (backdrop-tex       :initarg :backdrop-tex       :initform +hal-handle-null+ :accessor %session-backdrop-tex)
   (backdrop-gen       :initarg :backdrop-gen       :initform 0 :accessor %session-backdrop-gen)
   (backdrop-empty-p   :initform :uninitialized     :accessor %session-backdrop-empty-p)
   (backdrop-outputs   :initform nil                :accessor %session-backdrop-outputs)
   (backdrop-output-gen :initform -1                :accessor %session-backdrop-output-gen)
   ;; Per-session CL->GLSL shader program caches & animated backdrop clock (0 B idle)
   (hal-shader-cache          :initform nil   :accessor %session-hal-shader-cache)
   (egl-shader-cache          :initform nil   :accessor %session-egl-shader-cache)
   (backdrop-shader-name      :initform nil   :accessor %session-backdrop-shader-name)
   (backdrop-shader-rev       :initform -1    :accessor %session-backdrop-shader-rev)
   (backdrop-shader-scale     :initform 1.0f0 :type single-float :accessor %session-backdrop-shader-scale)
   (backdrop-shader-prec      :initform :auto :accessor %session-backdrop-shader-prec)
   (backdrop-uniform-key      :initform nil   :accessor %session-backdrop-uniform-key)
   (backdrop-uniform-cpu      :initform nil   :accessor %session-backdrop-uniform-cpu)
   (backdrop-uniform-gpu      :initform nil   :accessor %session-backdrop-uniform-gpu)
   (backdrop-shader-t0        :initform 0     :accessor %session-backdrop-shader-t0)
   (backdrop-shader-next-tick :initform 0     :accessor %session-backdrop-shader-next-tick)
   (backdrop-shader-time      :initform 0.0f0 :accessor %session-backdrop-shader-time)
   (backdrop-shader-dirty-p   :initform nil   :accessor %session-backdrop-shader-dirty-p)
   ;; Springy motion runtime coordination (0 B GC when idle)
   (motion-was-active-p :initform nil :accessor %session-motion-was-active-p)
   (shade-anim-entry   :initform nil :accessor %session-shade-anim-entry)
   (panel-glide-target :initform nil :accessor %session-panel-glide-target)
   (front-panel        :initarg :front-panel        :initform nil :accessor session-front-panel)
   (front-panel-canvas :initarg :front-panel-canvas :initform nil :accessor %session-front-panel-canvas)
   (front-panel-tex    :initarg :front-panel-tex    :initform +hal-handle-null+ :accessor %session-front-panel-tex)
   (subpanel-canvas    :initarg :subpanel-canvas    :initform nil :accessor %session-subpanel-canvas)
   (subpanel-tex       :initarg :subpanel-tex       :initform +hal-handle-null+ :accessor %session-subpanel-tex)
   ;; Motif :TABBED layout folder-tab strip
   (tab-strips :initform nil :accessor session-tab-strips)
   (tab-generation :initform -1 :accessor session-tab-generation)
   (tab-bar-dirty-p    :initform t   :accessor %session-tab-bar-dirty-p)
   ;; Desktop Notification Toast overlay & Session Lock screen
   (toast-canvas       :initform nil :accessor %session-toast-canvas)
   (toast-tex          :initform +hal-handle-null+ :accessor %session-toast-tex)
   (lock-canvas        :initform nil :accessor %session-lock-canvas)
   (lock-tex           :initform +hal-handle-null+ :accessor %session-lock-tex)
   (lock-outputs       :initform nil :accessor %session-lock-outputs)
   (lock-output-gen    :initform -1  :accessor %session-lock-output-gen)
   (lock-was-active-p  :initform nil :accessor %session-lock-was-active-p)
   (lock-input         :initform ""  :accessor %session-lock-input)
   (lock-status        :initform ""  :accessor %session-lock-status)
   (lock-dirty-p       :initform nil :accessor %session-lock-dirty-p)
   (last-theme-gen     :initarg :last-theme-gen     :initform 0 :accessor %session-last-theme-gen)
   (last-focused-id    :initarg :last-focused-id    :initform +hal-handle-null+ :accessor %session-last-focused-id)
   (last-hl-id         :initarg :last-hl-id         :initform +hal-handle-null+ :accessor %session-last-hl-id)
   (native-windows     :initarg :native-windows     :initform nil :accessor session-native-windows)
   (listener-win       :initarg :listener-win       :initform nil :accessor session-listener-win)
   (inspector-win      :initarg :inspector-win      :initform nil :accessor session-inspector-win)
   (workbench-win :initform nil :accessor session-workbench-win)
   (side2-win :initform nil :accessor session-side2-win)
   (side2-detached-windows :initform nil :accessor session-side2-detached-windows)
   (incidents :initform nil :accessor session-incidents)
   (editor-win         :initarg :editor-win         :initform nil :accessor session-editor-win)
   (shell-win          :initarg :shell-win          :initform nil :accessor session-shell-win)
   (palette-win        :initarg :palette-win        :initform nil :accessor session-palette-win)
   (launcher-win       :initarg :launcher-win       :initform nil :accessor session-launcher-win)
   (settings-win       :initarg :settings-win       :initform nil :accessor session-settings-win)
   ;; Floating window interactive drag/resize state
   (drag-mode          :initform nil :accessor %session-drag-mode)
   (drag-surface-id    :initform +hal-handle-null+ :accessor %session-drag-surface-id)
   (drag-start-px      :initform 0.0f0 :accessor %session-drag-start-px)
   (drag-start-py      :initform 0.0f0 :accessor %session-drag-start-py)
   (drag-orig-x        :initform 0 :accessor %session-drag-orig-x)
   (drag-orig-y        :initform 0 :accessor %session-drag-orig-y)
   (drag-orig-w        :initform 0 :accessor %session-drag-orig-w)
   (drag-orig-h        :initform 0 :accessor %session-drag-orig-h)
   (pending-drag-surf  :initform nil :accessor %session-pending-drag-surf)
   (pending-drag-px    :initform 0.0f0 :accessor %session-pending-drag-px)
   (pending-drag-py    :initform 0.0f0 :accessor %session-pending-drag-py)
   ;; Physical triggers still down. A rebind or modifier release must not
   ;; change which logical key gets released.
   (mapped-keys :initform (make-hash-table :test #'eql) :reader session-mapped-keys)
   ;; Native keys and foreign navigation taps share one repeat clock.
   (repeat-active-p    :initform nil :accessor %session-repeat-active-p)
   (capture-window :initform nil :accessor capture-window)
   (capture-target :initform nil :accessor capture-target)
   (capture-button :initform nil :accessor capture-button)
   (cancelled-buttons :initform nil :accessor cancelled-buttons)
   (drag-button :initform 272 :accessor drag-button)
   (hover-window :initform nil :accessor hover-window)
   (repeat-window :initform nil :accessor repeat-window)
   (repeat-target :initform nil :accessor repeat-target)
   (repeat-kc          :initform 0 :accessor %session-repeat-kc)
   (repeat-ks          :initform 0 :accessor %session-repeat-ks)
   (repeat-mods        :initform 0 :accessor %session-repeat-mods)
   (repeat-next-ts     :initform 0 :accessor %session-repeat-next-ts)
   (last-input :initform (get-internal-real-time) :accessor session-last-input)
   (screensaver :initform nil :accessor session-screensaver)
   (wake-key :initform nil :accessor session-wake-key)
   (wake-button :initform nil :accessor session-wake-button)
   (wait-limit :initform most-positive-fixnum :accessor session-wait-limit)
   ;; Cached cursor shape to avoid redundant control messages
   (last-cursor-shape  :initform -1 :accessor %session-last-cursor-shape)
   ;; Thread-safe main-loop REPL eval mailbox
   (eval-lock          :initform (sb-thread:make-mutex :name "generix-eval-lock") :reader %session-eval-lock)
   (eval-cond          :initform (sb-thread:make-waitqueue :name "generix-eval-cond") :reader %session-eval-cond)
   (eval-queue         :initform nil :accessor %session-eval-queue)
   ;; Common session state
   (display-name       :initarg :display-name       :initform "" :accessor session-display-name)
   (wl-bridge-process  :initform nil :accessor %session-wl-bridge-process)
   (bus-stop           :initform nil :accessor session-bus-stop)
   (running-p          :initarg :running-p          :initform nil :accessor session-running-p)
   (repl-thread        :initarg :repl-thread        :initform nil :accessor session-repl-thread)
   (repl-socket        :initarg :repl-socket        :initform nil :accessor session-repl-socket)
   (segment-text :initform "" :accessor session-segment-text)
   (swipe-active :initform nil :accessor swipe-active-p)
   (swipe-x :initform 0f0 :accessor swipe-x)
   (swipe-y :initform 0f0 :accessor swipe-y)
   (quit-confirmation :initform nil :accessor quit-confirmation-p)
   (saved-hud-rect :initform nil :accessor saved-hud-rect)
   (desktop-menu :initform (generix.desktop-menu:make-desktop-menu-state) :reader session-desktop-menu)
   (menu-canvas :initform nil :accessor session-menu-canvas)
   (menu-texture :initform +hal-handle-null+ :accessor session-menu-texture)
   (presentation-menu :initform (generix.presentation-menu:make-presentation-menu-state)
                      :reader session-presentation-menu)
   (presentation-menu-canvas :initform nil :accessor session-presentation-menu-canvas)
   (presentation-menu-texture :initform +hal-handle-null+ :accessor session-presentation-menu-texture)
   (keymap-overlay :initform (generix.keymap-overlay:make-keymap-overlay-state)
                   :reader session-keymap-overlay)
   (keymap-overlay-canvas :initform nil :accessor session-keymap-overlay-canvas)
   (keymap-overlay-texture :initform +hal-handle-null+ :accessor session-keymap-overlay-texture)
   (next-widget-poll :initform (+ (get-internal-real-time) internal-time-units-per-second) :accessor next-widget-poll)
   (menu-target :initform nil :accessor menu-target)
   (menu-activities :initform nil :accessor menu-activities-p)
   (menu-offset :initform 0 :accessor menu-offset)
   (inspect-press :initform nil :accessor inspect-press)
   (mru-history :initform nil :accessor mru-history)
   (switcher-ids :initform nil :accessor switcher-ids)
   (switcher-index :initform 0 :accessor switcher-index)
   (title-click :initform nil :accessor title-click)
   (last-activities :initform nil :accessor session-last-activities)
   (last-activity :initform nil :accessor session-last-activity)
   (last-surface-count :initarg :last-surface-count :initform -1  :accessor session-last-surface-count)
   ;; Mission Control / Exposé Overview (0 B GC when idle)
   (overview           :initform (generix.overview:make-overview-state) :reader session-overview)
   (overview-canvas    :initform nil :accessor %session-overview-canvas)
   (overview-tex       :initform +hal-handle-null+ :accessor %session-overview-tex)
   (overview-rect      :initform (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                       :accessor %session-overview-rect)
   (overview-emit-closure :initform nil :accessor %session-overview-emit-closure)
   (overview-was-visible-p :initform nil :accessor %session-overview-was-visible-p)
   (overview-outputs   :initform nil :accessor %session-overview-outputs)
   (overview-output-gen :initform -1 :accessor %session-overview-output-gen)
   (overview-secondary-zoom :initform -1.0f0 :accessor %session-overview-secondary-zoom)
   (overview-secondary-activity :initform nil :accessor %session-overview-secondary-activity)
   (overview-secondary-theme-gen :initform -1 :accessor %session-overview-secondary-theme-gen)
   ;; Compositor-native Screenshot Region Overlay (0 B GC when idle)
   (screenshot-overlay              :initform (generix.screenshot-overlay:make-screenshot-overlay-state)
                                    :reader session-screenshot-overlay)
   (screenshot-overlay-canvas       :initform nil :accessor %session-screenshot-overlay-canvas)
   (screenshot-overlay-tex          :initform +hal-handle-null+ :accessor %session-screenshot-overlay-tex)
   (screenshot-overlay-rect         :initform (make-array 4 :element-type 'single-float :initial-element 0.0f0)
                                    :accessor %session-screenshot-overlay-rect)
   (screenshot-overlay-emit-closure :initform nil :accessor %session-screenshot-overlay-emit-closure)
   (screenshot-overlay-was-active-p :initform nil :accessor %session-screenshot-overlay-was-active-p)
   (pointer-moved-p    :initform nil :accessor %session-pointer-moved-p)
   ;; Cached mouse-doc target key to avoid per-pixel string formatting (0 B on hit)
   (mouse-doc-kind     :initform nil :accessor %session-mouse-doc-kind)
   (mouse-doc-target   :initform nil :accessor %session-mouse-doc-target)
   (mouse-doc-subtarget :initform nil :accessor %session-mouse-doc-subtarget)
   (mouse-doc-probe-p  :initform nil :accessor %session-mouse-doc-probe-p)
   (mouse-doc-title    :initform nil :accessor %session-mouse-doc-title)
   (fault-count        :initform 0   :accessor session-fault-count)
   (last-fault         :initform nil :accessor session-last-fault)
   (fault-log-window-start :initform 0 :accessor %session-fault-log-window-start)
   (fault-log-window-count :initform 0 :accessor %session-fault-log-window-count)
   (fault-suppressed-count :initform 0 :accessor session-fault-suppressed-count)
   ;; Minimal WM profile state (generix-desktop --minimal + cadrlet cockpit)
   (minimal-p          :initarg :minimal-p      :initform nil       :accessor session-minimal-p)
   (minimal-top-strip-visible-p :initform nil                       :accessor %session-minimal-top-strip-visible-p)
   (cadrlet-app-id     :initarg :cadrlet-app-id :initform "cadrlet" :accessor session-cadrlet-app-id))
  (:documentation "Live desktop session state (CLOS class for live slot evolution)."))

(setf (documentation #'session-presentation-menu 'function)
      "Return the live PRESENTATION-MENU-STATE overlay for right-click presentation actions."
      (documentation #'session-keymap-overlay 'function)
      "Return the live KEYMAP-OVERLAY-STATE for the Super+/ Contextual Keymap Cheat-Sheet."
      (documentation #'session-overview 'function)
      "Return SESSION's Mission Control / Exposé overview state."
      (documentation #'session-side2-detached-windows 'function)
      "Return the list of live detached Side2 Mission Control NATIVE-LISP-WINDOWs on SESSION."
      (documentation #'session-minimal-p 'function)
      "Return T when SESSION is running in --minimal thin WM mode."
      (documentation #'session-cadrlet-app-id 'function)
      "Return the Wayland app_id string used to identify the cadrlet cockpit window in SESSION."
      (documentation #'session-fault-suppressed-count 'function)
      "Return the cumulative number of rate-limited fault log/toast emissions suppressed on SESSION.")

(defun %make-desktop-session (&rest initargs)
  (apply #'make-instance 'desktop-session initargs))

(defun %free-output-backing (backend ob)
  "Destroy the GPU texture, standalone EGL target, and off-heap BGRA canvas owned by OB."
  (when ob
    (when (plusp (ob-egl-target-id ob))
      (ignore-errors (gx.shader-hal:egl-shader-target-destroy (ob-egl-target-id ob))))
    (setf (ob-egl-target-id ob) 0
          (ob-egl-target-w ob) 0
          (ob-egl-target-h ob) 0
          (ob-egl-pbo-prog ob) 0)
    (when (and backend (/= (ob-texture ob) +hal-handle-null+))
      (ignore-errors (backend-destroy-texture backend (ob-texture ob))))
    (setf (ob-texture ob) +hal-handle-null+
          (ob-gpu-target-p ob) nil
          (ob-shader-name ob) nil
          (ob-shader-rev ob) -1)
    (when (ob-canvas ob)
      (ignore-errors (destroy-rgba-canvas (ob-canvas ob)))
      (setf (ob-canvas ob) nil))))

(defun %free-output-backing-list (backend backings)
  "Destroy every OUTPUT-BACKING in BACKINGS."
  (dolist (ob backings)
    (%free-output-backing backend ob))
  nil)

(defun %release-lock-screen-resources (session)
  "Destroy all per-output lock-screen textures and canvases and clear Tier 1 lock handles."
  (let ((backend (session-backend session))
        (eng (session-engine session)))
    (if (%session-lock-outputs session)
        (progn
          (%free-output-backing-list backend (%session-lock-outputs session))
          (setf (%session-lock-outputs session) nil
                (%session-lock-tex session) +hal-handle-null+
                (%session-lock-canvas session) nil))
        (progn
          (when (and backend (/= (%session-lock-tex session) +hal-handle-null+))
            (ignore-errors (backend-destroy-texture backend (%session-lock-tex session)))
            (setf (%session-lock-tex session) +hal-handle-null+))
          (when (%session-lock-canvas session)
            (ignore-errors (destroy-rgba-canvas (%session-lock-canvas session)))
            (setf (%session-lock-canvas session) nil))))
    (when eng
      (setf (engine-lock-texture eng) +hal-handle-null+)
      (engine-clear-output-textures eng :lock))
    (setf (%session-lock-was-active-p session) nil
          (%session-lock-output-gen session) -1)))

(defun %release-overview-resources (session)
  "Destroy all primary and per-output secondary Mission Control textures/canvases and clear Tier 1 handles."
  (let ((backend (session-backend session))
        (eng (session-engine session)))
    (when (%session-overview-outputs session)
      (%free-output-backing-list backend (%session-overview-outputs session))
      (setf (%session-overview-outputs session) nil))
    (when (and backend (/= (%session-overview-tex session) +hal-handle-null+))
      (ignore-errors (backend-destroy-texture backend (%session-overview-tex session)))
      (setf (%session-overview-tex session) +hal-handle-null+))
    (when (%session-overview-canvas session)
      (ignore-errors (destroy-rgba-canvas (%session-overview-canvas session)))
      (setf (%session-overview-canvas session) nil))
    (when eng
      (setf (engine-overview-texture eng) +hal-handle-null+)
      (engine-clear-output-textures eng :overview))
    (setf (%session-overview-output-gen session) -1
          (%session-overview-secondary-zoom session) -1.0f0
          (%session-overview-secondary-activity session) nil
          (%session-overview-secondary-theme-gen session) -1)))

;;; ---------------------------------------------------------------------------
;;; Core Self-Documenting Desktop & WM Commands
;;; ---------------------------------------------------------------------------

(defun invalidate-ui-layouts (session)
  (dolist (win (session-native-windows session))
    (let ((app (native-window-app win)))
      (when (typep app 'generix.ui:ui-window-app)
        (generix.ui::repair-root (generix.ui:ui-app-root app))))))

(defvar *defer-native-dirty* nil
  "When T, suppress intermediate %MARK-ALL-NATIVE-DIRTY sweeps until flushed once.")

(defun %invalidate-mouse-doc-cache (session)
  "Clear cached pointer-motion mouse-doc target key on SESSION."
  (when session
    (setf (%session-mouse-doc-kind session) nil
          (%session-mouse-doc-target session) nil
          (%session-mouse-doc-subtarget session) nil
          (%session-mouse-doc-probe-p session) nil
          (%session-mouse-doc-title session) nil)))

(defun %mark-bar-dirty (session)
  "Mark only the desktop bars (top bar, tab bar, Front Panel) and engine scene dirty,
without invalidating any native or foreign window canvases."
  (when (or *defer-native-dirty* (null session))
    (return-from %mark-bar-dirty nil))
  (%invalidate-mouse-doc-cache session)
  (setf (session-top-bar-dirty-p session) t
        (%session-tab-bar-dirty-p session) t)
  (when (session-front-panel session)
    (setf (front-panel-dirty-p (session-front-panel session)) t))
  (when (session-engine session)
    (engine-mark-dirty (session-engine session)))
  t)

(defun %mark-single-window-dirty (session win &key preserve-damage-p)
  "Mark only WIN (a NATIVE-LISP-WINDOW or SURFACE-ENTRY) and the engine scene dirty,
leaving all other windows' canvases and chrome untouched.
When PRESERVE-DAMAGE-P is true and WIN is already dirty, preserves partial WINDOW-DAMAGE."
  (when (or *defer-native-dirty* (null session) (null win))
    (return-from %mark-single-window-dirty nil))
  (let ((eng (session-engine session))
        (entry (cond ((typep win 'surface-entry) win)
                     ((typep win 'desktop-window-base) (window-entry win))
                     (t nil)))
        (nw (cond ((typep win 'native-lisp-window) win)
                  ((and (typep win 'surface-entry)
                        (eq (surface-entry-kind win) :native)
                        (typep (surface-entry-peer win) 'native-lisp-window))
                   (surface-entry-peer win))
                  (t nil))))
    (when nw
      (unless (and preserve-damage-p (native-window-dirty-p nw))
        (setf (native-window-dirty-p nw) t)))
    (when (and entry (surface-entry-active-p entry)
               (or (eq (surface-entry-kind entry) :foreign)
                   (surface-shaded-p entry)))
      (setf (surface-entry-chrome-dirty-p entry) t))
    (when eng
      (engine-mark-dirty eng))
    t))

(defun %mark-focus-transition-dirty (session old-id new-id)
  "Mark only the previously focused and newly focused windows/chrome plus desktop bars dirty,
leaving unrelated windows across all Activities untouched."
  (when (or *defer-native-dirty* (null session))
    (return-from %mark-focus-transition-dirty nil))
  (%mark-bar-dirty session)
  (let ((eng (session-engine session)))
    (when eng
      (when (and (integerp old-id) (/= old-id +hal-handle-null+))
        (let ((old-entry (generix.tier1::%find-surface-entry eng old-id)))
          (when old-entry
            (%mark-single-window-dirty session old-entry))))
      (when (and (integerp new-id) (/= new-id +hal-handle-null+)
                 (not (eql old-id new-id)))
        (let ((new-entry (generix.tier1::%find-surface-entry eng new-id)))
          (when new-entry
            (%mark-single-window-dirty session new-entry))))))
  t)

(defun %mark-all-native-dirty (session)
  (when *defer-native-dirty*
    (return-from %mark-all-native-dirty nil))
  (%invalidate-mouse-doc-cache session)
  (setf (session-top-bar-dirty-p session) t
        (%session-tab-bar-dirty-p session) t)
  (when (session-front-panel session)
    (setf (front-panel-dirty-p (session-front-panel session)) t))
  (dolist (w (session-native-windows session))
    (unless (surface-entry-hidden-p (window-entry w))
      (setf (native-window-dirty-p w) t)))
  (when (session-engine session)
    (dolist (s (engine-list-all-active-surfaces (session-engine session)))
      (when (or (eq (surface-entry-kind s) :foreign) (surface-shaded-p s))
        (setf (surface-entry-chrome-dirty-p s) t)))
    (engine-mark-dirty (session-engine session))))

(defun %session-inspect (session obj &optional ptype)
  (generix.shelf:record-use obj session)
  (let ((resolved-type
          (or ptype
              (multiple-value-bind (pt lbl) (present-object obj)
                (declare (ignore lbl))
                (or pt 'presentation-object)))))
    (when (session-hud session)
      (setf (hud-inspected-object (session-hud session)) obj
            (hud-inspected-type (session-hud session)) resolved-type
            (hud-right-tab (session-hud session)) :inspector
            (hud-dirty-p (session-hud session)) t))
    (when (session-inspector-win session)
      (let ((iapp (native-window-app (session-inspector-win session))))
        (setf (inspector-app-target iapp) obj
              (inspector-app-target-type iapp) resolved-type
              (native-window-dirty-p (session-inspector-win session)) t)))
    (when (session-engine session)
      (engine-mark-dirty (session-engine session)))))

(defun shelf-picker-window ()
  (let ((win (meta-run-window)))
    (when (and win (getf (surface-entry-ext (window-entry win)) :object-shelf)) win)))

(defun shelf-candidates (session)
  ;; A private picker, deliberately absent from the ordinary provider catalog.
  (mapcar (lambda (entry)
            (make-instance 'palette-item :kind :shelf :object entry
                           :label (generix.shelf:item-label entry)
                           :badge (format nil "[~A]" (generix.shelf:item-kind entry))
                           :detail (format nil "~A~@[  /  ~A~]"
                                           (if (generix.shelf:item-pinned-p entry) "Pinned" "Recent")
                                           (generix.shelf:item-detail entry))
                           :action-fn (lambda () (generix.shelf:show-actions session entry))))
          (generix.shelf:shelf-items (generix.shelf:session-shelf session))))

(defparameter *shelf-empty-text* "No matches. Pin an object or pick a color in Image Studio.")

(define-command open-object-shelf ((object presentation-object))
    (:keybinding "Super-Shift-v")
  "Find pins and recent objects in a private Meta-Run picker. Enter opens actions."
  (declare (ignore object))
  (when (generix.shelf:available-p *active-session*)
    (let ((win (open-meta-run-picker "Object Shelf  /  This session"
                                     (shelf-candidates *active-session*) *shelf-empty-text*)))
      (when win (setf (getf (surface-entry-ext (window-entry win)) :object-shelf) t))
      win)))

(defmethod generix.shelf:shelf-changed ((session desktop-session))
  (dolist (win (session-native-windows session))
    (when (typep (native-window-app win) 'object-inspector-app)
      (%mark-single-window-dirty session win)))
  (let ((win (shelf-picker-window)))
    (when win
      (let* ((app (native-window-app win))
             (old (nth (meta-run-selected-index app) (meta-run-results app))))
        (update-meta-run-picker win (shelf-candidates session) *shelf-empty-text*)
        (when old
          (let ((index (position (palette-item-object old) (meta-run-results app)
                                 :key #'palette-item-object)))
            (when index (setf (meta-run-selected-index app) index))))))))

(define-command toggle-shelf-history ((object presentation-object)) ()
  "Pause or resume automatic Object Shelf history. Manual pins stay available."
  (declare (ignore object))
  (when (generix.shelf:available-p *active-session*)
    (push-notification :app-name "Object Shelf"
                       :summary (if (generix.shelf:toggle-history *active-session*)
                                    "Recent paused" "Recent resumed"))))

(defun clear-shelf-history (session)
  (when (generix.shelf:external-p session)
    (generix.shelf:set-external-history session nil))
  (let ((picker (shelf-picker-window)))
    (when picker (meta-run-close-if-open (native-window-app picker))))
  (generix.shelf:clear-recent session)
  (dolist (win (session-native-windows session))
    (let ((app (native-window-app win)))
      (when (and (typep app 'object-inspector-app) (generix.apps::inspector-layout app))
        (let ((warning (generix.ui:ui-find-node (generix.apps::inspector-layout app) :shelf-warning)))
          (when warning (setf (generix.ui:ui-visible-p warning) nil)))
        (setf (generix.apps::shelf-expanded app) nil)
        (generix.apps::forget-shelf-selection app)
        (generix.apps::refresh-shelf app (generix.shelf:session-shelf session))))))

(pushnew 'clear-shelf-history *privacy-hooks*)

(defun next-output (engine current)
  (let* ((outputs (engine-list-outputs engine))
         (tail (member current outputs :key #'output-entry-id)))
    (or (second tail) (first outputs))))

(define-command focus-next-output ((ignored presentation-object)) ()
  "Focus a window on the next connected output, or select that output for new windows."
  (declare (ignore ignored))
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (dest (next-output eng (generix.tier1::new-window-output-id eng))))
      (when dest
        (setf (engine-focused-output-id eng) (output-entry-id dest))
        (let ((entry (find (output-entry-id dest) (engine-list-active-surfaces eng) :key #'surface-entry-output-id)))
          (if entry (invoke-command 'focus-window entry)
              (let ((old-foc (engine-focused-surface-id eng)))
                (setf (engine-focused-surface-id eng) +hal-handle-null+)
                (backend-focus-surface (session-backend *active-session*) 0 +hal-handle-null+)
                (sync-input-grab *active-session*)
                (%mark-focus-transition-dirty *active-session* old-foc +hal-handle-null+))))
        dest))))

(defun transfer-to-display (engine sid oid)
  ;; Handles, not recycled registry slots or current focus, identify both
  ;; endpoints across dismissal of Meta-Run and possible output hotplug.
  (when (and *active-session* (eq engine (session-engine *active-session*)))
    (let ((entry (generix.tier1::%find-surface-entry engine sid))
          (dest (engine-find-output engine oid)))
      (when (and entry dest (eq (surface-entry-activity entry) (engine-active-activity engine)))
        (unless (= oid (surface-entry-output-id entry))
          (engine-move-to-output engine entry dest)
          (%mark-all-native-dirty *active-session*))
        (invoke-command 'focus-window entry)))))

(defun display-command-items (engine &key editor-app)
  (declare (ignore editor-app))
  (let* ((focus (and engine (focused-entry engine)))
         (sid (and focus (getf (surface-entry-ext focus) :meta-run-return-focus
                              (surface-entry-id focus)))))
    (when (and sid (generix.tier1::%find-surface-entry engine sid))
      (loop for output in (engine-list-outputs engine) for n from 1
            collect (let ((oid (output-entry-id output)))
                      (make-instance 'palette-item :kind :cmd
                        :label (format nil "Send window to display ~D" n)
                        :detail (format nil "~Dx~D at ~D, ~D" (output-entry-width output)
                                        (output-entry-height output) (output-entry-x output)
                                        (output-entry-y output))
                        :object (find-command 'send-window-to-display)
                        :action-fn (lambda () (transfer-to-display engine sid oid))))))))

(define-meta-run-provider :display-commands
  :category :cmds :priority 49 :collector 'display-command-items
  :documentation "Send the focused window to a connected display by number.")

(define-command send-window-to-display ((number presentation-object))
    (:keybinding "Super-Ctrl-1..9")
  "Send the focused window to a one-based display number, or choose a display in Meta-Run."
  (when *active-session*
    (let* ((eng (session-engine *active-session*)) (entry (focused-entry eng)))
      (when entry
        (cond ((null number)
               (open-meta-run-picker "Send window to display" (display-command-items eng)))
              ((typep number '(integer 1 *))
               (let ((dest (nth (1- number) (engine-list-outputs eng))))
                 (when dest
                   (transfer-to-display eng (surface-entry-id entry) (output-entry-id dest))))))))))

(define-command move-window-to-next-output ((win desktop-window)) ()
  "Transfer WIN (or the focused window) to the next connected output."
  (when *active-session*
    (let* ((eng (session-engine *active-session*)) (entry (or win (focused-entry eng)))
           (dest (and entry (next-output eng (surface-entry-output-id entry)))))
      (when dest
        (engine-move-to-output eng entry dest)
        (invoke-command 'focus-window entry)))))

(define-command focus-window ((win desktop-window))
    (:keybinding nil)
  "Focus and raise the given desktop window."
  (when (and *active-session* (typep win 'surface-entry))
    (let* ((eng (session-engine *active-session*))
           (old-foc (engine-focused-surface-id eng))
           (new-foc (surface-entry-id win)))
      (when (surface-parked-p win)
        (engine-unpark-window eng new-foc)
        (%mark-all-native-dirty *active-session*))
      (setf (engine-focused-surface-id eng) new-foc)
      (when (surface-entry-floating-p win)
        (engine-raise-window eng new-foc))
      (%sync-focus-to-backend *active-session*)
      (%mark-focus-transition-dirty *active-session* old-foc new-foc)))
  win)

(define-command toggle-fullscreen ((win desktop-window))
    (:keybinding "Super-f")
  "Toggle true edge-to-edge fullscreen on WIN (or the currently focused window)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (sid (if (typep win 'surface-entry)
                    (surface-entry-id win)
                    (engine-focused-surface-id eng))))
      (when (/= sid +hal-handle-null+)
        (prog1 (engine-toggle-fullscreen eng sid)
          (%mark-all-native-dirty *active-session*))))))

(define-command volume-up ((ignored presentation-object))
    (:keybinding "XF86AudioRaiseVolume")
  "Raise PipeWire default audio sink volume by 5%."
  (declare (ignore ignored))
  (multiple-value-bind (pct muted) (audio-adjust-volume 5)
    (when (and *active-session* (session-front-panel *active-session*))
      (setf (front-panel-dirty-p (session-front-panel *active-session*)) t))
    (values pct muted)))

(define-command volume-down ((ignored presentation-object))
    (:keybinding "XF86AudioLowerVolume")
  "Lower PipeWire default audio sink volume by 5%."
  (declare (ignore ignored))
  (multiple-value-bind (pct muted) (audio-adjust-volume -5)
    (when (and *active-session* (session-front-panel *active-session*))
      (setf (front-panel-dirty-p (session-front-panel *active-session*)) t))
    (values pct muted)))

(define-setting :lock-passphrase string ""
  "Optional passphrase required to unlock the Motif session lock screen (empty = Return unlocks).")

(define-setting :xkb-options string ""
  "Live XKB keyboard options string (e.g. \"ctrl:nocaps\" for CapsLock -> L_Ctrl, \"ctrl:swapcaps\", or \"\").")

(define-command volume-mute ((ignored presentation-object))
    (:keybinding "XF86AudioMute")
  "Toggle mute on the PipeWire default audio sink."
  (declare (ignore ignored))
  (multiple-value-bind (pct muted) (audio-toggle-mute)
    (when (and *active-session* (session-front-panel *active-session*))
      (setf (front-panel-dirty-p (session-front-panel *active-session*)) t))
    (values pct muted)))

(define-command media-play-pause ((ignored presentation-object))
    (:keybinding "XF86AudioPlay")
  "Toggle playback on the active media deck via *MEDIA-COMMAND-FN*."
  (declare (ignore ignored))
  (dispatch-media-command :play-pause))

(define-command media-pause ((ignored presentation-object))
    (:keybinding "XF86AudioPause")
  "Pause playback on the active media deck via *MEDIA-COMMAND-FN*."
  (declare (ignore ignored))
  (dispatch-media-command :pause))

(define-command media-stop ((ignored presentation-object))
    (:keybinding "XF86AudioStop")
  "Stop playback on the active media deck via *MEDIA-COMMAND-FN*."
  (declare (ignore ignored))
  (dispatch-media-command :stop))

(define-command media-next ((ignored presentation-object))
    (:keybinding "XF86AudioNext")
  "Skip to the next track on the active media deck via *MEDIA-COMMAND-FN*."
  (declare (ignore ignored))
  (dispatch-media-command :next))

(define-command media-prev ((ignored presentation-object))
    (:keybinding "XF86AudioPrev")
  "Return to the previous track on the active media deck via *MEDIA-COMMAND-FN*."
  (declare (ignore ignored))
  (dispatch-media-command :prev))

(define-command lock-session ((ignored presentation-object))
    (:keybinding "Super-Ctrl-l")
  "Engage the Motif workstation session lock screen (hides all windows & grabs input)."
  (declare (ignore ignored))
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (%stop-screensaver *active-session*)
      (%disarm-key-repeat *active-session*)
      (when (quit-confirmation-p *active-session*) (dismiss-quit-confirmation *active-session*))
      (close-desktop-menu *active-session*)
      (close-presentation-menu *active-session*)
      (close-keymap-overlay *active-session*)
      (generix.palette:meta-run-cancel-target-pick eng)
      (when (menu-target *active-session*) (close-window-menu *active-session*))
      (when (generix.overview:overview-visible-p (session-overview *active-session*))
        (generix.overview:overview-close (session-overview *active-session*) eng))
      (when (generix.screenshot-overlay:screenshot-overlay-active-p (session-screenshot-overlay *active-session*))
        (close-screenshot-overlay *active-session* :cancel-p t))
      (when (hud-probe-mode-p (session-hud *active-session*)) (set-inspection-mode *active-session* nil))
      (setf (inspect-press *active-session*) nil)
      (when (switcher-ids *active-session*) (finish-switcher *active-session* nil))
      (setf (engine-locked-p eng) t
            (%session-lock-input *active-session*) ""
            (%session-lock-status *active-session*) ""
            (%session-lock-dirty-p *active-session*) t)
      (clear-private-state *active-session*)
      (cancel-ui-capture *active-session*)
      (%end-window-drag *active-session*)
      (sync-input-grab *active-session*)
      (backend-focus-surface (engine-backend eng) 0 +hal-handle-null+)
      (engine-mark-dirty eng)
      t)))

(define-command unlock-session ((ignored presentation-object))
    ()
  "Unlock the Motif workstation session lock screen."
  (declare (ignore ignored))
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (setf (session-last-input *active-session*) (get-internal-real-time)
            (engine-locked-p eng) nil
            (%session-lock-input *active-session*) ""
            (%session-lock-status *active-session*) ""
            (%session-lock-dirty-p *active-session*) nil)
      (%release-lock-screen-resources *active-session*)
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
      t)))

(define-command notify-user ((summary string))
    ()
  "Display a Motif/Genera desktop notification toast with SUMMARY."
  (push-notification :app-name "generix"
                     :summary (if (and (stringp summary) (> (length summary) 0)) summary "Notification")
                     :body "Click to dismiss"))

(defun %clear-session-native-win-ref (session nw)
  "Clear any cached singleton window slot on SESSION pointing to NW after it closes."
  (when (eq (session-listener-win session) nw)  (setf (session-listener-win session) nil))
  (when (eq (session-inspector-win session) nw) (setf (session-inspector-win session) nil))
  (when (eq (session-editor-win session) nw)    (setf (session-editor-win session) nil))
  (when (eq (session-workbench-win session) nw) (setf (session-workbench-win session) nil))
  (when (eq (session-side2-win session) nw)     (setf (session-side2-win session) nil))
  (when (member nw (session-side2-detached-windows session) :test #'eq)
    (setf (session-side2-detached-windows session)
          (remove nw (session-side2-detached-windows session) :test #'eq)))
  (when (eq (session-shell-win session) nw)     (setf (session-shell-win session) nil))
  (when (eq (session-palette-win session) nw)   (setf (session-palette-win session) nil))
  (when (eq (session-launcher-win session) nw)  (setf (session-launcher-win session) nil))
  (when (eq (session-settings-win session) nw)  (setf (session-settings-win session) nil)))

(defun %on-native-window-destroyed (win engine)
  "Remove a destroyed NATIVE-LISP-WINDOW from the active session's registries,
unless the Super-Workbench is being stowed while keeping its model alive."
  (let ((session *active-session*))
    (when (and session (eq engine (session-engine session)))
      (unless (and (typep (native-window-app win) 'generix.workbench:workbench-app)
                   generix.workbench::*stowing*)
        (%clear-session-native-win-ref session win)
        (setf (session-native-windows session)
              (remove win (session-native-windows session)))
        (when (eq (hover-window session) win)
          (setf (hover-window session) nil))))))

(setf generix.windows::*on-native-window-destroyed* '%on-native-window-destroyed)

(defun finish-parking (session entry)
  (when (or (eq entry (%session-pending-drag-surf session))
            (= (surface-entry-id entry) (%session-drag-surface-id session)))
    (%end-window-drag session))
  (when (and (hover-window session) (eq (surface-entry-peer entry) (hover-window session)))
    (%change-hover-window session nil))
  (when (eq entry (%session-shade-anim-entry session))
    (setf (%session-shade-anim-entry session) nil))
  (%sync-focus-to-backend session)
  (%mark-all-native-dirty session)
  entry)

(define-command park-in-shadow-realm ((win desktop-window))
    (:keybinding "Super+Shift+P")
  "Hide this window on every monitor and keep it running. Bring it back with Meta-Run."
  (when *active-session*
    (let* ((engine (session-engine *active-session*))
           (entry (or win (focused-entry engine))))
      (when (and (typep entry 'surface-entry)
                 (engine-park-window engine (surface-entry-id entry)))
        (finish-parking *active-session* entry)))))

(define-command close-window ((win desktop-window))
    (:keybinding "Super-q")
  "Close the window, or return a background app to the Shadow Realm."
  (when *active-session*
    (let ((entry (or win (focused-entry (session-engine *active-session*)))))
      (if (and (typep entry 'surface-entry) (surface-park-on-close-p entry))
          (park-in-shadow-realm entry)
          (close-window-without-parking win)))))

(define-command close-window-without-parking ((win desktop-window)) ()
  "Ask this window to close cleanly, bypassing its Shadow Realm preference."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (target (if (typep win 'surface-entry)
                       win
                       (find (engine-focused-surface-id eng)
                             (engine-list-active-surfaces eng)
                             :key #'surface-entry-id))))
      (when (typep target 'surface-entry)
        (if (eq (surface-entry-kind target) :foreign)
            (backend-close-surface (session-backend *active-session*) (surface-entry-id target))
            (when (typep (surface-entry-peer target) 'native-lisp-window)
              (let ((nw (surface-entry-peer target)))
                (window-close-request nw eng)
                (%clear-session-native-win-ref *active-session* nw)
                (setf (session-native-windows *active-session*)
                      (remove nw (session-native-windows *active-session*))))))
        (when (session-hud *active-session*)
          (setf (hud-dirty-p (session-hud *active-session*)) t))
        (%sync-focus-to-backend *active-session*)
        (%mark-all-native-dirty *active-session*))
      target)))

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Inspect any live desktop presentation object in the Object Inspector."
  (when *active-session*
    (when (and (eq (session-workspace-mode *active-session*) :workspace)
               (not (native-window-live-p (session-inspector-win *active-session*))))
      (invoke-command 'open-inspector nil))
    (%session-inspect *active-session* obj))
  obj)

(defun switch-output-layout (session oid mode)
  "Cycle or set an explicitly pinned output, or the shared Activity layout it follows."
  (let* ((eng (session-engine session))
         (hud (session-hud session))
         (output (and (engine-output-layout-override eng oid) (engine-find-output eng oid)))
         (cur (engine-output-layout-mode eng oid))
         (activity (engine-find-activity eng (engine-active-activity eng)))
         (toggle (case mode ((:toggle-monocle :toggle-tabbed) :tabbed)
                            (:toggle-floating-layout :floating)))
         (previous (if output (getf (output-entry-ext output) :previous-layout :bsp)
                       (generix.tier1::activity-previous-layout activity)))
         (next (cond (toggle (if (eq cur toggle) (normalize-layout-mode previous) toggle))
                     ((member mode '(nil :cycle))
                      (ecase cur (:bsp :tabbed) (:tabbed :floating) (:floating :bsp)))
                     (t (normalize-layout-mode mode)))))
    (when (and toggle (not (eq cur toggle)))
      (if output (setf (getf (output-entry-ext output) :previous-layout) cur)
          (setf (generix.tier1::activity-previous-layout activity) cur)))
    (if output (engine-set-output-layout-mode eng oid next)
        (engine-set-layout-mode eng next))
    (when hud
      (setf (hud-last-action hud) (format nil "> (SWITCH-LAYOUT-MODE ~S)" next)
            (hud-dirty-p hud) t))
    (%mark-all-native-dirty session)
    next))

(define-command switch-layout-mode ((mode presentation-object))
    (:keybinding "Super-Tab")
  "Select or cycle the focused display's layout. Unpinned displays share the Activity layout."
  (when *active-session*
    (switch-output-layout *active-session*
                          (generix.tier1::new-window-output-id (session-engine *active-session*)) mode)))

(define-command cycle-layout-mode ((object presentation-object)) ()
  "Cycle BSP, tabbed and floating on the focused display."
  (declare (ignore object)) (switch-layout-mode :cycle))

(defun %trigger-bsp-swap-flash (session &optional entry)
  "Trigger a brief 180ms wireframe flash over the swapped BSP slot + tactile :swap cue."
  (when session
    (let* ((eng (session-engine session))
           (target (or entry (focused-entry eng))))
      (when (and target (surface-entry-active-p target))
        (let ((r (engine-swap-flash-rect eng)))
          (setf (aref r 0) (float (surface-entry-x target) 1.0f0)
                (aref r 1) (float (surface-entry-y target) 1.0f0)
                (aref r 2) (float (surface-entry-width target) 1.0f0)
                (aref r 3) (float (surface-entry-height target) 1.0f0)))
        (generix.motion:motion-start :bsp-swap-flash 1.0f0 0.0f0 :profile :snappy :duration-ms 180)
        (setf (engine-swap-flash-rgba eng)
              (if (generix.motion:motion-active-p :bsp-swap-flash) #xF5B942D8 0))
        (generix.sound:play-ui-sound :swap)
        (engine-mark-dirty eng)
        t))))

(define-command bsp-rotate-window ((delta presentation-object)) (:keybinding "Super+Shift+Tab")
  "Rotate the focused tile through the output's BSP leaves by DELTA (default one)."
  (when *active-session*
    (let ((res (engine-bsp-rotate-position (session-engine *active-session*) (or delta 1))))
      (when res (%trigger-bsp-swap-flash *active-session*))
      res)))

(define-command bsp-move-to-corner ((corner presentation-object)) ()
  "Exchange the focused tile with :TOP-LEFT, :TOP-RIGHT, :BOTTOM-LEFT or :BOTTOM-RIGHT."
  (when (and *active-session* corner)
    (let ((res (engine-bsp-move-to-corner (session-engine *active-session*) corner)))
      (when res (%trigger-bsp-swap-flash *active-session*))
      res)))

(define-command bsp-swap-windows ((first desktop-window) (second desktop-window)) ()
  "Exchange two tiles on one output. Accept window presentations or surface IDs."
  (when (and *active-session* first second)
    (flet ((id (w) (if (typep w 'surface-entry) (surface-entry-id w) w)))
      (let ((res (engine-bsp-swap-windows (session-engine *active-session*) (id first) (id second))))
        (when res (%trigger-bsp-swap-flash *active-session* (when (typep first 'surface-entry) first)))
        res))))

(define-command bsp-flip-split ((scope presentation-object))
    (:keybinding "Super+x")
  "Flip the BSP root split (default :ROOT) or :PARENT split, swapping its two subtrees (e.g. 2-left/1-right <-> 1-left/2-right)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (target (if (member scope '(:root :parent)) scope :root))
           (res (engine-bsp-flip-split eng :scope target)))
      (when res
        (%trigger-bsp-swap-flash *active-session*)
        (%mark-all-native-dirty *active-session*))
      res)))

(define-command bsp-flip-parent-split ((ignored presentation-object))
    (:keybinding "Super+Alt+x")
  "Flip the immediate parent BSP split of the focused window."
  (declare (ignore ignored))
  (bsp-flip-split :parent))

(define-command bsp-toggle-split-axis ((ignored presentation-object))
    (:keybinding "Super+v")
  "Toggle the focused tile's parent BSP split between horizontal (side-by-side) and vertical (stacked)."
  (declare (ignore ignored))
  (when *active-session*
    (let ((res (engine-bsp-toggle-split-axis (session-engine *active-session*))))
      (when res
        (%trigger-bsp-swap-flash *active-session*)
        (%mark-all-native-dirty *active-session*))
      res)))

(define-command bsp-rotate-tree ((ignored presentation-object))
    (:keybinding "Super+Alt+r")
  "Rotate the entire BSP split tree 90 degrees clockwise on the focused output."
  (declare (ignore ignored))
  (when *active-session*
    (let ((res (engine-bsp-rotate-tree (session-engine *active-session*))))
      (when res
        (%trigger-bsp-swap-flash *active-session*)
        (%mark-all-native-dirty *active-session*))
      res)))

(define-command bsp-resize-split-grow ((delta presentation-object))
    (:keybinding "Super+]")
  "Grow the first child's BSP split ratio at the focused tile's parent by DELTA (default +5%)."
  (when *active-session*
    (let ((res (engine-bsp-resize-split (session-engine *active-session*)
                                        (if (realp delta) delta 0.05f0))))
      (when res (%mark-all-native-dirty *active-session*))
      res)))

(define-command bsp-resize-split-shrink ((delta presentation-object))
    (:keybinding "Super+[")
  "Shrink the first child's BSP split ratio at the focused tile's parent by DELTA (default -5%)."
  (when *active-session*
    (let ((res (engine-bsp-resize-split (session-engine *active-session*)
                                        (if (realp delta) (- (abs delta)) -0.05f0))))
      (when res (%mark-all-native-dirty *active-session*))
      res)))

(define-command bsp-equalize ((ignored presentation-object))
    (:keybinding "Super+=")
  "Reset every BSP split ratio on the focused output back to an even 50/50 balance."
  (declare (ignore ignored))
  (when *active-session*
    (let ((res (engine-bsp-equalize (session-engine *active-session*))))
      (when res
        (%trigger-bsp-swap-flash *active-session*)
        (%mark-all-native-dirty *active-session*))
      res)))

(define-command toggle-mission-control ((ignored presentation-object))
    (:keybinding "Super+w")
  "Toggle the Mission Control / Exposé overview showing live window thumbnails and all Activities."
  (declare (ignore ignored))
  (let ((s *active-session*))
    (when (and s (eq (session-workspace-mode s) :workspace))
      (let ((eng (session-engine s))
            (ov (session-overview s)))
        (unless (or (engine-locked-p eng) (quit-confirmation-p s))
          (%disarm-key-repeat s)
          (cancel-ui-capture s)
          (%end-window-drag s)
          (close-desktop-menu s)
          (close-presentation-menu s)
          (close-keymap-overlay s)
          (generix.palette:meta-run-cancel-target-pick eng)
          (when (menu-target s) (close-window-menu s))
          (when (switcher-ids s) (finish-switcher s nil))
          (when (session-front-panel s) (front-panel-close-drawers (session-front-panel s)))
          (let ((mr (generix.palette:meta-run-window)))
            (when mr (generix.palette:meta-run-close-if-open (native-window-app mr))))
          (prog1 (generix.overview:overview-toggle ov eng)
            (sync-input-grab s)
            (%sync-overview s :force t)
            (%mark-all-native-dirty s)))))))

(defun report-brightness (level)
  (notify-user (if level (format nil "Brightness ~D%" level) "Backlight unavailable"))
  level)

(define-command brightness-up ((object presentation-object)) (:keybinding "XF86MonBrightnessUp")
  "Raise display brightness by five percentage points."
  (declare (ignore object)) (report-brightness (generix.brightness:brightness-up)))

(define-command brightness-down ((object presentation-object)) (:keybinding "XF86MonBrightnessDown")
  "Lower display brightness by five percentage points."
  (declare (ignore object)) (report-brightness (generix.brightness:brightness-down)))

(defun list-activities (&key (session *active-session*))
  "Return this session's descriptors in Front Panel order."
  (let ((engine (session-engine session)))
    (loop for key in (engine-activities engine) collect (engine-find-activity engine key))))

(defun create-activity (name &key (session *active-session*) (layout (engine-layout-mode (session-engine session))))
  "Append a keyword-named workspace and return its live descriptor."
  (prog1 (engine-create-activity (session-engine session) name :layout layout)
    (%mark-bar-dirty session)
    (auto-save-user-config)))

(defun rename-activity (activity new-name &key (session *active-session*))
  "Rename a workspace in place. Listener splices continue to denote the same object."
  (prog1 (engine-rename-activity (session-engine session) activity new-name)
    (%mark-bar-dirty session)
    (auto-save-user-config)))

(define-command rename-current-activity ((object presentation-object)) ()
  "Rename the current Activity in the Front Panel. Right-click a rocker to rename that Activity."
  (let* ((session *active-session*)
         (eng (and session (session-engine session)))
         (fp (and session (session-front-panel session)))
         (target (and fp (engine-find-activity eng (or object (engine-active-activity eng))))))
    (when target
      (%disarm-key-repeat session)
      (generix.front-panel::bar-focus fp nil nil)
      (setf (generix.front-panel::rename-target fp) target
            (generix.front-panel::rename-text fp) "" (front-panel-dirty-p fp) t)
      (sync-input-grab session)
      target)))

(defun delete-activity (activity &key (session *active-session*))
  "Move the residents of ACTIVITY to the home workspace."
  (prog1 (engine-delete-activity (session-engine session) activity)
    (%sync-focus-to-backend session)
    (%mark-all-native-dirty session)
    (auto-save-user-config)))

(defmethod generix.apps::render-inspection ((activity activity-descriptor) (body generix.apps::item-list))
  (generix.apps::show-rows body (list (format nil "Activity   ~S" (activity-name activity))
                                      (format nil "Preferred layout   ~S" (activity-layout activity)))))

(defvar *window-rules* nil "Ordered (name . property-list) definitions, retained across a live reload.")

(defun register-window-rule (name &rest options &key app-id title activity
                                  (floating-p nil float-given) snap (fullscreen nil fullscreen-given))
  (check-type name symbol)
  (unless (or app-id title) (error "Rule ~S needs :APP-ID or :TITLE." name))
  (dolist (pattern (remove nil (list app-id title)))
    (unless (and (stringp pattern) (plusp (length pattern))) (error "Invalid pattern ~S" pattern)))
  (when activity (check-type activity keyword))
  (when snap (check-type snap (member :left :right :top-left :top-right :bottom-left :bottom-right :maximize)))
  (when float-given (check-type floating-p boolean))
  (when fullscreen-given (check-type fullscreen boolean))
  (unless (or activity snap float-given fullscreen-given) (error "Rule ~S has no action." name))
  (let ((existing (assoc name *window-rules*)))
    (if existing (setf (cdr existing) options)
        (setf *window-rules* (append *window-rules* (list (cons name options))))))
  name)

(defmacro define-window-rule (name &rest options)
  "Define or replace NAME in place. Both optional substring filters must match.
Matching rules run in definition order. :ACTIVITY creates a missing target.
:SNAP floats the window. A later rule can override an earlier action."
  `(register-window-rule ',name ,@options))

(defun list-window-rules ()
  "Return copies of the named rule definitions in application order."
  (copy-tree *window-rules*))

(defun remove-window-rule (name)
  (when (assoc name *window-rules*)
    (setf *window-rules* (remove name *window-rules* :key #'car))
    t))

(defun match-window-rules (app-id title)
  "Return matching definitions in application order."
  (loop for rule in *window-rules* for options = (cdr rule)
        for id = (getf options :app-id) for caption = (getf options :title)
        when (and (or (null id) (search id app-id :test #'char-equal))
                  (or (null caption) (search caption title :test #'char-equal)))
          collect rule))

(defun apply-mapped-window-rules (engine entry)
  (let ((sid (surface-entry-id entry)))
    (dolist (rule (match-window-rules (surface-entry-app-id entry) (surface-entry-title entry)))
      (let ((options (cdr rule)))
        (when (getf options :activity)
          (engine-move-surface-to-activity engine sid (getf options :activity)))
        (unless (eq :absent (getf options :floating-p :absent))
          (engine-set-floating engine sid (getf options :floating-p)))
        (when (getf options :snap)
          (engine-snap-window engine sid (getf options :snap) :force-maximize-p t))
        (when (and (not (eq :absent (getf options :fullscreen :absent)))
                   (or (getf options :fullscreen) (= sid (engine-fullscreen-surface-id engine))))
          (engine-set-fullscreen engine sid (getf options :fullscreen)))))))

(setf *window-mapped-hook* 'apply-mapped-window-rules)

(defun shortcut-activity (engine designator)
  ;; Numeric WM bindings follow rocker order through rename and deletion.
  (if (typep designator '(integer 1 4)) (nth (1- designator) (engine-activities engine)) designator))

(define-command switch-activity ((activity desktop-activity))
    (:keybinding "Super-1..4")
  "Switch the active Genera Activity / workspace."
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (setf activity (shortcut-activity eng activity))
      (unless activity (return-from switch-activity nil))
      (close-desktop-menu *active-session*)
      (close-presentation-menu *active-session*)
      (close-keymap-overlay *active-session*)
      (generix.palette:meta-run-cancel-target-pick eng)
      (engine-set-activity eng activity)
      (when (fboundp 'generix.workbench:sync-super-workbench-activity)
        (generix.workbench:sync-super-workbench-activity activity))
      (when (fboundp 'generix.side2:side2-on-activity-switched)
        (generix.side2:side2-on-activity-switched activity))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
      activity)))

(define-command move-window-to-activity ((win desktop-window) (activity desktop-activity))
    (:keybinding nil)
  "Move WIN to the target Genera Activity."
  (when (and *active-session* (typep win 'surface-entry))
    (engine-move-surface-to-activity (session-engine *active-session*)
                                     (surface-entry-id win) activity)
    (%sync-focus-to-backend *active-session*)
    (%mark-all-native-dirty *active-session*)
    win))

(define-command move-focused-to-activity ((activity desktop-activity))
    (:keybinding "Super-Shift-1..4")
  "Send the currently focused window to target Genera Activity or numbered rocker."
  (when *active-session*
    (setf activity (shortcut-activity (session-engine *active-session*) activity))
    (unless activity (return-from move-focused-to-activity nil))
    (let* ((eng (session-engine *active-session*))
           (fid (engine-focused-surface-id eng))
           (win (or (find fid (engine-list-active-surfaces eng) :key #'surface-entry-id)
                    (first (engine-list-active-surfaces eng)))))
      (when win
        (engine-move-surface-to-activity eng (surface-entry-id win) activity)
        (%sync-focus-to-backend *active-session*)
        (%mark-all-native-dirty *active-session*)
        (when (session-front-panel *active-session*)
          (front-panel-set-mouse-doc
           (session-front-panel *active-session*)
           (format nil "Moved ~S -> ~S" (surface-entry-title win) activity)
           "Switch with Super+1..4" "Focus" "Inspect" win))
        win))))

(define-command focus-next-window ((obj presentation-object))
    (:keybinding "Super-j")
  "Move focus to the next window in the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (old-foc (engine-focused-surface-id eng))
           (w (engine-focus-next eng)))
      (%sync-focus-to-backend *active-session*)
      (%mark-focus-transition-dirty *active-session* old-foc (engine-focused-surface-id eng))
      w)))

(define-command focus-prev-window ((obj presentation-object))
    (:keybinding "Super-k")
  "Move focus to the previous window in the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (old-foc (engine-focused-surface-id eng))
           (w (engine-focus-prev eng)))
      (%sync-focus-to-backend *active-session*)
      (%mark-focus-transition-dirty *active-session* old-foc (engine-focused-surface-id eng))
      w)))

(define-command promote-master ((obj presentation-object))
    (:keybinding "Super-Shift-Return")
  "Promote OBJ (or the focused window) into the master slot of the active Activity."
  (when *active-session*
    (let* ((sid (when (typep obj 'surface-entry) (surface-entry-id obj)))
           (w (engine-promote-to-master (session-engine *active-session*) sid)))
      (%mark-all-native-dirty *active-session*)
      w)))

(define-command toggle-floating ((obj presentation-object))
    (:keybinding "Super-Shift-Space")
  "Toggle floating vs tiled mode for OBJ (or the currently focused window)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (sid (or (when (typep obj 'surface-entry) (surface-entry-id obj))
                    (let ((fid (engine-focused-surface-id eng)))
                      (if (/= fid +hal-handle-null+)
                          fid
                          (let ((first-w (first (engine-list-active-surfaces eng))))
                            (when first-w (surface-entry-id first-w)))))))
           (w (when sid (engine-toggle-floating eng sid))))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
      w)))

(define-command snap-window ((region presentation-object))
    (:keybinding "Super-Arrows / Super-u/o/n/.")
  "Snap the focused window to REGION (:LEFT, :RIGHT, :TOP, :BOTTOM, :TOP-LEFT, :TOP-RIGHT, :BOTTOM-LEFT, :BOTTOM-RIGHT, :MAXIMIZE, :CENTER)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (fid (engine-focused-surface-id eng))
           (sid (if (/= fid +hal-handle-null+)
                    fid
                    (let ((first-w (first (engine-list-active-surfaces eng))))
                      (when first-w (surface-entry-id first-w)))))
           (reg (if (keywordp region) region :center))
           (w (when sid (engine-snap-window eng sid reg))))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
      w)))

(defun move-focused-tile (direction snap-region)
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (if (eq (engine-focused-layout-mode eng) :bsp)
          (let ((res (engine-bsp-move-window eng direction)))
            (when res (%trigger-bsp-swap-flash *active-session*))
            res)
          (snap-window snap-region)))))

(define-command move-window-left ((object presentation-object)) (:keybinding "Super+Shift+Left")
  "Move the focused BSP tile left. Outside BSP, snap to the top-left region."
  (declare (ignore object)) (move-focused-tile :left :top-left))

(define-command move-window-right ((object presentation-object)) (:keybinding "Super+Shift+Right")
  "Move the focused BSP tile right. Outside BSP, snap to the top-right region."
  (declare (ignore object)) (move-focused-tile :right :top-right))

(define-command move-window-up ((object presentation-object)) (:keybinding "Super+Shift+Up")
  "Move the focused BSP tile up. Outside BSP, snap to the top region."
  (declare (ignore object)) (move-focused-tile :up :top))

(define-command move-window-down ((object presentation-object)) (:keybinding "Super+Shift+Down")
  "Move the focused BSP tile down. Outside BSP, snap to the bottom region."
  (declare (ignore object)) (move-focused-tile :down :bottom))

(define-command raise-window ((win desktop-window))
    (:keybinding nil)
  "Raise floating window WIN to the top of the Z-order stack."
  (when (and *active-session* (typep win 'surface-entry))
    (let ((w (engine-raise-window (session-engine *active-session*) (surface-entry-id win))))
      (%mark-single-window-dirty *active-session* win :preserve-damage-p t)
      w)))

(define-command reset-layout-hook ((hook presentation-object))
    (:keybinding "Ctrl-Alt-Del")
  "Reset a tripped layout circuit breaker back to its last known good implementation."
  (declare (ignore hook))
  (when *active-session*
    (let ((eng (session-engine *active-session*))
          (hud (session-hud *active-session*)))
      (reset-guarded-hook (engine-layout-hook eng))
      (when hud
        (setf (hud-last-action hud) "> (RESET-GUARDED-HOOK :LAYOUT-FRAME)"
              (hud-dirty-p hud) t))
      (%mark-all-native-dirty *active-session*)))
  t)

(defun set-inspection-mode (session enabled)
  (setf *inspection-mode-p* enabled
        (hud-probe-mode-p (session-hud session)) enabled
        (engine-highlighted-surface-id (session-engine session)) +hal-handle-null+)
  (cancel-ui-capture session)
  (%disarm-key-repeat session)
  (sync-input-grab session)
  (%mark-all-native-dirty session)
  enabled)

(define-command toggle-inspection-mode ((ignored presentation-object)) (:keybinding "Super+?")
  "Inspect the next object clicked, or press Escape to cancel."
  (declare (ignore ignored))
  (when *active-session*
    (set-inspection-mode *active-session* (not (hud-probe-mode-p (session-hud *active-session*))))))

(define-command toggle-probe-mode ((obj presentation-object)) ()
  "Toggle one-shot inspection (Visual Probe compatibility command)."
  (toggle-inspection-mode obj))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(toggle-xray-mode toggle-hover-peek)))

(define-command toggle-xray-mode ((ignored presentation-object))
    (:keybinding "Super-Shift-x")
  "Toggle live Chroma Lithograph Structural X-Ray blueprint outlines and geometry tags."
  (declare (ignore ignored))
  (let ((on-p (generix.litho-overlays:toggle-xray-mode-state)))
    (when *active-session*
      (generix.litho-overlays:sync-litho-overlays *active-session*)
      (engine-mark-dirty (session-engine *active-session*)))
    on-p))

(define-command toggle-hover-peek ((ignored presentation-object)) ()
  "Toggle Chroma Lithograph Presentation Hover Peek mode between :ALWAYS and :XRAY-ONLY."
  (declare (ignore ignored))
  (let* ((cur (if (find-setting :hover-peek-mode)
                  (setting-value :hover-peek-mode)
                  :xray-only))
         (next (if (eq cur :always) :xray-only :always)))
    (setf generix.litho-overlays:*hover-peek-enabled* t)
    (if (find-setting :hover-peek-mode)
        (setf (setting-value :hover-peek-mode) next)
        (setf generix.litho-overlays:*hover-peek-enabled* (eq next :always)))
    (unless (eq next :always)
      (generix.litho-overlays:dismiss-hover-peek))
    (when *active-session*
      (generix.litho-overlays:sync-litho-overlays *active-session*)
      (engine-mark-dirty (session-engine *active-session*)))
    next))

(define-command eval-listener ((app presentation-object))
    (:keybinding "Return")
  "Evaluate the active Presentation Listener's input buffer."
  (declare (ignore app))
  (when *active-session*
    (session-eval-listener-input *active-session*)))

(defun reveal-window (target &key bring-to output-id)
  "Follow a live native window or a saved surface ID in the active session.
With BRING-TO, move it to that Activity and, when supplied, OUTPUT-ID.
Without BRING-TO only parked windows move to OUTPUT-ID (defaulting to
the focused output). A pull to a disconnected output does nothing. Return TARGET on success,
or NIL for a stale reference or lost focus. A switch may already have run.
Successful focus alone says nothing about shading or occlusion."
  (let* ((session *active-session*)
         (engine (and session (session-engine session)))
         (id (cond ((integerp target) target)
                   ((native-window-live-p target) (surface-entry-id (window-entry target)))))
         (entry (and engine id (generix.tier1::%find-surface-entry engine id))))
    (flet ((same-window-p ()
             ;; Both commands can run hooks. A saved table entry alone may
             ;; already refer to another surface, even in the same Activity.
             (and (eq session *active-session*) (eq engine (session-engine session))
                  (eq entry (generix.tier1::%find-surface-entry engine id))
                  (or (integerp target)
                      (and (native-window-live-p target)
                           (eq entry (window-entry target))
                           (member target (session-native-windows session))))))
           (here-p () (eq (engine-active-activity engine) (surface-entry-activity entry))))
      (when (and entry (same-window-p)
                 (or (not (and bring-to output-id)) (engine-find-output engine output-id)))
        (when (surface-parked-p entry)
          (engine-unpark-window engine id :activity (or bring-to (engine-active-activity engine))
                                          :output-id output-id)
          (%mark-all-native-dirty session))
        (when (and bring-to (not (eq bring-to (surface-entry-activity entry))))
          (engine-move-surface-to-activity engine id bring-to)
          (%mark-all-native-dirty session))
        (unless (here-p)
          ;; Keep the Workbench and SIDE2 switch hooks on the normal command path.
          (invoke-command 'switch-activity (surface-entry-activity entry)))
        (when (and (same-window-p) (here-p))
          (when (and bring-to output-id)
            ;; The picker has already restored the old focus. Use its saved
            ;; destination, never the focus or a reusable output slot.
            (let ((dest (engine-find-output engine output-id))
                  (full (generix.tier1::%find-surface-entry engine (engine-fullscreen-surface-id engine))))
              (unless dest (return-from reveal-window nil))
              (when (and full (not (eq full entry)) (= output-id (surface-entry-output-id full))
                         (eq (engine-active-activity engine) (surface-entry-activity full)))
                (engine-set-fullscreen engine (surface-entry-id full) nil))
              (unless (= output-id (surface-entry-output-id entry))
                (engine-move-to-output engine entry dest)
                (%mark-all-native-dirty session))
              (when (surface-shaded-p entry) (invoke-command 'toggle-shade-window entry))))
          (invoke-command 'focus-window entry)
          (and (same-window-p) (here-p) (= id (engine-focused-surface-id engine))
               (or (not (and bring-to output-id)) (= output-id (surface-entry-output-id entry)))
               target))))))

(defun open-session-tool (application &key existing)
  "Launch APPLICATION or reveal EXISTING when it still belongs to this session.
Return the native window. Omitting EXISTING always creates a new instance."
  (let ((session *active-session*))
    (when session
      (let ((win (if (and (native-window-live-p existing)
                          (member existing (session-native-windows session)))
                     existing
                     (let ((new (launch-application application (session-engine session))))
                       (push new (session-native-windows session))
                       (%mark-all-native-dirty session)
                       new))))
        (reveal-window win)))))

(define-command launch-docs-window ((obj presentation-object))
    (:keybinding "Super-d")
  "Launch a tileable Document Examiner window in the active Activity."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let ((dw (launch-application 'document-examiner (session-engine *active-session*))))
      (push dw (session-native-windows *active-session*))
      (%mark-all-native-dirty *active-session*)
      dw)))

(define-command open-workbench ((obj presentation-object)) ()
  "Open or focus the Interactive Lisp Workbench."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (let* ((eng (session-engine session)) (win (session-workbench-win session))
             (was-live (native-window-live-p win)))
        (unless was-live
          (setf win (launch-application 'generix.workbench:lisp-workbench eng)
                (session-workbench-win session) win)
          (push win (session-native-windows session))
          (let ((app (native-window-app win)))
            (setf (generix.workbench::window-source app)
                  (lambda ()
                    (loop for entry in (engine-list-all-active-surfaces eng)
                          collect (list entry (surface-entry-title entry))))
                  (generix.workbench::repaint-workspace app) (lambda () (%mark-all-native-dirty session))
                  (generix.workbench::on-close app)
                  (lambda (closing)
                    (%clear-session-native-win-ref session closing)
                    (setf (session-native-windows session) (remove closing (session-native-windows session)))))
            (generix.workbench:refresh-explorer app)))
        (unless was-live (%mark-all-native-dirty session))
        (reveal-window win)))))

(define-command open-side2-mission-control ((obj presentation-object))
    (:keybinding "Super-a")
  "Open or focus Side2 Mission Control: side2d spaces, tabs, coding agents and their questions."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (let* ((eng (session-engine session)) (win (session-side2-win session))
             (was-live (native-window-live-p win)))
        (unless was-live
          (generix.side2-ui:ensure-side2-connection)
          (setf win (launch-application 'generix.side2-ui:side2-mission-control eng)
                (session-side2-win session) win)
          (push win (session-native-windows session))
          (setf (generix.side2-ui::owner-window (native-window-app win)) win
                (generix.side2-ui::on-close (native-window-app win))
                (lambda (closing)
                  (%clear-session-native-win-ref session closing)
                  (setf (session-native-windows session)
                        (remove closing (session-native-windows session))))))
        (unless was-live (%mark-all-native-dirty session))
        (reveal-window win)))))

(defun %open-session-detached-side2-window (scope &key (sidebar-only-p nil sidebar-only-supplied-p)
                                                       activity)
  "Spawn or focus a scoped detached Side2 NATIVE-LISP-WINDOW in *ACTIVE-SESSION*."
  (let ((session *active-session*))
    (when (and session scope (eq :workspace (session-workspace-mode session)))
      (let ((existing (generix.side2-ui:find-detached-side2-window scope session)))
        (when existing
          (when (and sidebar-only-supplied-p (eq :host (getf scope :kind)))
            (generix.side2-ui:set-side2-sidebar-only (native-window-app existing) sidebar-only-p))
          (return-from %open-session-detached-side2-window (reveal-window existing))))
      (generix.side2-ui:ensure-side2-connection)
      (let* ((eng (session-engine session))
             (sb-only (and (eq :host (getf scope :kind)) (not (null sidebar-only-p))))
             (app (make-instance 'generix.side2-ui:mission-control-app
                                 :detach-scope scope
                                 :sidebar-only-p sb-only
                                 :compact-chrome-p t
                                 :auto-claim-p t))
             (title (app-title app))
             (win (make-native-lisp-window eng app
                                           :title title
                                           :app-id "side2-detached"
                                           :activity (or activity (engine-active-activity eng)))))
        (setf (generix.side2-ui::detached-window app) win
              (generix.side2-ui::owner-window app) win
              (generix.side2-ui::on-close app)
              (lambda (closing)
                (%clear-session-native-win-ref session closing)
                (setf (session-native-windows session)
                      (remove closing (session-native-windows session)))))
        (push win (session-side2-detached-windows session))
        (push win (session-native-windows session))
        (%mark-all-native-dirty session)
        (reveal-window win)
        win))))

(setf generix.side2-ui::*open-detached-window-fn* #'%open-session-detached-side2-window)

(define-command open-editor ((obj presentation-object))
    ()
  "Open or focus the native Evil+chord Lisp Code Editor window."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (setf (session-editor-win session)
            (open-session-tool 'lisp-editor :existing (session-editor-win session))))))

(define-command edit-source ((target presentation-object))
    (:keybinding "M-.")
  "Open TARGET's source file and jump to its definition in the native Lisp Code Editor."
  (when *active-session*
    (let ((ew (invoke-command 'open-editor nil)))
      (when ew
        (let ((eapp (native-window-app ew)))
          (cond
            ((typep target '(or protocol-descriptor command-descriptor application-descriptor
                                setting-descriptor keymap-descriptor))
             (multiple-value-bind (path operator name) (generix.workbench-tour::doc-definition target)
               (declare (ignore operator))
               (if (and path (probe-file path))
                   (editor-open-file eapp path :symbol-name name)
                   (setf (editor-status-message eapp) "Source unavailable for this definition."))))
            ((typep target 'guarded-hook)
             (let ((sym (find-if #'symbolp
                                 (list (guarded-hook-last-good-fn target)
                                       (guarded-hook-active-fn target)
                                       (guarded-hook-fallback-fn target)))))
               (or (and sym (editor-jump-to-symbol eapp sym))
                   (let ((dir (if (generix.world:packaged-p)
                                  (or (generix.world:working-root) (generix.world:generation-root))
                                  (asdf:system-source-directory :generix))))
                     (let ((file (merge-pathnames "lisp/tier1.lisp" dir)))
                       (if (probe-file file)
                           (editor-open-file eapp file :symbol-name "default-tiled-layout")
                           (setf (editor-status-message eapp) "Layout source unavailable.")))))))
            ((typep target 'source-reference)
             (editor-open-file eapp (source-reference-path target)
                               :line (source-reference-line target)))
            ((symbolp target)
             (editor-jump-to-symbol eapp target))
            ((or (pathnamep target) (stringp target))
             (editor-open-file eapp target)))
          (%mark-single-window-dirty *active-session* ew)
          ew)))))

(define-command open-shell ((obj presentation-object))
    (:keybinding "Super-t")
  "Open or focus the Genera Presentation Shell (PTY + SGR colors + clickable file:line links)."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (setf (session-shell-win session)
            (open-session-tool 'lisp-shell :existing (session-shell-win session))))))

(define-command open-palette ((obj presentation-object))
    (:keybinding nil)
  "Toggle the centered floating fuzzy Command, File, Window, Buffer, and Discovery Palette."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (pw (session-palette-win session))
           (lw (session-launcher-win session)))
      (let ((meta (meta-run-window)))
        (when meta (invoke-command 'close-window (window-entry meta))))
      ;; Close Run Launcher if open so modals never stack on each other
      (when (native-window-live-p lw)
        (invoke-command 'close-window (window-entry lw)))
      ;; If Palette is already open on the current Activity, toggle it closed!
      (when (native-window-live-p pw)
        (invoke-command 'close-window (window-entry pw))
        (return-from open-palette nil))
      (setf pw (let ((*window-mapped-hook* nil)) (launch-application 'command-palette eng))
            (session-palette-win session) pw)
      (push pw (session-native-windows session))
      (let* ((entry (window-entry pw))
             (out (engine-find-output eng (surface-entry-output-id entry)))
             (out-w (if out (output-entry-width out) (engine-output-width eng)))
             (out-h (if out (output-entry-height out) (engine-output-height eng)))
             (fw (min 720 (max 480 (truncate (* out-w 54) 100))))
             (fh (min 440 (max 280 (truncate (* out-h 58) 100))))
             (fx (max 16 (truncate (- out-w fw) 2)))
             (fy (max 52 (truncate (- out-h fh) 4)))
             (eapp (and (native-window-live-p (session-editor-win session))
                        (native-window-app (session-editor-win session)))))
        (engine-set-floating eng (surface-entry-id entry) t :x (+ fx (if out (output-entry-x out) 0))
                             :y (+ fy (if out (output-entry-y out) 0)) :width fw :height fh)
        ;; Modal placement is a launch default. Apply map policy once, after it.
        (when *window-mapped-hook* (funcall *window-mapped-hook* eng entry))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (engine-raise-window eng (surface-entry-id entry))
        (palette-refresh-candidates (native-window-app pw) eng eapp)
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      pw)))

(define-command open-launcher ((obj presentation-object))
    (:keybinding nil)
  "Open or dismiss the Run Launcher for native apps, workspace commands and installed programs."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (lw (session-launcher-win session))
           (pw (session-palette-win session)))
      (let ((meta (meta-run-window)))
        (when meta (invoke-command 'close-window (window-entry meta))))
      ;; Close Command Palette if open so modals never stack on each other
      (when (native-window-live-p pw)
        (invoke-command 'close-window (window-entry pw)))
      ;; If Run Launcher is already open, toggle it closed cleanly!
      (when (native-window-live-p lw)
        (invoke-command 'close-window (window-entry lw))
        (return-from open-launcher nil))
      (setf lw (let ((*window-mapped-hook* nil)) (launch-application 'run-launcher eng))
            (session-launcher-win session) lw)
      (push lw (session-native-windows session))
      (let* ((entry (window-entry lw))
             (out (engine-find-output eng (surface-entry-output-id entry)))
             (out-w (if out (output-entry-width out) (engine-output-width eng)))
             (out-h (if out (output-entry-height out) (engine-output-height eng)))
             (fw (min 760 (max 480 (truncate (* out-w 56) 100))))
             (fh (min 340 (max 240 (truncate (* out-h 46) 100))))
             (fx (max 16 (truncate (- out-w fw) 2)))
             (fy (max 36 (truncate (- out-h fh) 6))))
        (engine-set-floating eng (surface-entry-id entry) t :x (+ fx (if out (output-entry-x out) 0))
                             :y (+ fy (if out (output-entry-y out) 0)) :width fw :height fh)
        ;; Modal placement is a launch default. Apply map policy once, after it.
        (when *window-mapped-hook* (funcall *window-mapped-hook* eng entry))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (engine-raise-window eng (surface-entry-id entry))
        (launcher-refresh-candidates (native-window-app lw) eng)
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      lw)))

(define-command open-listener ((obj presentation-object))
    (:keybinding "Super-l")
  "Open or focus the Genera Presentation Listener window on demand."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (setf (session-listener-win session)
            (open-session-tool 'presentation-listener :existing (session-listener-win session))))))

(define-command open-inspector ((obj presentation-object))
    (:keybinding "Super-i")
  "Open or focus the Genera Object Inspector window on demand."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (setf (session-inspector-win session)
            (open-session-tool 'object-inspector :existing (session-inspector-win session))))))

(define-command open-settings ((obj presentation-object))
    (:keybinding "Super-,")
  "Open or focus the interactive WM Settings & Keybinding Studio."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (setf (session-settings-win session)
            (open-session-tool 'wm-settings :existing (session-settings-win session))))))

(define-command spawn-terminal ((obj presentation-object))
    (:keybinding "Super-Return")
  "Spawn a Wayland terminal emulator via :TERMINAL-COMMAND, $TERMINAL, or $PATH (optionally running OBJ)."
  (when *active-session*
    (%spawn-terminal *active-session* (when (stringp obj) obj))))

(define-command quit-session ((obj presentation-object))
    (:keybinding "Super-Escape")
  "Confirm desktop exit. Pass :FORCE to exit immediately."
  (let ((s *active-session*))
    (when s
      (cond ((eq obj :force) (setf (session-running-p s) nil))
            ((not (or (quit-confirmation-p s) (engine-locked-p (session-engine s))))
             (%disarm-key-repeat s)
             (cancel-ui-capture s)
             (%end-window-drag s)
             (close-desktop-menu s)
             (close-presentation-menu s)
             (close-keymap-overlay s)
             (generix.palette:meta-run-cancel-target-pick (session-engine s))
             (when (menu-target s) (close-window-menu s))
             (when (switcher-ids s) (finish-switcher s nil))
             (when (generix.overview:overview-visible-p (session-overview s))
               (generix.overview:overview-close (session-overview s) (session-engine s)))
             (when (generix.screenshot-overlay:screenshot-overlay-active-p (session-screenshot-overlay s))
               (close-screenshot-overlay s :cancel-p t))
             (when (eq (session-workspace-mode s) :hud)
               (setf (saved-hud-rect s) (copy-seq (engine-overlay-rect (session-engine s)))))
             (draw-quit-confirmation s)
             (setf (quit-confirmation-p s) t)
             (sync-input-grab s))))
    t))

(defun %reload-desktop (plan)
  (let* ((*suppress-config-autosave* t)
         (packaged (generix.world:packaged-p))
         (message
           (if packaged
               (generix.world::apply-reload plan)
               (handler-bind ((sb-int:package-at-variance #'muffle-warning))
                 (let ((uiop:*compile-file-warnings-behaviour* :warn))
                   (asdf:load-system :generix))
                 "ASDF checked the Generix system."))))
    (generix.workbench-eval:expire-evaluations)
    (when (fboundp 'generix.icons:reload-icons)
      (generix.icons:reload-icons))
    (let ((wi (find-symbol "*WORKBENCH-ICONS*" :generix.workbench)))
      (when (and wi (boundp wi) (hash-table-p (symbol-value wi)))
        (clrhash (symbol-value wi))))
    (generix.workbench:refresh-workbench-extensions)
    (generix.palette:invalidate-project-files-cache)
    (let* ((*defer-native-dirty* t)
           (config-error nil)
           (config (handler-case (load-user-config)
                     (error (e) (setf config-error e) nil)))
           (plugins (generix.plugins:reload-generix-plugins))
           (failed (remove-if-not (lambda (plugin) (eq :failed (generix.plugins:plugin-status plugin)))
                                  plugins)))
      (when *active-session*
        (let* ((session *active-session*)
               (*defer-native-dirty* nil)
               (eng (session-engine session))
               (desired-theme (setting-value :active-theme)))
          (unless (eq (find-theme desired-theme) (active-theme))
            (set-active-theme desired-theme))
          (cancel-ui-capture session)
          (%disarm-key-repeat session)
          (dolist (nw (session-native-windows session))
            (reset-native-window-faults nw))
          (invalidate-ui-layouts session)
          (when eng
            (setf (engine-chrome-jewel-p eng) (eq (theme-chrome-finish) :jewel-hybrid)
                  (engine-jewel-accent-rgba eng) (theme-jewel-color (engine-active-activity eng)))
            (engine-reconfigure-surfaces eng))
          (setf (%session-last-theme-gen session) (theme-generation))
          (%mark-all-native-dirty session)))
      (when (or config-error failed)
        (error "~A~@[ Config failed: ~A~]~@[ Failed plugins: ~{~A~^, ~}~]"
               message config-error (mapcar #'generix.plugins:plugin-name failed)))
      (unless packaged (sb-ext:gc :full t))
      (format nil "~A ~:[No user config.~;Config reloaded.~] ~D plugin~:P reloaded."
              message config (length plugins)))))

(define-command reload-generix ((ignored presentation-object))
    (:keybinding "Super-Shift-r")
  "Reload changed Generix Lisp, startup code, settings and trusted plugins, then repaint."
  (declare (ignore ignored))
  (handler-case
      (if (and (generix.world:packaged-p) *active-session* *auto-save-config-p*)
          ;; The scan reads both trees. Only LOAD and desktop changes need the UI thread.
          (generix.world::start-operation "Reload Generix" #'generix.world::plan-reload
                                           #'%reload-desktop)
          (let ((message (%reload-desktop (when (generix.world:packaged-p)
                                             (generix.world::plan-reload)))))
            (when *active-session*
              (push-notification :app-name "generix" :summary "Generix Reload"
                                 :body message :timeout-ms 5000))
            (values t message)))
    (error (c)
      (let ((msg (format nil "Reload stopped. Earlier changes may still be live. ~A" c)))
        (format *error-output* "~&[generix] ~A~%" msg)
        (push-notification :app-name "generix-fault" :summary "Hot-Reload Error"
                           :body msg :urgency :critical :timeout-ms 7000)
        (when *active-session* (%mark-all-native-dirty *active-session*))
        (values nil msg)))))

;;; ---------------------------------------------------------------------------
;;; Interactive Presentation Listener Evaluation (Shared by HUD & Native Window)
;;; ---------------------------------------------------------------------------

(defun %obj (splice-id)
  "Resolve a live splice, preserving a stored NIL even when the HUD uses the same ID."
  (when *active-session*
    (let ((win (session-listener-win *active-session*)))
      (when (native-window-live-p win)
        (multiple-value-bind (value present)
            (gethash splice-id (listener-app-splice-table (native-window-app win)))
          (when present (return-from %obj value)))))
    (when (session-hud *active-session*)
      (gethash splice-id (hud-splice-table (session-hud *active-session*))))))

(defun list-windows ()
  "Return active DESKTOP-WINDOW entries in the current Activity."
  (when *active-session*
    (engine-list-active-surfaces (session-engine *active-session*))))

(defun %object->presentation-spec (val)
  "Open CLOS presentation lookup via PRESENT-OBJECT."
  (multiple-value-bind (ptype label) (present-object val)
    (when (and ptype label)
      (list val ptype label))))

(defun %collect-presentation-specs (val)
  (let ((single (%object->presentation-spec val)))
    (cond
      (single (list single))
      ((and (listp val) val)
       (loop for item in val
             for spec = (%object->presentation-spec item)
             when spec collect spec))
      (t nil))))

(defun session-eval-listener-input (session &optional explicit-input)
  "Evaluate EXPLICIT-INPUT (or the active Listener's input buffer) and record typed
presentation pills into scrollback."
  (let* ((lwin (session-listener-win session))
         (lapp (and lwin (native-window-app lwin)))
         (hud (session-hud session))
         (raw (or explicit-input
                  (if lapp (listener-app-input-buffer lapp) (hud-input-buffer hud))))
         (input (string-trim '(#\Space #\Tab #\Return #\Newline) raw)))
    (when (> (length input) 0)
      (when lapp (setf (listener-app-input-buffer lapp) ""))
      (when hud (setf (hud-input-buffer hud) ""))
      (let ((*active-session* session)
            (*package* (find-package '#:generix.session)))
        (handler-case
            (let* ((form (read-from-string input))
                   (val (eval form))
                   (specs (%collect-presentation-specs val))
                   (out-str (prin1-to-string val)))
              (when lapp
                (listener-app-push-history lapp input out-str :objects specs)
                (setf (listener-app-last-action lapp) (format nil "=> ~A" out-str)
                      (native-window-dirty-p lwin) t))
              (when hud
                (hud-push-history hud input out-str :objects specs)
                (setf (hud-last-action hud) (format nil "=> ~A" out-str)
                      (hud-dirty-p hud) t))
              (%mark-all-native-dirty session)
              val)
          (error (c)
            (let ((msg (format nil "ERROR: ~A" c)))
              (when lapp
                (listener-app-push-history lapp input msg :error-p t)
                (setf (listener-app-last-action lapp) msg
                      (native-window-dirty-p lwin) t))
              (when hud
                (hud-push-history hud input msg :error-p t)
                (setf (hud-last-action hud) msg
                      (hud-dirty-p hud) t))
              nil)))))))

;;; ---------------------------------------------------------------------------
;;; Terminal launcher and default desktop keymap
;;; ---------------------------------------------------------------------------

(defvar *cadrlet-launch-command* nil
  "Optional explicit argv list overriding the default foot + cadrlet command launched in minimal sessions and by FOCUS-OR-SPAWN-CADRLET.")

(defvar *cadrlet-spawn-fn* nil
  "Optional override hook (lambda (session argv)) used by %SPAWN-CADRLET in tests or custom launchers.")

(defun %find-executable-in-paths (candidates)
  (dolist (p candidates)
    (when (and (stringp p) (plusp (length p)) (probe-file p))
      (return p))))

(defun cadrlet-command-argv (&key (app-id "cadrlet"))
  "Build the argv list used to launch the cadrlet cockpit inside a full-bleed foot tile.
Pressing q inside cadrlet drops that tile cleanly into glish -l when glish is installed."
  (when (and (consp *cadrlet-launch-command*)
             (every #'stringp *cadrlet-launch-command*))
    (return-from cadrlet-command-argv (copy-list *cadrlet-launch-command*)))
  (let* ((foot (or (%find-executable-in-paths '("/usr/bin/foot" "/usr/local/bin/foot")) "foot"))
         (env-bin (uiop:getenvp "CADRLET_BIN"))
         (cadrlet (%find-executable-in-paths
                   (remove nil (list env-bin "/usr/local/bin/cadrlet" "/usr/bin/cadrlet"))))
         (glish (%find-executable-in-paths '("/usr/local/bin/glish" "/usr/bin/glish"))))
    (cond
      ((and cadrlet glish)
       (list foot "-a" app-id "-F" "/bin/sh" "-c"
             (format nil "~A --no-intro; exec ~A -l" cadrlet glish)))
      (cadrlet
       (list foot "-a" app-id "-F" cadrlet "--no-intro"))
      (t
       (list foot "-a" app-id "-F")))))

(defun session-pure-kms-p (&optional (session *active-session*))
  "Return T when SESSION is running without an active Wayland display (Pure KMS or mock backend, 0 B GC)."
  (when session
    (let ((disp (session-display-name session)))
      (or (not (stringp disp))
          (zerop (length disp))
          (and (>= (length disp) 4)
               (string= "kms-" disp :end2 4))
          (string= disp "mock")
          (string= disp "framebuffer")))))

(defun cadrlet-native-argv ()
  "Build the direct argv list (no external foot wrapper) used to run cadrlet inside
Generix's native GENERIX.TERMINAL PTY window on Pure KMS."
  (let* ((env-bin (uiop:getenvp "CADRLET_BIN"))
         (cadrlet (%find-executable-in-paths
                   (remove nil (list env-bin "/usr/local/bin/cadrlet" "/usr/bin/cadrlet"))))
         (glish (or (generix.terminal:find-glish-executable)
                    (%find-executable-in-paths '("/usr/local/bin/glish" "/usr/bin/glish")))))
    (cond
      ((and cadrlet glish)
       (list "/bin/sh" "-c" (format nil "~A --no-intro; exec ~A -l" cadrlet glish)))
      (cadrlet
       (list cadrlet "--no-intro"))
      (glish
       (list glish "-l"))
      (t
       (list (generix.terminal:default-system-shell))))))

(defun %spawn-cadrlet (session)
  (cond
    (*cadrlet-spawn-fn*
     (let ((argv (if (session-pure-kms-p session)
                     (cadrlet-native-argv)
                     (cadrlet-command-argv :app-id (session-cadrlet-app-id session)))))
       (when argv (funcall *cadrlet-spawn-fn* session argv))))
    ((session-pure-kms-p session)
     (let* ((eng (session-engine session))
            (win (generix.terminal:launch-native-terminal
                  eng
                  :argv (cadrlet-native-argv)
                  :title "cadrlet"
                  :app-id (session-cadrlet-app-id session)
                  :activity (engine-active-activity eng))))
       (push win (session-native-windows session))
       (%mark-all-native-dirty session)
       (reveal-window win)
       win))
    (t
     (let ((argv (cadrlet-command-argv :app-id (session-cadrlet-app-id session))))
       (when argv
         (ignore-errors
           (sb-ext:run-program
            "/usr/bin/env"
            (build-desktop-env-args (session-display-name session)
                                    (backend-xwayland-display (session-backend session))
                                    argv
                                    :unset-display-p t)
            :wait nil :output nil :error nil)))))))

(defun %find-cadrlet-surface (eng app-id)
  "Find a live (active or parked) Wayland surface matching APP-ID in ENG (0 B GC)."
  (let ((n (engine-surface-count eng)))
    (dotimes (i n nil)
      (let ((e (engine-surface-at eng i)))
        (when (and (surface-entry-active-p e)
                   (stringp (surface-entry-app-id e))
                   (string-equal (surface-entry-app-id e) app-id))
          (return e))))))

(define-command focus-or-spawn-cadrlet ((ignored presentation-object))
    (:keybinding "Super-c")
  "Focus the live cadrlet cockpit window (unparking/switching Activity as needed), or respawn it on Activity 1."
  (declare (ignore ignored))
  (let ((s *active-session*))
    (when s
      (let* ((eng (session-engine s))
             (entry (%find-cadrlet-surface eng (session-cadrlet-app-id s))))
        (cond
          (entry
           (reveal-window (surface-entry-id entry))
           :focused)
          (t
           (let ((home-act (first (engine-activities eng))))
             (when (and home-act (not (eq home-act (engine-active-activity eng))))
               (engine-set-activity eng home-act)))
           (%spawn-cadrlet s)
           :spawned))))))

(defun %spawn-terminal (session &optional cmd-str)
  (if (session-pure-kms-p session)
      (let* ((eng (session-engine session))
             (argv (when (and (stringp cmd-str) (plusp (length cmd-str)))
                     (list "/bin/sh" "-c" cmd-str)))
             (win (generix.terminal:launch-native-terminal
                   eng
                   :argv argv
                   :title (if argv cmd-str "Terminal")
                   :app-id "generix-terminal"
                   :activity (engine-active-activity eng))))
        (push win (session-native-windows session))
        (%mark-all-native-dirty session)
        (reveal-window win)
        win)
      (let ((argv (terminal-command-argv cmd-str)))
        (when argv
          (ignore-errors
            (sb-ext:run-program
             "/usr/bin/env"
             (build-desktop-env-args (session-display-name session)
                                     (backend-xwayland-display (session-backend session))
                                     argv
                                     :unset-display-p t)
             :wait nil :output nil :error nil))))))

;; On live upgrade remove the two retired defaults while preserving user rebinds.
(let ((km (find-keymap :global-wm)))
  (when km
    (dolist (key '(#x65 #x45))
      (when (and (eq (car (gethash (cons #x41 key) (keymap-default-bindings km))) 'quit-session)
                 (eq (lookup-key km #x41 key) 'quit-session))
        (unbind-key km #x41 key)))))

(define-command toggle-keymap-cheatsheet ((ignored presentation-object))
    (:keybinding "Super-/")
  "Toggle the Contextual Keymap Cheat-Sheet overlay showing active window and global WM chords."
  (declare (ignore ignored))
  (let ((s *active-session*))
    (when (and s (eq (session-workspace-mode s) :workspace))
      (if (generix.keymap-overlay:keymap-overlay-open-p (session-keymap-overlay s))
          (progn (close-keymap-overlay s) nil)
          (open-keymap-overlay s)))))

(defun %define-global-keymap ()
  (define-keymap :global-wm
    "Live introspectable global WM keymap (Super = #x40, Shift = #x01). Rebind live via BIND-KEY."
    (#x40 #xFF1B quit-session nil)
    (#x41 #xFF1B quit-session nil)
    (#x40 #xFF09 switch-layout-mode :cycle)
    (#x40 #x62 switch-layout-mode :bsp)
    (#x40 #x73 toggle-shade-window nil)
    (#x40 #x3F   toggle-inspection-mode nil)
    (#x41 #x3F   toggle-inspection-mode nil)
    (#x40 #x2F   toggle-keymap-cheatsheet nil)
    (#x41 #x2F   toggle-inspection-mode nil)
    (#x41 #xFF0D promote-master nil)
    (#x41 #x20   toggle-floating nil)
    (#x40 #x20   open-meta-run nil)
    (#x44 #x62   generix.workbench:switch-workbench-buffer nil)
    (#x44 #x70   generix.workbench:find-workbench-file nil)
    (#x44 #x73   generix.workbench:find-workbench-file nil)
    (#x40 #x72   open-meta-run "!")
    (#x41 #x72   reload-generix nil)
    (#x41 #x52   reload-generix nil)
    (#x40 #x6C   open-listener nil)
    (#x40 #x69   open-inspector nil)
    (#x40 #x63   focus-or-spawn-cadrlet nil)
    (#x40 #xFF0D spawn-terminal nil)
    (#x40 #x6A   focus-next-window nil)
    (#x40 #x6B   focus-prev-window nil)
    (#x40 #x6D   switch-layout-mode :toggle-monocle)
    (#x40 #x77   toggle-mission-control nil)
    (#x40 #x78   bsp-flip-split nil)
    (#x48 #x78   bsp-flip-parent-split nil)
    (#x41 #x76   open-object-shelf nil)
    (#x41 #x56   open-object-shelf nil)
    (#x40 #x76   bsp-toggle-split-axis nil)
    (#x48 #x72   bsp-rotate-tree nil)
    (#x40 #x5D   bsp-resize-split-grow nil)
    (#x40 #x5B   bsp-resize-split-shrink nil)
    (#x40 #x3D   bsp-equalize nil)
    (#x41 #x66   switch-layout-mode :toggle-floating-layout)
    (#x41 #x46   switch-layout-mode :toggle-floating-layout)
    ;; Floating-tiling snap regions (halves, quarters, maximize, center)
    (#x40 #xFF51 snap-window :left)
    (#x40 #xFF53 snap-window :right)
    (#x40 #xFF52 snap-window :maximize)
    (#x40 #xFF54 snap-window :center)
    (#x41 #xFF09 bsp-rotate-window nil)
    (#x41 #xFE20 bsp-rotate-window nil)
    (#x00 #x1008ff02 brightness-up nil)
    (#x00 #x1008ff03 brightness-down nil)
    ;; Compact keyboards. Keep the unmodified Super+arrows for snapping.
    (#x48 #xFF51 send-mapped-key "Home")
    (#x48 #xFF52 send-mapped-key "PageUp")
    (#x48 #xFF53 send-mapped-key "End")
    (#x48 #xFF54 send-mapped-key "PageDown")
    (#x48 #x68 move-window-left nil)
    (#x48 #x6a move-window-down nil)
    (#x48 #x6b move-window-up nil)
    (#x48 #x6c move-window-right nil)
    (#x41 #xFF52 move-window-up nil)
    (#x41 #xFF54 move-window-down nil)
    (#x41 #xFF51 move-window-left nil)
    (#x41 #xFF53 move-window-right nil)
    (#x44 #xFF51 snap-window :bottom-left)
    (#x44 #xFF53 snap-window :bottom-right)
    (#x40 #x75   snap-window :top-left)
    (#x40 #x6F   snap-window :top-right)
    (#x40 #x6E   snap-window :bottom-left)
    (#x40 #x2E   snap-window :bottom-right)
    (#x40 #x66   toggle-fullscreen nil)
    (#x41 #x6C   lock-session nil)
    (#x41 #x4C   lock-session nil)
    (#x44 #x6C   lock-session nil)
    (#x44 #x4C   lock-session nil)
    (#x40 #x71   close-window nil)
    (#x41 #x70   park-in-shadow-realm nil)
    (#x41 #x50   park-in-shadow-realm nil)
    (#x00 #x1008FF13 volume-up nil)
    (#x00 #x1008FF11 volume-down nil)
    (#x00 #x1008FF12 volume-mute nil)
    ;; Global hardware media keys (XF86Audio*, 0 mods — work regardless of focused window)
    (#x00 #x1008FF14 media-play-pause nil)
    (#x00 #x1008FF31 media-pause nil)
    (#x00 #x1008FF15 media-stop nil)
    (#x00 #x1008FF17 media-next nil)
    (#x00 #x1008FF16 media-prev nil)
    (#x44 #x31   send-window-to-display 1)
    (#x44 #x32   send-window-to-display 2)
    (#x44 #x33   send-window-to-display 3)
    (#x44 #x34   send-window-to-display 4)
    (#x44 #x35   send-window-to-display 5)
    (#x44 #x36   send-window-to-display 6)
    (#x44 #x37   send-window-to-display 7)
    (#x44 #x38   send-window-to-display 8)
    (#x44 #x39   send-window-to-display 9)
    (#x40 #x31   switch-activity 1)
    (#x40 #x32   switch-activity 2)
    (#x40 #x33   switch-activity 3)
    (#x40 #x34   switch-activity 4)
    ;; Send focused window to a numbered activity — both US shifted symbols & raw digits
    (#x41 #x21   move-focused-to-activity 1)
    (#x41 #x31   move-focused-to-activity 1)
    (#x41 #x40   move-focused-to-activity 2)
    (#x41 #x32   move-focused-to-activity 2)
    (#x41 #x23   move-focused-to-activity 3)
    (#x41 #x33   move-focused-to-activity 3)
    (#x41 #x24   move-focused-to-activity 4)
    (#x41 #x34   move-focused-to-activity 4)
    (#x40 #x60   generix.workbench:toggle-super-workbench nil)
    (#x40 #x64   generix.workbench:open-workbench-docs nil)
    (#x40 #x65   generix.workbench:toggle-super-workbench :visibility)
    (#x40 #x61   open-side2-mission-control nil)
    (#x40 #x74   open-shell nil)
    (#x40 #x70   open-meta-run nil)
    (#x40 #x2C   open-settings nil)
    (#x08 #x78   open-meta-run nil)
    ;; Compositor-native screenshot region overlay & direct captures
    (#x00 #xFF61 screenshot-region-overlay nil)
    (#x41 #x73   screenshot-region-overlay nil)
    (#x41 #x53   screenshot-region-overlay nil)
    (#x40 #xFF61 screenshot-active-window nil)
    (#x01 #xFF61 screenshot-full-screen nil)
    ;; Chroma Lithograph Structural X-Ray blueprint overlay (Super+Shift+X)
    (#x41 #x78   toggle-xray-mode nil)
    (#x41 #x58   toggle-xray-mode nil)))

(defun %install-global-keymap ()
  ;; Preserve live overrides (including explicit unbinds) on reload.
  ;; A newly introduced default may already be somebody's custom binding.
  (let* ((old (find-keymap :global-wm))
         (overrides
           (when old
             (loop for chord in '((#x40 . #x65) (#x48 . #xff51) (#x48 . #xff52)
                                  (#x48 . #xff53) (#x48 . #xff54))
                   for binding = (gethash chord (keymap-bindings old))
                   unless (equal binding (gethash chord (keymap-default-bindings old)))
                     collect (cons chord binding))))
         (km (%define-global-keymap)))
    (loop for ((mods . key) . binding) in overrides
          do (if binding
                 (bind-key km mods key (car binding) (cdr binding))
                 (unbind-key km mods key)))
    km))

(defparameter *global-keymap* (%install-global-keymap))

(define-command screenshot-region-overlay ((ignored presentation-object))
    (:keybinding "Print")
  "Start the compositor-native interactive region screenshot overlay (Print / Super+Shift+S)."
  (declare (ignore ignored))
  (when *active-session*
    (open-screenshot-overlay *active-session*)))

(defun %notify-capture (session selection)
  (let ((copied (generix.screenshot-overlay:selection-copied-p selection))
        (window-p (eq :window (generix.screenshot-overlay:selection-mode selection))))
    (push-notification
     :app-name "screenshot"
     :summary (if copied
                  (if window-p "Window Copied to Clipboard" "Screenshot Copied to Clipboard")
                  "Clipboard copy failed")
     :body (format nil "~Dx~D · Click to annotate or save"
                   (generix.screenshot-overlay:selection-width selection)
                   (generix.screenshot-overlay:selection-height selection))
     :timeout-ms 5000
     :action-fn (lambda ()
                  (let ((*active-session* session))
                    (generix.screenshot-overlay:open-selection-in-studio selection session))))
    (engine-mark-dirty (session-engine session))
    selection))

(define-command screenshot-active-window ((ignored presentation-object))
    (:keybinding "Super-Print")
  "Capture the active window and offer its PNG to the clipboard. Click the toast to save."
  (declare (ignore ignored))
  (let ((s *active-session*))
    (when s
      (let ((engine (session-engine s)))
        (%notify-capture s (generix.screenshot-overlay:capture-active-window-direct
                            s (session-backend s) engine (focused-entry engine)))))))

(define-command screenshot-full-screen ((ignored presentation-object))
    (:keybinding "Shift-Print")
  "Capture the compositor output and offer its PNG to the clipboard. Click the toast to save."
  (declare (ignore ignored))
  (let ((s *active-session*))
    (when s
      (%notify-capture s (generix.screenshot-overlay:capture-full-screen-direct
                          s (session-backend s) (session-engine s))))))

(define-command toggle-front-panel-reveal ((object presentation-object)) ()
  "Toggle the bottom panel's manual reveal or hide override."
  (declare (ignore object))
  (let ((fp (and *active-session* (session-front-panel *active-session*))))
    (when fp
      (front-panel-close-drawers fp)
      (setf (generix.front-panel::dock-latched-p fp) (not (generix.front-panel::dock-latched-p fp))))))

(define-command toggle-shade-window ((win desktop-window))
    (:keybinding "Super+s")
  "Roll up a window to its titlebar, preserving its configured body geometry."
  (when *active-session*
    (let* ((eng (session-engine *active-session*)) (entry (or win (focused-entry eng))))
      (when (and entry (surface-entry-active-p entry))
        (when (= (surface-entry-id entry) (engine-fullscreen-surface-id eng))
          (engine-set-fullscreen eng (surface-entry-id entry) nil))
        (cancel-ui-capture *active-session*)
        (%disarm-key-repeat *active-session*)
        (let* ((was-shaded (surface-shaded-p entry))
               (bsp-tiled-p (and (not (surface-entry-floating-p entry))
                                 (eq (engine-output-layout-mode eng (surface-entry-output-id entry)) :bsp)))
               (title-h (let ((generix.theme:*force-draw-window-titlebar* t))
                          (nth-value 1 (frame-content-geometry (active-theme) (surface-entry-width entry)
                                                               (surface-entry-height entry)))))
               (prev-h (max title-h (surface-entry-height entry))))
          (setf (getf (surface-entry-ext entry) :shade-height) (unless was-shaded title-h)
                (surface-entry-chrome-dirty-p entry) t)
          (when bsp-tiled-p
            (engine-reconfigure-surfaces eng)
            (invalidate-ui-layouts *active-session*))
          (let* ((full-h (if was-shaded
                             (max title-h (surface-entry-height entry))
                             prev-h))
                 (reclaimed-p (and bsp-tiled-p (not was-shaded)
                                   (<= (surface-entry-height entry) title-h)))
                 (from-h (if was-shaded title-h full-h))
                 (to-h (if was-shaded full-h title-h))
                 (prev (%session-shade-anim-entry *active-session*))
                 (animate-p (and (not reclaimed-p)
                                 (or generix.settings:*auto-save-config-p*
                                     (not (eq generix.motion:*motion-now-fn* 'generix.motion::motion-clock-ms))))))
            (when (and prev (not (eq prev entry)))
              (remf (surface-entry-ext prev) :shade-render-height))
            (if animate-p
                (progn
                  (generix.motion:motion-start :window-shade (float from-h 1.0f0) (float to-h 1.0f0))
                  (if (generix.motion:motion-active-p :window-shade)
                      (setf (%session-shade-anim-entry *active-session*) entry
                            (getf (surface-entry-ext entry) :shade-render-height)
                            (max title-h (round (generix.motion:motion-value :window-shade))))
                      (progn
                        (setf (%session-shade-anim-entry *active-session*) nil)
                        (remf (surface-entry-ext entry) :shade-render-height))))
                (progn
                  (generix.motion:motion-cancel :window-shade)
                  (setf (%session-shade-anim-entry *active-session*) nil)
                  (remf (surface-entry-ext entry) :shade-render-height))))
          (generix.sound:play-ui-sound (if was-shaded :unshade :shade)))
        (%sync-focus-to-backend *active-session*)
        (%mark-all-native-dirty *active-session*)
        entry))))

;;; ---------------------------------------------------------------------------
;;; Sync Helpers (HUD Mode & Unified Workspace Mode)
;;; ---------------------------------------------------------------------------

(defun %poll-editor-sandboxes (session)
  "Poll active native Lisp Editor sandbox workers, Lisp Shell PTYs, and native Terminal PTYs."
  (dolist (nw (session-native-windows session))
    (let ((app (native-window-app nw)))
      (cond
        ((typep app 'lisp-editor-app)
         (when (editor-poll-sandbox app)
           (%mark-single-window-dirty session nw :preserve-damage-p t)))
        ((typep app 'lisp-shell-app)
         (when (shell-poll-output app)
           (%mark-single-window-dirty session nw :preserve-damage-p t)))
        ((typep app 'generix.terminal:native-terminal-app)
         (when (generix.terminal:native-terminal-poll app)
           (%mark-single-window-dirty session nw :preserve-damage-p t)))))))

(defun %poll-workers (session)
  (%poll-editor-sandboxes session)
  (unless *workers* (return-from %poll-workers))
  (let ((lwin (session-listener-win session))
        (hud (session-hud session)))
    (dolist (wk *workers*)
      (unless (or (not (eq (worker-status wk) :busy))
                  (generix.worker::worker-receiver wk)
                  (loop for win in (session-native-windows session) for app = (native-window-app win)
                        thereis (and (typep app 'lisp-editor-app) (eq wk (editor-sandbox-worker app)))))
        (let ((res (worker-poll-result wk)))
          (when res
            (let ((in-str (format nil "[worker:~A] ~A"
                                  (worker-eval-result-worker-name res)
                                  (worker-eval-result-expr res)))
                  (specs (list (%object->presentation-spec res))))
              (when lwin
                (listener-app-push-history (native-window-app lwin) in-str
                                           (worker-eval-result-value-str res)
                                           :objects specs
                                           :error-p (not (worker-eval-result-ok-p res)))
                (%mark-single-window-dirty session lwin :preserve-damage-p t))
              (when hud
                (hud-push-history hud in-str (worker-eval-result-value-str res)
                                  :objects specs
                                  :error-p (not (worker-eval-result-ok-p res)))
                (setf (hud-dirty-p hud) t))
              (%mark-bar-dirty session))))))))

;;; ---------------------------------------------------------------------------
;;; Declarative Live-Reloadable Setting Handlers (Zero Stale Startup Closures!)
;;; ---------------------------------------------------------------------------

(defvar *session-setting-handlers* (make-hash-table :test #'eq)
  "Maps setting keyword -> (LAMBDA (SESSION NEW-VAL)) so reloading updates live handlers in place.")

(defun %dispatch-session-setting-handler (name new-val)
  (let ((fn (gethash name *session-setting-handlers*))
        (sess *active-session*))
    (when (and fn sess)
      (funcall fn sess new-val))))

(defmacro define-session-setting-handler (setting-name (session-var val-var) &body body)
  "Register a live-reloadable setting observer for SETTING-NAME (replaces in-place on reload)."
  `(progn
     (setf (gethash ,setting-name *session-setting-handlers*)
           (lambda (,session-var ,val-var)
             (declare (ignorable ,session-var ,val-var))
             ,@body))
     (when (find-setting ,setting-name)
       (register-setting-observer ,setting-name '%dispatch-session-setting-handler))
     ,setting-name))

(define-session-setting-handler :window-gap (session new-val)
  (when (session-engine session)
    (engine-set-window-gap (session-engine session) new-val))
  (when (session-hud session)
    (setf (hud-dirty-p (session-hud session)) t))
  (%mark-all-native-dirty session))

(define-session-setting-handler :default-layout (session new-val)
  (when (and (session-engine session) (not generix.settings::*restoring-activity-layouts*))
    (engine-set-layout-mode (session-engine session) new-val)
    (%mark-all-native-dirty session)))

(defun %sync-foreign-frame-insets (session)
  "Update Tier-1 foreign SSD frame insets to match global titlebar visibility and active theme.
In --minimal mode, insets are zeroed so Tier 1 uses lightweight hardware HAL_OP_RECT borders."
  (let ((eng (and session (session-engine session))))
    (when eng
      (cond
        ((session-minimal-p session)
         (setf (engine-foreign-inset-x eng) 0
               (engine-foreign-inset-top eng) 0
               (engine-foreign-inset-bottom eng) 0))
        ((generix.theme:show-window-titlebars-p)
         (setf (engine-foreign-inset-x eng) 6
               (engine-foreign-inset-top eng) 31
               (engine-foreign-inset-bottom eng) 6))
        (t
         (let* ((th (active-theme))
                (fw (if (litho-theme-p th)
                        (max 1 (theme-frame-border-w th))
                        (1+ (theme-frame-border-w th)))))
           (setf (engine-foreign-inset-x eng) fw
                 (engine-foreign-inset-top eng) fw
                 (engine-foreign-inset-bottom eng) fw))))
      eng)))

(define-command toggle-window-titlebars () ()
  "Toggle global visibility of window titlebars/decorator bars across all windows."
  (setf (setting-value :show-window-titlebars :by :command)
        (not (setting-value :show-window-titlebars))))

(define-session-setting-handler :active-theme (session new-val)
  (let ((th (set-active-theme new-val)))
    (setf (setting-value :backdrop-pattern :by :config) (theme-backdrop-pattern th))
    (%sync-foreign-frame-insets session)
    (when (and (session-engine session) (not (generix.theme:show-window-titlebars-p)))
      (engine-reconfigure-surfaces (session-engine session))
      (%sync-foreign-ssd-frames session :force t))
    (%mark-all-native-dirty session)))

(define-session-setting-handler :backdrop-pattern (session new-val)
  (setf (theme-backdrop-pattern (active-theme)) new-val)
  (%mark-all-native-dirty session))

(define-session-setting-handler :backdrop-shader (session new-val)
  (declare (ignore new-val))
  (setf (%session-backdrop-shader-dirty-p session) t
        (%session-backdrop-shader-t0 session) (get-internal-real-time)
        (%session-backdrop-shader-next-tick session) 0)
  (when (session-engine session)
    (engine-mark-dirty (session-engine session))))

(define-command toggle-gpu-ui () ()
  "Toggle the experimental 1-draw-call glisp GPU shader UI renderer live across windows and desktop chrome."
  (setf (setting-value :gpu-ui :by :command)
        (not (setting-value :gpu-ui))))

(define-command blank-displays () ()
  "Turn off connected displays via hardware DPMS (auto-wakes on next key or pointer input)."
  (when *active-session*
    (backend-set-output-power (session-backend *active-session*) +hal-handle-null+ nil)))

(define-command wake-displays () ()
  "Power on all connected displays via hardware DPMS and schedule an immediate repaint."
  (when *active-session*
    (let ((ok (backend-set-output-power (session-backend *active-session*) +hal-handle-null+ t)))
      (when (session-engine *active-session*)
        (engine-mark-dirty (session-engine *active-session*)))
      ok)))

(define-session-setting-handler :gpu-ui (session new-val)
  (setf generix.gpu-ui:*gpu-ui-enabled-p* (not (null new-val)))
  (when (session-front-panel session)
    (setf (generix.front-panel::front-cache (session-front-panel session)) nil
          (front-panel-dirty-p (session-front-panel session)) t))
  (%sync-chrome-mode session))

(define-session-setting-handler :gpu-ui-materials (session new-val)
  (setf generix.gpu-ui:*gpu-ui-materials-mode* (or new-val :rich))
  (when (session-front-panel session)
    (setf (generix.front-panel::front-cache (session-front-panel session)) nil
          (front-panel-dirty-p (session-front-panel session)) t))
  (%mark-all-native-dirty session))

(defun invalidate-display-lab (session &key default-changed-p)
  ;; The editor caches its controls. A command or the Settings inspector
  ;; may have changed their values while it was open on another output.
  (let ((library (session-display-library session)))
    (when library
      (when default-changed-p (incf (gx.display::display-library-generation library)))
      (dolist (win (session-native-windows session))
        (when (and (native-window-live-p win)
                   (equal "display-lab" (surface-entry-app-id (window-entry win))))
          (setf (native-window-dirty-p win) t))))))

(define-session-setting-handler :gpu-ui-pointer-style (session new-val)
  (setf generix.gpu-ui:*gpu-ui-pointer-style* (or new-val :auto))
  (invalidate-display-lab session :default-changed-p t)
  (%mark-all-native-dirty session))

(define-session-setting-handler :gpu-ui-pointer-diameter (session new-val)
  (setf generix.gpu-ui:*gpu-ui-pointer-diameter* (or new-val 320))
  (invalidate-display-lab session :default-changed-p t)
  (%mark-all-native-dirty session))

(define-session-setting-handler :gpu-ui-pointer-intensity (session new-val)
  (setf generix.gpu-ui:*gpu-ui-pointer-intensity* (or new-val 100))
  (invalidate-display-lab session :default-changed-p t)
  (%mark-all-native-dirty session))

(defun %sync-display-emulation (session)
  (unless generix.display-emulation::*applying-display-preset-p*
    (when (and session (session-backend session))
      (invalidate-display-lab session :default-changed-p t)
      (generix.display-emulation:sync-display-emulation-to-backend (session-backend session)))))

(defun refresh-display-profiles (session)
  "Match saved Display Lab overrides to the current generation of output handles."
  (let ((engine (session-engine session))
        (library (session-display-library session)))
    (setf (%display-output-gen session) (engine-output-generation engine))
    (when library
      (invalidate-display-lab session)
      (gx.display:sync-output-profiles library engine))))

(macrolet ((def-disp-handlers (&rest keys)
             `(progn
                ,@(loop for k in keys collect
                        `(define-session-setting-handler ,k (session new-val)
                           (declare (ignore new-val))
                           (%sync-display-emulation session))))))
  (def-disp-handlers
   :display-emulation :display-quality :display-scanline :display-mask
   :display-pitch :display-curvature :display-convergence :display-bloom
   :display-persistence :display-vignette :display-tint-amount :display-ab-split))

(define-session-setting-handler :chrome-mode (session new-val)
  (declare (ignore new-val))
  (%sync-chrome-mode session))

(define-session-setting-handler :top-bar-outputs (session new-val)
  (declare (ignore new-val))
  (%sync-chrome-mode session))

(define-session-setting-handler :ui-chrome-finish (session new-val)
  (declare (ignore new-val))
  (%mark-all-native-dirty session))

(define-session-setting-handler :ui-font-mode (session new-val)
  (setf *ui-font-use-mono-p* (eq new-val :mono))
  (invalidate-ui-layouts session)
  (%mark-all-native-dirty session))

(define-session-setting-handler :ui-font-size (session new-val)
  (generix.canvas:set-ui-font-size new-val)
  (invalidate-ui-layouts session)
  (%mark-all-native-dirty session))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(apply-input-settings
            *session-power-backend-fn*
            trigger-session-power)))

(define-setting :touchpad-tap-to-click boolean t "Enable tap-to-click on supported touchpads.")
(define-setting :touchpad-natural-scroll boolean nil
  "Reverse scroll direction (natural scrolling) on supported touchpads and pointers.")
(define-setting :touchpad-dwt boolean t
  "Disable touchpad while typing on supported libinput touchpads.")
(define-setting :pointer-accel-speed (integer -100 100) 0
  "Pointer acceleration speed percentage (-100..100, mapped to libinput -1.0..1.0).")
(define-setting :pointer-accel-profile (member :adaptive :flat) :adaptive
  "Pointer acceleration profile (:adaptive or :flat) for supported libinput pointers.")
(define-setting :pointer-left-handed boolean nil
  "Swap primary and secondary mouse buttons for left-handed operation.")
(define-setting :xkb-layout string ""
  "Live XKB keyboard layout (e.g. \"us\", \"gb\", \"de\", or \"\" for system default).")
(define-setting :xkb-variant string ""
  "Live XKB keyboard variant (e.g. \"\", \"colemak\", \"dvorak\").")
(define-setting :keyboard-repeat-rate (integer 5 120) 35
  "Keyboard auto-repeat rate in characters per second (5..120 Hz).")
(define-setting :keyboard-repeat-delay (integer 100 1500) 250
  "Keyboard auto-repeat initial delay in milliseconds (100..1500 ms).")

(defun %apply-session-xkb-config (backend)
  "Apply live XKB layout, variant, and options settings to BACKEND."
  (when backend
    (let ((layout  (or (setting-value :xkb-layout) ""))
          (variant (or (setting-value :xkb-variant) ""))
          (options (or (setting-value :xkb-options) "")))
      (backend-set-xkb-config backend layout variant options))))

(defun %apply-session-keyboard-repeat (backend)
  "Apply live keyboard repeat rate and delay settings to BACKEND."
  (when backend
    (backend-set-keyboard-repeat backend
                                 (or (setting-value :keyboard-repeat-rate) 35)
                                 (or (setting-value :keyboard-repeat-delay) 250))))

(defun apply-input-settings (session)
  "Apply all persisted touchpad, pointer, XKB, and keyboard repeat settings to SESSION's backend."
  (let ((backend (and session (session-backend session))))
    (when backend
      (backend-set-touchpad-tap backend (if (setting-value :touchpad-tap-to-click) 1 0))
      (backend-set-touchpad-natural-scroll backend (if (setting-value :touchpad-natural-scroll) 1 0))
      (backend-set-touchpad-dwt backend (if (setting-value :touchpad-dwt) 1 0))
      (backend-set-pointer-accel-speed backend (/ (float (or (setting-value :pointer-accel-speed) 0) 1.0d0) 100.0d0))
      (backend-set-pointer-accel-profile backend (if (eq (setting-value :pointer-accel-profile) :flat) 1 0))
      (backend-set-pointer-left-handed backend (if (setting-value :pointer-left-handed) 1 0))
      (%apply-session-xkb-config backend)
      (%apply-session-keyboard-repeat backend)
      t)))

(define-session-setting-handler :touchpad-tap-to-click (session enabled)
  (backend-set-touchpad-tap (session-backend session) (if enabled 1 0)))

(define-session-setting-handler :touchpad-natural-scroll (session enabled)
  (backend-set-touchpad-natural-scroll (session-backend session) (if enabled 1 0)))

(define-session-setting-handler :touchpad-dwt (session enabled)
  (backend-set-touchpad-dwt (session-backend session) (if enabled 1 0)))

(define-session-setting-handler :pointer-accel-speed (session pct)
  (backend-set-pointer-accel-speed (session-backend session)
                                   (/ (float (or pct 0) 1.0d0) 100.0d0)))

(define-session-setting-handler :pointer-accel-profile (session profile)
  (backend-set-pointer-accel-profile (session-backend session)
                                     (if (eq profile :flat) 1 0)))

(define-session-setting-handler :pointer-left-handed (session enabled)
  (backend-set-pointer-left-handed (session-backend session) (if enabled 1 0)))

(define-session-setting-handler :xkb-layout (session new-val)
  (declare (ignore new-val))
  (%apply-session-xkb-config (session-backend session)))

(define-session-setting-handler :xkb-variant (session new-val)
  (declare (ignore new-val))
  (%apply-session-xkb-config (session-backend session)))

(define-session-setting-handler :keyboard-repeat-rate (session new-val)
  (declare (ignore new-val))
  (%apply-session-keyboard-repeat (session-backend session)))

(define-session-setting-handler :keyboard-repeat-delay (session new-val)
  (declare (ignore new-val))
  (%apply-session-keyboard-repeat (session-backend session)))

;;; ---------------------------------------------------------------------------
;;; Pluggable Session Power Controller (lilac-init socket -> loginctl fallback)
;;; ---------------------------------------------------------------------------

(defvar *session-power-backend-fn* nil
  "Optional override (LAMBDA (ACTION)) invoked by TRIGGER-SESSION-POWER for testing or custom supervisors.
ACTION is one of :LOCK, :SUSPEND, :HIBERNATE, :REBOOT, :POWEROFF, :LOGOUT.")

(defun %lilac-init-socket-path ()
  "Resolve the lilac-init control socket path from LILAC_INIT_SOCKET or the default path."
  (let ((env (uiop:getenv "LILAC_INIT_SOCKET")))
    (if (and (stringp env) (plusp (length env)))
        env
        "/run/cl-init/control.sock")))

(defun %lilac-init-system-power (action &optional (path (%lilac-init-socket-path)))
  "Attempt to dispatch ACTION (:REBOOT/:POWEROFF) via lilac-init's Unix socket.
Returns (VALUES T MESSAGE) if lilac-init accepted the request, or (VALUES NIL REASON) if unavailable."
  ;; Older PID 1 versions may interpret :suspend as power-off.
  (when (member action '(:suspend :hibernate))
    (return-from %lilac-init-system-power (values nil "Sleep requires a sleep backend")))
  (handler-case
      (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (unwind-protect
             (sb-ext:with-timeout 1.5
               (sb-bsd-sockets:socket-connect socket path)
               (let ((io (sb-bsd-sockets:socket-make-stream
                          socket :input t :output t
                          :element-type 'character :external-format :utf-8)))
                 (format io "(:id 1 :op :system-power :args (:action :~(~A~)))~%" (symbol-name action))
                 (finish-output io)
                 (let* ((line (with-output-to-string (out)
                                (loop repeat 16384
                                      for ch = (read-char io nil nil)
                                      while (and ch (not (char= ch #\Newline)))
                                      do (write-char ch out))))
                        (*read-eval* nil)
                        (*readtable* (copy-readtable nil))
                        (*package* (find-package :generix.session)))
                   (set-macro-character #\# (lambda (s c) (declare (ignore s c))
                                              (error "Invalid lilac-init reply syntax")))
                   (let ((reply (and (plusp (length line)) (read-from-string line))))
                     (if (and (consp reply) (eql 1 (getf reply :id)) (eq t (getf reply :ok)))
                         (values t (format nil "lilac-init accepted :~(~A~)" action))
                         (values nil (format nil "lilac-init rejected :~(~A~)" action)))))))
          (ignore-errors (sb-bsd-sockets:socket-close socket))))
    (error (e)
      (values nil (format nil "lilac-init socket unavailable: ~A" e)))))

(defun trigger-session-power (action)
  "Execute an allowlisted session/system power ACTION (:LOCK, :SUSPEND, :HIBERNATE, :REBOOT, :POWEROFF, :LOGOUT).
When *SESSION-POWER-BACKEND-FN* is bound, delegates directly to it. Otherwise :LOCK engages LOCK-SESSION,
:LOGOUT quits Generix cleanly. A LILAC session requires its sleep bridge.
Other desktops use loginctl for sleep. Only shutdown actions go to PID 1."
  (unless (member action '(:lock :suspend :hibernate :reboot :poweroff :logout) :test #'eq)
    (error "Unsupported session power action: ~S" action))
  (when *session-power-backend-fn*
    (return-from trigger-session-power (funcall *session-power-backend-fn* action)))
  (when (and (member action '(:suspend :hibernate))
             (or (uiop:getenvp "LILAC_INIT_SOCKET")
                 (ignore-errors (probe-file (%lilac-init-socket-path)))
                 (generix.hostd:hostd-available-p)))
    (return-from trigger-session-power (values nil "LILAC sleep bridge unavailable")))
  (case action
    (:lock
     (invoke-command 'lock-session nil)
     (values t "Session locked."))
    (:logout
     (invoke-command 'quit-session :force)
     (values t "Logging out of Generix session."))
    (otherwise
     (multiple-value-bind (ok msg) (%lilac-init-system-power action)
       (if ok
           (values t msg)
           (let ((verb (ecase action
                         (:suspend "suspend")
                         (:hibernate "hibernate")
                         (:reboot "reboot")
                         (:poweroff "poweroff"))))
             (multiple-value-bind (stdout stderr code)
                 (generix.async:run-bounded-command (list "loginctl" verb) :timeout 10)
               (declare (ignore stdout))
               (if (zerop code)
                   (values t (format nil "loginctl ~A dispatched." verb))
                   (values nil (format nil "loginctl ~A failed (exit ~D): ~A"
                                       verb code (string-trim '(#\Space #\Newline #\Return) stderr)))))))))))

(define-setting :xwayland-scaling (member :scaled :native) :scaled
  "XWayland HiDPI scaling: :scaled (compositor upscales legacy apps) or :native (crisp 1:1 physical pixels + Xft.dpi + GENERIX_NYXT_SCALE).")

(defvar *last-synced-xwayland-dpi* nil
  "Cons of (XDISPLAY . DPI) last pushed to XWayland RESOURCE_MANAGER via xrdb.")

(defun %session-max-output-scale (session)
  "Return the maximum active output scale factor (>= 1.0f0) for SESSION."
  (let ((eng (and session (session-engine session)))
        (best 1.0f0))
    (when eng
      (let ((outs (engine-outputs eng)))
        (dotimes (i (length outs))
          (let ((out (aref outs i)))
            (when (and out (generix.tier1::output-entry-active-p out))
              (let ((s (output-scale-factor out)))
                (when (> s best) (setf best s))))))))
    best))

(defun %format-scale-factor (scale)
  "Format SCALE cleanly for GENERIX_NYXT_SCALE (e.g. 1.5 -> \"1.5\", 2.0 -> \"2\")."
  (let* ((rounded (/ (round (* scale 100.0f0)) 100.0f0))
         (whole (round rounded)))
    (if (< (abs (- rounded whole)) 0.005f0)
        (format nil "~D" whole)
        (string-right-trim '(#\0) (format nil "~,2F" rounded)))))

(defun %sync-xwayland-xft-dpi (xdisplay dpi &key force-p)
  "Asynchronously merge Xft.dpi into XWayland RESOURCE_MANAGER when xrdb is available.
Preserves lazy XWayland under default :scaled mode (dpi=96) unless transitioning down."
  (when (and (stringp xdisplay) (> (length xdisplay) 0) (integerp dpi) (> dpi 0))
    (let ((prev *last-synced-xwayland-dpi*))
      (when (or force-p
                (and (> dpi 96) (not (equal prev (cons xdisplay dpi))))
                (and (<= dpi 96) prev (string= (car prev) xdisplay) (> (cdr prev) 96)))
        (setf *last-synced-xwayland-dpi* (cons xdisplay dpi))
        (ignore-errors
          (sb-ext:run-program
           "/usr/bin/env"
           (list (format nil "DISPLAY=~A" xdisplay)
                 "/bin/sh" "-c"
                 (format nil "command -v xrdb >/dev/null 2>&1 && printf 'Xft.dpi: ~D\\n' | xrdb -merge" dpi))
           :wait nil :output nil :error nil))))))

(defun sync-session-xwayland-scaling (session)
  "Apply :xwayland-scaling live to Tier 0 HAL, GENERIX_NYXT_SCALE env, and XWayland Xft.dpi."
  (let* ((backend (and session (session-backend session)))
         (native-p (eq (setting-value :xwayland-scaling) :native))
         (scale (if native-p (%session-max-output-scale session) 1.0f0))
         (scale-str (when (and native-p (> scale 1.001f0))
                      (%format-scale-factor scale)))
         (dpi (if (and native-p (> scale 1.001f0))
                  (round (* 96.0f0 scale))
                  96)))
    (setf *xwayland-scale-env* scale-str)
    (when backend
      (backend-set-xwayland-scale backend (if native-p 1 0))
      (%sync-xwayland-xft-dpi (backend-xwayland-display backend) dpi))
    scale-str))

(define-session-setting-handler :xwayland-scaling (session mode)
  (declare (ignore mode))
  (sync-session-xwayland-scaling session))

(define-session-setting-handler :xkb-options (session new-val)
  (declare (ignore new-val))
  (%apply-session-xkb-config (session-backend session)))

(define-session-setting-handler :litho-show-wholine (session new-val)
  (declare (ignore new-val))
  (when (session-front-panel session)
    (setf (front-panel-dirty-p (session-front-panel session)) t))
  (when (session-engine session)
    (engine-mark-dirty (session-engine session))))

(define-session-setting-handler :hover-peek-mode (session new-val)
  (declare (ignore new-val))
  (generix.litho-overlays:dismiss-hover-peek)
  (when (session-engine session)
    (engine-mark-dirty (session-engine session))))

(define-session-setting-handler :show-window-titlebars (session new-val)
  (generix.theme:set-show-window-titlebars new-val)
  (%sync-foreign-frame-insets session)
  (invalidate-ui-layouts session)
  (%mark-all-native-dirty session)
  (when (session-engine session)
    (engine-reconfigure-surfaces (session-engine session))
    (%sync-foreign-ssd-frames session :force t)
    (engine-mark-dirty (session-engine session))))

(defun %on-tier1-hook-fault (hook cond)
  (declare (ignore hook cond))
  (when *active-session*
    (when (session-hud *active-session*)
      (setf (hud-dirty-p (session-hud *active-session*)) t
            (hud-last-action (session-hud *active-session*))
            "!! CIRCUIT BREAKER TRIPPED -> ROLLED BACK TO LAST-GOOD !!"))
    (%mark-all-native-dirty *active-session*)))

;;; ---------------------------------------------------------------------------
;;; Session Constructors (M1 Legacy HUD & M2 Unified Workspace Mode)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("setenv" %posix-setenv) sb-alien:int
  (name sb-alien:c-string) (value sb-alien:c-string) (overwrite sb-alien:int))

(sb-alien:define-alien-routine ("unsetenv" %posix-unsetenv) sb-alien:int
  (name sb-alien:c-string))

(defun %sync-process-display-env (display-name &optional xdisplay-name bridge-socket)
  "Update SBCL's own process environment (WAYLAND_DISPLAY / DISPLAY / GENERIX_KMS_BRIDGE_SOCK)
so in-process subprocesses such as Workbench glish tabs and generix-stream inherit active sockets."
  (let ((real-wl-p (and (stringp display-name) (plusp (length display-name))
                        (not (and (>= (length display-name) 4)
                                  (string= "kms-" display-name :end2 4)))
                        (not (member display-name '("mock" "framebuffer") :test #'string=)))))
    (if real-wl-p
        (progn
          (ignore-errors (%posix-setenv "WAYLAND_DISPLAY" display-name 1))
          (ignore-errors (%posix-setenv "XDG_SESSION_TYPE" "wayland" 1))
          (ignore-errors (%posix-setenv "MOZ_ENABLE_WAYLAND" "1" 1))
          (ignore-errors (%posix-setenv "QT_QPA_PLATFORM" "wayland" 1))
          (ignore-errors (%posix-setenv "WINIT_UNIX_BACKEND" "wayland" 1))
          (when (and (stringp xdisplay-name) (plusp (length xdisplay-name)))
            (ignore-errors (%posix-setenv "DISPLAY" xdisplay-name 1))))
        (progn
          (ignore-errors (%posix-unsetenv "WAYLAND_DISPLAY"))
          (ignore-errors (%posix-unsetenv "DISPLAY"))))
    (when (and (stringp bridge-socket) (plusp (length bridge-socket)))
      (ignore-errors (%posix-setenv "GENERIX_KMS_BRIDGE_SOCK" bridge-socket 1)))))

(defun %resolve-wl-bridge-binary (binary)
  (or (and binary (probe-file binary) (namestring (probe-file binary)))
      (let ((sys-dir (ignore-errors (asdf:system-source-directory :generix))))
        (when sys-dir
          (let ((p (probe-file (merge-pathnames "build/generix-wl-bridge" sys-dir))))
            (when p (namestring p)))))))

(defun wl-bridge-running-p (&optional (session *active-session*))
  "Return T when SESSION has a live out-of-process Phase C generix-wl-bridge process."
  (let ((proc (and session (%session-wl-bridge-process session))))
    (and proc (sb-ext:process-alive-p proc) t)))

(defun stop-wl-bridge (&optional (session *active-session*))
  "Stop SESSION's out-of-process Phase C Wayland/X11 compatibility bridge cleanly."
  (when session
    (let ((proc (%session-wl-bridge-process session)))
      (setf (%session-wl-bridge-process session) nil)
      (when proc
        (ignore-errors
          (when (sb-ext:process-alive-p proc)
            (sb-ext:process-kill proc 15)
            (loop repeat 20
                  while (sb-ext:process-alive-p proc)
                  do (sleep 0.02))
            (when (sb-ext:process-alive-p proc)
              (sb-ext:process-kill proc 9)))
          (sb-ext:process-wait proc nil)
          (sb-ext:process-close proc))))
    (let* ((be (session-backend session))
           (disp (if be (backend-display-name be) ""))
           (bsock (and be (ignore-errors (backend-bridge-socket be)))))
      (setf (session-display-name session) disp)
      (%sync-process-display-env disp "" bsock)
      (when (session-front-panel session)
        (setf (fp::front-panel-display-name (session-front-panel session)) disp
              (fp:front-panel-dirty-p (session-front-panel session)) t))))
  t)

(defun %ensure-xdg-runtime-dir ()
  "Ensure XDG_RUNTIME_DIR is set in SBCL's process environment so Wayland sockets and
bridged clients agree on the runtime directory even on raw VT logins."
  (let ((cur (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
    (if (and cur (plusp (length cur)))
        cur
        (let* ((uid (sb-posix:getuid))
               (run-dir (format nil "/run/user/~D" uid))
               (chosen (if (ignore-errors (probe-file (format nil "~A/" run-dir)))
                           run-dir
                           (let ((tmp (format nil "/tmp/runtime-~D" uid)))
                             (ensure-directories-exist (format nil "~A/" tmp))
                             (ignore-errors (sb-posix:chmod tmp #o700))
                             tmp))))
          (ignore-errors (%posix-setenv "XDG_RUNTIME_DIR" chosen 1))
          chosen))))

(defun start-wl-bridge (&key (session *active-session*) (xwayland-p t) (binary "build/generix-wl-bridge") (wait-ms 2500))
  "Launch the optional out-of-process Phase C Wayland/X11 compatibility bridge (generix-wl-bridge)
connected to SESSION's libhal_kms.so Unix socket. Returns the bridge WAYLAND_DISPLAY string on success,
or NIL if unavailable or not running on libhal_kms.so."
  (when session
    (%ensure-xdg-runtime-dir)
    (stop-wl-bridge session)
    (let* ((be (session-backend session))
           (sock (and be (backend-bridge-socket be)))
           (bin (%resolve-wl-bridge-binary binary)))
      (cond
        ((not (and (stringp sock) (plusp (length sock))))
         (format *error-output* "[generix] start-wl-bridge: backend has no KMS bridge socket~%")
         nil)
        ((not bin)
         (format *error-output* "[generix] start-wl-bridge: binary not found (~A)~%" binary)
         nil)
        (t
         (let* ((args (append (list "--socket" sock)
                              (unless xwayland-p (list "--no-xwayland"))))
                (proc (sb-ext:run-program bin args :wait nil :input nil
                                          :output nil :error *error-output*)))
           (setf (%session-wl-bridge-process session) proc)
           (let ((deadline (+ (get-internal-real-time)
                              (round (* (/ wait-ms 1000.0d0) internal-time-units-per-second)))))
             (loop while (and (sb-ext:process-alive-p proc)
                              (< (get-internal-real-time) deadline))
                   do (let ((disp (backend-display-name be)))
                        (when (and (stringp disp) (plusp (length disp))
                                   (not (and (>= (length disp) 4)
                                             (string= "kms-" disp :end2 4))))
                          (let ((xdisp (backend-xwayland-display be))
                                (bsock (ignore-errors (backend-bridge-socket be))))
                            (setf (session-display-name session) disp)
                            (%sync-process-display-env disp xdisp bsock)
                            (%export-dbus-wayland-env disp xdisp bsock)
                            (when (session-front-panel session)
                              (setf (fp::front-panel-display-name (session-front-panel session)) disp
                                    (fp:front-panel-dirty-p (session-front-panel session)) t))
                            (return disp))))
                      (sleep 0.01)))))))))

(define-command toggle-wl-bridge ((ignored presentation-object))
    (:keybinding nil)
  "Start or stop the out-of-process Phase C Wayland/X11 compatibility bridge on libhal_kms.so."
  (declare (ignore ignored))
  (when *active-session*
    (if (wl-bridge-running-p *active-session*)
        (progn
          (stop-wl-bridge *active-session*)
          (push-notification :app-name "generix-bridge"
                             :summary "Wayland/X11 Bridge Stopped"
                             :body "Pure native KMS mode active (0 MB bridge overhead)."
                             :timeout-ms 3000)
          nil)
        (let ((disp (start-wl-bridge :session *active-session*)))
          (push-notification :app-name "generix-bridge"
                             :summary (if disp "Wayland/X11 Bridge Started" "Wayland/X11 Bridge Unavailable")
                             :body (if disp
                                       (format nil "WAYLAND_DISPLAY=~A" disp)
                                       "Requires libhal_kms.so and build/generix-wl-bridge.")
                             :timeout-ms 3500)
          disp))))

(defun default-hal-library (&optional backend)
  "Resolve the C11 HAL shared library path from BACKEND (:wlroots, :kms, :mock) or
the GENERIX_HAL_BACKEND environment variable, defaulting to \"build/libhal_wlroots.so\"."
  (let* ((env (or (uiop:getenvp "GENERIX_HAL_BACKEND") ""))
         (key (cond
                ((keywordp backend) backend)
                ((stringp backend) (intern (string-upcase backend) :keyword))
                ((plusp (length env)) (intern (string-upcase env) :keyword))
                (t :wlroots))))
    (ecase key
      (:wlroots "build/libhal_wlroots.so")
      (:kms     "build/libhal_kms.so")
      (:mock    "build/libhal_mock.so"))))

(defun make-desktop-session (&key (library nil) (backend nil)
                                  (nested-p t) (headless-p nil)
                                  (width 1280) (height 720) (refresh-hz 60)
                                  (hud-height 236)
                                  (draw-cursor-p nil))
  (load-hal-library (or library (default-hal-library backend)))
  (ensure-fonts-loaded)
  (let* ((backend (make-c-hal-backend :nested-p nested-p :headless-p headless-p
                                      :width width :height height :refresh-hz refresh-hz))
         (engine (make-tier1-engine backend))
         (hud (make-hud-state :draw-cursor-p draw-cursor-p))
         (session (%make-desktop-session :backend backend
                                         :engine engine
                                         :hud hud
                                         :workspace-mode :hud
                                         :running-p t)))
    (setf *active-session* session)
    (setf (engine-window-gap engine) (float (setting-value :window-gap) 1.0f0))
    (setf *fault-observer* '%on-tier1-hook-fault)
    (setf (engine-input-callback engine)
          (lambda (kind a b c d &optional (e 0))
            (when (or (and (eq kind :pointer-button) (= d 1))
                      (and (eq kind :key) (= d +hal-key-pressed+)))
              (generix.litho-overlays:dismiss-hover-peek)
              (generix.litho-overlays:hide-ui-tooltip))
            (%handle-session-input session kind a b c d e)))
    (backend-set-emergency-chord backend #x05 111)
    (apply-input-settings session)
    (backend-set-xwayland-scale backend (if (eq (setting-value :xwayland-scaling) :native) 1 0))
    (backend-start backend)
    (setf (session-display-name session) (backend-display-name backend))
    (backend-wait-events backend 500)
    (engine-tick engine)
    (let* ((out-w (engine-output-width engine))
           (out-h (engine-output-height engine))
           (ov-w (max 320 (- out-w 24)))
           (ov-h (min hud-height (max 160 (truncate out-h 3))))
           (ov-x 12)
           (ov-y (- out-h ov-h 12))
           (canvas (make-rgba-canvas ov-w ov-h))
           (ov-tex (backend-create-texture backend ov-w ov-h)))
      (setf (session-canvas session) canvas
            (session-overlay-tex session) ov-tex
            (engine-overlay-texture engine) ov-tex)
      (let ((r (engine-overlay-rect engine)))
        (setf (aref r 0) (float ov-x 1.0f0)
              (aref r 1) (float ov-y 1.0f0)
              (aref r 2) (float ov-w 1.0f0)
              (aref r 3) (float ov-h 1.0f0))))
    (session-sync-hud session :force t)
    (engine-tick engine)
    session))

(defun make-workspace-session (&key (library nil) (backend nil)
                                    (nested-p t) (headless-p nil)
                                    (width 1280) (height 720) (refresh-hz 60)
                                    (initial-layout :bsp)
                                    (launch-listener-p t)
                                    (launch-inspector-p t)
                                    (launch-docs-p nil)
                                    (minimal-p nil)
                                    (cadrlet-app-id "cadrlet"))
  "Create a Milestone 2 unified desktop session: slim 28px top Genera status &
Activity bar + tileable native Lisp windows as first-class peers to Wayland apps.
When MINIMAL-P is true, runs in thin Wayland WM mode (solid clear backdrop, no front
panel or Litho overlays, conditional 1-line foreign top strip, flat on-demand apps).
BACKEND (:wlroots, :kms, :mock) or GENERIX_HAL_BACKEND selects the C11 HAL library
when LIBRARY is not passed explicitly."
  (load-hal-library (or library (default-hal-library backend)))
  (ensure-fonts-loaded)
  (let* ((backend (make-c-hal-backend :nested-p nested-p :headless-p headless-p
                                      :width width :height height :refresh-hz refresh-hz))
         (engine (make-tier1-engine backend))
         (hud (make-hud-state))
         (session (%make-desktop-session :backend backend
                                         :engine engine
                                         :hud hud
                                         :workspace-mode :workspace
                                         :minimal-p (and minimal-p t)
                                         :cadrlet-app-id cadrlet-app-id
                                         :running-p t)))
    (let ((completed-p nil))
      (unwind-protect
           (progn
             (setf *active-session* session
                   generix.theme:*minimal-session-p* (and minimal-p t)
                   generix.tier1:*window-springs-enabled-p* (not minimal-p)
                   generix.gpu-ui:*gpu-ui-enabled-p* (not (null (setting-value :gpu-ui)))
                   generix.gpu-ui:*gpu-ui-materials-mode* (or (setting-value :gpu-ui-materials) :rich)
                   generix.gpu-ui:*gpu-ui-pointer-style* (or (setting-value :gpu-ui-pointer-style) :auto)
                   generix.gpu-ui:*gpu-ui-pointer-diameter* (or (setting-value :gpu-ui-pointer-diameter) 320)
                   generix.gpu-ui:*gpu-ui-pointer-intensity* (or (setting-value :gpu-ui-pointer-intensity) 100))
             ;; Enable unified SSD frame insets for foreign Wayland surfaces (zeroed in minimal mode).
             (unless minimal-p
               (generix.theme:set-show-window-titlebars (setting-value :show-window-titlebars)))
             (set-active-theme (setting-value :active-theme))
             (%sync-foreign-frame-insets session)
             (setf (engine-window-gap engine)
                   (if minimal-p 0.0f0 (float (setting-value :window-gap) 1.0f0))
                   *ui-font-use-mono-p* (eq (setting-value :ui-font-mode) :mono))
             (setf *fault-observer* '%on-tier1-hook-fault)
             (setf (engine-input-callback engine)
                   (lambda (kind a b c d &optional (e 0))
                     (when (or (and (eq kind :pointer-button) (= d 1))
                               (and (eq kind :key) (= d +hal-key-pressed+)))
                       (generix.litho-overlays:dismiss-hover-peek)
                       (generix.litho-overlays:hide-ui-tooltip))
                     (%handle-session-input session kind a b c d e)))
             (backend-set-emergency-chord backend #x05 111)
             (apply-input-settings session)
             (backend-set-xwayland-scale backend (if (eq (setting-value :xwayland-scaling) :native) 1 0))
             (backend-start backend)
             (setf (session-display-library session) (gx.display:load-display-library))
             (refresh-display-profiles session)
             (%sync-display-emulation session)
             (setf (session-display-name session) (backend-display-name backend)
                   (session-front-panel session) (make-front-panel-state :display-name (session-display-name session)))
             ;; On Pure KMS Minimal (no Wayland), default cleanly to :casio-lcd and :off GPU materials
             ;; when no explicit user override is set.
             (when (and minimal-p (session-pure-kms-p session))
               (let ((mdesc (find-setting :gpu-ui-materials)))
                 (when (and mdesc (eq (setting-modified-by mdesc) :default))
                   (setf generix.gpu-ui:*gpu-ui-materials-mode* :off)))
               (let ((tdesc (find-setting :active-theme)))
                 (when (and tdesc (eq (setting-modified-by tdesc) :default))
                   (set-active-theme :casio-lcd))))
             (attach-session-bars session)
             (backend-wait-events backend 500)
             (engine-tick engine)
             ;; On bare DRM/KMS, allow brief output discovery retries before giving up cleanly.
             (loop repeat 10
                   until (engine-output-ready-p engine)
                   do (backend-wait-events backend 150)
                      (engine-tick engine))
             (unless (engine-output-ready-p engine)
               (error "No active Wayland/DRM output initialized (~Dx~D). If launching from kmscon, use kmscon-launch-gui."
                      (engine-output-width engine) (engine-output-height engine)))
             (sync-session-xwayland-scaling session)

             ;; Allocate optional slim 24px Motif top strip (conditional in --minimal mode)
             (when minimal-p
               (setf (%session-minimal-top-strip-visible-p session)
                     (not (%minimal-cadrlet-solo-p session engine))))
             (%resize-top-bar session (engine-output-width engine))
             ;; Initialize procedural BGRA backdrop & bottom CDE Front Panel before first window layout!
             (%sync-backdrop session :force t)
             (%sync-front-panel session :force t)
             (%sync-chrome-mode session)

             (engine-set-layout-mode engine initial-layout)

             ;; Launch tileable Native Lisp Windows via DEFINE-APPLICATION!
             ;; Skipped in --minimal mode so no native canvases are allocated on boot.
             (when (and launch-listener-p (not minimal-p))
               (let ((lwin (launch-application 'presentation-listener engine :activity :dev)))
                 (setf (session-listener-win session) lwin)
                 (push lwin (session-native-windows session))))

             (when (and launch-inspector-p (not minimal-p))
               (let ((iwin (launch-application 'object-inspector engine :activity :dev)))
                 (setf (session-inspector-win session) iwin)
                 (push iwin (session-native-windows session))))

             (when (and launch-docs-p (not minimal-p))
               (let ((dwin (launch-application 'document-examiner engine :activity :dev)))
                 (push dwin (session-native-windows session))))

             (session-sync-workspace session :force t)
             (engine-tick engine)
             (unless headless-p
               (unless minimal-p
                 (let* ((pkg (find-package :generix.nyxt-bridge))
                        (fn (and pkg (find-symbol "NYXT-START-EVENT-LISTENER" pkg))))
                   (when (and fn (fboundp fn))
                     (ignore-errors (funcall fn :sync-if-present-p t))))
                 (let* ((pkg (find-package :generix.firefox-bridge))
                        (fn (and pkg (find-symbol "FIREFOX-START-EVENT-LISTENER" pkg))))
                   (when (and fn (fboundp fn))
                     (ignore-errors (funcall fn :sync-if-present-p t)))))
               ;; Auto-start the single unified Generix Desktop MCP server (sys_* + wb_*).
               ;; Kept active in --minimal so cadrlet's generix.lisp bridge works out of the box.
               (let ((pkg (find-package :generix.agent-bus)))
                 (when (and pkg (fboundp (find-symbol "START-AGENT-BUS-SERVER" pkg))
                            (not (funcall (find-symbol "AGENT-BUS-RUNNING-P" pkg))))
                   (handler-case
                       (progn (funcall (find-symbol "START-AGENT-BUS-SERVER" pkg))
                              (setf (session-bus-stop session) (find-symbol "STOP-AGENT-BUS-SERVER" pkg)))
                     (error (e) (format *error-output* "~&Generix Desktop MCP unavailable. ~A~%" e))))))
             (setf completed-p t)
             session)
        (unless completed-p
          (ignore-errors (destroy-desktop-session session)))))))

(defun destroy-desktop-session (session)
  (when session
    (ignore-errors
      (let* ((be (session-backend session))
             (bsock (and be (ignore-errors (backend-bridge-socket be))))
             (cur (sb-ext:posix-getenv "GENERIX_KMS_BRIDGE_SOCK")))
        (when (and (stringp bsock) (plusp (length bsock))
                   (stringp cur) (string= cur bsock))
          (%posix-unsetenv "GENERIX_KMS_BRIDGE_SOCK"))))
    (ignore-errors (stop-wl-bridge session))
    (clear-private-state session)
    (ignore-errors (generix.motion:motion-clear-all))
    (ignore-errors
      (let* ((pkg (find-package :generix.nyxt-bridge))
             (fn (and pkg (find-symbol "NYXT-STOP-EVENT-LISTENER" pkg))))
        (when (and fn (fboundp fn)) (funcall fn))))
    (ignore-errors
      (let* ((pkg (find-package :generix.firefox-bridge))
             (fn (and pkg (find-symbol "FIREFOX-STOP-EVENT-LISTENER" pkg))))
        (when (and fn (fboundp fn)) (funcall fn))))
    (ignore-errors
      (let* ((wb-pkg (find-package :generix.workbench))
             (wb-fn (and wb-pkg (find-symbol "STOP-WORKBENCH-MCP-SERVER" wb-pkg))))
        (when (and wb-fn (fboundp wb-fn)) (funcall wb-fn))))
    (ignore-errors (generix.side2:side2-disconnect-all))
    (when (eq session *active-session*)
      (setf *inspection-mode-p* nil
            generix.theme:*minimal-session-p* nil))
    (when (and (eq (session-workspace-mode session) :workspace)
               (ignore-errors (setting-value :auto-save-session)))
      (ignore-errors (save-workspace-session :session session)))
    (cancel-ui-capture session)
    (free-desktop-menu-canvas session)
    (free-presentation-menu-canvas session)
    (free-keymap-overlay-canvas session)
    (generix.palette:meta-run-cancel-target-pick (session-engine session))
    (ignore-errors (generix.palette:destroy-meta-run-pool (session-engine session)))
    (when (session-front-panel session) (%resize-extra-strips session nil))
    (detach-session-bars session)
    (setf (session-running-p session) nil)
    ;; Wake any REPL thread blocked on the main-loop eval mailbox
    (sb-thread:with-mutex ((%session-eval-lock session))
      (dolist (req (%session-eval-queue session))
        (setf (%eval-request-done-p req) t
              (%eval-request-error-string req) "Session shutting down"))
      (setf (%session-eval-queue session) nil)
      (sb-thread:condition-broadcast (%session-eval-cond session)))
    (when (session-bus-stop session)
      (ignore-errors (funcall (session-bus-stop session)))
      (setf (session-bus-stop session) nil))
    (dolist (wk (list-workers))
      (ignore-errors (destroy-worker wk)))
    (dolist (nw (copy-list (session-native-windows session)))
      (ignore-errors (destroy-native-lisp-window nw (session-engine session))))
    (setf (session-native-windows session) nil)
    (when (session-repl-socket session)
      (ignore-errors (sb-bsd-sockets:socket-close (session-repl-socket session)))
      (setf (session-repl-socket session) nil))
    (when (and (session-repl-thread session)
               (sb-thread:thread-alive-p (session-repl-thread session))
               (not (eq (session-repl-thread session) sb-thread:*current-thread*)))
      (ignore-errors (sb-thread:terminate-thread (session-repl-thread session)))
      (setf (session-repl-thread session) nil))
    (when (/= (session-top-bar-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (session-top-bar-tex session))))
    (when (session-top-bar-canvas session)
      (destroy-rgba-canvas (session-top-bar-canvas session)))
    (if (%session-backdrop-outputs session)
        (progn
          (%free-output-backing-list (session-backend session) (%session-backdrop-outputs session))
          (setf (%session-backdrop-outputs session) nil
                (%session-backdrop-canvas session) nil
                (%session-backdrop-tex session) +hal-handle-null+))
        (progn
          (when (/= (%session-backdrop-tex session) +hal-handle-null+)
            (ignore-errors (backend-destroy-texture (session-backend session)
                                                    (%session-backdrop-tex session))))
          (when (%session-backdrop-canvas session)
            (destroy-rgba-canvas (%session-backdrop-canvas session)))))
    (when (fboundp '%release-session-shader-caches)
      (ignore-errors (%release-session-shader-caches session)))
    (ignore-errors (generix.gpu-ui:gpu-ui-shutdown-hal (session-backend session)))
    (when (or (null *active-session*) (eq *active-session* session))
      (ignore-errors (gx.shader:shutdown-cpu-workers)))
    (when (/= (%session-front-panel-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-front-panel-tex session))))
    (when (%session-front-panel-canvas session)
      (destroy-rgba-canvas (%session-front-panel-canvas session)))
    (when (/= (%session-subpanel-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-subpanel-tex session))))
    (when (%session-subpanel-canvas session)
      (destroy-rgba-canvas (%session-subpanel-canvas session)))
    (setf *tab-bar-hit-boxes* nil)
    (when (session-engine session)
      (engine-set-tab-bar-quad (session-engine session) +hal-handle-null+ 0 0 0 0))
    (dolist (strip (session-tab-strips session)) (free-tab-strip session strip))
    (setf (session-tab-strips session) nil)
    (stop-dbus-notification-bridge)
    (dismiss-notification :all)
    (when (/= (%session-toast-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-toast-tex session))))
    (when (%session-toast-canvas session)
      (destroy-rgba-canvas (%session-toast-canvas session)))
    (when (eq generix.tier1:*overview-emit-fn* (%session-overview-emit-closure session))
      (setf generix.tier1:*overview-emit-fn* nil))
    (%release-overview-resources session)
    (when (eq generix.tier1:*screenshot-overlay-emit-fn* (%session-screenshot-overlay-emit-closure session))
      (setf generix.tier1:*screenshot-overlay-emit-fn* nil))
    (ignore-errors (generix.litho-overlays:release-litho-overlays (session-backend session)))
    (when (/= (%session-screenshot-overlay-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-screenshot-overlay-tex session))))
    (when (%session-screenshot-overlay-canvas session)
      (destroy-rgba-canvas (%session-screenshot-overlay-canvas session)))
    (%stop-screensaver session :shutdown t)
    (%release-lock-screen-resources session)
    (when (session-engine session)
      (dolist (s (engine-list-all-active-surfaces (session-engine session) :include-parked t))
        (when (surface-entry-chrome-canvas s)
          (ignore-errors (destroy-rgba-canvas (surface-entry-chrome-canvas s)))
          (setf (surface-entry-chrome-canvas s) nil))))
    (when (/= (session-overlay-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (session-overlay-tex session))))
    (when (session-canvas session)
      (destroy-rgba-canvas (session-canvas session)))
    (when (session-engine session)
      (destroy-tier1-engine (session-engine session)))
    (when (session-backend session)
      (destroy-c-hal-backend (session-backend session)))
    (when (eq *active-session* session)
      (setf *active-session* nil))))

(defun %step-session-motions (session)
  "Advance active spring/eased chrome & window motions cleanly (strictly 0 B GC when idle)."
  (let* ((eng (session-engine session))
         (win-springs-now (and eng (generix.tier1:engine-window-springs-active-p eng)))
         (any-now (or win-springs-now (generix.motion:motion-any-active-p))))
    (when (or any-now (%session-motion-was-active-p session))
      (let* ((still-motion (generix.motion:motion-step-all))
             (still-win (and eng (generix.tier1:engine-step-window-springs eng)))
             (still-active (or still-motion still-win)))
        ;; 1) Springy Super-Workbench drop-down slide
        (let ((wb-win (session-workbench-win session)))
          (when (native-window-live-p wb-win)
            (let ((entry (window-entry wb-win)))
              (cond
                ((generix.motion:motion-active-p :workbench-slide)
                 (setf (getf (surface-entry-ext entry) :render-y-offset)
                       (round (generix.motion:motion-value :workbench-slide)))
                 (engine-mark-dirty eng))
                ((getf (surface-entry-ext entry) :render-y-offset)
                 (remf (surface-entry-ext entry) :render-y-offset)
                 (engine-mark-dirty eng))))))
        ;; 2) Venetian-blind window shade roll-up / unroll
        (let ((shade-entry (%session-shade-anim-entry session)))
          (when shade-entry
            (cond
              ((not (surface-entry-active-p shade-entry))
               (remf (surface-entry-ext shade-entry) :shade-render-height)
               (setf (%session-shade-anim-entry session) nil))
              ((generix.motion:motion-active-p :window-shade)
               (setf (getf (surface-entry-ext shade-entry) :shade-render-height)
                     (max 24 (round (generix.motion:motion-value :window-shade))))
               (engine-mark-dirty eng))
              (t
               (remf (surface-entry-ext shade-entry) :shade-render-height)
               (setf (%session-shade-anim-entry session) nil)
               (engine-mark-dirty eng)))))
        ;; 3) Transient 180ms BSP tile-swap wireframe flash
        (cond
          ((generix.motion:motion-active-p :bsp-swap-flash)
           (let* ((frac (max 0.0f0 (min 1.0f0 (generix.motion:motion-value :bsp-swap-flash))))
                  (alpha (logand #xFF (round (* 220.0f0 frac)))))
             (setf (engine-swap-flash-rgba eng)
                   (if (plusp alpha) (logior #xF5B94200 alpha) 0))
             (engine-mark-dirty eng)))
          ((/= (engine-swap-flash-rgba eng) 0)
           (setf (engine-swap-flash-rgba eng) 0)
           (engine-mark-dirty eng)))
        ;; 4) Front Panel auto-hide glide & Subpanel / Overlay reveal springs
        (when (or (and (session-front-panel session)
                       (generix.motion:motion-active-p :front-panel-glide))
                  (generix.motion:motion-active-p :subpanel-reveal)
                  (generix.motion:motion-active-p :overlay-reveal)
                  (and (%session-motion-was-active-p session) (not still-active)))
          (engine-mark-dirty eng))
        ;; 5) Active UI-TAB-VIEW indicator glides (0 B when idle)
        (generix.ui::step-active-tab-glides)
        (setf (%session-motion-was-active-p session) still-active)
        t))))

(defun %hot-corner-dwelling-p (session)
  "Shorten the idle wait only while the hot corner can still fire."
  (and (%session-pointer-moved-p session)
       (eq (session-workspace-mode session) :workspace)
       (let ((eng (session-engine session)))
         (and eng (not (engine-locked-p eng))
              (generix.overview:overview-hot-corner-pending-p
               (session-overview session) (engine-pointer-x eng) (engine-pointer-y eng))))))

(defun %step-overview (session)
  "Check the top-left Mission Control hot corner and advance overview animations (0 B GC when idle)."
  (when (eq (session-workspace-mode session) :workspace)
    (let ((eng (session-engine session))
          (ov (session-overview session)))
      (when (and (%session-pointer-moved-p session)
                 (not (engine-locked-p eng))
                 (not (quit-confirmation-p session))
                 (null (%session-drag-mode session))
                 (null (menu-target session))
                 (null (switcher-ids session))
                 (not (generix.desktop-menu:desktop-menu-open-p (session-desktop-menu session)))
                 (not (generix.presentation-menu:presentation-menu-open-p (session-presentation-menu session)))
                 (not (generix.keymap-overlay:keymap-overlay-open-p (session-keymap-overlay session)))
                 (not (generix.palette:meta-run-target-pick-active-p))
                 (null (generix.palette:meta-run-window))
                 (not (generix.overview:overview-active-p ov))
                 (not (generix.screenshot-overlay:screenshot-overlay-active-p
                       (session-screenshot-overlay session))))
        (let ((px (the fixnum (truncate (engine-pointer-x eng))))
              (py (the fixnum (truncate (engine-pointer-y eng)))))
          (when (eq :trigger (generix.overview:overview-check-hot-corner ov px py))
            (let ((*active-session* session))
              (invoke-command 'toggle-mission-control nil)))))
      (when (generix.overview:overview-visible-p ov)
        (generix.overview:overview-step ov eng)
        (unless (generix.overview:overview-visible-p ov)
          (when (eq generix.tier1:*overview-emit-fn* (%session-overview-emit-closure session))
            (setf generix.tier1:*overview-emit-fn* nil))
          (setf (%session-overview-was-visible-p session) nil)
          (%release-overview-resources session)
          (sync-input-grab session)
          (%mark-all-native-dirty session))))))

(defun session-step (session &key (timeout-ms 16))
  "Pump one idle-aware desktop cycle: drain REPL mailbox, wait for HAL events,
drain HAL events once, advance repeat/motions/overview, sync dirty HUD/chrome/windows,
and commit to Tier 0 at most ONCE when scene or native pane state actually changed."
  (setf (session-wait-limit session) most-positive-fixnum)
  (poll-session session)
  (%session-drain-eval-queue session)
  (when (session-screensaver session)
    (%schedule-screensaver-frame session))
  (setf timeout-ms (min timeout-ms (session-wait-limit session)))
  (let ((high-rate (session-high-rate-active-p session))
        (eng-now (session-engine session)))
    (generix.side2:side2-wait-events (session-backend session)
                         (cond
                           (high-rate (min timeout-ms 2))
                           ((or (generix.motion:motion-any-active-p)
                                (and eng-now (generix.tier1:engine-window-springs-active-p eng-now)))
                            ;; 120 Hz pacing during active spatial spring animations
                            (min timeout-ms 8))
                           ((or (%session-repeat-active-p session)
                                (generix.overview:overview-visible-p (session-overview session))
                                (%hot-corner-dwelling-p session)
                                (generix.litho-overlays:litho-overlays-dwelling-p))
                            (min timeout-ms 16))
                           (t timeout-ms)))
    (when high-rate
      (poll-session session)))
  (let ((eng (session-engine session)))
    (engine-drain-events eng)
    (unless (= (%display-output-gen session) (engine-output-generation eng))
      (refresh-display-profiles session))
    (%session-drain-eval-queue session)
    (%tick-key-repeat session)
    (generix.shelf:drain-external-history session)
    (%step-session-motions session)
    (unless (session-screensaver session) (%step-overview session))
    (%step-screensaver session)
    (when (session-sync-hud session)
      (engine-mark-dirty eng))
    (generix.litho-overlays:sync-litho-overlays session)
    (engine-tick eng :force-commit nil :drain-events nil)))

(defparameter *fault-log-burst-limit* 5
  "Maximum detailed fault logs/notifications/backtraces emitted per *FAULT-LOG-WINDOW-SECONDS*.")

(defparameter *fault-log-window-seconds* 2
  "Duration in seconds of the rolling compositor fault log rate-limit window.")

(defun %safe-condition-message (condition)
  "Extract a bounded diagnostic string from CONDITION without invoking user PRINT-OBJECT methods."
  (let ((control (and (typep condition 'simple-condition)
                      (simple-condition-format-control condition))))
    (if (stringp control)
        (subseq control 0 (min 256 (length control)))
        (generix.worker::short-name (type-of condition)))))

(defun %session-fault-recordable-p (session)
  "Return T when SESSION has remaining detailed fault-capture budget in the current window."
  (let* ((now (get-internal-real-time))
         (start (%session-fault-log-window-start session))
         (window-ticks (* *fault-log-window-seconds* internal-time-units-per-second)))
    (or (zerop start)
        (>= (- now start) window-ticks)
        (< (%session-fault-log-window-count session) *fault-log-burst-limit*))))

(defun record-compositor-incident (session condition &optional (phase :session-step))
  (unless (typep condition 'sb-sys:interactive-interrupt)
    ;; Both the snapshot and its history spine must outlive a Tier 1 arena rewind.
    (sb-vm:without-arena
      (let* ((snapshot (generix.workbench-eval:capture-incident condition :compositor phase))
             (previous (first (session-incidents session)))
             (repeated (and previous
                            (equal (getf previous :phase) (getf snapshot :phase))
                            (equal (getf previous :condition) (getf snapshot :condition))
                            (equal (getf previous :message) (getf snapshot :message))
                            (equal (getf previous :frames) (getf snapshot :frames)))))
        (when repeated (pop (session-incidents session)))
        (setf (getf snapshot :count) (if repeated (1+ (getf previous :count 1)) 1))
        (push snapshot (session-incidents session))
        (let ((tail (nthcdr 7 (session-incidents session)))) (when tail (setf (cdr tail) nil)))))))

(defun %report-session-fault (session condition &key (phase :session-step) window)
  "Record a caught compositor/app fault on SESSION with rolling log/toast rate limiting."
  (sb-vm:without-arena
    (let* ((now (get-internal-real-time))
           (start (%session-fault-log-window-start session))
           (window-ticks (* *fault-log-window-seconds* internal-time-units-per-second))
           (msg (or (and (first (session-incidents session))
                         (eq (getf (first (session-incidents session)) :phase) phase)
                         (getf (first (session-incidents session)) :message))
                    (%safe-condition-message condition)))
           (win-title (when (and window (typep window 'native-lisp-window))
                        (let ((e (window-entry window)))
                          (and e (surface-entry-title e))))))
      (incf (session-fault-count session))
      (setf (session-last-fault session) msg)
      (when (or (zerop start) (>= (- now start) window-ticks))
        (setf (%session-fault-log-window-start session) now
              (%session-fault-log-window-count session) 0))
      (let ((wcount (incf (%session-fault-log-window-count session))))
        (cond
          ((<= wcount *fault-log-burst-limit*)
           (if win-title
               (format *error-output*
                       "~&[generix] FAULT CAUGHT (#~D, ~A in ~S, desktop kept alive): ~A~%"
                       (session-fault-count session) phase win-title msg)
               (format *error-output*
                       "~&[generix] FAULT CAUGHT (#~D, ~A, desktop kept alive): ~A~%"
                       (session-fault-count session) phase msg))
           (ignore-errors
             (push-notification :app-name "generix-fault"
                                :summary (if win-title
                                             (format nil "App Fault #~D: ~A"
                                                     (session-fault-count session) win-title)
                                             (format nil "Live Fault #~D (Desktop Alive)"
                                                     (session-fault-count session)))
                                :body msg
                                :urgency :critical
                                :timeout-ms 7000))
           (when (session-front-panel session)
             (ignore-errors
               (front-panel-set-mouse-doc
                (session-front-panel session)
                (format nil "[FAULT #~D] ~A" (session-fault-count session) msg)
                "Fix & Super+Shift+r Reload" "Open Listener (Super+l)" "Inspect" nil)))
           (when (native-window-live-p (session-listener-win session))
             (ignore-errors
               (listener-app-push-history
                (native-window-app (session-listener-win session))
                "[compositor-fault-guard]" msg :error-p t))))
          (t
           (incf (session-fault-suppressed-count session))
           (when (= wcount (1+ *fault-log-burst-limit*))
             (format *error-output*
                     "~&[generix] FAULT RATE-LIMITED (#~D, ~A~@[ in ~S~]): suppressing repeated fault logs for ~Ds (~A)~%"
                     (session-fault-count session) phase win-title *fault-log-window-seconds* msg)))))))
  0)

(defun %finish-native-window-input-fault (session win condition phase motion-p)
  "Post-unwind bookkeeping for an isolated native-window input fault."
  (let ((msg (%safe-condition-message condition)))
    (when win
      (generix.windows::note-native-window-input-fault win msg :motion-p motion-p))
    (%report-session-fault session condition :phase phase :window win))
  nil)

(defmacro with-native-window-input-guard ((session win &key (phase :input) motion-p on-fault) &body body)
  "Execute BODY for native window WIN, isolating any Lisp ERROR so a broken app
cannot unwind ENGINE-DRAIN-EVENTS, wedge the HAL ring, or starve other windows (0 B healthy path)."
  (let ((s-var (gensym "SESSION"))
        (w-var (gensym "WIN"))
        (done (gensym "DONE"))
        (on-err (gensym "ON-ERROR"))
        (cond-var (gensym "COND"))
        (fault-var (gensym "FAULT")))
    `(let ((,s-var ,session)
           (,w-var ,win)
           (,fault-var nil))
       (if ,(if motion-p
                `(and ,w-var (generix.windows::native-window-motion-throttled-p ,w-var))
                nil)
           (values nil nil)
           (multiple-value-prog1
               (block ,done
                 (flet ((,on-err (,cond-var)
                          (unless (typep ,cond-var 'sb-sys:interactive-interrupt)
                            (when (%session-fault-recordable-p ,s-var)
                              (ignore-errors (record-compositor-incident ,s-var ,cond-var ,phase)))
                            (setf ,fault-var ,cond-var)
                            (return-from ,done (values nil nil)))))
                   (declare (dynamic-extent #',on-err))
                   (handler-bind ((error #',on-err))
                     (multiple-value-prog1 (progn ,@body)
                       (when ,w-var (generix.windows::note-native-window-input-ok ,w-var))))))
             (when ,fault-var
               (%finish-native-window-input-fault ,s-var ,w-var ,fault-var ,phase ,motion-p)
               ,@(when on-fault (list on-fault))))))))

(defun session-step-guarded (session &key (timeout-ms 16) step-fn)
  "Run one compositor cycle inside a Genera-style Fault Guard so a live-edit typo or runtime
error inside rendering/input NEVER kills the compositor, Wayland clients, or :4005 REPL."
  (let ((faulted-cond nil))
    (block done
      (flet ((on-error (c)
               (when (typep c 'sb-sys:interactive-interrupt)
                 (setf (session-running-p session) nil)
                 (return-from done 0))
               (when (%session-fault-recordable-p session)
                 (ignore-errors (record-compositor-incident session c :session-step)))
               (setf faulted-cond c)
               (return-from done 0)))
        (declare (dynamic-extent #'on-error))
        (handler-bind ((error #'on-error))
          (return-from session-step-guarded
            (if step-fn
                (funcall step-fn session)
                (session-step session :timeout-ms timeout-ms))))))
    (when faulted-cond
      (ignore-errors (cancel-ui-capture session))
      (%disarm-key-repeat session)
      (%end-window-drag session)
      (%report-session-fault session faulted-cond :phase :session-step))
    0))

(defun %load-user-config-safe ()
  "Load startup Lisp and generated settings, reporting errors without killing the desktop."
  (handler-case
      (when (load-user-config) (format t "  Loaded user configuration.~%"))
    (error (c)
      (format *error-output* "~&[generix] Warning loading configuration: ~A~%" c)
      (push-notification
       :app-name "generix-settings" :summary "Configuration did not fully load"
       :body (if (config-write-blocked-p)
                 "Saving paused. Repair settings.lisp and reload."
                 "Check config.lisp and the launch log.")
       :timeout-ms 12000))))

(defun %load-user-plugins-safe ()
  "Discover and load external plugins from :plugin-search-paths safely."
  (handler-case
      (let ((loaded (generix.plugins:load-generix-plugins)))
        (when loaded
          (format t "  Loaded ~D external plugin~:P: ~{~A~^, ~}~%"
                  (length loaded)
                  (mapcar #'generix.plugins:plugin-name loaded))))
    (error (c)
      (format *error-output* "~&[generix] Warning loading external plugins: ~A~%" c))))

(defun %load-live-packages-safe (&optional session)
  "Load active Tier 2 live packages without ever blocking desktop Frame 1 or trial readiness.
Packages that already carry a valid generation-keyed precompile stamp load immediately (<0.3 s).
Cold packages (e.g. first login into a new desktop generation) precompile in an isolated
background thread and hot-activate on the UI thread via %SESSION-ENQUEUE-EVAL."
  (handler-case
      (multiple-value-bind (warm cold)
          (generix.packages:plan-active-live-packages)
        (let ((ok-warm nil)
              (bad-warm nil))
          (dolist (item warm)
            (let ((id (getf item :id))
                  (ver (getf item :version))
                  (path (getf item :path)))
              (handler-case
                  (multiple-value-bind (ok detail)
                      (generix.packages:hot-load-live-package path
                                                              :precompile-p nil
                                                              :notify-p nil)
                    (if ok
                        (push (format nil "~A@~A" id ver) ok-warm)
                        (progn
                          (push id bad-warm)
                          (format *error-output* "~&[generix] Warm live package ~A@~A failed: ~A~%" id ver detail))))
                (error (c)
                  (push id bad-warm)
                  (format *error-output* "~&[generix] Warm live package ~A@~A error: ~A~%" id ver c)))))
          (when ok-warm
            (format t "  Loaded ~D cached live package~:P: ~{~A~^, ~}~%"
                    (length ok-warm) (nreverse ok-warm)))
          (when bad-warm
            (format *error-output* "~&[generix] Skipped ~D failing live package~:P: ~{~A~^, ~}~%"
                    (length bad-warm) (nreverse bad-warm))))
        (when cold
          (if (null session)
              ;; No live session mailbox (e.g. direct call): load synchronously.
              (let ((results (generix.packages:load-active-live-packages :reuse-stamp-p t)))
                (when results
                  (format t "  Loaded ~D live package~:P.~%"
                          (count-if (lambda (r) (getf r :ok)) results))))
              ;; Live session: precompile cold packages asynchronously so Frame 1 &
              ;; world-ready never wait on worker subprocesses!
              (progn
                (format t "  Background-precompiling ~D live package~:P for this generation...~%"
                        (length cold))
                (sb-thread:make-thread
                 (lambda ()
                   (let ((activated nil)
                         (failed nil))
                     (dolist (item cold)
                       (unless (session-running-p session) (return))
                       (let ((id (getf item :id))
                             (ver (getf item :version))
                             (path (getf item :path)))
                         (handler-case
                             (progn
                               (unless (and (stringp path) (uiop:directory-exists-p path))
                                 (error "Active package directory missing: ~A" path))
                               (multiple-value-bind (ok detail)
                                   (generix.packages:precompile-live-package path)
                                 (unless ok
                                   (error "~A" detail)))
                               (when (session-running-p session)
                                 (multiple-value-bind (vals err)
                                     (%session-enqueue-eval
                                      session
                                      `(generix.packages:hot-load-live-package
                                        ,path :precompile-p nil :notify-p nil))
                                   (if (and (null err) (first vals))
                                       (push (format nil "~A@~A" id ver) activated)
                                       (error "~A" (or err (second vals) "UI-thread load failed"))))))
                           (error (c)
                             (push id failed)
                             (format *error-output*
                                     "~&[generix] Background live package ~A@~A failed (using base): ~A~%"
                                     id ver c)))))
                     (when (session-running-p session)
                       (when activated
                         (let ((ok-list (nreverse activated)))
                           (format t "~&[generix] Activated ~D live package~:P: ~{~A~^, ~}~%"
                                   (length ok-list) ok-list)
                           (finish-output)
                           (%session-enqueue-eval
                            session
                            `(push-notification
                              :app-name "generix-packages"
                              :summary ,(format nil "Activated ~D live package~:P" (length ok-list))
                              :body ,(format nil "~{~A~^, ~}" ok-list)
                              :timeout-ms 4000))))
                       (when failed
                         (%session-enqueue-eval
                          session
                          `(push-notification
                            :app-name "generix-packages"
                            :summary ,(format nil "Skipped ~D live package~:P" (length failed))
                            :body ,(format nil "Fell back to base: ~{~A~^, ~}" (nreverse failed))
                            :timeout-ms 8000))))))
                 :name "generix-pkg-startup")))))
    (error (c)
      (format *error-output* "~&[generix] Warning loading live packages: ~A~%" c))))

(define-command reload-plugins ((ignored presentation-object))
    (:keybinding nil)
  "Reload all external Generix plugins from :plugin-search-paths."
  (declare (ignore ignored))
  (let ((loaded (generix.plugins:reload-generix-plugins)))
    (when *active-session*
      (push-notification :app-name "generix-plugins"
                         :summary "Plugins Reloaded"
                         :body (format nil "~D external plugin~:P active" (length loaded))
                         :timeout-ms 3000))
    loaded))

(define-command reload-desktop-fonts ((ignored presentation-object))
    (:keybinding nil)
  "Re-resolve FreeType font faces (preferring Generix CADR) and repaint the desktop live."
  (declare (ignore ignored))
  (let* ((ok (generix.canvas:reload-fonts))
         (paths (generix.canvas:active-font-paths))
         (mono (getf paths :mono))
         (ui (getf paths :ui)))
    (when *active-session*
      (%mark-all-native-dirty *active-session*)
      (push-notification
       :app-name "generix-font"
       :summary (if ok "Desktop Fonts Reloaded" "Font Reload Fallback")
       :body (format nil "Mono: ~A | UI: ~A"
                     (if mono (file-namestring mono) "bitmap")
                     (if ui (file-namestring ui) "bitmap"))
       :timeout-ms 3500))
    paths))

(defun %enforce-minimal-session-invariants (session)
  "Re-assert --minimal WM invariants after loading user config (zero gap, flat chrome; GPU materials default :off unless explicitly overridden)."
  (when (session-minimal-p session)
    (setf generix.theme:*minimal-session-p* t
          (engine-window-gap (session-engine session)) 0.0f0)
    (let ((mdesc (find-setting :gpu-ui-materials)))
      (when (and mdesc (eq (setting-modified-by mdesc) :default))
        (setf generix.gpu-ui:*gpu-ui-materials-mode* :off)))
    (when (session-pure-kms-p session)
      (let ((tdesc (find-setting :active-theme)))
        (when (and tdesc (eq (setting-modified-by tdesc) :default))
          (set-active-theme :casio-lcd))))
    (%sync-foreign-frame-insets session)
    (%sync-backdrop session :force t)
    (%sync-front-panel session :force t)
    (%sync-chrome-mode session)))

(defun run-nested-session (&key (width 1280) (height 720) (repl-port 4005) (minimal-p nil))
  "Launch generix nested inside an existing Wayland desktop (clean daily-driver workspace)."
  (generix.world:install-world-tools)
  (let* ((eff-minimal-p (or minimal-p
                            (string-equal "minimal" (or (uiop:getenvp "LILAC_SESSION_PROFILE") ""))))
         (session (make-workspace-session :nested-p t :headless-p nil
                                          :width width :height height
                                          :initial-layout :bsp
                                          :launch-listener-p nil
                                          :launch-inspector-p nil
                                          :minimal-p eff-minimal-p)))
    (unwind-protect
         (progn
           (%load-user-config-safe)
           (if eff-minimal-p
               (%enforce-minimal-session-invariants session)
               (progn
                 (%load-user-plugins-safe)
                 (%load-live-packages-safe session)))
           (setf *auto-save-config-p* (not eff-minimal-p))
           (unless eff-minimal-p
             (generix.sound:play-ui-sound :boot))
           (let ((repl-kind (session-start-repl-server session :port repl-port)))
             (format t "~%=== generix nested ~Aworkspace running ===~%"
                     (if eff-minimal-p "minimal " ""))
             (format t "  WAYLAND_DISPLAY=~A~%" (session-display-name session))
             (when repl-kind (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port))
             (format t "  Keys: Super+c (cadrlet), Super+Space/r (Meta-Run), Super+Return (term), Super+x/v/[/]/= (BSP split), Super+f (fullscreen), Super+Esc (quit)~%~%")
             (finish-output)
             (when eff-minimal-p
               (%spawn-cadrlet session))
             (loop while (session-running-p session) do
               (session-step-guarded session :timeout-ms 150))))
      (setf *auto-save-config-p* nil)
      (destroy-desktop-session session))))

(defun %export-dbus-wayland-env (display-name &optional xdisplay-name bridge-socket)
  "Propagate WAYLAND_DISPLAY, DISPLAY (XWayland), GENERIX_KMS_BRIDGE_SOCK, and
XDG_CURRENT_DESKTOP to systemd/D-Bus. Skips Wayland-specific variables when
running on the bare-metal KMS backend (kms-*)."
  (when (and (stringp display-name) (> (length display-name) 0))
    (let* ((kms-p (and (>= (length display-name) 4)
                       (string= "kms-" display-name :end2 4)))
           (has-x (and (not kms-p) (stringp xdisplay-name) (> (length xdisplay-name) 0)))
           (has-scale (and (not kms-p) (stringp *xwayland-scale-env*) (> (length *xwayland-scale-env*) 0)))
           (has-bridge (and (stringp bridge-socket) (> (length bridge-socket) 0)))
           (env-vars (append
                      (if kms-p
                          (list "XDG_CURRENT_DESKTOP=generix"
                                "XDG_SESSION_TYPE=unspecified")
                          (append (list (format nil "WAYLAND_DISPLAY=~A" display-name)
                                        "XDG_CURRENT_DESKTOP=generix"
                                        "XDG_SESSION_TYPE=wayland")
                                  (when has-x (list (format nil "DISPLAY=~A" xdisplay-name)))
                                  (when has-scale (list (format nil "GENERIX_NYXT_SCALE=~A" *xwayland-scale-env*)))))
                      (when has-bridge
                        (list (format nil "GENERIX_KMS_BRIDGE_SOCK=~A" bridge-socket)))))
           (names (append
                   (if kms-p
                       '("XDG_CURRENT_DESKTOP" "XDG_SESSION_TYPE")
                       (append '("WAYLAND_DISPLAY" "XDG_CURRENT_DESKTOP" "XDG_SESSION_TYPE")
                               (when has-x '("DISPLAY"))
                               (when has-scale '("GENERIX_NYXT_SCALE"))))
                   (when has-bridge '("GENERIX_KMS_BRIDGE_SOCK")))))
      (ignore-errors
        (sb-ext:run-program
         "/usr/bin/env"
         (append env-vars
                 (list "dbus-update-activation-environment" "--systemd")
                 names)
         :wait nil :output nil :error nil)))))

(defun run-standalone-session (&key (repl-port 4005) (spawn-terminal-p t) (minimal-p nil)
                                    (backend nil) (wl-bridge-p nil))
  "Launch generix directly on bare DRM/KMS (clean daily-driver workspace, or thin minimal WM with cadrlet when MINIMAL-P is true).
BACKEND may be :wlroots (default) or :kms (direct libhal_kms.so with zero Wayland/wlroots),
or selected via GENERIX_HAL_BACKEND=kms. When WL-BRIDGE-P is true (or GENERIX_WL_BRIDGE=1) on :kms,
starts the optional out-of-process Phase C generix-wl-bridge compatibility daemon.
Hardware VT switching (Ctrl+Alt+F1..F12) is handled directly in Tier 0 C for safety."
  (generix.world:install-world-tools)
  (let* ((eff-minimal-p (or minimal-p
                            (string-equal "minimal" (or (uiop:getenvp "LILAC_SESSION_PROFILE") ""))))
         (eff-bridge-p (or wl-bridge-p
                           (member (or (uiop:getenvp "GENERIX_WL_BRIDGE") "")
                                   '("1" "true" "yes") :test #'string-equal)))
         (session (make-workspace-session :backend backend
                                          :nested-p nil :headless-p nil
                                          :width 0 :height 0
                                          :initial-layout :bsp
                                          :launch-listener-p nil
                                          :launch-inspector-p nil
                                          :minimal-p eff-minimal-p)))
    (unwind-protect
         (progn
           (%load-user-config-safe)
           (if eff-minimal-p
               (%enforce-minimal-session-invariants session)
               (progn
                 (%load-user-plugins-safe)
                 (%load-live-packages-safe session)))
           (setf *auto-save-config-p* (not eff-minimal-p))
           (when eff-bridge-p
             (start-wl-bridge :session session))
           (unless eff-minimal-p
             (generix.sound:play-ui-sound :boot))
           (let ((bsock (ignore-errors (backend-bridge-socket (session-backend session)))))
             (%sync-process-display-env (session-display-name session)
                                        (backend-xwayland-display (session-backend session))
                                        bsock)
             (%export-dbus-wayland-env (session-display-name session)
                                       (backend-xwayland-display (session-backend session))
                                       bsock))
           (start-dbus-notification-bridge)
           (let ((repl-kind (session-start-repl-server session :port repl-port)))
             (format t "~%=== generix standalone DRM/KMS ~Aworkspace running ===~%"
                     (if eff-minimal-p "minimal " ""))
             (format t "  Output: ~Dx~D  WAYLAND_DISPLAY=~A~%"
                     (engine-output-width (session-engine session))
                     (engine-output-height (session-engine session))
                     (session-display-name session))
             (when repl-kind (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port))
             (format t "  Safety: Ctrl+Alt+F1..F12 (VT switch in Tier 0), Super+Esc (clean exit)~%")
             (format t "  Keys: Super+c (cadrlet), Super+Space/r (Meta-Run), Super+Return (term), Super+x/v/[/]/= (BSP split), Super+f (fullscreen)~%~%")
             (finish-output)
             (when (and eff-minimal-p (session-pure-kms-p session))
               (generix.palette:warm-meta-run-pool session))
             (when spawn-terminal-p
               (cond
                 ((and eff-minimal-p (session-pure-kms-p session))
                  ;; Pure KMS Minimal lands on a clean monochrome desktop (apps on demand).
                  nil)
                 (eff-minimal-p (%spawn-cadrlet session))
                 (t (%spawn-terminal session))))
             (loop with trial = (and (generix.world:packaged-p)
                                     (equal "1" (uiop:getenvp "LILAC_WORLD_TRIAL")))
                   for faults = (session-fault-count session)
                   while (session-running-p session) do
               (session-step-guarded session :timeout-ms 150)
               (when (and trial (session-running-p session)
                          (= faults (session-fault-count session))
                          (plusp (engine-frame-count (session-engine session))))
                 (setf trial nil)
                 (generix.world:report-trial-ready)))))
      (setf *auto-save-config-p* nil)
      (destroy-desktop-session session))))
