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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*inspection-mode-p* toggle-inspection-mode open-window-menu)))
(defvar *inspection-mode-p* nil)

(defclass desktop-session ()
  ((backend            :initarg :backend            :initform nil :accessor session-backend)
   (engine             :initarg :engine             :initform nil :accessor session-engine)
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
   ;; Native Lisp window key repeat (zero GC when idle)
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
   ;; Cached cursor shape to avoid redundant control messages
   (last-cursor-shape  :initform -1 :accessor %session-last-cursor-shape)
   ;; Thread-safe main-loop REPL eval mailbox
   (eval-lock          :initform (sb-thread:make-mutex :name "generix-eval-lock") :reader %session-eval-lock)
   (eval-cond          :initform (sb-thread:make-waitqueue :name "generix-eval-cond") :reader %session-eval-cond)
   (eval-queue         :initform nil :accessor %session-eval-queue)
   ;; Common session state
   (display-name       :initarg :display-name       :initform "" :accessor session-display-name)
   (running-p          :initarg :running-p          :initform nil :accessor session-running-p)
   (repl-thread        :initarg :repl-thread        :initform nil :accessor session-repl-thread)
   (repl-socket        :initarg :repl-socket        :initform nil :accessor session-repl-socket)
   (segment-text :initform "" :accessor session-segment-text)
   (swipe-active :initform nil :accessor swipe-active-p)
   (swipe-x :initform 0f0 :accessor swipe-x)
   (swipe-y :initform 0f0 :accessor swipe-y)
   (quit-confirmation :initform nil :accessor quit-confirmation-p)
   (saved-hud-rect :initform nil :accessor saved-hud-rect)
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
   (fault-count        :initform 0   :accessor session-fault-count)
   (last-fault         :initform nil :accessor session-last-fault))
  (:documentation "Live desktop session state (CLOS class for live slot evolution)."))

(defun %make-desktop-session (&rest initargs)
  (apply #'make-instance 'desktop-session initargs))

;;; ---------------------------------------------------------------------------
;;; Core Self-Documenting Desktop & WM Commands
;;; ---------------------------------------------------------------------------

(defmethod app-wants-keyboard-grab-p ((app lisp-editor-app)) t)
(defmethod app-wants-keyboard-grab-p ((app lisp-shell-app)) t)
(defmethod app-wants-keyboard-grab-p ((app command-palette-app)) t)
(defmethod app-wants-keyboard-grab-p ((app run-launcher-app)) t)
(defmethod app-wants-keyboard-grab-p ((app wm-settings-app)) t)
(defmethod app-wants-keyboard-grab-p ((app presentation-listener-app)) (listener-app-focused-p app))
(defmethod app-repeatable-key-p ((app lisp-editor-app) ks mods)
  (and (not (logtest mods #x4c))
       (not (generix.editor::%editor-pending-prefix app))
       (or (member ks '(#xff08 #xffff #xff51 #xff52 #xff53 #xff54))
           (and (<= #x20 ks #x7e)
                (or (editor-minibuffer-active-p app) (eq (editor-mode app) :insert)
                    (find (code-char ks) "hjkl"))))))
(defmethod app-capturing-chords-p ((app wm-settings-app)) (settings-capturing-p app))

(defun focused-entry (eng)
  (loop for i below (engine-surface-count eng) for e = (engine-surface-at eng i)
        when (and (surface-entry-active-p e) (eq (engine-active-activity eng) (surface-entry-activity e))
                  (= (engine-focused-surface-id eng) (surface-entry-id e))) return e))

(defun sync-input-grab (session)
  (let* ((eng (session-engine session)) (entry (focused-entry eng))
         (win (and entry (surface-entry-peer entry))) (locked (engine-locked-p eng))
         (modal (or locked (quit-confirmation-p session) (menu-target session) (switcher-ids session)))
         (inspect (and (session-hud session) (hud-probe-mode-p (session-hud session))))
         (keyboard (or modal (and (session-front-panel session) (generix.front-panel::rename-target (session-front-panel session))) inspect (and entry (surface-shaded-p entry))
                       (and (typep win 'native-lisp-window)
                            (app-wants-keyboard-grab-p (native-window-app win)))))
         (pointer (or modal inspect (inspect-press session) (capture-window session) (%session-drag-mode session))))
    (backend-set-input-grab (engine-backend eng)
                            (logior (if modal +hal-hide-popups+ 0)
                                    (if keyboard +hal-grab-keyboard+ 0)
                                    (if pointer +hal-grab-pointer+ 0)))))

(defun cancel-ui-capture (session &key released)
  (let ((node (capture-target session)) (button (capture-button session)))
    (when node
      (unless released (pushnew button (cancelled-buttons session)))
      (setf (capture-target session) nil (capture-button session) nil (capture-window session) nil)
      (unwind-protect
           (unless released (generix.ui:ui-handle-pointer node :cancel 0 0 button 0))
        (sync-input-grab session)))))

(defun validate-input-owners (session)
  (let ((win (capture-window session)) (eng (session-engine session)))
    (when win
      (let ((root (generix.ui:ui-app-root (native-window-app win))))
        (unless (and (native-window-live-p win) (eq win (generix.ui::root-window root))
                     (eq (window-activity win) (engine-active-activity eng))
                     (generix.ui::eligible-p (capture-target session) root))
          (cancel-ui-capture session))))
    (when (%session-repeat-active-p session)
      (let ((win (repeat-window session)))
        (unless (and (native-window-live-p win) (eq (window-entry win) (focused-entry eng))
                     (eq (repeat-target session) (app-repeat-target (native-window-app win))))
          (%disarm-key-repeat session))))))

(defmethod generix.ui::host-repair-input ((session desktop-session) root)
  (when (null (generix.ui::root-window root))
    (when (and (typep (repeat-target session) 'generix.ui:ui-node)
               (eq root (generix.ui:ui-root-of (repeat-target session))))
      (%disarm-key-repeat session))
    (let ((win (hover-window session)))
      (when (and win (typep (native-window-app win) 'generix.ui:ui-window-app)
                 (eq root (generix.ui:ui-app-root (native-window-app win))))
        (%change-hover-window session nil))))
  (validate-input-owners session))

(defun %presentation-action (session object type label action)
  (let ((*active-session* session))
    (ecase action
      (:inspect (when (invoke-command 'open-inspector nil)
                  (%session-inspect session object type)))
      (:splice (let ((win (invoke-command 'open-listener nil)))
                 (when win
                   (listener-app-splice-object (native-window-app win) object label)
                   (setf (native-window-dirty-p win) t)))))))

(defmethod generix.ui::host-presentation-action ((session desktop-session) node action)
  (%presentation-action session (generix.ui:ui-object node) (generix.ui:ui-ptype node)
                        (nth-value 0 (generix.ui:ui-mouse-doc node)) action))

(defun remember-focus (session entry)
  ;; Store generation-bearing handles, never the recyclable SURFACE-ENTRY slots.
  (let ((id (surface-entry-id entry)))
    (unless (eql id (first (mru-history session)))
      (setf (mru-history session)
            (cons id (loop for previous in (mru-history session)
                           when (and (/= previous id)
                                     (generix.tier1::%find-surface-entry (session-engine session) previous))
                             collect previous))))))

(defun paint-workspace-popup (session w h x y painter)
  (let* ((eng (session-engine session)) (backend (session-backend session))
         (canvas (session-canvas session)))
    (unless (and canvas (= w (canvas-width canvas)) (= h (canvas-height canvas)))
      (when canvas
        (backend-destroy-texture backend (session-overlay-tex session))
        (destroy-rgba-canvas canvas))
      (setf canvas (make-rgba-canvas w h) (session-canvas session) canvas
            (session-overlay-tex session) (backend-create-texture backend w h)))
    (funcall painter canvas)
    (backend-upload-texture backend (session-overlay-tex session) 0 0 w h (canvas-sap canvas) (* w 4))
    (let ((r (engine-overlay-rect eng)))
      (setf (aref r 0) (float x 1f0)
            (aref r 1) (float y 1f0)
            (aref r 2) (float w 1f0) (aref r 3) (float h 1f0)))
    (setf (engine-overlay-texture eng) (session-overlay-tex session)
          (getf (engine-ext eng) :switcher) t)
    (engine-mark-dirty eng)))

(defun draw-switcher (session)
  (let* ((eng (session-engine session))
         (ids (switcher-ids session)) (selected (switcher-index session))
         (rows (min 6 (length ids))) (start (max 0 (- (1+ selected) rows)))
         (w (min 440 (engine-output-width eng))) (h (+ 10 (* 28 rows)))
         (theme (active-theme)))
    (paint-workspace-popup session w h (floor (- (engine-output-width eng) w) 2)
                           (floor (- (engine-output-height eng) h) 2)
     (lambda (canvas)
       (let ((chrome (theme-chrome-ramp theme)))
         (canvas-fill-bevel-rect canvas 0 0 w h (bevel-ramp-base chrome) (bevel-ramp-hi chrome) (bevel-ramp-lo chrome))
         (loop for id in (nthcdr start ids) for i from start for row below rows
               for entry = (generix.tier1::%find-surface-entry eng id)
               for ramp = (if (= i selected) (theme-active-ramp theme) chrome)
               for y = (+ 5 (* 28 row)) when entry do
                 (canvas-fill-bevel-rect canvas 5 y (- w 10) 26 (bevel-ramp-base ramp)
                                         (bevel-ramp-hi ramp) (bevel-ramp-lo ramp))
                 (canvas-draw-text canvas (format nil "~A   ~A" (surface-entry-activity entry) (surface-entry-title entry))
                                   11 (+ y 4) (bevel-ramp-fg ramp))))))))

(defun cycle-switcher (session reverse-p)
  (let ((eng (session-engine session)))
    (unless (switcher-ids session)
      (let* ((all (mapcar #'surface-entry-id (engine-list-all-active-surfaces eng)))
             (order (remove-if-not (lambda (id) (member id all))
                                   (cons (engine-focused-surface-id eng) (mru-history session)))))
        (setf (switcher-ids session) (remove-duplicates (append order all) :from-end t)
              (switcher-index session) (if (member (engine-focused-surface-id eng) all) 0 -1)))
      (%disarm-key-repeat session)
      (sync-input-grab session))
    (when (switcher-ids session)
      (setf (switcher-index session)
            (mod (+ (switcher-index session) (if reverse-p -1 1)) (length (switcher-ids session))))
      (draw-switcher session))))

(defun finish-switcher (session commit)
  (let* ((eng (session-engine session)) (ids (switcher-ids session))
         (target (and commit (generix.tier1::%find-surface-entry eng (nth (switcher-index session) ids)))))
    (setf (switcher-ids session) nil (engine-overlay-texture eng) +hal-handle-null+
          (getf (engine-ext eng) :switcher) nil)
    (when target
      (unless (eq (engine-active-activity eng) (surface-entry-activity target))
        (engine-set-activity eng (surface-entry-activity target)))
      (setf (engine-focused-surface-id eng) (surface-entry-id target))
      (when (surface-entry-floating-p target) (engine-raise-window eng (surface-entry-id target))))
    (%sync-focus-to-backend session)
    (%mark-all-native-dirty session)))

(defun %sync-focus-to-backend (session)
  (let* ((eng (session-engine session))
         (entry (or (focused-entry eng) (first (engine-list-active-surfaces eng))))
         (listener (session-listener-win session)))
    (when entry
      (setf (engine-focused-output-id eng) (surface-entry-output-id entry)
            (engine-focused-surface-id eng) (surface-entry-id entry))
      (let ((o (engine-find-output eng (surface-entry-output-id entry))))
        (when (and o (not (surface-entry-floating-p entry)))
          (setf (getf (output-entry-ext o) :selected) (surface-entry-id entry))))
      (remember-focus session entry))
    (when (and listener (not (eq (and entry (surface-entry-peer entry)) listener)))
      (setf (listener-app-focused-p (native-window-app listener)) nil))
    (validate-input-owners session)
    (backend-focus-surface (engine-backend eng) 0
                           (if (and entry (not (surface-shaded-p entry)) (not (engine-locked-p eng)) (eq (surface-entry-kind entry) :foreign))
                               (surface-entry-id entry) +hal-handle-null+))
    (sync-input-grab session)))

(defun invalidate-ui-layouts (session)
  (dolist (win (session-native-windows session))
    (let ((app (native-window-app win)))
      (when (typep app 'generix.ui:ui-window-app)
        (generix.ui::repair-root (generix.ui:ui-app-root app))))))

(defun %mark-all-native-dirty (session)
  (setf (session-top-bar-dirty-p session) t
        (%session-tab-bar-dirty-p session) t)
  (when (session-front-panel session)
    (setf (front-panel-dirty-p (session-front-panel session)) t))
  (dolist (w (session-native-windows session))
    (setf (native-window-dirty-p w) t))
  (when (session-engine session)
    (dolist (s (engine-list-all-active-surfaces (session-engine session)))
      (when (or (eq (surface-entry-kind s) :foreign) (surface-shaded-p s))
        (setf (surface-entry-chrome-dirty-p s) t)))
    (engine-mark-dirty (session-engine session))))

(defun %session-inspect (session obj &optional ptype)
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(focus-next-output move-window-to-next-output)))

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
              (progn (setf (engine-focused-surface-id eng) +hal-handle-null+)
                     (backend-focus-surface (session-backend *active-session*) 0 +hal-handle-null+)
                     (sync-input-grab *active-session*) (%mark-all-native-dirty *active-session*))))
        dest))))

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
    (let ((eng (session-engine *active-session*)))
      (setf (engine-focused-surface-id eng) (surface-entry-id win))
      (when (surface-entry-floating-p win)
        (engine-raise-window eng (surface-entry-id win)))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)))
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

(define-command lock-session ((ignored presentation-object))
    (:keybinding "Super-Shift-l")
  "Engage the Motif workstation session lock screen (hides all windows & grabs input)."
  (declare (ignore ignored))
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (%disarm-key-repeat *active-session*)
      (when (quit-confirmation-p *active-session*) (dismiss-quit-confirmation *active-session*))
      (when (menu-target *active-session*) (close-window-menu *active-session*))
      (when (hud-probe-mode-p (session-hud *active-session*)) (set-inspection-mode *active-session* nil))
      (setf (inspect-press *active-session*) nil)
      (when (switcher-ids *active-session*) (finish-switcher *active-session* nil))
      (setf (engine-locked-p eng) t
            (%session-lock-input *active-session*) ""
            (%session-lock-status *active-session*) ""
            (%session-lock-dirty-p *active-session*) t)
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
      (setf (engine-locked-p eng) nil
            (%session-lock-input *active-session*) ""
            (%session-lock-status *active-session*) ""
            (%session-lock-dirty-p *active-session*) nil)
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
  (when (eq (session-shell-win session) nw)     (setf (session-shell-win session) nil))
  (when (eq (session-palette-win session) nw)   (setf (session-palette-win session) nil))
  (when (eq (session-launcher-win session) nw)  (setf (session-launcher-win session) nil))
  (when (eq (session-settings-win session) nw)  (setf (session-settings-win session) nil)))

(define-command close-window ((win desktop-window))
    (:keybinding "Super-q")
  "Request WIN (or the currently focused window if NIL) to close cleanly."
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
                      (delete nw (session-native-windows *active-session*))))))
        (when (session-hud *active-session*)
          (setf (hud-dirty-p (session-hud *active-session*)) t))
        (%sync-focus-to-backend *active-session*)
        (%mark-all-native-dirty *active-session*))
      target)))

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Inspect any live desktop presentation object in the Object Inspector."
  (when *active-session*
    (%session-inspect *active-session* obj))
  obj)

(define-command switch-layout-mode ((mode presentation-object))
    (:keybinding "Super-Tab")
  "Hot-swap the Tier 1 layout hook live (:TILED, :MASTER-STACK, :TABBED, :MONOCLE, or :FLOATING)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (hud (session-hud *active-session*))
           (cur (engine-layout-mode eng))
           (activity (engine-find-activity eng (engine-active-activity eng)))
           (toggle (case mode (:toggle-monocle :monocle) (:toggle-tabbed :tabbed)
                              (:toggle-floating-layout :floating)))
           (next (cond
                   ((typep mode 'generix.tier1::activity-layout-mode) mode)
                   (toggle (if (eq cur toggle) (generix.tier1::activity-previous-layout activity)
                               (progn (setf (generix.tier1::activity-previous-layout activity) cur)
                                      toggle)))
                   ((eq cur :tiled) :master-stack)
                   ((eq cur :master-stack) :tabbed)
                   ((eq cur :tabbed) :monocle)
                   ((eq cur :monocle) :floating)
                   ((eq cur :floating) :bsp)
                   (t :tiled))))
      (engine-set-layout-mode eng next)
      (when hud
        (setf (hud-last-action hud) (format nil "> (SWITCH-LAYOUT-MODE ~S)" next)
              (hud-dirty-p hud) t))
      (%mark-all-native-dirty *active-session*)
      next)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(activity-descriptor activity-name activity-layout list-activities create-activity rename-activity delete-activity
            define-window-rule list-window-rules remove-window-rule match-window-rules
            save-workspace-session restore-workspace-session)))

(defun list-activities (&key (session *active-session*))
  "Return this session's descriptors in Front Panel order."
  (let ((engine (session-engine session)))
    (loop for key in (engine-activities engine) collect (engine-find-activity engine key))))

(defun create-activity (name &key (session *active-session*) (layout (engine-layout-mode (session-engine session))))
  "Append a keyword-named workspace and return its live descriptor."
  (prog1 (engine-create-activity (session-engine session) name :layout layout)
    (%mark-all-native-dirty session)
    (auto-save-user-config)))

(defun rename-activity (activity new-name &key (session *active-session*))
  "Rename a workspace in place. Listener splices continue to denote the same object."
  (prog1 (engine-rename-activity (session-engine session) activity new-name)
    (%mark-all-native-dirty session)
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

(defun end-activity-rename (s fp)
  (setf (generix.front-panel::rename-target fp) nil (front-panel-dirty-p fp) t)
  (sync-input-grab s))

(defun activity-rename-key (s fp ks mods state)
  (when (= state +hal-key-pressed+)
    (let ((text (generix.front-panel::rename-text fp)))
      (case ks
        (#xff1b (end-activity-rename s fp))
        (#xff0d
         (let ((name (string-upcase (string-trim " " text))))
           (unless (zerop (length name))
             (let* ((eng (session-engine s)) (key (intern name :keyword))
                    (target (generix.front-panel::rename-target fp))
                    (existing (engine-find-activity eng key)))
               (cond ((not (engine-find-activity eng target)) (end-activity-rename s fp))
                     ((or (null existing) (eq existing target))
                      (rename-activity target key :session s)
                      (end-activity-rename s fp))
                     (t (front-panel-set-mouse-doc fp "Name already in use" nil nil nil)))))))
        (#xff08 (when (plusp (length text))
                  (setf (generix.front-panel::rename-text fp) (subseq text 0 (1- (length text))))))
        (t (when (and (< (length text) 48) (<= 32 ks 126) (zerop (logand mods #x4c)))
             (setf (generix.front-panel::rename-text fp) (concatenate 'string text (string (code-char ks)))))))
      (setf (front-panel-dirty-p fp) t))))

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
    (let ((w (engine-focus-next (session-engine *active-session*))))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
      w)))

(define-command focus-prev-window ((obj presentation-object))
    (:keybinding "Super-k")
  "Move focus to the previous window in the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let ((w (engine-focus-prev (session-engine *active-session*))))
      (%sync-focus-to-backend *active-session*)
      (%mark-all-native-dirty *active-session*)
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(move-window-left move-window-right move-window-up move-window-down
            rename-current-activity session-handle-gesture-swipe toggle-front-panel-reveal)))

(defun move-focused-tile (direction snap-region)
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (if (eq (engine-layout-mode eng) :bsp)
          (engine-bsp-move-window eng direction)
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
      (%mark-all-native-dirty *active-session*)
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

(define-command eval-listener ((app presentation-object))
    (:keybinding "Return")
  "Evaluate the active Presentation Listener's input buffer."
  (declare (ignore app))
  (when *active-session*
    (session-eval-listener-input *active-session*)))

(define-command launch-docs-window ((obj presentation-object))
    (:keybinding "Super-d")
  "Launch a tileable Document Examiner window in the active Activity."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let ((dw (launch-application 'document-examiner (session-engine *active-session*))))
      (push dw (session-native-windows *active-session*))
      (%mark-all-native-dirty *active-session*)
      dw)))

(define-command open-workbench ((obj presentation-object))
    (:keybinding "Super-e")
  "Open or focus the Interactive Lisp Workbench."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (let* ((eng (session-engine session)) (win (session-workbench-win session)))
        (unless (native-window-live-p win)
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
        (let ((entry (window-entry win)))
          (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
            (engine-set-activity eng (surface-entry-activity entry)))
          (setf (engine-focused-surface-id eng) (surface-entry-id entry))
          (when (surface-entry-floating-p entry) (engine-raise-window eng (surface-entry-id entry)))
          (%sync-focus-to-backend session))
        (%mark-all-native-dirty session)
        win))))

(define-command open-side2-mission-control ((obj presentation-object))
    (:keybinding "Super-a")
  "Open or focus Side2 Mission Control: side2d spaces, tabs, coding agents and their questions."
  (declare (ignore obj))
  (let ((session *active-session*))
    (when (and session (eq :workspace (session-workspace-mode session)))
      (let* ((eng (session-engine session)) (win (session-side2-win session)))
        (unless (native-window-live-p win)
          (generix.side2-ui:ensure-side2-connection)
          (setf win (launch-application 'generix.side2-ui:side2-mission-control eng)
                (session-side2-win session) win)
          (push win (session-native-windows session))
          (setf (generix.side2-ui::on-close (native-window-app win))
                (lambda (closing)
                  (%clear-session-native-win-ref session closing)
                  (setf (session-native-windows session)
                        (remove closing (session-native-windows session))))))
        (let ((entry (window-entry win)))
          (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
            (engine-set-activity eng (surface-entry-activity entry)))
          (setf (engine-focused-surface-id eng) (surface-entry-id entry))
          (when (surface-entry-floating-p entry) (engine-raise-window eng (surface-entry-id entry)))
          (%sync-focus-to-backend session))
        (%mark-all-native-dirty session)
        win))))

(define-command open-editor ((obj presentation-object))
    ()
  "Open or focus the native Evil+chord Lisp Code Editor window."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (ew (session-editor-win session)))
      (unless (native-window-live-p ew)
        (setf ew (launch-application 'lisp-editor eng)
              (session-editor-win session) ew)
        (push ew (session-native-windows session)))
      (let ((entry (window-entry ew)))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (when (surface-entry-floating-p entry)
          (engine-raise-window eng (surface-entry-id entry)))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      ew)))

(define-command edit-source ((target presentation-object))
    (:keybinding "M-.")
  "Open TARGET's source file and jump to its definition in the native Lisp Code Editor."
  (when *active-session*
    (let ((ew (invoke-command 'open-editor nil)))
      (when ew
        (let ((eapp (native-window-app ew)))
          (cond
            ((typep target 'protocol-descriptor)
             (when (protocol-source-location target)
               (editor-open-file eapp (protocol-source-location target)
                                 :symbol-name (protocol-name target))))
            ((typep target 'command-descriptor)
             (when (command-source-location target)
               (editor-open-file eapp (command-source-location target)
                                 :symbol-name (command-name target))))
            ((typep target 'application-descriptor)
             (when (application-source-location target)
               (editor-open-file eapp (application-source-location target)
                                 :symbol-name (application-name target))))
            ((typep target 'setting-descriptor)
             (when (setting-source-location target)
               (editor-open-file eapp (setting-source-location target)
                                 :symbol-name (setting-name target))))
            ((typep target 'guarded-hook)
             (let ((sym (find-if #'symbolp
                                 (list (guarded-hook-last-good-fn target)
                                       (guarded-hook-active-fn target)
                                       (guarded-hook-fallback-fn target)))))
               (or (and sym (editor-jump-to-symbol eapp sym))
                   (let ((asd-dir (ignore-errors (asdf:system-source-directory :generix))))
                     (when asd-dir
                       (editor-open-file eapp (merge-pathnames "lisp/tier1.lisp" asd-dir)
                                         :symbol-name "default-tiled-layout"))))))
            ((typep target 'source-reference)
             (editor-open-file eapp (source-reference-path target)
                               :line (source-reference-line target)))
            ((symbolp target)
             (editor-jump-to-symbol eapp target))
            ((or (pathnamep target) (stringp target))
             (editor-open-file eapp target)))
          (%mark-all-native-dirty *active-session*)
          ew)))))

(define-command open-shell ((obj presentation-object))
    (:keybinding "Super-t")
  "Open or focus the Genera Presentation Shell (PTY + SGR colors + clickable file:line links)."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (sw (session-shell-win session)))
      (unless (native-window-live-p sw)
        (setf sw (launch-application 'lisp-shell eng)
              (session-shell-win session) sw)
        (push sw (session-native-windows session)))
      (let ((entry (window-entry sw)))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (when (surface-entry-floating-p entry)
          (engine-raise-window eng (surface-entry-id entry)))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      sw)))

(define-command open-palette ((obj presentation-object))
    (:keybinding "Super-p / Alt-x")
  "Toggle the centered floating fuzzy Command, File, Window, Buffer, and Discovery Palette."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (pw (session-palette-win session))
           (lw (session-launcher-win session)))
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
    (:keybinding "Super-Space / Super-r")
  "Open or dismiss the Run Launcher for native apps, workspace commands and installed programs."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (lw (session-launcher-win session))
           (pw (session-palette-win session)))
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
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (lw (session-listener-win session)))
      (unless (native-window-live-p lw)
        (setf lw (launch-application 'presentation-listener eng)
              (session-listener-win session) lw)
        (push lw (session-native-windows session)))
      (let ((entry (window-entry lw)))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (when (surface-entry-floating-p entry)
          (engine-raise-window eng (surface-entry-id entry)))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      lw)))

(define-command open-inspector ((obj presentation-object))
    (:keybinding "Super-i")
  "Open or focus the Genera Object Inspector window on demand."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (iw (session-inspector-win session)))
      (unless (native-window-live-p iw)
        (setf iw (launch-application 'object-inspector eng)
              (session-inspector-win session) iw)
        (push iw (session-native-windows session)))
      (let ((entry (window-entry iw)))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (when (surface-entry-floating-p entry)
          (engine-raise-window eng (surface-entry-id entry)))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      iw)))

(define-command open-settings ((obj presentation-object))
    (:keybinding "Super-,")
  "Open or focus the interactive WM Settings & Keybinding Studio."
  (declare (ignore obj))
  (when (and *active-session* (eq (session-workspace-mode *active-session*) :workspace))
    (let* ((session *active-session*)
           (eng (session-engine session))
           (sw (session-settings-win session)))
      (unless (native-window-live-p sw)
        (setf sw (launch-application 'wm-settings eng)
              (session-settings-win session) sw)
        (push sw (session-native-windows session)))
      (let ((entry (window-entry sw)))
        (unless (eq (surface-entry-activity entry) (engine-active-activity eng))
          (engine-set-activity eng (surface-entry-activity entry)))
        (setf (engine-focused-surface-id eng) (surface-entry-id entry))
        (when (surface-entry-floating-p entry)
          (engine-raise-window eng (surface-entry-id entry)))
        (%sync-focus-to-backend session))
      (%mark-all-native-dirty session)
      sw)))

(define-command spawn-terminal ((obj presentation-object))
    (:keybinding "Super-Return")
  "Spawn a Wayland terminal emulator via :TERMINAL-COMMAND, $TERMINAL, or $PATH (optionally running OBJ)."
  (when *active-session*
    (%spawn-terminal *active-session* (when (stringp obj) obj))))

(defun draw-quit-confirmation (session)
  (let* ((eng (session-engine session))
         (out (or (engine-find-output eng (engine-focused-output-id eng)) (engine-panel-output eng)))
         (ow (if out (output-entry-width out) (engine-output-width eng)))
         (oh (if out (output-entry-height out) (engine-output-height eng)))
         (w (min ow 300)) (h 92) (r (theme-chrome-ramp (active-theme))))
    (paint-workspace-popup
     session w h (+ (if out (output-entry-x out) 0) (floor (- ow w) 2))
     (+ (if out (output-entry-y out) 0) (max 0 (floor (- oh h) 2)))
     (lambda (canvas)
       (flet ((bevel (x y width height)
                (canvas-fill-bevel-rect canvas x y width height
                                        (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))))
         (bevel 0 0 w h)
         (canvas-draw-text canvas "Quit Generix session?" 14 14 (bevel-ramp-fg r) :font :ui-bold)
         (loop for label in '("YES, EXIT" "CANCEL") for i from 0
               for x = (+ 8 (* i (floor w 2))) do
                 (bevel x 48 (- (floor w 2) 16) 32)
                 (canvas-draw-text canvas label (+ x 8) 55 (bevel-ramp-fg r) :font :ui)))))))

(defun dismiss-quit-confirmation (session)
  (let ((eng (session-engine session)))
    (setf (quit-confirmation-p session) nil
          (engine-overlay-texture eng) +hal-handle-null+ (getf (engine-ext eng) :switcher) nil)
    (let ((rect (shiftf (saved-hud-rect session) nil)))
      (when rect
        (paint-workspace-popup
         session (round (aref rect 2)) (round (aref rect 3)) (aref rect 0) (aref rect 1)
         (lambda (canvas)
           (render-genera-hud canvas eng :display-name (session-display-name session) :hud (session-hud session))))
        (setf (getf (engine-ext eng) :switcher) nil)))
    (engine-mark-dirty eng)
    (sync-input-grab session)))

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
             (when (menu-target s) (close-window-menu s))
             (when (switcher-ids s) (finish-switcher s nil))
             (when (eq (session-workspace-mode s) :hud)
               (setf (saved-hud-rect s) (copy-seq (engine-overlay-rect (session-engine s)))))
             (draw-quit-confirmation s)
             (setf (quit-confirmation-p s) t)
             (sync-input-grab s))))
    t))

(defun quit-confirmation-input (s kind a b c d)
  (case kind
    (:key (when (= d +hal-key-pressed+)
            (cond ((or (= b #xff0d) (and (= b #xff1b) (logtest c #x40))) (quit-session :force))
                  ((= b #xff1b) (dismiss-quit-confirmation s)))))
    (:pointer-button
     (when (and (= c 272) (= d 1))
       (let* ((rect (engine-overlay-rect (session-engine s)))
              (x (- a (aref rect 0))) (y (- b (aref rect 1)))
              (half (floor (aref rect 2) 2)))
         (when (and (<= 48 y) (< y 80))
           (cond ((and (<= 8 x) (< x (- half 8))) (quit-session :force))
                 ((and (<= (+ half 8) x) (< x (- (* 2 half) 8)))
                  (pushnew c (cancelled-buttons s))
                  (dismiss-quit-confirmation s)))))))))

(define-command reload-generix ((ignored presentation-object))
    (:keybinding "Super-Shift-r")
  "Hot-reload the :GENERIX Lisp system live, re-apply user config overrides, and redraw all surfaces."
  (declare (ignore ignored))
  (let ((*suppress-config-autosave* t))
    (handler-case
        (progn
          (asdf:load-system :generix)
          (generix.workbench-eval:expire-evaluations)
          (load-user-config)
          (when *active-session*
            (let ((eng (session-engine *active-session*)))
              (set-active-theme (setting-value :active-theme))
              (cancel-ui-capture *active-session*)
              (%disarm-key-repeat *active-session*)
              (invalidate-ui-layouts *active-session*)
              (when eng (engine-reconfigure-surfaces eng))
              (%mark-all-native-dirty *active-session*)
              (push-notification :app-name "generix"
                                 :summary "Generix Hot-Reloaded"
                                 :body "Lisp system reloaded & user config re-applied live."
                                 :timeout-ms 3500)))
          t)
      (error (c)
        (let ((msg (format nil "Hot-reload failed (desktop kept alive): ~A" c)))
          (format *error-output* "~&[generix] ~A~%" msg)
          (push-notification :app-name "generix-fault"
                             :summary "Hot-Reload Error"
                             :body msg
                             :urgency :critical
                             :timeout-ms 7000)
          (when *active-session*
            (%mark-all-native-dirty *active-session*))
          nil)))))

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
;;; Input Routing (Unified Workspace Mode & Legacy HUD Mode)
;;; ---------------------------------------------------------------------------

(defun %hit-test-boxes (boxes sx sy)
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b boxes)
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from %hit-test-boxes b)))
    nil))

(defun %spawn-terminal (session &optional cmd-str)
  (let ((argv (terminal-command-argv cmd-str)))
    (when argv
      (ignore-errors
        (sb-ext:run-program
         "/usr/bin/env"
         (append (list "-u" "DISPLAY"
                       (format nil "WAYLAND_DISPLAY=~A" (session-display-name session))
                       "XDG_SESSION_TYPE=wayland"
                       "QT_QPA_PLATFORM=wayland"
                       "WINIT_UNIX_BACKEND=wayland")
                 argv)
         :wait nil :output nil :error nil)))))

;; On live upgrade remove the two retired defaults while preserving user rebinds.
(let ((km (find-keymap :global-wm)))
  (when km
    (dolist (key '(#x65 #x45))
      (when (and (eq (car (gethash (cons #x41 key) (keymap-default-bindings km))) 'quit-session)
                 (eq (lookup-key km #x41 key) 'quit-session))
        (unbind-key km #x41 key)))))

(defparameter *global-keymap*
  (define-keymap :global-wm
    "Live introspectable global WM keymap (Super = #x40, Shift = #x01). Rebind live via BIND-KEY."
    (#x40 #xFF1B quit-session nil)
    (#x41 #xFF1B quit-session nil)
    (#x40 #xFF09 switch-layout-mode :cycle)
    (#x40 #x62 switch-layout-mode :bsp)
    (#x40 #x73 toggle-shade-window nil)
    (#x40 #x3F   toggle-inspection-mode nil)
    (#x41 #x3F   toggle-inspection-mode nil)
    (#x40 #x2F   toggle-inspection-mode nil)
    (#x41 #x2F   toggle-inspection-mode nil)
    (#x41 #xFF0D promote-master nil)
    (#x41 #x20   toggle-floating nil)
    (#x40 #x20   open-launcher nil)
    (#x40 #x72   open-launcher nil)
    (#x41 #x72   reload-generix nil)
    (#x41 #x52   reload-generix nil)
    (#x40 #x6C   open-listener nil)
    (#x40 #x69   open-inspector nil)
    (#x40 #xFF0D spawn-terminal nil)
    (#x40 #x6A   focus-next-window nil)
    (#x40 #x6B   focus-prev-window nil)
    (#x40 #x6D   switch-layout-mode :toggle-monocle)
    (#x40 #x77   switch-layout-mode :toggle-tabbed)
    (#x41 #x66   switch-layout-mode :toggle-floating-layout)
    (#x41 #x46   switch-layout-mode :toggle-floating-layout)
    ;; Floating-tiling snap regions (halves, quarters, maximize, center)
    (#x40 #xFF51 snap-window :left)
    (#x40 #xFF53 snap-window :right)
    (#x40 #xFF52 snap-window :maximize)
    (#x40 #xFF54 snap-window :center)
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
    (#x40 #x71   close-window nil)
    (#x00 #x1008FF13 volume-up nil)
    (#x00 #x1008FF11 volume-down nil)
    (#x00 #x1008FF12 volume-mute nil)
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
    (#x40 #x65   open-workbench nil)
    (#x40 #x61   open-side2-mission-control nil)
    (#x40 #x74   open-shell nil)
    (#x40 #x70   open-palette nil)
    (#x40 #x2C   open-settings nil)
    (#x08 #x78   open-palette nil)))

(defun %handle-global-chord (session keysym mods)
  "Dispatch a key chord through *GLOBAL-KEYMAP*. Returns T if consumed."
  (let* ((*active-session* session)
         (clean-mods (logand mods #x4D)))
    (multiple-value-bind (cmd arg found-p)
        (lookup-key *global-keymap* clean-mods keysym)
      (when (and (not found-p) (<= #x41 keysym #x5A))
        (multiple-value-setq (cmd arg found-p)
          (lookup-key *global-keymap* clean-mods (+ keysym 32))))
      (when found-p
        (invoke-command cmd arg)
        (let ((fp (session-front-panel session)))
          (when fp
            (front-panel-set-mouse-doc
             fp
             (format nil "[WM] ~A -> ~A"
                     (format-key-chord clean-mods keysym)
                     (string-downcase (symbol-name cmd)))
             "Focus / Interact" "Splice into Listener" "Inspect / Actions" nil)))
        t))))

(defun %resize-top-bar (session new-w)
  (let* ((backend (session-backend session))
         (eng (session-engine session))
         (output (engine-panel-output eng))
         (w (max 1 (if output (output-entry-width output) new-w)))
         (bar-h 24)
         (show-top-p (eq (setting-value :chrome-mode) :front-panel+top-strip)))
    (when (/= (session-top-bar-tex session) +hal-handle-null+)
      (backend-destroy-texture backend (session-top-bar-tex session)))
    (when (session-top-bar-canvas session)
      (destroy-rgba-canvas (session-top-bar-canvas session)))
    (let ((bar-canvas (make-rgba-canvas w bar-h))
          (bar-tex (backend-create-texture backend w bar-h)))
      (setf (session-top-bar-canvas session) bar-canvas
            (session-top-bar-tex session) bar-tex
            (engine-top-bar-texture eng) (if show-top-p bar-tex +hal-handle-null+)
            (session-top-bar-dirty-p session) t)
      (let ((r (engine-top-bar-rect eng)))
        (setf (aref r 0) (if output (float (output-entry-x output) 1f0) 0f0)
              (aref r 1) (if output (float (output-entry-y output) 1f0) 0f0)
              (aref r 2) (float w 1.0f0)
              (aref r 3) (float bar-h 1.0f0))))))

(defun %sync-chrome-mode (session)
  "Apply :CHROME-MODE (:front-panel pure CDE vs :front-panel+top-strip) live."
  (let* ((eng (session-engine session))
         (show-top-p (eq (setting-value :chrome-mode) :front-panel+top-strip)))
    (setf (engine-top-bar-texture eng)
          (if (and show-top-p (/= (session-top-bar-tex session) +hal-handle-null+))
              (session-top-bar-tex session)
              +hal-handle-null+))
    (unless show-top-p
      (setf *top-bar-hit-boxes* nil))
    (engine-reconfigure-surfaces eng)
    (%mark-all-native-dirty session)))

(defun %sync-backdrop (session &key force)
  "Render & cache the procedural BGRA backdrop tile once per resize or theme change (0 B GC steady state)."
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (out-w (max 64 (engine-output-width eng)))
         (out-h (max 64 (engine-output-height eng)))
         (th (active-theme))
         (tgen (theme-generation))
         (cur-c (%session-backdrop-canvas session)))
    (setf (engine-clear-rgba eng) (theme-backdrop-base th))
    (when (or force
              (null cur-c)
              (/= (canvas-width cur-c) out-w)
              (/= (canvas-height cur-c) out-h)
              (/= (%session-backdrop-gen session) tgen))
      (when (or (null cur-c) (/= (canvas-width cur-c) out-w) (/= (canvas-height cur-c) out-h))
        (when (/= (%session-backdrop-tex session) +hal-handle-null+)
          (backend-destroy-texture backend (%session-backdrop-tex session)))
        (when cur-c (destroy-rgba-canvas cur-c))
        (setf cur-c (make-rgba-canvas out-w out-h)
              (%session-backdrop-canvas session) cur-c
              (%session-backdrop-tex session) (backend-create-texture backend out-w out-h)))
      (render-backdrop-canvas th cur-c)
      (backend-upload-texture backend (%session-backdrop-tex session)
                              0 0 out-w out-h (canvas-sap cur-c) (* out-w 4))
      (setf (engine-backdrop-texture eng) (%session-backdrop-tex session)
            (%session-backdrop-gen session) tgen)
      (engine-mark-dirty eng)
      t)))

(defun %sync-notifications (session &key force)
  "Sync clickable Motif notification toast overlay in top-right corner (0 ops/GC when empty)."
  (poll-dbus-notifications)
  (expire-notifications)
  (let* ((eng (session-engine session))
         (backend (session-backend session)))
    (cond
      ((not (notifications-present-p))
       (when (/= (engine-toast-texture eng) +hal-handle-null+)
         (setf (engine-toast-texture eng) +hal-handle-null+)
         (mark-notifications-clean)
         (engine-mark-dirty eng)
         t))
      ((or force (notifications-dirty-p) (= (engine-toast-texture eng) +hal-handle-null+))
       (let* ((notes (list-notifications))
              (out-w (max 400 (engine-output-width eng)))
              (tw 320)
              (th (min 300 (+ (* (length notes) 74) 4)))
              (tx (max 8 (- out-w tw 14)))
              (ty (if (/= (engine-top-bar-texture eng) +hal-handle-null+) 32 14))
              (cur-c (%session-toast-canvas session)))
         (when (or (null cur-c) (/= (canvas-width cur-c) tw) (/= (canvas-height cur-c) th))
           (when (/= (%session-toast-tex session) +hal-handle-null+)
             (backend-destroy-texture backend (%session-toast-tex session)))
           (when cur-c (destroy-rgba-canvas cur-c))
           (setf cur-c (make-rgba-canvas tw th)
                 (%session-toast-canvas session) cur-c
                 (%session-toast-tex session) (backend-create-texture backend tw th)))
         (render-notification-toasts cur-c tx ty)
         (backend-upload-texture backend (%session-toast-tex session)
                                 0 0 tw th (canvas-sap cur-c) (* tw 4))
         (setf (engine-toast-texture eng) (%session-toast-tex session))
         (let ((r (engine-toast-rect eng)))
           (setf (aref r 0) (float tx 1.0f0)
                 (aref r 1) (float ty 1.0f0)
                 (aref r 2) (float tw 1.0f0)
                 (aref r 3) (float th 1.0f0)))
         (mark-notifications-clean)
         (engine-mark-dirty eng)
         t)))))

(defun %sync-lock-screen (session &key force)
  "Render & upload the Motif session lock screen when locked."
  (let* ((eng (session-engine session))
         (backend (session-backend session)))
    (when (and (engine-locked-p eng)
               (or force (%session-lock-dirty-p session)
                   (= (engine-lock-texture eng) +hal-handle-null+)))
      (let* ((w (max 320 (engine-output-width eng)))
             (h (max 240 (engine-output-height eng)))
             (cur-c (%session-lock-canvas session)))
        (when (or (null cur-c) (/= (canvas-width cur-c) w) (/= (canvas-height cur-c) h))
          (when (/= (%session-lock-tex session) +hal-handle-null+)
            (backend-destroy-texture backend (%session-lock-tex session)))
          (when cur-c (destroy-rgba-canvas cur-c))
          (setf cur-c (make-rgba-canvas w h)
                (%session-lock-canvas session) cur-c
                (%session-lock-tex session) (backend-create-texture backend w h)))
        (render-lock-screen cur-c (length (%session-lock-input session)) (%session-lock-status session))
        (backend-upload-texture backend (%session-lock-tex session)
                                0 0 w h (canvas-sap cur-c) (* w 4))
        (setf (engine-lock-texture eng) (%session-lock-tex session)
              (%session-lock-dirty-p session) nil)
        (engine-mark-dirty eng)
        t))))

(define-command toggle-front-panel-reveal ((object presentation-object)) ()
  "Toggle the bottom panel's manual reveal or hide override."
  (declare (ignore object))
  (let ((fp (and *active-session* (session-front-panel *active-session*))))
    (when fp
      (front-panel-close-drawers fp)
      (setf (generix.front-panel::dock-latched-p fp) (not (generix.front-panel::dock-latched-p fp))))))

(defun session-handle-gesture-swipe (session phase fingers dx dy cancelled)
  "Accept relative deltas on :BEGIN/:UPDATE/:END. END may omit the finger count (0 or NIL).
CANCELLED accepts a Lisp boolean or a zero/nonzero HAL flag."
  (cond ((or (if (integerp cancelled) (not (zerop cancelled)) cancelled)
             (if (eq phase :begin) (not (eql fingers 3))
                 (not (member fingers '(nil 0 3)))) (engine-locked-p (session-engine session))
             (eq phase :cancel))
         (setf (swipe-active-p session) nil))
        ((eq phase :begin)
         (setf (swipe-active-p session) t (swipe-x session) (float dx 1f0) (swipe-y session) (float dy 1f0)))
        ((and (swipe-active-p session) (member phase '(:update :end)))
         (let ((x (incf (swipe-x session) (float dx 1f0)))
               (y (incf (swipe-y session) (float dy 1f0))))
           (when (eq phase :end)
             (setf (swipe-active-p session) nil)
             (let* ((*active-session* session) (eng (session-engine session))
                    (threshold (setting-value :swipe-threshold)))
               (cond ((and (> (abs x) (abs y)) (> (abs x) threshold))
                      (let* ((activities (engine-activities eng))
                             (index (position (engine-active-activity eng) activities)))
                        (switch-activity (nth (mod (+ index (if (minusp x) 1 -1)) (length activities)) activities))))
                     ((and (> (abs y) (abs x)) (> (abs y) threshold))
                      (if (minusp y) (generix.workbench:toggle-super-workbench nil)
                          (toggle-front-panel-reveal nil))))))))))

(defun panel-reveal-height (session fp left bottom width height)
  (let* ((eng (session-engine session)) (auto (setting-value :front-panel-auto-hide))
         (latched (generix.front-panel::dock-latched-p fp))
         (overlay (or auto latched))
         (x (engine-pointer-x eng)) (y (engine-pointer-y eng))
         (inside (and (<= left x) (< x (+ left width)) (< y bottom)))
         (edge (and inside (>= y (- bottom 4))))
         (drawer (front-panel-open-drawer fp))
         (in-bay (and inside (>= y (- bottom height (if drawer 142 0)))))
         (hover (and in-bay (or edge (generix.front-panel::edge-revealed-p fp)
                                (and drawer (generix.front-panel::panel-interactive-p fp)))))
         (show (or (not overlay) (and auto latched) hover (generix.front-panel::super-held-p fp)
                   (generix.front-panel::rename-target fp) (generix.front-panel::captured-mount fp)))
         (old (generix.front-panel::dock-height fp))
         (visible (cond ((not overlay) height) (show (min height (+ old 16))) (t (max 0 (- old 16))))))
    (setf (generix.front-panel::edge-revealed-p fp) hover)
    (unless (eq overlay (getf (engine-ext eng) :front-panel-auto-hide))
      (setf (getf (engine-ext eng) :front-panel-auto-hide) overlay))
    (unless (= old visible)
      (setf (generix.front-panel::dock-height fp) visible
            (generix.front-panel::panel-interactive-p fp) (= visible height))
      (unless show
        (front-panel-close-drawers fp)
        (generix.front-panel::reconcile-bar-input fp))
      (engine-mark-dirty eng))
    visible))

(defun %sync-front-panel (session &key force)
  "Sync the full-width bottom CDE Front Panel, live hardware instruments, Genera Mouse-Doc strip,
and any open pop-up subpanel drawer."
  (let* ((fp (session-front-panel session))
         (eng (session-engine session))
         (backend (session-backend session)))
    (when fp
      (let* ((output (engine-panel-output eng))
             (fp-w (max 1 (if output (output-entry-width output) (engine-output-width eng))))
             (out-h (max 1 (if output (output-entry-height output) (engine-output-height eng))))
             (fp-h 94)
             (fp-x (if output (output-entry-x output) 0))
             (fp-y (+ (if output (output-entry-y output) 0) (max 0 (- out-h fp-h))))
             (previous-auto (getf (engine-ext eng) :front-panel-auto-hide))
             (visible (panel-reveal-height session fp fp-x (+ fp-y fp-h) fp-w fp-h))
             (rect (engine-front-panel-rect eng))
             (moved (or (/= (aref rect 0) fp-x) (/= (+ (aref rect 1) (aref rect 3)) (+ fp-y fp-h))))
             (cur-c (%session-front-panel-canvas session))
             (size-changed (or (null cur-c) (/= (canvas-width cur-c) fp-w) (/= (canvas-height cur-c) fp-h))))
        (when size-changed
          (when (/= (%session-front-panel-tex session) +hal-handle-null+)
            (backend-destroy-texture backend (%session-front-panel-tex session)))
          (when cur-c (destroy-rgba-canvas cur-c))
          (setf cur-c (make-rgba-canvas fp-w fp-h)
                (%session-front-panel-canvas session) cur-c
                (%session-front-panel-tex session) (backend-create-texture backend fp-w fp-h)
                (engine-front-panel-texture eng) (%session-front-panel-tex session)
                (front-panel-dirty-p fp) t))
        (setf (engine-front-panel-texture eng)
              (if (zerop visible) +hal-handle-null+ (%session-front-panel-tex session)))
        (when (or size-changed moved (/= visible (aref rect 3)))
          (let ((r rect))
            (setf (aref r 0) (float fp-x 1.0f0)
                  (aref r 1) (float (+ fp-y (- fp-h visible)) 1.0f0)
                  (aref r 2) (float fp-w 1.0f0)
                  (aref r 3) (float visible 1.0f0))))
        (unless (eq previous-auto (getf (engine-ext eng) :front-panel-auto-hide))
          (engine-reconfigure-surfaces eng))
        (when (and (plusp visible) (or force size-changed moved (generix.front-panel::panel-needs-paint-p fp)))
          (front-panel-sample-telemetry fp eng)
          (render-motif-front-panel cur-c eng fp fp-x fp-y)
          (backend-upload-texture backend (%session-front-panel-tex session)
                                  0 0 fp-w fp-h (canvas-sap cur-c) (* fp-w 4))
          (engine-mark-dirty eng))
        ;; Pop-up subpanel drawer above Front Panel
        (let ((drawer (front-panel-open-drawer fp)))
          (if drawer
              (let* ((sw 196)
                     (sh 140)
                     (sx (max (+ fp-x 8) (min (- (+ fp-x fp-w) sw 8) (front-panel-drawer-anchor-x fp))))
                     (sy (max (+ (if output (output-entry-y output) 0) 8) (- fp-y sh 2)))
                     (sc (%session-subpanel-canvas session)))
                (when (null sc)
                  (setf sc (make-rgba-canvas sw sh)
                        (%session-subpanel-canvas session) sc
                        (%session-subpanel-tex session) (backend-create-texture backend sw sh)))
                (when (or force size-changed moved (generix.front-panel::panel-needs-paint-p fp)
                          (= (engine-subpanel-texture eng) +hal-handle-null+))
                  (render-front-panel-subpanel sc fp sx sy :editor-win (session-editor-win session))
                  (backend-upload-texture backend (%session-subpanel-tex session)
                                          0 0 sw sh (canvas-sap sc) (* sw 4))
                  (setf (engine-subpanel-texture eng) (%session-subpanel-tex session))
                  (let ((r (engine-subpanel-rect eng)))
                    (setf (aref r 0) (float sx 1.0f0)
                          (aref r 1) (float sy 1.0f0)
                          (aref r 2) (float sw 1.0f0)
                          (aref r 3) (float sh 1.0f0)))
                  (engine-mark-dirty eng)))
              (when (/= (engine-subpanel-texture eng) +hal-handle-null+)
                (setf (engine-subpanel-texture eng) +hal-handle-null+
                      (front-panel-subpanel-hit-boxes fp) nil)
                (engine-mark-dirty eng))))))))

(defstruct tab-strip output-id canvas texture)

(defun free-tab-strip (session strip)
  (destroy-rgba-canvas (tab-strip-canvas strip))
  (backend-destroy-texture (session-backend session) (tab-strip-texture strip)))

(defun %sync-tab-bar (session &key force)
  "Cache a Motif tab strip per output; hit boxes are in global logical coordinates."
  (let* ((eng (session-engine session)) (backend (session-backend session))
         (generation (generix.tier1::engine-geometry-generation eng)))
    (unless (or force (%session-tab-bar-dirty-p session) (/= (session-tab-generation session) generation))
      (return-from %sync-tab-bar nil))
    (let ((cache (session-tab-strips session)) (next nil) (quads nil) (boxes nil))
      (when (eq (engine-layout-mode eng) :tabbed)
        (dolist (output (engine-list-outputs eng))
          (let* ((id (output-entry-id output)) (generix.tier1::*listing-output* id)
                 (tiled (remove-if #'surface-entry-floating-p (engine-list-active-surfaces eng))))
            (when tiled
              (multiple-value-bind (x y width height) (generix.tier1::output-work-area eng output)
                (declare (ignore height))
                (let* ((tx (surface-entry-x (first tiled))) (gap (- tx x)) (ty (+ y gap))
                       (w (max 1 (- width gap gap))) (h +tab-bar-height+)
                       (old (find id cache :key #'tab-strip-output-id))
                       (strip (if (and old (= w (canvas-width (tab-strip-canvas old)))) old
                                  (make-tab-strip :output-id id :canvas (make-rgba-canvas w h)
                                                  :texture (backend-create-texture backend w h))))
                       (canvas (tab-strip-canvas strip)) (texture (tab-strip-texture strip))
                       (view (generix.tier1::copy-tier1-engine eng)))
                  (setf (engine-focused-surface-id view)
                        (or (generix.tier1::selected-tile-id eng output (focused-entry eng)) 0))
                  (let ((*tab-bar-hit-boxes* nil))
                    (render-motif-tab-bar canvas view tx ty)
                    (setf boxes (nconc *tab-bar-hit-boxes* boxes)))
                  (backend-upload-texture backend texture 0 0 w h (canvas-sap canvas) (* w 4))
                  (push strip next)
                  (push (list texture (float tx 1f0) (float ty 1f0) (float w 1f0) (float h 1f0)) quads)))))))
      (dolist (strip cache) (unless (member strip next) (free-tab-strip session strip)))
      (setf (session-tab-strips session) next *tab-bar-hit-boxes* boxes
            (session-tab-generation session) generation (%session-tab-bar-dirty-p session) nil
            (getf (engine-ext eng) :tab-quads) quads)
      (when (or cache next) (engine-mark-dirty eng) t))))

(defun %sync-foreign-ssd-frames (session &key force)
  "Render unified 5px Motif SSD frames for active foreign Wayland surfaces (0 B GC steady state)."
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (th (active-theme))
         (foc-id (engine-focused-surface-id eng))
         (hl-id (engine-highlighted-surface-id eng))
         (changed nil))
    (loop for i below (engine-surface-count eng) for entry = (engine-surface-at eng i) do
      (when (and (surface-entry-active-p entry) (eq (engine-active-activity eng) (surface-entry-activity entry))
                 (or (surface-shaded-p entry)
                     (and (eq (surface-entry-kind entry) :foreign) (not (surface-client-decorated-p entry)))))
        (let* ((w (max 64 (surface-entry-width entry)))
               (h (if (surface-shaded-p entry) (surface-visible-height entry) (max 48 (surface-entry-height entry))))
               (need-resize (or (null (surface-entry-chrome-canvas entry))
                                (= (surface-entry-chrome-texture-id entry) +hal-handle-null+)
                                (/= (surface-entry-chrome-w entry) w)
                                (/= (surface-entry-chrome-h entry) h))))
          (when (or force need-resize (surface-entry-chrome-dirty-p entry))
            (when need-resize
              (when (/= (surface-entry-chrome-texture-id entry) +hal-handle-null+)
                (backend-destroy-texture backend (surface-entry-chrome-texture-id entry)))
              (when (surface-entry-chrome-canvas entry)
                (destroy-rgba-canvas (surface-entry-chrome-canvas entry)))
              (setf (getf (surface-entry-ext entry) :free-canvas) 'destroy-rgba-canvas
                    (surface-entry-chrome-canvas entry) (make-rgba-canvas w h)
                    (surface-entry-chrome-texture-id entry) (backend-create-texture backend w h)
                    (surface-entry-chrome-w entry) w
                    (surface-entry-chrome-h entry) h))
            (let ((c (surface-entry-chrome-canvas entry))
                  (sid (surface-entry-id entry)))
              (multiple-value-bind (cx cy cw ch menu title zoom close)
                  (draw-window-frame th c w (max 48 (surface-entry-height entry))
                                 (let ((ttl (surface-entry-title entry)))
                                   (if (> (length ttl) 0) ttl (surface-entry-app-id entry)))
                                 :focused-p (= sid foc-id)
                                 :hovered-p (= sid hl-id)
                                 :floating-p (surface-entry-floating-p entry))
                (declare (ignore cx cy cw ch title))
                (setf (getf (surface-entry-ext entry) :gadgets) (list menu zoom close)))
              (backend-upload-texture backend (surface-entry-chrome-texture-id entry)
                                      0 0 w h (canvas-sap c) (* w 4))
              (setf (surface-entry-chrome-dirty-p entry) nil
                    changed t))))))
    (when changed (engine-mark-dirty eng))
    changed))

(defun %set-cursor-shape-cached (session shape)
  (when (/= shape (%session-last-cursor-shape session))
    (setf (%session-last-cursor-shape session) shape)
    (backend-set-cursor-shape (session-backend session) 0 shape)))

(defun %modifier-keysym-p (ks)
  (or (= ks #xFFE1) (= ks #xFFE2) (= ks #xFFE3) (= ks #xFFE4)
      (= ks #xFFE9) (= ks #xFFEA) (= ks #xFFEB) (= ks #xFFEC)
      (= ks #xFFE5) (= ks #xFE03)))

(defun %disarm-key-repeat (session)
  (setf (%session-repeat-active-p session) nil (repeat-window session) nil (repeat-target session) nil))

(defun %dispatch-native-key-press (session win kc ks mods)
  ;; A handler can replace its subtree, enter another mode or move focus.
  ;; Only the original target and an originally repeatable key may arm repeat.
  (let* ((app (native-window-app win)) (target (app-repeat-target app))
         (repeatable (and target (not (%modifier-keysym-p ks)) (app-repeatable-key-p app ks mods))))
    (when (window-handle-key win (session-engine session) kc ks mods +hal-key-pressed+)
      (when (and repeatable (native-window-live-p win) (eq target (app-repeat-target app))
                 (eq (window-entry win) (focused-entry (session-engine session))))
        (setf (%session-repeat-active-p session) t (repeat-window session) win (repeat-target session) target
              (%session-repeat-kc session) kc (%session-repeat-ks session) ks (%session-repeat-mods session) mods
              (%session-repeat-next-ts session)
              (+ (get-internal-real-time) (truncate (* 450 internal-time-units-per-second) 1000))))
      t)))

(defun %tick-key-repeat (session)
  (when (%session-repeat-active-p session)
    (validate-input-owners session)
    (let ((now (get-internal-real-time)))
      (when (and (%session-repeat-active-p session) (>= now (%session-repeat-next-ts session)))
        (setf (%session-repeat-next-ts session)
              (+ now (max 1 (truncate (* 33 internal-time-units-per-second) 1000))))
        (let ((*active-session* session) (generix.ui::*input-host* session))
          (window-handle-key (repeat-window session) (session-engine session)
                             (%session-repeat-kc session) (%session-repeat-ks session)
                             (%session-repeat-mods session) +hal-key-pressed+))))))

(defun %update-mouse-doc-for-point (session sx sy)
  "Update the Front Panel's live Genera Mouse-Documentation Strip and pointer cursor shape."
  (let ((fp (session-front-panel session))
        (eng (session-engine session))
        (hud (session-hud session)))
    (when fp
      (let* ((covered (fullscreen-at-point eng sx sy))
             (sp-box (unless covered (front-panel-subpanel-hit-test fp sx sy)))
             (fp-box (unless (or covered sp-box) (front-panel-hit-test fp sx sy)))
             (tb-box (unless (or covered sp-box fp-box) (%hit-test-boxes *top-bar-hit-boxes* sx sy)))
             (tab-box (unless (or covered sp-box fp-box tb-box) (%hit-test-boxes *tab-bar-hit-boxes* sx sy))))
        (cond
          ((and hud (hud-probe-mode-p hud))
           (%set-cursor-shape-cached session +hal-cursor-probe+))
          ((or sp-box fp-box tb-box tab-box)
           (%set-cursor-shape-cached session +hal-cursor-pointer+)))
        (cond
          (tab-box
           (let ((obj (presentation-box-object tab-box)))
             (cond
               ((and (consp obj) (eq (car obj) :tab-close))
                (front-panel-set-mouse-doc fp (format nil "#<CLOSE-TAB ~S>" (surface-entry-title (cdr obj)))
                                           "Close Window" "Pop Out (Float)" "Super+Right: inspect" (cdr obj)))
               ((typep obj 'surface-entry)
                (front-panel-set-mouse-doc fp (format nil "#<TAB ~S>" (surface-entry-title obj))
                                           "Switch to Tab" "Pop Out (Float)" "Super+Right: inspect" obj))
               (t
                (front-panel-set-mouse-doc fp (presentation-box-label tab-box)
                                           "Cycle Layout Mode" "Toggle Tabbed" "Super+Right: inspect" obj)))))
          (sp-box
           (front-panel-set-mouse-doc fp (format nil "#<SUBPANEL ~A>" (presentation-box-label sp-box))
                                      "Execute Drawer Item" "Close Drawer" "Super+Right: inspect" sp-box))
          (fp-box
           (let ((obj (presentation-box-object fp-box)))
             (cond
               ((and (consp obj) (eq (first obj) :drawer))
                (front-panel-set-mouse-doc fp (format nil "#<SUBPANEL ~S>" (second obj))
                                           "Toggle Pop-Up Drawer" "—" "Super+Right: inspect" obj))
               ((eq (presentation-box-ptype fp-box) 'desktop-activity)
                (front-panel-set-mouse-doc fp (format nil "#<ACTIVITY ~S>" obj)
                                           (format nil "Switch to ~S" obj) "Splice Activity" "Rename / Super+Right: inspect" (engine-find-activity eng obj)))
               (t
                (multiple-value-bind (ol l m r) (describe-pointer-actions obj)
                  (front-panel-set-mouse-doc fp ol l m r obj))))))
          (tb-box
           (front-panel-set-mouse-doc fp (presentation-box-label tb-box)
                                      "Activate Top Strip Control" "—" "Super+Right: inspect" tb-box))
          (t
           (let ((surf (engine-surface-at-point eng sx sy)))
             (if (null surf)
                 (progn
                   (unless (and hud (hud-probe-mode-p hud))
                     (%set-cursor-shape-cached session +hal-cursor-default+))
                   (front-panel-set-mouse-doc fp (format nil "#<BACKDROP ~S>" (theme-backdrop-pattern (active-theme)))
                                              "Desktop Backdrop" "—" "Super+Right: inspect theme" nil))
                 (let* ((nw (and (eq (surface-entry-kind surf) :native)
                                 (typep (surface-entry-peer surf) 'native-lisp-window)
                                 (surface-entry-peer surf)))
                        (box (when nw (native-window-hit-test nw sx sy)))
                        (lx (- (truncate sx) (surface-entry-x surf)))
                        (ly (- (truncate sy) (surface-entry-y surf))))
                   (when (and nw (typep (native-window-app nw) 'generix.ui:ui-window-app)
                              (not (hud-probe-mode-p hud)))
                     (let ((node (generix.ui::window-node-at nw sx sy)))
                       (when node
                         (multiple-value-bind (label left mid right) (generix.ui:ui-mouse-doc node)
                           (front-panel-set-mouse-doc fp label left mid right (generix.ui:ui-object node)))
                         (%set-cursor-shape-cached session
                           (if (typep node 'generix.ui:ui-text-input) +hal-cursor-text+ +hal-cursor-pointer+))
                         (return-from %update-mouse-doc-for-point node))))
                   (unless (and hud (hud-probe-mode-p hud))
                     (%set-cursor-shape-cached
                      session
                      (cond
                        ((and box (eq (presentation-box-object box) :code-viewport)) +hal-cursor-text+)
                        (box +hal-cursor-pointer+)
                        ((and nw (< ly 31)) +hal-cursor-pointer+)
                        ((and (eq (surface-entry-kind surf) :foreign) (not (surface-client-decorated-p surf)) (< ly 31)) +hal-cursor-pointer+)
                        (t +hal-cursor-default+))))
                   (cond
                     ((and box (eq (presentation-box-object box) :code-viewport))
                      (front-panel-set-mouse-doc fp (format nil "#<EDITOR ~S>" (surface-entry-title surf))
                                                 "Click to Position Cursor" "Paste Clipboard" "Visual / Search" box))
                     ((and box (presentation-box-object box))
                      (multiple-value-bind (ol l m r) (describe-pointer-actions (presentation-box-object box))
                        (front-panel-set-mouse-doc fp ol l m r (presentation-box-object box))))
                     ((and (eq (surface-entry-kind surf) :foreign) (not (surface-client-decorated-p surf)) (< ly 31)
                           (>= lx (- (surface-entry-width surf) 30)))
                      (front-panel-set-mouse-doc fp (format nil "#<CLOSE-BTN ~S>" (surface-entry-title surf))
                                                 "Close Window" "Toggle Float" "Super+Right: inspect" surf))
                     ((and (eq (surface-entry-kind surf) :foreign) (not (surface-client-decorated-p surf)) (< ly 31)
                           (>= lx (- (surface-entry-width surf) 54)))
                      (front-panel-set-mouse-doc fp (format nil "#<FLOAT-BTN ~S>" (surface-entry-title surf))
                                                 "Toggle Float / Tile" "Snap Maximize (Super+Up)" "Super+Right: inspect" surf))
                     ((and (eq (surface-entry-kind surf) :foreign) (not (surface-client-decorated-p surf)) (< ly 31) (< lx 30))
                      (front-panel-set-mouse-doc fp (format nil "#<MENU-BTN ~S>" (surface-entry-title surf))
                                                 "Open Window Menu" "—" "Super+Right: inspect" surf))
                     ((and (< ly 30) (not (surface-client-decorated-p surf)))
                      (front-panel-set-mouse-doc fp (format nil "#<TITLEBAR ~S>" (surface-entry-title surf))
                                                 "Focus / Drag to Float & Move" "Toggle Float" "Super+Right: inspect" surf))
                     ((or (< lx 6) (< ly 6)
                          (> lx (- (surface-entry-width surf) 7))
                          (> ly (- (surface-entry-height surf) 7)))
                      (front-panel-set-mouse-doc fp (format nil "#<MOTIF-FRAME ~S>" (surface-entry-title surf))
                                                 "Super+Left Drag Move" "Super+Right Drag Resize" "Toggle Float" surf))
                     (t
                      (multiple-value-bind (ol l m r) (describe-pointer-actions surf)
                        (front-panel-set-mouse-doc fp ol l m r surf)))))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute) (export 'toggle-shade-window))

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
        (setf (getf (surface-entry-ext entry) :shade-height)
              (unless (surface-shaded-p entry)
                (nth-value 1 (frame-content-geometry (active-theme) (surface-entry-width entry)
                                                      (surface-entry-height entry))))
              (surface-entry-chrome-dirty-p entry) t)
        (%sync-focus-to-backend *active-session*)
        (%mark-all-native-dirty *active-session*)
        entry))))

(defun double-title-click-p (session entry x y)
  (let* ((old (title-click session)) (now (get-internal-real-time))
         (double (and old (= (first old) (surface-entry-id entry))
                      (<= (- now (second old)) (* 2/5 internal-time-units-per-second))
                      (<= (abs (- x (third old))) 4) (<= (abs (- y (fourth old))) 4))))
    (setf (title-click session) (unless double (list (surface-entry-id entry) now x y)))
    double))

(defun frame-gadget-at (entry x y)
  (loop for rect in (getf (surface-entry-ext entry) :gadgets)
        for action in '(:menu :zoom :close)
        when (destructuring-bind (left top w h) rect
               (and (<= left x) (< x (+ left w)) (<= top y) (< y (+ top h))))
          return action))

(defun %begin-window-drag (session surf mode px py &optional (button 272))
  "Begin interactive move or resize on SURF (auto-floating it if currently tiled)."
  (let* ((eng (session-engine session))
         (sid (surface-entry-id surf)))
    (cancel-ui-capture session)
    (setf (drag-button session) button)
    (unless (surface-entry-floating-p surf)
      (engine-set-floating eng sid t
                           :x (surface-entry-x surf)
                           :y (surface-entry-y surf)
                           :width (surface-entry-width surf)
                           :height (surface-entry-height surf)))
    (engine-raise-window eng sid)
    (setf (engine-focused-surface-id eng) sid
          (%session-drag-mode session) mode
          (%session-drag-surface-id session) sid
          (%session-drag-start-px session) (float px 1.0f0)
          (%session-drag-start-py session) (float py 1.0f0)
          (%session-drag-orig-x session) (surface-entry-x surf)
          (%session-drag-orig-y session) (surface-entry-y surf)
          (%session-drag-orig-w session) (surface-entry-width surf)
          (%session-drag-orig-h session) (surface-entry-height surf))
    (sync-input-grab session)
    (%set-cursor-shape-cached session +hal-cursor-resize+)
    (%mark-all-native-dirty session)))

(defun %end-window-drag (session)
  (setf (%session-pending-drag-surf session) nil)
  (when (%session-drag-mode session)
    (setf (%session-drag-mode session) nil
          (%session-drag-surface-id session) +hal-handle-null+)
    (sync-input-grab session)
    (%set-cursor-shape-cached session +hal-cursor-default+)
    (%mark-all-native-dirty session)))

(defun %send-window-button (session win x y button state mods)
  (multiple-value-bind (handled owner)
      (window-handle-pointer-button win (session-engine session) x y button state mods)
    (when (and owner (= state 1) (native-window-live-p win)
               (generix.ui::eligible-p owner (generix.ui:ui-app-root (native-window-app win))))
      (%end-window-drag session)
      (setf (capture-window session) win (capture-target session) owner (capture-button session) button)
      (sync-input-grab session))
    handled))

(defun %overlay-at-point (session x y)
  (unless (fullscreen-at-point (session-engine session) x y)
    (let ((fp (session-front-panel session)))
      (or (toast-hit-test x y)
          (and fp (front-panel-subpanel-hit-test fp x y))
          (and fp (front-panel-hit-test fp x y))
          (and fp (generix.front-panel::widget-hit-box fp :top-strip x y))
          (%hit-test-boxes *top-bar-hit-boxes* x y)
          (%hit-test-boxes *tab-bar-hit-boxes* x y)))))

(defun %change-hover-window (session win)
  (let ((old (hover-window session)))
    (unless (eq old win)
      (when (and old (typep (native-window-app old) 'generix.ui:ui-window-app))
        (generix.ui::set-hover (generix.ui:ui-app-root (native-window-app old)) nil))
      (setf (hover-window session) win))))

(defun %handle-workspace-input (session kind a b c d &optional (mods 0))
  (let ((generix.ui::*input-host* session) (completed nil))
    (unwind-protect
         (multiple-value-prog1 (%dispatch-workspace-input session kind a b c d mods)
           (setf completed t))
      (unless completed
        (cancel-ui-capture session)
        (%disarm-key-repeat session)
        (%end-window-drag session)))))

(defun close-window-menu (session)
  (when (menu-target session)
    (let ((eng (session-engine session)))
      (setf (menu-target session) nil (menu-activities-p session) nil
            (engine-overlay-texture eng) +hal-handle-null+ (getf (engine-ext eng) :switcher) nil)
      (engine-mark-dirty eng)
      (sync-input-grab session))))

(defun menu-items (session entry)
  (if (menu-activities-p session)
      (loop for name in (engine-activities (session-engine session))
            collect (cons (string-capitalize (symbol-name name)) name))
      (list (cons (if (surface-shaded-p entry) "Unshade" "Shade") :shade)
            (cons (if (surface-entry-floating-p entry) "Tile" "Float") :float)
            '("Move to Activity  >" . :move) '("Inspect Window" . :inspect) '("Close" . :close))))

(defun draw-window-menu (session entry)
  (let* ((eng (session-engine session)) (items (menu-items session entry))
         (px (surface-entry-x entry)) (py (surface-entry-y entry))
         (output (or (find-if (lambda (o)
                                (and (<= (output-entry-x o) px) (< px (+ (output-entry-x o) (output-entry-width o)))
                                     (<= (output-entry-y o) py) (< py (+ (output-entry-y o) (output-entry-height o)))))
                              (engine-list-outputs eng))
                     (first (engine-list-outputs eng))))
         (left (if output (output-entry-x output) 0)) (top (if output (output-entry-y output) 0))
         (ow (if output (output-entry-width output) (engine-output-width eng)))
         (oh (if output (output-entry-height output) (engine-output-height eng)))
         (rows (min (length items) (max 1 (floor (- oh 8) 26))))
         (w (min ow 196)) (h (+ 8 (* 26 rows)))
         (x (max left (min (+ px 4) (- (+ left ow) w))))
         (y (max top (min (+ py 24) (- (+ top oh) h))))
         (r (theme-chrome-ramp (active-theme))))
    (setf (menu-offset session) (max 0 (min (menu-offset session) (- (length items) rows))))
    (paint-workspace-popup
     session w h x y
     (lambda (canvas)
       (canvas-fill-bevel-rect canvas 0 0 w h (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))
       (loop for (label) in (nthcdr (menu-offset session) items) repeat rows for row from 4 by 26 do
         (canvas-fill-bevel-rect canvas 4 row (- w 8) 26 (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))
         (canvas-draw-text canvas label 12 (+ row 5) (bevel-ramp-fg r) :font :ui))))))

(define-command open-window-menu ((entry desktop-window)) ()
  "Open the window's Motif action menu."
  (when (and *active-session* entry (not (engine-locked-p (session-engine *active-session*))))
    (let ((s *active-session*))
      (%disarm-key-repeat s)
      (setf (menu-target s) (surface-entry-id entry) (menu-activities-p s) nil (menu-offset s) 0)
      (draw-window-menu s entry)
      (sync-input-grab s))))

(defun window-menu-input (s entry kind x y button state)
  (case kind
    (:key (when (and (= y #xff1b) (= state 1)) (close-window-menu s)))
    (:pointer-axis (incf (menu-offset s) (signum (truncate button))) (draw-window-menu s entry))
    (:pointer-button
     (when (= state 1)
       (let* ((rect (engine-overlay-rect (session-engine s)))
              (lx (- x (aref rect 0))) (ly (- y (aref rect 1)))
              (activities (menu-activities-p s))
              (action (when (and (= button 272) (<= 4 lx) (< lx (- (aref rect 2) 4))
                                 (<= 4 ly) (< ly (- (aref rect 3) 4)))
                        (cdr (nth (+ (menu-offset s) (floor (- ly 4) 26)) (menu-items s entry))))))
         (if (and (not activities) (eq action :move))
             (progn (setf (menu-activities-p s) t (menu-offset s) 0) (draw-window-menu s entry))
             (progn (pushnew button (cancelled-buttons s))
                    (close-window-menu s)
                    (cond ((null action) nil)
                          (activities (invoke-command 'move-window-to-activity entry action))
                          ((eq action :inspect) (%presentation-action s entry 'desktop-window "" :inspect))
                          (t (invoke-command (ecase action (:shade 'toggle-shade-window)
                                                          (:float 'toggle-floating) (:close 'close-window))
                                             entry))))))))))

(defun inspect-at-point (session x y)
  (let* ((eng (session-engine session))
         (overlay (%overlay-at-point session x y))
         (entry (unless overlay (engine-surface-at-point eng x y)))
         (win (and entry (not (surface-shaded-p entry)) (surface-entry-peer entry)))
         (node (and (typep win 'native-lisp-window) (typep (native-window-app win) 'generix.ui:ui-window-app)
                    (generix.ui::window-node-at win x y)))
         (box (or overlay (and (typep win 'native-lisp-window) (native-window-hit-test win x y)))))
    (when (hud-probe-mode-p (session-hud session)) (set-inspection-mode session nil))
    (cond (node (generix.ui::host-presentation-action session node :inspect))
          (box (let ((obj (presentation-box-object box)) (type (presentation-box-ptype box)))
                 (%presentation-action session (if (eq type 'desktop-activity) (engine-find-activity eng obj) obj)
                                       type (presentation-box-label box) :inspect)))
          (entry (%presentation-action session entry 'desktop-window "" :inspect))
          (t (%presentation-action session (active-theme) nil "Backdrop" :inspect)))))

(defun %dispatch-workspace-input (session kind a b c d mods)
  (let ((*active-session* session)
        (eng (session-engine session))
        (hud (session-hud session)))
    (let ((fp (session-front-panel session)))
      (when (and fp (eq kind :key))
        (setf (generix.front-panel::super-held-p fp)
              (if (member b '(#xffeb #xffec)) (not (zerop d)) (logtest c #x40))))
      (when (and fp (generix.front-panel::rename-target fp))
        (cond ((engine-locked-p eng) (end-activity-rename session fp))
              ((eq kind :key)
               (activity-rename-key session fp b c d)
               (return-from %dispatch-workspace-input t))
              ((and (eq kind :pointer-button) (= d 1))
               (end-activity-rename session fp)))))

    (when (and (menu-target session) (member kind '(:key :pointer-motion :pointer-button :pointer-axis)))
      (let ((entry (generix.tier1::%find-surface-entry eng (menu-target session))))
        (if (and entry (eq (engine-active-activity eng) (surface-entry-activity entry)))
            (window-menu-input session entry kind a b c d)
            (close-window-menu session)))
      (return-from %dispatch-workspace-input))
    (when (and (inspect-press session) (eq kind :pointer-motion))
      (destructuring-bind (sid x y) (inspect-press session)
        (when (> (max (abs (- a x)) (abs (- b y))) 4)
          (let ((entry (and sid (generix.tier1::%find-surface-entry eng sid))))
            (setf (inspect-press session) nil)
            (when entry (%begin-window-drag session entry :resize x y 273))
            (sync-input-grab session)))))
    (when (and (switcher-ids session) (member kind '(:pointer-button :pointer-axis :pointer-motion)))
      (return-from %dispatch-workspace-input))
    (case kind
      (:output-changed
       (when (quit-confirmation-p session) (draw-quit-confirmation session))
       ;; Initial discovery runs before the session has allocated its chrome.
       (when (session-top-bar-canvas session)
         (%resize-top-bar session a)
         (%sync-backdrop session)
         (%sync-front-panel session :force t)
         (%mark-all-native-dirty session)))
      (:surface-request
       ;; a=sid, b=req-kind, c=flags, d=edges
       (let ((surf (find a (engine-list-all-active-surfaces eng) :key #'surface-entry-id)))
         (when surf
           (cond
             ((= b +hal-req-fullscreen+)
              (engine-set-fullscreen eng a (/= c 0))
              (%mark-all-native-dirty session))
             ((= b +hal-req-maximize+)
              (let ((saved (getf (surface-entry-ext surf) :before-maximize)))
                (cond ((and (plusp c) (null saved))
                       (engine-snap-window eng a :maximize :force-maximize-p t))
                      ((and (zerop c) saved)
                       (remf (surface-entry-ext surf) :before-maximize)
                       (destructuring-bind (floating x y w h) saved
                         (engine-set-floating eng a floating :x x :y y :width w :height h)))
                      (t (engine-reconfigure-surfaces eng)))
                ;; Hidden workspaces skip ordinary layout/configure until activation.
                ;; xdg-shell still needs a response to this request now.
                (unless (eq (surface-entry-activity surf) (engine-active-activity eng))
                  (let ((floating (surface-entry-floating-p surf)))
                    (generix.tier1::configure-entry eng surf
                      (if floating (surface-entry-float-width surf) (surface-entry-width surf))
                      (if floating (surface-entry-float-height surf) (surface-entry-height surf))
                      (cond ((plusp c) 13) (floating 9) (t 1))))))
              (%mark-all-native-dirty session))
             ((= b +hal-req-move+)
              (%begin-window-drag session surf :move (engine-pointer-x eng) (engine-pointer-y eng)))
             ((= b +hal-req-resize+)
              (%begin-window-drag session surf :resize (engine-pointer-x eng) (engine-pointer-y eng)))
             ((= b +hal-req-activate+)
              (unless (eq (surface-entry-activity surf) (engine-active-activity eng))
                (invoke-command 'switch-activity (surface-entry-activity surf)))
              (invoke-command 'focus-window surf))))))
      (:pointer-motion
       (cond
         ((engine-locked-p eng) nil)
         ((capture-window session)
          (let ((generix.ui::*captured-target* (capture-target session)))
            (window-handle-pointer-motion (capture-window session) eng a b)))
         ;; Pending tiled-titlebar drag: trigger auto-float move only after deliberate > 18px drag
         ((and (null (%session-drag-mode session))
               (%session-pending-drag-surf session)
               (> (+ (abs (- a (%session-pending-drag-px session)))
                     (abs (- b (%session-pending-drag-py session))))
                  18.0f0))
          (let ((ps (%session-pending-drag-surf session))
                (px (%session-pending-drag-px session))
                (py (%session-pending-drag-py session)))
            (setf (%session-pending-drag-surf session) nil)
            (%begin-window-drag session ps :move px py)))
         ;; Active interactive floating move/resize drag
         ((%session-drag-mode session)
          (let* ((sid (%session-drag-surface-id session))
                 (dx (- (truncate a) (truncate (%session-drag-start-px session))))
                 (dy (- (truncate b) (truncate (%session-drag-start-py session))))
                 (entry (if (eq (%session-drag-mode session) :move)
                            (engine-move-floating eng sid
                                                  (+ (%session-drag-orig-x session) dx)
                                                  (+ (%session-drag-orig-y session) dy))
                            (engine-resize-floating eng sid
                                                    (+ (%session-drag-orig-w session) dx)
                                                    (+ (%session-drag-orig-h session) dy)))))
            (when (and entry (eq (surface-entry-kind entry) :native)
                       (typep (surface-entry-peer entry) 'native-lisp-window))
              (setf (native-window-dirty-p (surface-entry-peer entry)) t))))
         (t
          (%update-mouse-doc-for-point session a b)
          (let ((surf (unless (%overlay-at-point session a b) (engine-surface-at-point eng a b))))
            (%change-hover-window session (and surf (eq (surface-entry-kind surf) :native) (surface-entry-peer surf)))
            ;; Live :SLOPPY focus-follows-mouse policy (configurable in Settings Studio!)
            (when (and surf
                       (eq (setting-value :focus-policy) :sloppy)
                       (not (hud-probe-mode-p hud))
                       (/= (surface-entry-id surf) (engine-focused-surface-id eng)))
              (setf (engine-focused-surface-id eng) (surface-entry-id surf))
              (%sync-focus-to-backend session)
              (%mark-all-native-dirty session))
            (cond
              ((hud-probe-mode-p hud)
               (let ((hl (if surf (surface-entry-id surf) +hal-handle-null+)))
                 (when (/= hl (engine-highlighted-surface-id eng))
                   (setf (engine-highlighted-surface-id eng) hl)
                   (%mark-all-native-dirty session))))
              ((and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                    (typep (surface-entry-peer surf) 'native-lisp-window))
               (window-handle-pointer-motion (surface-entry-peer surf) eng a b))
              (t
               (when (/= (engine-highlighted-surface-id eng) +hal-handle-null+)
                 (setf (engine-highlighted-surface-id eng) +hal-handle-null+)
                 (engine-mark-dirty eng))))))))
      (:pointer-axis
       (when (or (engine-locked-p eng) (capture-window session) (%overlay-at-point session (engine-pointer-x eng) (engine-pointer-y eng)))
         (return-from %dispatch-workspace-input nil))
       (let ((surf (engine-surface-at-point eng (engine-pointer-x eng) (engine-pointer-y eng))))
         (when (and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                    (typep (surface-entry-peer surf) 'native-lisp-window))
           (when (window-handle-scroll (surface-entry-peer surf) eng a b c)
             (engine-mark-dirty eng)))))
      (:gesture-swipe
       (session-handle-gesture-swipe session a b c d mods))
      (:pointer-button
       (let ((super-p (logtest mods #x40)))
         (when (member c (cancelled-buttons session))
           (setf (cancelled-buttons session) (delete c (cancelled-buttons session)))
           (when (zerop d) (return-from %dispatch-workspace-input nil)))
         (cond
           ((engine-locked-p eng) nil)
           ((capture-window session)
            (when (and (= d 1) (/= c (capture-button session))) (pushnew c (cancelled-buttons session)))
            (when (and (zerop d) (= c (capture-button session)))
              (let ((generix.ui::*captured-target* (capture-target session)))
                (window-handle-pointer-button (capture-window session) eng a b c d mods)
                (cancel-ui-capture session :released t))
              (%dispatch-workspace-input session :pointer-motion a b 0 0 mods)))
           ((and (inspect-press session) (= c 273) (zerop d))
            (destructuring-bind (sid x y) (inspect-press session)
              (declare (ignore sid))
              (setf (inspect-press session) nil)
              (sync-input-grab session)
              (inspect-at-point session x y)))
           ((zerop d)
            (if (or (%session-drag-mode session) (%session-pending-drag-surf session))
                (when (= c (drag-button session)) (%end-window-drag session))
                (unless (%overlay-at-point session a b)
                  (let ((surf (engine-surface-at-point eng a b)))
                    (when (and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native))
                      (%send-window-button session (surface-entry-peer surf) a b c d mods))))))
           ((%session-drag-mode session) nil)
           ((and (= d 1) (member c '(272 273)) (hud-probe-mode-p hud))
            (pushnew c (cancelled-buttons session))
            (inspect-at-point session a b))
           ;; Super + Left-button press -> interactive move (auto-floats if tiled)
           ((and (= d 1) (= c 272) super-p)
            (let ((surf (engine-surface-at-point eng a b)))
              (when surf (%begin-window-drag session surf :move a b))))
           ;; Disambiguate inspection from the existing Super+right drag-to-resize gesture.
           ((and (= d 1) (= c 273) super-p)
            (let ((surf (unless (%overlay-at-point session a b)
                          (engine-surface-at-point eng a b))))
              (setf (inspect-press session) (list (and surf (surface-entry-id surf)) a b))
              (sync-input-grab session)))
           ((and (member c '(273 274)) (= d 1))
            (let* ((overlay (%overlay-at-point session a b))
                   (tab (and overlay (%hit-test-boxes *tab-bar-hit-boxes* a b))))
              (cond ((and (= c 274) tab (eq tab overlay))
                     (let* ((obj (presentation-box-object tab))
                            (surf (if (and (consp obj) (eq (car obj) :tab-close)) (cdr obj) obj)))
                       (when (typep surf 'surface-entry)
                         (invoke-command 'toggle-floating surf))))
                    ((and (= c 273) overlay (eq (presentation-box-ptype overlay) 'desktop-activity))
                     (rename-current-activity (presentation-box-object overlay)))
                    ((and (= c 274) overlay (eq (presentation-box-ptype overlay) 'desktop-activity))
                     (let ((activity (engine-find-activity eng (presentation-box-object overlay))))
                       (when activity
                         (%presentation-action session activity 'desktop-activity (presentation-box-label overlay)
                                               :splice))))
                    ((or overlay (hud-probe-mode-p hud)) nil)
                    (t (let ((surf (engine-surface-at-point eng a b)))
                         (when (and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native))
                           (%send-window-button session (surface-entry-peer surf) a b c d mods)))))))
           ;; Standard Left-click
           ((and (= c 272) (= d 1) (not (engine-locked-p eng)))
            (let ((box (%overlay-at-point session a b))
                  (fp (session-front-panel session)))
              (cond
                (box
                 (when (and fp (or (member box *top-bar-hit-boxes*) (member box *tab-bar-hit-boxes*)))
                   (front-panel-close-drawers fp))
                 (when (functionp (presentation-box-action-fn box))
                   (funcall (presentation-box-action-fn box) nil eng))
                 (%mark-all-native-dirty session))
                (t
                 (when fp (front-panel-close-drawers fp))
                 (let ((surf (engine-surface-at-point eng a b)))
                   (when surf
                     ;; Click-to-raise any floating window
                     (when (surface-entry-floating-p surf)
                       (engine-raise-window eng (surface-entry-id surf)))
                     (cond
                       ((and (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                             (typep (surface-entry-peer surf) 'native-lisp-window))
                        (let* ((nw (surface-entry-peer surf))
                               (box (native-window-hit-test nw a b))
                               (on-titlebar-p (and (null box)
                                                   (/= (engine-fullscreen-surface-id eng) (surface-entry-id surf))
                                                   (< (- (floor b) (surface-entry-y surf))
                                                      (nth-value 1 (frame-content-geometry
                                                                    (active-theme) (surface-entry-width surf)
                                                                    (surface-entry-height surf)))))))
                          (setf (engine-focused-surface-id eng) (surface-entry-id surf))
                          (%sync-focus-to-backend session)
                          (cond
                            ((and on-titlebar-p (double-title-click-p session surf a b))
                             (invoke-command 'toggle-shade-window surf))
                            ((and on-titlebar-p (surface-entry-floating-p surf))
                             (%begin-window-drag session surf :move a b))
                            (on-titlebar-p
                             (setf (drag-button session) c
                                   (%session-pending-drag-surf session) surf
                                   (%session-pending-drag-px session) (float a 1.0f0)
                                   (%session-pending-drag-py session) (float b 1.0f0))
                             (%mark-all-native-dirty session))
                            (t
                             (%send-window-button session nw a b c d mods)
                             (%mark-all-native-dirty session)))))
                       (t
                        ;; Foreign Wayland client with unified 5px Motif SSD frame!
                        (let* ((lx (- (truncate a) (surface-entry-x surf)))
                               (ly (- (truncate b) (surface-entry-y surf)))
                               (title-p (and (/= (engine-fullscreen-surface-id eng) (surface-entry-id surf))
                                             (or (surface-shaded-p surf) (not (surface-client-decorated-p surf)))
                                             (< ly (engine-foreign-inset-top eng))))
                               (gadget (and title-p (frame-gadget-at surf lx ly))))
                          ;; Unfocus native Listener prompt when clicking a Wayland client
                          (%disarm-key-repeat session)
                          (when (session-listener-win session)
                            (setf (listener-app-focused-p
                                   (native-window-app (session-listener-win session)))
                                  nil))
                          (setf (engine-focused-surface-id eng) (surface-entry-id surf))
                          (%sync-focus-to-backend session)
                          (cond
                            ((eq gadget :close)
                             (invoke-command 'close-window surf))
                            ((eq gadget :zoom)
                             (invoke-command (if (surface-shaded-p surf) 'toggle-shade-window 'toggle-floating) surf))
                            ((eq gadget :menu) (open-window-menu surf))
                            ((and title-p (double-title-click-p session surf a b))
                             (invoke-command 'toggle-shade-window surf))
                            ((and title-p (surface-entry-floating-p surf))
                             (%begin-window-drag session surf :move a b))
                            (title-p
                             (setf (drag-button session) c
                                   (%session-pending-drag-surf session) surf
                                   (%session-pending-drag-px session) (float a 1.0f0)
                                   (%session-pending-drag-py session) (float b 1.0f0))
                             (%mark-all-native-dirty session))
                            (t
                             (%mark-all-native-dirty session)))))))))))))))
      (:key
       (cond
         ;; While locked, consume ALL keys directly in the lock screen dialog
         ((engine-locked-p eng)
          (when (= d +hal-key-pressed+)
            (cond
              ((= b #xFF0D) ;; Return -> verify passphrase
               (let ((expected (or (setting-value :lock-passphrase) "")))
                 (if (or (zerop (length expected))
                         (string= (%session-lock-input session) expected))
                     (invoke-command 'unlock-session nil)
                     (setf (%session-lock-input session) ""
                           (%session-lock-status session) "Incorrect passphrase — try again."
                           (%session-lock-dirty-p session) t))))
              ((= b #xFF08) ;; BackSpace
               (let ((in (%session-lock-input session)))
                 (when (> (length in) 0)
                   (setf (%session-lock-input session) (subseq in 0 (1- (length in)))
                         (%session-lock-dirty-p session) t))))
              ((= b #xFF1B) ;; Esc clears typed input
               (setf (%session-lock-input session) ""
                     (%session-lock-status session) ""
                     (%session-lock-dirty-p session) t))
              ((and (>= b #x20) (<= b #x7E) (not (logtest c #x44)))
               (setf (%session-lock-input session)
                     (concatenate 'string (%session-lock-input session) (string (code-char b)))
                     (%session-lock-status session) ""
                     (%session-lock-dirty-p session) t)))))
         ((and (hud-probe-mode-p hud) (= b #xff1b))
          (when (= d +hal-key-pressed+) (set-inspection-mode session nil)))
         ((and (or (= d +hal-key-pressed+) (= d +hal-key-repeat+)) (member b '(#xff09 #xfe20)) (logtest c #x08))
          (cycle-switcher session (logtest c 1)))
         ((switcher-ids session)
          (cond ((and (= d +hal-key-released+) (member b '(#xffe9 #xffea))) (finish-switcher session t))
                ((and (= d +hal-key-pressed+) (= b #xff1b)) (finish-switcher session nil))))
         ((= d +hal-key-released+)
          (when (and (%session-repeat-active-p session)
                     (= a (%session-repeat-kc session)))
            (%disarm-key-repeat session))
          (let* ((entry (focused-entry eng)) (win (and entry (surface-entry-peer entry))))
            (when (typep win 'native-lisp-window) (window-handle-key win eng a b c d))))
         ((= d +hal-key-pressed+)
          (let* ((foc (focused-entry eng))
                 (foc-nw (and foc (not (surface-shaded-p foc)) (eq (surface-entry-kind foc) :native)
                              (typep (surface-entry-peer foc) 'native-lisp-window)
                              (surface-entry-peer foc)))
                 (capturing-p (and foc-nw
                                   (app-capturing-chords-p (native-window-app foc-nw)))))
            (%disarm-key-repeat session)
            (if capturing-p
                ;; Press-to-rebind capture intercepts ALL chords (including Super+...) before *global-keymap*!
                (when (window-handle-key foc-nw eng a b c d)
                  (%mark-all-native-dirty session))
                (or (progn
                      (let ((handled (%handle-global-chord session b c)))
                        (when handled (%disarm-key-repeat session))
                        handled))
                    (when (and foc-nw (%dispatch-native-key-press session foc-nw a b c))
                      (unless (typep (native-window-app foc-nw) 'generix.ui:ui-window-app)
                        (%mark-all-native-dirty session))
                      t))))))))))

(defun %handle-session-input (session kind a b c d &optional (e 0))
  (when (and (quit-confirmation-p session)
             (member kind '(:key :pointer-button :pointer-motion :pointer-axis :gesture-swipe)))
    (let ((*active-session* session))
      (quit-confirmation-input session kind a b c d))
    (return-from %handle-session-input t))
  (if (eq (session-workspace-mode session) :workspace)
      (%handle-workspace-input session kind a b c d e)
      ;; Legacy M1 bottom-HUD mode
      (let ((*active-session* session)
            (eng (session-engine session))
            (hud (session-hud session)))
        (case kind
          (:pointer-motion
           (hud-handle-pointer-motion hud eng a b))
          (:pointer-button
           (when (and (= c 272) (= d 1))
             (hud-handle-click hud eng a b)))
          (:key
           (when (= d +hal-key-pressed+)
             (cond
               ((%handle-global-chord session b c) t)
               ((hud-listener-focused-p hud)
                (cond
                  ((= b #xFF1B)
                   (setf (hud-listener-focused-p hud) nil
                         (hud-dirty-p hud) t)
                   (backend-set-input-grab (engine-backend eng) +hal-grab-none+))
                  ((= b #xFF0D)
                   (session-eval-listener-input session))
                  ((= b #xFF08)
                   (let ((buf (hud-input-buffer hud)))
                     (when (> (length buf) 0)
                       (setf (hud-input-buffer hud) (subseq buf 0 (1- (length buf)))
                             (hud-dirty-p hud) t))))
                  ((and (>= b #x20) (<= b #x7E))
                   (setf (hud-input-buffer hud)
                         (concatenate 'string (hud-input-buffer hud) (string (code-char b)))
                         (hud-dirty-p hud) t)))))))))))

;;; ---------------------------------------------------------------------------
;;; Sync Helpers (HUD Mode & Unified Workspace Mode)
;;; ---------------------------------------------------------------------------

(defun %poll-editor-sandboxes (session)
  "Poll active native Lisp Editor sandbox workers and Lisp Shell PTYs."
  (dolist (nw (session-native-windows session))
    (let ((app (native-window-app nw)))
      (cond
        ((typep app 'lisp-editor-app)
         (when (editor-poll-sandbox app)
           (setf (native-window-dirty-p nw) t)
           (%mark-all-native-dirty session)))
        ((typep app 'lisp-shell-app)
         (when (shell-poll-output app)
           (setf (native-window-dirty-p nw) t)
           (%mark-all-native-dirty session)))))))

(defun %poll-workers (session)
  (%poll-editor-sandboxes session)
  (unless *workers* (return-from %poll-workers))
  (let ((lwin (session-listener-win session))
        (hud (session-hud session)))
    (dolist (wk *workers*)
      (unless (or (not (eq (worker-status wk) :busy))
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
                (setf (native-window-dirty-p lwin) t))
              (when hud
                (hud-push-history hud in-str (worker-eval-result-value-str res)
                                  :objects specs
                                  :error-p (not (worker-eval-result-ok-p res)))
                (setf (hud-dirty-p hud) t))
              (%mark-all-native-dirty session))))))))

(defun workspace-focus-changed-p (eng old-focus old-highlight)
  ;; Native IDs have bit 63 set. Compare machine words; materializing either
  ;; accessor as a generic Lisp integer allocates a bignum on every idle step.
  (declare (type tier1-engine eng) (type (unsigned-byte 64) old-focus old-highlight)
           (optimize (speed 3)))
  (or (/= (engine-focused-surface-id eng) old-focus)
      (/= (engine-highlighted-surface-id eng) old-highlight)))

(defun %sync-side2 (session)
  "Apply side2d events on the compositor thread. With nothing pending this is a
memory read plus one generation compare, and allocates nothing."
  (when (generix.side2:side2-poll)
    (generix.side2-ui:side2-flush-attention)
    (let ((fp (session-front-panel session)))
      (when fp (setf (front-panel-dirty-p fp) t))))
  (let ((win (session-side2-win session)))
    (when win (generix.side2-ui:mission-control-sync (native-window-app win)))))

(defun session-sync-workspace (session &key force)
  "Re-render only dirty Motif surfaces: cached backdrop, optional top strip, bottom Front Panel,
unified foreign Wayland SSD frames, and native Lisp windows."
  (when (menu-target session)
    (let* ((eng (session-engine session)) (entry (generix.tier1::%find-surface-entry eng (menu-target session))))
      (unless (and entry (eq (engine-active-activity eng) (surface-entry-activity entry)))
        (close-window-menu session))))
  (validate-input-owners session)
  (%poll-workers session)
  (%sync-side2 session)
  (let ((win (session-workbench-win session)))
    (when win (generix.workbench:workbench-sync (native-window-app win) (session-incidents session))))
  (let* ((eng (session-engine session))
         (changed nil)
         (active-n (loop for i below (engine-surface-count eng) count (surface-entry-active-p (engine-surface-at eng i))))
         (tgen (theme-generation)))
    (when (or (not (eq (engine-activities eng) (session-last-activities session)))
              (not (eq (engine-active-activity eng) (session-last-activity session)))
              (/= active-n (session-last-surface-count session))
              (/= tgen (%session-last-theme-gen session))
              (workspace-focus-changed-p eng (%session-last-focused-id session) (%session-last-hl-id session)))
      (let ((ids (switcher-ids session)))
        (when ids
          (let* ((old (nth (switcher-index session) ids))
                 (live (remove-if-not (lambda (id) (generix.tier1::%find-surface-entry eng id)) ids)))
            (if live
                (progn (setf (switcher-ids session) live
                             (switcher-index session) (or (position old live) 0))
                       (draw-switcher session))
                (finish-switcher session nil)))))
      (let ((focus (focused-entry eng))) (when focus (remember-focus session focus)))
      (unless (= tgen (%session-last-theme-gen session)) (invalidate-ui-layouts session))
      (setf (session-last-activities session) (engine-activities eng)
            (session-last-activity session) (engine-active-activity eng)
            (session-last-surface-count session) active-n
            (%session-last-theme-gen session) tgen
            (%session-last-focused-id session) (engine-focused-surface-id eng)
            (%session-last-hl-id session) (engine-highlighted-surface-id eng))
      (%mark-all-native-dirty session))
    (when (%sync-backdrop session :force force)
      (setf changed t))
    (when (/= (engine-top-bar-texture eng) +hal-handle-null+)
      (let ((text (generix.front-panel::sample-top-bar-segments)))
        (unless (eq text (session-segment-text session))
          (setf (session-segment-text session) text (session-top-bar-dirty-p session) t))))
    (when (and (/= (engine-top-bar-texture eng) +hal-handle-null+)
               (or force (session-top-bar-dirty-p session)))
      (render-top-status-bar
       (session-top-bar-canvas session) eng
       :display-name (session-display-name session) :segment-text (session-segment-text session)
       :widget-width (loop for item in (list-bar-items :bar :top-strip :enabled-only t)
                           sum (+ (instrument-width item) 4))
       :probe-p (and (session-hud session) (hud-probe-mode-p (session-hud session))))
      (let ((tc (session-top-bar-canvas session)))
        (backend-upload-texture (session-backend session)
                                (session-top-bar-tex session)
                                0 0 (canvas-width tc) (canvas-height tc)
                                (canvas-sap tc) (* (canvas-width tc) 4)))
      ;; The bar and its upload hook produce canvas-local hit boxes.
      (let* ((r (engine-top-bar-rect eng)) (dx (round (aref r 0))) (dy (round (aref r 1))))
        (dolist (box *top-bar-hit-boxes*)
          (incf (presentation-box-x box) dx) (incf (presentation-box-y box) dy))
        (dolist (m (generix.front-panel::panel-mounts (session-front-panel session)))
          (when (eq :top-strip (generix.front-panel::mount-surface m))
            (incf (generix.front-panel::mount-x m) dx) (incf (generix.front-panel::mount-y m) dy))))
      (setf (session-top-bar-dirty-p session) nil
            changed t))
    (when (%sync-front-panel session :force force)
      (setf changed t))
    (when (%sync-tab-bar session :force force)
      (setf changed t))
    (when (%sync-notifications session :force force)
      (setf changed t))
    (when (%sync-lock-screen session :force force)
      (setf changed t))
    (when (%sync-foreign-ssd-frames session :force force)
      (setf changed t))
    (dolist (nw (session-native-windows session))
      (when (and (native-window-live-p nw) (not (surface-shaded-p (window-entry nw)))
                 (eq (surface-entry-activity (window-entry nw))
                     (engine-active-activity eng)))
        (when (native-window-sync nw eng :force force)
          (setf changed t))))
    changed))

(defun session-sync-hud (session &key force)
  "Re-render and upload the HUD (or unified workspace panes in :WORKSPACE mode)."
  (if (eq (session-workspace-mode session) :workspace)
      (session-sync-workspace session :force force)
      (progn
        (%poll-workers session)
        (let* ((eng (session-engine session))
               (hud (session-hud session))
               (canvas (session-canvas session))
               (active-n (length (engine-list-active-surfaces eng))))
          (when (/= active-n (session-last-surface-count session))
            (setf (session-last-surface-count session) active-n
                  (hud-dirty-p hud) t))
          (when (and (not (quit-confirmation-p session)) (or force (hud-dirty-p hud)))
            (render-genera-hud canvas eng
                               :display-name (session-display-name session)
                               :hud hud)
            (backend-upload-texture (session-backend session)
                                    (session-overlay-tex session)
                                    0 0 (canvas-width canvas) (canvas-height canvas)
                                    (canvas-sap canvas) (* (canvas-width canvas) 4))
            t)))))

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
  (when (session-engine session)
    (engine-set-layout-mode (session-engine session) new-val)
    (%mark-all-native-dirty session)))

(define-session-setting-handler :active-theme (session new-val)
  (let ((th (set-active-theme new-val)))
    (setf (setting-value :backdrop-pattern :by :config) (theme-backdrop-pattern th))
    (%mark-all-native-dirty session)))

(define-session-setting-handler :backdrop-pattern (session new-val)
  (setf (theme-backdrop-pattern (active-theme)) new-val)
  (%mark-all-native-dirty session))

(define-session-setting-handler :chrome-mode (session new-val)
  (declare (ignore new-val))
  (%sync-chrome-mode session))

(define-session-setting-handler :ui-font-mode (session new-val)
  (setf *ui-font-use-mono-p* (eq new-val :mono))
  (invalidate-ui-layouts session)
  (%mark-all-native-dirty session))

(define-session-setting-handler :xkb-options (session new-val)
  (when (session-backend session)
    (backend-set-xkb-options (session-backend session) (or new-val ""))))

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

(defun make-desktop-session (&key (library "build/libhal_wlroots.so")
                                  (nested-p t) (headless-p nil)
                                  (width 1280) (height 720) (refresh-hz 60)
                                  (hud-height 236)
                                  (draw-cursor-p nil))
  (load-hal-library library)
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
            (%handle-session-input session kind a b c d e)))
    (backend-set-emergency-chord backend #x05 111)
    (backend-start backend)
    (let ((xkb-opt (setting-value :xkb-options)))
      (when (and (stringp xkb-opt) (> (length xkb-opt) 0))
        (backend-set-xkb-options backend xkb-opt)))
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

(defun make-workspace-session (&key (library "build/libhal_wlroots.so")
                                    (nested-p t) (headless-p nil)
                                    (width 1280) (height 720) (refresh-hz 60)
                                    (initial-layout :master-stack)
                                    (launch-listener-p t)
                                    (launch-inspector-p t)
                                    (launch-docs-p nil))
  "Create a Milestone 2 unified desktop session: slim 28px top Genera status &
Activity bar + tileable native Lisp windows as first-class peers to Wayland apps."
  (load-hal-library library)
  (ensure-fonts-loaded)
  (let* ((backend (make-c-hal-backend :nested-p nested-p :headless-p headless-p
                                      :width width :height height :refresh-hz refresh-hz))
         (engine (make-tier1-engine backend))
         (hud (make-hud-state))
         (session (%make-desktop-session :backend backend
                                         :engine engine
                                         :hud hud
                                         :workspace-mode :workspace
                                         :running-p t)))
    (let ((completed-p nil))
      (unwind-protect
           (progn
             (setf *active-session* session)
             ;; Enable unified 5px Motif SSD frame insets for foreign Wayland surfaces!
             (setf (engine-foreign-inset-x engine) 6
                   (engine-foreign-inset-top engine) 31
                   (engine-foreign-inset-bottom engine) 6
                   (engine-window-gap engine) (float (setting-value :window-gap) 1.0f0)
                   *ui-font-use-mono-p* (eq (setting-value :ui-font-mode) :mono))
             (set-active-theme (setting-value :active-theme))
             (setf *fault-observer* '%on-tier1-hook-fault)
             (setf (engine-input-callback engine)
                   (lambda (kind a b c d &optional (e 0))
                     (%handle-session-input session kind a b c d e)))
             (backend-set-emergency-chord backend #x05 111)
             (backend-start backend)
             ;; Wire async-safe C hal_wake into Side2 so terminal frames & events wake hal_wait_events with 0 ms latency.
             (when (typep backend 'c-hal-backend)
               (let ((wake-addr (sb-sys:find-foreign-symbol-address "hal_wake"))
                     (ctx-sap (generix.hal::c-hal-backend-ctx backend)))
                 (when (and wake-addr ctx-sap (not (zerop (sb-sys:sap-int ctx-sap))))
                   (ignore-errors
                     (generix.side2:side2-set-wake-callback wake-addr (sb-sys:sap-int ctx-sap))))))
             (let ((xkb-opt (setting-value :xkb-options)))
               (when (and (stringp xkb-opt) (> (length xkb-opt) 0))
                 (backend-set-xkb-options backend xkb-opt)))
             (setf (session-display-name session) (backend-display-name backend)
                   (session-front-panel session) (make-front-panel-state :display-name (session-display-name session)))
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

             ;; Allocate optional slim 24px Motif top strip (hidden by default in pure :FRONT-PANEL mode!)
             (%resize-top-bar session (engine-output-width engine))
             ;; Initialize procedural BGRA backdrop & bottom CDE Front Panel before first window layout!
             (%sync-backdrop session :force t)
             (%sync-front-panel session :force t)
             (%sync-chrome-mode session)

             (engine-set-layout-mode engine initial-layout)

             ;; Launch tileable Native Lisp Windows via DEFINE-APPLICATION!
             ;; All inter-app communication flows through typed DEFINE-COMMAND calls — zero ad-hoc callbacks.
             (when launch-listener-p
               (let ((lwin (launch-application 'presentation-listener engine :activity :dev)))
                 (setf (session-listener-win session) lwin)
                 (push lwin (session-native-windows session))))

             (when launch-inspector-p
               (let ((iwin (launch-application 'object-inspector engine :activity :dev)))
                 (setf (session-inspector-win session) iwin)
                 (push iwin (session-native-windows session))))

             (when launch-docs-p
               (let ((dwin (launch-application 'document-examiner engine :activity :dev)))
                 (push dwin (session-native-windows session))))

             (session-sync-workspace session :force t)
             (engine-tick engine)
             (setf completed-p t)
             session)
        (unless completed-p
          (ignore-errors (destroy-desktop-session session)))))))

;;; Workspace snapshots store descriptive data only. Reopening through the desktop
;;; commands installs the same callbacks, session references and cleanup as a user launch.
(defparameter *workspace-applications*
  '((:listener presentation-listener-app listener-win open-listener)
    (:inspector object-inspector-app inspector-win open-inspector)
    (:settings wm-settings-app settings-win open-settings)
    (:editor lisp-editor-app editor-win open-editor)
    (:shell lisp-shell-app shell-win open-shell)
    (:workbench generix.workbench:workbench-app workbench-win open-workbench)
    (:mission-control generix.side2-ui:mission-control-app side2-win open-side2-mission-control)
    (:documents document-examiner-app nil launch-docs-window)))

(defun workspace-session-path ()
  (merge-pathnames ".local/state/generix/session.sexp" (user-homedir-pathname)))

(defun window-application-spec (win)
  (find-if (lambda (spec) (typep (native-window-app win) (second spec))) *workspace-applications*))

(defun file-buffer-state (buffers selected)
  (flet ((file (buf) (when (and buf (buffer-pathname buf))
                       (namestring (uiop:ensure-absolute-pathname (buffer-pathname buf) *default-pathname-defaults*)))))
    (list :files (loop for buf in (reverse buffers) for path = (file buf) when path collect path)
          :selected (file selected))))

(defun workspace-window-record (win spec)
  (let ((app (native-window-app win)) (entry (window-entry win)))
    (list* (first spec) :activity (window-activity win)
           :geometry (when (surface-entry-floating-p entry)
                       (list (surface-entry-float-x entry) (surface-entry-float-y entry)
                             (surface-entry-float-width entry) (surface-entry-float-height entry)))
           (typecase app
             (lisp-editor-app (file-buffer-state (editor-buffers app) (editor-current-buffer app)))
             (generix.workbench:workbench-app
              (file-buffer-state (generix.workbench::documents app)
                                 (generix.workbench:code-buffer (generix.workbench:workbench-code app))))
             (lisp-shell-app (list :cwd (shell-app-cwd app)))))))

(defun workspace-native-windows (engine)
  ;; The surface table also includes peers created directly with LAUNCH-APPLICATION.
  (loop for entry in (engine-list-all-active-surfaces engine)
        for win = (surface-entry-peer entry)
        when (and (native-window-live-p win) (window-application-spec win)) collect win))

(defun save-workspace-session (&key (session *active-session*) (path (workspace-session-path)))
  "Atomically save workspace membership, layout, file-backed buffers and shell directories."
  (let* ((target (uiop:ensure-absolute-pathname path *default-pathname-defaults*))
         (snapshot (list :version 1
                         :activities (loop for a in (list-activities :session session)
                                           collect (list (activity-name a) (activity-layout a)))
                         :active (engine-active-activity (session-engine session))
                         :windows (loop for win in (workspace-native-windows (session-engine session))
                                        collect (workspace-window-record win (window-application-spec win))))))
    (ensure-directories-exist target)
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname target)
                               :direction :output :prefix ".workspace-")
      (with-standard-io-syntax
        (write snapshot :stream out :readably nil :pretty t :escape t)
        (terpri out))
      (close out)
      (uiop:rename-file-overwriting-target tmp target))
    target))

(defun valid-workspace-record-p (record activities)
  (destructuring-bind (kind &key activity geometry files selected cwd) record
    (and (assoc kind *workspace-applications*) (assoc activity activities)
         (or (null geometry)
             (destructuring-bind (x y w h) geometry
               (and (typep x 'fixnum) (typep y 'fixnum)
                    (typep w '(integer 1 #xffffffff)) (typep h '(integer 1 #xffffffff)))))
         (if (eq kind :shell) (stringp cwd) (null cwd))
         (if (member kind '(:workbench :editor))
             (and (listp files) (every #'stringp files)
                  (or (null selected) (member selected files :test #'equal)))
             (not (or files selected))))))

(defun read-workspace-snapshot (path)
  (with-open-file (in path :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*readtable* (copy-readtable nil)) (eof (gensym)))
        ;; The wire format needs only lists, keywords, strings and integers.
        (set-macro-character #\# (lambda (stream char) (declare (ignore stream char))
                                   (error "Unexpected reader dispatch in workspace snapshot.")) t)
        (let ((snapshot (read in t)))
          (destructuring-bind (&key version activities active windows) snapshot
            (unless (and (eql version 1) (eq eof (read in nil eof))
                         (every (lambda (a)
                                  (destructuring-bind (name layout) a
                                    (and (keywordp name) (typep layout 'generix.tier1::activity-layout-mode))))
                                activities)
                         (consp activities) (assoc active activities)
                         (= (length activities) (length (remove-duplicates activities :key #'first)))
                         (every (lambda (record) (valid-workspace-record-p record activities)) windows))
              (error "Invalid or unsupported workspace snapshot ~A." path)))
          snapshot)))))

(defun restore-window-content (win options)
  (let ((app (native-window-app win))
        (files (getf options :files))
        (selected (getf options :selected)))
    (typecase app
      (lisp-editor-app
       (let ((scratch (find nil (editor-buffers app) :key #'buffer-pathname)))
         (dolist (path files) (editor-open-file app path))
         (cond (selected (editor-open-file app selected))
               (scratch (setf (editor-current-buffer app) scratch)))))
      (generix.workbench:workbench-app
       (let ((scratch (find nil (generix.workbench::documents app) :key #'buffer-pathname)))
         (dolist (path files)
           (if (uiop:file-exists-p path) (generix.workbench::open-document app path)
               (warn "Workbench file is missing: ~A" path)))
         (cond ((and selected (uiop:file-exists-p selected)) (generix.workbench::open-document app selected))
               (scratch (generix.workbench::select-buffer app scratch)))))
      (lisp-shell-app
       (let ((cwd (getf options :cwd)))
         (if (uiop:directory-exists-p cwd) (setf (shell-app-cwd app) cwd)
             (warn "Shell directory is missing: ~A" cwd)))))))

(defun reopen-workspace-window (session spec)
  (let* ((slot (third spec)) (previous (and slot (slot-value session slot))))
    ;; Multiple instances can have been opened via LAUNCH-APPLICATION.
    (when slot (setf (slot-value session slot) nil))
    (unwind-protect (invoke-command (fourth spec) nil)
      (when (and slot (null (slot-value session slot))) (setf (slot-value session slot) previous)))))

(defun restore-workspace-session (&key (session *active-session*) (path (workspace-session-path)))
  "Restore a versioned workspace, reopening files from disk and replacing the set
of managed native applications. Foreign clients stay connected. Return SESSION."
  (destructuring-bind (&key version activities active windows) (read-workspace-snapshot path)
    (declare (ignore version))
    (let* ((*active-session* session) (*window-mapped-hook* nil)
           (engine (session-engine session))
           (existing (workspace-native-windows engine))
           (others (- (length (engine-list-all-active-surfaces engine)) (length existing)))
           (reusable (loop for record in windows
                           for spec = (assoc (first record) *workspace-applications*)
                           for win = (find spec existing :key #'window-application-spec)
                           when win do (setf existing (remove win existing))
                           collect win)))
      (when (> (+ others (length windows)) generix.tier1::+max-managed-surfaces+)
        (error "Insufficient surface slots for this workspace."))
      (generix.tier1::restore-activity-layouts engine activities active)
      (dolist (obsolete existing) (invoke-command 'close-window (window-entry obsolete)))
      (loop for record in windows for previous in reusable do
        (let* ((spec (assoc (first record) *workspace-applications*))
               (options (rest record))
               (win (or previous (reopen-workspace-window session spec)))
               (sid (surface-entry-id (window-entry win)))
               (geometry (getf options :geometry)))
          (pushnew win (session-native-windows session))
          (when (third spec) (setf (slot-value session (third spec)) win))
          (engine-move-surface-to-activity engine sid (getf options :activity))
          (if geometry
              (destructuring-bind (x y w h) geometry
                (engine-set-floating engine sid t :x x :y y :width w :height h))
              (engine-set-floating engine sid nil))
          (restore-window-content win options)))
      (invoke-command 'switch-activity active)
      session)))

(defun destroy-desktop-session (session)
  (when session
    (ignore-errors (generix.side2:side2-set-wake-callback 0 0))
    (ignore-errors (generix.side2:side2-disconnect-all))
    (when (eq session *active-session*) (setf *inspection-mode-p* nil))
    (cancel-ui-capture session)
    (setf (session-running-p session) nil)
    ;; Wake any REPL thread blocked on the main-loop eval mailbox
    (sb-thread:with-mutex ((%session-eval-lock session))
      (dolist (req (%session-eval-queue session))
        (setf (%eval-request-done-p req) t
              (%eval-request-error-string req) "Session shutting down"))
      (setf (%session-eval-queue session) nil)
      (sb-thread:condition-broadcast (%session-eval-cond session)))
    (dolist (wk (list-workers))
      (ignore-errors (destroy-worker wk)))
    (dolist (nw (session-native-windows session))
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
    (when (/= (%session-backdrop-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-backdrop-tex session))))
    (when (%session-backdrop-canvas session)
      (destroy-rgba-canvas (%session-backdrop-canvas session)))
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
    (when (/= (%session-lock-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (%session-lock-tex session))))
    (when (%session-lock-canvas session)
      (destroy-rgba-canvas (%session-lock-canvas session)))
    (when (session-engine session)
      (dolist (s (engine-list-all-active-surfaces (session-engine session)))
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

;;; ---------------------------------------------------------------------------
;;; Thread-Safe Main-Loop Eval Mailbox & Idle-Aware Session Step
;;; ---------------------------------------------------------------------------

(defun %session-enqueue-eval (session form)
  "Enqueue FORM for race-free execution on the desktop main thread and wait for its result."
  (let ((req (make-%eval-request :form form)))
    (sb-thread:with-mutex ((%session-eval-lock session))
      (setf (%session-eval-queue session)
            (nconc (%session-eval-queue session) (list req)))
      (loop until (or (%eval-request-done-p req)
                      (not (session-running-p session)))
            do (sb-thread:condition-wait (%session-eval-cond session)
                                         (%session-eval-lock session)
                                         :timeout 0.05)))
    (values (%eval-request-values req) (%eval-request-error-string req))))

(defun %session-drain-eval-queue (session)
  "Execute any pending REPL forms on the desktop main thread."
  (let ((pending nil))
    (sb-thread:with-mutex ((%session-eval-lock session))
      (setf pending (%session-eval-queue session)
            (%session-eval-queue session) nil))
    (when pending
      (let ((*active-session* session))
        (dolist (req pending)
          (handler-case
              (let ((vals (with-bounded-interactive-evaluation
                            (multiple-value-list (eval (%eval-request-form req))))))
                (setf (%eval-request-values req) vals)
                (%mark-all-native-dirty session)
                (when (session-hud session)
                  (setf (hud-dirty-p (session-hud session)) t)))
            (error (c)
              (setf (%eval-request-error-string req) (princ-to-string c))))))
      (sb-thread:with-mutex ((%session-eval-lock session))
        (dolist (req pending)
          (setf (%eval-request-done-p req) t))
        (sb-thread:condition-broadcast (%session-eval-cond session))))))

(defvar *session-step-pollers* nil "Named callbacks invoked with the session before rendering.")
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(register-session-poller unregister-session-poller *session-step-pollers*)))

(defun unregister-session-poller (name)
  (setf *session-step-pollers* (remove name *session-step-pollers* :key #'car)))

(defun register-session-poller (name fn)
  "Install or replace NAME. FN receives the desktop session once per step."
  (check-type fn (or function symbol))
  (unregister-session-poller name)
  (push (cons name fn) *session-step-pollers*)
  name)

(defun poll-session (session)
  (let ((*active-session* session) (fp (session-front-panel session)))
    (dolist (poller *session-step-pollers*) (funcall (cdr poller) session))
    ;; Legacy :before/:after/:around methods dispatch AI Quota's *PANEL-POLLERS*,
    ;; Nyxt and Agentic. Invoke the generic once, before acquiring any canvas.
    (when fp (front-panel-dirty-p fp))))

(defun session-step (session &key (timeout-ms 16))
  "Pump one idle-aware desktop cycle: drain REPL mailbox, tick native key repeat,
wait for HAL events, and commit to Tier 0 ONLY when scene or native pane state actually changed."
  (poll-session session)
  (%session-drain-eval-queue session)
  (backend-wait-events (session-backend session)
                       (if (%session-repeat-active-p session) (min timeout-ms 16) timeout-ms))
  (%session-drain-eval-queue session)
  (%tick-key-repeat session)
  (let* ((eng (session-engine session))
         (gc-b (engine-tick eng :force-commit nil)))
    (when (session-sync-hud session)
      (engine-mark-dirty eng)
      (engine-tick eng :force-commit nil))
    gc-b))

(defun record-compositor-incident (session condition)
  (unless (typep condition 'sb-sys:interactive-interrupt)
    ;; Both the snapshot and its history spine must outlive a Tier 1 arena rewind.
    (sb-vm:without-arena
      (let* ((snapshot (generix.workbench-eval:capture-incident condition :compositor :session-step))
             (previous (first (session-incidents session)))
             (repeated (and previous
                            (equal (getf previous :condition) (getf snapshot :condition))
                            (equal (getf previous :message) (getf snapshot :message))
                            (equal (getf previous :frames) (getf snapshot :frames)))))
        (when repeated (pop (session-incidents session)))
        (setf (getf snapshot :count) (if repeated (1+ (getf previous :count 1)) 1))
        (push snapshot (session-incidents session))
        (let ((tail (nthcdr 7 (session-incidents session)))) (when tail (setf (cdr tail) nil)))))))

(defun session-step-guarded (session &key (timeout-ms 16) step-fn)
  "Run one compositor cycle inside a Genera-style Fault Guard so a live-edit typo or runtime
error inside rendering/input NEVER kills the compositor, Wayland clients, or :4005 REPL."
  (handler-case
      (handler-bind ((error (lambda (condition)
                              (ignore-errors (record-compositor-incident session condition)))))
        (if step-fn
            (funcall step-fn session)
            (session-step session :timeout-ms timeout-ms)))
    (sb-sys:interactive-interrupt ()
      (setf (session-running-p session) nil)
      0)
    (error (c)
      (ignore-errors (cancel-ui-capture session))
      (%disarm-key-repeat session)
      (let ((msg (or (getf (first (session-incidents session)) :message) (symbol-name (type-of c)))))
        (incf (session-fault-count session))
        (setf (session-last-fault session) msg)
        (format *error-output* "~&[generix] FAULT CAUGHT (#~D, desktop kept alive): ~A~%"
                (session-fault-count session) msg)
        (ignore-errors
          (push-notification :app-name "generix-fault"
                             :summary (format nil "Live Fault #~D (Desktop Alive)"
                                              (session-fault-count session))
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
             "[compositor-fault-guard]" msg :error-p t)))
        0))))

;;; ---------------------------------------------------------------------------
;;; Live TCP REPL / SLIME-Ready Server (Dispatches via Main-Loop Eval Mailbox)
;;; ---------------------------------------------------------------------------

(defun %try-start-swank (port)
  (let ((swank-pkg (find-package :swank)))
    (when swank-pkg
      (let ((fn (find-symbol "CREATE-SERVER" swank-pkg)))
        (when (and fn (fboundp fn))
          (funcall fn :port port :dont-close t)
          (return-from %try-start-swank :swank)))))
  nil)

(defun %start-repl-server (session port)
  (or (%try-start-swank port)
      (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
        (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
        (handler-case
            (progn (sb-bsd-sockets:socket-bind sock #(127 0 0 1) port)
                   (sb-bsd-sockets:socket-listen sock 4))
          (sb-bsd-sockets:socket-error (c)
            (sb-bsd-sockets:socket-close sock)
            (error c)))
        (setf (session-repl-socket session) sock)
        (setf (session-repl-thread session)
              (sb-thread:make-thread
               (lambda ()
                 (loop while (session-running-p session) do
                   (handler-case
                       (let* ((client (sb-bsd-sockets:socket-accept sock))
                              (stream (sb-bsd-sockets:socket-make-stream
                                       client :input t :output t :buffering :line)))
                         (unwind-protect
                              (progn
                                (format stream ";; generix live SBCL REPL (127.0.0.1:~D) — main-thread mailbox active~%" port)
                                (loop while (session-running-p session) do
                                  (format stream "GENERIX> ")
                                  (finish-output stream)
                                  (let* ((*read-eval* nil) (form (read stream nil :eof)))
                                    (when (eq form :eof) (return))
                                    (multiple-value-bind (vals err-str)
                                        (%session-enqueue-eval session form)
                                      (if err-str
                                          (format stream ";; ERROR: ~A~%" err-str)
                                          (let ((*print-circle* t) (*print-level* 8) (*print-length* 64))
                                            (format stream "~{~S~^~%~}~%" vals)))))))
                           (ignore-errors (close stream))
                           (ignore-errors (sb-bsd-sockets:socket-close client))))
                     (error () (return)))))
               :name "generix-repl"))
        :tcp-repl)))

(defun session-start-repl-server (session &key (port 4005))
  (handler-case (%start-repl-server session port)
    (sb-bsd-sockets:socket-error (c)
      (format *error-output* "~&[generix] REPL on port ~D unavailable: ~A~%" port c)
      (push-notification :app-name "Generix" :summary "REPL unavailable"
                         :body (format nil "Port ~D: ~A" port c))
      nil)))

(defun %load-user-config-safe ()
  "Load ~/.config/generix/config.lisp at session startup, reporting any error cleanly."
  (let ((path (settings-default-config-path)))
    (handler-case
        (when (load-user-config path)
          (format t "  Loaded user config: ~A~%" path))
      (error (c)
        (format *error-output* "~&[generix] Warning loading ~A: ~A~%" path c)))))

(defun run-nested-session (&key (width 1280) (height 720) (repl-port 4005))
  "Launch generix nested inside an existing Wayland desktop (clean daily-driver workspace)."
  (let ((session (make-workspace-session :nested-p t :headless-p nil
                                         :width width :height height
                                         :initial-layout :master-stack
                                         :launch-listener-p nil
                                         :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (%load-user-config-safe)
           (setf *auto-save-config-p* t)
           (let ((repl-kind (session-start-repl-server session :port repl-port)))
             (format t "~%=== generix nested workspace running ===~%")
             (format t "  WAYLAND_DISPLAY=~A~%" (session-display-name session))
             (when repl-kind (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port))
             (format t "  Keys: Super+Space/r (dmenu launcher), Super+p (palette), Super+Return (term), Super+e (Workbench), Super+t (shell), Super+l (listener), Super+i (inspector), Super+, (settings), Super+Shift+Space (float), Super+Arrows/u/o/n/. (snap), Super+f (fullscreen), Super+Esc (quit)~%~%")
             (finish-output)
             (loop while (session-running-p session) do
               (session-step-guarded session :timeout-ms 16))))
      (setf *auto-save-config-p* nil)
      (destroy-desktop-session session))))

(defun %export-dbus-wayland-env (display-name &optional xdisplay-name)
  "Propagate WAYLAND_DISPLAY, DISPLAY (XWayland), and XDG_CURRENT_DESKTOP to systemd/D-Bus."
  (when (and (stringp display-name) (> (length display-name) 0))
    (let* ((has-x (and (stringp xdisplay-name) (> (length xdisplay-name) 0)))
           (env-vars (append (list (format nil "WAYLAND_DISPLAY=~A" display-name)
                                   "XDG_CURRENT_DESKTOP=generix"
                                   "XDG_SESSION_TYPE=wayland")
                             (when has-x (list (format nil "DISPLAY=~A" xdisplay-name)))))
           (names (append '("WAYLAND_DISPLAY" "XDG_CURRENT_DESKTOP" "XDG_SESSION_TYPE")
                          (when has-x '("DISPLAY")))))
      (ignore-errors
        (sb-ext:run-program
         "/usr/bin/env"
         (append env-vars
                 (list "dbus-update-activation-environment" "--systemd")
                 names)
         :wait nil :output nil :error nil)))))

(defun run-standalone-session (&key (repl-port 4005) (spawn-terminal-p t))
  "Launch generix directly on bare DRM/KMS (clean daily-driver workspace).
Hardware VT switching (Ctrl+Alt+F1..F12) is handled directly in Tier 0 C for safety."
  (let ((session (make-workspace-session :nested-p nil :headless-p nil
                                         :width 0 :height 0
                                         :initial-layout :master-stack
                                         :launch-listener-p nil
                                         :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (%load-user-config-safe)
           (setf *auto-save-config-p* t)
           (%export-dbus-wayland-env (session-display-name session)
                                     (backend-xwayland-display (session-backend session)))
           (start-dbus-notification-bridge)
           (let ((repl-kind (session-start-repl-server session :port repl-port)))
             (format t "~%=== generix standalone DRM/KMS workspace running ===~%")
             (format t "  Output: ~Dx~D  WAYLAND_DISPLAY=~A~%"
                     (engine-output-width (session-engine session))
                     (engine-output-height (session-engine session))
                     (session-display-name session))
             (when repl-kind (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port))
             (format t "  Safety: Ctrl+Alt+F1..F12 (VT switch in Tier 0), Super+Esc (clean exit)~%")
             (format t "  Keys: Super+Space/r (dmenu launcher), Super+Return (term), Super+Arrows/u/o/n/. (snap), Super+Shift+f (:floating), Super+l (listener), Super+i (inspector), Super+, (settings)~%~%")
             (finish-output)
             (when spawn-terminal-p
               (%spawn-terminal session))
             (loop while (session-running-p session) do
               (session-step-guarded session :timeout-ms 16))))
      (setf *auto-save-config-p* nil)
      (destroy-desktop-session session))))
