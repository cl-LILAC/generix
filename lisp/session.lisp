(in-package #:lisp-de.session)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defvar *active-session* nil
  "The currently running interactive DESKTOP-SESSION.")

(defstruct (desktop-session (:constructor %make-desktop-session)
                            (:conc-name session-))
  (backend nil)
  (engine nil)
  (canvas nil)                   ;; Legacy M1 bottom HUD canvas (NIL in :workspace mode)
  (hud nil)                      ;; Legacy M1 HUD state (also holds probe-mode flag in :workspace mode)
  (overlay-tex +hal-handle-null+ :type (unsigned-byte 64))
  ;; Milestone 2 Unified Workspace Mode slots
  (workspace-mode :hud :type symbol) ;; :hud (M1) or :workspace (M2 unified native+foreign)
  (top-bar-canvas nil)
  (top-bar-tex +hal-handle-null+ :type (unsigned-byte 64))
  (top-bar-dirty-p t :type boolean)
  (native-windows nil :type list)
  (listener-win nil)
  (inspector-win nil)
  (prev-layout-mode :master-stack :type symbol)
  ;; Common session state
  (display-name "" :type simple-string)
  (running-p nil :type boolean)
  (repl-thread nil)
  (repl-socket nil)
  (last-surface-count -1 :type fixnum))

;;; ---------------------------------------------------------------------------
;;; Core Self-Documenting Desktop & WM Commands
;;; ---------------------------------------------------------------------------

(defun %mark-all-native-dirty (session)
  (setf (session-top-bar-dirty-p session) t)
  (dolist (w (session-native-windows session))
    (setf (native-window-dirty-p w) t)))

(defun %session-inspect (session obj &optional ptype)
  (let ((resolved-type
          (or ptype
              (cond
                ((typep obj 'surface-entry) 'desktop-window)
                ((typep obj 'setting-descriptor) 'desktop-setting)
                ((typep obj 'protocol-descriptor) 'desktop-protocol)
                ((typep obj 'application-descriptor) 'desktop-application)
                ((typep obj 'sbcl-worker) 'worker-handle)
                ((typep obj 'worker-eval-result) 'worker-result)
                (t 'presentation-object)))))
    (when (session-hud session)
      (setf (hud-inspected-object (session-hud session)) obj
            (hud-inspected-type (session-hud session)) resolved-type
            (hud-right-tab (session-hud session)) :inspector
            (hud-dirty-p (session-hud session)) t))
    (when (session-inspector-win session)
      (let ((iapp (native-window-app (session-inspector-win session))))
        (setf (inspector-app-target iapp) obj
              (inspector-app-target-type iapp) resolved-type
              (native-window-dirty-p (session-inspector-win session)) t)))))

(define-command focus-window ((win desktop-window))
    (:keybinding "Super-f")
  "Focus the given desktop window (native or foreign) and open it in the Inspector."
  (when (and *active-session* (typep win 'surface-entry))
    (let ((eng (session-engine *active-session*)))
      (setf (engine-focused-surface-id eng) (surface-entry-id win))
      (%session-inspect *active-session* win 'desktop-window)
      (if (eq (surface-entry-kind win) :foreign)
          (progn
            (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
            (backend-focus-surface (session-backend *active-session*) 0 (surface-entry-id win)))
          (when (typep (surface-entry-peer win) 'native-lisp-window)
            (setf (native-window-dirty-p (surface-entry-peer win)) t)))
      (%mark-all-native-dirty *active-session*)))
  win)

(define-command close-window ((win desktop-window))
    (:keybinding "Super-q")
  "Request the given window (Wayland or native Lisp) to close cleanly."
  (when (and *active-session* (typep win 'surface-entry))
    (let ((eng (session-engine *active-session*)))
      (if (eq (surface-entry-kind win) :foreign)
          (backend-close-surface (session-backend *active-session*) (surface-entry-id win))
          (when (typep (surface-entry-peer win) 'native-lisp-window)
            (let ((nw (surface-entry-peer win)))
              (window-close-request nw eng)
              (setf (session-native-windows *active-session*)
                    (delete nw (session-native-windows *active-session*))))))
      (when (session-hud *active-session*)
        (setf (hud-dirty-p (session-hud *active-session*)) t))
      (%mark-all-native-dirty *active-session*)))
  win)

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Inspect any live desktop presentation object in the Object Inspector."
  (when *active-session*
    (%session-inspect *active-session* obj))
  obj)

(define-command switch-layout-mode ((mode presentation-object))
    (:keybinding "Super-Tab")
  "Hot-swap the Tier 1 layout hook live (:TILED, :MASTER-STACK, or :MONOCLE)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (hud (session-hud *active-session*))
           (cur (engine-layout-mode eng))
           (next (cond
                   ((member mode '(:tiled :master-stack :monocle)) mode)
                   ((eq mode :toggle-monocle)
                    (if (eq cur :monocle)
                        (session-prev-layout-mode *active-session*)
                        (progn
                          (setf (session-prev-layout-mode *active-session*) cur)
                          :monocle)))
                   ((eq cur :tiled) :master-stack)
                   ((eq cur :master-stack) :monocle)
                   (t :tiled))))
      (engine-set-layout-mode eng next)
      (when hud
        (setf (hud-last-action hud) (format nil "> (SWITCH-LAYOUT-MODE ~S)" next)
              (hud-dirty-p hud) t))
      (%mark-all-native-dirty *active-session*)
      next)))

(define-command switch-activity ((activity desktop-activity))
    (:keybinding "Super-1..3")
  "Switch the active Genera Activity / workspace."
  (when *active-session*
    (let ((eng (session-engine *active-session*)))
      (engine-set-activity eng activity)
      (let ((wins (engine-list-active-surfaces eng)))
        (when (and wins (eq (surface-entry-kind (first wins)) :foreign))
          (backend-focus-surface (engine-backend eng) 0 (surface-entry-id (first wins)))))
      (%mark-all-native-dirty *active-session*)
      activity)))

(define-command move-window-to-activity ((win desktop-window) (activity desktop-activity))
    (:keybinding "Super-Shift-1..3")
  "Move WIN to the target Genera Activity."
  (when (and *active-session* (typep win 'surface-entry))
    (engine-move-surface-to-activity (session-engine *active-session*)
                                     (surface-entry-id win) activity)
    (%mark-all-native-dirty *active-session*)
    win))

(define-command focus-next-window ((obj presentation-object))
    (:keybinding "Super-j")
  "Move focus to the next window in the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let ((w (engine-focus-next (session-engine *active-session*))))
      (%mark-all-native-dirty *active-session*)
      w)))

(define-command focus-prev-window ((obj presentation-object))
    (:keybinding "Super-k")
  "Move focus to the previous window in the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let ((w (engine-focus-prev (session-engine *active-session*))))
      (%mark-all-native-dirty *active-session*)
      w)))

(define-command promote-master ((obj presentation-object))
    (:keybinding "Super-Shift-Return")
  "Promote the focused window into the master slot of the active Activity."
  (declare (ignore obj))
  (when *active-session*
    (let ((w (engine-promote-to-master (session-engine *active-session*))))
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

(define-command toggle-probe-mode ((obj presentation-object))
    (:keybinding "Super-?")
  "Toggle Visual Probe mode: click any window or HUD element to inspect it live."
  (declare (ignore obj))
  (when *active-session*
    (let* ((hud (session-hud *active-session*))
           (eng (session-engine *active-session*))
           (now (not (hud-probe-mode-p hud))))
      (setf (hud-probe-mode-p hud) now
            (hud-last-action hud)
            (if now
                "VISUAL PROBE ACTIVE: click any Wayland or native Lisp window to inspect."
                "Visual Probe mode exited.")
            (hud-dirty-p hud) t)
      (backend-set-input-grab (engine-backend eng)
                              (if now +hal-grab-pointer+ +hal-grab-none+))
      (%mark-all-native-dirty *active-session*)
      now)))

;;; ---------------------------------------------------------------------------
;;; Interactive Presentation Listener Evaluation (Shared by HUD & Native Window)
;;; ---------------------------------------------------------------------------

(defun %obj (splice-id)
  "Resolve a spliced live presentation object inside the active Listener."
  (when *active-session*
    (or (and (session-listener-win *active-session*)
             (gethash splice-id
                      (listener-app-splice-table
                       (native-window-app (session-listener-win *active-session*)))))
        (and (session-hud *active-session*)
             (gethash splice-id (lisp-de.overlay::hud-splice-table (session-hud *active-session*)))))))

(defun list-windows ()
  "Return active DESKTOP-WINDOW entries in the current Activity."
  (when *active-session*
    (engine-list-active-surfaces (session-engine *active-session*))))

(defun %object->presentation-spec (val)
  (cond
    ((typep val 'surface-entry)
     (list val 'desktop-window
           (format nil "#<DESKTOP-WINDOW ~X ~S>" (surface-entry-id val) (surface-entry-title val))))
    ((typep val 'setting-descriptor)
     (list val 'desktop-setting
           (format nil "#<SETTING ~S=~S>" (setting-name val) (setting-value (setting-name val)))))
    ((typep val 'protocol-descriptor)
     (list val 'desktop-protocol
           (format nil "#<PROTOCOL ~A>" (protocol-name val))))
    ((typep val 'application-descriptor)
     (list val 'desktop-application
           (format nil "#<APP ~A>" (application-name val))))
    ((typep val 'sbcl-worker)
     (list val 'worker-handle
           (format nil "#<WORKER ~S pid=~D ~A>" (worker-name val) (worker-pid val) (worker-status val))))
    ((typep val 'worker-eval-result)
     (list val 'worker-result
           (format nil "#<WORKER-RESULT ~A => ~A (~Dms)>"
                   (worker-eval-result-worker-name val)
                   (worker-eval-result-value-str val)
                   (worker-eval-result-elapsed-ms val))))
    (t nil)))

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
            (*package* (find-package '#:lisp-de.session)))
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

(defun %spawn-terminal (session)
  (ignore-errors
    (sb-ext:run-program
     "/usr/bin/env"
     (list "-u" "DISPLAY"
           (format nil "WAYLAND_DISPLAY=~A" (session-display-name session))
           "WINIT_UNIX_BACKEND=wayland"
           "alacritty")
     :wait nil :output nil :error nil)))

(defun %handle-global-super-chord (session keysym mods)
  "Handle Super-modified WM chords. Returns T if consumed."
  (let ((shift-p (logtest mods #x01))
        (eng (session-engine session)))
    (cond
      ((= keysym #xFF1B) ;; Super+Escape -> clean exit
       (setf (session-running-p session) nil) t)
      ((= keysym #xFF09) ;; Super+Tab -> cycle layout
       (invoke-command 'switch-layout-mode :cycle) t)
      ((or (= keysym #x3F) (= keysym #x2F)) ;; Super+? -> Visual Probe
       (invoke-command 'toggle-probe-mode nil) t)
      ((and shift-p (= keysym #xFF0D)) ;; Super+Shift+Return -> promote master
       (invoke-command 'promote-master nil) t)
      ((= keysym #xFF0D) ;; Super+Return -> launch terminal
       (%spawn-terminal session) t)
      ((= keysym #x6A) ;; Super+j -> focus next
       (invoke-command 'focus-next-window nil) t)
      ((= keysym #x6B) ;; Super+k -> focus prev
       (invoke-command 'focus-prev-window nil) t)
      ((= keysym #x6D) ;; Super+m -> toggle monocle
       (invoke-command 'switch-layout-mode :toggle-monocle) t)
      ((= keysym #x71) ;; Super+q -> close focused window
       (let ((foc (find (engine-focused-surface-id eng)
                        (engine-list-active-surfaces eng)
                        :key #'surface-entry-id)))
         (when foc (invoke-command 'close-window foc)))
       t)
      ((= keysym #x31) ;; Super+1 -> :dev
       (invoke-command 'switch-activity :dev) t)
      ((= keysym #x32) ;; Super+2 -> :web
       (invoke-command 'switch-activity :web) t)
      ((= keysym #x33) ;; Super+3 -> :kernel
       (invoke-command 'switch-activity :kernel) t)
      ((= keysym #x64) ;; Super+d -> launch Document Examiner native window
       (when (eq (session-workspace-mode session) :workspace)
         (let ((dw (launch-application 'document-examiner eng)))
           (setf (lisp-de.apps::%examiner-on-inspect (native-window-app dw))
                 (lambda (obj ptype) (%session-inspect session obj ptype)))
           (push dw (session-native-windows session))
           (%mark-all-native-dirty session)))
       t)
      (t nil))))

(defun %handle-workspace-input (session kind a b c d)
  (let ((eng (session-engine session))
        (hud (session-hud session)))
    (case kind
      (:pointer-motion
       (let ((surf (engine-surface-at-point eng a b)))
         (cond
           ((hud-probe-mode-p hud)
            (let ((hl (if surf (surface-entry-id surf) +hal-handle-null+)))
              (when (/= hl (engine-highlighted-surface-id eng))
                (setf (engine-highlighted-surface-id eng) hl)
                (%mark-all-native-dirty session))))
           ((and surf (eq (surface-entry-kind surf) :native)
                 (typep (surface-entry-peer surf) 'native-lisp-window))
            (window-handle-hover (surface-entry-peer surf) eng a b))
           (t
            (when (/= (engine-highlighted-surface-id eng) +hal-handle-null+)
              (setf (engine-highlighted-surface-id eng) +hal-handle-null+))))))
      (:pointer-button
       (when (and (= c 272) (= d 1))
         (let ((tb-box (%hit-test-boxes *top-bar-hit-boxes* a b)))
           (cond
             (tb-box
              (when (functionp (presentation-box-action-fn tb-box))
                (funcall (presentation-box-action-fn tb-box) nil eng))
              (%mark-all-native-dirty session))
             (t
              (let ((surf (engine-surface-at-point eng a b)))
                (when surf
                  (cond
                    ((hud-probe-mode-p hud)
                     (setf (hud-probe-mode-p hud) nil
                           (engine-highlighted-surface-id eng) (surface-entry-id surf))
                     (%session-inspect session surf 'desktop-window)
                     (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
                     (%mark-all-native-dirty session))
                    ((and (eq (surface-entry-kind surf) :native)
                          (typep (surface-entry-peer surf) 'native-lisp-window))
                     (setf (engine-focused-surface-id eng) (surface-entry-id surf))
                     (window-handle-click (surface-entry-peer surf) eng a b c)
                     (%mark-all-native-dirty session))
                    (t
                     ;; Unfocus native Listener prompt when clicking a Wayland client
                     (when (session-listener-win session)
                       (setf (listener-app-focused-p
                              (native-window-app (session-listener-win session)))
                             nil))
                     (setf (engine-focused-surface-id eng) (surface-entry-id surf))
                     (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
                     (backend-focus-surface (engine-backend eng) 0 (surface-entry-id surf))
                     (%mark-all-native-dirty session))))))))))
      (:key
       (when (= d +hal-key-pressed+)
         (let ((super-p (logtest c #x40)))
           (or (and super-p (%handle-global-super-chord session b c))
               ;; Route key to focused native Lisp window if one has focus
               (let ((foc (find (engine-focused-surface-id eng)
                                (engine-list-active-surfaces eng)
                                :key #'surface-entry-id)))
                 (when (and foc (eq (surface-entry-kind foc) :native)
                            (typep (surface-entry-peer foc) 'native-lisp-window))
                   (when (window-handle-key (surface-entry-peer foc) eng a b c d)
                     (%mark-all-native-dirty session)))))))))))

(defun %handle-session-input (session kind a b c d &optional (e 0))
  (declare (ignore e))
  (if (eq (session-workspace-mode session) :workspace)
      (%handle-workspace-input session kind a b c d)
      ;; Legacy M1 bottom-HUD mode
      (let ((eng (session-engine session))
            (hud (session-hud session)))
        (case kind
          (:pointer-motion
           (hud-handle-pointer-motion hud eng a b))
          (:pointer-button
           (when (and (= c 272) (= d 1))
             (hud-handle-click hud eng a b)))
          (:key
           (when (= d +hal-key-pressed+)
             (let ((super-p (logtest c #x40)))
               (cond
                 ((and super-p (%handle-global-super-chord session b c)) t)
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
                           (hud-dirty-p hud) t))))))))))))

;;; ---------------------------------------------------------------------------
;;; Sync Helpers (HUD Mode & Unified Workspace Mode)
;;; ---------------------------------------------------------------------------

(defun %poll-workers (session)
  (let ((lwin (session-listener-win session))
        (hud (session-hud session)))
    (dolist (wk (list-workers))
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
            (%mark-all-native-dirty session)))))))

(defun session-sync-workspace (session &key force)
  "Re-render only dirty native Lisp windows and the slim 28px top bar."
  (%poll-workers session)
  (let* ((eng (session-engine session))
         (changed nil)
         (active-n (length (engine-list-all-active-surfaces eng))))
    (when (/= active-n (session-last-surface-count session))
      (setf (session-last-surface-count session) active-n)
      (%mark-all-native-dirty session))
    (when (or force (session-top-bar-dirty-p session))
      (render-top-status-bar
       (session-top-bar-canvas session) eng
       :display-name (session-display-name session)
       :probe-p (and (session-hud session) (hud-probe-mode-p (session-hud session)))
       :on-switch-activity (lambda (act) (invoke-command 'switch-activity act))
       :on-cycle-layout (lambda () (invoke-command 'switch-layout-mode :cycle))
       :on-toggle-probe (lambda () (invoke-command 'toggle-probe-mode nil)))
      (let ((tc (session-top-bar-canvas session)))
        (backend-upload-texture (session-backend session)
                                (session-top-bar-tex session)
                                0 0 (canvas-width tc) (canvas-height tc)
                                (canvas-sap tc) (* (canvas-width tc) 4)))
      (setf (session-top-bar-dirty-p session) nil
            changed t))
    (dolist (nw (session-native-windows session))
      (when (and (surface-entry-active-p (window-entry nw))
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
          (when (or force (hud-dirty-p hud))
            (render-genera-hud canvas eng
                               :display-name (session-display-name session)
                               :hud hud)
            (backend-upload-texture (session-backend session)
                                    (session-overlay-tex session)
                                    0 0 (canvas-width canvas) (canvas-height canvas)
                                    (canvas-sap canvas) (* (canvas-width canvas) 4))
            t)))))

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
    (register-setting-observer
     :window-gap
     (lambda (name new-val)
       (declare (ignore name))
       (when (eq *active-session* session)
         (engine-set-window-gap engine new-val)
         (setf (hud-dirty-p hud) t))))
    (setf *fault-observer*
          (lambda (hook cond)
            (declare (ignore hook cond))
            (setf (hud-dirty-p hud) t
                  (hud-last-action hud) "!! CIRCUIT BREAKER TRIPPED -> ROLLED BACK TO LAST-GOOD !!")))
    (setf (engine-input-callback engine)
          (lambda (kind a b c d &optional (e 0))
            (%handle-session-input session kind a b c d e)))
    (backend-set-emergency-chord backend #x05 111)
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

(defun make-workspace-session (&key (library "build/libhal_wlroots.so")
                                    (nested-p t) (headless-p nil)
                                    (width 1280) (height 720) (refresh-hz 60)
                                    (initial-layout :master-stack)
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
    (setf *active-session* session)
    (setf (engine-window-gap engine) (float (setting-value :window-gap) 1.0f0))
    (register-setting-observer
     :window-gap
     (lambda (name new-val)
       (declare (ignore name))
       (when (eq *active-session* session)
         (engine-set-window-gap engine new-val)
         (%mark-all-native-dirty session))))
    (setf *fault-observer*
          (lambda (hook cond)
            (declare (ignore hook cond))
            (%mark-all-native-dirty session)))
    (setf (engine-input-callback engine)
          (lambda (kind a b c d &optional (e 0))
            (%handle-session-input session kind a b c d e)))
    (backend-set-emergency-chord backend #x05 111)
    (backend-start backend)
    (setf (session-display-name session) (backend-display-name backend))
    (backend-wait-events backend 500)
    (engine-tick engine)

    ;; Slim 28px top Genera status & Activity bar
    (let* ((out-w (engine-output-width engine))
           (bar-h 28)
           (bar-canvas (make-rgba-canvas out-w bar-h))
           (bar-tex (backend-create-texture backend out-w bar-h)))
      (setf (session-top-bar-canvas session) bar-canvas
            (session-top-bar-tex session) bar-tex
            (engine-top-bar-texture engine) bar-tex)
      (let ((r (engine-top-bar-rect engine)))
        (setf (aref r 0) 0.0f0
              (aref r 1) 0.0f0
              (aref r 2) (float out-w 1.0f0)
              (aref r 3) (float bar-h 1.0f0))))

    (engine-set-layout-mode engine initial-layout)

    ;; Launch tileable Native Lisp Windows via DEFINE-APPLICATION!
    (let ((lwin (launch-application 'presentation-listener engine :activity :dev)))
      (setf (lisp-de.apps::%listener-on-inspect (native-window-app lwin))
            (lambda (obj ptype) (%session-inspect session obj ptype))
            (lisp-de.apps::%listener-on-eval (native-window-app lwin))
            (lambda (app)
              (declare (ignore app))
              (session-eval-listener-input session))
            (session-listener-win session) lwin)
      (push lwin (session-native-windows session)))

    (when launch-inspector-p
      (let ((iwin (launch-application 'object-inspector engine :activity :dev)))
        (setf (session-inspector-win session) iwin)
        (push iwin (session-native-windows session))))

    (when launch-docs-p
      (let ((dwin (launch-application 'document-examiner engine :activity :dev)))
        (setf (lisp-de.apps::%examiner-on-inspect (native-window-app dwin))
              (lambda (obj ptype) (%session-inspect session obj ptype)))
        (push dwin (session-native-windows session))))

    (session-sync-workspace session :force t)
    (engine-tick engine)
    session))

(defun destroy-desktop-session (session)
  (when session
    (setf (session-running-p session) nil)
    (dolist (wk (list-workers))
      (ignore-errors (destroy-worker wk)))
    (dolist (nw (session-native-windows session))
      (ignore-errors (destroy-native-lisp-window nw (session-engine session))))
    (setf (session-native-windows session) nil)
    (when (session-repl-socket session)
      (ignore-errors (sb-bsd-sockets:socket-close (session-repl-socket session)))
      (setf (session-repl-socket session) nil))
    (when (/= (session-top-bar-tex session) +hal-handle-null+)
      (ignore-errors (backend-destroy-texture (session-backend session)
                                              (session-top-bar-tex session))))
    (when (session-top-bar-canvas session)
      (destroy-rgba-canvas (session-top-bar-canvas session)))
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

(defun session-step (session &key (timeout-ms 16))
  (backend-wait-events (session-backend session) timeout-ms)
  (let ((gc-b (engine-tick (session-engine session))))
    (when (session-sync-hud session)
      (engine-tick (session-engine session)))
    gc-b))

;;; ---------------------------------------------------------------------------
;;; Live TCP REPL / SLIME-Ready Server
;;; ---------------------------------------------------------------------------

(defun %try-start-swank (port)
  (let ((swank-pkg (find-package :swank)))
    (when swank-pkg
      (let ((fn (find-symbol "CREATE-SERVER" swank-pkg)))
        (when (and fn (fboundp fn))
          (funcall fn :port port :dont-close t)
          (return-from %try-start-swank :swank)))))
  nil)

(defun session-start-repl-server (session &key (port 4005))
  (or (%try-start-swank port)
      (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
        (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
        (sb-bsd-sockets:socket-bind sock #(127 0 0 1) port)
        (sb-bsd-sockets:socket-listen sock 4)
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
                                (format stream ";; lisp-de live SBCL REPL (127.0.0.1:~D) — *active-session* bound~%" port)
                                (loop while (session-running-p session) do
                                  (format stream "LISP-DE> ")
                                  (finish-output stream)
                                  (let ((form (read stream nil :eof)))
                                    (when (eq form :eof) (return))
                                    (handler-case
                                        (let ((vals (multiple-value-list (eval form))))
                                          (format stream "~{~S~^~%~}~%" vals)
                                          (%mark-all-native-dirty session)
                                          (when (session-hud session)
                                            (setf (hud-dirty-p (session-hud session)) t)))
                                      (error (c)
                                        (format stream ";; ERROR: ~A~%" c))))))
                           (ignore-errors (close stream))
                           (ignore-errors (sb-bsd-sockets:socket-close client))))
                     (error () (return)))))
               :name "lisp-de-repl"))
        :tcp-repl)))

(defun run-nested-session (&key (width 1280) (height 720) (repl-port 4005))
  "Launch lisp-de nested inside an existing Wayland desktop (Milestone 2 unified workspace)."
  (let ((session (make-workspace-session :nested-p t :headless-p nil
                                         :width width :height height
                                         :initial-layout :master-stack)))
    (unwind-protect
         (let ((repl-kind (session-start-repl-server session :port repl-port)))
           (format t "~%=== lisp-de nested workspace running ===~%")
           (format t "  WAYLAND_DISPLAY=~A~%" (session-display-name session))
           (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port)
           (format t "  Keys: Super+Return (term), Super+j/k (focus), Super+Shift+Return (master), Super+m (monocle), Super+1..3 (activities), Super+d (docs), Super+? (probe), Super+q (close), Super+Esc (quit)~%~%")
           (finish-output)
           (loop while (session-running-p session) do
             (session-step session :timeout-ms 16)))
      (destroy-desktop-session session))))

(defun run-standalone-session (&key (repl-port 4005) (spawn-terminal-p t))
  "Launch lisp-de directly on bare DRM/KMS (Milestone 2 unified workspace).
Hardware VT switching (Ctrl+Alt+F1..F12) is handled directly in Tier 0 C for safety."
  (let ((session (make-workspace-session :nested-p nil :headless-p nil
                                         :width 0 :height 0
                                         :initial-layout :master-stack)))
    (unwind-protect
         (let ((repl-kind (session-start-repl-server session :port repl-port)))
           (format t "~%=== lisp-de standalone DRM/KMS workspace running ===~%")
           (format t "  Output: ~Dx~D  WAYLAND_DISPLAY=~A~%"
                   (engine-output-width (session-engine session))
                   (engine-output-height (session-engine session))
                   (session-display-name session))
           (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port)
           (format t "  Safety: Ctrl+Alt+F1..F12 (VT switch in Tier 0), Super+Esc (clean exit)~%~%")
           (finish-output)
           (when spawn-terminal-p
             (%spawn-terminal session))
           (loop while (session-running-p session) do
             (session-step session :timeout-ms 16)))
      (destroy-desktop-session session))))
