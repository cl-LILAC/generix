(in-package #:lisp-de.session)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defvar *active-session* nil
  "The currently running interactive DESKTOP-SESSION.")

(defstruct (desktop-session (:constructor %make-desktop-session)
                            (:conc-name session-))
  (backend nil)
  (engine nil)
  (canvas nil)
  (hud nil)
  (overlay-tex +hal-handle-null+ :type (unsigned-byte 64))
  (display-name "" :type simple-string)
  (running-p nil :type boolean)
  (repl-thread nil)
  (repl-socket nil)
  (last-surface-count -1 :type fixnum))

;;; ---------------------------------------------------------------------------
;;; Core Self-Documenting Desktop Commands (Live in lisp-de.protocol Registry)
;;; ---------------------------------------------------------------------------

(define-command focus-window ((win desktop-window))
    (:keybinding "Super-f")
  "Focus the given desktop window and open it in the live Object Inspector."
  (when (and *active-session* (typep win 'surface-entry))
    (let ((eng (session-engine *active-session*))
          (hud (session-hud *active-session*)))
      (setf (engine-focused-surface-id eng) (surface-entry-id win)
            (hud-inspected-object hud) win
            (hud-inspected-type hud) 'desktop-window
            (hud-right-tab hud) :inspector
            (hud-dirty-p hud) t)
      (backend-focus-surface (session-backend *active-session*) 0 (surface-entry-id win))))
  win)

(define-command close-window ((win desktop-window))
    (:keybinding "Super-q")
  "Request the given Wayland surface to close cleanly."
  (when (and *active-session* (typep win 'surface-entry))
    (backend-close-surface (session-backend *active-session*) (surface-entry-id win))
    (setf (hud-dirty-p (session-hud *active-session*)) t))
  win)

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Inspect any live desktop presentation object in the Object Inspector pane."
  (when *active-session*
    (let ((hud (session-hud *active-session*)))
      (setf (hud-inspected-object hud) obj
            (hud-inspected-type hud)
            (cond
              ((typep obj 'surface-entry) 'desktop-window)
              ((typep obj 'setting-descriptor) 'desktop-setting)
              ((typep obj 'protocol-descriptor) 'desktop-protocol)
              ((typep obj 'sbcl-worker) 'worker-handle)
              ((typep obj 'worker-eval-result) 'worker-result)
              (t 'presentation-object))
            (hud-right-tab hud) :inspector
            (hud-dirty-p hud) t)))
  obj)

(define-command switch-layout-mode ((mode presentation-object))
    (:keybinding "Super-Tab")
  "Hot-swap the Tier 1 layout hook live (:TILED or :MASTER-STACK)."
  (when *active-session*
    (let* ((eng (session-engine *active-session*))
           (hud (session-hud *active-session*))
           (next (if (member mode '(:tiled :master-stack))
                     mode
                     (if (eq (engine-layout-mode eng) :tiled) :master-stack :tiled))))
      (engine-set-layout-mode eng next)
      (setf (hud-last-action hud) (format nil "> (SWITCH-LAYOUT-MODE ~S)" next)
            (hud-dirty-p hud) t)
      next)))

(define-command reset-layout-hook ((hook presentation-object))
    (:keybinding "Ctrl-Alt-Del")
  "Reset a tripped layout circuit breaker back to its last known good implementation."
  (declare (ignore hook))
  (when *active-session*
    (let ((eng (session-engine *active-session*))
          (hud (session-hud *active-session*)))
      (reset-guarded-hook (engine-layout-hook eng))
      (setf (hud-last-action hud) "> (RESET-GUARDED-HOOK :LAYOUT-FRAME)"
            (hud-dirty-p hud) t)))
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
                "VISUAL PROBE ACTIVE: click any Wayland window or HUD element to inspect."
                "Visual Probe mode exited.")
            (hud-dirty-p hud) t)
      (backend-set-input-grab (engine-backend eng)
                              (if now +hal-grab-pointer+ +hal-grab-none+))
      now)))

;;; ---------------------------------------------------------------------------
;;; Interactive Presentation Listener Evaluation
;;; ---------------------------------------------------------------------------

(defun %obj (splice-id)
  "Resolve a spliced live presentation object inside the active Listener."
  (when *active-session*
    (gethash splice-id (lisp-de.overlay::hud-splice-table (session-hud *active-session*)))))

(defun list-windows ()
  "Return the list of currently active DESKTOP-WINDOW surface entries."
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
  "Evaluate EXPLICIT-INPUT (or HUD-INPUT-BUFFER) in LISP-DE.SESSION and record typed
presentation pills into the Listener scrollback history."
  (let* ((hud (session-hud session))
         (input (string-trim '(#\Space #\Tab #\Return #\Newline)
                             (or explicit-input (hud-input-buffer hud)))))
    (when (> (length input) 0)
      (setf (hud-input-buffer hud) "")
      (let ((*active-session* session)
            (*package* (find-package '#:lisp-de.session)))
        (handler-case
            (let* ((form (read-from-string input))
                   (val (eval form))
                   (specs (%collect-presentation-specs val))
                   (out-str (prin1-to-string val)))
              (hud-push-history hud input out-str :objects specs)
              (setf (hud-last-action hud) (format nil "=> ~A" out-str)
                    (hud-dirty-p hud) t)
              val)
          (error (c)
            (let ((msg (format nil "ERROR: ~A" c)))
              (hud-push-history hud input msg :error-p t)
              (setf (hud-last-action hud) msg
                    (hud-dirty-p hud) t)
              nil)))))))

;;; ---------------------------------------------------------------------------
;;; Session Lifecycle, Event Routing & HUD Sync
;;; ---------------------------------------------------------------------------

(defun %handle-session-input (session kind a b c d &optional (e 0))
  (declare (ignore e))
  (let ((eng (session-engine session))
        (hud (session-hud session)))
    (case kind
      (:pointer-motion
       (hud-handle-pointer-motion hud eng a b))
      (:pointer-button
       ;; BTN_LEFT = 272, state 1 = pressed
       (when (and (= c 272) (= d 1))
         (hud-handle-click hud eng a b)))
      (:key
       ;; keysym in b, mods in c, state in d; Mod4/Super bit in wlr is #x40
       (when (= d +hal-key-pressed+)
         (let ((super-p (logtest c #x40)))
           (cond
             ;; Super+Escape (#xFF1B) -> clean shutdown
             ((and super-p (= b #xFF1B))
              (setf (session-running-p session) nil))
             ;; Super+Tab (#xFF09) -> hot-swap layout live
             ((and super-p (= b #xFF09))
              (invoke-command 'switch-layout-mode :toggle))
             ;; Super+? (#x3F) or Super+/ (#x2F) -> toggle Visual Probe mode
             ((and super-p (or (= b #x3F) (= b #x2F)))
              (invoke-command 'toggle-probe-mode nil))
             ;; Super+Return (#xFF0D) -> launch terminal inside session
             ((and super-p (= b #xFF0D))
              (ignore-errors
                (sb-ext:run-program
                 "/usr/bin/env"
                 (list "-u" "DISPLAY"
                       (format nil "WAYLAND_DISPLAY=~A" (session-display-name session))
                       "WINIT_UNIX_BACKEND=wayland"
                       "alacritty")
                 :wait nil :output nil :error nil)))
             ;; Interactive Listener typing when Listener prompt is focused!
             ((hud-listener-focused-p hud)
              (cond
                ((= b #xFF1B) ;; Escape -> unfocus Listener
                 (setf (hud-listener-focused-p hud) nil
                       (hud-dirty-p hud) t)
                 (backend-set-input-grab (engine-backend eng) +hal-grab-none+))
                ((= b #xFF0D) ;; Return -> eval expression
                 (session-eval-listener-input session))
                ((= b #xFF08) ;; Backspace
                 (let ((buf (hud-input-buffer hud)))
                   (when (> (length buf) 0)
                     (setf (hud-input-buffer hud) (subseq buf 0 (1- (length buf)))
                           (hud-dirty-p hud) t))))
                ((and (>= b #x20) (<= b #x7E)) ;; Printable ASCII
                 (setf (hud-input-buffer hud)
                       (concatenate 'string (hud-input-buffer hud) (string (code-char b)))
                       (hud-dirty-p hud) t)))))))))))

(defun session-sync-hud (session &key force)
  "Re-render and upload the off-heap Genera HUD texture only when state changed."
  (let* ((eng (session-engine session))
         (hud (session-hud session))
         (canvas (session-canvas session))
         (active-n (length (engine-list-active-surfaces eng))))
    (when (/= active-n (session-last-surface-count session))
      (setf (session-last-surface-count session) active-n
            (hud-dirty-p hud) t))
    ;; Poll any busy Layer 2 out-of-core workers without blocking
    (dolist (wk (list-workers))
      (let ((res (worker-poll-result wk)))
        (when res
          (hud-push-history hud
                            (format nil "[worker:~A] ~A"
                                    (worker-eval-result-worker-name res)
                                    (worker-eval-result-expr res))
                            (worker-eval-result-value-str res)
                            :objects (list (%object->presentation-spec res))
                            :error-p (not (worker-eval-result-ok-p res)))
          (setf (hud-dirty-p hud) t))))
    (when (or force (hud-dirty-p hud))
      (render-genera-hud canvas eng
                         :display-name (session-display-name session)
                         :hud hud)
      (backend-upload-texture (session-backend session)
                              (session-overlay-tex session)
                              0 0 (canvas-width canvas) (canvas-height canvas)
                              (canvas-sap canvas) (* (canvas-width canvas) 4))
      t)))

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
    ;; Wait briefly for initial EV-OUTPUT-ADDED so we use the monitor's actual native resolution!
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

(defun destroy-desktop-session (session)
  (when session
    (setf (session-running-p session) nil)
    (dolist (wk (list-workers))
      (ignore-errors (destroy-worker wk)))
    (when (session-repl-socket session)
      (ignore-errors (sb-bsd-sockets:socket-close (session-repl-socket session)))
      (setf (session-repl-socket session) nil))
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
;;; Live TCP REPL / SLIME-Ready Server (Zero External Dependencies)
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
  "Start Swank (SLIME) if loaded, otherwise start a built-in SBCL TCP REPL on 127.0.0.1:PORT."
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
  "Launch lisp-de nested inside an existing Wayland desktop with live REPL access."
  (let ((session (make-desktop-session :nested-p t :headless-p nil
                                       :width width :height height)))
    (unwind-protect
         (let ((repl-kind (session-start-repl-server session :port repl-port)))
           (format t "~%=== lisp-de nested session running ===~%")
           (format t "  WAYLAND_DISPLAY=~A~%" (session-display-name session))
           (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port)
           (format t "  Keys: Super+Return (terminal), Super+Tab (layout), Super+? (probe), Super+Esc (quit)~%~%")
           (finish-output)
           (loop while (session-running-p session) do
             (session-step session :timeout-ms 16)))
      (destroy-desktop-session session))))

(defun run-standalone-session (&key (repl-port 4005) (spawn-terminal-p t))
  "Launch lisp-de directly on bare DRM/KMS (from a Linux TTY or Wayland session manager).
Hardware VT switching (Ctrl+Alt+F1..F12) is handled directly in Tier 0 C for safety."
  (let ((session (make-desktop-session :nested-p nil :headless-p nil
                                       :width 0 :height 0)))
    (unwind-protect
         (let ((repl-kind (session-start-repl-server session :port repl-port)))
           (format t "~%=== lisp-de standalone DRM/KMS session running ===~%")
           (format t "  Output: ~Dx~D  WAYLAND_DISPLAY=~A~%"
                   (engine-output-width (session-engine session))
                   (engine-output-height (session-engine session))
                   (session-display-name session))
           (format t "  Live REPL (~A): 127.0.0.1:~D~%" repl-kind repl-port)
           (format t "  Safety: Ctrl+Alt+F1..F12 (VT switch in Tier 0), Super+Esc (clean exit)~%~%")
           (finish-output)
           (when spawn-terminal-p
             (ignore-errors
               (sb-ext:run-program
                "/usr/bin/env"
                (list "-u" "DISPLAY"
                      (format nil "WAYLAND_DISPLAY=~A" (session-display-name session))
                      "WINIT_UNIX_BACKEND=wayland"
                      "alacritty")
                :wait nil :output nil :error nil)))
           (loop while (session-running-p session) do
             (session-step session :timeout-ms 16)))
      (destroy-desktop-session session))))
