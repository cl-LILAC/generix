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
            (if (typep obj 'surface-entry) 'desktop-window 'presentation-object)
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
       ;; BTN_LEFT = 272 (Linux input-event-codes.h), state 1 = pressed
       (when (and (= c 272) (= d 1))
         (hud-handle-click hud eng a b)))
      (:key
       ;; keysym in b, mods in c, state in d; Mod4/Super bit in wlr is #x40
       (when (= d +hal-key-pressed+)
         (let ((super-p (logtest c #x40)))
           (cond
             ;; Super+Escape (keysym #xFF1B) -> clean shutdown
             ((and super-p (= b #xFF1B))
              (setf (session-running-p session) nil))
             ;; Super+Tab (keysym #xFF09) -> hot-swap layout live!
             ((and super-p (= b #xFF09))
              (invoke-command 'switch-layout-mode :toggle))
             ;; Super+Return (keysym #xFF0D) -> launch terminal inside nested session
             ((and super-p (= b #xFF0D))
              (ignore-errors
                (sb-ext:run-program
                 "/usr/bin/env"
                 (list "-u" "DISPLAY"
                       (format nil "WAYLAND_DISPLAY=~A" (session-display-name session))
                       "WINIT_UNIX_BACKEND=wayland"
                       "alacritty")
                 :wait nil :output nil :error nil))))))))))

(defun session-sync-hud (session &key force)
  "Re-render and upload the off-heap Genera HUD texture only when state changed."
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
      t)))

(defun make-desktop-session (&key (library "build/libhal_wlroots.so")
                                  (nested-p t) (headless-p nil)
                                  (width 1280) (height 720) (refresh-hz 60)
                                  (hud-height 216)
                                  (draw-cursor-p nil))
  (load-hal-library library)
  (let* ((backend (make-c-hal-backend :nested-p nested-p :headless-p headless-p
                                      :width width :height height :refresh-hz refresh-hz))
         (engine (make-tier1-engine backend))
         (ov-w (- width 24))
         (ov-h hud-height)
         (ov-x 12)
         (ov-y (- height ov-h 12))
         (canvas (make-rgba-canvas ov-w ov-h))
         (hud (make-hud-state :draw-cursor-p draw-cursor-p))
         (session (%make-desktop-session :backend backend
                                         :engine engine
                                         :canvas canvas
                                         :hud hud
                                         :running-p t)))
    (setf *active-session* session)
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
    ;; Wait briefly for initial EV-OUTPUT-ADDED
    (backend-wait-events backend 500)
    (let ((ov-tex (backend-create-texture backend ov-w ov-h)))
      (setf (session-overlay-tex session) ov-tex
            (engine-overlay-texture engine) ov-tex)
      (let ((r (engine-overlay-rect engine)))
        (setf (aref r 0) (float ov-x 1.0f0)
              (aref r 1) (float ov-y 1.0f0)
              (aref r 2) (float ov-w 1.0f0)
              (aref r 3) (float ov-h 1.0f0))))
    (engine-tick engine)
    (session-sync-hud session :force t)
    (engine-tick engine)
    session))

(defun destroy-desktop-session (session)
  (when session
    (setf (session-running-p session) nil)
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
           (format t "  Keys: Super+Return (terminal), Super+Tab (hot-swap layout), Super+Esc (quit)~%~%")
           (finish-output)
           (loop while (session-running-p session) do
             (session-step session :timeout-ms 16)))
      (destroy-desktop-session session))))
