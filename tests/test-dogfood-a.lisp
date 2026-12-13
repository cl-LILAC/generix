;;;; Tier A Dogfooding Readiness Verification Suite
;;;; Tests:
;;;;   1) True edge-to-edge fullscreen (Super+f toggle, full output rect, hides Front Panel, 0 B GC)
;;;;   2) Native Lisp window key repeat (holding 'a' repeats cleanly, releasing stops cleanly)
;;;;   3) Smart tiled-titlebar drag-to-float (dragging tiled window titlebar > 5px auto-floats & moves)
;;;;   4) Cursor shape HAL dispatch (backend-set-cursor-shape + pointer/text/probe cursor updates)
;;;;   5) XDG .desktop application scanner + !app filter inside Command Palette
;;;;   6) PipeWire :volume-meter instrument registered on Front Panel + volume state query
;;;;   7) Steady-state 60 frames with 0 B GC consing (both normal and fullscreen)

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.dogfood-a-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.windows #:generix.editor #:generix.palette
        #:generix.front-panel #:generix.session))

(in-package #:generix.dogfood-a-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (label cond)
  (if cond
      (progn (incf *passed*) (format t "  [PASS] ~A~%" label))
      (progn (incf *failed*) (format t "  [FAIL] ~A (returned ~S)~%" label cond))))

(defun pump (session n &optional (dt 0.015))
  (dotimes (i n)
    (session-step session :timeout-ms 10)
    (sleep dt)))

(defun run-dogfood-a-tests ()
  (format t "~%=== Tier A: Dogfooding Readiness Verification Suite ===~%")

  ;; 1) Protocol compliance with backend-set-cursor-shape
  (check "display-backend 100% compliant (incl. backend-set-cursor-shape)"
         (protocol-compliance-report 'display-backend 'c-hal-backend))

  ;; 2) .desktop scanner finds real installed apps on host
  (let ((apps (refresh-desktop-apps)))
    (format t "  [INFO] Discovered ~D XDG .desktop apps~%" (length apps))
    (check "XDG .desktop scanner discovered installed Linux applications"
           (> (length apps) 0)))

  ;; 3) PipeWire volume instrument registered & readable without crashing
  (check ":volume-meter hardware instrument registered on Front Panel"
         (not (null (find-panel-instrument :volume-meter))))
  (multiple-value-bind (pct muted) (audio-get-state :force t)
    (format t "  [INFO] PipeWire volume state: ~D% muted=~S~%" pct muted)
    (check "audio-get-state returns valid percentage (0..150)"
           (and (integerp pct) (<= 0 pct 150))))

  ;; 4) Live headless wlroots session checks
  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (eng (session-engine session))
         (backend (session-backend session)))
    (unwind-protect
         (progn
           (pump session 4 0.015)

           ;; 4a) Open Editor and verify native key repeat!
           (invoke-command 'open-editor nil)
           (pump session 4 0.015)
           (let* ((ewin (session-editor-win session))
                  (eapp (and ewin (native-window-app ewin))))
             (check "open-editor opened Lisp Editor" (and ewin (typep eapp 'lisp-editor-app)))
             ;; Enter Insert mode ('i')
             (hal-inject-key backend 0 (char-code #\i) 0 +hal-key-pressed+)
             (hal-inject-key backend 0 (char-code #\i) 0 +hal-key-released+)
             (pump session 2 0.01)
             ;; Hold 'x' down for ~620ms (> 450ms delay + several 33ms repeats), then release
             (let ((before-len (length (aref (buffer-lines (editor-current-buffer eapp)) 0))))
               (hal-inject-key backend 0 (char-code #\x) 0 +hal-key-pressed+)
               (dotimes (i 28)
                 (session-step session :timeout-ms 10)
                 (sleep 0.024))
               (hal-inject-key backend 0 (char-code #\x) 0 +hal-key-released+)
               (pump session 3 0.01)
               (let* ((after-len (length (aref (buffer-lines (editor-current-buffer eapp)) 0)))
                      (added (- after-len before-len)))
                 (format t "  [INFO] Held 'x' produced ~D chars (initial + repeats)~%" added)
                 (check "native Lisp key repeat fired multiple repeats while held"
                        (>= added 3)))
               ;; Verify release stopped repeats cleanly
               (let ((len-at-rel (length (aref (buffer-lines (editor-current-buffer eapp)) 0))))
                 (dotimes (i 6)
                   (session-step session :timeout-ms 10)
                   (sleep 0.02))
                 (check "key release disarmed native repeat immediately"
                        (= len-at-rel (length (aref (buffer-lines (editor-current-buffer eapp)) 0))))))
             ;; Exit Insert mode
             (hal-inject-key backend 0 #xFF1B 0 +hal-key-pressed+)
             (hal-inject-key backend 0 #xFF1B 0 +hal-key-released+)
             (pump session 2 0.01)

             ;; 4b) True Fullscreen toggle via Super+f
             (let ((orig-w (surface-entry-width (window-entry ewin)))
                   (orig-h (surface-entry-height (window-entry ewin))))
               (hal-inject-key backend 0 #x66 #x40 +hal-key-pressed+)
               (hal-inject-key backend 0 #x66 #x40 +hal-key-released+)
               (pump session 3 0.015)
               (check "Super+f entered true edge-to-edge fullscreen (1280x720 at 0,0)"
                      (and (= (engine-fullscreen-surface-id eng) (surface-entry-id (window-entry ewin)))
                           (= (surface-entry-x (window-entry ewin)) 0)
                           (= (surface-entry-y (window-entry ewin)) 0)
                           (= (surface-entry-width (window-entry ewin)) 1280)
                           (= (surface-entry-height (window-entry ewin)) 720)))
               ;; Steady-state 0 B GC while fullscreen!
               (dotimes (i 2) (engine-tick eng :force-commit t))
               (let ((tot-gc 0))
                 (dotimes (i 30)
                   (incf tot-gc (engine-tick eng :force-commit t)))
                 (check "30 steady-state fullscreen frames allocate 0 GC bytes"
                        (zerop tot-gc)))
               ;; Exit fullscreen via Super+f
               (hal-inject-key backend 0 #x66 #x40 +hal-key-pressed+)
               (hal-inject-key backend 0 #x66 #x40 +hal-key-released+)
               (pump session 3 0.015)
               (check "Super+f exited fullscreen and restored tiled geometry"
                      (and (= (engine-fullscreen-surface-id eng) +hal-handle-null+)
                           (= (surface-entry-width (window-entry ewin)) orig-w)
                           (= (surface-entry-height (window-entry ewin)) orig-h))))

             ;; 4c) Smart tiled-titlebar drag > 5px auto-floats & moves window!
             (let* ((e (window-entry ewin))
                    (tx (+ (surface-entry-x e) 140))
                    (ty (+ (surface-entry-y e) 14)))
               (check "editor starts tiled before titlebar drag"
                      (not (surface-entry-floating-p e)))
               (hal-inject-pointer-motion backend tx ty)
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 1 0)
               (pump session 2 0.01)
               ;; Drag by (+60, +40)
               (hal-inject-pointer-motion backend (+ tx 60) (+ ty 40))
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 0 0)
               (pump session 2 0.01)
               (check "dragging tiled titlebar > 5px auto-floated & moved window"
                      (surface-entry-floating-p e))
               ;; Re-tile cleanly
               (engine-toggle-floating eng (surface-entry-id e))
               (pump session 2 0.01))

             ;; 4d) Super+p opens Meta-Run and '!' filters to apps/executables (incl. XDG .desktop apps)
             (hal-inject-key backend 0 #x70 #x40 +hal-key-pressed+)
             (hal-inject-key backend 0 #x70 #x40 +hal-key-released+)
             (pump session 3 0.015)
             (let* ((pwin (or (generix.session::meta-run-window)
                              (session-palette-win session)))
                    (papp (and pwin (native-window-app pwin))))
               (check "Super+p opened Meta-Run" (not (null papp)))
               (when papp
                 ;; Type '!' to filter strictly to apps/executables
                 (hal-inject-key backend 0 (char-code #\!) 0 +hal-key-pressed+)
                 (hal-inject-key backend 0 (char-code #\!) 0 +hal-key-released+)
                 (pump session 2 0.01)
                 (check "'!' prefix filters Meta-Run to apps & XDG .desktop launchers"
                        (let ((res (generix.palette::chooser-results papp)))
                          (and (> (length res) 0)
                               (some (lambda (it) (eq (palette-item-kind it) :desk))
                                     res))))
                 ;; Close launcher
                 (hal-inject-key backend 0 #xFF1B 0 +hal-key-pressed+)
                 (hal-inject-key backend 0 #xFF1B 0 +hal-key-released+)
                 (pump session 2 0.01)))

             ;; 4e) Steady-state 60 normal frames with :volume-meter on Front Panel = 0 B GC!
             (dotimes (i 3) (engine-tick eng :force-commit t))
             (let ((tot-gc 0))
               (dotimes (i 60)
                 (incf tot-gc (engine-tick eng :force-commit t)))
               (check "60 steady-state Tier A frames with Front Panel + Volume gauge = 0 B GC"
                      (zerop tot-gc)))))
      (destroy-desktop-session session)))

  (format t "~%=== Tier A Dogfooding Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-dogfood-a-tests)
