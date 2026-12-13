;;;; Dogfooding Feedback Fixes Verification Suite
;;;; Verifies:
;;;;   1) dmenu-style Run Launcher (Super+Space & Super+r): .desktop apps + $PATH binaries, does NOT float windows
;;;;   2) Live XKB options (:xkb-options "ctrl:nocaps") + config persistence
;;;;   3) Clean startup without forced Listener/Inspector + on-demand Super+l / Super+i
;;;;   4) Deliberate (>18px) titlebar drag prevents accidental floating on small click jitter
;;;;   5) Confirmed exit (Super+Esc) + REPL thread teardown

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.dogfood-fixes-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.overlay #:generix.windows #:generix.palette #:generix.settings
        #:generix.front-panel #:generix.session))

(in-package #:generix.dogfood-fixes-test)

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

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 3 0.015)))

(defun run-dogfood-fixes-tests ()
  (format t "~%=== Dogfooding Feedback Fixes Verification Suite ===~%")

  (check "display-backend 100% compliant (incl. backend-set-xkb-options)"
         (protocol-compliance-report 'display-backend 'c-hal-backend))
  (check "run-launcher-app is 100% APPLICATION-PROTOCOL compliant"
         (protocol-compliance-report 'application-protocol 'run-launcher-app))
  (let ((bins (refresh-path-executables)))
    (format t "  [INFO] Discovered ~D executables on $PATH~%" (length bins))
    (check "$PATH executable scanner populated dmenu candidates" (> (length bins) 50)))

  (let* ((tmp-cfg "/tmp/generix-xkb-config-test.lisp")
         (session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-listener-p nil
                                          :launch-inspector-p nil))
         (eng (session-engine session))
         (backend (session-backend session)))
    (ignore-errors (delete-file tmp-cfg))
    (unwind-protect
         (progn
           (pump session 3 0.015)

           ;; 1) Clean workspace startup: zero unsolicited Listener/Inspector windows!
           (check "clean startup opens 0 unsolicited Listener/Inspector windows"
                  (null (engine-list-active-surfaces eng)))

           ;; 1b) Exact slot-0 reuse regression test:
           ;; Open launcher via Super+r (allocates slot 0), close it, map a real Wayland app
           ;; (which reclaims slot 0!), then press Super+Space -> foreign app MUST stay alive!
           (when (probe-file "/usr/bin/zenity")
             (send-key session #x72 #x40) ;; Super+r -> allocates slot 0
             (let ((stale-lw (session-launcher-win session)))
               (send-key session #xFF1B 0) ;; Esc -> closes launcher, frees slot 0
               (check "closing launcher cleared session-launcher-win & native-window-live-p = NIL"
                      (and (null (session-launcher-win session))
                           (not (native-window-live-p stale-lw))))
               (let* ((disp (backend-display-name backend))
                      (zproc (sb-ext:run-program
                              "/usr/bin/env"
                              (list "-u" "DISPLAY"
                                    (format nil "WAYLAND_DISPLAY=~A" disp)
                                    "GDK_BACKEND=wayland"
                                    "/usr/bin/zenity" "--info" "--text=Slot0-Reuse-Guard")
                              :wait nil :output nil :error nil)))
                 (unwind-protect
                      (progn
                        (let ((deadline (+ (get-internal-real-time)
                                           (* 5 internal-time-units-per-second))))
                          (loop while (and (< (get-internal-real-time) deadline)
                                           (not (find "zenity" (engine-list-all-active-surfaces eng)
                                                      :key #'surface-entry-app-id :test #'string-equal)))
                                do (session-step session :timeout-ms 20)
                                   (sleep 0.02)))
                        (let ((zwin (find "zenity" (engine-list-all-active-surfaces eng)
                                          :key #'surface-entry-app-id :test #'string-equal)))
                          (check "foreign client reclaimed slot 0 while stale launcher stays dead"
                                 (and zwin
                                      (eq zwin (window-entry stale-lw))
                                      (not (native-window-live-p stale-lw))))
                          ;; Now press Super+Space! Must NOT close zenity!
                          (send-key session #x20 #x40)
                          (pump session 4 0.02)
                          (check "Super+Space after slot-0 reuse opens launcher WITHOUT closing foreign app"
                                 (and (surface-entry-active-p zwin)
                                      (native-window-live-p (session-launcher-win session))))
                          ;; Toggle launcher back off cleanly with Esc
                          (send-key session #xFF1B 0)))
                   (ignore-errors (sb-ext:process-kill zproc 15))
                   (ignore-errors (sb-ext:process-wait zproc))
                   (pump session 3 0.015)))))

           ;; 2) On-demand Listener (Super+l) and Inspector (Super+i)
           (send-key session #x6C #x40) ;; Super+l
           (check "Super+l opened Presentation Listener on demand"
                  (and (session-listener-win session)
                       (surface-entry-active-p (window-entry (session-listener-win session)))))
           (send-key session #x69 #x40) ;; Super+i
           (check "Super+i opened Object Inspector on demand"
                  (and (session-inspector-win session)
                       (surface-entry-active-p (window-entry (session-inspector-win session)))))

           ;; 3) Super+Space opens dmenu Run Launcher and does NOT float Listener/Inspector!
           (let ((l-entry (window-entry (session-listener-win session)))
                 (i-entry (window-entry (session-inspector-win session))))
             (send-key session #x20 #x40) ;; Super+Space
             (let* ((lw (session-launcher-win session))
                    (lapp (and lw (native-window-app lw))))
               (check "Super+Space opened floating dmenu Run Launcher"
                      (and lw (typep lapp 'run-launcher-app)
                           (surface-entry-floating-p (window-entry lw))))
               (check "Super+Space did NOT float Listener or Inspector"
                      (and (not (surface-entry-floating-p l-entry))
                           (not (surface-entry-floating-p i-entry))))
               ;; Type "sbcl" and verify dmenu filters cleanly
               (dolist (ch (coerce "sbcl" 'list))
                 (send-key session (char-code ch) 0))
               (check "dmenu Run Launcher fuzzy-matched 'sbcl' executable"
                      (and (launcher-results lapp)
                           (search "sbcl" (palette-item-label (first (launcher-results lapp)))
                                   :test #'char-equal)))
               ;; Esc closes launcher cleanly
               (send-key session #xFF1B 0)
               (check "Esc closed dmenu Run Launcher cleanly"
                      (not (surface-entry-active-p (window-entry lw))))
               ;; Pressing Super+Space twice toggles launcher open then closed cleanly
               (send-key session #x20 #x40)
               (let ((lw2 (session-launcher-win session)))
                 (send-key session #x20 #x40)
                 (check "Second Super+Space toggled dmenu Run Launcher closed cleanly"
                        (and lw2 (not (surface-entry-active-p (window-entry lw2))))))))

           ;; 4) Small 6px click jitter on tiled titlebar does NOT float window
           (let* ((e (window-entry (session-listener-win session)))
                  (tx (+ (surface-entry-x e) 140))
                  (ty (+ (surface-entry-y e) 14)))
             (hal-inject-pointer-motion backend (float tx 1.0f0) (float ty 1.0f0))
             (pump session 2 0.01)
             (hal-inject-pointer-button backend 272 1 0)
             (pump session 2 0.01)
             (hal-inject-pointer-motion backend (float (+ tx 6) 1.0f0) (float (+ ty 4) 1.0f0))
             (pump session 2 0.01)
             (hal-inject-pointer-button backend 272 0 0)
             (pump session 2 0.01)
             (check "small 6px click jitter on tiled titlebar did NOT accidentally float window"
                    (not (surface-entry-floating-p e))))

           ;; 5) Live :xkb-options (CapsLock -> L_Ctrl) + config persistence round-trip
           (setf (setting-value :xkb-options) "ctrl:nocaps")
           (pump session 2 0.01)
           (export-user-config tmp-cfg)
           (setf (setting-value :xkb-options) "")
           (load-user-config tmp-cfg)
           (check ":xkb-options \"ctrl:nocaps\" applied live and persisted across config reload"
                  (string= (setting-value :xkb-options) "ctrl:nocaps"))
           (setf (setting-value :xkb-options) "")

           ;; 6) Real non-Alacritty GTK4 Wayland client maps without SIGFPE (MXCSR fesetenv regression guard)
           (when (probe-file "/usr/bin/zenity")
             (let* ((disp (backend-display-name backend))
                    (zproc (sb-ext:run-program
                            "/usr/bin/env"
                            (list "-u" "DISPLAY"
                                  (format nil "WAYLAND_DISPLAY=~A" disp)
                                  "GDK_BACKEND=wayland"
                                  "/usr/bin/zenity" "--info" "--text=Generix-GTK4-Regression")
                            :wait nil :output nil :error nil)))
               (unwind-protect
                    (progn
                      (let ((deadline (+ (get-internal-real-time)
                                         (* 5 internal-time-units-per-second))))
                        (loop while (and (< (get-internal-real-time) deadline)
                                         (not (find "zenity" (engine-list-all-active-surfaces eng)
                                                    :key #'surface-entry-app-id :test #'string-equal)))
                              do (session-step session :timeout-ms 20)
                                 (sleep 0.02)))
                      (let ((zwin (find "zenity" (engine-list-all-active-surfaces eng)
                                        :key #'surface-entry-app-id :test #'string-equal)))
                        (check "real GTK4 Wayland client (zenity) mapped cleanly without SIGFPE"
                               (not (null zwin)))
                        (when zwin
                          (setf (engine-focused-surface-id eng) (surface-entry-id zwin))
                          (send-key session #x20 #x41) ;; Super+Shift+Space -> float
                          (check "Super+Shift+Space floats foreign window centered (not stuck at 0,0)"
                                 (and (surface-entry-floating-p zwin)
                                      (> (surface-entry-float-x zwin) 0)
                                      (> (surface-entry-float-y zwin) 0)))
                          (send-key session #x20 #x41) ;; Super+Shift+Space -> tile back
                          (check "Second Super+Shift+Space tiles foreign window back cleanly"
                                 (not (surface-entry-floating-p zwin))))))
                 (ignore-errors (sb-ext:process-kill zproc 15))
                 (ignore-errors (sb-ext:process-wait zproc))
                 (pump session 2 0.01))))

           ;; 6b) :TABBED Motif folder-tab container (Super+w) + clickable tabs + 0 B GC + Super+Shift+1..4!
           (let* ((l-entry (window-entry (session-listener-win session)))
                  (i-entry (window-entry (session-inspector-win session))))
             (send-key session #x77 #x40) ;; Super+w -> :TABBED
             (session-sync-workspace session :force t)
             (pump session 2 0.01)
             (check "Super+w switched layout to :TABBED Motif folder-tab container"
                    (and (eq (engine-layout-mode eng) :tabbed)
                         (>= (length *tab-bar-hit-boxes*) 4)
                         (= (surface-entry-y l-entry)
                            (+ (truncate (engine-window-gap eng)) +tab-bar-height+))))
             ;; Click the Listener tab in *tab-bar-hit-boxes* to switch maximized tab!
             (let ((ltab (find l-entry *tab-bar-hit-boxes* :key #'presentation-box-object :test #'eq)))
               (check "Motif tab bar exposed clickable presentation box for Listener tab"
                      (not (null ltab)))
               (when ltab
                 (let ((cx (+ (presentation-box-x ltab) (truncate (presentation-box-w ltab) 2)))
                       (cy (+ (presentation-box-y ltab) (truncate (presentation-box-h ltab) 2))))
                   (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
                   (pump session 2 0.01)
                   (hal-inject-pointer-button backend 272 1 0)
                   (pump session 2 0.01)
                   (hal-inject-pointer-button backend 272 0 0)
                   (pump session 2 0.01)
                   (check "clicking Listener folder tab switched active maximized window"
                          (= (engine-focused-surface-id eng) (surface-entry-id l-entry))))))
             ;; Verify 0 B steady-state GC across 60 frames in :TABBED mode
             (dotimes (i 3) (engine-tick eng))
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick eng)))
               (check "ZERO GC-heap bytes across 60 steady-state frames in :TABBED layout"
                      (= gc-total 0)))
             ;; Send focused window (Listener) to :WEB via Super+Shift+2 (US Shift+2 = '@' #x40)
             (send-key session #x40 #x41) ;; Super+Shift+@ (Shift+2)
             (check "Super+Shift+2 moved focused window to :WEB and kept focus on remaining :DEV window"
                    (and (eq (surface-entry-activity l-entry) :web)
                         (= (engine-focused-surface-id eng) (surface-entry-id i-entry))))
             ;; Switch to :WEB via Super+2, verify Listener is focused there, then send it back via Super+Shift+1 ('!' #x21)
             (send-key session #x32 #x40) ;; Super+2 -> :web
             (check "Super+2 switched to :WEB with moved Listener window focused"
                    (and (eq (engine-active-activity eng) :web)
                         (= (engine-focused-surface-id eng) (surface-entry-id l-entry))))
             (send-key session #x21 #x41) ;; Super+Shift+! (Shift+1) -> :dev
             (send-key session #x31 #x40) ;; Super+1 -> :dev
             (check "Super+Shift+1 sent window back to :DEV cleanly"
                    (eq (surface-entry-activity l-entry) :dev))
             ;; Toggle :TABBED off with Super+w
             (send-key session #x77 #x40)
             (session-sync-workspace session :force t)
             (check "Second Super+w toggled :TABBED off and cleared tab bar cleanly"
                    (and (eq (engine-layout-mode eng) :master-stack)
                         (null *tab-bar-hit-boxes*))))

           ;; 6c) :FLOATING (floating-tiling) layout + half/quarter/maximize snap keybinds + 0 B GC!
           (let* ((l-entry (window-entry (session-listener-win session)))
                  (i-entry (window-entry (session-inspector-win session)))
                  (gap (truncate (engine-window-gap eng))))
             (send-key session #x66 #x41) ;; Super+Shift+f -> :FLOATING
             (check "Super+Shift+f switched to :FLOATING layout and floated active windows"
                    (and (eq (engine-layout-mode eng) :floating)
                         (surface-entry-floating-p l-entry)
                         (surface-entry-floating-p i-entry)))
             ;; New window opened in :FLOATING mode automatically spawns floating!
             (send-key session #x74 #x40) ;; Super+t -> Lisp Shell
             (let ((s-entry (window-entry (session-shell-win session))))
               (check "Window spawned in :FLOATING mode spawns floating automatically"
                      (and s-entry (surface-entry-floating-p s-entry)))
               ;; Snap Left (Super+Left), Right (Super+Right), Quarters (Super+u/o/n/.), Maximize (Super+Up)
               (send-key session #xFF51 #x40) ;; Super+Left
               (check "Super+Left snapped focused window to left half"
                      (and (= (surface-entry-x s-entry) gap)
                           (< (surface-entry-width s-entry) (truncate (engine-output-width eng) 2))))
               (send-key session #xFF53 #x40) ;; Super+Right
               (check "Super+Right snapped focused window to right half"
                      (> (surface-entry-x s-entry) (truncate (engine-output-width eng) 2)))
               (send-key session #x75 #x40) ;; Super+u -> top-left quarter
               (let ((tl-x (surface-entry-x s-entry))
                     (tl-y (surface-entry-y s-entry))
                     (tl-h (surface-entry-height s-entry)))
                 (send-key session #x6F #x40) ;; Super+o -> top-right quarter
                 (let ((tr-x (surface-entry-x s-entry))
                       (tr-y (surface-entry-y s-entry)))
                   (send-key session #x6E #x40) ;; Super+n -> bottom-left quarter
                   (let ((bl-x (surface-entry-x s-entry))
                         (bl-y (surface-entry-y s-entry)))
                     (send-key session #x2E #x40) ;; Super+. -> bottom-right quarter
                     (check "Super+u/o/n/. snapped cleanly to all 4 quadrants (TL/TR/BL/BR)"
                            (and (= tl-x gap) (= bl-x gap)
                                 (> tr-x tl-x) (> (surface-entry-x s-entry) bl-x)
                                 (= tr-y tl-y) (> bl-y (+ tl-y (truncate tl-h 2)))
                                 (= (surface-entry-y s-entry) bl-y))))))
               (send-key session #xFF52 #x40) ;; Super+Up -> maximize within work area
               (let ((max-w (surface-entry-width s-entry)))
                 (check "Super+Up snapped window to full work-area maximize"
                        (>= max-w (- (engine-output-width eng) (* 2 gap) 4)))
                 (send-key session #xFF52 #x40) ;; Second Super+Up -> toggles back to center!
                 (check "Second Super+Up restored centered float geometry"
                        (< (surface-entry-width s-entry) max-w)))
               ;; 0 B steady-state GC in :FLOATING layout
               (dotimes (i 3) (engine-tick eng))
               (let ((gc-total 0))
                 (dotimes (i 60) (incf gc-total (engine-tick eng)))
                 (check "ZERO GC-heap bytes across 60 steady-state frames in :FLOATING layout"
                        (= gc-total 0)))
               ;; Delta-only config export preserves new default keybinds (no clrhash!)
               (let ((delta-cfg "/tmp/generix-delta-config-test.lisp"))
                 (unwind-protect
                      (progn
                        (export-user-config delta-cfg)
                        (let ((txt (with-open-file (in delta-cfg)
                                     (let ((s (make-string (file-length in))))
                                       (read-sequence s in) s))))
                          (check "export-user-config uses delta overrides (no clrhash wiping future defaults)"
                                 (null (search "clrhash" txt)))))
                   (ignore-errors (delete-file delta-cfg))))
               ;; Close Shell & return to :MASTER-STACK
               (invoke-command 'close-window s-entry)
               (send-key session #x66 #x41) ;; Super+Shift+f toggles back to :master-stack
               (check "Second Super+Shift+f returned to :MASTER-STACK and re-tiled windows"
                      (and (eq (engine-layout-mode eng) :master-stack)
                           (not (surface-entry-floating-p l-entry))))))

           ;; 6d) Hot-Reload Hardening: CLOS UI state classes, Tier 1 ext slots, Fault Guard & reload-generix!
           (check "Migrated UI state models are live-migratable CLOS standard-objects"
                  (and (typep (session-front-panel session) 'standard-object)
                       (typep (session-hud session) 'standard-object)
                       (typep (make-instance 'palette-item :label "x") 'standard-object)
                       (typep (make-instance 'desktop-app-entry :name "x") 'standard-object)))
           (check "Tier 1 structs expose ext slots for zero-restart future extensions"
                  (progn
                    (setf (engine-ext eng) '(:probe t))
                    (equal (engine-ext eng) '(:probe t))))
           (let ((before-faults (session-fault-count session)))
             (session-step-guarded session :step-fn (lambda (s) (declare (ignore s)) (error "synthetic live-edit bug")))
             (check "Compositor Fault Guard caught runtime error and kept session alive"
                    (and (session-running-p session)
                         (= (session-fault-count session) (1+ before-faults))
                         (search "synthetic live-edit bug" (or (session-last-fault session) "")))))
           (check "reload-generix command registered and bound to Super+Shift+r"
                  (and (find-command 'reload-generix)
                       (eq (lookup-key :global-wm #x41 #x72) 'reload-generix)))

           (uiop:with-temporary-file (:pathname path :stream out)
             (close out)
             (unwind-protect
                  (progn
                    (bind-key :global-wm #x45 #xffc7 'generix.workbench:toggle-super-workbench)
                    (export-user-config path)
                    (unbind-key :global-wm #x45 #xffc7)
                    (generix.settings:load-user-config path)
                    (check "Saved extension binding preserves the command symbol"
                           (eq (lookup-key :global-wm #x45 #xffc7) 'generix.workbench:toggle-super-workbench)))
               (unbind-key :global-wm #x45 #xffc7)))
           (session-start-repl-server session :port 4097)
           (check "Occupied REPL port leaves desktop running"
                  (and (null (session-start-repl-server session :port 4097)) (session-running-p session)))
           (send-key session #x45 #x41)
           (check "Super+Shift+E leaves desktop running without a prompt"
                  (and (session-running-p session) (not (generix.session::quit-confirmation-p session))))
           (send-key session #xff1b #x40)
           (check "Super+Esc opens the quit overlay"
                  (and (session-running-p session) (generix.session::quit-confirmation-p session)
                       (plusp (engine-overlay-texture eng))))
           (send-key session #xff1b)
           (check "Escape cancels and clears the overlay"
                  (and (session-running-p session) (not (generix.session::quit-confirmation-p session))
                       (zerop (engine-overlay-texture eng))))
           (send-key session #xff1b #x40)
           (send-key session #xff0d)
           (check "Return confirms exit" (not (session-running-p session))))
      (ignore-errors (delete-file tmp-cfg))
      (destroy-desktop-session session)))

  (format t "~%=== Dogfooding Feedback Fixes Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-dogfood-fixes-tests)
