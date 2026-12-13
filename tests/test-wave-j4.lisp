;;;; Wave J4: End-to-end session wiring for Jewel Hybrid accents, etched
;;;; empty-desktop LILAC crest, springy Super-Workbench slide-down, Venetian
;;;; shade roll-up, Front Panel auto-hide glide, 180ms BSP tile-swap flash,
;;;; and 4,096-step 0 B idle GC gate.
(require :asdf)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)

(defpackage #:generix.wave-j4-tests
  (:use #:cl #:generix.test-helpers #:generix.protocol #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.windows
        #:generix.session #:generix.motion #:generix.icons #:generix.sound))
(in-package #:generix.wave-j4-tests)

(defvar *library* (namestring (truename "build/libhal_wlroots.so")))

(defun canvas-diff-count (a b)
  (let ((n (* (canvas-width a) (canvas-height a)))
        (sa (canvas-sap a))
        (sb (canvas-sap b))
        (diff 0))
    (dotimes (i n diff)
      (when (/= (sb-sys:sap-ref-32 sa (* 4 i))
                (sb-sys:sap-ref-32 sb (* 4 i)))
        (incf diff)))))

(defun step-n (session n)
  (dotimes (i n) (session-step session :timeout-ms 0)))

(defun run-tests ()
  (with-checks ("Wave J4: Session Wiring, Motion & Jewel Accents")
  ;; 1) ASDF core wiring check
  (run-check "generix.asd loads icons, sound, and motion packages directly"
    (and (find-package '#:generix.icons)
         (find-package '#:generix.sound)
         (find-package '#:generix.motion)
         (find-icon :lambda)
         (fboundp 'play-ui-sound)
         (fboundp 'motion-step-all)))

  ;; 2) Headless sound guard (silent + 0 B GC)
  (let ((generix.settings:*auto-save-config-p* nil))
    (sb-ext:gc :full t)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 512) (play-ui-sound :boot))
      (run-check "Headless play-ui-sound :boot is a strict 0 B no-op"
        (and (not (ui-sound-enabled-p))
             (zerop (- (sb-ext:get-bytes-consed) b0))))))

  (let* ((now-ms 1000)
         (*motion-now-fn* (lambda () now-ms))
         (session (make-workspace-session :library *library*
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720
                                          :initial-layout :bsp
                                          :launch-listener-p nil
                                          :launch-inspector-p nil)))
    (unwind-protect
         (let ((eng (session-engine session)))
           (setf (setting-value :ui-chrome-finish) :jewel-hybrid
                 (setting-value :ui-motion-profile) :spring)
           (step-n session 2)

           ;; 3) 2px Per-Activity Jewel Accent Strip & finish switching
           (run-check "Jewel Hybrid enables per-Activity jewel accent color for :DEV"
             (and (engine-chrome-jewel-p eng)
                  (= (engine-jewel-accent-rgba eng) (theme-jewel-color :dev))))

           (invoke-command 'switch-activity :web)
           (step-n session 2)
           (run-check "Switching Activity updates jewel accent strip color to :WEB"
             (= (engine-jewel-accent-rgba eng) (theme-jewel-color :web)))

           (setf (setting-value :ui-chrome-finish) :flat-motif)
           (step-n session 2)
           (run-check "Switching :ui-chrome-finish to :flat-motif disables jewel accent strip"
             (not (engine-chrome-jewel-p eng)))

           (setf (setting-value :ui-chrome-finish) :jewel-hybrid)
           (invoke-command 'switch-activity :dev)
           (step-n session 2)

           ;; 4) Etched empty-desktop LILAC crest + shortcut hints
           (let* ((bc (generix.session::%session-backdrop-canvas session))
                  (plain (make-rgba-canvas (canvas-width bc) (canvas-height bc))))
             (unwind-protect
                  (progn
                    (render-backdrop-canvas (active-theme) plain)
                    (run-check "Empty Activity etches LILAC crest and hints onto cached backdrop"
                      (and (eq t (generix.session::%session-backdrop-empty-p session))
                           (> (canvas-diff-count bc plain) 200)))
                    ;; Open a window -> crest clears cleanly
                    (let ((w1 (invoke-command 'open-shell nil)))
                      (step-n session 2)
                      (run-check "Opening a window clears the etched crest from the backdrop"
                        (and (null (generix.session::%session-backdrop-empty-p session))
                             (zerop (canvas-diff-count (generix.session::%session-backdrop-canvas session) plain))))
                      ;; Switch to empty :web -> etched crest reappears
                      (invoke-command 'switch-activity :web)
                      (step-n session 2)
                      (run-check "Switching to an empty Activity restores the etched crest"
                        (and (eq t (generix.session::%session-backdrop-empty-p session))
                             (> (canvas-diff-count (generix.session::%session-backdrop-canvas session) plain) 200)))
                      (invoke-command 'switch-activity :dev)
                      (step-n session 2)
                      (invoke-command 'close-window (window-entry w1))
                      (step-n session 2)))
               (destroy-rgba-canvas plain)))

           ;; 5) Springy Super-Workbench Slide-Down (Super+`)
           (let ((wb (generix.workbench:toggle-super-workbench nil)))
             (let* ((entry (window-entry wb))
                    (target-y (surface-entry-y entry))
                    (start-ry (surface-render-y entry))
                    (saw-overshoot nil))
               (run-check "Super-Workbench slide-down starts shifted above target Y"
                 (and (motion-active-p :workbench-slide)
                      (< start-ry target-y)))
               (loop repeat 15 do
                 (incf now-ms 20)
                 (session-step session :timeout-ms 0)
                 (when (> (surface-render-y entry) target-y)
                   (setf saw-overshoot t)))
               (run-check "Super-Workbench spring overshoots gently and settles exactly at target Y"
                 (and saw-overshoot
                      (not (motion-active-p :workbench-slide))
                      (= (surface-render-y entry) target-y)
                      (null (getf (surface-entry-ext entry) :render-y-offset))))
               ;; Stow cleanly
               (generix.workbench:toggle-super-workbench nil)
               (step-n session 2)
               (run-check "Stowing Super-Workbench cancels any active slide"
                 (not (motion-active-p :workbench-slide)))))

           ;; 6) Venetian-Blind Window Shade Roll-Up & Unroll
           (let* ((w1 (invoke-command 'open-shell nil))
                  (entry (window-entry w1)))
             (step-n session 2)
             (let ((full-h (surface-entry-height entry)))
               (invoke-command 'toggle-shade-window entry)
               (let ((shaded-h (surface-visible-height entry))
                     (mid-h nil))
                 (run-check "toggle-shade-window sets logical shade state immediately and starts Venetian motion"
                   (and (surface-shaded-p entry)
                        (< shaded-h full-h)
                        (motion-active-p :window-shade)))
                 (incf now-ms 60)
                 (session-step session :timeout-ms 0)
                 (setf mid-h (surface-render-height entry))
                 (incf now-ms 300)
                 (session-step session :timeout-ms 0)
                 (run-check "Venetian shade animates intermediate height and settles cleanly"
                   (and (> mid-h shaded-h)
                        (< mid-h full-h)
                        (not (motion-active-p :window-shade))
                        (= (surface-render-height entry) shaded-h)))
                 ;; Unshade
                 (invoke-command 'toggle-shade-window entry)
                 (incf now-ms 300)
                 (session-step session :timeout-ms 0)
                 (run-check "Unshading animates back to full height and clears animation state"
                   (and (not (surface-shaded-p entry))
                        (not (motion-active-p :window-shade))
                        (= (surface-render-height entry) full-h)))))

             ;; 7) 180ms BSP Tile-Swap Wireframe Flash
             (let ((w2 (invoke-command 'open-listener nil)))
               (step-n session 2)
               (invoke-command 'bsp-rotate-window 1)
               (let ((initial-rgba (engine-swap-flash-rgba eng))
                     (mid-rgba 0))
                 (incf now-ms 80)
                 (session-step session :timeout-ms 0)
                 (setf mid-rgba (engine-swap-flash-rgba eng))
                 (incf now-ms 200)
                 (session-step session :timeout-ms 0)
                 (run-check "BSP tile swap triggers 180ms wireframe flash that fades to 0"
                   (and (/= initial-rgba 0)
                        (/= mid-rgba 0)
                        (< (logand mid-rgba #xFF) (logand initial-rgba #xFF))
                        (zerop (engine-swap-flash-rgba eng))
                        (not (motion-active-p :bsp-swap-flash)))))
               (invoke-command 'close-window (window-entry w2)))
             (invoke-command 'close-window entry)
             (step-n session 2))

           ;; 8) Front Panel Auto-Hide Glide via generix.motion
           (let ((fp (session-front-panel session)))
             (setf (setting-value :front-panel-auto-hide) t)
             (hal-inject-pointer-motion (session-backend session) 200.0d0 100.0d0)
             (session-step session :timeout-ms 0)
             (let ((gliding (motion-active-p :front-panel-glide))
                   (mid-h 0))
               (incf now-ms 40)
               (session-step session :timeout-ms 0)
               (setf mid-h (generix.front-panel::dock-height fp))
               (incf now-ms 240)
               (session-step session :timeout-ms 0)
               (run-check "Front Panel auto-hide glides smoothly via generix.motion to 0px"
                 (and gliding
                      (> mid-h 0) (< mid-h 94)
                      (not (motion-active-p :front-panel-glide))
                      (zerop (generix.front-panel::dock-height fp)))))
             ;; Restore auto-hide off before idle gate
             (setf (setting-value :front-panel-auto-hide) nil)
             (incf now-ms 300)
             (step-n session 4))

           ;; 9) 4,096-step 0 B steady-state idle GC gate
           (motion-clear-all)
           (dolist (n (generix.notifications:list-notifications))
             (generix.notifications:dismiss-notification (generix.notifications:notification-id n)))
           (setf (generix.session::next-widget-poll session) most-positive-fixnum)
           (step-n session 64)
           (sb-ext:gc :full t)
           (sleep 0.05)
           (step-n session 4)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (dotimes (i 4096)
               (session-step session :timeout-ms 0))
             (let ((delta (- (sb-ext:get-bytes-consed) b0)))
               (run-check (format nil "4,096 idle session-step cycles with Wave J active allocate 0 B (~D B)" delta)
                 (zerop delta)))))
      (destroy-desktop-session session)))))

(run-tests)
