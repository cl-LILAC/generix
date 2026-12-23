;;;; Phase A Full-Desktop GPU Shader UI Benchmark, Visual Capture & Idle Gate
;;;;
;;;; Run from generix worktree:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;   XDG_CACHE_HOME="$PWD/build/test-home/.cache" \
;;;;   sbcl --noinform --non-interactive --load tests/bench-gpu-ui.lisp

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gpu-ui-bench
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:gpu #:generix.gpu-ui)
                    (#:shal #:generix.shader-hal)))
(in-package #:generix.gpu-ui-bench)

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 4)))

(defun capture-png (session path)
  (session-sync-workspace session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.01))
  (multiple-value-bind (p w h) (capture-session-png session path)
    (format t "~&Captured ~A (~Dx~D)~%" p w h)))

(defun bench-repaints (win eng n label)
  "Force N full-window repaints of WIN on ENG and report ms/frame, FPS, and bytes/frame."
  (dotimes (i 5)
    (setf (native-window-dirty-p win) t)
    (window-render-content win eng))
  (sb-ext:gc :full t)
  (let* ((b0 (sb-ext:get-bytes-consed))
         (t0 (get-internal-real-time)))
    (dotimes (i n)
      (setf (native-window-dirty-p win) t)
      (window-render-content win eng))
    (let* ((dt (/ (- (get-internal-real-time) t0)
                  (float internal-time-units-per-second 1.0d0)))
           (ms (* 1000.0d0 (/ dt n)))
           (fps (/ 1.0d0 (max 1.0d-9 (/ dt n))))
           (bytes-per-frame (round (- (sb-ext:get-bytes-consed) b0) n)))
      (format t "~&[BENCH] ~A: ~,3F ms/frame (~,1F FPS) | ~D B/frame~%"
              label ms fps bytes-per-frame)
      (values ms fps bytes-per-frame))))

(ensure-directories-exist "build/")
(with-temp-dir (home "gpu-ui-exp-" :in "build/")
  (let* ((wb:*notes-dir* (merge-pathnames "notes/" home))
         (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
         (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
         (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
         (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
         (wb::*workbench-pins-loaded-path* :unloaded)
         (wb:*switchyard-notes-provider* nil)
         (generix.switchyard-app::*next-poll* most-positive-fixnum))
    (ensure-directories-exist wb:*notes-dir*)
    (ensure-directories-exist wb:*notes-outbox-dir*)
    (ensure-fonts-loaded)
    (let* ((session (make-workspace-session
                     :library "build/libhal_wlroots.so"
                     :headless-p t :nested-p nil :width 1280 :height 800
                     :launch-listener-p nil :launch-inspector-p nil))
           (eng (session-engine session))
           (be (session-backend session)))
      (unwind-protect
           (progn
             (format t "~&Tier 0 shader=~S | Tier 0 UI batch=~S | Desired mode (when enabled)=~S~%"
                     (shal:hal-shader-supported-p be)
                     (shal:hal-shader-ui-batch-p be)
                     (let ((gpu:*gpu-ui-enabled-p* t)) (gpu:gpu-ui-desired-mode be)))
             (pump session 6)
             ;; Open full Super-Workbench & load lisp/gpu-ui.lisp into the code editor
             (let* ((win (invoke-command 'open-workbench nil))
                    (app (and win (native-window-app win))))
               (pump session 6)
               (let* ((ed-view (labels ((walk (n)
                                          (cond
                                            ((null n) nil)
                                            ((typep n 'wb::ui-code-view) n)
                                            ((typep n 'ui-container)
                                             (loop for k in (ui-children n) thereis (walk k))))))
                                 (walk (ui-app-root app))))
                      (buf (and ed-view (wb:code-buffer ed-view))))
                 (when buf
                   (ed:buffer-replace-text buf (uiop:read-file-string "lisp/gpu-ui.lisp"))))
               (pump session 4)

               ;; --- 1. Full Desktop (:litho-stone) CPU vs Tier 0 Shared-Context GPU ---
               (switch-theme :litho-stone)
               (setf (setting-value :gpu-ui :by :test) nil)
               (pump session 4)
               (capture-png session "build/exp-gpu-ui-litho-cpu.png")

               ;; Live hot-switch to Tier 0 Shared-Context GPU Shader UI via setting!
               (setf (setting-value :gpu-ui :by :test) t)
               (pump session 4)
               (capture-png session "build/exp-gpu-ui-litho-gpu.png")
               (format t "~&[GPU-UI :litho-stone] win-mode=~S fp-mode=~S top-mode=~S stats=~S~%"
                       (generix.windows::%native-window-gpu-mode win)
                       (gpu:gpu-ui-overlay-mode (generix.session::%session-front-panel-canvas session))
                       (gpu:gpu-ui-overlay-mode (session-top-bar-canvas session))
                       (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win)))

               ;; --- 2. Full Desktop (:motif-crimson) Tier 0 Shared-Context GPU ---
               (switch-theme :motif-crimson)
               (pump session 4)
               (capture-png session "build/exp-gpu-ui-motif-gpu.png")
               (format t "~&[GPU-UI :motif-crimson] win-mode=~S stats=~S~%"
                       (generix.windows::%native-window-gpu-mode win)
                       (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win)))

               ;; --- 3. Settings Studio view (showing new GPU Shader UI toggle row!) ---
               (switch-theme :litho-stone)
               (wb:select-mode app :settings)
               (pump session 4)
               (capture-png session "build/exp-gpu-ui-settings-gpu.png")

               ;; Switch back to :code for head-to-head benchmarks
               (wb:select-mode app :code)
               (pump session 4)

               ;; --- 4. Head-to-Head 100-Frame Benchmarks (1x, 2x HiDPI, --minimal) ---
               (switch-theme :litho-stone)
               (setf (setting-value :gpu-ui :by :test) nil)
               (window-render-content win eng)
               (multiple-value-bind (cpu-ms cpu-fps cpu-b)
                   (bench-repaints win eng 100 "CPU RGBA-CANVAS (:litho-stone 1280x800)")
                 (setf (setting-value :gpu-ui :by :test) t)
                 (window-render-content win eng)
                 (multiple-value-bind (gpu-ms gpu-fps gpu-b)
                     (bench-repaints win eng 100 "GPU Tier0 Shared-Context (:litho-stone 1280x800)")
                   (declare (ignore cpu-fps gpu-fps cpu-b gpu-b))
                   (format t "~&[SPEEDUP :litho-stone 1x] ~,2Fx faster (~,3F ms -> ~,3F ms) | stats=~S~%"
                           (/ cpu-ms (max 0.001d0 gpu-ms)) cpu-ms gpu-ms
                           (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win)))))

               (switch-theme :motif-crimson)
               (setf (setting-value :gpu-ui :by :test) nil)
               (window-render-content win eng)
               (multiple-value-bind (cpu-ms cpu-fps cpu-b)
                   (bench-repaints win eng 100 "CPU RGBA-CANVAS (:motif-crimson 1280x800)")
                 (setf (setting-value :gpu-ui :by :test) t)
                 (window-render-content win eng)
                 (multiple-value-bind (gpu-ms gpu-fps gpu-b)
                     (bench-repaints win eng 100 "GPU Tier0 Shared-Context (:motif-crimson 1280x800)")
                   (declare (ignore cpu-fps gpu-fps cpu-b gpu-b))
                   (format t "~&[SPEEDUP :motif-crimson 1x] ~,2Fx faster (~,3F ms -> ~,3F ms) | stats=~S~%"
                           (/ cpu-ms (max 0.001d0 gpu-ms)) cpu-ms gpu-ms
                           (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win)))))

               ;; 2.0x HiDPI (2560x1600 physical)
               (let* ((outputs (engine-outputs eng))
                      (o0 (svref outputs 0))
                      (orig-sfp (output-entry-scale-fp o0)))
                 (unwind-protect
                      (progn
                        (setf (output-entry-scale-fp o0) 131072)
                        (setf (setting-value :gpu-ui :by :test) nil)
                        (window-render-content win eng)
                        (multiple-value-bind (cpu-ms cpu-fps cpu-b)
                            (bench-repaints win eng 100 "CPU RGBA-CANVAS (:motif-crimson 2x HiDPI 2560x1600)")
                          (setf (setting-value :gpu-ui :by :test) t)
                          (window-render-content win eng)
                          (multiple-value-bind (gpu-ms gpu-fps gpu-b)
                              (bench-repaints win eng 100 "GPU Tier0 Shared-Context (:motif-crimson 2x HiDPI 2560x1600)")
                            (declare (ignore cpu-fps gpu-fps cpu-b gpu-b))
                            (format t "~&[SPEEDUP :motif-crimson 2x HiDPI] ~,2Fx faster (~,3F ms -> ~,3F ms) | stats=~S~%"
                                    (/ cpu-ms (max 0.001d0 gpu-ms)) cpu-ms gpu-ms
                                    (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win))))))
                   (setf (output-entry-scale-fp o0) orig-sfp)))

               ;; --minimal ultra-lean flat shader + 512px atlas
               (let ((generix.theme:*minimal-session-p* t))
                 (setf (setting-value :gpu-ui :by :test) t)
                 (window-render-content win eng)
                 (bench-repaints win eng 100 "GPU Tier0 Shared-Context (--minimal flat shader, 512px atlas)")
                 (format t "~&[GPU-UI --minimal] stats=~S~%"
                         (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win))))

               ;; --- 5. 4,096-step 0 B Steady-State Idle Gate under Full Tier 0 GPU UI ---
               (switch-theme :litho-stone)
               (setf (setting-value :gpu-ui :by :test) t)
               (pump session 6)
               (generix.notifications:dismiss-notification :all)
               (setf (generix.session::next-widget-poll session) most-positive-fixnum)
               (let ((fp (session-front-panel session)))
                 (when fp
                   (setf (generix.front-panel::lambda-pulse-until fp) 0)
                   (generix.front-panel::update-lambda-led fp)))
               (dotimes (i 60) (session-step session :timeout-ms 0))
               (sb-ext:gc :full t)
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (session-step session :timeout-ms 0))
                 (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                   (format t "~&[IDLE GATE] 4096 idle steps under full Tier 0 GPU UI: ~D bytes consed~%" delta)
                   (assert (zerop delta) () "Expected 0 B steady-state idle consing under GPU UI, got ~D" delta)))
               (setf (setting-value :gpu-ui :by :test) nil)))
        (destroy-desktop-session session)
        (gpu:gpu-ui-shutdown)))))
(format t "~&ALL BENCHMARKS & VISUAL CAPTURES COMPLETE!~%")
