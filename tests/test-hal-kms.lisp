;;;; tests/test-hal-kms.lisp — Phase B Direct Bare-Metal KMS Backend Verification
;;;;
;;;; Verifies build/libhal_kms.so (DRM/KMS + GBM + EGL/GLES2/3 + libseat + libinput +
;;;; libxkbcommon) in headless surfaceless EGL mode with ZERO Wayland and ZERO wlroots:
;;;;   1. Zero Wayland / zero wlroots dynamic linkage (ldd check)
;;;;   2. DEFAULT-HAL-LIBRARY resolution & exported docstring
;;;;   3. Full Generix workspace boot (Super-Workbench + Front Panel + Top Bar) on libhal_kms.so
;;;;   4. Tier 0 shared-context GLES capabilities (HAL-SHADER-SUPPORTED-P, GPU-UI-TIER0-AVAILABLE-P)
;;;;   5. Output probe / config, input policy getters/setters, clipboard text+binary, synthetic input
;;;;   6. Visual PNG captures for CPU canvas, GPU-UI Litho + Phase A.2 materials, and
;;;;      GPU-UI Motif Crimson + Tier 0 :AURORA-WAVE backdrop shader
;;;;   7. 100-frame full-window repaint benchmark
;;;;   8. Strict 0 B steady-state idle gate (4,096 session-step iterations under :GPU-UI T)

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-hal-kms
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme
        #:generix.settings #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:gpu #:generix.gpu-ui)
                    (#:shal #:generix.shader-hal)))
(in-package #:generix.test-hal-kms)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 4)))

(defun software-gl-p ()
  "True when Mesa has to rasterize on the CPU: there is no DRM render node, or the
environment forces software rendering. Frame-time bounds meant for a GPU do not hold then."
  (or (null (directory "/dev/dri/renderD*"))
      (equal (sb-posix:getenv "LIBGL_ALWAYS_SOFTWARE") "1")))

(defun run-shell-stdout (program args)
  (with-output-to-string (s)
    (sb-ext:run-program program args :search t :output s :error nil)))

(defun png-has-color-variance-p (session path)
  "Capture SESSION to PATH and verify non-trivial RGBA content (not blank/flat)."
  (let* ((be (session-backend session))
         (eng (session-engine session)))
    (multiple-value-bind (buf w h) (backend-capture-rgba be (engine-output-id eng))
      (when (and buf (plusp w) (plusp h))
        (capture-session-png session path)
        (let ((min-lum 255) (max-lum 0) (non-black 0))
          (loop for y from 0 below h by 8 do
            (loop for x from 0 below w by 8 do
              (let* ((off (* 4 (+ x (* y w))))
                     (r (aref buf off))
                     (g (aref buf (+ off 1)))
                     (b (aref buf (+ off 2)))
                     (lum (ash (+ r g g b) -2)))
                (when (> lum 8) (incf non-black))
                (when (< lum min-lum) (setf min-lum lum))
                (when (> lum max-lum) (setf max-lum lum)))))
          (values (and (> non-black 100) (> (- max-lum min-lum) 30))
                  w h min-lum max-lum non-black))))))

(format t "~&=== Generix Phase B Direct KMS Backend (build/libhal_kms.so) Tests ===~%")

;; 1. Zero Wayland / zero wlroots linkage check
(let* ((ldd-out (run-shell-stdout "ldd" '("build/libhal_kms.so")))
       (has-wayland (or (search "wayland" ldd-out :test #'char-equal)
                        (search "wlroots" ldd-out :test #'char-equal))))
  (check (and (plusp (length ldd-out)) (not has-wayland))
         "build/libhal_kms.so links ZERO libwayland / libwlroots libraries"))

;; 2. DEFAULT-HAL-LIBRARY helper + docstring check
(check (and (stringp (documentation 'default-hal-library 'function))
            (plusp (length (documentation 'default-hal-library 'function))))
       "DEFAULT-HAL-LIBRARY carries a non-empty docstring")
(check (string= "build/libhal_kms.so" (default-hal-library :kms))
       "default-hal-library :kms -> build/libhal_kms.so")
(check (string= "build/libhal_wlroots.so" (default-hal-library :wlroots))
       "default-hal-library :wlroots -> build/libhal_wlroots.so")

;; 3. Boot full Generix workspace on build/libhal_kms.so (headless surfaceless EGL)
(ensure-directories-exist "build/")
(with-temp-dir (home "hal-kms-test-" :in "build/")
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
    (let ((session (make-workspace-session :backend :kms
                                           :nested-p nil
                                           :headless-p t
                                           :width 1280 :height 800
                                           :launch-listener-p nil
                                           :launch-inspector-p nil)))
      (unwind-protect
           (let* ((backend (session-backend session))
                  (eng (session-engine session)))
             (check (string= "kms-headless" (backend-display-name backend))
                    "Display name is kms-headless (got ~S)" (backend-display-name backend))
             (check (string= "" (backend-xwayland-display backend))
                    "XWayland display is empty on pure KMS backend (got ~S)"
                    (backend-xwayland-display backend))
             (check (engine-output-ready-p eng)
                    "Primary output ready (~Dx~D)"
                    (engine-output-width eng) (engine-output-height eng))
             (check (and (= 1280 (engine-output-width eng))
                         (= 800 (engine-output-height eng)))
                    "Output geometry matches 1280x800")

             ;; 4. Shared-context Tier 0 GLES shader + GPU-UI capabilities
             (check (shal:hal-shader-supported-p backend)
                    "Tier 0 GLES shader pipeline supported on libhal_kms.so (GLES ~D)"
                    (shal:hal-shader-gles-version backend))
             (check (gpu:gpu-ui-tier0-available-p backend)
                    "Tier 0 shared-context GPU-UI instanced batcher supported on libhal_kms.so")

             ;; 5. Output probe, input policies, clipboard, synthetic input
             (let* ((heads (backend-probe-outputs backend))
                    (probed (first heads)))
               (check (and probed
                           (string= "KMS-HEADLESS-1" (getf probed :name))
                           (>= (length (getf probed :modes)) 3))
                      "backend-probe-outputs reports KMS-HEADLESS-1 with >=3 modes (got ~S)"
                      (and probed (getf probed :name))))

             (check (and (zerop (backend-set-touchpad-tap backend 0))
                         (= 0 (backend-get-touchpad-tap backend))
                         (zerop (backend-set-touchpad-tap backend 1))
                         (= 1 (backend-get-touchpad-tap backend)))
                    "Touchpad tap policy round-trip works")
             (check (and (zerop (backend-set-pointer-accel-speed backend 0.35d0))
                         (< (abs (- (backend-get-pointer-accel-speed backend) 0.35d0)) 1d-4))
                    "Pointer accel speed round-trip works")
             (check (and (zerop (backend-set-keyboard-repeat backend 40 220))
                         (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
                           (and (= rate 40) (= delay 220))))
                    "Keyboard repeat policy round-trip works")

             ;; Clipboard text + binary MIME round-trip
             (let ((txt "Generix Phase B KMS Clipboard Roundtrip 42"))
               (check (= (length txt) (backend-clipboard-set backend txt))
                      "Clipboard set-text succeeds")
               (check (string= txt (backend-clipboard-get backend))
                      "Clipboard get-text matches"))
             (let* ((payload (make-array 16 :element-type '(unsigned-byte 8)
                                            :initial-contents '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)))
                    (n (backend-clipboard-set-data backend "application/x-generix-test" payload))
                    (got (backend-clipboard-get-data backend "application/x-generix-test")))
               (check (and (= n 16) got (= (length got) 16) (equalp payload got))
                      "Clipboard binary MIME round-trip works"))

             ;; Synthetic pointer injection
             (hal-inject-pointer-motion backend 420.0f0 310.0f0)
             (pump session 3)
             (check (and (< (abs (- (engine-pointer-x eng) 420.0f0)) 1.0f0)
                         (< (abs (- (engine-pointer-y eng) 310.0f0)) 1.0f0))
                    "Synthetic pointer motion updates engine pointer (got ~,1F, ~,1F)"
                    (engine-pointer-x eng) (engine-pointer-y eng))

             ;; Open Super-Workbench so we render a rich real desktop
             (let* ((wb-win (invoke-command 'open-workbench nil))
                    (wb-app (and wb-win (native-window-app wb-win))))
               (pump session 6)
               (check (and wb-win (native-window-live-p wb-win))
                      "Super-Workbench opens cleanly on libhal_kms.so")
               (when wb-app (wb:select-mode wb-app :code))
               (pump session 4)

               ;; 6a. Visual capture: Classic CPU canvas path (:gpu-ui nil, :litho-stone)
               (switch-theme :litho-stone)
               (setf (setting-value :gpu-ui) nil)
               (pump session 6)
               (multiple-value-bind (ok w h mn mx nb)
                   (png-has-color-variance-p session "build/kms-cpu-desktop.png")
                 (check ok "Captured CPU desktop PNG (~Dx~D, lum ~D..~D, lit ~D)" w h mn mx nb))

               ;; 6b. Visual capture: Tier 0 GPU-UI + Phase A.2 Litho archival paper materials
               (invoke-command 'generix.session:toggle-gpu-ui)
               (setf (setting-value :gpu-ui-materials) :rich)
               (pump session 8)
               (check (eq :tier0-shared (generix.windows::%native-window-gpu-mode wb-win))
                      "Workbench active GPU-UI mode on libhal_kms.so is :TIER0-SHARED (got ~S)"
                      (generix.windows::%native-window-gpu-mode wb-win))
               (check (eq :tier0-shared
                          (gpu:gpu-ui-overlay-mode (generix.session::%session-front-panel-canvas session)))
                      "Front Panel active GPU-UI mode on libhal_kms.so is :TIER0-SHARED")
               (check (eq :tier0-shared
                          (gpu:gpu-ui-overlay-mode (session-top-bar-canvas session)))
                      "Top Bar active GPU-UI mode on libhal_kms.so is :TIER0-SHARED")
               (multiple-value-bind (ok w h mn mx nb)
                   (png-has-color-variance-p session "build/kms-gpu-ui-litho.png")
                 (check ok "Captured GPU-UI Litho PNG (~Dx~D, lum ~D..~D, lit ~D)" w h mn mx nb))

               ;; 6c. Visual capture: Tier 0 GPU-UI Motif Crimson + Tier 0 :AURORA-WAVE backdrop shader
               (switch-theme :motif-crimson)
               (setf (setting-value :backdrop-shader) :aurora-wave
                     (setting-value :gpu-ui-materials) :rich)
               (pump session 8)
               (multiple-value-bind (ok w h mn mx nb)
                   (png-has-color-variance-p session "build/kms-gpu-ui-motif-aurora.png")
                 (check ok "Captured GPU-UI Motif+Aurora PNG (~Dx~D, lum ~D..~D, lit ~D)" w h mn mx nb))

               ;; 6d. HiDPI 2x Scaling, 90-deg Rotation (transform=1), and Live Mode Resize
               (setf (setting-value :backdrop-shader) nil)
               (switch-theme :litho-stone)
               (let ((oid (engine-output-id eng)))
                 ;; Apply 2.0x HiDPI scaling on 1280x800 physical display -> 640x400 logical
                 (check (backend-apply-output-config
                         backend
                         (list (list :id oid :x 0 :y 0 :width 1280 :height 800
                                     :refresh-mhz 60000 :scale 2.0f0 :transform 0 :enabled t)))
                        "backend-apply-output-config 2.0x HiDPI succeeded")
                 (pump session 8)
                 (let* ((oe (find oid (generix.tier1::engine-outputs eng) :key #'generix.tier1::output-entry-id))
                        (sc (output-scale-factor oe)))
                   (check (and (= 640 (engine-output-width eng))
                               (= 400 (engine-output-height eng))
                               (< (abs (- sc 2.0f0)) 0.01f0))
                          "2.0x HiDPI reports logical 640x400 @ 2.0x (got ~Dx~D @ ~,2Fx)"
                          (engine-output-width eng) (engine-output-height eng) sc))
                 (multiple-value-bind (ok w h mn mx nb)
                     (png-has-color-variance-p session "build/kms-gpu-ui-hidpi-2x.png")
                   (check (and ok (= w 1280) (= h 800))
                          "2.0x HiDPI capture keeps native 1280x800 physical pixels (~Dx~D, lum ~D..~D, lit ~D)"
                          w h mn mx nb))

                 ;; Apply 90-degree rotation (transform=1) -> logical dims swap to 800x1280
                 (check (backend-apply-output-config
                         backend
                         (list (list :id oid :x 0 :y 0 :width 1280 :height 800
                                     :refresh-mhz 60000 :scale 1.0f0 :transform 1 :enabled t)))
                        "backend-apply-output-config transform=1 (90-deg) succeeded")
                 (pump session 6)
                 (check (and (= 800 (engine-output-width eng))
                             (= 1280 (engine-output-height eng)))
                        "90-deg rotation swaps logical dims to 800x1280 (got ~Dx~D)"
                        (engine-output-width eng) (engine-output-height eng))

                 ;; Live mode switch to 1024x640 -> physical FBO recreated at 1024x640
                 (check (backend-apply-output-config
                         backend
                         (list (list :id oid :x 0 :y 0 :width 1024 :height 640
                                     :refresh-mhz 60000 :scale 1.0f0 :transform 0 :enabled t)))
                        "backend-apply-output-config live resize 1024x640 succeeded")
                 (pump session 6)
                 (multiple-value-bind (buf w h) (backend-capture-rgba backend oid)
                   (check (and buf (= w 1024) (= h 640)
                               (= 1024 (engine-output-width eng))
                               (= 640 (engine-output-height eng)))
                          "Live mode-switch resized physical FBO & logical output to 1024x640 (got ~Dx~D)"
                          w h))

                 ;; Restore 1280x800 @ 1.0x
                 (backend-apply-output-config
                  backend
                  (list (list :id oid :x 0 :y 0 :width 1280 :height 800
                              :refresh-mhz 60000 :scale 1.0f0 :transform 0 :enabled t)))
                 (pump session 6)

                 ;; 6e. Hardware DPMS display power control (blank & wake round-trip)
                 (check (eq t (backend-get-output-power backend oid))
                        "Output DPMS power starts ON")
                 (check (and (backend-set-output-power backend oid nil)
                             (null (backend-get-output-power backend oid)))
                        "backend-set-output-power blanks display (DPMS OFF)")
                 (check (and (backend-set-output-power backend oid t)
                             (eq t (backend-get-output-power backend oid)))
                        "backend-set-output-power wakes display (DPMS ON)")
                 (check (and (stringp (documentation 'generix.session:blank-displays 'function))
                             (stringp (documentation 'generix.session:wake-displays 'function)))
                        "blank-displays and wake-displays carry non-empty docstrings")
                 (pump session 4)

                 ;; 6f. Tier 0 GPU-UI ping-pong double buffering (no mid-flush clear flicker)
                 ;;     + AI Quota radial rings rendered visibly on GPU-UI target
                 (let* ((rt (generix.gpu-ui::%ensure-hal-ui-runtime backend))
                        (pipe (and rt (generix.gpu-ui::hur-pipe-full rt)))
                        (t0-tex (generix.shader-hal:hal-shader-target-create backend 256 128)))
                   (unwind-protect
                        (when (and pipe (plusp pipe) (plusp t0-tex))
                          (flet ((present-target ()
                                   (let* ((fb (backend-begin-frame backend oid))
                                          (off (generix.hal:backend-fbuf-off-ops backend)))
                                     (generix.hal:frame-buffer-emit-clear fb off #x080808FF)
                                     (generix.hal:frame-buffer-emit-textured-quad
                                      fb off t0-tex 0.0f0 0.0f0 256.0f0 128.0f0)
                                     (backend-commit-frame backend fb))
                                   (sleep 0.05)
                                   (backend-capture-rgba backend oid)))
                            ;; Frame 1: clear to bright crimson & SWAP -> front texture becomes crimson
                            (generix.shader-hal:hal-shader-draw-ui-batch
                             backend pipe t0-tex 0 (sb-sys:int-sap 0) 0
                             :clear-p t :swap-p t :cr 0.90f0 :cg 0.12f0 :cb 0.12f0 :ca 1.0f0)
                            (multiple-value-bind (b1 w1 h1) (present-target)
                              (declare (ignore h1))
                              (let* ((p (* 4 (+ 64 (* 64 w1))))
                                     (r (aref b1 p)) (g (aref b1 (+ p 1))) (bl (aref b1 (+ p 2))))
                                (check (and (> r 200) (< g 60) (< bl 60))
                                       "Ping-pong Frame 1 swapped crimson to scanout RGB=(~D,~D,~D)" r g bl)))
                            ;; Frame 2 Batch 1: clear BACK buffer to black with swap-p NIL
                            ;; Scanout MUST still show Frame 1's crimson (zero mid-flush black flicker!)
                            (generix.shader-hal:hal-shader-draw-ui-batch
                             backend pipe t0-tex 0 (sb-sys:int-sap 0) 0
                             :clear-p t :swap-p nil :cr 0.0f0 :cg 0.0f0 :cb 0.0f0 :ca 1.0f0)
                            (multiple-value-bind (b-mid w-mid h-mid) (present-target)
                              (declare (ignore h-mid))
                              (let* ((p (* 4 (+ 64 (* 64 w-mid))))
                                     (r (aref b-mid p)) (g (aref b-mid (+ p 1))) (bl (aref b-mid (+ p 2))))
                                (check (and (> r 200) (< g 60) (< bl 60))
                                       "Ping-pong mid-flush scanout preserves Frame 1 crimson (no black flicker) RGB=(~D,~D,~D)"
                                       r g bl)))
                            ;; Frame 2 Batch 2: clear BACK buffer to bright emerald & SWAP -> now scanout turns emerald
                            (generix.shader-hal:hal-shader-draw-ui-batch
                             backend pipe t0-tex 0 (sb-sys:int-sap 0) 0
                             :clear-p t :swap-p t :cr 0.12f0 :cg 0.88f0 :cb 0.24f0 :ca 1.0f0)
                            (multiple-value-bind (b2 w2 h2) (present-target)
                              (declare (ignore h2))
                              (let* ((p (* 4 (+ 64 (* 64 w2))))
                                     (r (aref b2 p)) (g (aref b2 (+ p 1))) (bl (aref b2 (+ p 2))))
                                (check (and (< r 60) (> g 190) (< bl 90))
                                       "Ping-pong Frame 2 swapped emerald to scanout RGB=(~D,~D,~D)" r g bl)))
                            ;; AI Quota radial rings via GPU-UI display list flush to KMS target
                            (let ((qcanv (make-rgba-canvas 256 128))
                                  (qdl (gpu:make-gpu-display-list :capacity 256)))
                              (unwind-protect
                                   (progn
                                     (generix.canvas::attach-canvas-gpu-dl qcanv qdl)
                                     (canvas-fill-rect qcanv 0 0 256 128 #x101018FF)
                                     (generix.ai-quota::render-quota-bar-rings qcanv 4 8 150 48 (active-theme))
                                     (gpu:gpu-dl-flush-to-hal qdl backend t0-tex :clear-p t)
                                     (multiple-value-bind (bq wq hq) (present-target)
                                       (declare (ignore hq))
                                       (let ((non-bg 0))
                                         (loop for py from 10 below 54 do
                                           (loop for px from 8 below 150 do
                                             (let* ((p (* 4 (+ px (* py wq))))
                                                    (r (aref bq p))
                                                    (g (aref bq (+ p 1)))
                                                    (bl (aref bq (+ p 2))))
                                               (when (or (> (abs (- r #x10)) 25)
                                                         (> (abs (- g #x10)) 25)
                                                         (> (abs (- bl #x18)) 25))
                                                 (incf non-bg)))))
                                         (check (> non-bg 400)
                                                "AI Quota radial rings visibly render on KMS GPU-UI target (non-bg px=~D)"
                                                non-bg))))
                                (generix.canvas::attach-canvas-gpu-dl qcanv nil)
                                (gpu:gpu-dl-destroy qdl)
                                (destroy-rgba-canvas qcanv)))))
                     (when (plusp t0-tex)
                       (backend-destroy-texture backend t0-tex))))

                 ;; 6g. Whole-Output KMS Display Emulation (Light/Rich/Ultra across CRT, LCD, Dot-Matrix, E-Ink)
                 ;;     + CRT Curvature inverse pointer warp + bounded decay tail -> 0 Hz idle
                 (check (generix.shader-hal:hal-display-filter-supported-p backend)
                        "libhal_kms.so exports whole-output display emulation post-process")
                 (switch-theme :motif-crimson)
                 (pump session 4)
                 (multiple-value-bind (base-buf bw bh) (backend-capture-rgba backend oid)
                   (flet ((diff-vs-base (preset quality png-path)
                            (setf (setting-value :display-quality :by :test) quality)
                            (generix.display-emulation:apply-display-preset preset :by :test)
                            (pump session 4)
                            (sleep 0.06)
                            (multiple-value-bind (buf w h) (backend-capture-rgba backend oid)
                              (when (and png-path buf)
                                (generix.image:write-rgba-png png-path buf w h))
                              (let ((changed 0) (r-sum 0) (g-sum 0) (b-sum 0) (n 0))
                                (loop for y from 20 below (min h bh (- h 20)) by 4 do
                                  (loop for x from 20 below (min w bw (- w 20)) by 4 do
                                    (let* ((p (* 4 (+ x (* y w))))
                                           (r0 (aref base-buf p)) (g0 (aref base-buf (+ p 1))) (b0 (aref base-buf (+ p 2)))
                                           (r1 (aref buf p))      (g1 (aref buf (+ p 1)))      (b1 (aref buf (+ p 2))))
                                      (incf n)
                                      (incf r-sum r1) (incf g-sum g1) (incf b-sum b1)
                                      (when (> (+ (abs (- r1 r0)) (abs (- g1 g0)) (abs (- b1 b0))) 15)
                                        (incf changed)))))
                                (values changed (floor r-sum (max 1 n))
                                        (floor g-sum (max 1 n)) (floor b-sum (max 1 n)))))))
                     (multiple-value-bind (ch r g b) (diff-vs-base :sony-pvm :ultra "build/kms-disp-pvm-ultra.png")
                       (check (> ch 2000)
                              "KMS Sony PVM (:ultra multi-pass CRT) transforms ~D sampled px (avg RGB=~D,~D,~D)"
                              ch r g b))
                     (multiple-value-bind (ch r g b) (diff-vs-base :casio-lcd :light "build/kms-disp-casio-light.png")
                       (check (and (> ch 4000) (>= g b))
                              "KMS Casio LCD (:light GLES2) transforms ~D sampled px with olive tint (avg RGB=~D,~D,~D)"
                              ch r g b))
                     (multiple-value-bind (ch r g b) (diff-vs-base :amber-plasma :ultra "build/kms-disp-amber-ultra.png")
                       (check (and (> ch 4000) (> r b))
                              "KMS Amber Plasma (:ultra dot-matrix) transforms ~D sampled px with amber glow (avg RGB=~D,~D,~D)"
                              ch r g b))
                     (multiple-value-bind (ch r g b) (diff-vs-base :vfd-cyan :ultra "build/kms-disp-vfd-ultra.png")
                       (check (and (> ch 4000) (> g r) (> b r))
                              "KMS VFD Cyan (:ultra dot-matrix) transforms ~D sampled px with cyan glow (avg RGB=~D,~D,~D)"
                              ch r g b))
                     (multiple-value-bind (ch r g b) (diff-vs-base :eink-carta :light "build/kms-disp-eink-light.png")
                       (check (> ch 4000)
                              "KMS E-Ink Carta (:light paper matrix) transforms ~D sampled px (avg RGB=~D,~D,~D)"
                              ch r g b))
                     ;; Curvature inverse pointer warp verification
                     (setf (setting-value :display-quality :by :test) :rich)
                     (generix.display-emulation:apply-display-preset :sony-pvm :by :test)
                     (setf (setting-value :display-curvature :by :test) 6.0f0)
                     (pump session 2)
                     (hal-inject-pointer-motion backend 120.0f0 100.0f0)
                     (pump session 4)
                     (let ((wx (engine-pointer-x eng))
                           (wy (engine-pointer-y eng)))
                       (check (and (< wx 112.0f0) (< wy 94.0f0))
                              "CRT curvature 6% inverse-warps corner pointer (120,100 -> ~,1F,~,1F) for 1:1 hit-testing"
                              wx wy))
                     ;; Bounded decay tail -> 0 Hz / 0 commits / 0 B idle in Ultra persistence mode!
                     (setf (setting-value :display-curvature :by :test) 0.0f0
                           (setting-value :display-quality :by :test) :ultra
                           (setting-value :display-persistence :by :test) 60)
                     (pump session 4)
                     (sleep 0.45) ;; allow 360ms bounded decay tail to settle completely
                     (let ((c-tail (backend-commit-count backend)))
                       (dotimes (i 512) (session-step session :timeout-ms 0))
                       (check (= c-tail (backend-commit-count backend))
                              "Ultra persistence bounded decay tail settles cleanly to 0 commits idle"))
                     ;; Restore :off bypass
                     (generix.display-emulation:apply-display-preset :off :by :test)
                     (pump session 4))))

               ;; 7. 100-frame repaint benchmark on libhal_kms.so (GPU-UI :litho-stone)
               (setf (setting-value :backdrop-shader) nil)
               (switch-theme :litho-stone)
               (pump session 4)
               (let ((t0 (get-internal-real-time)))
                 (dotimes (i 100)
                   (native-window-sync wb-win eng :force t))
                 (let ((ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                          (float internal-time-units-per-second 1.0d0)))))
                   (format t "  [BENCH] libhal_kms.so GPU-UI :litho-stone 100 repaints: ~,2F ms (~,3F ms/frame)~%"
                           ms (/ ms 100.0d0))
                   ;; The bound is a GPU budget. A CPU rasterizer misses it by design, and
                   ;; by an amount that depends on the core count, so it is only reported.
                   (if (software-gl-p)
                       (format t "  [INFO] Software GL (no DRM render node): the 5 ms/frame GPU bound is not checked~%")
                       (check (< (/ ms 100.0d0) 5.0d0)
                              "libhal_kms.so GPU-UI 1x repaint well under 5 ms/frame"))))

               ;; 8. Strict 0 B steady-state idle gate (4,096 session-step iterations under :GPU-UI T)
               ;; Settle springs, notifications, hover-dwell timers, lambda pulse, and widget poll timer first.
               (generix.motion:motion-clear-all)
               (generix.notifications:dismiss-notification :all)
               (generix.litho-overlays:dismiss-hover-peek)
               (generix.litho-overlays:hide-ui-tooltip)
               (setf (generix.session::next-widget-poll session) most-positive-fixnum
                     generix.ai-quota::*next-check* most-positive-fixnum)
               (loop repeat 80
                     while (engine-window-springs-active-p eng)
                     do (session-step session :timeout-ms 8))
               (dotimes (i 16)
                 (session-step session :timeout-ms 0))
               (sleep 0.1)
               (sb-ext:gc :full t)
               ;; Clear any GC Lambda LED pulse triggered by our explicit test GC.
               (let ((fp (session-front-panel session)))
                 (when fp
                   (setf (generix.front-panel::lambda-pulse-until fp) 0)
                   (generix.front-panel::update-lambda-led fp)))
               (dotimes (i 2)
                 (session-step session :timeout-ms 0))
               ;; The commit counter is read before the byte baseline so that its own
               ;; allocation is not charged to the idle loop, and both readings are exact.
               (let* ((c0 (backend-commit-count backend))
                      (b0 (settled-heap-bytes)))
                 (dotimes (i 4096)
                   (session-step session :timeout-ms 0))
                 (let* ((consed (- (settled-heap-bytes) b0))
                        (commits (- (backend-commit-count backend) c0)))
                   (check (zerop consed)
                          "Strict 0 B idle gate across 4,096 steps on libhal_kms.so (consed=~D B)"
                          consed)
                   (check (zerop commits)
                          "Zero redundant frame commits while idle on libhal_kms.so (commits=~D)"
                          commits)))))
        (destroy-desktop-session session)
        (gpu:gpu-ui-shutdown)))))

;; 9. Multi-monitor rendering test (2 headless KMS outputs, single shared frame buffer)
(sb-posix:setenv "GENERIX_KMS_HEADLESS_OUTPUTS" "2" 1)
(let ((mm-session nil))
  (unwind-protect
       (progn
         (setf mm-session (make-workspace-session :backend :kms
                                                  :nested-p nil
                                                  :headless-p t
                                                  :width 640 :height 400
                                                  :launch-listener-p nil
                                                  :launch-inspector-p nil))
         (pump mm-session 8)
         ;; This second session loaded libhal_kms.so again, which may map it at a new
         ;; address. Every cached shader entry point has to come from this load.
         (let ((be (session-backend mm-session)))
           (shal:hal-shader-supported-p be)
           (check (and (eql shal::*hal-shader-lib-generation*
                            generix.hal::*hal-library-generation*)
                       (eql shal::*addr-hal-shader-target-create*
                            (shal::%lookup-foreign-sym "hal_shader_target_create")))
                  "Shader entry points re-resolved after the backend library was loaded again (load ~D)"
                  generix.hal::*hal-library-generation*))
         (let* ((be (session-backend mm-session))
                (heads (backend-probe-outputs be)))
           (check (= 2 (length heads))
                  "Dual-output headless KMS exposes 2 outputs (got ~D)" (length heads))
           (when (= 2 (length heads))
             (let* ((oid0 (getf (first heads) :id))
                    (oid1 (getf (second heads) :id))
                    (fb (backend-begin-frame be oid0)))
               ;; Commit ONE frame tagged with oid0 (matching tier1.lisp) painting distinct rects
               ;; on output 0 (x=40..240: bright blue) and output 1 (x=680..880: bright gold).
               (let ((off (generix.hal:backend-fbuf-off-ops be)))
                 (generix.hal:frame-buffer-emit-clear fb off #x101010FF)
                 (generix.hal:frame-buffer-emit-rect fb off 40.0f0 40.0f0 200.0f0 200.0f0
                                                     :fill-rgba #x2080FFFF :border-rgba 0 :border-w 0.0f0)
                 (generix.hal:frame-buffer-emit-rect fb off 680.0f0 40.0f0 200.0f0 200.0f0
                                                     :fill-rgba #xF0C020FF :border-rgba 0 :border-w 0.0f0))
               (backend-commit-frame be fb)
               (sleep 0.06)
               (multiple-value-bind (b0 w0 h0) (backend-capture-rgba be oid0)
                 (let* ((p0 (* 4 (+ 120 (* 120 w0))))
                        (r0 (aref b0 p0)) (g0 (aref b0 (+ p0 1))) (bl0 (aref b0 (+ p0 2))))
                   (check (and b0 (= w0 640) (= h0 400) (< r0 60) (> g0 100) (> bl0 220))
                          "Output 0 rendered bright blue rect RGB=(~D,~D,~D)" r0 g0 bl0)))
               (multiple-value-bind (b1 w1 h1) (backend-capture-rgba be oid1)
                 (let* ((p1 (* 4 (+ 120 (* 120 w1))))
                        (r1 (aref b1 p1)) (g1 (aref b1 (+ p1 1))) (bl1 (aref b1 (+ p1 2))))
                   (check (and b1 (= w1 640) (= h1 400) (> r1 210) (> g1 160) (< bl1 60))
                          "Output 1 rendered bright gold rect from shared frame RGB=(~D,~D,~D)"
                          r1 g1 bl1)))))))
    (sb-posix:unsetenv "GENERIX_KMS_HEADLESS_OUTPUTS")
    (when mm-session (destroy-desktop-session mm-session))
    (gpu:gpu-ui-shutdown)))

(format t "~&=== Phase B KMS Results: ~D passed, ~D failed ===~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
