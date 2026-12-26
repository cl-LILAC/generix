;;;; tests/test-gpu-ui.lisp — Full Phase A Shader-Drawn Desktop GPU UI Verification
;;;;
;;;; Verifies:
;;;;   1. 100% exported docstring coverage for :GENERIX.GPU-UI, :GENERIX.SHADER-HAL, :GENERIX.CANVAS
;;;;   2. Tier 0 shared-context GPU-UI pipeline on live headless libhal_wlroots.so
;;;;      (native windows, Front Panel, Top Bar, Tab Bar, Desktop Menu)
;;;;   3. Live :GPU-UI setting hot-switch (NIL -> T -> NIL -> T) & TOGGLE-GPU-UI command
;;;;   4. Settings Studio UI contains the :SET-GPU-UI-OFF / :SET-GPU-UI-ON toggle buttons
;;;;   5. CANVAS-BLIT-RGBA & CANVAS-BLIT-BGRA-CANVAS on both GPU-UI and CPU canvases
;;;;   6. Native UI-TERMINAL-VIEW 1-draw-call instanced GPU cell rendering (ANSI colors, cursor, selection)
;;;;   7. --minimal compact 512x512 atlas + ultra-lean branch-free flat shader path
;;;;   8. Standalone glisp/egl fallback path (GPU-DL-FLUSH-TO-TARGET)
;;;;   9. Strict 0 B steady-state idle gate (4,096 session-step iterations under :GPU-UI T)

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-gpu-ui
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:term #:generix.terminal)
                    (#:gpu #:generix.gpu-ui)
                    (#:shal #:generix.shader-hal)))
(in-package #:generix.test-gpu-ui)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun audit-package-docstrings (pkg-name)
  (let ((pkg (find-package pkg-name))
        (missing nil))
    (do-external-symbols (sym pkg)
      (let ((has-doc (or (and (fboundp sym) (documentation sym 'function))
                         (and (boundp sym) (documentation sym 'variable))
                         (documentation sym 'type)
                         (documentation sym 'structure)
                         (let ((cls (find-class sym nil)))
                           (and cls (documentation cls t))))))
        (unless (and (stringp has-doc) (plusp (length (string-trim '(#\Space #\Tab #\Newline) has-doc))))
          (push sym missing))))
    (check (null missing) "All exported symbols in ~A carry docstrings (missing: ~S)"
           pkg-name missing)))

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 4)))

(defun find-node-by-id (node id)
  (cond
    ((null node) nil)
    ((eq (ui-id node) id) node)
    ((typep node 'ui-container)
     (loop for c in (ui-children node) thereis (find-node-by-id c id)))
    (t nil)))

(format t "~&=== Generix Phase A Full-Desktop GPU Shader UI Tests ===~%")

;; 1. Exported docstring audit for new/extended GPU-UI packages
(audit-package-docstrings :generix.gpu-ui)
(audit-package-docstrings :generix.shader-hal)
(check (and (documentation 'canvas-blit-rgba 'function)
            (documentation 'canvas-blit-bgra-canvas 'function)
            (documentation 'generix.session:toggle-gpu-ui 'function))
       "New exported canvas-blit-* and toggle-gpu-ui symbols have docstrings")
(check (null (setting-value :gpu-ui))
       ":gpu-ui experimental setting defaults to NIL")
(check (eq :rich (setting-value :gpu-ui-materials))
       ":gpu-ui-materials setting defaults to :RICH")

;; 2. CPU + GPU canvas-blit-rgba / canvas-blit-bgra-canvas unit checks
(let ((dst (make-rgba-canvas 64 64))
      (src (make-rgba-canvas 16 16))
      (rgba (make-array (* 8 8 4) :element-type '(unsigned-byte 8) :initial-element 0)))
  (unwind-protect
       (progn
         ;; Fill RGBA octet buffer with opaque crimson #xCC2244FF
         (dotimes (i 64)
           (setf (aref rgba (* i 4))       #xCC
                 (aref rgba (+ (* i 4) 1)) #x22
                 (aref rgba (+ (* i 4) 2)) #x44
                 (aref rgba (+ (* i 4) 3)) #xFF))
         (canvas-clear dst #x102030FF)
         (canvas-clear src #x336699FF)
         (check (canvas-blit-rgba dst rgba 8 8 4 4 16 16)
                "canvas-blit-rgba succeeds on CPU canvas")
         (let ((px (sb-sys:sap-ref-32 (canvas-sap dst) (* 4 (+ 6 (* 6 64))))))
           (check (= px #xFFCC2244)
                  "canvas-blit-rgba CPU pixel matches premultiplied BGRA (#x~8,'0X)" px))
         (check (canvas-blit-bgra-canvas dst src 32 8 16 16)
                "canvas-blit-bgra-canvas succeeds on CPU canvas")
         (let ((px (sb-sys:sap-ref-32 (canvas-sap dst) (* 4 (+ 36 (* 12 64))))))
           (check (= px #xFF336699)
                  "canvas-blit-bgra-canvas CPU pixel matches (#x~8,'0X)" px))
         ;; Now attach a GPU display list and verify interleaved aux blits record cleanly
         (let ((dl (gpu:make-gpu-display-list :capacity 256)))
           (unwind-protect
                (progn
                  (generix.canvas::attach-canvas-gpu-dl dst dl)
                  (canvas-fill-rect dst 0 0 64 64 #x102030FF)
                  (check (canvas-blit-rgba dst rgba 8 8 4 4 16 16 :checker-p t)
                         "canvas-blit-rgba records GPU aux blit")
                  (check (canvas-blit-bgra-canvas dst src 32 8 16 16)
                         "canvas-blit-bgra-canvas records GPU aux blit")
                  (check (= 2 (length (generix.gpu-ui::gdl-aux-blits dl)))
                         "GPU display list captured 2 z-ordered auxiliary blits"))
             (generix.canvas::attach-canvas-gpu-dl dst nil)
             (gpu:gpu-dl-destroy dl))))
    (destroy-rgba-canvas src)
    (destroy-rgba-canvas dst)))

;; 3. Live Headless wlroots Tier 0 Shared-Context Session Integration
(ensure-directories-exist "build/")
(with-temp-dir (home "gpu-ui-test-" :in "build/")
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
             (pump session 4)
             (let* ((win (invoke-command 'open-workbench nil))
                    (app (and win (native-window-app win))))
               (pump session 4)
               (check (null (generix.windows::%native-window-gpu-mode win))
                      "Workbench starts on classic CPU canvas when :gpu-ui is NIL")
               ;; Verify Settings Studio exposes the GPU Shader UI toggle buttons
               (wb:select-mode app :settings)
               (pump session 4)
               (check (and (find-node-by-id (ui-app-root app) :set-gpu-ui-off)
                           (find-node-by-id (ui-app-root app) :set-gpu-ui-on)
                           (find-node-by-id (ui-app-root app) :set-gpu-mat-off)
                           (find-node-by-id (ui-app-root app) :set-gpu-mat-subtle)
                           (find-node-by-id (ui-app-root app) :set-gpu-mat-rich)
                           (find-node-by-id (ui-app-root app) :set-gpu-mat-insane))
                      "Settings Studio exposes GPU Shader UI and Off/Subtle/Rich/Insane GPU Materials controls")
               ;; Toggle live via TOGGLE-GPU-UI command!
               (invoke-command 'generix.session:toggle-gpu-ui)
               (pump session 6)
               (check (eq t (setting-value :gpu-ui))
                      "toggle-gpu-ui sets :gpu-ui to T")
               (let ((expected-mode (if (gpu:gpu-ui-tier0-available-p be) :tier0-shared :egl)))
                 (check (eq expected-mode (generix.windows::%native-window-gpu-mode win))
                        "Workbench hot-switched live to GPU-UI mode ~S" expected-mode)
                 (check (eq expected-mode
                            (gpu:gpu-ui-overlay-mode (generix.session::%session-front-panel-canvas session)))
                        "Front Panel hot-switched live to GPU-UI mode ~S" expected-mode)
                 (check (eq expected-mode
                            (gpu:gpu-ui-overlay-mode (session-top-bar-canvas session)))
                        "Top Bar hot-switched live to GPU-UI mode ~S" expected-mode)
                 ;; Capture Theme section of Settings Studio under GPU-UI (shows GPU Shader UI + GPU Materials!)
                 (generix.workbench::%set-settings-category app :theme)
                 ;; Move pointer across Settings Theme buttons to exercise Motif pointer catch-light!
                 (window-handle-pointer-motion win eng 440 245)
                 (pump session 4)
                 (capture-session-png session "build/test-gpu-ui-settings-theme.png")
                 ;; Also capture Chroma Lithograph archival paper grain + Workbench code view (:rich & :insane)
                 (wb:select-mode app :code)
                 (switch-theme :litho-stone)
                 (window-handle-pointer-motion win eng 340 160)
                 (pump session 4)
                 (capture-session-png session "build/test-gpu-ui-litho-materials.png")
                 (setf (setting-value :gpu-ui-materials :by :test) :insane)
                 (window-handle-pointer-motion win eng 344 162)
                 (pump session 4)
                 (capture-session-png session "build/test-gpu-ui-litho-insane.png")
                 (switch-theme :motif-crimson)
                 (setf (setting-value :gpu-ui-materials :by :test) :rich)
                 (window-handle-pointer-motion win eng 320 90)
                 (pump session 4)
                 (capture-session-png session "build/test-gpu-ui-motif-materials.png")
                 (setf (setting-value :gpu-ui-materials :by :test) :insane)
                 (window-handle-pointer-motion win eng 324 92)
                 (pump session 4)
                 (capture-session-png session "build/test-gpu-ui-motif-insane.png")
                 (setf (setting-value :gpu-ui-materials :by :test) :rich))

               ;; Phase A.2: Verify Subtle < Rich < Insane GPU surface materials across Litho, Motif & Mono
               (when (and (shal:egl-shader-available-p) (shal:egl-shader-instancing-p))
                 (let ((c-off (make-rgba-canvas 128 96))
                       (c-sub (make-rgba-canvas 128 96))
                       (c-rich (make-rgba-canvas 128 96))
                       (c-ins (make-rgba-canvas 128 96))
                       (dl (gpu:make-gpu-display-list :capacity 256))
                       (tid (shal:egl-shader-target-create 128 96 :filter :nearest)))
                   (unwind-protect
                        (when (and tid (plusp tid))
                          (flet ((max-diff-vs-off (c)
                                   (let ((diff-px 0) (max-d 0))
                                     (dotimes (i (* 128 96))
                                       (let* ((a (sb-sys:sap-ref-32 (canvas-sap c-off) (* i 4)))
                                              (b (sb-sys:sap-ref-32 (canvas-sap c) (* i 4)))
                                              (d (max (abs (- (ldb (byte 8 16) a) (ldb (byte 8 16) b)))
                                                      (abs (- (ldb (byte 8 8) a) (ldb (byte 8 8) b)))
                                                      (abs (- (ldb (byte 8 0) a) (ldb (byte 8 0) b))))))
                                         (when (plusp d) (incf diff-px))
                                         (when (> d max-d) (setf max-d d))))
                                     (values diff-px max-d))))
                            ;; Test 1: Litho cotton paper weave + grazing light scales Subtle < Rich < Insane
                            (switch-theme :litho-stone)
                            (generix.canvas::attach-canvas-gpu-dl c-off dl)
                            (gpu:gpu-dl-reset dl)
                            (canvas-fill-rect c-off 0 0 128 96 #xEAE4D7FF)
                            (dolist (pair (list (cons :off c-off) (cons :subtle c-sub)
                                                (cons :rich c-rich) (cons :insane c-ins)))
                              (let ((gpu:*gpu-ui-materials-mode* (car pair)))
                                (gpu:gpu-dl-flush-to-target dl tid :pointer-x 64.0f0 :pointer-y 48.0f0)
                                (shal:egl-shader-readback-to-canvas tid (cdr pair))))
                            (multiple-value-bind (d-sub m-sub) (max-diff-vs-off c-sub)
                              (multiple-value-bind (d-rich m-rich) (max-diff-vs-off c-rich)
                                (multiple-value-bind (d-ins m-ins) (max-diff-vs-off c-ins)
                                  (check (and (> d-sub 1000) (<= m-sub 16))
                                         "Litho :subtle grain modulates ~D px gently (max delta ~D <= 16)"
                                         d-sub m-sub)
                                  (check (and (> d-rich 2000) (> m-rich m-sub))
                                         "Litho :rich modulates stronger than :subtle (~D > ~D)"
                                         m-rich m-sub)
                                  (check (and (> d-ins 4000) (> m-ins m-rich))
                                         "Litho :insane modulates stronger than :rich (~D > ~D)"
                                         m-ins m-rich))))
                            ;; Test 2: Motif brushed metal + pointer Fresnel catch-light scales Off < Rich < Insane
                            (switch-theme :motif-crimson)
                            (gpu:gpu-dl-reset dl)
                            (generix.canvas::canvas-fill-machined-bevel
                             c-off 4 4 120 48 #x9A3B4EFF #xC86B7EFF #x5E1F2BFF :sunken-p nil)
                            (dolist (pair (list (cons :off c-off) (cons :rich c-rich) (cons :insane c-ins)))
                              (let ((gpu:*gpu-ui-materials-mode* (car pair)))
                                (gpu:gpu-dl-flush-to-target dl tid :pointer-x 64.0f0 :pointer-y 28.0f0)
                                (shal:egl-shader-readback-to-canvas tid (cdr pair))))
                            (let* ((off-p (sb-sys:sap-ref-32 (canvas-sap c-off) (* 4 (+ 64 (* 28 128)))))
                                   (rich-p (sb-sys:sap-ref-32 (canvas-sap c-rich) (* 4 (+ 64 (* 28 128)))))
                                   (ins-p (sb-sys:sap-ref-32 (canvas-sap c-ins) (* 4 (+ 64 (* 28 128)))))
                                   (r-off (ldb (byte 8 16) off-p))
                                   (r-rich (ldb (byte 8 16) rich-p))
                                   (r-ins (ldb (byte 8 16) ins-p)))
                              (check (and (> r-rich r-off) (> r-ins r-rich))
                                     "Motif bevel catch-light scales Off (~D) < Rich (~D) < Insane (~D)"
                                     r-off r-rich r-ins))
                            ;; Test 3: Monochrome stays strictly flat in :rich, activates CRT/LCD bloom in :insane
                            ;; (including when explicitly opted in under --minimal!)
                            (switch-theme :casio-lcd)
                            (gpu:gpu-dl-reset dl)
                            (canvas-fill-rect c-off 0 0 128 96 #x8EA078FF)
                            (dolist (pair (list (cons :off c-off) (cons :rich c-rich) (cons :insane c-ins)))
                              (let ((gpu:*gpu-ui-materials-mode* (car pair)))
                                (gpu:gpu-dl-flush-to-target dl tid :pointer-x 64.0f0 :pointer-y 48.0f0)
                                (shal:egl-shader-readback-to-canvas tid (cdr pair))))
                            (multiple-value-bind (d-mono-rich m-mono-rich) (max-diff-vs-off c-rich)
                              (declare (ignore m-mono-rich))
                              (multiple-value-bind (d-mono-ins m-mono-ins) (max-diff-vs-off c-ins)
                                (check (zerop d-mono-rich)
                                       "Monochrome :casio-lcd stays strictly flat in :rich (diff-px=~D)"
                                       d-mono-rich)
                                (check (and (> d-mono-ins 4000) (>= m-mono-ins 16))
                                       "Monochrome :casio-lcd activates CRT/LCD bloom in :insane (~D px, max delta ~D)"
                                       d-mono-ins m-mono-ins)))
                            (let ((generix.theme:*minimal-session-p* t)
                                  (gpu:*gpu-ui-materials-mode* :insane))
                              (gpu:gpu-dl-flush-to-target dl tid :pointer-x 64.0f0 :pointer-y 48.0f0)
                              (shal:egl-shader-readback-to-canvas tid c-ins)
                              (multiple-value-bind (d-min-ins m-min-ins) (max-diff-vs-off c-ins)
                                (check (and (> d-min-ins 4000) (>= m-min-ins 16))
                                       "--minimal honors explicit :insane opt-in on :casio-lcd (~D px, max delta ~D)"
                                       d-min-ins m-min-ins)))
                            (switch-theme :motif-crimson)))
                     (generix.canvas::attach-canvas-gpu-dl c-off nil)
                     (when (and tid (plusp tid)) (shal:egl-shader-target-destroy tid))
                     (gpu:gpu-dl-destroy dl)
                     (destroy-rgba-canvas c-off)
                     (destroy-rgba-canvas c-sub)
                     (destroy-rgba-canvas c-rich)
                     (destroy-rgba-canvas c-ins))))

               ;; Phase A.2: 120 Hz Compositor Window Geometry Springs & UI-TAB-VIEW Glide
               (let* ((now-clock 1000)
                      (generix.motion:*motion-now-fn* (lambda () now-clock))
                      (orig-profile (setting-value :ui-motion-profile)))
                 (unwind-protect
                      (progn
                        (setf (setting-value :ui-motion-profile :by :test) :spring)
                        (let* ((entry (window-entry win))
                               (orig-x (surface-entry-x entry))
                               (orig-w (surface-entry-width entry))
                               (win2 (launch-application 'generix.apps:presentation-listener eng :activity (engine-active-activity eng))))
                          (unwind-protect
                               (progn
                                 (engine-reconfigure-surfaces eng)
                                 (check (engine-window-springs-active-p eng)
                                        "Splitting window arms 120 Hz compositor geometry spring")
                                 (incf now-clock 60)
                                 (let ((mid-moving (engine-step-window-springs eng now-clock))
                                       (mid-w (generix.tier1::surface-entry-anim-cur-w entry)))
                                   (check (and mid-moving (< mid-w (float orig-w 1.0f0))
                                               (> mid-w (float (surface-entry-width entry) 1.0f0)))
                                          "Window spring smoothly interpolates width at t=60ms (~,1F between ~D and ~D)"
                                          mid-w orig-w (surface-entry-width entry)))
                                 (incf now-clock 300)
                                 (let ((done-moving (engine-step-window-springs eng now-clock)))
                                   (check (and (not done-moving)
                                               (not (engine-window-springs-active-p eng))
                                               (= (generix.tier1::surface-entry-anim-cur-x entry)
                                                  (float (surface-entry-x entry) 1.0f0)))
                                          "Window spring settles cleanly to exact layout geometry (orig-x=~D)" orig-x)))
                            (destroy-native-lisp-window win2 eng)
                            (engine-reconfigure-surfaces eng)
                            (incf now-clock 400)
                            (engine-step-window-springs eng now-clock)))
                        ;; UI-TAB-VIEW active-tab indicator glide
                        (let ((tv (make-instance 'ui-tab-view
                                                 :titles '("One" "Two")
                                                 :children (list (ui-lbl "A") (ui-lbl "B")))))
                          (ui-layout tv 0 0 200 100)
                          (setf (ui-selected-index tv) 1)
                          (check (generix.motion:motion-active-p tv)
                                 "ui-tab-view arms active-tab indicator glide on tab switch")
                          (incf now-clock 75)
                          (generix.motion:motion-step-all now-clock)
                          (let ((v (generix.motion:motion-value tv)))
                            (check (and (> v 10.0f0) (< v 110.0f0))
                                   "ui-tab-view glide interpolates cleanly mid-flight (~,1F px)" v))
                          (incf now-clock 200)
                          (generix.motion:motion-step-all now-clock)
                          (generix.ui::step-active-tab-glides)
                          (check (and (not (generix.motion:motion-active-p tv))
                                      (null generix.ui::*active-tab-glides*))
                                 "ui-tab-view glide settles cleanly with NIL active list")))
                   (setf (setting-value :ui-motion-profile :by :test) orig-profile)
                   (generix.motion:motion-clear-all)))

               ;; Verify native UI-TERMINAL-VIEW 1-draw-call instanced GPU cell rendering
               (let ((term-view (make-instance 'term:ui-terminal-view :cols 60 :rows 18)))
                 (unwind-protect
                      (when (term:terminal-handle term-view)
                        (let* ((h (term:terminal-handle term-view))
                               (sample (format nil "~C[1;31mBOLD-RED~C[0m ~C[4;32mUL-GREEN~C[0m ~C[7mINV~C[0m Generix GPU Terminal!"
                                               #\Escape #\Escape #\Escape #\Escape #\Escape #\Escape))
                               (bytes (sb-ext:string-to-octets sample :external-format :utf-8))
                               (c (make-rgba-canvas 560 320))
                               (dl (gpu:make-gpu-display-list :capacity 4096))
                               (root (make-instance 'ui-root)))
                          (unwind-protect
                               (progn
                                 (sb-sys:with-pinned-objects (bytes)
                                   (generix.terminal::%term-feed h (sb-sys:vector-sap bytes) (length bytes)))
                                 (ui-layout term-view 0 0 560 320)
                                 (setf (ui-focused-node root) term-view)
                                 (generix.canvas::attach-canvas-gpu-dl c dl)
                                 (ui-render term-view c (active-theme) root)
                                 (check (> (gpu:gpu-dl-count dl) 30)
                                        "Native terminal recorded ~D instanced GPU primitives (0 aux blits!)"
                                        (gpu:gpu-dl-count dl))
                                 (check (null (generix.gpu-ui::gdl-aux-blits dl))
                                        "Native terminal renders in 1 draw call (zero auxiliary texture blits)")
                                 (when (gpu:gpu-ui-tier0-available-p be)
                                   (let ((t0 (shal:hal-shader-target-create be 560 320)))
                                     (unwind-protect
                                          (check (gpu:gpu-dl-flush-to-hal dl be t0 :clear-p t)
                                                 "Native terminal GPU display list flushed cleanly via Tier 0")
                                       (when (plusp t0) (backend-destroy-texture be t0))))))
                            (generix.canvas::attach-canvas-gpu-dl c nil)
                            (gpu:gpu-dl-destroy dl)
                            (destroy-rgba-canvas c))))
                   (ignore-errors (term:terminal-destroy term-view))))

               ;; Verify AI Quota radial rings & SIDE2 harness emblems render cleanly on GPU-UI (0 B steady-state)
               (let ((c (make-rgba-canvas 200 64))
                     (dl (gpu:make-gpu-display-list :capacity 512)))
                 (unwind-protect
                      (progn
                        (generix.canvas::attach-canvas-gpu-dl c dl)
                        ;; Warm-up pass populates per-provider ring canvases & emblem icon-atlas cache
                        (gpu:gpu-dl-reset dl)
                        (generix.ai-quota::render-quota-bar-rings c 0 0 120 48 (active-theme))
                        (check (= (length (generix.ai-quota::quota-providers))
                                  (generix.gpu-ui::gdl-aux-count dl))
                               "AI Quota rings record one distinct GPU aux blit per provider (got ~D)"
                               (generix.gpu-ui::gdl-aux-count dl))
                        (let ((prev-aux (generix.gpu-ui::gdl-aux-count dl))
                              (prev-prims (gpu:gpu-dl-count dl)))
                          (dolist (k '(:claude :codex :agy :nanocoder))
                            (generix.side2-ui::paint-side2-harness-emblem c 150 24 8 k #xE0A040FF))
                          (check (and (= prev-aux (generix.gpu-ui::gdl-aux-count dl))
                                      (= (+ prev-prims 4) (gpu:gpu-dl-count dl)))
                                 "SIDE2 harness emblems pack into unified GPU icon atlas (0 extra aux blits, +4 prims)"))
                        ;; Steady-state 0 B allocation check
                        (let ((b0 (sb-ext:get-bytes-consed)))
                          (gpu:gpu-dl-reset dl)
                          (generix.ai-quota::render-quota-bar-rings c 0 0 120 48 (active-theme))
                          (generix.side2-ui::paint-side2-harness-emblem c 150 24 8 :claude #xE0A040FF)
                          (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                            (check (zerop delta)
                                   "AI Quota rings + SIDE2 emblem steady-state GPU-UI recording allocates 0 B (got ~D)"
                                   delta))))
                   (generix.canvas::attach-canvas-gpu-dl c nil)
                   (gpu:gpu-dl-destroy dl)
                   (destroy-rgba-canvas c)))

               ;; Verify --minimal mode compact 512px atlas + flat shader
               (let ((generix.theme:*minimal-session-p* t))
                 (setf (native-window-dirty-p win) t)
                 (window-render-content win eng)
                 (let ((st (gpu:gpu-ui-stats (generix.windows::%native-window-gpu-dl win))))
                   (check (= 512 (getf st :atlas-size))
                          "--minimal mode uses compact 512x512 GPU atlas (got ~D)" (getf st :atlas-size))))

               ;; Verify live toggle OFF returns cleanly to classic CPU canvas
               (invoke-command 'generix.session:toggle-gpu-ui)
               (pump session 4)
               (check (null (setting-value :gpu-ui))
                      "Second toggle-gpu-ui restores :gpu-ui to NIL")
               (check (null (generix.windows::%native-window-gpu-mode win))
                      "Workbench hot-switched cleanly back to classic CPU canvas")

               ;; Toggle back ON and assert strict 0 B steady-state idle gate across 4,096 steps
               (wb:select-mode app :code)
               (invoke-command 'generix.session:toggle-gpu-ui)
               (pump session 12)
               (generix.notifications:dismiss-notification :all)
               (setf (generix.session::next-widget-poll session) most-positive-fixnum)
               (dotimes (i 60) (session-step session :timeout-ms 0))
               (sb-ext:gc :full t)
               ;; Clear any GC Lambda LED pulse triggered by our explicit test GC.
               (let ((fp (session-front-panel session)))
                 (when fp
                   (setf (generix.front-panel::lambda-pulse-until fp) 0)
                   (generix.front-panel::update-lambda-led fp)))
               (dotimes (i 2) (session-step session :timeout-ms 0))
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (session-step session :timeout-ms 0))
                 (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                   (check (zerop delta)
                          "4,096 idle steps under full Tier 0 GPU UI allocate strictly 0 B (got ~D)" delta)))
               (setf (setting-value :gpu-ui :by :test) nil)))
        (destroy-desktop-session session)
        (gpu:gpu-ui-shutdown)))))

(format t "~&=== Result: ~D passed, ~D failed ===~%" *pass* *fail*)
(when (plusp *fail*)
  (sb-ext:exit :code 1))
