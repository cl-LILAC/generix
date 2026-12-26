;;;; Generix Model Lab — Headless unit, docstring, 0-B steady-state render &
;;;; idle poller, and visual PNG capture test suite.

(require :asdf)
(asdf:load-asd (merge-pathnames "../generix.asd" *load-truename*))
(asdf:load-system "generix/base")
(asdf:load-system "generix/workbench")
(asdf:load-system "generix/model-lab")

(defpackage #:generix.model-lab.tests
  (:use #:cl #:generix.model-lab #:generix.ui #:generix.canvas #:generix.theme #:generix.image))

(in-package #:generix.model-lab.tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label cond)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~A~%" label))
      (progn (incf *fail*) (format t "  [FAIL] ~A~%" label))))

(defun %render-app-to-canvas (app canvas theme w h &key (layout-p t))
  (let ((root (ui-app-root app)))
    (when layout-p (ui-layout root 0 0 w h))
    (canvas-clear canvas (theme-chrome-base theme))
    (ui-render root canvas theme root)))

(defun %save-canvas-png (canvas path)
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (sap (canvas-sap canvas))
         (rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (i (* w h))
      (let ((px (sb-sys:sap-ref-32 sap (* 4 i))))
        (setf (aref rgba (* 4 i))       (ldb (byte 8 16) px)
              (aref rgba (+ (* 4 i) 1)) (ldb (byte 8 8) px)
              (aref rgba (+ (* 4 i) 2)) (ldb (byte 8 0) px)
              (aref rgba (+ (* 4 i) 3)) 255)))
    (write-rgba-png path rgba w h)
    path))

(defun run-tests ()
  (format t "~&Running Generix Model Lab test suite...~%")

  ;; 1. Exported docstring audit
  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.model-lab))))
    (when missing (format t "  Missing docstrings: ~S~%" missing))
    (check "all exported symbols in generix.model-lab have docstrings" (null missing)))

  ;; 2. JSON & Base64 codecs
  (let* ((encoded (ml-json-encode (list (cons "temp" 0.75f0) (cons "flag" t) (cons "off" :false))))
         (pretty (ml-pretty-json (list (cons "a" 1) (cons "b" "hi"))))
         (raw #(137 80 78 71 13 10 26 10 1 2 3))
         (rt (ml-base64-decode (ml-base64-encode raw))))
    (check "ml-json-encode formats numbers and booleans cleanly"
           (and (search "\"temp\":0.75" encoded)
                (search "\"flag\":true" encoded)
                (search "\"off\":false" encoded)))
    (check "ml-pretty-json produces indented multi-line JSON"
           (and (find #\Newline pretty) (search "\"a\": 1" pretty)))
    (check "Base64 round-trip preserves exact octets" (equalp raw rt)))

  ;; 3. Parameter registry, family guardrails, prompt chips, wire payload & reasoning_effort
  (let* ((zg (diffusion-family-guardrail "z_image_turbo-Q4_K"))
         (sg (diffusion-family-guardrail "sd_xl_base_1.0"))
         (chips (default-prompt-chips))
         (p1 (compile-prompt-chips chips))
         (p-auto (default-llm-params))
         (p-med (let ((pl (default-llm-params))) (setf (getf pl :reasoning-effort) "medium") pl))
         (p-none (let ((pl (default-llm-params))) (setf (getf pl :reasoning-effort) "none") pl))
         (wire-auto (build-llm-wire-payload "qwen4-auto"
                                            (list (list (cons "role" "user") (cons "content" "hi")))
                                            p-auto :prefill "Sure"))
         (wire-med (build-llm-wire-payload "qwen4-auto"
                                           (list (list (cons "role" "user") (cons "content" "hi")))
                                           p-med))
         (wire-none (build-llm-wire-payload "qwen4-auto"
                                            (list (list (cons "role" "user") (cons "content" "hi")))
                                            p-none)))
    (check "z-image-turbo guardrail recommends 8 steps & CFG 1.0"
           (and (= (getf zg :steps) 8) (= (getf zg :cfg-scale) 1.0f0) (not (getf zg :uses-negative-p))))
    (check "sdxl guardrail recommends 25 steps & CFG 6.5"
           (and (= (getf sg :steps) 25) (= (getf sg :cfg-scale) 6.5f0) (getf sg :uses-negative-p)))
    (setf (chip-enabled-p (second chips)) nil)
    (let ((p2 (compile-prompt-chips chips)))
      (check "muting a prompt chip removes it cleanly from compiled prompt"
             (and (plusp (length p1)) (< (length p2) (length p1)))))
    (check "wire payload includes logprobs, min_p, prefill, and omits reasoning_effort when auto"
           (let ((js (ml-json-encode wire-auto)))
             (and (search "\"model\":\"qwen4-auto\"" js)
                  (search "\"logprobs\":true" js)
                  (search "\"min_p\":0.05" js)
                  (search "\"content\":\"Sure\"" js)
                  (not (search "reasoning_effort" js)))))
    (check "reasoning_effort emits medium cleanly and suppresses enable_thinking when none"
           (let ((js-med (ml-json-encode wire-med))
                 (js-none (ml-json-encode wire-none)))
             (and (search "\"reasoning_effort\":\"medium\"" js-med)
                  (search "\"enable_thinking\":true" js-med)
                  (search "\"reasoning_effort\":\"none\"" js-none)
                  (search "\"enable_thinking\":false" js-none)))))

  ;; 4. Self-check invariant
  (let ((sc (model-lab-package-self-check)))
    (check "model-lab-package-self-check succeeds headlessly"
           (and (getf sc :ok) (equal (getf sc :version) (model-lab-package-version)))))

  ;; 5. Full mock workflow + 409 busy guard + SilverBullet Lab Card clipping
  (let* ((tmp-notes (format nil "/tmp/model-lab-notes-~D/" (sb-posix:getpid)))
         (*model-lab-notes-dir* tmp-notes)
         (be (make-instance 'mock-model-lab-backend))
         (*default-model-lab-backend* be)
         (app (make-instance 'model-lab-app :backend be)))
    (unwind-protect
         (progn
           ;; Busy 409 guard & Caldera/Avalon/Ollama switching tests
           (check "initial fleet snapshot surfaces llm-router 2/2 and caldera:qwen4"
                  (and (search "Router 2/2" (ui-badge-caption (slot-value app 'generix.model-lab::w-router-badge)))
                       (search "caldera:qwen4" (ui-badge-caption (slot-value app 'generix.model-lab::w-ch-badge)))
                       (member "caldera:qwen4" (slot-value app 'generix.model-lab::llm-choices) :test #'equal)
                       (member "avalon:qwen125b" (slot-value app 'generix.model-lab::llm-choices) :test #'equal)))
           ;; Simulate Switchyard flipping cachy to Gaming mode
           (setf (slot-value be 'generix.model-lab::cachy-gaming-p) t)
           (ml-app-refresh-fleet app :sync-p t)
           (check "Switchyard Gaming mode on cachy updates Router badge to 1/2 with cachy:Gaming"
                  (and (search "Router 1/2" (ui-badge-caption (slot-value app 'generix.model-lab::w-router-badge)))
                       (search "cachy:Gaming" (ui-badge-caption (slot-value app 'generix.model-lab::w-router-badge)))))
           (setf (slot-value be 'generix.model-lab::cachy-gaming-p) nil)
           (ml-app-refresh-fleet app :sync-p t)

           (setf (slot-value be 'generix.model-lab::busy-p) t)
           (check "409 busy guard refuses unforced model switch"
                  (not (ml-app-switch-model app "chungus2" "llm" "avalon:qwen125b" :sync-p t)))
           (check "forced switch overrides busy guard cleanly"
                  (ml-app-switch-model app "chungus2" "llm" "avalon:qwen125b" :force t :sync-p t))
           (setf (slot-value be 'generix.model-lab::busy-p) nil)
           (ml-app-switch-model app "chungus2" "llm" "caldera:qwen4" :sync-p t)
           (check "bc250-1 switch updates active diffusion model"
                  (and (ml-app-switch-model app "bc250-1" "diffusion" "sd_xl_base_1.0" :sync-p t)
                       (string= (slot-value app 'generix.model-lab::active-diff-model) "sd_xl_base_1.0")))
           (ml-app-apply-recommended-defaults app)
           (check "Apply Defaults adapts to sdxl (25 steps, CFG 6.5)"
                  (and (= (getf (ml-app-image-params app) :steps) 25)
                       (= (getf (ml-app-image-params app) :cfg-scale) 6.5f0)))

           ;; Route, reasoning_effort, and X-Session-Id stickiness tests
           (ml-app-set-mode app :text)
           (ml-app-set-llm-route app :router)
           (ml-app-set-reasoning-effort app "high")
           (let ((sid1 (slot-value app 'generix.model-lab::session-id)))
             (ml-app-send-prompt app :sync-p t)
             (let ((req (slot-value be 'generix.model-lab::last-llm-request)))
               (check "Router turn sends X-Session-Id, qwen4-auto, and reasoning_effort=high to :18180"
                      (and (equal *default-llm-router-url* (getf req :url))
                           (equal "qwen4-auto" (getf req :model))
                           (equal sid1 (getf req :session-id))
                           (equal "high" (getf req :reasoning-effort))
                           (equal "chungus2" (slot-value app 'generix.model-lab::last-routed-backend))
                           (search "Node: chungus2" (slot-value app 'generix.model-lab::last-timings-str)))))
             (ml-app-set-llm-route app :cachy)
             (ml-app-send-prompt app :sync-p t)
             (let ((req (slot-value be 'generix.model-lab::last-llm-request)))
               (check "Direct cachy route targets 192.168.1.143:18190 with qwen4-35b-a3b-caldera-stq"
                      (and (equal *default-cachy-llm-url* (getf req :url))
                           (equal "qwen4-35b-a3b-caldera-stq" (getf req :model)))))
             (let ((sid2 (ml-app-reset-session app)))
               (check "ml-app-reset-session rotates sticky session ID"
                      (and (stringp sid2) (not (equal sid1 sid2)))))
             (ml-app-set-llm-route app :router)
             (ml-app-send-prompt app :sync-p t))

           ;; A/B + Image Lab + X/Y + Wipe + Director
           (ml-app-run-ab-compare app :sync-p t)
           (ml-app-set-mode app :image)
           (ml-app-queue-render app :sync-p t)
           (ml-app-queue-render app :sync-p t) ; populates both A and B for Wipe Compare
           (ml-app-run-xy-sweep app :sync-p t)
           (ml-app-set-mode app :director)
           (ml-app-director-expand app :sync-p t)
           (ml-app-director-critique app :sync-p t)

           ;; Lab Card clipping
           (let ((card-path (ml-app-clip-notes app)))
             (check "Clip Lab Card writes Markdown file to Notes dir"
                    (and card-path (probe-file card-path))))

           ;; 6. Visual captures + 0 B steady-state render & idle poller gates
           (ensure-fonts-loaded)
           (let* ((w 1180) (h 720)
                  (canvas (make-rgba-canvas w h))
                  (dark-theme (or (find-theme :chroma-litho-dark) (find-theme :motif-slate) *active-theme*))
                  (light-theme (or (find-theme :chroma-litho-light) (find-theme :motif-parchment) *active-theme*)))
             (unwind-protect
                  (progn
                    ;; Capture 1: Text Lab + Token X-Ray + Lab Drawer (Dark Litho)
                    (ml-app-set-mode app :text)
                    (setf (ui-value (slot-value app 'generix.model-lab::w-text-subbar)) :xray
                          (ui-selected-index (slot-value app 'generix.model-lab::w-text-deck)) 0)
                    (ml-app-set-param-tier app :lab)
                    (%render-app-to-canvas app canvas dark-theme w h)
                    (%save-canvas-png canvas "/tmp/model-lab-text-xray-dark.png")

                    ;; 0 B steady-state render gate (warmup + 64 renders without re-layout)
                    (dotimes (i 4) (%render-app-to-canvas app canvas dark-theme w h :layout-p nil))
                    (sb-ext:gc :full t)
                    (let ((b0 (sb-ext:get-bytes-consed)))
                      (dotimes (i 64) (%render-app-to-canvas app canvas dark-theme w h :layout-p nil))
                      (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                        (format t "  [INFO] Text Lab steady-state 64-frame render alloc: ~D bytes~%" delta)
                        (check "Text Lab steady-state ui-render allocates 0 bytes" (zerop delta))))

                    ;; Capture 2: Image Lab + 3x3 X/Y Sweep + Raw JSON (Light Litho)
                    (ml-app-set-mode app :image)
                    (ml-app-set-param-tier app :json)
                    (%render-app-to-canvas app canvas light-theme w h)
                    (%save-canvas-png canvas "/tmp/model-lab-image-xy-light.png")

                    ;; 0 B steady-state render gate on Image Lab X/Y Sweep
                    (dotimes (i 4) (%render-app-to-canvas app canvas light-theme w h :layout-p nil))
                    (sb-ext:gc :full t)
                    (let ((b0 (sb-ext:get-bytes-consed)))
                      (dotimes (i 64) (%render-app-to-canvas app canvas light-theme w h :layout-p nil))
                      (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                        (format t "  [INFO] Image Lab XY steady-state 64-frame render alloc: ~D bytes~%" delta)
                        (check "Image Lab X/Y steady-state ui-render allocates 0 bytes" (zerop delta))))

                    ;; Capture 3: Director + Fleet Switcher Open (Dark Litho)
                    (ml-app-set-mode app :director)
                    (ml-app-set-param-tier app :simple)
                    (generix.model-lab::%toggle-switcher app)
                    (%render-app-to-canvas app canvas dark-theme w h)
                    (%save-canvas-png canvas "/tmp/model-lab-director-switcher.png")

                    ;; 0 B steady-state idle poller gate (4096 polls)
                    (dotimes (i 16) (poll-model-lab nil))
                    (sb-ext:gc :full t)
                    (let ((b0 (sb-ext:get-bytes-consed)))
                      (dotimes (i 4096) (poll-model-lab nil))
                      (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                        (format t "  [INFO] Idle 4096-step poll-model-lab alloc: ~D bytes~%" delta)
                        (check "Idle 4096-step poll-model-lab allocates 0 bytes" (zerop delta)))))
               (destroy-rgba-canvas canvas))))
      (setf (slot-value app 'generix.model-lab::closed-p) t
            generix.model-lab::*active-model-lab-apps*
            (remove app generix.model-lab::*active-model-lab-apps*))
      (ignore-errors (sb-ext:run-program "/usr/bin/rm" (list "-rf" tmp-notes) :wait t))))

  (format t "~&Model Lab tests: ~D passed, ~D failed.~%" *pass* *fail*)
  (sb-ext:exit :code (if (zerop *fail*) 0 1)))

(run-tests)
