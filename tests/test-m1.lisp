(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.m1-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.overlay #:generix.session))

(in-package #:generix.m1-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (progn
             (incf *passed*)
             (format t "  [PASS] ~A~%" ,label))
           (progn
             (incf *failed*)
             (format t "  [FAIL] ~A (returned NIL)~%" ,label)))
     (error (c)
       (incf *failed*)
       (format t "  [FAIL] ~A (error: ~A)~%" ,label c))))

(defun save-rgba-as-png (rgba width height png-path)
  (let ((raw-path (concatenate 'string png-path ".rgba")))
    (with-open-file (out raw-path :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (write-sequence rgba out))
    (let ((proc (sb-ext:run-program
                 "/usr/bin/python3"
                 (list "-c"
                       (format nil
                               "import struct, zlib, sys
w, h = ~D, ~D
raw = open(sys.argv[1], 'rb').read()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
rows = b''.join(b'\\x00' + raw[y*w*4:(y+1)*w*4] for y in range(h))
png = b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 6, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(rows, 6)) + chunk(b'IEND', b'')
open(sys.argv[2], 'wb').write(png)"
                               width height)
                       raw-path png-path)
                 :wait t)))
      (ignore-errors (delete-file raw-path))
      (zerop (sb-ext:process-exit-code proc)))))

(defun pump-session (session n &optional (dt 0.02))
  ;; One real desktop cycle per step. SESSION-STEP also advances window motion, which
  ;; a bare ENGINE-TICK does not, so windows reach the geometry the layout gave them.
  (dotimes (i n)
    (session-step session :timeout-ms 0)
    (session-sync-hud session)
    (sleep dt)))

(defun settle-motion (session)
  "Run real desktop cycles until window motion has come to rest, so a capture shows
windows where the layout put them. Bounded at about two seconds."
  (loop repeat 120
        do (session-step session :timeout-ms 0)
           (sleep 0.016)
        while (or (generix.motion:motion-any-active-p)
                  (engine-window-springs-active-p (session-engine session)))))

(defun capture-png (session path)
  (settle-motion session)
  (session-sync-hud session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defun click-at (session x y)
  (let ((b (session-backend session)))
    (hal-inject-pointer-motion b x y)
    (pump-session session 2 0.015)
    (hal-inject-pointer-button b 272 1)
    (pump-session session 2 0.015)
    (hal-inject-pointer-button b 272 0)
    (pump-session session 3 0.015)))

(defun click-box (session box)
  (click-at session
            (+ (presentation-box-x box) (truncate (presentation-box-w box) 2))
            (+ (presentation-box-y box) (truncate (presentation-box-h box) 2))))

(defun type-ascii-string (session str &key (press-enter t))
  (let ((b (session-backend session)))
    (loop for ch across str do
      (let ((sym (char-code ch)))
        (hal-inject-key b 0 sym 0 +hal-key-pressed+)
        (hal-inject-key b 0 sym 0 +hal-key-released+)))
    (when press-enter
      (hal-inject-key b 28 #xFF0D 0 +hal-key-pressed+)
      (hal-inject-key b 28 #xFF0D 0 +hal-key-released+))
    (pump-session session 5 0.015)))

(defun spawn-wayland-client (wayland-display title)
  "Start the in-tree wl_shm client as a real foreign Wayland window titled TITLE.
It asks for server-side decorations (--ssd) the way a terminal emulator does, so the
compositor frames it. It needs no installed program and no GPU, and runs until killed."
  (let ((client "build/wl-bridge-client"))
    (assert (probe-file client) () "~A is missing. Its make target builds it." client)
    (sb-ext:run-program
     "/usr/bin/env"
     (list "-u" "DISPLAY"
           (format nil "WAYLAND_DISPLAY=~A" wayland-display)
           client "--ssd" title)
     :wait nil :output nil :error nil)))

(defun run-m1-tests ()
  (format t "~%=== Milestone 1: FreeType2 Listener, Visual Probe, Doc Examiner & Layer 2 Workers ===~%")
  (let* ((session (make-desktop-session :library "build/libhal_wlroots.so"
                                        :nested-p nil :headless-p t
                                        :width 1280 :height 720 :refresh-hz 60
                                        :hud-height 236
                                        :draw-cursor-p t))
         (backend (session-backend session))
         (engine (session-engine session))
         (hud (session-hud session))
         (disp (backend-display-name backend))
         (children '()))
    (unwind-protect
         (progn
           (check "FreeType2 anti-aliased monospace font loaded" (ensure-fonts-loaded))

           ;; Spawn two real foreign Wayland clients
           (push (spawn-wayland-client disp "Genera-Term")
                 children)
           (push (spawn-wayland-client disp "Kernel-Notes")
                 children)

           (let ((deadline (+ (get-internal-real-time)
                              (* 4 internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   until (>= (length (engine-list-active-surfaces engine)) 2)
                   do (pump-session session 1 0.02)))
           (pump-session session 25 0.02)
           (let ((active (engine-list-active-surfaces engine)))
             (check "two real foreign client surfaces mapped" (= (length active) 2))

             ;; ================================================================
             ;; OPTION A: Interactive Listener typing, Presentation Splicing & Visual Probe
             ;; ================================================================
             (let ((prompt-box (hud-find-box-by-label hud "[PROMPT]")))
               (check "clickable CL-USER> Listener prompt box present" (not (null prompt-box)))
               (click-box session prompt-box)
               (check "clicking prompt focused Listener input" (hud-listener-focused-p hud)))

             ;; Type (list-windows) + Enter via real HAL key events
             (type-ascii-string session "(list-windows)" :press-enter t)
             (check "Listener evaluated typed (list-windows) into clickable presentation history"
                    (and (hud-history hud)
                         (= (length (listener-entry-objects (first (hud-history hud)))) 2)))

             ;; Presentation Splicing: type "(focus-window " then click a window pill -> splices (%obj 1)!
             (type-ascii-string session "(focus-window " :press-enter nil)
             (let* ((second-win (second active))
                    (win-box (hud-find-box-for-object hud second-win)))
               (click-box session win-box)
               (check "clicking presentation pill while typing spliced (%obj N) into input buffer"
                      (search "(%obj 1)" (hud-input-buffer hud)))
               (type-ascii-string session ")" :press-enter t)
               (check "evaluating spliced (focus-window (%obj 1)) focused the real Wayland surface"
                      (= (engine-focused-surface-id engine) (surface-entry-id second-win))))

             ;; Visual Probe Mode (Super+?): click directly on the first Wayland window outside HUD!
             (hal-inject-key backend 53 #x3F #x40 +hal-key-pressed+)
             (hal-inject-key backend 53 #x3F #x40 +hal-key-released+)
             (pump-session session 4 0.015)
             (check "Super+? activated Visual Probe mode" (hud-probe-mode-p hud))
             (let* ((first-win (first active))
                    (wx (+ (surface-entry-x first-win) (truncate (surface-entry-width first-win) 2)))
                    (wy (+ (surface-entry-y first-win) (truncate (surface-entry-height first-win) 2))))
               (click-at session wx wy)
               (check "Visual Probe click on real Wayland window inspected it & exited probe mode"
                      (and (not (hud-probe-mode-p hud))
                           (eq (hud-inspected-object hud) first-win))))
             (check "captured Frame 1 (Listener + Splicing + Visual Probe) PNG"
                    (capture-png session "build/m1-1-listener-probe.png"))

             ;; ================================================================
             ;; OPTION B: Live Document Examiner & define-setting live window-gap
             ;; ================================================================
             (let ((docs-tab (hud-find-box-by-label hud "[DOCS]")))
               (check "Document Examiner [DOCS] tab present" (not (null docs-tab)))
               (click-box session docs-tab)
               (check "clicked [DOCS] tab -> live Document Examiner active"
                      (eq (hud-right-tab hud) :docs)))

             ;; Change :window-gap live via Listener expression -> resizes real Wayland windows!
             (session-eval-listener-input session "(setf (setting-value :window-gap :by :listener) 28)")
             (pump-session session 20 0.02)
             (check "live (setf (setting-value :window-gap) 28) updated Tier 1 engine gap"
                    (and (= (setting-value :window-gap) 28)
                         (= (truncate (engine-window-gap engine)) 28)))
             (check "captured Frame 2 (Live Document Examiner + 28px Gap) PNG"
                    (capture-png session "build/m1-2-doc-examiner.png"))

             ;; ================================================================
             ;; OPTION C: Layer 2 Isolation — Out-of-Core SBCL Worker + Hang + SIGKILL
             ;; ================================================================
             (let ((wk (spawn-worker "sandbox" :memory-mb 128)))
               (check "spawned bounded 128MB out-of-core SBCL worker image"
                      (and (eq (worker-status wk) :ready) (> (worker-pid wk) 0)))

               ;; Run real computation on worker and project proxy result into Listener!
               (let ((res (worker-eval-sync wk "(reduce #'+ (loop for i from 1 to 10000 collect i))")))
                 (format t "  [INFO] Out-of-core worker pid=~D computed sum(1..10000) => ~A (~Dms)~%"
                         (worker-pid wk)
                         (and res (worker-eval-result-value-str res))
                         (and res (worker-eval-result-elapsed-ms res)))
                 (check "worker computed exact result 50005000 as proxy presentation"
                        (and res (worker-eval-result-ok-p res)
                             (string= (worker-eval-result-value-str res) "50005000")))
                 (hud-push-history hud "[worker:sandbox] (reduce #'+ (1..10000))"
                                   (worker-eval-result-value-str res)
                                   :objects (list (list res 'worker-result
                                                        (format nil "#<WORKER-RESULT ~A => ~A (~Dms)>"
                                                                (worker-eval-result-worker-name res)
                                                                (worker-eval-result-value-str res)
                                                                (worker-eval-result-elapsed-ms res))))))

               ;; Deliberately hang the worker in an infinite (loop)!
               (worker-eval-async wk "(loop)")
               (check "worker accepted infinite (loop) job and is pegged :BUSY"
                      (eq (worker-status wk) :busy))

               ;; Switch right pane to [WORKERS] tab
               (let ((wtab (hud-find-box-by-label hud "[WORKERS]")))
                 (click-box session wtab)
                 (check "clicked [WORKERS] tab -> Layer 2 monitor active"
                        (eq (hud-right-tab hud) :workers)))

               ;; Prove core Tier 1 compositor keeps running 60 frames with ZERO GC bytes while worker is hung!
               (engine-tick engine) ;; flush prior Tier 2 TLAB residual
               (let ((gc-total 0))
                 (dotimes (i 60) (incf gc-total (engine-tick engine)))
                 (format t "  [INFO] 60 core frames while worker pegged in (loop): total GC bytes=~D~%" gc-total)
                 (check "core Tier 1 ran 60 frames with 0 GC bytes while worker hung in (loop)"
                        (= gc-total 0)))

               ;; Capture Frame 3 showing the hung :BUSY worker + proxy result + GC:0B telemetry!
               (check "captured Frame 3 (Layer 2 Worker Isolation) PNG"
                      (capture-png session "build/m1-3-workers-isolation.png"))

               ;; Click [KILL:sandbox] button in the [WORKERS] tab -> SIGKILL with zero core impact!
               (let ((kbox (hud-find-box-by-label hud "[KILL:sandbox]")))
                 (check "clickable [KILL:sandbox] pill exposed in [WORKERS] tab" (not (null kbox)))
                 (click-box session kbox)
                 (check "clicking [KILL] terminated hung worker cleanly; core desktop still alive"
                        (and (eq (worker-status wk) :killed)
                             (= (length (engine-list-active-surfaces engine)) 2)))))))
      (dolist (p children)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-close p)))
      (destroy-desktop-session session)))

  (format t "~%=== Milestone 1 Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-m1-tests)
