;;;; Regression tests for Wave 2C: Generix Compositor, Rendering & Event-Loop Hot-Path Performance.
;;;;
;;;; Run from repo root:
;;;;   HOME=/tmp/generix-test-perf-compositor sbcl --noinform --non-interactive \
;;;;     --load tests/test-perf-compositor.lisp

(require :sb-posix)
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-perf-compositor/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1))

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-compositor-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.windows #:generix.ui #:generix.apps
        #:generix.overlay #:generix.front-panel #:generix.palette
        #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:fb #:generix.fb-backend)
                    (#:ov #:generix.overview)))
(in-package #:generix.perf-compositor-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

(defun pump (s &optional (n 4))
  (loop repeat n do (session-step s :timeout-ms 0)))

(defun inject-motion (backend x y)
  (if (typep backend 'fb:lisp-framebuffer-backend)
      (fb:fb-inject-pointer-motion backend (float x 1.0f0) (float y 1.0f0))
      (hal-inject-pointer-motion backend (float x 1.0f0) (float y 1.0f0))))

(defun inject-button (backend button state &optional (mods 0))
  (if (typep backend 'fb:lisp-framebuffer-backend)
      (fb:fb-inject-pointer-button backend button state mods)
      (hal-inject-pointer-button backend button state mods)))

(defun call-with-session (fn)
  (let* ((names '(load-hal-library make-c-hal-backend destroy-c-hal-backend))
         (old (mapcar #'symbol-function names))
         (factory (lambda (&key (width 1280) (height 800) (refresh-hz 60) &allow-other-keys)
                    (fb:make-lisp-framebuffer-backend
                     :width width :height height :refresh-hz refresh-hz))))
    (unwind-protect
         (progn
           (setf (symbol-function 'load-hal-library) #'identity
                 (symbol-function 'make-c-hal-backend) factory
                 (symbol-function 'destroy-c-hal-backend) #'backend-stop)
           (let ((s (make-workspace-session :headless-p t :nested-p nil
                                            :width 1280 :height 800
                                            :launch-listener-p nil :launch-inspector-p nil)))
             (unwind-protect (funcall fn s) (destroy-desktop-session s))))
      (mapc (lambda (sym orig) (setf (symbol-function sym) orig)) names old))))

;;; ---------------------------------------------------------------------------
;;; 1. Targeted Dirtying & Blast-Radius Isolation
;;; ---------------------------------------------------------------------------

(defun targeted-dirty-tests (s)
  (let* ((eng (session-engine s))
         (fp (session-front-panel s))
         (b (session-backend s))
         (w1 (invoke-command 'open-listener nil))
         (w2 (invoke-command 'open-inspector nil))
         (w3 (invoke-command 'open-settings nil)))
    (unwind-protect
         (progn
           (pump s 4)
           ;; Focus w1 and settle everything clean.
           (invoke-command 'focus-window (window-entry w1))
           (pump s 4)
           (check "Baseline: all three windows are clean after pumping"
             (and (not (native-window-dirty-p w1))
                  (not (native-window-dirty-p w2))
                  (not (native-window-dirty-p w3))))

           ;; Focus transition w1 -> w2 must dirty ONLY w1, w2, and bars — NOT unrelated w3!
           (let* ((w3-root (ui-app-root (native-window-app w3)))
                  (w3-paints-before (ui-paint-count w3-root))
                  (w3-uploads-before (ui-upload-count w3-root)))
             (invoke-command 'focus-window (window-entry w2))
             (check "focus-window w1->w2 dirties old (w1), new (w2), and front panel, NOT unrelated w3"
               (and (native-window-dirty-p w1)
                    (native-window-dirty-p w2)
                    (front-panel-dirty-p fp)
                    (not (native-window-dirty-p w3))))
             (pump s 3)
             (check "Syncing focus transition w1->w2 does not repaint or re-upload unrelated w3"
               (and (= w3-paints-before (ui-paint-count w3-root))
                    (= w3-uploads-before (ui-upload-count w3-root)))))

           ;; Clicking inside already-focused w2 must NOT dirty w1 or w3.
           (let* ((e2 (window-entry w2))
                  (cx (+ (surface-entry-x e2) (floor (surface-entry-width e2) 2)))
                  (cy (+ (surface-entry-y e2) (floor (surface-entry-height e2) 2)))
                  (w3-root (ui-app-root (native-window-app w3)))
                  (w3-paints-before (ui-paint-count w3-root)))
             (inject-motion b cx cy)
             (pump s 2)
             (inject-button b 272 1 0)
             (engine-drain-events eng)
             (check "Click inside focused w2 leaves unrelated w1 and w3 clean"
               (and (not (native-window-dirty-p w1))
                    (not (native-window-dirty-p w3))))
             (inject-button b 272 0 0)
             (pump s 2)
             (check "Post-click sync leaves unrelated w3 paint count unchanged"
               (= w3-paints-before (ui-paint-count w3-root))))

           ;; %mark-bar-dirty marks bars without invalidating any window canvas.
           (pump s 2)
           (generix.session::%mark-bar-dirty s)
           (check "%mark-bar-dirty dirties front panel and top/tab bars without dirtying windows"
             (and (front-panel-dirty-p fp)
                  (generix.session::session-top-bar-dirty-p s)
                  (not (native-window-dirty-p w1))
                  (not (native-window-dirty-p w2))
                  (not (native-window-dirty-p w3))))
           (pump s 2)

           ;; %mark-single-window-dirty with :preserve-damage-p t preserves partial damage rect.
           (generix.windows::invalidate-content-rect w3 10 12 40 36)
           (generix.session::%mark-single-window-dirty s w3 :preserve-damage-p t)
           (check "%mark-single-window-dirty :preserve-damage-p preserves partial window-damage and isolates peers"
             (and (native-window-dirty-p w3)
                  (equal '(10 12 40 36) (generix.windows::window-damage w3))
                  (not (native-window-dirty-p w1))
                  (not (native-window-dirty-p w2))))
           (pump s 2))
      (dolist (w (list w3 w2 w1))
        (when (native-window-live-p w)
          (window-close-request w eng)))
      (pump s 2))))

;;; ---------------------------------------------------------------------------
;;; 2. Single-Commit session-step & 0 B Idle Allocation Gate
;;; ---------------------------------------------------------------------------

(defun single-commit-and-idle-tests (s)
  (let* ((eng (session-engine s))
         (b (session-backend s))
         (fp (session-front-panel s))
         (w (invoke-command 'open-settings nil)))
    (unwind-protect
         (progn
           (generix.notifications:dismiss-notification :all)
           (pump s 6)

           ;; Dirty both engine AND front-panel simultaneously -> single session-step commits ONCE.
           (let ((f0 (engine-frame-count eng))
                 (c0 (backend-commit-count b)))
             (setf (front-panel-dirty-p fp) t)
             (engine-mark-dirty eng)
             (session-step s :timeout-ms 0)
             (check "Dirty engine + HUD sync in one session-step commits exactly once (not twice)"
               (and (= (engine-frame-count eng) (1+ f0))
                    (= (backend-commit-count b) (1+ c0)))))

           ;; Inject HAL pointer motion + button event that triggers input + HUD sync -> at most 1 commit!
           (let* ((e (window-entry w))
                  (cx (+ (surface-entry-x e) 20))
                  (cy (+ (surface-entry-y e) 40))
                  (f0 (engine-frame-count eng))
                  (c0 (backend-commit-count b)))
             (inject-motion b cx cy)
             (inject-button b 272 1 0)
             (inject-button b 272 0 0)
             (session-step s :timeout-ms 0)
             (check "HAL input burst + HUD sync in one session-step commits at most once"
               (and (<= (- (engine-frame-count eng) f0) 1)
                    (<= (- (backend-commit-count b) c0) 1)
                    (= (- (engine-frame-count eng) f0)
                       (- (backend-commit-count b) c0)))))

           ;; 0 B idle allocation gate across 4096 idle session-steps!
           (generix.notifications:dismiss-notification :all)
           (let ((prev-widget-poll (generix.session::next-widget-poll s)))
             (unwind-protect
                  (progn
                    (setf (generix.session::next-widget-poll s) most-positive-fixnum)
                    (dotimes (i 64) (session-step s :timeout-ms 0))
                    (sb-ext:gc :full t)
                    (let ((f0 (engine-frame-count eng))
                          (before (sb-ext:get-bytes-consed)))
                      (dotimes (i 4096)
                        (session-step s :timeout-ms 0))
                      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "4096 idle session-steps allocate 0 B (~D B) and emit 0 commits" bytes)
                          (and (zerop bytes)
                               (= f0 (engine-frame-count eng)))))))
               (setf (generix.session::next-widget-poll s) prev-widget-poll))))
      (when (native-window-live-p w)
        (window-close-request w eng))
      (pump s 2))))

;;; ---------------------------------------------------------------------------
;;; 3. %update-mouse-doc-for-point Cache Hit 0 B Allocation Gate
;;; ---------------------------------------------------------------------------

(defun mouse-doc-cache-tests (s)
  (let* ((eng (session-engine s))
         (fp (session-front-panel s))
         (w (invoke-command 'open-settings nil)))
    (unwind-protect
         (progn
           (pump s 4)
           ;; Float window so both backdrop and window interior are cleanly exposed.
           (engine-set-floating eng (surface-entry-id (window-entry w)) t
                                :x 300 :y 120 :width 420 :height 320)
           (pump s 4)
           ;; Populate cache on backdrop (50, 50)
           (generix.session::%update-mouse-doc-for-point s 50.0f0 50.0f0)
           (let ((backdrop-doc (front-panel-mouse-doc-obj fp)))
             (check "Mouse-doc populates backdrop description on first hit"
               (not (null (search "BACKDROP" backdrop-doc))))
             ;; Warm up & measure 1024 repeated pointer-motion calls across backdrop
             (dotimes (i 32)
               (generix.session::%update-mouse-doc-for-point s (+ 50.0f0 (float (mod i 10) 1.0f0)) 50.0f0))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (dotimes (i 1024)
                 (generix.session::%update-mouse-doc-for-point s (+ 50.0f0 (float (mod i 10) 1.0f0)) 50.0f0))
               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                 (check (format nil "1024 repeated %update-mouse-doc-for-point backdrop hits allocate 0 B (~D B)" bytes)
                   (zerop bytes)))))

           ;; Move onto window titlebar -> cache misses and updates doc
           (generix.session::%update-mouse-doc-for-point s 420.0f0 132.0f0)
           (check "Moving pointer from backdrop onto window titlebar updates mouse-doc"
             (not (null (search "TITLEBAR" (front-panel-mouse-doc-obj fp)))))
           ;; Repeated motion along the same titlebar allocates 0 B!
           (dotimes (i 32)
             (generix.session::%update-mouse-doc-for-point s (+ 420.0f0 (float (mod i 8) 1.0f0)) 132.0f0))
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 1024)
               (generix.session::%update-mouse-doc-for-point s (+ 420.0f0 (float (mod i 8) 1.0f0)) 132.0f0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "1024 repeated %update-mouse-doc-for-point titlebar hits allocate 0 B (~D B)" bytes)
                 (zerop bytes)))))
      (when (native-window-live-p w)
        (window-close-request w eng))
      (pump s 2))))

;;; ---------------------------------------------------------------------------
;;; 4. fit-label Binary Search Accuracy
;;; ---------------------------------------------------------------------------

(defun fit-label-tests ()
  (let* ((short "Dev (2)")
         (long "Super-Long-Window-Title-For-Binary-Search-Fit-Label-Verification-0123456789-ABCDEFGHIJKLMNOP")
         (huge (make-string 140 :initial-element #\M)))
    (check "fit-label returns short string unchanged when it fits"
      (string= short (ov::fit-label short 500 :ui-small)))
    (check "fit-label returns empty string when max-w cannot fit even one char + '..'"
      (string= "" (ov::fit-label long 4 :ui-small)))
    (check "fit-label caps inputs > 96 chars cleanly"
      (let ((res (ov::fit-label huge 10000 :ui-small)))
        (= (length res) 96)))
    (check "fit-label binary search finds exact maximal width-fitting truncation across widths"
      (loop for max-w in '(25 40 65 90 120 160 220 300)
            always (let ((res (ov::fit-label long max-w :ui-small)))
                     (and (<= (measure-text res :font :ui-small) max-w)
                          (or (string= res "")
                              (string= res long)
                              (and (>= (length res) 3)
                                   (string= ".." (subseq res (- (length res) 2)))
                                   (let* ((plen (- (length res) 2))
                                          (next (concatenate 'string (subseq long 0 (1+ plen)) "..")))
                                     (> (measure-text next :font :ui-small) max-w))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. engine-surface-count High-Water Mark Shrinkage
;;; ---------------------------------------------------------------------------

(defun surface-count-shrink-tests (s)
  (let* ((eng (session-engine s))
         (base (engine-surface-count eng))
         (entries (loop for i from 1 to 10
                        collect (engine-register-native-window eng (format nil "Burst-~D" i)))))
    (check "Registering 10 burst windows raises engine-surface-count by at least 10"
      (>= (engine-surface-count eng) (+ base 10)))
    ;; Unregister the trailing 7 windows
    (dolist (e (nthcdr 3 entries))
      (engine-unregister-window eng (surface-entry-id e)))
    (check "Unregistering trailing 7 surfaces shrinks engine-surface-count immediately"
      (= (engine-surface-count eng) (+ base 3)))
    ;; Unregister the remaining 3 windows
    (dolist (e (subseq entries 0 3))
      (engine-unregister-window eng (surface-entry-id e)))
    (check "Unregistering all burst surfaces restores engine-surface-count to baseline"
      (= (engine-surface-count eng) base))))

;;; ---------------------------------------------------------------------------
;;; 6. Front Panel Non-Blocking Probes & Palette Caching / Candidate Limit
;;; ---------------------------------------------------------------------------

(defun wait-until (pred &optional (timeout-sec 2.0))
  (let ((deadline (+ (get-internal-real-time)
                     (truncate (* timeout-sec internal-time-units-per-second)))))
    (loop while (< (get-internal-real-time) deadline) do
      (when (funcall pred) (return t))
      (sleep 0.005))))

(defun front-panel-and-palette-tests (s)
  ;; Front Panel async single-flight audio probe
  (let* ((fp (session-front-panel s))
         (calls 0)
         (orig-pct generix.front-panel::*audio-cached-pct*)
         (orig-muted generix.front-panel::*audio-cached-muted*)
         (orig-ts generix.front-panel::*audio-last-poll-ts*)
         (orig-runner generix.front-panel::*wpctl-runner*)
         (orig-async *front-panel-async-probes-p*))
    (unwind-protect
         (progn
           (setf *front-panel-async-probes-p* t
                 generix.front-panel::*audio-cached-pct* 50
                 generix.front-panel::*audio-cached-muted* nil
                 generix.front-panel::*audio-last-poll-ts* 0
                 (front-panel-dirty-p fp) nil
                 generix.front-panel::*wpctl-runner*
                 (lambda (&rest args)
                   (declare (ignore args))
                   (incf calls)
                   (sleep 0.08)
                   "Volume: 0.77"))
           ;; Sync generation before triggering probe
           (generix.front-panel::panel-needs-paint-p fp)
           (setf (front-panel-dirty-p fp) nil)
           (let ((t0 (get-internal-real-time)))
             (multiple-value-bind (pct muted) (audio-get-state :async t)
               ;; Second call while in-flight must be single-flight (no duplicate thread)
               (audio-get-state :async t)
               (let ((elapsed-ms (/ (* 1000.0 (- (get-internal-real-time) t0))
                                    internal-time-units-per-second)))
                 (check (format nil "audio-get-state :async returns immediately (~,1F ms) with cached state" elapsed-ms)
                   (and (< elapsed-ms 50.0) (= pct 50) (null muted))))))
           (check "Background audio probe completes, updates cache to 77%, and runs single-flight (1 call)"
             (and (wait-until (lambda () (not generix.front-panel::*audio-probe-inflight-p*)) 2.0)
                  (= calls 1)
                  (multiple-value-bind (pct muted) (audio-get-state :async t)
                    (and (= pct 77) (null muted)))))
           (check "Changed background probe value marks Front Panel dirty"
             (generix.front-panel::panel-needs-paint-p fp))
           ;; Unchanged probe value must NOT re-dirty Front Panel
           (setf (front-panel-dirty-p fp) nil
                 generix.front-panel::*audio-last-poll-ts* 0)
           (audio-get-state :async t)
           (check "Unchanged background probe value leaves Front Panel clean"
             (and (wait-until (lambda () (not generix.front-panel::*audio-probe-inflight-p*)) 2.0)
                  (not (generix.front-panel::panel-needs-paint-p fp)))))
      (wait-until (lambda () (not generix.front-panel::*audio-probe-inflight-p*)) 2.0)
      (setf *front-panel-async-probes-p* orig-async
            generix.front-panel::*wpctl-runner* orig-runner
            generix.front-panel::*audio-cached-pct* orig-pct
            generix.front-panel::*audio-cached-muted* orig-muted
            generix.front-panel::*audio-last-poll-ts* orig-ts)))

  ;; Palette project-file cache + bounded candidate count
  (invalidate-project-files-cache)
  (let ((first-list (generix.palette::%collect-project-files))
        (second-list (generix.palette::%collect-project-files)))
    (check "%collect-project-files caches repository scan within TTL (EQ hit)"
      (and (consp first-list) (eq first-list second-list))))

  (let ((app (make-instance 'command-palette-app)))
    (setf (generix.palette::%palette-all-items app)
          (loop for i from 1 to 400
                collect (generix.palette::make-palette-item
                         :kind :cmd
                         :label (format nil "synthetic-command-~3,'0D" i)
                         :detail "Synthetic benchmark item"))
          (palette-query app) "")
    (generix.palette::%refilter-palette app)
    (check "Command Palette %refilter-palette bounds candidate count to *palette-result-limit*"
      (and (= (length (palette-results app)) *palette-result-limit*)
           (<= (length (palette-results app)) 120)))))

;;; ---------------------------------------------------------------------------
;;; 7. Software Rasterizer & Theme Optimization Correctness
;;; ---------------------------------------------------------------------------

(defun rasterizer-tests ()
  ;; Cached hovered bevel ramp in theme.lisp
  (check "Hovered window bevel ramp is pre-cached in *hovered-window-bevel-ramp*"
    (typep generix.theme::*hovered-window-bevel-ramp* 'bevel-ramp))

  ;; Odd-sized backdrop tiling (sz=8 :weave and sz=24 :grid)
  (let ((canvas (make-rgba-canvas 41 31)))
    (unwind-protect
         (dolist (pat '(:weave :grid :stipple :parens :linen))
           (let ((th (find-theme :motif-crimson))
                 (old-pat (theme-backdrop-pattern (find-theme :motif-crimson))))
             (unwind-protect
                  (progn
                    (setf (theme-backdrop-pattern th) pat)
                    (multiple-value-bind (tile sz) (generix.theme::theme-backdrop-tile th)
                      (render-backdrop-canvas th canvas)
                      (check (format nil "render-backdrop-canvas ~S tiles pixel-identically on 41x31 canvas" pat)
                        (loop for y below 31 always
                          (loop for x below 41 always
                            (= (aref tile (+ (mod x sz) (* sz (mod y sz))))
                               (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* 41 y))))))))))
               (setf (theme-backdrop-pattern th) old-pat))))
      (destroy-rgba-canvas canvas)))

  ;; canvas-fill-drop-shadow matches exact pixel-over reference
  (let ((c-opt (make-rgba-canvas 40 32))
        (c-ref (make-rgba-canvas 40 32)))
    (unwind-protect
         (progn
           (canvas-clear c-opt #x3A5872FF)
           (canvas-clear c-ref #x3A5872FF)
           (canvas-fill-drop-shadow c-opt 8 6 16 12 :offset-x 3 :offset-y 4 :spread 3 :alpha 110)
           ;; Reference computation using pixel-over
           (let ((sap (canvas-sap c-ref))
                 (inner (ash 110 24))
                 (outer (ash (round 110 3) 24)))
             (loop for py from (- (+ 6 4) 3) below (+ 6 4 12 3) do
               (loop for px from (- (+ 8 3) 3) below (+ 8 3 16 3)
                     unless (and (<= 8 px) (< px 24) (<= 6 py) (< py 18))
                       do (let ((i (* 4 (+ (* py 40) px))))
                            (setf (sb-sys:sap-ref-32 sap i)
                                  (generix.canvas::pixel-over
                                   (if (and (<= 11 px) (< px 27) (<= 10 py) (< py 22))
                                       inner outer)
                                   (sb-sys:sap-ref-32 sap i) 255))))))
           (check "Optimized canvas-fill-drop-shadow is bit-for-bit identical to pixel-over reference"
             (loop for i below (* 40 32)
                   always (= (sb-sys:sap-ref-32 (canvas-sap c-opt) (* i 4))
                             (sb-sys:sap-ref-32 (canvas-sap c-ref) (* i 4))))))
      (destroy-rgba-canvas c-opt)
      (destroy-rgba-canvas c-ref)))

  ;; backend-fb opaque 1:1 blit fast path
  (let ((b (fb:make-lisp-framebuffer-backend :width 16 :height 12)))
    (unwind-protect
         (progn
           (backend-start b)
           (let ((tex (backend-create-texture b 4 4))
                 (pixels (make-array 16 :element-type '(unsigned-byte 32) :initial-element #xFF336699)))
             (sb-sys:with-pinned-objects (pixels)
               (backend-upload-texture b tex 0 0 4 4 (sb-sys:vector-sap pixels) 16))
             (let ((r (gethash tex (generix.fb-backend::textures b))))
               (check "Full opaque upload marks backend-fb raster as opaque-p"
                 (generix.fb-backend::raster-opaque-p r)))
             (let ((p (backend-begin-frame b 1)))
               (frame-buffer-emit-clear p 64 #x112233FF)
               (frame-buffer-emit-textured-quad p 64 tex 5.0f0 3.0f0 4.0f0 4.0f0)
               (fb:backend-submit-frame b p))
             (check "backend-fb opaque 1:1 draw-quad blits exact pixels"
               (and (= #xFF336699 (sb-sys:sap-ref-32 (fb:fb-framebuffer-sap b) (+ (* 3 (fb:fb-stride b)) (* 5 4))))
                    (= #xFF336699 (sb-sys:sap-ref-32 (fb:fb-framebuffer-sap b) (+ (* 6 (fb:fb-stride b)) (* 8 4))))
                    (= #xFF112233 (sb-sys:sap-ref-32 (fb:fb-framebuffer-sap b) (+ (* 2 (fb:fb-stride b)) (* 4 4))))))))
      (backend-stop b))))

(with-checks ("Perf Compositor Wave 2C")
  (fit-label-tests)
  (rasterizer-tests)
  (call-with-session
   (lambda (s)
     (targeted-dirty-tests s)
     (single-commit-and-idle-tests s)
     (mouse-doc-cache-tests s)
     (surface-count-shrink-tests s)
     (front-panel-and-palette-tests s))))
