;;;; Regression tests for Wave 5C: Multi-Monitor Per-Output Chrome, HiDPI Backing Support,
;;;; and 0 B Idle Allocation with Heterogeneous Outputs.
;;;;
;;;; Run from repo root after building mock and font shims:
;;;;   make test-perf-multimon-hidpi
;;;;   # or:
;;;;   HOME=/tmp/generix-test-perf-multimon-hidpi sbcl --noinform --non-interactive \
;;;;     --load tests/test-perf-multimon-hidpi.lisp

(require :sb-posix)
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-multimon-hidpi-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:ov #:generix.overview)))
(in-package #:generix.perf-multimon-hidpi-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; Texture Lifecycle Spy & Committed Frame Draw-Op Inspector
;;; ---------------------------------------------------------------------------

(defvar *tex-sizes* nil
  "When bound to a hash-table, maps created texture handle -> (width . height).")

(defvar *tex-destroyed* nil
  "When bound to a hash-table, marks destroyed texture handle -> T.")

(defmethod backend-create-texture :around ((backend c-hal-backend) w h)
  (let ((tex (call-next-method)))
    (when *tex-sizes*
      (setf (gethash tex *tex-sizes*) (cons w h)))
    tex))

(defmethod backend-destroy-texture :before ((backend c-hal-backend) tex)
  (when *tex-destroyed*
    (setf (gethash tex *tex-destroyed*) t)))

(defun pump (s &optional (n 4))
  (loop repeat n do (session-step s :timeout-ms 0)))

(defun read-committed-quads (backend)
  "Return a list of (HANDLE X Y W H) for every HAL_OP_TEXTURED_QUAD in the active committed frame."
  (let* ((ctx (c-hal-backend-ctx backend))
         (layout (c-hal-backend-layout backend))
         (swap-sap (generix.hal::%hal-get-frame-swap ctx))
         (active-idx (logand (sb-sys:sap-ref-32 swap-sap (generix.hal::hal-layout-swap-off-active layout)) 1))
         (fbuf-sap (sb-sys:sap+ swap-sap
                                (+ (generix.hal::hal-layout-swap-off-buf0 layout)
                                   (* active-idx (generix.hal::hal-layout-swap-buf-stride layout)))))
         (off-ops (generix.hal::hal-layout-fbuf-off-ops layout))
         (count (frame-buffer-op-count fbuf-sap))
         (quads nil))
    (dotimes (i count (nreverse quads))
      (let* ((off (+ off-ops (* i generix.hal::+hal-draw-op-size+)))
             (kind (sb-sys:sap-ref-32 fbuf-sap off)))
        (when (= kind +hal-op-textured-quad+)
          (push (list (sb-sys:sap-ref-64 fbuf-sap (+ off 8))
                      (sb-sys:sap-ref-single fbuf-sap (+ off 16))
                      (sb-sys:sap-ref-single fbuf-sap (+ off 20))
                      (sb-sys:sap-ref-single fbuf-sap (+ off 24))
                      (sb-sys:sap-ref-single fbuf-sap (+ off 28)))
                quads))))))

(defun quad-matches-p (quads handle x y w h)
  (find-if (lambda (q)
             (and (= (first q) handle)
                  (= (second q) (float x 1.0f0))
                  (= (third q) (float y 1.0f0))
                  (= (fourth q) (float w 1.0f0))
                  (= (fifth q) (float h 1.0f0))))
           quads))

(defun configure-two-heads (backend &key (w1 1920) (h1 1080) (scale1 1.0f0) (en1 t)
                                         (x2 1920) (y2 0) (w2 2160) (h2 3840) (scale2 2.0f0) (en2 t))
  "Apply a 2-head mock HAL configuration with explicit physical mode sizes and HiDPI scales."
  (let* ((probed (backend-probe-outputs backend))
         (heads (copy-tree probed))
         (h-one (first heads))
         (h-two (second heads)))
    (setf (getf h-one :x) 0
          (getf h-one :y) 0
          (getf h-one :width) w1
          (getf h-one :height) h1
          (getf h-one :scale) (float scale1 1.0f0)
          (getf h-one :transform) 0
          (getf h-one :enabled) en1
          (getf h-two :x) x2
          (getf h-two :y) y2
          (getf h-two :width) w2
          (getf h-two :height) h2
          (getf h-two :scale) (float scale2 1.0f0)
          (getf h-two :transform) 0
          (getf h-two :enabled) en2)
    (backend-apply-output-config backend heads)))

;;; ---------------------------------------------------------------------------
;;; 1. HiDPI Scale Helper Unit Checks
;;; ---------------------------------------------------------------------------

(defun hidpi-helper-tests ()
  (let ((o-1x (generix.tier1::make-output-entry :scale-fp +output-scale-fp-one+))
        (o-15x (generix.tier1::make-output-entry :scale-fp 98304))
        (o-2x (generix.tier1::make-output-entry :scale-fp (* 2 +output-scale-fp-one+)))
        (o-zero (generix.tier1::make-output-entry :scale-fp 0)))
    (check "output-scale-factor maps 16.16 scale-fp accurately and clamps <= 1.0x"
      (and (= 1.0f0 (output-scale-factor nil))
           (= 1.0f0 (output-scale-factor o-zero))
           (= 1.0f0 (output-scale-factor o-1x))
           (= 1.5f0 (output-scale-factor o-15x))
           (= 2.0f0 (output-scale-factor o-2x))))
    (check "scale-logical-px is exact identity at 1.0x and scales cleanly for 1.5x / 2.0x"
      (and (= 1920 (scale-logical-px 1920 +output-scale-fp-one+))
           (= 1080 (scale-logical-px 1080 +output-scale-fp-one+))
           (= 2160 (scale-logical-px 1080 (* 2 +output-scale-fp-one+)))
           (= 3840 (scale-logical-px 1920 (* 2 +output-scale-fp-one+)))
           (= 1920 (scale-logical-px 1280 98304))
           (= 100  (scale-logical-px 100 0))
           (= 2    (scale-logical-px 0 (* 2 +output-scale-fp-one+)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Heterogeneous Multi-Monitor Chrome, HiDPI Scaling, Disconnect & 0 B Idle
;;; ---------------------------------------------------------------------------

(defun multimon-hidpi-session-tests (s)
  (let* ((eng (session-engine s))
         (be (session-backend s))
         (orig-motion (setting-value :ui-motion-profile))
         (probed (backend-probe-outputs be))
         (id1 (getf (first probed) :id))
         (id2 (getf (second probed) :id)))
    (unwind-protect
         (progn
           (setf (setting-value :ui-motion-profile :by :test) :instant)

           ;; A) Heterogeneous 2-monitor setup:
           ;;    Output 1: 1920x1080 @ 1.0x (landscape)
           ;;    Output 2: 1080x1920 logical @ 2.0x (2160x3840 physical portrait HiDPI)
           (check "Apply heterogeneous 2-output config (1920x1080@1x + 1080x1920@2x)"
             (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                     :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0))
           (pump s 4)
           (engine-tick eng :force-commit t)

           (let* ((o1 (engine-find-output eng id1))
                  (o2 (engine-find-output eng id2))
                  (btex1 (engine-output-backdrop-texture eng id1))
                  (btex2 (engine-output-backdrop-texture eng id2))
                  (quads (read-committed-quads be)))
             (check "Tier 1 records exact logical extents and 16.16 scale-fp for both outputs"
               (and o1 o2
                    (= 1920 (output-entry-width o1))
                    (= 1080 (output-entry-height o1))
                    (= +output-scale-fp-one+ (output-entry-scale-fp o1))
                    (= 1080 (output-entry-width o2))
                    (= 1920 (output-entry-height o2))
                    (= (* 2 +output-scale-fp-one+) (output-entry-scale-fp o2))))
             (check "%sync-backdrop allocates distinct per-output textures at 1920x1080 and 2160x3840 (2x physical)"
               (and (/= btex1 +hal-handle-null+)
                    (/= btex2 +hal-handle-null+)
                    (/= btex1 btex2)
                    (= (engine-backdrop-texture eng) btex1)
                    (equal '(1920 . 1080) (gethash btex1 *tex-sizes*))
                    (equal '(2160 . 3840) (gethash btex2 *tex-sizes*))))
             (check "emit-desktop-layout emits each output's own backdrop texture at its exact logical rect"
               (and (quad-matches-p quads btex1 0 0 1920 1080)
                    (quad-matches-p quads btex2 1920 0 1080 1920))))

           ;; B) Per-output Lock Screen covers both monitors without stretching primary onto portrait secondary
           (invoke-command 'lock-session nil)
           (pump s 4)
           (engine-tick eng :force-commit t)
           (let* ((ltex1 (engine-output-lock-texture eng id1))
                  (ltex2 (engine-output-lock-texture eng id2))
                  (quads (read-committed-quads be)))
             (check "%sync-lock-screen creates distinct per-output lock textures at 1920x1080 and 2160x3840"
               (and (engine-locked-p eng)
                    (/= ltex1 +hal-handle-null+)
                    (/= ltex2 +hal-handle-null+)
                    (/= ltex1 ltex2)
                    (= (engine-lock-texture eng) ltex1)
                    (equal '(1920 . 1080) (gethash ltex1 *tex-sizes*))
                    (equal '(2160 . 3840) (gethash ltex2 *tex-sizes*))))
             (check "Locked frame emits distinct lock quads at each output's exact logical rect"
               (and (quad-matches-p quads ltex1 0 0 1920 1080)
                    (quad-matches-p quads ltex2 1920 0 1080 1920)))
             (invoke-command 'unlock-session nil)
             (pump s 4)
             (check "unlock-session releases both per-output lock textures and clears Tier 1 lock handles"
               (and (not (engine-locked-p eng))
                    (gethash ltex1 *tex-destroyed*)
                    (gethash ltex2 *tex-destroyed*)
                    (= (engine-lock-texture eng) +hal-handle-null+)
                    (= (engine-output-lock-texture eng id1) +hal-handle-null+)
                    (= (engine-output-lock-texture eng id2) +hal-handle-null+)
                    (null (generix.session::%session-lock-outputs s)))))

           ;; C) Per-output Mission Control Overview covers both monitors and cleans up on exit
           (invoke-command 'toggle-mission-control nil)
           (pump s 4)
           (engine-tick eng :force-commit t)
           (let* ((otex1 (engine-output-overview-texture eng id1))
                  (otex2 (engine-output-overview-texture eng id2))
                  (quads (read-committed-quads be)))
             (check "%sync-overview covers primary (1920x1080) and HiDPI secondary (2160x3840) during Mission Control"
               (and (ov:overview-visible-p (session-overview s))
                    (/= otex1 +hal-handle-null+)
                    (/= otex2 +hal-handle-null+)
                    (/= otex1 otex2)
                    (= (engine-overview-texture eng) otex1)
                    (equal '(1920 . 1080) (gethash otex1 *tex-sizes*))
                    (equal '(2160 . 3840) (gethash otex2 *tex-sizes*))))
             (check "Mission Control frame emits overview chrome on primary and cover on secondary"
               (and (quad-matches-p quads otex1 0 0 1920 1080)
                    (quad-matches-p quads otex2 1920 0 1080 1920)))
             (invoke-command 'toggle-mission-control nil)
             (pump s 4)
             (check "Closing Mission Control releases primary and secondary overview textures cleanly"
               (and (not (ov:overview-visible-p (session-overview s)))
                    (gethash otex1 *tex-destroyed*)
                    (gethash otex2 *tex-destroyed*)
                    (= (engine-overview-texture eng) +hal-handle-null+)
                    (= (engine-output-overview-texture eng id1) +hal-handle-null+)
                    (= (engine-output-overview-texture eng id2) +hal-handle-null+)
                    (null (generix.session::%session-overview-outputs s)))))

           ;; D) Hot-changing Output 2's scale 1.0x -> 2.0x rebuilds ONLY Output 2
           (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                   :x2 1920 :y2 0 :w2 1080 :h2 1920 :scale2 1.0f0)
           (pump s 4)
           (let ((btex1-before (engine-output-backdrop-texture eng id1))
                 (btex2-1x (engine-output-backdrop-texture eng id2)))
             (check "Output 2 at 1.0x has 1080x1920 backdrop texture"
               (equal '(1080 . 1920) (gethash btex2-1x *tex-sizes*)))
             (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                     :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0)
             (pump s 4)
             (let ((btex1-after (engine-output-backdrop-texture eng id1))
                   (btex2-2x (engine-output-backdrop-texture eng id2)))
               (check "Hot-changing Output 2 scale 1.0x->2.0x rebuilds Output 2 to 2160x3840 while leaving Output 1 untouched"
                 (and (= btex1-before btex1-after)
                      (/= btex2-1x btex2-2x)
                      (gethash btex2-1x *tex-destroyed*)
                      (equal '(2160 . 3840) (gethash btex2-2x *tex-sizes*))))))

           ;; E) Disconnecting Output 2 destroys its backdrop, lock, and overview textures (zero leaks)
           (invoke-command 'lock-session nil)
           (pump s 4)
           (let ((btex2-pre (engine-output-backdrop-texture eng id2))
                 (ltex2-pre (engine-output-lock-texture eng id2)))
             (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                     :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0 :en2 nil)
             (pump s 4)
             (check "Disconnecting Output 2 while locked destroys its backdrop and lock textures"
               (and (null (engine-find-output eng id2))
                    (gethash btex2-pre *tex-destroyed*)
                    (gethash ltex2-pre *tex-destroyed*)
                    (= 1 (length (generix.session::%session-backdrop-outputs s)))
                    (= 1 (length (generix.session::%session-lock-outputs s))))))
           (invoke-command 'unlock-session nil)
           (pump s 4)

           ;; Re-enable Output 2, open Mission Control, then disconnect Output 2 while overview is open
           (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                   :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0 :en2 t)
           (pump s 4)
           (invoke-command 'toggle-mission-control nil)
           (pump s 4)
           (let ((otex2-pre (engine-output-overview-texture eng id2)))
             (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                     :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0 :en2 nil)
             (pump s 4)
             (check "Disconnecting Output 2 during Mission Control destroys its secondary overview texture"
               (and (/= otex2-pre +hal-handle-null+)
                    (gethash otex2-pre *tex-destroyed*)
                    (null (generix.session::%session-overview-outputs s)))))
           (invoke-command 'toggle-mission-control nil)
           (pump s 4)

           ;; F) Restore 2 heterogeneous outputs & verify 0 B idle allocation across 4096 session-steps
           (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                   :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0 :en2 t)
           (pump s 8)
           (generix.notifications:dismiss-notification :all)
           (let ((prev-widget-poll (generix.session::next-widget-poll s)))
             (unwind-protect
                  (progn
                    (setf (generix.session::next-widget-poll s) most-positive-fixnum)
                    (let ((quota-pkg (find-package :generix.ai-quota)))
                      (when quota-pkg
                        (let ((sym (find-symbol "*NEXT-CHECK*" quota-pkg)))
                          (when (and sym (boundp sym))
                            (setf (symbol-value sym) most-positive-fixnum)))))
                    (let ((sw-pkg (find-package :generix.switchyard-app)))
                      (when sw-pkg
                        (let ((sym (find-symbol "*NEXT-POLL*" sw-pkg)))
                          (when (and sym (boundp sym))
                            (setf (symbol-value sym) most-positive-fixnum)))))
                    (pump s 64)
                    (sb-ext:gc :full t)
                    (sb-impl::run-pending-finalizers)
                    (sb-ext:gc :full t)
                    (let ((f0 (engine-frame-count eng))
                          (before (sb-ext:get-bytes-consed)))
                      (dotimes (i 4096)
                        (session-step s :timeout-ms 0))
                      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "4096 idle session-steps with 2 heterogeneous outputs allocate 0 B (~D B)" bytes)
                          (and (zerop bytes)
                               (= f0 (engine-frame-count eng))))))
                    (dotimes (i 8)
                      (engine-tick eng :force-commit t))
                    (let ((before (sb-ext:get-bytes-consed)))
                      (dotimes (i 60)
                        (engine-tick eng :force-commit t))
                      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "60 forced multi-output engine-ticks allocate 0 B (~D B)" bytes)
                          (zerop bytes)))))
               (setf (generix.session::next-widget-poll s) prev-widget-poll))))
      (setf (setting-value :ui-motion-profile :by :test) orig-motion))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Wave 5C Multi-Monitor Per-Output Chrome & HiDPI")
  (hidpi-helper-tests)
  (with-temp-dir (dir "perf-multimon-hidpi-")
    (let ((old-home (uiop:getenv "HOME"))
          (old-xdg (uiop:getenv "XDG_CONFIG_HOME"))
          (old-outs (uiop:getenv "GENERIX_HEADLESS_OUTPUTS"))
          (*tex-sizes* (make-hash-table :test #'eql))
          (*tex-destroyed* (make-hash-table :test #'eql)))
      (unwind-protect
           (progn
             (sb-posix:setenv "HOME" (namestring dir) 1)
             (sb-posix:setenv "XDG_CONFIG_HOME" (namestring (merge-pathnames ".config/" dir)) 1)
             (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "2" 1)
             (let ((s (make-workspace-session :library "build/libhal_mock.so"
                                              :nested-p nil :headless-p t
                                              :width 1920 :height 1080
                                              :launch-listener-p nil
                                              :launch-inspector-p nil)))
               (unwind-protect (multimon-hidpi-session-tests s)
                 (destroy-desktop-session s))))
        (if old-home (sb-posix:setenv "HOME" old-home 1) (sb-posix:unsetenv "HOME"))
        (if old-xdg (sb-posix:setenv "XDG_CONFIG_HOME" old-xdg 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))
        (if old-outs (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" old-outs 1)
            (sb-posix:unsetenv "GENERIX_HEADLESS_OUTPUTS"))))))
