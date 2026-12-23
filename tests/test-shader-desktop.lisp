;;;; Phase 2 Integration, Idle Allocation, Fault Guard & Visual Capture Test Suite
;;;; for Generix's Live Desktop Procedural Shader Backdrops & Workbench Shader Playground.
;;;;
;;;; Run standalone from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-shader-desktop.lisp

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.shader-desktop-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:sh #:generix.shader)
                    (#:shal #:generix.shader-hal)))
(in-package #:generix.shader-desktop-tests)

(defvar *session* nil)
(defvar *win* nil)
(defvar *app* nil)
(defvar *wlroots-p* nil)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

(defun pump (&optional (count 4) (timeout-ms nil))
  (let ((ms (or timeout-ms (if *wlroots-p* 8 0))))
    (dotimes (i count)
      (session-step *session* :timeout-ms ms))))

(defun find-id (id &optional (node (and *app* (ui-app-root *app*))))
  (cond
    ((null node) nil)
    ((equal id (ui-id node)) node)
    ((typep node 'ui-container)
     (loop for kid in (ui-children node) thereis (find-id id kid)))
    (t nil)))

(defun all-nodes (&optional (node (and *app* (ui-app-root *app*))))
  (when node
    (cons node (and (typep node 'ui-container)
                    (mapcan #'all-nodes (copy-list (ui-children node)))))))

(defun click-node (node &optional (button 272))
  (assert node () "Expected retained UI node to click")
  (let* ((root (ui-app-root *app*))
         (entry (window-entry *win*))
         (sx (float (+ (surface-entry-x entry) (generix.ui::root-origin-x root)
                       (ui-x node) (max 4 (floor (ui-w node) 2))) 1.0f0))
         (sy (float (+ (surface-entry-y entry) (generix.ui::root-origin-y root)
                       (ui-y node) (max 4 (floor (ui-h node) 2))) 1.0f0))
         (be (session-backend *session*)))
    (hal-inject-pointer-motion be sx sy)
    (pump 2 0)
    (hal-inject-pointer-button be button 1 0)
    (pump 2 0)
    (hal-inject-pointer-button be button 0 0)
    (pump 4 0)))

(defun canvas-sample-signature (canvas)
  "Return (VALUES DISTINCT-OCTETS CENTER-BGRA32 GRID-HASH) sampled across CANVAS."
  (when (and canvas (plusp (canvas-pixel-width canvas)) (plusp (canvas-pixel-height canvas)))
    (let* ((w (canvas-pixel-width canvas))
           (h (canvas-pixel-height canvas))
           (stride (canvas-stride canvas))
           (sap (canvas-sap canvas))
           (step-x (max 1 (floor w 32)))
           (step-y (max 1 (floor h 32)))
           (seen (make-array 256 :element-type 'bit :initial-element 0))
           (hash 2166136261))
      (loop for py from 0 below h by step-y do
        (let ((row (* py stride)))
          (loop for px from 0 below w by step-x do
            (let ((p32 (sb-sys:sap-ref-32 sap (+ row (* px 4)))))
              (setf (sbit seen (ldb (byte 8 0) p32)) 1
                    (sbit seen (ldb (byte 8 8) p32)) 1
                    (sbit seen (ldb (byte 8 16) p32)) 1
                    hash (logand #xFFFFFFFF (* (logxor hash p32) 16777619)))))))
      (let* ((cx (floor w 2))
             (cy (floor h 2))
             (center (sb-sys:sap-ref-32 sap (+ (* cy stride) (* cx 4)))))
        (values (count 1 seen) center hash)))))

(defun backdrop-canvas-of (session)
  (let ((ob (first (generix.session::%session-backdrop-outputs session))))
    (or (and ob (generix.session::ob-canvas ob))
        (generix.session::%session-backdrop-canvas session))))

(defun backdrop-sample-signature (session)
  "Sample distinct octets and an unoccluded upper-left-quadrant pixel (avoiding the center desktop crest)
from SESSION's backdrop canvas (or captured frame if GPU FBO)."
  (let ((c (backdrop-canvas-of session)))
    (if c
        (let* ((w (canvas-pixel-width c))
               (h (canvas-pixel-height c))
               (sx (floor w 6))
               (sy (floor h 6))
               (px (sb-sys:sap-ref-32 (canvas-sap c) (+ (* sy (canvas-stride c)) (* sx 4)))))
          (values (nth-value 0 (canvas-sample-signature c)) px))
        (multiple-value-bind (rgba w h)
            (backend-capture-rgba (session-backend session)
                                  (engine-output-id (session-engine session)))
          (if (and rgba (plusp w) (plusp h))
              (let* ((sx (floor w 6))
                     (sy (floor h 6))
                     (off (* 4 (+ (* sy w) sx)))
                     (r (aref rgba off))
                     (g (aref rgba (+ off 1)))
                     (b (aref rgba (+ off 2)))
                     (a (aref rgba (+ off 3))))
                (values (distinct-octet-count rgba)
                        (logior (ash a 24) (ash r 16) (ash g 8) b)))
              (values 0 0))))))

(defun capture-desktop-png (path)
  "Capture a 1280x800 PNG from the live headless wlroots session (or no-op cleanly under mock HAL)."
  (when *wlroots-p*
    (session-sync-workspace *session* :force t)
    (dotimes (i 4)
      (engine-tick (session-engine *session*))
      (sleep 0.015))
    (multiple-value-bind (p w h) (capture-session-png *session* path)
      (format t "~&Captured ~A (~Dx~D)~%" p w h)
      (and (probe-file path) (= w 1280) (= h 800)))))

(defun run-idle-allocation-gate (label &key app)
  "Verify strictly 0 B heap allocation across 4,096 steady-state idle session-step calls."
  (let* ((prev-widget-poll (generix.session::next-widget-poll *session*))
         (quota-pkg (find-package :generix.ai-quota))
         (quota-sym (and quota-pkg (find-symbol "*NEXT-CHECK*" quota-pkg)))
         (quota-bound-p (and quota-sym (boundp quota-sym)))
         (prev-quota (and quota-bound-p (symbol-value quota-sym)))
         (sy-pkg (find-package :generix.switchyard-app))
         (sy-sym (and sy-pkg (find-symbol "*NEXT-POLL*" sy-pkg)))
         (sy-bound-p (and sy-sym (boundp sy-sym)))
         (prev-sy (and sy-bound-p (symbol-value sy-sym))))
    (unwind-protect
         (progn
           (generix.notifications:dismiss-notification :all)
           (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
           (when quota-bound-p (setf (symbol-value quota-sym) most-positive-fixnum))
           (when sy-bound-p (setf (symbol-value sy-sym) most-positive-fixnum))
           (let ((fp (session-front-panel *session*)))
             (when fp
               (setf (generix.front-panel::lambda-pulse-until fp) 0)
               (generix.front-panel::update-lambda-led fp)))
           (pump 60 0)
           (let* ((root (and app (ui-app-root app)))
                  (paints (and root (ui-paint-count root)))
                  (uploads (and root (ui-upload-count root))))
             (sb-ext:gc :full t)
             (when (fboundp 'sb-impl::run-pending-finalizers)
               (funcall 'sb-impl::run-pending-finalizers))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (pump 4096 0)
               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                 (format t "~&[IDLE GATE] ~A: 4096 steps allocated ~D B~%" label bytes)
                 (check (format nil "~A: 4096 idle steps allocate 0 B~@[ with 0 repaints~]"
                                label (and root t))
                   (and (zerop bytes)
                        (or (null root)
                            (and (= paints (ui-paint-count root))
                                 (= uploads (ui-upload-count root))))))))))
      (setf (generix.session::next-widget-poll *session*) prev-widget-poll)
      (when quota-bound-p (setf (symbol-value quota-sym) prev-quota))
      (when sy-bound-p (setf (symbol-value sy-sym) prev-sy)))))

;;; ---------------------------------------------------------------------------
;;; 1. Live Desktop Procedural Backdrop Shader Tests & Visual Captures
;;; ---------------------------------------------------------------------------

(defun test-desktop-backdrop-shaders ()
  ;; Default setting must be NIL (classic canvas backdrop untouched)
  (check ":backdrop-shader defaults to NIL"
    (and (find-setting :backdrop-shader)
         (null (setting-value :backdrop-shader))))

  ;; Cycle command order: NIL -> :litho-archival -> :motif-woven-sheen -> :aurora-wave -> :cadr-blueprint -> NIL
  (let ((*shader-backdrop-animate-p* nil)
        (seen nil))
    (dotimes (i 5)
      (push (invoke-command 'cycle-backdrop-shader nil) seen))
    (check "cycle-backdrop-shader cycles through all 4 built-in backdrop presets and back to NIL"
      (equal (nreverse seen)
             '(:litho-archival :motif-woven-sheen :aurora-wave :cadr-blueprint nil))))

  ;; Render all 4 backdrop shaders under default/EGL backend AND explicit :cpu fallback
  (let ((*shader-backdrop-animate-p* nil))
    (switch-theme :litho-stone)
    (let ((*shader-backdrop-backend* :auto)
          (centers nil))
      (dolist (name '(:litho-archival :motif-woven-sheen :aurora-wave :cadr-blueprint))
        (invoke-command 'set-backdrop-shader name)
        (setf (generix.session::%session-backdrop-shader-time *session*) 2.0f0
              (generix.session::%session-backdrop-shader-dirty-p *session*) t)
        (pump 3)
        (multiple-value-bind (distinct center) (backdrop-sample-signature *session*)
          (push (cons name center) centers)
          (check (format nil "Desktop backdrop ~S renders non-uniform pixels (~D distinct octets)"
                         name distinct)
            (> distinct 12))))
      (check "Different desktop backdrop shaders produce distinct center pixel values"
        (> (length (remove-duplicates (mapcar #'cdr centers))) 1)))

    ;; Explicit pure-CL CPU fallback path
    (let ((*shader-backdrop-backend* :cpu))
      (invoke-command 'set-backdrop-shader :aurora-wave)
      (setf (generix.session::%session-backdrop-shader-time *session*) 1.5f0
            (generix.session::%session-backdrop-shader-dirty-p *session*) t)
      (pump 3)
      (multiple-value-bind (distinct _center) (backdrop-sample-signature *session*)
        (declare (ignore _center))
        (check (format nil "Explicit :CPU fallback renders :aurora-wave desktop backdrop (~D distinct octets)"
                       distinct)
          (> distinct 16))))

    ;; Capture Visual 1: :litho-stone + :litho-archival (1280x800)
    (switch-theme :litho-stone)
    (invoke-command 'set-backdrop-shader :litho-archival)
    (pump 6)
    (when *wlroots-p*
      (check "Captured build/shader-backdrop-litho.png (1280x800)"
        (capture-desktop-png "build/shader-backdrop-litho.png")))

    ;; Strict 4,096-step 0 B idle allocation gate with static shader backdrop active
    (run-idle-allocation-gate "Live desktop with :litho-archival shader backdrop")

    ;; Live hot-redefine + Fault Guard + recovery on active :litho-archival backdrop
    (let* ((prog (sh:find-shader :litho-archival))
           (orig-src (sh:shader-source-string prog))
           (orig-rev (sh:shader-revision prog)))
      (unwind-protect
           (progn
             (multiple-value-bind (_p ok-p err)
                 (sh:compile-shader-from-string
                  "(define-shader :litho-archival (:title \"Litho Hot Red\" :kind :backdrop :animated-p nil) (vec4 0.85 0.12 0.14 1.0))"
                  :name :litho-archival)
               (declare (ignore _p err))
               (pump 4)
               (multiple-value-bind (_d hot-center) (backdrop-sample-signature *session*)
                 (declare (ignore _d))
                 (let ((r (ldb (byte 8 16) hot-center))
                       (g (ldb (byte 8 8) hot-center))
                       (b (ldb (byte 8 0) hot-center)))
                   (check "Live hot-redefine of active :litho-archival backdrop updates pixels immediately"
                     (and ok-p
                          (> (sh:shader-revision prog) orig-rev)
                          (not (sh:shader-faulted-p prog))
                          (> r 180) (< g 60) (< b 60)))))
               ;; Inject deliberate compile error -> Fault Guard keeps last-good active!
               (let ((good-rev (sh:shader-revision prog)))
                 (multiple-value-bind (_p2 bad-ok bad-err)
                     (sh:compile-shader-from-string
                      "(define-shader :litho-archival (:title \"Broken\" :kind :backdrop) (vec4 totally-undefined-symbol 1.0))"
                      :name :litho-archival)
                   (declare (ignore _p2))
                   (pump 4)
                   (multiple-value-bind (_d2 guard-center) (backdrop-sample-signature *session*)
                     (declare (ignore _d2))
                     (let ((r (ldb (byte 8 16) guard-center))
                           (g (ldb (byte 8 8) guard-center)))
                       (check "Fault Guard keeps desktop alive & preserves last-good backdrop on compile error"
                         (and (not bad-ok)
                              (stringp bad-err) (plusp (length bad-err))
                              (sh:shader-faulted-p prog)
                              (= (sh:shader-revision prog) good-rev)
                              (> r 180) (< g 60))))))))
             ;; Recover back to original :litho-archival
             (multiple-value-bind (_p3 rec-ok _e3)
                 (sh:compile-shader-from-string orig-src :name :litho-archival)
               (declare (ignore _p3 _e3))
               (pump 4)
               (check "Recovery recompile clears Fault Guard on :litho-archival"
                 (and rec-ok (not (sh:shader-faulted-p prog)) (null (sh:shader-last-error prog))))))
        ;; Always guarantee original source restored
        (when (or (sh:shader-faulted-p prog)
                  (not (equal (sh:shader-source-string prog) orig-src)))
          (sh:compile-shader-from-string orig-src :name :litho-archival))))

    ;; Capture Visual 2: :motif-crimson + :aurora-wave (1280x800)
    (switch-theme :motif-crimson)
    (invoke-command 'set-backdrop-shader :aurora-wave)
    (setf (generix.session::%session-backdrop-shader-time *session*) 2.15f0
          (generix.session::%session-backdrop-shader-dirty-p *session*) t)
    (pump 6)
    (when *wlroots-p*
      (check "Captured build/shader-backdrop-aurora.png (1280x800)"
        (capture-desktop-png "build/shader-backdrop-aurora.png")))

    ;; Verify :backdrop-shader-scale (0.5x cuts target pixel area by 4x) & :shader-precision :mediump
    (unwind-protect
         (progn
           (invoke-command 'set-backdrop-shader :aurora-wave)
           (setf (setting-value :backdrop-shader-scale) 0.5f0
                 (setting-value :shader-precision) :mediump)
           (pump 4)
           (let* ((ob (first (generix.session::%session-backdrop-outputs *session*)))
                  (c-half (backdrop-canvas-of *session*))
                  (ow (engine-output-width (session-engine *session*)))
                  (oh (engine-output-height (session-engine *session*))))
             (check ":backdrop-shader-scale 0.5 + :shader-precision :mediump renders half-res backing cleanly"
               (and ob
                    (= (generix.session::ob-shader-scale ob) 0.5f0)
                    (or (and c-half
                             (= (canvas-pixel-width c-half) (max 64 (round (* ow 0.5f0))))
                             (= (canvas-pixel-height c-half) (max 64 (round (* oh 0.5f0)))))
                        (generix.session::ob-gpu-target-p ob))
                    (> (nth-value 0 (backdrop-sample-signature *session*)) 12)))))
      (setf (setting-value :backdrop-shader-scale) 1.0f0
            (setting-value :shader-precision) :auto))

    ;; Clear back to classic backdrop
    (invoke-command 'set-backdrop-shader nil)
    (pump 3)
    (check "set-backdrop-shader NIL restores classic canvas backdrop cleanly"
      (and (null (setting-value :backdrop-shader))
           (null (generix.session::%session-backdrop-shader-name *session*))))))

;;; ---------------------------------------------------------------------------
;;; 2. Workbench Shader Playground & Settings Studio Row Tests
;;; ---------------------------------------------------------------------------

(defun test-preview-driver-fault (preview lbuf)
  ;; Keep the actual registry, compiler, CPU renderer and widgets. Substitute
  ;; only the three EGL calls, without pumping events while a fake handle exists.
  (let* ((hooks '(shal:egl-shader-available-p shal:egl-shader-compile
                  shal:egl-shader-render-to-canvas))
         (originals (mapcar #'symbol-function hooks))
         (old-id (wb::shader-preview-egl-prog-id preview))
         (old-rev (sh:shader-revision (sh:find-shader :plasma-prism)))
         (gpu-draws 0))
    (unwind-protect
         (progn
           (setf (symbol-function 'shal:egl-shader-available-p) (constantly t)
                 (symbol-function 'shal:egl-shader-compile)
                 (lambda (source) (declare (ignore source)) (values nil "Synthetic driver rejection"))
                 (symbol-function 'shal:egl-shader-render-to-canvas)
                 (lambda (&rest args) (declare (ignore args)) (incf gpu-draws) t)
                 (wb::shader-preview-egl-prog-id preview) 77)
           (ed:buffer-replace-text lbuf "(vec4 1.0 0.0 0.0 1.0)")
           (multiple-value-bind (prog ok err) (wb::shader-playground-compile *app*)
             (check "Driver rejection follows registration, with the new preview still pending"
               (and ok (null err) (not (sh:shader-faulted-p prog))
                    (> (sh:shader-revision prog) old-rev)
                    (search "PENDING" (ui-label-text (find-id :shader-meta)))))
             (dolist (handle '(77 0))
               (setf (wb::shader-preview-egl-prog-id preview) handle)
               (wb::%render-shader-preview preview 16 16 (active-theme))
               (let ((meta (ui-label-text (find-id :shader-meta))))
                 (check (if (plusp handle)
                            "A stale GPU handle cannot substitute its pixels for the new revision"
                            "A driver fault without a cached handle also shows the current CPU revision")
                   (and (zerop gpu-draws)
                        (eq :cpu (wb:shader-preview-backend preview))
                        (= (sh:shader-revision prog) (wb::shader-preview-rendered-rev preview))
                        (= #xffff0000 (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview))))
                        (search (format nil "rev #~D  " (sh:shader-revision prog)) meta)
                        (search "CPU" meta)
                        (eq :err (led-state (find-id :shader-status-led)))
                        (equal "GLES3 FAULT" (ui-label-text (find-id :shader-status-badge)))
                        (ui-visible-p (find-id :shader-error-box))
                        (equal "Synthetic driver rejection" (ui-label-text (find-id :shader-error-label)))))))))
      (setf (wb::shader-preview-egl-prog-id preview) old-id)
      (mapc (lambda (name fn) (setf (symbol-function name) fn)) hooks originals))))

(defun test-workbench-shader-playground ()
  ;; Mode registration & zero key-chord collisions across all Workbench modes
  (let* ((modes (wb:list-workbench-modes))
         (spec (wb:find-workbench-mode :shaders))
         (chords (remove nil (mapcar #'wb::extension-key-chord modes))))
    (check "Workbench registers :shaders mode (Ctrl+8) with zero key-chord collisions"
      (and spec
           (string= "LispAmp" (wb:extension-label spec))
           (not (wb:find-workbench-mode :amp-shaders))
           (= 1 (count "LispAmp" modes :test #'equal :key #'wb:extension-label))
           (string-equal "Ctrl+8" (wb::extension-key-chord spec))
           (= (length chords) (length (remove-duplicates chords :test #'string-equal)))))
    (check "open-shader-playground command is registered"
      (not (null (find-command 'wb:open-shader-playground)))))

  ;; Open Shader Playground via public command
  (let* ((plasma-prog (sh:find-shader :plasma-prism))
         (orig-plasma-src (sh:shader-source-string plasma-prog)))
    (unwind-protect
         (progn
           (switch-theme :litho-stone)
           (setf *win* (invoke-command 'wb:open-shader-playground nil)
                 *app* (and *win* (native-window-app *win*)))
           (when (and *app* (wb:drawer-open-p *app*))
             (wb:toggle-drawer *app*))
           (pump 8)

           (check "open-shader-playground opens Super-Workbench in :shaders mode"
             (and *win* *app* (eq :shaders (wb:workbench-mode *app*))))

           (check "Shader Playground adds no extra ui-tab-view (uses ui-deck)"
             (equal (list (find-id :right))
                    (remove-if-not (lambda (n)
                                     (and (typep n 'ui-tab-view)
                                          (not (typep n 'wb::deck))))
                                   (all-nodes))))

           ;; Capture Visual 3: Workbench Shader Playground on :plasma-prism!
           (let ((preview (find-id :shader-preview)))
             (check "ui-shader-preview renders non-uniform live pixels on :plasma-prism"
               (and preview
                    (wb:shader-preview-canvas preview)
                    (> (nth-value 0 (canvas-sample-signature (wb:shader-preview-canvas preview))) 32)))
             (when *wlroots-p*
               (check "Captured build/shader-playground-demo.png (1280x800)"
                 (capture-desktop-png "build/shader-playground-demo.png")))

             ;; Switch presets and verify Lisp source, GLSL source, uniform sliders, and preview update
             (let ((plasma-sig (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
               (click-node (find-id :shader-preset-litho-archival))
               (pump 4)
               (let* ((lview (find-id :shader-lisp-editor))
                      (gview (find-id :shader-glsl-view))
                      (litho-sig (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                 (check "Switching preset to :litho-archival updates editor, GLSL, sliders, and preview"
                   (and (search ":litho-archival" (ed:buffer-text (wb:code-buffer lview)) :test #'char-equal)
                        (search "#version 300 es" (ed:buffer-text (wb:code-buffer gview)))
                        (find-id :shader-uniform-u-grain)
                        (/= litho-sig plasma-sig))))

               (click-node (find-id :shader-preset-aurora-wave))
               (pump 4)
               (check "Switching preset to :aurora-wave updates uniform sliders to u-speed/u-intensity"
                 (and (find-id :shader-uniform-u-speed)
                      (find-id :shader-uniform-u-intensity)))

               ;; Return to :plasma-prism and test GLSL deck toggle
               (click-node (find-id :shader-preset-plasma-prism))
               (pump 4)
               (click-node (find-id :shader-toggle-glsl))
               (pump 2)
               (check "GLSL toggle switches left ui-deck to read-only GLSL ES 3.00 view"
                 (= 1 (ui-selected-index (find-id :shader-editor-deck))))
               (click-node (find-id :shader-toggle-glsl))
               (pump 2)
               (check "GLSL toggle switches left ui-deck back to editable Lisp source"
                 (= 0 (ui-selected-index (find-id :shader-editor-deck))))

               ;; Live edit to custom solid bright green shader -> COMPILE -> preview turns green!
               (let ((lbuf (wb:code-buffer (find-id :shader-lisp-editor))))
                 (test-preview-driver-fault preview lbuf)
                 (ed:buffer-replace-text
                  lbuf
                  "(define-shader :plasma-prism (:title \"Custom Green\" :kind :effect :animated-p nil) (vec4 0.12 0.88 0.22 1.0))")
                 (click-node (find-id :shader-compile))
                 (pump 4)
                 (multiple-value-bind (_d green-center)
                     (canvas-sample-signature (wb:shader-preview-canvas preview))
                   (declare (ignore _d))
                   (let ((r (ldb (byte 8 16) green-center))
                         (g (ldb (byte 8 8) green-center))
                         (b (ldb (byte 8 0) green-center)))
                     (check "Editing shader buffer & clicking COMPILE updates live preview pixels"
                       (and (eq :ok (led-state (find-id :shader-status-led)))
                            (not (ui-visible-p (find-id :shader-error-box)))
                            (< r 70) (> g 190) (< b 90)))))

                 ;; Edit to broken Lisp -> COMPILE -> Fault Guard activates & preserves last-good green!
                 (ed:buffer-replace-text
                  lbuf
                  "(define-shader :plasma-prism (:title \"Broken\" :kind :effect) (vec4 missing-symbol 1.0))")
                 (click-node (find-id :shader-compile))
                 (pump 4)
                 (multiple-value-bind (_d2 guard-center)
                     (canvas-sample-signature (wb:shader-preview-canvas preview))
                   (declare (ignore _d2))
                   (let ((r (ldb (byte 8 16) guard-center))
                         (g (ldb (byte 8 8) guard-center)))
                     (check "Broken shader triggers Fault Guard UI while keeping last-good preview alive"
                       (and (eq :err (led-state (find-id :shader-status-led)))
                            (equal "FAULT · LAST GOOD" (ui-label-text (find-id :shader-status-badge)))
                            (ui-visible-p (find-id :shader-error-box))
                            (plusp (length (ui-label-text (find-id :shader-error-label))))
                            (< r 70) (> g 190)))))

                 ;; Restore original :plasma-prism and recompile -> full recovery!
                 (ed:buffer-replace-text lbuf orig-plasma-src)
                 (click-node (find-id :shader-compile))
                 (pump 4)
                 (check "Fixing broken shader & recompiling clears Fault Guard cleanly"
                   (and (eq :ok (led-state (find-id :shader-status-led)))
                        (not (ui-visible-p (find-id :shader-error-box)))
                        (> (nth-value 0 (canvas-sample-signature (wb:shader-preview-canvas preview))) 32))))

               ;; Uniform slider mutation updates preview cleanly
               (let* ((slider (find-id :shader-uniform-u-freq))
                      (before-hash (nth-value 2 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                 (check "Uniform slider for :u-freq is present" (not (null slider)))
                 (when slider
                   (generix.ui::set-slider slider (generix.ui::slider-high slider))
                   (pump 4)
                   (let ((after-hash (nth-value 2 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                     (check "Mutating :u-freq uniform slider updates rendered preview pixels"
                       (/= before-hash after-hash)))))

               ;; M2 Playground Render Scale & FPS Cap cycle buttons + telemetry readout
               (let ((full-w (shader-view-target-width preview))
                     (scale-btn (find-id :shader-scale-cycle))
                     (fps-btn (find-id :shader-fps-cycle)))
                 (check "Shader Playground meta readout includes live WxH and ms telemetry"
                   (let ((meta (ui-label-text (find-id :shader-meta))))
                     (and (plusp full-w)
                          (search (format nil "~Dx~D" full-w (shader-view-target-height preview)) meta)
                          (search "ms" meta))))
                 (click-node scale-btn)
                 (pump 4)
                 (let ((half-w (shader-view-target-width preview)))
                   (check "Render Scale cycle button switches 1.0x -> 0.5x and halves preview resolution"
                     (and (string= "0.5x" (ui-label-text scale-btn))
                          (= 0.5f0 (shader-view-render-scale preview))
                          (< half-w full-w))))
                 (click-node scale-btn)
                 (pump 4)
                 (check "Render Scale cycle button switches 0.5x -> 0.25x"
                   (and (string= "0.25x" (ui-label-text scale-btn))
                        (= 0.25f0 (shader-view-render-scale preview))))
                 (click-node scale-btn)
                 (pump 4)
                 (check "Render Scale cycle button wraps back to 1.0x"
                   (and (string= "1.0x" (ui-label-text scale-btn))
                        (= 1.0f0 (shader-view-render-scale preview))))
                 (click-node fps-btn)
                 (pump 2)
                 (check "FPS Cap cycle button switches 30 -> 60 -> 15 -> 30 FPS"
                   (and (string= "60 FPS" (ui-label-text fps-btn))
                        (= 60 (shader-view-fps-cap preview))
                        (progn (click-node fps-btn) (pump 2)
                               (and (string= "15 FPS" (ui-label-text fps-btn))
                                    (= 15 (shader-view-fps-cap preview))))
                        (progn (click-node fps-btn) (pump 2)
                               (and (string= "30 FPS" (ui-label-text fps-btn))
                                    (= 30 (shader-view-fps-cap preview)))))))

               ;; M2 Non-float uniform controls (:int stepper, :bool toggle, :vec4 color swatch/sliders)
               (let ((lbuf (wb:code-buffer (find-id :shader-lisp-editor))))
                 (ed:buffer-replace-text
                  lbuf
                  "(define-shader :plasma-prism
                     (:title \"Multi Uniform\" :kind :effect :animated-p nil
                      :uniforms ((u-tint :vec4 #(0.20 0.30 0.80 1.0))
                                 (u-steps :int 1 :min 1 :max 8 :step 1)
                                 (u-invert :bool nil)))
                     (let* ((f (* (float u-steps) 0.12))
                            (c (clamp (+ (swizzle u-tint rgb) (vec3 f)) 0.0 1.0))
                            (out (if u-invert (- (vec3 1.0) c) c)))
                       (vec4 out 1.0)))")
                 (click-node (find-id :shader-compile))
                 (pump 4)
                 (let ((r-slider (find-id :shader-uniform-u-tint-r))
                       (swatch (find-id :shader-uniform-swatch-u-tint))
                       (inc-btn (find-id :shader-uniform-inc-u-steps))
                       (int-val (find-id :shader-uniform-val-u-steps))
                       (bool-tog (find-id :shader-uniform-u-invert))
                       (c0 (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                   (check "Playground generates :vec4 swatch/RGB sliders, :int stepper, and :bool toggle"
                     (and r-slider swatch inc-btn int-val bool-tog
                          (string= "1" (ui-label-text int-val))
                          (string= "OFF" (ui-label-text bool-tog))))
                   (when (and r-slider inc-btn bool-tog)
                     (generix.ui::set-slider r-slider 100)
                     (pump 4)
                     (let ((c1 (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                       (click-node inc-btn)
                       (pump 4)
                       (let ((c2 (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                         (click-node bool-tog)
                         (pump 4)
                         (let ((c3 (nth-value 1 (canvas-sample-signature (wb:shader-preview-canvas preview)))))
                           (check "Mutating :vec4 color slider, :int stepper, and :bool toggle updates preview live"
                             (and (/= c0 c1)
                                  (string= "2" (ui-label-text int-val))
                                  (/= c1 c2)
                                  (string= "ON" (ui-label-text bool-tog))
                                  (/= c2 c3))))))))
                 ;; Restore original :plasma-prism
                 (ed:buffer-replace-text lbuf orig-plasma-src)
                 (click-node (find-id :shader-compile))
                 (pump 4))

               ;; APPLY BACKDROP & CLEAR buttons
               (let ((*shader-backdrop-animate-p* nil))
                 (click-node (find-id :shader-apply-backdrop))
                 (pump 4)
                 (check "APPLY BACKDROP sets :backdrop-shader to current playground shader"
                   (eq :plasma-prism (setting-value :backdrop-shader)))
                 (click-node (find-id :shader-clear-backdrop))
                 (pump 4)
                 (check "CLEAR button restores :backdrop-shader to NIL"
                   (null (setting-value :backdrop-shader))))

               ;; Settings Studio Shader Backdrop cycle button
               (wb:select-mode *app* :settings)
               (pump 4)
               (let ((cycle-btn (find-id :set-backdrop-shader-cycle)))
                 (check "Settings Studio displays Shader Backdrop cycle button"
                   (and cycle-btn (string= "Classic (Off)" (ui-label-text cycle-btn))))
                 (when cycle-btn
                   (let ((*shader-backdrop-animate-p* nil))
                     (funcall (generix.ui::button-on-click cycle-btn))
                     (pump 3)
                     (check "Settings Studio Shader Backdrop button activates :litho-archival"
                       (and (eq :litho-archival (setting-value :backdrop-shader))
                            (string= "Litho Archival" (ui-label-text cycle-btn))))
                     (invoke-command 'set-backdrop-shader nil)
                     (pump 2))))

               ;; Return to :shaders mode (paused) -> strict 4,096-step 0 B idle gate!
               (wb:select-mode *app* :shaders)
               (pump 6)
               (run-idle-allocation-gate "Workbench Shader Playground open & paused" :app *app*)

               ;; Window close cleans up off-heap preview canvas & EGL program handle with zero leaks!
               (let ((tracked-preview preview)
                     (tracked-app *app*))
                 (invoke-command 'close-window (window-entry *win*))
                 (setf *win* nil *app* nil)
                 (pump 4)
                 (check "Closing Workbench releases shader preview canvas, EGL program, and playground state"
                   (and (null (wb:shader-preview-canvas tracked-preview))
                        (zerop (wb::shader-preview-egl-prog-id tracked-preview))
                        (null (gethash tracked-app wb::*shader-playground-states*))))))))
      (when (and plasma-prog (not (equal (sh:shader-source-string plasma-prog) orig-plasma-src)))
        (sh:compile-shader-from-string orig-plasma-src :name :plasma-prism)))))

;;; ---------------------------------------------------------------------------
;;; 3. M2 Tier 0 GPU Sub-Quads & Reusable UI-SHADER-VIEW Widget Tests
;;; ---------------------------------------------------------------------------

(defun test-tier0-gpu-sub-quads ()
  ;; Low-level surface-entry GPU sub-quad lifecycle & emission count
  (let* ((eng (session-engine *session*))
         (be (session-backend *session*))
         (win (make-native-lisp-window eng (make-instance 'ui-window-app :title "GPU Sub-Quad Test"
                                                          :root (make-instance 'ui-root))
                                       :title "GPU Sub-Quad Test"))
         (entry (window-entry win))
         (tex (backend-create-texture be 32 32)))
    (unwind-protect
         (progn
           (engine-mark-dirty eng)
           (engine-tick eng)
           (let ((ops-base (if *wlroots-p* 0 (hal-mock-get-last-op-count be))))
             (surface-entry-upsert-gpu-quad entry :owner-a tex -10 12 80 60 :visible-p t)
             (surface-entry-upsert-gpu-quad entry :owner-a tex 10 12 80 60 :visible-p t)
             (check "surface-entry-upsert-gpu-quad updates existing owner in place without duplicates"
               (and (= 1 (length (surface-entry-gpu-quads entry)))
                    (= 10.0f0 (gpu-sub-quad-x (first (surface-entry-gpu-quads entry))))))
             (engine-mark-dirty eng)
             (engine-tick eng)
             (let ((ops-with-quad (if *wlroots-p* 1 (hal-mock-get-last-op-count be))))
               (setf (gpu-sub-quad-visible-p (first (surface-entry-gpu-quads entry))) nil)
               (engine-mark-dirty eng)
               (engine-tick eng)
               (let ((ops-hidden (if *wlroots-p* 0 (hal-mock-get-last-op-count be))))
                 (check "Visible GPU sub-quad emits into Tier 0 frame ops and hides cleanly when invisible"
                   (or *wlroots-p*
                       (and (= ops-with-quad (1+ ops-base))
                            (= ops-hidden ops-base)))))))
           (surface-entry-remove-gpu-quad entry :owner-a)
           (check "surface-entry-remove-gpu-quad removes quad cleanly"
             (null (surface-entry-gpu-quads entry))))
      (ignore-errors (destroy-native-lisp-window win eng))
      (when (and tex (plusp tex))
        (ignore-errors (backend-destroy-texture be tex)))))

  ;; Simulated Tier 0 zero-copy UI-SHADER-VIEW inside a live UI-WINDOW-APP:
  ;; verifies :tier0-gpu upgrade, 0 CPU canvas, 0 window SHM uploads during poll,
  ;; automatic visibility sync, and clean destroy.
  (let* ((eng (session-engine *session*))
         (be (session-backend *session*))
         (hooks '(shal:hal-shader-supported-p shal:hal-shader-gles-version
                  shal:hal-shader-compile shal:hal-shader-destroy
                  shal:hal-shader-target-create shal:hal-shader-render))
         (originals (mapcar #'symbol-function hooks))
         (fbo-tex (backend-create-texture be 64 64))
         (render-calls 0)
         (last-scale 0.0f0)
         (destroyed-progs nil)
         (view (make-instance 'ui-shader-view :id :t0-view :shader :plasma-prism :render-scale 0.5f0))
         (app (make-instance 'ui-window-app :title "Tier0 Shader App"
                             :root (make-instance 'ui-root :children (list view))))
         (win nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'shal:hal-shader-supported-p) (constantly t)
                 (symbol-function 'shal:hal-shader-gles-version) (constantly 3)
                 (symbol-function 'shal:hal-shader-compile) (lambda (b s) (declare (ignore b s)) (values 42 nil))
                 (symbol-function 'shal:hal-shader-destroy) (lambda (b id) (declare (ignore b)) (push id destroyed-progs) t)
                 (symbol-function 'shal:hal-shader-target-create) (lambda (b w h) (declare (ignore b w h)) fbo-tex)
                 (symbol-function 'shal:hal-shader-render)
                 (lambda (b pid tid tm sc unis)
                   (declare (ignore b pid tid tm unis))
                   (incf render-calls)
                   (setf last-scale sc)
                   t))
           (setf win (make-native-lisp-window eng app :title "Tier0 Shader Win"))
           (native-window-sync win eng :force t)
           (let* ((entry (window-entry win))
                  (root (ui-app-root app))
                  (quad (first (surface-entry-gpu-quads entry))))
             (check "ui-shader-view upgrades to :tier0-gpu zero-copy sub-quad with no CPU canvas"
               (and (eq :tier0-gpu (shader-view-backend view))
                    (null (shader-view-canvas view))
                    quad
                    (= fbo-tex (gpu-sub-quad-texture-id quad))
                    (gpu-sub-quad-visible-p quad)
                    (= 0.5f0 last-scale)
                    (plusp render-calls)))
             ;; Zero-SHM-upload animated poll tick on Tier 0!
             (setf (shader-view-playing-p view) t
                   (generix.ui::%sv-last-tick view) 0)
             (let ((uploads-before (ui-upload-count root))
                   (renders-before render-calls))
               (check "Tier 0 shader-view-poll renders FBO directly with 0 window SHM uploads"
                 (and (shader-view-poll view)
                      (= (1+ renders-before) render-calls)
                      (engine-scene-dirty-p eng)
                      (= uploads-before (ui-upload-count root)))))
             ;; Hiding widget hides its GPU sub-quad on next app-render
             (setf (ui-visible-p view) nil)
             (ui-invalidate root :layout t)
             (native-window-sync win eng :force t)
             (check "Hiding ui-shader-view automatically hides its embedded Tier 0 GPU sub-quad"
               (not (gpu-sub-quad-visible-p quad)))
             ;; Cleanup releases program, FBO target, and quad
             (destroy-shader-view view)
             (check "destroy-shader-view removes Tier 0 quad and destroys cached GPU program"
               (and (null (surface-entry-gpu-quads entry))
                    (member 42 destroyed-progs)))))
      (ignore-errors (destroy-shader-view view))
      (when win (ignore-errors (destroy-native-lisp-window win eng)))
      (mapc (lambda (name fn) (setf (symbol-function name) fn)) hooks originals))))

(defun test-ui-shader-view-widget ()
  ;; Standalone ui-shader-view: u_mouse pointer drag (0 B) + 0 B paused poll
  (let ((view (make-instance 'ui-shader-view :id :standalone-sv :shader :plasma-prism
                             :render-scale 0.5f0 :fps-cap 30)))
    (unwind-protect
         (progn
           (ui-layout view 10 20 200 100)
           (ui-handle-pointer view :press 110 70 272 0)
           (let ((mv (generix.ui::%sv-mouse-vec view)))
             (check "ui-shader-view pointer press sets normalized u_mouse vec4"
               (and (< (abs (- (aref mv 0) 0.5f0)) 0.05f0)
                    (< (abs (- (aref mv 1) 0.5f0)) 0.05f0)
                    (> (aref mv 2) 0.0f0))))
           ;; Drag motion must allocate 0 B
           (sb-ext:gc :full t)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (ui-handle-pointer view :motion 150 80 0 0)
             (let ((drag-bytes (- (sb-ext:get-bytes-consed) b0)))
               (ui-handle-pointer view :release 150 80 272 0)
               (let ((mv (generix.ui::%sv-mouse-vec view)))
                 (check "ui-shader-view pointer drag updates u_mouse with 0 B allocation and negates click on release"
                   (and (zerop drag-bytes)
                        (< (aref mv 2) 0.0f0)
                        (< (aref mv 3) 0.0f0))))))
           ;; Paused shader-view-poll must allocate strictly 0 B across 4,096 calls
           (setf (shader-view-playing-p view) nil)
           (sb-ext:gc :full t)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (shader-view-poll view))
             (let ((poll-bytes (- (sb-ext:get-bytes-consed) b0)))
               (check "Paused ui-shader-view shader-view-poll allocates 0 B across 4,096 calls"
                 (zerop poll-bytes)))))
      (destroy-shader-view view))))

;;; ---------------------------------------------------------------------------
;;; 4. glisp Perf/GPU-Offload Wiring Tests (Binary Cache, Batch/PBO, Graph, Compute, DMA-BUF)
;;; ---------------------------------------------------------------------------

(defun test-glisp-perf-wiring (home)
  ;; Uniform marshaling for :uint and :uvec2..4
  (check "shader-uniform-value supports :uint and :uvec2..4 uniform kinds"
    (and (equalp '("u_seed" :uint 42) (shal:shader-uniform-value :u-seed :uint 42))
         (equalp '("u_pair" :uvec2 #(1 2)) (shal:shader-uniform-value :u-pair :uvec2 #(1 2)))
         (equalp '("u_quad" :uvec4 #(1 2 3 4)) (shal:shader-uniform-value :u-quad :uvec4 #(1 2 3 4)))))

  ;; Persistent disk GLSL program binary cache (isolated under test home)
  (when (and (shal:egl-shader-available-p) (shal:egl-shader-program-binary-p))
    (let* ((cache-dir (merge-pathnames "shader-bin-cache/" home))
           (shal:*egl-shader-binary-cache-dir* cache-dir)
           (shal:*egl-shader-binary-cache-p* t)
           (prog (sh:find-shader :plasma-prism))
           (glsl (sh:shader-glsl-for prog :version (or (shal:egl-shader-glsl-version) :es300)
                                     :precision :highp :premultiply t)))
      (ensure-directories-exist cache-dir)
      (shal:egl-shader-clear-binary-cache)
      ;; 1. Cold compile -> writes .gxsb binary file
      (multiple-value-bind (pid1 err1) (shal:egl-shader-compile glsl)
        (let ((files (directory (merge-pathnames "*.gxsb" cache-dir))))
          (check "Cold egl-shader-compile populates persistent .gxsb program binary cache"
            (and pid1 (plusp pid1) (null err1) (= 1 (length files)))))
        (when (and pid1 (plusp pid1))
          (shal:egl-shader-destroy-program pid1)))
      ;; 2. Warm compile -> must hit disk binary cache without invoking glisp.egl:egl-compile
      (let* ((orig-compile (symbol-function 'glisp.egl:egl-compile))
             (source-compile-calls 0))
        (unwind-protect
             (progn
               (setf (symbol-function 'glisp.egl:egl-compile)
                     (lambda (src)
                       (incf source-compile-calls)
                       (funcall orig-compile src)))
               (multiple-value-bind (pid2 err2) (shal:egl-shader-compile glsl)
                 (let ((c (make-rgba-canvas 32 32))
                       (unis (mapcar (lambda (s)
                                       (list (sh:shader-uniform-glsl-name s)
                                             (sh:shader-uniform-type s)
                                             (sh:shader-uniform-default s)))
                                     (sh:shader-uniform-specs prog))))
                   (unwind-protect
                        (let ((ok (and pid2 (plusp pid2)
                                       (shal:egl-shader-render-to-canvas pid2 c 1.0f0 1.0f0 unis))))
                          (check "Warm egl-shader-compile loads cached binary from disk with 0 source compiles"
                            (and ok (null err2) (zerop source-compile-calls)
                                 (> (nth-value 0 (canvas-sample-signature c)) 8))))
                     (destroy-rgba-canvas c)))
                 (when (and pid2 (plusp pid2))
                   (shal:egl-shader-destroy-program pid2))))
          (setf (symbol-function 'glisp.egl:egl-compile) orig-compile)))
      ;; 3. Corrupt cache file -> automatic eviction + clean source recompile + rewrite
      (let ((f (first (directory (merge-pathnames "*.gxsb" cache-dir)))))
        (when f
          (with-open-file (out f :direction :output :element-type '(unsigned-byte 8)
                                 :if-exists :supersede)
            (write-sequence #(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18) out))
          (multiple-value-bind (pid3 err3) (shal:egl-shader-compile glsl)
            (check "Corrupt .gxsb binary cache entry is evicted and recompiled cleanly from source"
              (and pid3 (plusp pid3) (null err3) (probe-file f)))
            (when (and pid3 (plusp pid3))
              (shal:egl-shader-destroy-program pid3)))))
      ;; 4. Clear binary cache removes all cached files
      (check "egl-shader-clear-binary-cache removes cached .gxsb files"
        (and (>= (shal:egl-shader-clear-binary-cache) 1)
             (null (directory (merge-pathnames "*.gxsb" cache-dir)))))))

  ;; Batched EGL + Render Graph + Float FBO through generix.shader-hal
  (when (shal:egl-shader-available-p)
    (let ((g (shal:make-render-graph
              32 32
              `((:name :base :shader :aurora-wave :format ,(if (shal:egl-shader-float-targets-p) :rgba16f :rgba8))
                (:name :final :shader :plasma-prism)))))
      (unwind-protect
           (let ((c (make-rgba-canvas 32 32)))
             (unwind-protect
                  (progn
                    (shal:with-egl-shader-batch ()
                      (shal:run-render-graph g 1.25f0)
                      (shal:egl-shader-readback-to-canvas (shal:render-graph-target g :final) c))
                    (check "generix.shader-hal render-graph executes batched multi-pass pipeline into RGBA-CANVAS"
                      (> (nth-value 0 (canvas-sample-signature c)) 12)))
               (destroy-rgba-canvas c)))
        (shal:destroy-render-graph g))))

  ;; Animated ui-shader-view uses persistent EGL target + async PBO readback & releases cleanly
  (when (shal:egl-shader-available-p)
    (let ((view (make-instance 'ui-shader-view :id :async-sv :shader :plasma-prism
                               :prefer-tier0-p nil :playing-p t :render-scale 1.0f0)))
      (unwind-protect
           (progn
             (generix.ui::%sv-render-canvas-now view (sh:find-shader :plasma-prism)
                                               64 48 +canvas-scale-fp-one+ (active-theme))
             (let ((tid1 (generix.ui::%sv-egl-target-id view))
                   (sig1 (nth-value 0 (canvas-sample-signature (shader-view-canvas view)))))
               (incf (shader-view-time view) 0.5f0)
               (generix.ui::%sv-render-canvas-now view (sh:find-shader :plasma-prism)
                                                 64 48 +canvas-scale-fp-one+ (active-theme))
               (let ((tid2 (generix.ui::%sv-egl-target-id view))
                     (sig2 (nth-value 0 (canvas-sample-signature (shader-view-canvas view)))))
                 (check "Animated ui-shader-view reuses persistent EGL target with async PBO readback"
                   (and (plusp tid1) (= tid1 tid2) (> sig1 12) (> sig2 12))))))
        (destroy-shader-view view))
      (check "destroy-shader-view releases persistent EGL target cleanly"
        (zerop (generix.ui::%sv-egl-target-id view)))))

  ;; Compute shader & SSBO dispatch via generix.shader-hal (when GLES 3.1+ compute is available)
  (when (and (shal:egl-shader-available-p) (shal:egl-shader-compute-p))
    (let* ((glsl (sh:compile-compute-glsl
                  '((let* ((idx (int (swizzle global-invocation-id x)))
                           (v (buf-ref buf idx)))
                      (setf (buf-ref buf idx) (+ (* v 2.0) 1.0))))
                  :local-size '(4 1 1)
                  :buffers '((buf :float :binding 0 :access :read-write))))
           (pid (shal:egl-shader-compile-compute glsl))
           (ssbo (shal:egl-shader-create-ssbo
                  16 :initial-data (make-array 4 :element-type 'single-float
                                                 :initial-contents '(1.0f0 2.0f0 3.0f0 4.0f0)))))
      (unwind-protect
           (progn
             (shal:egl-shader-dispatch-compute pid 1 :buffers (list (cons 0 ssbo)))
             (let ((out (shal:egl-shader-read-ssbo-f32 ssbo 4)))
               (check "generix.shader-hal compute shader & SSBO dispatch produces exact GPU output"
                 (and (= (length out) 4)
                      (< (abs (- (aref out 0) 3.0f0)) 0.01f0)
                      (< (abs (- (aref out 3) 9.0f0)) 0.01f0)))))
        (when (and ssbo (plusp ssbo)) (shal:egl-shader-destroy-ssbo ssbo))
        (when (and pid (plusp pid)) (shal:egl-shader-destroy-program pid)))))

  ;; Tier 0 zero-copy DMA-BUF import from glisp/egl target (when live wlroots GLES + DMA-BUF active)
  (let ((be (session-backend *session*)))
    (when (and (shal:hal-shader-dmabuf-import-p be)
               (shal:egl-shader-available-p)
               (shal:egl-shader-dmabuf-export-p))
      (let* ((prog (sh:find-shader :plasma-prism))
             (glsl (sh:shader-glsl-for prog :version (or (shal:egl-shader-glsl-version) :es300)
                                       :precision :highp :premultiply t))
             (pid (shal:egl-shader-compile glsl))
             (tid (shal:egl-shader-target-create 64 64 :filter :linear))
             (hal-tex nil))
        (unwind-protect
             (progn
               (shal:egl-shader-render-to-target pid tid 1.0f0 1.0f0 nil)
               (setf hal-tex (shal:egl-shader-present-to-hal be tid))
               (let ((touched (and hal-tex (shal:hal-shader-touch-dmabuf be hal-tex))))
                 (check "Zero-copy glisp/egl DMA-BUF target imports and touches cleanly in Tier 0 wlroots"
                   (and (integerp hal-tex) (plusp hal-tex) touched))))
          (when (and hal-tex (plusp hal-tex))
            (ignore-errors (backend-destroy-texture be hal-tex)))
          (when (and tid (plusp tid)) (shal:egl-shader-target-destroy tid))
          (when (and pid (plusp pid)) (shal:egl-shader-destroy-program pid)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Docstring Audit for Exported Shader, Sub-Quad & UI-SHADER-VIEW Symbols
;;; ---------------------------------------------------------------------------

(defun test-exported-docstrings ()
  (let ((missing nil))
    (dolist (pkg-name '(:generix.shader :generix.shader-hal))
      (do-external-symbols (sym (find-package pkg-name))
        (let ((has-doc (or (and (fboundp sym) (documentation sym 'function))
                           (and (boundp sym) (documentation sym 'variable))
                           (and (find-class sym nil) (documentation sym 'type))
                           (documentation sym 'structure))))
          (unless (and (stringp has-doc) (plusp (length has-doc)))
            (push (list pkg-name sym) missing)))))
    (dolist (spec '((generix.session:*shader-backdrop-backend* variable)
                    (generix.session:*shader-backdrop-animate-p* variable)
                    (generix.session:set-backdrop-shader function)
                    (generix.session:cycle-backdrop-shader function)
                    (generix.workbench:open-shader-playground function)
                    (generix.workbench:ui-shader-preview type)
                    (generix.workbench:shader-preview-canvas function)
                    (generix.workbench:shader-preview-backend function)
                    (generix.workbench:close-shader-playground function)
                    (generix.tier1:gpu-sub-quad type)
                    (generix.tier1:surface-entry-upsert-gpu-quad function)
                    (generix.tier1:surface-entry-remove-gpu-quad function)
                    (generix.tier1:surface-entry-clear-gpu-quads function)
                    (generix.ui:ui-shader-view type)
                    (generix.ui:shader-view-shader function)
                    (generix.ui:shader-view-time function)
                    (generix.ui:shader-view-playing-p function)
                    (generix.ui:shader-view-fps-cap function)
                    (generix.ui:shader-view-render-scale function)
                    (generix.ui:shader-view-prefer-tier0-p function)
                    (generix.ui:shader-view-mouse-enabled-p function)
                    (generix.ui:shader-view-canvas function)
                    (generix.ui:shader-view-backend function)
                    (generix.ui:shader-view-last-render-ms function)
                    (generix.ui:shader-view-target-width function)
                    (generix.ui:shader-view-target-height function)
                    (generix.ui:shader-view-poll function)
                    (generix.ui:shader-view-set-mouse function)
                    (generix.ui:destroy-shader-view function)
                    (generix.ui:blit-bgra-canvas-scaled function)))
      (destructuring-bind (sym kind) spec
        (let ((doc (documentation sym kind)))
          (unless (and (stringp doc) (plusp (length doc)))
            (push spec missing)))))
    (check "Every exported Phase 2 & M2 shader symbol has a non-empty docstring"
      (null missing))))

;;; ---------------------------------------------------------------------------
;;; Main Suite Runner
;;; ---------------------------------------------------------------------------

(ensure-directories-exist "build/")
(with-checks ("Phase 2 + M2 Shader Backdrops, Tier 0 Sub-Quads, UI-SHADER-VIEW & Playground")
  (with-temp-dir (home "shader-desktop-" :in "build/")
    (let* ((*wlroots-p* (not (null (probe-file "build/libhal_wlroots.so"))))
           (wb:*notes-dir* (merge-pathnames "notes/" home))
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
      (let ((*session* (make-workspace-session
                         :library (if *wlroots-p* "build/libhal_wlroots.so" "build/libhal_mock.so")
                         :headless-p t :nested-p nil :width 1280 :height 800
                         :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 6)
               (test-desktop-backdrop-shaders)
               (test-workbench-shader-playground)
               (test-tier0-gpu-sub-quads)
               (test-ui-shader-view-widget)
               (test-glisp-perf-wiring home)
               (test-exported-docstrings))
          (ignore-errors (invoke-command 'set-backdrop-shader nil))
          (ignore-errors (destroy-desktop-session *session*)))))))
