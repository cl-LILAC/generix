(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Super-Workbench Live CL -> GLSL ES 3.00 Shader Playground (:shaders, Ctrl+8)
;;;
;;; Interactive Genera-style Shader Studio with:
;;;   - Editable Lisp shader source buffer (Ctrl+Enter live compile) & read-only
;;;     generated GLSL ES 3.00 source toggle inside a headerless ui-deck
;;;   - Retained ui-shader-preview widget (EGL/GLES3 -> pure-CL CPU fallback)
;;;     with 0 B steady-state idle rendering when paused
;;;   - Fault Guard retaining the last valid source on compiler errors and using CPU on GL errors
;;;   - Auto-generated float uniform sliders synced live to the preview
;;;   - One-click APPLY BACKDROP / CLEAR integration with :BACKDROP-SHADER
;;; ---------------------------------------------------------------------------

(defparameter *shader-playground-presets*
  '((:litho-archival    "Litho"     :shader-preset-litho-archival)
    (:motif-woven-sheen "Motif"     :shader-preset-motif-woven-sheen)
    (:aurora-wave       "Aurora"    :shader-preset-aurora-wave)
    (:cadr-blueprint    "Blueprint" :shader-preset-cadr-blueprint)
    (:plasma-prism      "Plasma"    :shader-preset-plasma-prism)
    (:litho-bevel-sheen "Bevel"     :shader-preset-litho-bevel-sheen))
  "Curated built-in presets displayed in the Shader Playground preset strip.")

(defstruct shader-playground-state
  app
  (shader-name :plasma-prism)
  (playing-p nil :type boolean)
  (preview-time 1.25f0 :type single-float)
  (last-tick 0)
  (view-tab :lisp)                ; :lisp | :glsl
  (uniform-overrides nil)         ; alist ((:u-foo . value) ...)
  (uniform-signature nil)         ; cached list of (name min max step) to avoid needless rebuilds
  (status-kind :ok)               ; :ok | :err (source) | :gles-fault
  (backend-tag "CPU")             ; "GLES3" | "CPU"
  (error-text nil)
  ;; Retained widgets
  preview
  editor-deck
  lisp-view
  glsl-view
  status-led
  status-badge
  meta-label
  error-box
  error-label
  uniforms-box
  play-btn
  glsl-btn)

(defvar *shader-playground-states* (make-hash-table :test #'eq :weakness :key)
  "Weak-key table mapping WORKBENCH-APP instances to their SHADER-PLAYGROUND-STATE.")

(defun %get-shader-state (app)
  (gethash app *shader-playground-states*))

(defun %ensure-shader-state (app)
  (or (%get-shader-state app)
      (let* ((active-bg (and (find-setting :backdrop-shader)
                             (setting-value :backdrop-shader)))
             (initial (if (and active-bg (gx.shader:find-shader active-bg))
                          active-bg
                          (if (gx.shader:find-shader :plasma-prism)
                              :plasma-prism
                              (let ((all (gx.shader:list-shaders)))
                                (if all (gx.shader:shader-name (first all)) :plasma-prism)))))
             (tag (if (gx.shader-hal:egl-shader-available-p) "GLES3" "CPU")))
        (setf (gethash app *shader-playground-states*)
              (make-shader-playground-state :app app :shader-name initial :backend-tag tag)))))

;;; ---------------------------------------------------------------------------
;;; Uniform Helpers (Theme-Synced Defaults + Live Slider Overrides)
;;; ---------------------------------------------------------------------------

(defun %playground-default-overrides (prog theme)
  "Initialize an override alist for PROG from its defaults merged with THEME colors."
  (when prog
    (let* ((surface (if (eq (gx.shader:shader-kind prog) :finish) :chrome :backdrop))
           (theme-alist (gx.shader:shader-theme-uniforms theme :surface surface))
           (defaults (gx.shader:shader-uniform-default-alist prog)))
      (mapcar (lambda (pair)
                (let ((tpair (assoc (car pair) theme-alist :test #'eq)))
                  (cons (car pair) (if tpair (cdr tpair) (cdr pair)))))
              defaults))))

(defun %playground-build-uniforms (prog theme overrides)
  "Combine PROG's declared uniforms with THEME defaults and slider OVERRIDES.
Returns (VALUES CPU-ALIST GPU-LIST)."
  (let* ((surface (if (eq (gx.shader:shader-kind prog) :finish) :chrome :backdrop))
         (theme-alist (gx.shader:shader-theme-uniforms theme :surface surface))
         (cpu-alist nil)
         (gpu-list nil))
    (dolist (spec (gx.shader:shader-uniform-specs prog))
      (let* ((uname (gx.shader:shader-uniform-name spec))
             (gname (gx.shader:shader-uniform-glsl-name spec))
             (utype (gx.shader:shader-uniform-type spec))
             (ov (assoc uname overrides :test #'eq))
             (tp (assoc uname theme-alist :test #'eq))
             (val (cond
                    (ov (cdr ov))
                    (tp (cdr tp))
                    (t (gx.shader:shader-uniform-default spec)))))
        (push (cons uname val) cpu-alist)
        (push (list gname utype val) gpu-list)))
    (values (nreverse cpu-alist) (nreverse gpu-list))))

;;; ---------------------------------------------------------------------------
;;; Fast Zero-Alloc BGRA Canvas Blit (HiDPI & Clip-Rect Aware)
;;; ---------------------------------------------------------------------------

(defun %blit-bgra-canvas-scaled (dst-canvas src-canvas rx ry rw rh)
  "Nearest-neighbor blit of premultiplied BGRA8888 SRC-CANVAS into DST-CANVAS at logical rect
(RX, RY, RW, RH), honoring DST-CANVAS's active clip bounds and HiDPI scale with 0 B heap allocation."
  (declare (type fixnum rx ry rw rh)
           (optimize (speed 3) (safety 1)))
  (when (and dst-canvas src-canvas (plusp rw) (plusp rh))
    (let ((sw (the fixnum (canvas-pixel-width src-canvas)))
          (sh (the fixnum (canvas-pixel-height src-canvas)))
          (sstride (the fixnum (canvas-stride src-canvas)))
          (src-sap (canvas-sap src-canvas))
          (dw (the fixnum (canvas-pixel-width dst-canvas)))
          (dh (the fixnum (canvas-pixel-height dst-canvas)))
          (dstride (the fixnum (canvas-stride dst-canvas)))
          (dst-sap (canvas-sap dst-canvas))
          (sfp (the (unsigned-byte 32) (canvas-scale-fp dst-canvas))))
      (declare (type fixnum sw sh sstride dw dh dstride)
               (type sb-sys:system-area-pointer src-sap dst-sap))
      (when (and (plusp sw) (plusp sh) (plusp dw) (plusp dh))
        (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%clip-bounds dst-canvas)
          (declare (type fixnum cx0 cy0 cx1 cy1))
          (let* ((hi-p (> sfp +canvas-scale-fp-one+))
                 (prx (if hi-p (the fixnum (canvas-scale-px rx sfp)) rx))
                 (pry (if hi-p (the fixnum (canvas-scale-px ry sfp)) ry))
                 (prx1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ rx rw)) sfp))
                           (the fixnum (+ rx rw))))
                 (pry1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ ry rh)) sfp))
                           (the fixnum (+ ry rh))))
                 (prw (the fixnum (- prx1 prx)))
                 (prh (the fixnum (- pry1 pry)))
                 (pcx0 (if hi-p (the fixnum (canvas-scale-px cx0 sfp)) cx0))
                 (pcy0 (if hi-p (the fixnum (canvas-scale-px cy0 sfp)) cy0))
                 (pcx1 (if hi-p (the fixnum (canvas-scale-px cx1 sfp)) cx1))
                 (pcy1 (if hi-p (the fixnum (canvas-scale-px cy1 sfp)) cy1))
                 (x0 (max 0 pcx0 prx))
                 (y0 (max 0 pcy0 pry))
                 (x1 (min dw pcx1 prx1))
                 (y1 (min dh pcy1 pry1)))
            (declare (type fixnum prx pry prx1 pry1 prw prh pcx0 pcy0 pcx1 pcy1 x0 y0 x1 y1))
            (when (and (< x0 x1) (< y0 y1) (plusp prw) (plusp prh))
              (loop for py fixnum from y0 below y1
                    for sy fixnum = (min (the fixnum (1- sh))
                                         (the fixnum (floor (the fixnum (* (the fixnum (- py pry)) sh)) prh)))
                    for srow fixnum = (the fixnum (* sy sstride))
                    for drow fixnum = (the fixnum (* py dstride)) do
                      (loop for px fixnum from x0 below x1
                            for sx fixnum = (min (the fixnum (1- sw))
                                                 (the fixnum (floor (the fixnum (* (the fixnum (- px prx)) sw)) prw)))
                            do (setf (sb-sys:sap-ref-32 dst-sap (the fixnum (+ drow (the fixnum (ash px 2)))))
                                     (sb-sys:sap-ref-32 src-sap (the fixnum (+ srow (the fixnum (ash sx 2)))))))))))))))

;;; ---------------------------------------------------------------------------
;;; Retained Shader Preview Widget (UI-SHADER-PREVIEW)
;;; ---------------------------------------------------------------------------

(defclass ui-shader-preview (ui-node)
  ((state          :initarg :state :reader preview-state)
   (canvas         :initform nil   :accessor shader-preview-canvas)
   (dirty-p        :initform t     :accessor shader-preview-dirty-p)
   (egl-prog-id    :initform 0     :accessor shader-preview-egl-prog-id)
   (compiled-name  :initform nil   :accessor shader-preview-compiled-name)
   (compiled-rev   :initform -1    :accessor shader-preview-compiled-rev)
   (rendered-name  :initform nil   :accessor shader-preview-rendered-name)
   (rendered-rev   :initform -1    :accessor shader-preview-rendered-rev)
   (last-theme-gen :initform -1    :accessor shader-preview-last-theme-gen)
   (backend        :initform :cpu  :accessor shader-preview-backend))
  (:default-initargs :min-w 200 :min-h 220 :weight 1 :focusable-p nil)
  (:documentation "Retained live shader preview widget rendering via EGL/GLES3 or CPU fallback with 0 B idle repaints."))

(setf (documentation 'shader-preview-canvas 'function)
      "Return the off-heap RGBA-CANVAS holding the cached rendered frame of a UI-SHADER-PREVIEW."
      (documentation 'shader-preview-backend 'function)
      "Return the active rendering backend keyword (:GLES3 or :CPU) used by a UI-SHADER-PREVIEW.")

(defun destroy-shader-preview (preview)
  "Release the off-heap RGBA-CANVAS and cached EGL shader program owned by PREVIEW."
  (when preview
    (let ((c (shader-preview-canvas preview)))
      (when c
        (ignore-errors (destroy-rgba-canvas c))
        (setf (shader-preview-canvas preview) nil)))
    (let ((pid (shader-preview-egl-prog-id preview)))
      (when (and (integerp pid) (plusp pid))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-program pid))
        (setf (shader-preview-egl-prog-id preview) 0)))
    (setf (shader-preview-compiled-name preview) nil
          (shader-preview-compiled-rev preview) -1
          (shader-preview-rendered-name preview) nil
          (shader-preview-rendered-rev preview) -1
          (shader-preview-dirty-p preview) t))
  (values))

(defun %preview-ensure-egl-program (preview prog)
  "Compile or reuse PREVIEW's cached EGL/GLES program handle for PROG.
Auto-selects GLSL ES 3.00 vs ES 1.00 and honors :SHADER-PRECISION.
On failure keep the previous handle cached for its own name and revision only.
Return (VALUES NIL ERR-STRING) so the preview uses PROG on the CPU."
  (let ((name (gx.shader:shader-name prog))
        (rev (gx.shader:shader-revision prog))
        (old-id (shader-preview-egl-prog-id preview)))
    (if (and (eq name (shader-preview-compiled-name preview))
             (= rev (shader-preview-compiled-rev preview))
             (integerp old-id) (plusp old-id))
        (values old-id nil)
        (let* ((ver (or (gx.shader-hal:egl-shader-glsl-version) :es300))
               (pref (and (find-setting :shader-precision) (setting-value :shader-precision)))
               (prec (case pref
                       (:mediump :mediump)
                       (:highp :highp)
                       (otherwise (if (or (eq ver :es100) #+arm64 t #-arm64 nil)
                                      :mediump :highp))))
               (glsl (handler-case
                         (gx.shader:shader-glsl-for prog :version ver :precision prec :premultiply t)
                       (error () (gx.shader:shader-glsl prog)))))
          (multiple-value-bind (new-id err)
              (gx.shader-hal:egl-shader-compile glsl)
            (cond
              ((and new-id (plusp new-id))
               (when (and (integerp old-id) (plusp old-id))
                 (ignore-errors (gx.shader-hal:egl-shader-destroy-program old-id)))
               (setf (shader-preview-egl-prog-id preview) new-id
                     (shader-preview-compiled-name preview) name
                     (shader-preview-compiled-rev preview) rev)
               (values new-id nil))
              (t
               (values nil (or err "GLES3 compilation failed")))))))))

(defun %preview-target-dims (iw ih scale-fp)
  "Compute physical preview buffer dimensions from logical (IW, IH) and SCALE-FP, capped to 512x384."
  (let* ((hi-p (> scale-fp +canvas-scale-fp-one+))
         (pw (max 16 (if hi-p (canvas-scale-px iw scale-fp) iw)))
         (ph (max 16 (if hi-p (canvas-scale-px ih scale-fp) ih)))
         (max-w 512)
         (max-h 384))
    (if (or (> pw max-w) (> ph max-h))
        (let ((ratio (min (/ (float max-w 1.0f0) (float pw 1.0f0))
                          (/ (float max-h 1.0f0) (float ph 1.0f0)))))
          (values (max 16 (round (* pw ratio)))
                  (max 16 (round (* ph ratio)))))
        (values pw ph))))

(defun %preview-current-p (preview prog)
  (and (eq (gx.shader:shader-name prog) (shader-preview-rendered-name preview))
       (= (gx.shader:shader-revision prog) (shader-preview-rendered-rev preview))))

(defun %update-playground-status-widgets (st)
  "Synchronize status LED, status badge, metadata readout, and Fault Guard banner on ST."
  (let* ((prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (kind (shader-playground-state-status-kind st))
         (faulted (not (eq kind :ok)))
         (preview (shader-playground-state-preview st))
         (tag (if (and prog preview (not (%preview-current-p preview prog)))
                  "PENDING"
                  (shader-playground-state-backend-tag st)))
         (led (shader-playground-state-status-led st))
         (badge (shader-playground-state-status-badge st))
         (meta (shader-playground-state-meta-label st))
         (ebox (shader-playground-state-error-box st))
         (elbl (shader-playground-state-error-label st)))
    (when led
      (setf (led-state led) (if faulted :err :ok)))
    (when badge
      (let ((new-role (if faulted :err :ok))
            (new-txt (case kind
                       (:err "FAULT · LAST GOOD")
                       (:gles-fault "GLES3 FAULT")
                       (t (format nil "OK · ~A" tag)))))
        (unless (eq (ui-badge-color-role badge) new-role)
          (setf (ui-badge-color-role badge) new-role))
        (unless (equal (ui-label-text badge) new-txt)
          (setf (ui-label-text badge) new-txt))))
    (when meta
      (let ((txt (if prog
                     (format nil "~A  ·  ~(~A~)  ·  rev #~D  ·  t=~,2Fs  ·  ~A"
                             (gx.shader:shader-title prog)
                             (gx.shader:shader-kind prog)
                             (gx.shader:shader-revision prog)
                             (shader-playground-state-preview-time st)
                             tag)
                     "No shader selected")))
        (unless (equal (ui-label-text meta) txt)
          (setf (ui-label-text meta) txt))))
    (when (and ebox elbl)
      (let ((err (shader-playground-state-error-text st)))
        (if (and faulted (stringp err) (plusp (length err)))
            (progn
              (unless (equal (ui-label-text elbl) err)
                (setf (ui-label-text elbl) err))
              (unless (ui-visible-p ebox)
                (setf (ui-visible-p ebox) t)))
            (when (ui-visible-p ebox)
              (setf (ui-visible-p ebox) nil)))))))

(defun %render-shader-preview (node tw th theme)
  "Render the active shader into NODE's off-heap preview canvas at TW x TH pixels."
  (let* ((st (preview-state node))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (cur (shader-preview-canvas node)))
    (unless (and cur
                 (= (canvas-pixel-width cur) tw)
                 (= (canvas-pixel-height cur) th))
      (when cur (ignore-errors (destroy-rgba-canvas cur)))
      (setf cur (make-rgba-canvas tw th)
            (shader-preview-canvas node) cur))
    (when prog
      (let ((time (shader-playground-state-preview-time st))
            (gl-err nil)
            (new-backend :cpu))
        (multiple-value-bind (cpu-alist gpu-list)
            (%playground-build-uniforms prog theme (shader-playground-state-uniform-overrides st))
          (when (gx.shader-hal:egl-shader-available-p)
            (multiple-value-bind (pid err) (%preview-ensure-egl-program node prog)
              (cond (err (setf gl-err err))
                    ((gx.shader-hal:egl-shader-render-to-canvas pid cur time 1.0f0 gpu-list)
                     (setf new-backend :gles3))
                    (t (setf gl-err "GLES3 preview rendering failed")))))
          (when (eq new-backend :cpu)
            (gx.shader:shader-render-to-canvas prog cur
                                               :time time
                                               :uniforms cpu-alist
                                               :downsample (if (> tw 320) 2 1))))
        ;; A driver retry can succeed on a later paint. Never clear a source
        ;; error when repainting the retained revision.
        (unless (eq (shader-playground-state-status-kind st) :err)
          (cond (gl-err
                 (setf (shader-playground-state-status-kind st) :gles-fault
                       (shader-playground-state-error-text st) gl-err))
                ((eq new-backend :gles3)
                 (setf (shader-playground-state-status-kind st) :ok
                       (shader-playground-state-error-text st) nil))))
        (setf (shader-preview-backend node) new-backend)
        (let ((tag (if (eq new-backend :gles3) "GLES3" "CPU")))
          (unless (equal tag (shader-playground-state-backend-tag st))
            (setf (shader-playground-state-backend-tag st) tag)))
        (setf (shader-preview-rendered-name node) (gx.shader:shader-name prog)
              (shader-preview-rendered-rev node) (gx.shader:shader-revision prog))))
    (setf (shader-preview-dirty-p node) nil
          (shader-preview-last-theme-gen node) (theme-generation))
    (%update-playground-status-widgets st)))

(defmethod ui-measure ((node ui-shader-preview) w h)
  (declare (ignore w h))
  (values (max 200 (ui-min-w node)) (max 220 (ui-min-h node))))

(defmethod ui-render ((node ui-shader-preview) c theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (ix (+ x 2))
         (iy (+ y 2))
         (iw (max 0 (- w 4)))
         (ih (max 0 (- h 4))))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect c x y w h (theme-well-base theme))
          (when (and (> w 1) (> h 1))
            (canvas-stroke-rect c x y w h 1 (theme-hairline theme))))
        (let ((r (theme-chrome-ramp theme)))
          (paint-bevel c x y w h (theme-well-base theme)
                       (bevel-ramp-hi r) (bevel-ramp-lo r)
                       :bevel 2 :sunken-p t)))
    (when (and (plusp iw) (plusp ih))
      (with-widget-clip (c ix iy iw ih)
        (multiple-value-bind (tw th) (%preview-target-dims iw ih (canvas-scale-fp c))
          (let* ((st (preview-state node))
                 (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
                 (cur (shader-preview-canvas node))
                 (need-render (or (shader-preview-dirty-p node)
                                  (null cur)
                                  (/= (canvas-pixel-width cur) tw)
                                  (/= (canvas-pixel-height cur) th)
                                  (/= (shader-preview-last-theme-gen node) (theme-generation))
                                  (and prog (not (%preview-current-p node prog))))))
            (when need-render
              (%render-shader-preview node tw th theme))
            (when (shader-preview-canvas node)
              (%blit-bgra-canvas-scaled c (shader-preview-canvas node) ix iy iw ih))))))))

;;; ---------------------------------------------------------------------------
;;; Shader Code Viewport (Subclass of UI-CODE-VIEW with Ctrl+Enter Live Compile)
;;; ---------------------------------------------------------------------------

(defclass shader-code-view (ui-code-view)
  ((read-only-p :initarg :read-only-p :initform nil :reader shader-code-read-only-p)
   (on-compile  :initarg :on-compile  :initform nil :reader shader-code-on-compile))
  (:documentation "Lisp/GLSL editor viewport inside the Shader Playground; Ctrl+Enter compiles live."))

(defmethod viewport-unsaved-p ((view shader-code-view))
  nil)

(defmethod ui-handle-key ((view shader-code-view) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((b (code-buffer view))
           (ctrl (logbitp 2 mods))
           (prompt (ed:editor-minibuffer-active-p view)))
      (cond
        ((logtest mods #x40) nil)
        ((member ks '(#xff09 #xfe20)) nil)
        ((and ctrl (= ks #xff0d))
         (when (shader-code-on-compile view)
           (funcall (shader-code-on-compile view)))
         t)
        ((shader-code-read-only-p view)
         (cond
           (prompt
            (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
            (reveal-cursor view)
            t)
           ((or (member ks '(#xff50 #xff51 #xff52 #xff53 #xff54 #xff55 #xff56 #xff57 #xff1b))
                (and ctrl (member ks '(#x43 #x63))))
            (wrap-cols view)
            (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
            (reveal-cursor view)
            t)
           (t t)))
        (prompt
         (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
         (reveal-cursor view)
         t)
        ((and ctrl (member ks '(#x7a #x5a)))
         (if (logbitp 0 mods) (ed:buffer-redo b) (ed:buffer-undo b))
         (reveal-cursor view)
         t)
        (t
         (wrap-cols view)
         (when (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
           (reveal-cursor view)
           t))))))

;;; ---------------------------------------------------------------------------
;;; Uniform Sliders Builder & Playground Actions
;;; ---------------------------------------------------------------------------

(defun %format-uniform-float (val step)
  (if (< step 0.01f0)
      (format nil "~,3F" val)
      (format nil "~,2F" val)))

(defun %uniform-specs-signature (prog)
  (loop for spec in (and prog (gx.shader:shader-uniform-specs prog))
        when (eq (gx.shader:shader-uniform-type spec) :float)
          collect (list (gx.shader:shader-uniform-name spec)
                        (gx.shader:shader-uniform-min spec)
                        (gx.shader:shader-uniform-max spec)
                        (gx.shader:shader-uniform-step spec))))

(defun %rebuild-shader-uniform-sliders (st &key force)
  "Populate the Uniforms card with live UI-SLIDER controls for every :FLOAT uniform on the active shader."
  (let* ((box (shader-playground-state-uniforms-box st))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (sig (%uniform-specs-signature prog)))
    (when (and box (or force (not (equal sig (shader-playground-state-uniform-signature st)))))
      (setf (shader-playground-state-uniform-signature st) sig)
      (let ((rows nil))
        (dolist (spec (and prog (gx.shader:shader-uniform-specs prog)))
          (when (eq (gx.shader:shader-uniform-type spec) :float)
            (let* ((uname (gx.shader:shader-uniform-name spec))
                   (lo (float (or (gx.shader:shader-uniform-min spec) 0.0f0) 1.0f0))
                   (hi (float (or (gx.shader:shader-uniform-max spec) (max 1.0f0 (+ lo 1.0f0))) 1.0f0))
                   (raw-step (or (gx.shader:shader-uniform-step spec)
                                 (max 0.01f0 (/ (- hi lo) 100.0f0))))
                   (step (max 0.001f0 (float raw-step 1.0f0)))
                   (nsteps (max 1 (min 1000 (round (- hi lo) step))))
                   (pair (assoc uname (shader-playground-state-uniform-overrides st) :test #'eq))
                   (cur (float (or (and pair (cdr pair))
                                   (gx.shader:shader-uniform-default spec)
                                   lo)
                               1.0f0))
                   (init-idx (max 0 (min nsteps (round (- cur lo) step))))
                   (sid (intern (format nil "SHADER-UNIFORM-~A" (symbol-name uname)) :keyword))
                   (val-lbl (make-instance 'ui-badge
                                           :id (intern (format nil "SHADER-UNIFORM-VAL-~A" (symbol-name uname)) :keyword)
                                           :text (%format-uniform-float cur step)
                                           :min-w 54 :font :mono-small))
                   (slider (make-instance 'ui-slider
                                          :id sid
                                          :min 0 :max nsteps :value init-idx
                                          :min-w 100 :weight 1
                                          :action (lambda (node)
                                                    (let* ((idx (ui-value node))
                                                           (v (min hi (max lo (+ lo (* (float idx 1.0f0) step)))))
                                                           (ov (assoc uname (shader-playground-state-uniform-overrides st)
                                                                      :test #'eq)))
                                                      (if ov
                                                          (setf (cdr ov) v)
                                                          (push (cons uname v)
                                                                (shader-playground-state-uniform-overrides st)))
                                                      (setf (ui-label-text val-lbl) (%format-uniform-float v step))
                                                      (when (shader-playground-state-preview st)
                                                        (setf (shader-preview-dirty-p (shader-playground-state-preview st)) t)
                                                        (ui-invalidate (shader-playground-state-preview st)))
                                                      (ui-invalidate val-lbl))))))
              (push (make-instance 'ui-hstack :padding 0 :gap 6
                      :children (list (make-instance 'ui-label
                                                     :text (string-downcase (symbol-name uname))
                                                     :font :mono-small :min-w 98)
                                      slider
                                      val-lbl))
                    rows))))
        (ui-rebuild-children box
                             (if rows
                                 (nreverse rows)
                                 (list (make-instance 'ui-label
                                                      :text "This shader has no float uniform parameters."
                                                      :font :ui-small :color-role :muted))))
        (when (and (shader-playground-state-app st) (ui-app-root (shader-playground-state-app st)))
          (ui-invalidate (ui-app-root (shader-playground-state-app st)) :layout t))))))

(defun %mark-session-backdrop-if-active (shader-name)
  "If SHADER-NAME is the active desktop :BACKDROP-SHADER, mark the live session backdrop dirty."
  (when (and (find-setting :backdrop-shader)
             (eq (setting-value :backdrop-shader) shader-name))
    (let ((sess (and (boundp 'generix.session:*active-session*)
                     generix.session:*active-session*)))
      (when sess
        (setf (generix.session::%session-backdrop-shader-dirty-p sess) t)
        (when (generix.session:session-engine sess)
          (generix.tier1:engine-mark-dirty (generix.session:session-engine sess)))))))

(defun shader-playground-select-preset (app name)
  "Load registered shader NAME into APP's Shader Playground editor, GLSL view, sliders, and preview."
  (let* ((st (%ensure-shader-state app))
         (prog (gx.shader:find-shader name)))
    (when prog
      (setf (shader-playground-state-shader-name st) (gx.shader:shader-name prog)
            (shader-playground-state-uniform-overrides st)
            (%playground-default-overrides prog (active-theme)))
      (if (gx.shader:shader-faulted-p prog)
          (setf (shader-playground-state-status-kind st) :err
                (shader-playground-state-error-text st) (gx.shader:shader-last-error prog))
          (setf (shader-playground-state-status-kind st) :ok
                (shader-playground-state-error-text st) nil))
      (when (shader-playground-state-lisp-view st)
        (let ((buf (code-buffer (shader-playground-state-lisp-view st))))
          (ed:buffer-replace-text buf (gx.shader:shader-source-string prog))
          (setf (ed:buffer-cursor-line buf) 0
                (ed:buffer-cursor-col buf) 0
                (ed:buffer-scroll-line buf) 0)))
      (when (shader-playground-state-glsl-view st)
        (let ((buf (code-buffer (shader-playground-state-glsl-view st))))
          (ed:buffer-replace-text buf (gx.shader:shader-glsl prog))
          (setf (ed:buffer-cursor-line buf) 0
                (ed:buffer-cursor-col buf) 0
                (ed:buffer-scroll-line buf) 0)))
      (%rebuild-shader-uniform-sliders st :force t)
      (when (shader-playground-state-preview st)
        (setf (shader-preview-dirty-p (shader-playground-state-preview st)) t))
      (%update-playground-status-widgets st)
      (when (ui-app-root app)
        (ui-invalidate (ui-app-root app) :layout t))
      (status app (format nil "Shader: ~A (~(~A~))" (gx.shader:shader-title prog) (gx.shader:shader-name prog)))
      prog)))

(defun shader-playground-compile (app)
  "Compile the Lisp shader editor buffer in APP's Shader Playground with Fault Guard protection."
  (let* ((st (%ensure-shader-state app))
         (lview (shader-playground-state-lisp-view st))
         (gview (shader-playground-state-glsl-view st))
         (preview (shader-playground-state-preview st)))
    (when lview
      (let* ((src (ed:buffer-text (code-buffer lview)))
             (target-name (shader-playground-state-shader-name st)))
        (multiple-value-bind (prog ok-p err-str)
            (gx.shader:compile-shader-from-string src :name target-name)
          (cond
            (ok-p
             (let ((prev-ov (shader-playground-state-uniform-overrides st))
                   (fresh-ov (%playground-default-overrides prog (active-theme))))
               ;; Keep existing slider overrides for matching uniform names across recompiles.
               (dolist (pair fresh-ov)
                 (let ((old (assoc (car pair) prev-ov :test #'eq)))
                   (when (and old (numberp (cdr old)) (numberp (cdr pair)))
                     (setf (cdr pair) (cdr old)))))
               (setf (shader-playground-state-shader-name st) (gx.shader:shader-name prog)
                     (shader-playground-state-uniform-overrides st) fresh-ov))
             (when gview
               (ed:buffer-replace-text (code-buffer gview) (gx.shader:shader-glsl prog)))
             ;; Validate EGL/GLES3 shader compilation immediately when available (Fault Guard).
             (let ((gl-err nil))
               (when (and preview (gx.shader-hal:egl-shader-available-p))
                 (multiple-value-bind (pid err) (%preview-ensure-egl-program preview prog)
                   (declare (ignore pid))
                   (when err (setf gl-err err))))
               (if gl-err
                   (progn
                     (setf (shader-playground-state-status-kind st) :gles-fault
                           (shader-playground-state-error-text st) gl-err)
                     (status app (format nil "GLES3 fault: ~A" gl-err)))
                   (progn
                     (setf (shader-playground-state-status-kind st) :ok
                           (shader-playground-state-error-text st) nil)
                     (%mark-session-backdrop-if-active (gx.shader:shader-name prog))
                     (status app (format nil "Compiled ~A (rev #~D)"
                                         (gx.shader:shader-title prog)
                                         (gx.shader:shader-revision prog))))))
             ;; Both paths registered a new CPU program.
             (when preview (setf (shader-preview-dirty-p preview) t))
             (%rebuild-shader-uniform-sliders st)
             (%update-playground-status-widgets st)
             (when (ui-app-root app)
               (ui-invalidate (ui-app-root app) :layout t))
             (values prog t nil))
            (t
             ;; Fault Guard: preserve last-good shader & preview pixels.
             (setf (shader-playground-state-status-kind st) :err
                   (shader-playground-state-error-text st) (or err-str "Shader compilation failed"))
             (%update-playground-status-widgets st)
             (when (ui-app-root app)
               (ui-invalidate (ui-app-root app) :layout t))
             (status app (format nil "Shader fault: ~A" (shader-playground-state-error-text st)))
             (values prog nil err-str))))))))

(defun shader-playground-toggle-glsl (app)
  "Toggle APP's Shader Playground code pane between editable Lisp source and generated GLSL ES 3.00."
  (let* ((st (%ensure-shader-state app))
         (deck (shader-playground-state-editor-deck st))
         (next (if (eq (shader-playground-state-view-tab st) :lisp) :glsl :lisp)))
    (setf (shader-playground-state-view-tab st) next)
    (when deck
      (setf (ui-selected-index deck) (if (eq next :lisp) 0 1)))
    (when (shader-playground-state-glsl-btn st)
      (ui-invalidate (shader-playground-state-glsl-btn st)))
    (when (ui-app-root app)
      (ui-invalidate (ui-app-root app) :layout t))
    next))

(defun shader-playground-toggle-play (app)
  "Toggle live 30 Hz animation playback in APP's Shader Playground (0 B idle when paused)."
  (let* ((st (%ensure-shader-state app))
         (next (not (shader-playground-state-playing-p st))))
    (setf (shader-playground-state-playing-p st) next
          (shader-playground-state-last-tick st) (get-internal-real-time))
    (when (shader-playground-state-play-btn st)
      (setf (ui-label-text (shader-playground-state-play-btn st))
            (if next "PAUSE" "PLAY"))
      (ui-invalidate (shader-playground-state-play-btn st)))
    next))

(defun shader-playground-step-time (app &optional (delta 0.25f0))
  "Advance APP's Shader Playground preview u-time by DELTA seconds and repaint."
  (let ((st (%ensure-shader-state app)))
    (incf (shader-playground-state-preview-time st) (float delta 1.0f0))
    (when (shader-playground-state-preview st)
      (setf (shader-preview-dirty-p (shader-playground-state-preview st)) t)
      (ui-invalidate (shader-playground-state-preview st)))
    (%update-playground-status-widgets st)
    (shader-playground-state-preview-time st)))

(defun shader-playground-reset-uniforms (app)
  "Reset all Shader Playground uniform sliders for APP to theme-synced shader defaults."
  (let* ((st (%ensure-shader-state app))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st))))
    (when prog
      (setf (shader-playground-state-uniform-overrides st)
            (%playground-default-overrides prog (active-theme)))
      (%rebuild-shader-uniform-sliders st :force t)
      (when (shader-playground-state-preview st)
        (setf (shader-preview-dirty-p (shader-playground-state-preview st)) t)
        (ui-invalidate (shader-playground-state-preview st)))
      (status app "Reset shader uniforms to defaults")
      t)))

(defun shader-playground-apply-backdrop (app)
  "Activate the current Shader Playground shader as the live desktop :BACKDROP-SHADER."
  (let* ((st (%ensure-shader-state app))
         (name (shader-playground-state-shader-name st)))
    (when (gx.shader:find-shader name)
      (invoke-command 'generix.session:set-backdrop-shader name)
      (status app (format nil "Desktop backdrop shader: ~S" name))
      name)))

(defun shader-playground-clear-backdrop (app)
  "Clear :BACKDROP-SHADER back to NIL (classic procedural canvas backdrop)."
  (invoke-command 'generix.session:set-backdrop-shader nil)
  (status app "Desktop backdrop restored to classic canvas")
  nil)

;;; ---------------------------------------------------------------------------
;;; Mode Builders, Zero-Alloc Poller, Lifecycle Cleanup & Registration
;;; ---------------------------------------------------------------------------

(defun build-shaders-header (app)
  "Build the compact action toolbar for the Super-Workbench Shader Playground."
  (let* ((st (%ensure-shader-state app))
         (compile-btn (button "COMPILE" (lambda () (shader-playground-compile app))
                              :id :shader-compile :primary t
                              :hint "Ctrl+Enter · Compile CL shader -> GLSL ES 3.00"))
         (glsl-btn (make-instance 'ui-button :id :shader-toggle-glsl :label "GLSL"
                                  :hint "Toggle between Lisp shader source and generated GLSL ES 3.00"
                                  :active-fn (lambda () (eq (shader-playground-state-view-tab st) :glsl))
                                  :on-click (lambda () (shader-playground-toggle-glsl app))))
         (play-btn (make-instance 'ui-button :id :shader-play-toggle :label "PLAY"
                                  :hint "Play/Pause 30 Hz live preview animation (0 B idle when paused)"
                                  :active-fn (lambda () (shader-playground-state-playing-p st))
                                  :on-click (lambda () (shader-playground-toggle-play app))))
         (step-btn (button "+0.25s" (lambda () (shader-playground-step-time app 0.25f0))
                           :id :shader-step
                           :hint "Advance preview u-time by +0.25 seconds"))
         (apply-btn (button "APPLY BACKDROP" (lambda () (shader-playground-apply-backdrop app))
                            :id :shader-apply-backdrop
                            :hint "Set this shader as the live desktop :BACKDROP-SHADER"))
         (clear-btn (button "CLEAR" (lambda () (shader-playground-clear-backdrop app))
                            :id :shader-clear-backdrop
                            :hint "Restore classic desktop canvas backdrop (:BACKDROP-SHADER NIL)"))
         (led (make-instance 'ui-status-led :id :shader-status-led :state :ok :size 8))
         (badge (make-instance 'ui-badge :id :shader-status-badge
                               :text (format nil "OK · ~A" (shader-playground-state-backend-tag st))
                               :surface :pill :color-role :ok :min-w 82)))
    (setf (shader-playground-state-glsl-btn st) glsl-btn
          (shader-playground-state-play-btn st) play-btn
          (shader-playground-state-status-led st) led
          (shader-playground-state-status-badge st) badge)
    (make-instance 'ui-hstack :padding 0 :gap 4
      :children (list compile-btn glsl-btn play-btn step-btn apply-btn clear-btn led badge))))

(defun build-shaders-body (app)
  "Build the 2-column Shader Playground workspace (Lisp/GLSL deck | Live Preview + Uniforms)."
  (let* ((st (%ensure-shader-state app))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (lisp-buf (ed:make-editor-buffer
                    :name "shader.lisp"
                    :text (if prog (gx.shader:shader-source-string prog) "")
                    :syntax :lisp))
         (glsl-buf (ed:make-editor-buffer
                    :name "shader.frag"
                    :text (if prog (gx.shader:shader-glsl prog) "")
                    :syntax :c))
         (lisp-view (make-instance 'shader-code-view
                                   :id :shader-lisp-editor
                                   :app app
                                   :buffer lisp-buf
                                   :read-only-p nil
                                   :on-compile (lambda () (shader-playground-compile app))))
         (glsl-view (make-instance 'shader-code-view
                                   :id :shader-glsl-view
                                   :app app
                                   :buffer glsl-buf
                                   :read-only-p t))
         (editor-deck (make-instance 'ui-deck
                                     :id :shader-editor-deck
                                     :selected-index 0
                                     :min-w 220 :weight 1
                                     :children (list lisp-view glsl-view)))
         (preview (make-instance 'ui-shader-preview :id :shader-preview :state st))
         (meta-lbl (make-instance 'ui-label :id :shader-meta
                                  :text "" :font :mono-small :color-role :muted))
         (preview-card (make-instance 'ui-section-card
                                      :id :shader-preview-card
                                      :title "Live Preview"
                                      :weight 3
                                      :children (list preview meta-lbl)))
         (err-lbl (make-instance 'ui-wrapped-label
                                 :id :shader-error-label
                                 :text "" :font :mono-small :color-role :err))
         (err-box (make-instance 'ui-vstack
                                 :id :shader-error-box
                                 :well-p t :padding 6 :gap 2 :visible-p nil
                                 :children (list (make-instance 'ui-label
                                                                :text "FAULT GUARD"
                                                                :font :ui-bold :color-role :err)
                                                 err-lbl)))
         (uniforms-box (make-instance 'ui-vstack :id :shader-uniforms-box :padding 2 :gap 4))
         (reset-btn (button "RESET" (lambda () (shader-playground-reset-uniforms app))
                            :id :shader-uniforms-reset
                            :hint "Reset float uniforms to shader defaults"))
         (uniforms-card (make-instance 'ui-section-card
                                       :id :shader-uniforms-card
                                       :title "Uniforms"
                                       :header-actions (list reset-btn)
                                       :min-h 140 :weight 2
                                       :children (list (make-instance 'ui-scroll-view
                                                                      :id :shader-uniforms-scroll
                                                                      :weight 1
                                                                      :children (list uniforms-box)))))
         (right-pane (make-instance 'ui-vstack :padding 0 :gap 6 :min-w 240 :weight 1
                       :children (list preview-card err-box uniforms-card)))
         (split (make-instance 'ui-split-pane
                               :id :shader-split
                               :orientation :horizontal
                               :ratio 0.52
                               :preserve-ratio-p t
                               :weight 1
                               :children (list editor-deck right-pane)))
         (preset-btns
           (loop for (key lbl bid) in *shader-playground-presets*
                 when (gx.shader:find-shader key)
                   collect (let ((k key))
                             (make-instance 'ui-button
                                            :id bid :label lbl
                                            :hint (gx.shader:shader-doc (gx.shader:find-shader k))
                                            :active-fn (lambda ()
                                                         (eq (shader-playground-state-shader-name st) k))
                                            :on-click (lambda ()
                                                        (shader-playground-select-preset app k))))))
         (preset-strip (make-instance 'ui-hstack :padding 2 :gap 4
                         :children (cons (make-instance 'ui-label :text "PRESETS"
                                                        :font :ui-bold :color-role :muted)
                                         preset-btns))))
    (setf (shader-playground-state-preview st) preview
          (shader-playground-state-editor-deck st) editor-deck
          (shader-playground-state-lisp-view st) lisp-view
          (shader-playground-state-glsl-view st) glsl-view
          (shader-playground-state-meta-label st) meta-lbl
          (shader-playground-state-error-box st) err-box
          (shader-playground-state-error-label st) err-lbl
          (shader-playground-state-uniforms-box st) uniforms-box)
    (when prog
      (setf (shader-playground-state-uniform-overrides st)
            (%playground-default-overrides prog (active-theme))))
    (%rebuild-shader-uniform-sliders st :force t)
    (%update-playground-status-widgets st)
    (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1
      :children (list preset-strip split))))

(defun enter-shaders-mode (app)
  "Focus the Shader Playground code editor and ensure preview state is synchronized."
  (let ((st (%get-shader-state app)))
    (when st
      (when (shader-playground-state-preview st)
        (setf (shader-preview-dirty-p (shader-playground-state-preview st)) t))
      (%update-playground-status-widgets st)
      (when (shader-playground-state-lisp-view st)
        (ui-focus (ui-app-root app) (shader-playground-state-lisp-view st))))))

(defun poll-shaders-state (app)
  "Advance live Shader Playground animation at ~30 Hz when playing.
Strictly 0 B allocated when paused (the default) or not active."
  (let ((st (%get-shader-state app)))
    (when (and st (shader-playground-state-playing-p st))
      (let* ((now (get-internal-real-time))
             (last (shader-playground-state-last-tick st))
             (step (max 1 (floor internal-time-units-per-second 30)))
             (dt-ticks (- now last)))
        (when (>= dt-ticks step)
          (setf (shader-playground-state-last-tick st) now)
          (incf (shader-playground-state-preview-time st)
                (min 0.25f0 (/ (float dt-ticks 1.0f0)
                               (float internal-time-units-per-second 1.0f0))))
          (let ((preview (shader-playground-state-preview st)))
            (when preview
              (setf (shader-preview-dirty-p preview) t)
              (ui-invalidate preview)))
          t)))))

(defun close-shader-playground (app)
  "Clean up off-heap preview canvas and cached EGL shader program for APP's Shader Playground."
  (let ((st (%get-shader-state app)))
    (when st
      (destroy-shader-preview (shader-playground-state-preview st))
      (setf (shader-playground-state-playing-p st) nil)
      (remhash app *shader-playground-states*)))
  (values))

(define-command open-shader-playground ((target presentation-object)) ()
  "Open the live CL -> GLSL ES 3.00 Shader Playground in Super-Workbench."
  (open-mode target :shaders))

(let ((*registering-builtins* t))
  (define-workbench-mode :shaders :label "Shaders" :order 55 :key-chord "Ctrl+8" :icon :shaders
    :description "Ctrl+8 · Live CL -> GLSL ES 3.00 Shader Playground & Backdrop Studio"
    :header-builder #'build-shaders-header
    :body-builder   #'build-shaders-body
    :on-enter       #'enter-shaders-mode
    :poll-fn        #'poll-shaders-state))
