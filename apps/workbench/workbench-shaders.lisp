(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Super-Workbench Live CL -> GLSL Shader Playground (:shaders, Ctrl+8)
;;;
;;; Interactive Genera-style Shader Studio backed by GENERIX.UI:UI-SHADER-VIEW:
;;;   - Editable Lisp shader source buffer (Ctrl+Enter live compile) & read-only
;;;     generated GLSL source toggle inside a headerless ui-deck
;;;   - Retained ui-shader-preview (subclass of generix.ui:ui-shader-view):
;;;     3-tier Tier 0 zero-copy GPU sub-quad -> glisp/egl -> CPU fallback,
;;;     interactive u_mouse drag, live resolution & frame-time telemetry,
;;;     Render Scale (1.0x / 0.5x / 0.25x) & FPS Cap (30 / 60 / 15) controls,
;;;     and 0 B steady-state idle allocation when paused
;;;   - Fault Guard retaining last valid source on compiler errors and falling
;;;     back to CPU on GL driver errors
;;;   - Auto-generated live uniform controls for :float, :int, :bool, and
;;;     :vec3 / :vec4 colors synced to the preview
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

(defparameter *shader-playground-scale-presets* '(1.0f0 0.5f0 0.25f0)
  "Cycle order for the Shader Playground render-scale button.")

(defparameter *shader-playground-fps-presets* '(30 60 15)
  "Cycle order for the Shader Playground animation FPS cap button.")

(defstruct shader-playground-state
  app
  (shader-name :plasma-prism)
  (playing-p nil :type boolean)
  (preview-time 1.25f0 :type single-float)
  (render-scale 1.0f0 :type single-float)
  (fps-cap 30 :type fixnum)
  (view-tab :lisp)                ; :lisp | :glsl
  (uniform-overrides nil)         ; alist ((:u-foo . value) ...)
  (uniform-signature nil)         ; cached list of (name type min max step)
  (status-kind :ok)               ; :ok | :err (source) | :gles-fault
  (backend-tag "CPU")             ; "TIER0" | "GLES3" | "GLES2" | "CPU"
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
  scale-btn
  fps-btn
  glsl-btn)

(defvar *shader-playground-states* (make-hash-table :test #'eq :weakness :key)
  "Weak-key table mapping WORKBENCH-APP instances to their SHADER-PLAYGROUND-STATE.")

(defun %get-shader-state (app)
  (gethash app *shader-playground-states*))

(defun %backend-tag-string (backend)
  (case backend
    (:tier0-gpu "TIER0")
    (:gles3 "GLES3")
    (:gles2 "GLES2")
    (otherwise "CPU")))

(defun %format-scale-label (scale)
  (cond
    ((<= scale 0.3f0) "0.25x")
    ((<= scale 0.7f0) "0.5x")
    (t "1.0x")))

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
             (tag (cond
                    ((gx.shader-hal:egl-shader-available-p)
                     (if (gx.shader-hal:egl-shader-gles3-p) "GLES3" "GLES2"))
                    (t "CPU"))))
        (setf (gethash app *shader-playground-states*)
              (make-shader-playground-state :app app :shader-name initial :backend-tag tag)))))

;;; ---------------------------------------------------------------------------
;;; Uniform Helpers (Theme-Synced Defaults + Live Control Overrides)
;;; ---------------------------------------------------------------------------

(defun %clone-uniform-value (val)
  "Copy vector uniform values so live widget edits never mutate shader default specs."
  (if (vectorp val) (copy-seq val) val))

(defun %playground-default-overrides (prog theme)
  "Initialize an override alist for PROG from its defaults merged with THEME colors."
  (when prog
    (let* ((surface (if (eq (gx.shader:shader-kind prog) :finish) :chrome :backdrop))
           (theme-alist (gx.shader:shader-theme-uniforms theme :surface surface))
           (defaults (gx.shader:shader-uniform-default-alist prog)))
      (mapcar (lambda (pair)
                (let ((tpair (assoc (car pair) theme-alist :test #'eq)))
                  (cons (car pair)
                        (%clone-uniform-value (if tpair (cdr tpair) (cdr pair))))))
              defaults))))

(defun %playground-build-uniforms (prog theme overrides)
  "Combine PROG's declared uniforms with THEME defaults and widget OVERRIDES.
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
;;; Retained Shader Preview Widget (UI-SHADER-PREVIEW < UI-SHADER-VIEW)
;;; ---------------------------------------------------------------------------

(defclass ui-shader-preview (ui-shader-view)
  ((state :initarg :state :reader preview-state))
  (:default-initargs :min-w 200 :min-h 220 :weight 1 :focusable-p nil)
  (:documentation "Retained live shader preview widget (subclass of GENERIX.UI:UI-SHADER-VIEW)
rendering via Tier 0 GPU sub-quads, glisp/egl, or CPU fallback with 0 B idle repaints."))

(defun shader-preview-canvas (preview)
  "Return the off-heap RGBA-CANVAS holding the cached rendered frame of a UI-SHADER-PREVIEW."
  (shader-view-canvas preview))

(defun (setf shader-preview-canvas) (val preview)
  (setf (shader-view-canvas preview) val))

(defun shader-preview-backend (preview)
  "Return the active rendering backend keyword (:TIER0-GPU, :GLES3, :GLES2, or :CPU) used by a UI-SHADER-PREVIEW."
  (shader-view-backend preview))

(defun (setf shader-preview-backend) (val preview)
  (setf (shader-view-backend preview) val))

(defun shader-preview-dirty-p (preview)
  (shader-view-dirty-p preview))

(defun (setf shader-preview-dirty-p) (val preview)
  (setf (shader-view-dirty-p preview) val))

(defun shader-preview-egl-prog-id (preview)
  (generix.ui::%sv-egl-prog-id preview))

(defun (setf shader-preview-egl-prog-id) (val preview)
  (setf (generix.ui::%sv-egl-prog-id preview) val))

(defun shader-preview-rendered-name (preview)
  (generix.ui::%sv-rendered-name preview))

(defun shader-preview-rendered-rev (preview)
  (generix.ui::%sv-rendered-rev preview))

(defun destroy-shader-preview (preview)
  "Release GPU targets, EGL shader programs, and off-heap RGBA-CANVAS owned by PREVIEW."
  (destroy-shader-view preview))

(defun %preview-ensure-egl-program (preview prog)
  (generix.ui::%sv-ensure-egl-program preview prog))

(defun %preview-current-p (preview prog)
  (generix.ui::%sv-current-p preview prog))

(defun %update-playground-status-widgets (st)
  "Synchronize status LED, status badge, metadata/telemetry readout, and Fault Guard banner on ST."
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
      (let* ((tw (if preview (shader-view-target-width preview) 0))
             (th (if preview (shader-view-target-height preview) 0))
             (ms (if preview (shader-view-last-render-ms preview) 0.0f0))
             (tsec (if preview (shader-view-time preview)
                       (shader-playground-state-preview-time st)))
             (txt (cond
                    ((null prog) "No shader selected")
                    ((and (plusp tw) (plusp th))
                     (format nil "~A · ~(~A~) · rev #~D  · ~,2Fs · ~Dx~D · ~,1Fms · ~A"
                             (gx.shader:shader-title prog)
                             (gx.shader:shader-kind prog)
                             (gx.shader:shader-revision prog)
                             tsec tw th ms tag))
                    (t
                     (format nil "~A · ~(~A~) · rev #~D  · ~,2Fs · ~A"
                             (gx.shader:shader-title prog)
                             (gx.shader:shader-kind prog)
                             (gx.shader:shader-revision prog)
                             tsec tag)))))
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

(defun %on-preview-rendered (preview prog backend gl-err)
  "Post-render hook synchronizing Playground status widgets, Fault Guard, and telemetry."
  (declare (ignore prog))
  (let ((st (preview-state preview)))
    (when st
      (setf (shader-playground-state-preview-time st) (shader-view-time preview))
      ;; Never clear a source error when repainting the retained last-good revision.
      (unless (eq (shader-playground-state-status-kind st) :err)
        (cond (gl-err
               (setf (shader-playground-state-status-kind st) :gles-fault
                     (shader-playground-state-error-text st) gl-err))
              ((member backend '(:tier0-gpu :gles3 :gles2))
               (setf (shader-playground-state-status-kind st) :ok
                     (shader-playground-state-error-text st) nil))))
      (let ((tag (%backend-tag-string backend)))
        (unless (equal tag (shader-playground-state-backend-tag st))
          (setf (shader-playground-state-backend-tag st) tag)))
      (%update-playground-status-widgets st))))

(defun %render-shader-preview (node tw th theme)
  "Directly render NODE's active shader into its off-heap preview canvas at TW x TH pixels."
  (let* ((st (preview-state node))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (saved-scale (shader-view-render-scale node)))
    (setf (shader-view-shader node) (shader-playground-state-shader-name st)
          (shader-view-time node) (shader-playground-state-preview-time st))
    (unwind-protect
         (progn
           (setf (shader-view-render-scale node) 1.0f0)
           (when prog
             (generix.ui::%sv-render-canvas-now node prog tw th +canvas-scale-fp-one+ theme)))
      (setf (shader-view-render-scale node) saved-scale))
    (%on-preview-rendered node prog (shader-view-backend node) (shader-view-last-error node))))

;;; ---------------------------------------------------------------------------
;;; Compact Color Swatch Widget for :VEC3 / :VEC4 Uniform Rows
;;; ---------------------------------------------------------------------------

(defclass ui-color-swatch (ui-node)
  ((color-fn :initarg :color-fn :reader swatch-color-fn))
  (:default-initargs :min-w 18 :min-h 18 :focusable-p nil)
  (:documentation "Compact live RGB/RGBA color swatch indicator for shader vector uniforms."))

(defmethod ui-measure ((node ui-color-swatch) w h)
  (declare (ignore w h))
  (values (max 16 (ui-min-w node)) (max 16 (ui-min-h node))))

(defun %vec-to-rgba32 (vec)
  (let* ((n (if (vectorp vec) (length vec) 0))
         (r (if (> n 0) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 0) 1.0f0))))) 0))
         (g (if (> n 1) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 1) 1.0f0))))) 0))
         (b (if (> n 2) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 2) 1.0f0))))) 0)))
    (logior (ash r 24) (ash g 16) (ash b 8) #xFF)))

(defun %format-vec-hex (vec)
  (let* ((n (if (vectorp vec) (length vec) 0))
         (r (if (> n 0) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 0) 1.0f0))))) 0))
         (g (if (> n 1) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 1) 1.0f0))))) 0))
         (b (if (> n 2) (max 0 (min 255 (round (* 255.0f0 (float (aref vec 2) 1.0f0))))) 0)))
    (format nil "#~2,'0X~2,'0X~2,'0X" r g b)))

(defmethod ui-render ((node ui-color-swatch) c theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (sz (max 12 (min w h 18)))
         (sx (+ x (floor (- w sz) 2)))
         (sy (+ y (floor (- h sz) 2)))
         (rgba (%vec-to-rgba32 (and (swatch-color-fn node) (funcall (swatch-color-fn node))))))
    (canvas-fill-rect c sx sy sz sz rgba)
    (canvas-stroke-rect c sx sy sz sz 1 (theme-hairline theme))))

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
;;; Uniform Controls Builder (:FLOAT, :INT, :BOOL, :VEC3/:VEC4) & Actions
;;; ---------------------------------------------------------------------------

(defun %format-uniform-float (val step)
  (if (< step 0.01f0)
      (format nil "~,3F" val)
      (format nil "~,2F" val)))

(defun %uniform-set-override (st uname val)
  (let ((ov (assoc uname (shader-playground-state-uniform-overrides st) :test #'eq)))
    (if ov
        (setf (cdr ov) val)
        (push (cons uname val) (shader-playground-state-uniform-overrides st))))
  (when (shader-playground-state-preview st)
    (shader-view-mark-dirty (shader-playground-state-preview st))))

(defun %uniform-get-override (st uname default)
  (let ((ov (assoc uname (shader-playground-state-uniform-overrides st) :test #'eq)))
    (if ov (cdr ov) default)))

(defun %uniform-specs-signature (prog)
  (loop for spec in (and prog (gx.shader:shader-uniform-specs prog))
        when (member (gx.shader:shader-uniform-type spec) '(:float :int :bool :vec3 :vec4))
          collect (list (gx.shader:shader-uniform-name spec)
                        (gx.shader:shader-uniform-type spec)
                        (gx.shader:shader-uniform-min spec)
                        (gx.shader:shader-uniform-max spec)
                        (gx.shader:shader-uniform-step spec))))

(defun %make-float-uniform-row (st spec)
  (let* ((uname (gx.shader:shader-uniform-name spec))
         (lo (float (or (gx.shader:shader-uniform-min spec) 0.0f0) 1.0f0))
         (hi (float (or (gx.shader:shader-uniform-max spec) (max 1.0f0 (+ lo 1.0f0))) 1.0f0))
         (raw-step (or (gx.shader:shader-uniform-step spec)
                       (max 0.01f0 (/ (- hi lo) 100.0f0))))
         (step (max 0.001f0 (float raw-step 1.0f0)))
         (nsteps (max 1 (min 1000 (round (- hi lo) step))))
         (cur (float (or (%uniform-get-override st uname (gx.shader:shader-uniform-default spec)) lo)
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
                                                 (v (min hi (max lo (+ lo (* (float idx 1.0f0) step))))))
                                            (%uniform-set-override st uname v)
                                            (setf (ui-label-text val-lbl) (%format-uniform-float v step))
                                            (ui-invalidate val-lbl))))))
    (make-instance 'ui-hstack :padding 0 :gap 6
      :children (list (make-instance 'ui-label
                                     :text (string-downcase (symbol-name uname))
                                     :font :mono-small :min-w 98)
                      slider
                      val-lbl))))

(defun %make-int-uniform-row (st spec)
  (let* ((uname (gx.shader:shader-uniform-name spec))
         (lo (round (or (gx.shader:shader-uniform-min spec) -16)))
         (hi (round (or (gx.shader:shader-uniform-max spec) (max 16 (+ lo 16)))))
         (step (max 1 (round (or (gx.shader:shader-uniform-step spec) 1))))
         (cur (max lo (min hi (round (or (%uniform-get-override st uname
                                                                (gx.shader:shader-uniform-default spec))
                                         0)))))
         (val-lbl (make-instance 'ui-badge
                                 :id (intern (format nil "SHADER-UNIFORM-VAL-~A" (symbol-name uname)) :keyword)
                                 :text (format nil "~D" cur)
                                 :min-w 46 :font :mono-small))
         (apply-delta
           (lambda (delta)
             (let* ((prev (round (or (%uniform-get-override st uname cur) cur)))
                    (next (max lo (min hi (+ prev delta)))))
               (%uniform-set-override st uname next)
               (setf (ui-label-text val-lbl) (format nil "~D" next))
               (ui-invalidate val-lbl))))
         (dec-btn (button "-" (lambda () (funcall apply-delta (- step)))
                          :id (intern (format nil "SHADER-UNIFORM-DEC-~A" (symbol-name uname)) :keyword)
                          :hint (format nil "Decrease ~A by ~D" (string-downcase (symbol-name uname)) step)))
         (inc-btn (button "+" (lambda () (funcall apply-delta step))
                          :id (intern (format nil "SHADER-UNIFORM-INC-~A" (symbol-name uname)) :keyword)
                          :hint (format nil "Increase ~A by ~D" (string-downcase (symbol-name uname)) step))))
    (make-instance 'ui-hstack
                   :id (intern (format nil "SHADER-UNIFORM-~A" (symbol-name uname)) :keyword)
                   :padding 0 :gap 6
                   :children (list (make-instance 'ui-label
                                                  :text (string-downcase (symbol-name uname))
                                                  :font :mono-small :min-w 98)
                                   dec-btn val-lbl inc-btn))))

(defun %make-bool-uniform-row (st spec)
  (let* ((uname (gx.shader:shader-uniform-name spec))
         (cur (not (null (%uniform-get-override st uname (gx.shader:shader-uniform-default spec)))))
         (sid (intern (format nil "SHADER-UNIFORM-~A" (symbol-name uname)) :keyword))
         (toggle (make-instance 'ui-toggle
                                :id sid
                                :value cur
                                :label (if cur "ON" "OFF")
                                :action (lambda (node)
                                          (let ((v (not (null (ui-value node)))))
                                            (%uniform-set-override st uname v)
                                            (setf (ui-label-text node) (if v "ON" "OFF"))
                                            (ui-invalidate node))))))
    (make-instance 'ui-hstack :padding 0 :gap 6
      :children (list (make-instance 'ui-label
                                     :text (string-downcase (symbol-name uname))
                                     :font :mono-small :min-w 98)
                      toggle))))

(defun %make-color-uniform-row (st spec)
  (let* ((uname (gx.shader:shader-uniform-name spec))
         (utype (gx.shader:shader-uniform-type spec))
         (dim (if (eq utype :vec3) 3 4))
         (raw (%uniform-get-override st uname (gx.shader:shader-uniform-default spec)))
         (vec (if (and (vectorp raw) (>= (length raw) dim))
                  (copy-seq raw)
                  (if (= dim 3)
                      (vector 0.5f0 0.5f0 0.5f0)
                      (vector 0.5f0 0.5f0 0.5f0 1.0f0)))))
    ;; Ensure the mutable copy is stored in overrides
    (let ((ov (assoc uname (shader-playground-state-uniform-overrides st) :test #'eq)))
      (if ov
          (setf (cdr ov) vec)
          (push (cons uname vec) (shader-playground-state-uniform-overrides st))))
    (let* ((swatch (make-instance 'ui-color-swatch
                                  :id (intern (format nil "SHADER-UNIFORM-SWATCH-~A" (symbol-name uname)) :keyword)
                                  :color-fn (lambda () (%uniform-get-override st uname vec))))
           (hex-lbl (make-instance 'ui-badge
                                   :id (intern (format nil "SHADER-UNIFORM-VAL-~A" (symbol-name uname)) :keyword)
                                   :text (%format-vec-hex vec)
                                   :min-w 62 :font :mono-small))
           (make-ch-slider
             (lambda (idx suffix)
               (let ((init (max 0 (min 100 (round (* 100.0f0 (float (aref vec idx) 1.0f0)))))))
                 (make-instance 'ui-slider
                                :id (intern (format nil "SHADER-UNIFORM-~A-~A" (symbol-name uname) suffix) :keyword)
                                :min 0 :max 100 :value init
                                :min-w 38 :weight 1
                                :action (lambda (node)
                                          (let* ((cur-vec (%uniform-get-override st uname vec))
                                                 (v (/ (float (ui-value node) 1.0f0) 100.0f0)))
                                            (setf (aref cur-vec idx) v)
                                            (%uniform-set-override st uname cur-vec)
                                            (setf (ui-label-text hex-lbl) (%format-vec-hex cur-vec))
                                            (ui-invalidate swatch)
                                            (ui-invalidate hex-lbl))))))))
      (make-instance 'ui-hstack
                     :id (intern (format nil "SHADER-UNIFORM-~A" (symbol-name uname)) :keyword)
                     :padding 0 :gap 4
                     :children (list (make-instance 'ui-label
                                                    :text (string-downcase (symbol-name uname))
                                                    :font :mono-small :min-w 72)
                                     swatch
                                     (funcall make-ch-slider 0 "R")
                                     (funcall make-ch-slider 1 "G")
                                     (funcall make-ch-slider 2 "B")
                                     hex-lbl)))))

(defun %rebuild-shader-uniform-sliders (st &key force)
  "Populate the Uniforms card with live controls for :FLOAT, :INT, :BOOL, and :VEC3/:VEC4 uniforms."
  (let* ((box (shader-playground-state-uniforms-box st))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st)))
         (sig (%uniform-specs-signature prog)))
    (when (and box (or force (not (equal sig (shader-playground-state-uniform-signature st)))))
      (setf (shader-playground-state-uniform-signature st) sig)
      (let ((rows nil))
        (dolist (spec (and prog (gx.shader:shader-uniform-specs prog)))
          (case (gx.shader:shader-uniform-type spec)
            (:float (push (%make-float-uniform-row st spec) rows))
            (:int   (push (%make-int-uniform-row st spec) rows))
            (:bool  (push (%make-bool-uniform-row st spec) rows))
            ((:vec3 :vec4) (push (%make-color-uniform-row st spec) rows))))
        (ui-rebuild-children box
                             (if rows
                                 (nreverse rows)
                                 (list (make-instance 'ui-label
                                                      :text "This shader has no editable uniform parameters."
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
  "Load registered shader NAME into APP's Shader Playground editor, GLSL view, uniforms, and preview."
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
      (let ((preview (shader-playground-state-preview st)))
        (when preview
          (setf (shader-view-shader preview) (gx.shader:shader-name prog)
                (shader-view-dirty-p preview) t)))
      (%update-playground-status-widgets st)
      (when (ui-app-root app)
        (ui-invalidate (ui-app-root app) :layout t))
      (status app (format nil "Shader: ~A (~(~A~))" (gx.shader:shader-title prog) (gx.shader:shader-name prog)))
      prog)))

(defun %compatible-override-p (old-val fresh-val)
  (or (and (numberp old-val) (numberp fresh-val))
      (and (typep old-val 'boolean) (typep fresh-val 'boolean))
      (and (vectorp old-val) (vectorp fresh-val) (= (length old-val) (length fresh-val)))))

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
               ;; Keep existing widget overrides for matching uniform names across recompiles.
               (dolist (pair fresh-ov)
                 (let ((old (assoc (car pair) prev-ov :test #'eq)))
                   (when (and old (%compatible-override-p (cdr old) (cdr pair)))
                     (setf (cdr pair) (%clone-uniform-value (cdr old))))))
               (setf (shader-playground-state-shader-name st) (gx.shader:shader-name prog)
                     (shader-playground-state-uniform-overrides st) fresh-ov))
             (when gview
               (ed:buffer-replace-text (code-buffer gview) (gx.shader:shader-glsl prog)))
             ;; Validate EGL/GLES shader compilation immediately when available (Fault Guard).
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
             (when preview
               (setf (shader-view-shader preview) (gx.shader:shader-name prog)
                     (shader-view-dirty-p preview) t))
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
  "Toggle APP's Shader Playground code pane between editable Lisp source and generated GLSL."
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
  "Toggle live animation playback in APP's Shader Playground (0 B idle when paused)."
  (let* ((st (%ensure-shader-state app))
         (preview (shader-playground-state-preview st))
         (next (not (shader-playground-state-playing-p st))))
    (setf (shader-playground-state-playing-p st) next)
    (when preview
      (setf (shader-view-playing-p preview) next
            (generix.ui::%sv-last-tick preview) (get-internal-real-time)))
    (when (shader-playground-state-play-btn st)
      (setf (ui-label-text (shader-playground-state-play-btn st))
            (if next "PAUSE" "PLAY"))
      (ui-invalidate (shader-playground-state-play-btn st)))
    next))

(defun shader-playground-cycle-scale (app)
  "Cycle APP's Shader Playground preview render scale (1.0x -> 0.5x -> 0.25x)."
  (let* ((st (%ensure-shader-state app))
         (cur (shader-playground-state-render-scale st))
         (tail (member cur *shader-playground-scale-presets*
                       :test (lambda (a b) (< (abs (- a b)) 0.05f0))))
         (next (if (and tail (cdr tail)) (cadr tail) (first *shader-playground-scale-presets*)))
         (preview (shader-playground-state-preview st)))
    (setf (shader-playground-state-render-scale st) next)
    (when preview
      (setf (shader-view-render-scale preview) next)
      (shader-view-mark-dirty preview))
    (when (shader-playground-state-scale-btn st)
      (setf (ui-label-text (shader-playground-state-scale-btn st)) (%format-scale-label next))
      (ui-invalidate (shader-playground-state-scale-btn st)))
    (status app (format nil "Shader preview scale: ~A" (%format-scale-label next)))
    next))

(defun shader-playground-cycle-fps (app)
  "Cycle APP's Shader Playground animation FPS cap (30 -> 60 -> 15 FPS)."
  (let* ((st (%ensure-shader-state app))
         (cur (shader-playground-state-fps-cap st))
         (tail (member cur *shader-playground-fps-presets* :test #'=))
         (next (if (and tail (cdr tail)) (cadr tail) (first *shader-playground-fps-presets*)))
         (preview (shader-playground-state-preview st)))
    (setf (shader-playground-state-fps-cap st) next)
    (when preview
      (setf (shader-view-fps-cap preview) next))
    (when (shader-playground-state-fps-btn st)
      (setf (ui-label-text (shader-playground-state-fps-btn st)) (format nil "~D FPS" next))
      (ui-invalidate (shader-playground-state-fps-btn st)))
    (status app (format nil "Shader preview FPS cap: ~D FPS" next))
    next))

(defun shader-playground-step-time (app &optional (delta 0.25f0))
  "Advance APP's Shader Playground preview u-time by DELTA seconds and repaint."
  (let* ((st (%ensure-shader-state app))
         (preview (shader-playground-state-preview st)))
    (incf (shader-playground-state-preview-time st) (float delta 1.0f0))
    (when preview
      (setf (shader-view-time preview) (shader-playground-state-preview-time st))
      (shader-view-mark-dirty preview))
    (%update-playground-status-widgets st)
    (shader-playground-state-preview-time st)))

(defun shader-playground-reset-uniforms (app)
  "Reset all Shader Playground uniform controls for APP to theme-synced shader defaults."
  (let* ((st (%ensure-shader-state app))
         (prog (gx.shader:find-shader (shader-playground-state-shader-name st))))
    (when prog
      (setf (shader-playground-state-uniform-overrides st)
            (%playground-default-overrides prog (active-theme)))
      (%rebuild-shader-uniform-sliders st :force t)
      (when (shader-playground-state-preview st)
        (shader-view-mark-dirty (shader-playground-state-preview st)))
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
                              :hint "Ctrl+Enter · Compile CL shader -> GLSL ES"))
         (glsl-btn (make-instance 'ui-button :id :shader-toggle-glsl :label "GLSL"
                                  :hint "Toggle between Lisp shader source and generated GLSL"
                                  :active-fn (lambda () (eq (shader-playground-state-view-tab st) :glsl))
                                  :on-click (lambda () (shader-playground-toggle-glsl app))))
         (play-btn (make-instance 'ui-button :id :shader-play-toggle :label "PLAY"
                                  :hint "Play/Pause live preview animation (0 B idle when paused)"
                                  :active-fn (lambda () (shader-playground-state-playing-p st))
                                  :on-click (lambda () (shader-playground-toggle-play app))))
         (step-btn (button "+0.25s" (lambda () (shader-playground-step-time app 0.25f0))
                           :id :shader-step
                           :hint "Advance preview u-time by +0.25 seconds"))
         (scale-btn (button (%format-scale-label (shader-playground-state-render-scale st))
                            (lambda () (shader-playground-cycle-scale app))
                            :id :shader-scale-cycle
                            :hint "Cycle preview render resolution scale (1.0x / 0.5x / 0.25x)"))
         (fps-btn (button (format nil "~D FPS" (shader-playground-state-fps-cap st))
                          (lambda () (shader-playground-cycle-fps app))
                          :id :shader-fps-cycle
                          :hint "Cycle animation FPS cap (30 / 60 / 15 FPS)"))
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
          (shader-playground-state-scale-btn st) scale-btn
          (shader-playground-state-fps-btn st) fps-btn
          (shader-playground-state-status-led st) led
          (shader-playground-state-status-badge st) badge)
    (make-instance 'ui-hstack :padding 0 :gap 4
      :children (list compile-btn glsl-btn play-btn step-btn scale-btn fps-btn
                      apply-btn clear-btn led badge))))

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
         (preview (make-instance 'ui-shader-preview
                                 :id :shader-preview
                                 :state st
                                 :shader (shader-playground-state-shader-name st)
                                 :time (shader-playground-state-preview-time st)
                                 :playing-p (shader-playground-state-playing-p st)
                                 :render-scale (shader-playground-state-render-scale st)
                                 :fps-cap (shader-playground-state-fps-cap st)
                                 :uniform-fn (lambda (view p theme)
                                               (declare (ignore view))
                                               (%playground-build-uniforms
                                                p theme (shader-playground-state-uniform-overrides st)))
                                 :on-render #'%on-preview-rendered))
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
                            :hint "Reset shader uniforms to theme-synced defaults"))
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
  "Advance live Shader Playground animation via UI-SHADER-VIEW:SHADER-VIEW-POLL when playing.
Strictly 0 B allocated when paused (the default) or not active."
  (let ((st (%get-shader-state app)))
    (when (and st (shader-playground-state-playing-p st))
      (let ((preview (shader-playground-state-preview st)))
        (when (and preview (shader-view-poll preview))
          (setf (shader-playground-state-preview-time st) (shader-view-time preview))
          t)))))

(defun close-shader-playground (app)
  "Clean up GPU targets, off-heap preview canvas, and cached EGL shader program for APP's Shader Playground."
  (let ((st (%get-shader-state app)))
    (when st
      (destroy-shader-preview (shader-playground-state-preview st))
      (setf (shader-playground-state-playing-p st) nil)
      (remhash app *shader-playground-states*)))
  (values))

;; A mode extension can host the Playground alongside other tools. Keep
;; explicit requests distinct from selecting the containing rail button.
(defvar *shader-playground-requested* nil)

(define-command open-shader-playground ((target presentation-object)) ()
  "Open the live CL -> GLSL ES Shader Playground in Super-Workbench."
  (let* ((*shader-playground-requested* t)
         (result (open-mode target :shaders)))
    (when (and result (keywordp target) (gx.shader:find-shader target))
      (shader-playground-select-preset (native-window-app result) target))
    result))

(let ((*registering-builtins* t))
  (define-workbench-mode :shaders :label "Shaders" :order 55 :key-chord "Ctrl+8" :icon :shaders
    :description "Ctrl+8 · Live CL -> GLSL ES Shader Playground & Backdrop Studio"
    :header-builder #'build-shaders-header
    :body-builder   #'build-shaders-body
    :on-enter       #'enter-shaders-mode
    :poll-fn        #'poll-shaders-state))
