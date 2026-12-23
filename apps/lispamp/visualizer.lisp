;;;; One short history per deck. The detached view and the Workbench preview
;;;; read it independently, never opening a second PipeWire connection.
(in-package #:generix.lispamp)

(defstruct visuals
  (xy (zeros (* 6 +stereo-size+))) (rows (zeros (* 32 20)))
  panel view window preview (scene (first *factory-scenes*)) saved)

(defun rack (app)
  (or (visuals-of app)
      (setf (visuals-of app) (make-visuals :saved (handler-case (read-scenes)
                                                   (error (e)
                                                     (message-line app (princ-to-string e)) nil))))))

(defun push-history (state app)
  (let ((xy (visuals-xy state)) (rows (visuals-rows state)))
    (replace xy xy :start1 +stereo-size+)
    (replace xy (stereo-buffer app))
    (replace rows rows :start1 20)
    (replace rows (analyzer-bands (analyzer-of app)))))

(defun paint-xy (canvas xy)
  (declare (type floats xy))
  (canvas-clear canvas #x000000ff)
  (loop for i downfrom 5 to 0
        for ink across #(#x130000ff #x210000ff #x340000ff #x570000ff #x920000ff #xff0000ff)
        for start = (* +stereo-size+ i) do
    (let ((px nil) (py nil))
      (loop for j from start below (+ start +stereo-size+) by 2
            for l = (aref xy j) for r = (aref xy (1+ j))
            for x = (+ 192 (round (* 155f0 (max -1f0 (min 1f0 l)))))
            for y = (- 192 (round (* 155f0 (max -1f0 (min 1f0 r))))) do
        (when px (canvas-draw-line canvas px py x y ink :thickness (if (zerop i) 2 1)))
        (setf px x py y)))))

(defun paint-ridges (canvas rows)
  ;; R encodes wire intensity, G masks the sky. Paint far to near so that
  ;; a loud band in front hides the lines behind it.
  (declare (type floats rows))
  (canvas-clear canvas #x000000ff)
  (let ((prev-x nil) (prev-y nil) (last-x (make-array 20)) (last-y (make-array 20)))
    (declare (dynamic-extent last-x last-y))
    (loop for i downfrom 31 to 0
          for depth = (/ (- 31 i) 31f0)
          for width = (round (+ 320 (* 570 depth)))
          for base = (+ 154 (round (* depth depth 232)))
          for ink = (logior #x00ff00ff (ash (round (+ 80 (* 175 depth))) 24)) do
      (setf prev-x nil)
      (dotimes (j 20)
        (let* ((x (+ 320 (round (* (- j 9.5f0) width) 19)))
               (level (aref rows (+ (* 20 i) j)))
               (y (- base (round (* level (+ 47f0 (* depth 90)))))))
          (when prev-x
            (loop for px from prev-x below x
                  for top = (+ prev-y (round (* (- px prev-x) (- y prev-y)) (- x prev-x)))
                  do (canvas-fill-rect canvas px top 1 (- 360 top) #x00ff00ff))
            (canvas-draw-line canvas prev-x prev-y x y ink))
          (when (< i 31)
            (canvas-draw-line canvas x y (aref last-x j) (aref last-y j) #x62ff00ff))
          (setf (aref last-x j) x (aref last-y j) y prev-x x prev-y y))))))

(defstruct image-input name canvas texture sampler)
(defstruct (patch-scene (:include scene)) key)
(defvar *patch-library* nil)
(defvar *patch-loader* nil)
(defvar *patch-editor* nil)

(defclass visual-view (ui-shader-view)
  ((app :initarg :app :accessor view-deck)
   (consume :initform nil :accessor view-feed)
   (cleanup :initform nil :accessor view-cleanup)
   (controls :initform nil :accessor view-controls)
   (trims :initform nil :accessor view-trims)
   (selected-trim :initform nil :accessor selected-trim)
   (untrimmed :initform nil :accessor untrimmed-uniforms)
   (inputs :initform nil :accessor view-inputs))
  (:default-initargs :playing-p t :mouse-enabled-p t :fps-cap 30))

(defmethod ui-measure ((view visual-view) w h)
  ;; Let a narrow player keep its two-row toolbar and slider on a short
  ;; output. The picture still receives all surplus height.
  (if (eq :visual-view (ui-id view))
      (values (ui-min-w view) (ui-min-h view))
      (call-next-method)))

(defun patch-scenes ()
  (when *patch-library*
    (loop for name in (ignore-errors (funcall *patch-library*))
          collect (make-patch-scene
                   :title (if (and (plusp (length name)) (char= #\@ (char name 0)))
                              (format nil "Preset / ~A" (subseq name 1))
                              (format nil "Afterimage / ~A" name))
                   :key name))))

(defun discard-patch (view)
  (when (and view (view-cleanup view))
    (let ((cleanup (view-cleanup view)))
      (setf (untrimmed-uniforms view) nil (view-trims view) nil (selected-trim view) nil
            (view-cleanup view) nil (view-feed view) nil
            (shader-view-uniform-fn view) nil (shader-view-on-render view) nil)
      (funcall cleanup))))

(defun release-view (view)
  (when view
    (dolist (input (view-inputs view))
      (when (image-input-texture input)
        (gx.shader-hal:egl-shader-destroy-texture (image-input-texture input)))
      (destroy-rgba-canvas (image-input-canvas input)))
    (setf (view-inputs view) nil)
    (destroy-shader-view view)))

(defun cpu-sampler (canvas w h)
  (gx.shader:make-shader-sampler
   :width w :height h
   :fn (lambda (u v)
         (let* ((x (min (1- w) (floor (* w (fraction u)))))
                (y (min (1- h) (floor (* h (fraction v)))))
                (pixel (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* w y))))))
           (vector (/ (ldb (byte 8 16) pixel) 255f0) (/ (ldb (byte 8 8) pixel) 255f0)
                   (/ (ldb (byte 8 0) pixel) 255f0) 1f0)))))

(defun sampler-input (view name)
  (or (find name (view-inputs view) :key #'image-input-name)
      (let* ((xy (eq name :trace)) (w (if xy 384 640)) (h (if xy 384 360))
             (canvas (make-rgba-canvas w h))
             (input (make-image-input :name name :canvas canvas :sampler (cpu-sampler canvas w h))))
        (canvas-clear canvas #x000000ff)
        (push input (view-inputs view))
        input)))

(defun sample-buffer (view name)
  (let* ((state (rack (view-deck view))) (input (sampler-input view name))
         (canvas (image-input-canvas input)) (texture (image-input-texture input)))
    (ecase name
      (:trace (paint-xy canvas (visuals-xy state)))
      (:ridges (paint-ridges canvas (visuals-rows state)))
      (:feedback nil))
    (when (gx.shader-hal:egl-shader-available-p)
      (if texture
          (gx.shader-hal:egl-shader-update-canvas texture canvas)
          (setf (image-input-texture input) (gx.shader-hal:egl-shader-upload-canvas canvas))))
    (values (image-input-sampler input) (or (image-input-texture input) 0))))

(defun remember-frame (view program backend error)
  (declare (ignore program backend error))
  ;; Copy the completed frame only. The renderer may replace its output
  ;; canvas just before uniform dispatch, particularly on resize.
  (let ((input (find :feedback (view-inputs view) :key #'image-input-name)))
    (when (and input (shader-view-canvas view))
      (blit-bgra-canvas-scaled (image-input-canvas input) (shader-view-canvas view) 0 0 640 360))))

(defun visual-uniforms (view program theme)
  (declare (ignore theme))
  (let ((cpu nil) (gpu nil) (controls (view-controls view)))
    (dolist (spec (gx.shader:shader-uniform-specs program))
      (let ((name (gx.shader:shader-uniform-name spec)) (ty (gx.shader:shader-uniform-type spec)))
        (multiple-value-bind (cv gv)
            (if (eq ty :sampler2d)
                (sample-buffer view name)
                (let ((value (mapped-value (view-deck view) spec (pop controls))))
                  (values value value)))
          (push (cons name cv) cpu)
          (push (list (gx.shader:shader-uniform-glsl-name spec) ty gv) gpu))))
    (values cpu gpu)))

(defun set-view-scene (view scene)
  (when (patch-scene-p scene)
    (unless *patch-loader* (error "Open Afterimage to load this patch"))
    (multiple-value-bind (program uniforms rendered feed close) (funcall *patch-loader* (patch-scene-key scene))
      (release-view view)
      (discard-patch view)
      (setf (shader-view-shader view) program (view-controls view) nil
            (view-feed view) feed (view-cleanup view) close
            (shader-view-uniform-fn view) uniforms (shader-view-on-render view) rendered
            (shader-view-prefer-tier0-p view)
            (not (find :sampler2d (gx.shader:shader-uniform-specs program) :key #'gx.shader:shader-uniform-type))
            (shader-view-max-width view) (if (gx.shader-hal:egl-shader-available-p) 960 144)
            (shader-view-max-height view) (if (gx.shader-hal:egl-shader-available-p) 640 96)
            (shader-view-fps-cap view) (if (gx.shader-hal:egl-shader-available-p) 30 12))
      (shader-view-mark-dirty view)
      (return-from set-view-scene program)))
  (let* ((program (compile-scene (scene-source scene)))
         (controls (controls-for program (scene-settings scene)))
         (gpu (gx.shader-hal:egl-shader-available-p)))
    ;; The previous view survives a compile or mapping error. Samplers use
    ;; EGL's own textures, which cannot be passed to a wlroots GL context.
    (release-view view)
    (discard-patch view)
    (setf (shader-view-shader view) program
          (view-controls view) controls
          (shader-view-uniform-fn view) #'visual-uniforms
          (shader-view-on-render view) #'remember-frame
          (shader-view-prefer-tier0-p view)
          (not (find :sampler2d (gx.shader:shader-uniform-specs program)
                     :key #'gx.shader:shader-uniform-type))
          (shader-view-max-width view) (if gpu 960 144)
          (shader-view-max-height view) (if gpu 600 96)
          (shader-view-fps-cap view) (if gpu 30 12))
    (shader-view-mark-dirty view)
    program))

(defun inline-visual-p (app)
  (let ((state (visuals-of app)))
    (and state (visuals-panel state) (not (visuals-window state))
         (ui-visible-p (visuals-panel state)))))

(defun screen-active-p (app)
  (let ((state (visuals-of app)))
    (and state (or (visuals-window state) (and (not (dormant-p app)) (not (shaded-p app)) (inline-visual-p app))))))

(defun visual-active-p (app)
  (and (visuals-of app)
       (or (screen-active-p app) (visuals-preview (visuals-of app)))))

(defun refresh-patch-image (app)
  (let ((state (visuals-of app)))
    (when (and state (patch-scene-p (visuals-scene state)) (visuals-view state))
      (shader-view-mark-dirty (visuals-view state)))))

(defun attach-patch-feed (app)
  (let ((tap (current-tap app)) (state (visuals-of app)))
    (when (typep tap 'pw-tap)
      (setf (tap-consumer tap)
            (and state (screen-active-p app) (visuals-view state) (view-feed (visuals-view state)))))))

(defun advance-visuals (app)
  (when (visual-active-p app)
    (let ((state (visuals-of app)))
      (push-history state app)
      (when (and (screen-active-p app) (view-feed (visuals-view state))
                 (not (typep (current-tap app) 'pw-tap)))
        ;; Mocks and non-streaming taps deliver one representative frame
        ;; per display tick. A real monitor forwards all 48 kHz samples.
        (dotimes (i 3) (funcall (view-feed (visuals-view state)) (stereo-buffer app))))
      (when (and (screen-active-p app) (shader-view-poll (visuals-view state))
                 (visuals-window state) (visual-fullscreen-p (visuals-window state))
                 (shader-view-dirty-p (visuals-view state)))
        ;; Normal damage is clipped to the area inside the title bar.
        (setf (win:native-window-dirty-p (visuals-window state)) t))
      (when (visuals-preview state) (shader-view-poll (visuals-preview state))))))

(declaim (ftype function prepare-trims))
(defun choose-scene (app scene)
  (let* ((state (rack app)) (view (visuals-view state)))
    (handler-case
        (progn
          (when view (set-view-scene view scene))
          (setf (visuals-scene state) scene)
          (when (current-track app) (message-line app ""))
          (attach-patch-feed app)
          (when view
            (set-text app :scene-name (scene-title scene))
            (prepare-trims view scene))
          t)
      (error (e) (message-line app (princ-to-string e)) nil))))

(defun step-scene (app &optional backwards)
  (let* ((state (rack app)) (scenes (append *factory-scenes* (visuals-saved state) (patch-scenes)))
         (index (or (position (scene-title (visuals-scene state)) scenes :key #'scene-title
                              :test #'string-equal :start 0) 0)))
    (choose-scene app (nth (mod (+ index (if backwards -1 1)) (length scenes)) scenes))))

(defun cycle-scene-if-open (app)
  (when (screen-active-p app) (step-scene app) t))

(defclass visual-window (ui-window-app)
  ((deck :initarg :deck :reader parent-deck))
  (:default-initargs :title "LispAmp | Visualizer"))

(defun visual-fullscreen-p (win)
  (= (wm:engine-fullscreen-surface-id (session:session-engine session:*active-session*))
     (wm:surface-entry-id (win:window-entry win))))

(defmethod win:app-render ((window visual-window) pane)
  ;; A fullscreen native window normally still paints its title bar.
  ;; Expand the retained shader view over the entire output, including
  ;; its two-pixel inset, for both the Full button and Super+F.
  (let* ((win (win:pane-ctx-window pane)) (full (visual-fullscreen-p win))
         (tools (widget (parent-deck window) :visual-tools))
         (trim (widget (parent-deck window) :trim-panel))
         (show (and (not full) (not (null (view-trims (visuals-view (rack (parent-deck window)))))))))
    (when (and trim (not (eq (ui-visible-p trim) show))) (setf (ui-visible-p trim) show))
    (unless (eq (ui-visible-p tools) (not full)) (setf (ui-visible-p tools) (not full)))
    (if (not full)
        (call-next-method)
        (let ((generix.ui::*render-engine* (win:pane-ctx-engine pane))
              (root (ui-app-root window)))
          (setf (generix.ui::root-window root) win
                (generix.ui::root-origin-x root) -2 (generix.ui::root-origin-y root) -2)
          (generix.ui::ensure-layout root (+ 4 (win:pane-ctx-width pane)) (+ 4 (win:pane-ctx-height pane)))
          (ui-render root (win:pane-ctx-canvas pane) (active-theme) root)
          (incf (ui-paint-count root))))))

(defmethod win:app-pointer-motion ((window visual-window) win engine sx sy)
  (unless (visual-fullscreen-p win) (call-next-method)))

(defmethod win:app-pointer-button ((window visual-window) win engine sx sy button state mods)
  (if (visual-fullscreen-p win)
      (when (and (= state 1) (= button 273)) (edit-visual (parent-deck window)) t)
      (call-next-method)))

(defun toggle-visual-fullscreen (app)
  (let ((win (visuals-window (rack app))))
    (when win
      (invoke-command 'toggle-fullscreen (win:window-entry win))
      (setf (ui-visible-p (widget app :visual-tools)) (not (visual-fullscreen-p win))))))

(defun suspend-inline (app)
  (release-view (visuals-view (rack app))))

(defun hide-inline (app)
  (suspend-inline app)
  (setf (ui-value (widget app :visual)) nil
        (ui-visible-p (visuals-panel (rack app))) nil
        (ui-weight (first (ui-children (widget app :main)))) 1)
  (resize-deck app nil)
  (sync-monitor app))

(defmethod win:app-window-closing :before ((window visual-window) win)
  (let* ((app (parent-deck window)) (state (rack app)))
    (when (eq win (visuals-window state))
      (release-view (visuals-view state))
      (ui-detach (visuals-panel state))
      (setf (ui-value (widget app :visual)) nil
            (visuals-window state) nil
            (ui-visible-p (visuals-panel state)) nil)
      (unless (closed-p app) (sync-monitor app)))))

(defun close-visuals (app)
  (let ((state (visuals-of app)))
    (when state
      (release-view (visuals-view state))
      (discard-patch (visuals-view state))
      (when (win:native-window-live-p (visuals-window state))
        (invoke-command 'close-window-without-parking (win:window-entry (visuals-window state))))
      (when (visuals-preview state)
        (release-view (visuals-preview state))
        (setf (visuals-preview state) nil)))))

(defun detach-visual (app)
  (let* ((state (rack app)) (s session:*active-session*) (engine (session:session-engine s))
         (window (make-instance 'visual-window :deck app))
         (win (win:make-native-lisp-window engine window :title "LispAmp | Visualizer"
                :app-id "lispamp-visualizer" :activity (wm:engine-active-activity engine))))
    (suspend-inline app)
    (setf (visuals-window state) win
          (ui-weight (first (ui-children (widget app :main)))) 1)
    (push win (session:session-native-windows s))
    (ui-attach (ui-app-root window) (visuals-panel state))
    (set-text app :pop-visual "Dock")
    (resize-deck app nil)
    (place-deck-window engine (win:window-entry win) 900 550)
    (session:reveal-window win)))

(defun next-patch (app)
  (handler-case
      (let* ((patches (patch-scenes)) (scene (visuals-scene (rack app)))
             (here (and (patch-scene-p scene) (member (patch-scene-key scene) patches
                         :key #'patch-scene-key :test #'equal)))
             (next (or (second here) (first patches))))
        (if next (choose-scene app next)
            (message-line app "Open Afterimage and save a patch first.")))
    (error (e) (message-line app (princ-to-string e)))))

(declaim (ftype function trim-panel))
(defclass scene-strip (ui-container) ())
(defmethod ui-measure ((n scene-strip) w h)
  (declare (ignore h))
  (values 256 (if (< w 550) 59 29)))

(defmethod ui-layout ((n scene-strip) x y w h)
  (declare (ignore h))
  (let* ((two (< w 550)) (left x) (top y)
         (tool-width (if two w (if (> w 715) 453 354)))
         (title-width (if two w (- w tool-width 5))))
    (loop for child in (ui-children n)
          for i from 0
          do (when (and two (= i 3)) (setf left x top (+ y 31)))
             (let ((width
                     (case i
                       ((0 2) 28)
                       (1 (- title-width 62))
                       (t (let* ((unit (- tool-width 15))
                                 (start (nth (- i 3) '(0 19 40 55 75 90)))
                                 (end (nth (- i 3) '(19 40 55 75 90 100))))
                            (- (floor (* unit end) 100) (floor (* unit start) 100)))))))
               (ui-layout child left top width 28)
               (incf left (+ width (if (and (not two) (= i 2)) 5 3)))))))

(defun visual-tools (app state)
  (flet ((key (id glyph caption fn hint)
           (cap app id glyph caption fn :hint hint :style :caption)))
    (register-widget app :visual-tools
      (make-instance 'scene-strip :id :visual-tools
        :children
        (list (cap app :back-scene :prev "Previous visual" (lambda () (step-scene app t)))
              (lcd app :scene-name (scene-title (visuals-scene state)) :role nil :font :mono-bold)
              (cap app :next-scene :next "Next visual (V)" (lambda () (step-scene app)))
              (key :corona :sleeve "Corona"
                   (lambda ()
                     (choose-scene app (make-patch-scene :key "@Corona" :title "Preset / Corona")))
                   "Play the Corona preset from Afterimage")
              (key :patch :tracks "Patches" (lambda () (next-patch app)) "Cycle Afterimage patches")
              (key :edit-visual :paint "Edit" (lambda () (edit-visual app)) "Edit in Remix or Afterimage")
              (key :pop-visual :float "Detach"
                   (lambda ()
                     (if (visuals-window state)
                         (progn
                           (invoke-command 'close-window-without-parking (win:window-entry (visuals-window state)))
                           (show-inline app))
                         (detach-visual app)))
                   "Detach or return the visualizer")
              (key :full-visual :expand "Full"
                   (lambda ()
                     (unless (visuals-window state) (detach-visual app))
                     (toggle-visual-fullscreen app)) "Fullscreen (F), Escape to leave")
              (cap app :hide-visual :close "Close visualizer"
                   (lambda ()
                     (if (visuals-window state)
                         (invoke-command 'close-window-without-parking (win:window-entry (visuals-window state)))
                         (hide-inline app)))))))))

(defun upgrade-visual-tools (app)
  ;; Reuse an open view, including its GL textures and any live patch.
  (let* ((state (visuals-of app)) (panel (and state (visuals-panel state))))
    (when (and panel (not (widget app :trim-panel)))
      (let ((view (visuals-view state)))
        (setf (ui-min-h view) 52)
        (ui-rebuild-children panel (list (visual-tools app state) view (trim-panel app view)))
        (when (visuals-window state) (set-text app :pop-visual "Dock"))
        (when (shader-view-shader view) (prepare-trims view (visuals-scene state)))))))

(defun visual-panel (app)
  (let* ((state (rack app))
         (view (make-instance 'visual-view :id :visual-view :app app :min-h 52
                                           :tooltip "Right-click to edit in Remix or Afterimage")))
    (setf (visuals-view state) view
          (visuals-panel state) (make-instance 'ui-vstack :weight 1 :padding 0 :gap 3
                                  :visible-p nil :children
                                  (list (visual-tools app state) view (trim-panel app view))))))

(defun show-inline (app)
  (let* ((state (rack app)) (panel (or (visuals-panel state) (visual-panel app))))
    (when (shaded-p app) (toggle-shade app))
    (when (drawer-p app) (toggle-drawer app))
    (when (prefs-open-p app) (toggle-prefs app))
    (when (or (shader-view-shader (visuals-view state)) (choose-scene app (visuals-scene state)))
      (ui-attach (widget app :main) panel)
      (setf (ui-value (widget app :visual)) t
            (ui-visible-p panel) t
            (ui-visible-p (widget app :visual-tools)) t
            (ui-weight (first (ui-children (widget app :main)))) 0)
      (set-text app :pop-visual "Detach")
      (setf (ui-visible-p (widget app :trim-panel)) (not (null (selected-trim (visuals-view state)))))
      (resize-deck app nil)
      (sync-monitor app))))

(defun toggle-visual (app)
  (let ((win (visuals-window (rack app))))
    (cond (win (session:reveal-window win))
          ((inline-visual-p app) (hide-inline app))
          (t (show-inline app)))))

(defmethod ui-pointer-action ((n visual-view) (button (eql 273)))
  (values :edit "Edit in Remix or Afterimage"))

(defmethod ui-handle-pointer ((n visual-view) phase x y button mods)
  (cond ((and (eq phase :press) (= button 273))
         (when (and (view-deck n) (not (eq n (visuals-preview (rack (view-deck n))))))
           (edit-visual (view-deck n)))
         t)
        (t (call-next-method))))

(defmethod win:app-handle-key ((window visual-window) win engine kc ks mods state)
  (let ((app (parent-deck window)))
    (cond ((or (/= state 1) (logtest mods #x4c)) (call-next-method))
          ((= ks #x76) (step-scene app) t)
          ((= ks #x20) (request-deck app :play-pause) t)
          ((= ks #x65) (edit-visual app) t)
          ((or (= ks #x66) (and (= ks #xff1b) (visual-fullscreen-p win)))
           (toggle-visual-fullscreen app) t)
          (t (call-next-method)))))

;;; Temporary trims sit after the real audio mappings. The same adjustment
;;; reaches the CPU and GPU. Nothing is written to a patch or Remix draft.
(defstruct trim spec label lo hi (amount 0f0 :type single-float))

(defun module-uniform-p (spec)
  ;; Afterimage's V<length>-<module>-<port> aliases can include deliberately
  ;; private controls. Never treat these aliases as public slider names.
  (let* ((name (symbol-name (gx.shader:shader-uniform-name spec)))
         (dash (position #\- name)))
    (and dash (> dash 1) (char= #\V (char name 0))
         (loop for i from 1 below dash always (digit-char-p (char name i))))))

(defun instrument-ports (scene)
  ;; Older installations support the five-value playback bridge without
  ;; the instrument API. In that case only standalone uniforms are public.
  (let* ((pkg (find-package :generix.afterimage))
         (fn (and pkg (find-symbol "INSTRUMENT-SNAPSHOT" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (getf (funcall fn (patch-scene-key scene)) :ports)))))

(defun scene-trims (scene program)
  (let* ((specs (gx.shader:shader-uniform-specs program))
         (composite (and (patch-scene-p scene) (some #'module-uniform-p specs)))
         (ports (and composite (instrument-ports scene))))
    (loop for spec in specs
          for name = (gx.shader:shader-uniform-name spec)
          for port = (find name ports :key (lambda (p) (getf p :id)))
          when (and (eq :float (gx.shader:shader-uniform-type spec)) (or (not composite) port))
          collect (multiple-value-bind (lo hi) (bounds spec)
                    (make-trim :spec spec :lo lo :hi hi
                               :label (or (getf port :label) (string-capitalize name)))))))

(defun trimmed-uniforms (view program theme)
  (multiple-value-bind (cpu gpu) (funcall (untrimmed-uniforms view) view program theme)
    ;; Both generators build fresh per-frame values. Keep the samplers and
    ;; other uniforms intact, including the original CPU and EGL ordering.
    (dolist (trim (view-trims view))
      (unless (zerop (trim-amount trim))
        (let* ((spec (trim-spec trim))
               (cv (assoc (gx.shader:shader-uniform-name spec) cpu))
               (gv (assoc (gx.shader:shader-uniform-glsl-name spec) gpu :test #'equal)))
          (when (and cv gv)
            (let ((v (min (trim-hi trim) (max (trim-lo trim) (+ (cdr cv) (trim-amount trim))))))
              (setf (cdr cv) v (third gv) v))))))
    (values cpu gpu)))

(defun show-trim (view)
  (let* ((app (view-deck view)) (trim (selected-trim view)) (panel (widget app :trim-panel)))
    (setf (ui-visible-p panel) (not (null trim)))
    (when trim
      (set-text app :trim-name (trim-label trim))
      (setf (ui-node-tooltip (widget app :trim-name))
            (format nil "~A. Click to choose the next control." (trim-label trim)))
      (set-text app :trim-value (format nil "~,3@F" (trim-amount trim)))
      (setf (ui-value (widget app :trim-value-slider))
            (+ 500 (round (* 500 (trim-amount trim)) (- (trim-hi trim) (trim-lo trim))))
            (ui-enabled-p (widget app :trim-reset))
            (some (lambda (tr) (not (zerop (trim-amount tr)))) (view-trims view))))))

(defun prepare-trims (view scene)
  (let ((trims (scene-trims scene (shader-view-shader view))))
    (setf (ui-value (widget (view-deck view) :corona))
          (and (patch-scene-p scene) (equal "@Corona" (patch-scene-key scene)))
          (view-trims view) trims (selected-trim view) (first trims)
          (untrimmed-uniforms view) (shader-view-uniform-fn view))
    (when trims (setf (shader-view-uniform-fn view) #'trimmed-uniforms))
    (show-trim view)))

(defun trim-panel (app view)
  (register-widget app :trim-panel
    (make-instance 'ui-hstack :id :trim-panel :gap 4 :padding 2 :visible-p nil
      :children
      (list
       (cap app :trim-name :down "Control" (lambda ()
             (setf (selected-trim view)
                   (or (second (member (selected-trim view) (view-trims view))) (first (view-trims view))))
             (show-trim view))
            :style :caption :width 76 :weight 1 :hint "Select the next live control")
       (register-widget app :trim-value-slider
         (make-instance 'player-fader :app app :id :trim-value-slider :max 1000 :min-w 58
           :weight 4 :value 500 :tooltip "Add to the live value. Center restores the original mapping."
           :action (lambda (n)
                     (let ((tr (selected-trim view)))
                       (when tr
                         (setf (trim-amount tr)
                               (* (/ (- (ui-value n) 500) 500f0) (- (trim-hi tr) (trim-lo tr))))
                         (show-trim view)
                         (shader-view-mark-dirty view))))))
       (lcd app :trim-value "" :role nil :font :mono-bold :weight 0 :width 68)
       (cap app :trim-reset :repeat "Reset"
            (lambda ()
              (dolist (tr (view-trims view)) (setf (trim-amount tr) 0f0))
              (show-trim view)
              (shader-view-mark-dirty view))
            :width 50 :style :caption :hint "Reset all live adjustments")))))
