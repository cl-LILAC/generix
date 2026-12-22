;;;; A Shader Playground workspace for audio. Use the Workbench's actual
;;;; shader editor (including Ctrl+Enter) with a separate buffer and preview,
;;;; so opening LispAmp never replaces an unsaved desktop shader.
(in-package #:generix.lispamp)

(defstruct remix preview editor glsl tabs name status parameters mapping original)
(defvar *remixes* (make-hash-table :test #'eq :weakness :key))

(defun remix-message (r text)
  (setf (ui-label-text (remix-status r)) text))

(defun remix-source (r)
  (generix.editor:buffer-text (generix.workbench:code-buffer (remix-editor r))))

(defclass parameter-slider (ui-slider)
  ((show :initarg :show :reader show-mapping)))

(defmethod ui-pointer-action ((n parameter-slider) (button (eql 273)))
  (values :edit "Drive with audio or album color"))

(defmethod ui-handle-pointer ((n parameter-slider) phase x y button mods)
  (if (and (eq phase :press) (= button 273))
      (progn (funcall (show-mapping n)) t)
      (call-next-method)))

(defun drive-button-label (drive)
  (second (assoc (drive-source drive) *sources*)))

(defun percent-slider (title initial maximum setter)
  (let ((value (ui-lbl (format nil "~D%" initial) :font :mono-small :min-w 34)))
    (row (ui-lbl title :font :ui-small)
         (make-instance 'ui-slider :max maximum :weight 1 :value initial
           :action (lambda (node)
                     (funcall setter (ui-value node))
                     (setf (ui-label-text value) (format nil "~D%" (ui-value node)))))
         value)))

(defun show-drive (r drive button)
  (let ((box (remix-mapping r)) (view (remix-preview r)))
    (flet ((refresh () (shader-view-mark-dirty view)))
      (ui-rebuild-children box
        (list
          (row (ui-lbl (format nil "Drive ~A with" (string-downcase (drive-name drive)))
                       :weight 1 :font :ui-bold)
               (ui-btn "Done" (lambda () (setf (ui-visible-p box) nil))))
          (apply #'row
                 (loop for pair in *sources* collect
                   (let ((key (car pair)))
                     (ui-btn (second pair)
                             (lambda ()
                               (setf (drive-source drive) key
                                     (ui-label-text button) (drive-button-label drive))
                               (ui-invalidate box)
                               (refresh))
                             :weight 1 :font :ui-small
                             :active-fn (lambda () (eq key (drive-source drive)))))))
          (let ((gain (percent-slider "Gain" (drive-gain drive) 200
                        (lambda (v) (setf (drive-gain drive) v) (refresh))))
                (smooth (percent-slider "Smooth" (drive-smooth drive) 99
                          (lambda (v) (setf (drive-smooth drive) v) (refresh)))))
            (setf (ui-weight gain) 1 (ui-weight smooth) 1)
            (row gain smooth))))
      (setf (ui-visible-p box) t))))

(defun parameter-row (r drive spec)
  (let* ((base (drive-base drive)) (button nil)
         (show (lambda () (show-drive r drive button)))
         (integer-p (member (gx.shader:shader-uniform-type spec) '(:int :bool))))
    (setf button (ui-btn (drive-button-label drive) show :min-w 68
                         :hint "Drive with audio or album color"))
    (multiple-value-bind (lo hi) (bounds spec)
      (labels ((caption (v) (if integer-p (format nil "~D" (round v)) (format nil "~,2F" v)))
               (slider (index)
                 (let* ((v (if index (aref base index) base))
                        (steps (if integer-p (max 1 (round (- hi lo))) 200))
                        (value (ui-lbl (caption v) :min-w 40 :font :mono-small)))
                   (row (ui-lbl (if index (aref (if (= (length base) 2) #("X" "Y") #("R" "G" "B" "A")) index) "") :font :mono-small)
                        (make-instance 'parameter-slider :show show :weight 1 :max steps
                          :value (round (* steps (- v lo)) (- hi lo))
                          :action (lambda (node)
                                    (let ((new (+ lo (/ (* (ui-value node) (- hi lo)) steps))))
                                      (if index (setf (aref base index) new) (setf (drive-base drive) new))
                                      (setf (ui-label-text value) (caption new))
                                      (shader-view-mark-dirty (remix-preview r)))))
                        value))))
        (let ((sliders (make-instance 'ui-vstack :weight 1 :padding 0 :gap 1
                         :children (if (vectorp base)
                                       (loop for i below (length base) collect (slider i))
                                       (list (slider nil))))))
          (row (ui-lbl (string-downcase (drive-name drive)) :font :mono-small :min-w 80)
               sliders button))))))

(defun compile-remix (r &optional scene)
  (let ((view (remix-preview r)))
    (unless (view-deck view)
      (remix-message r "Open a visualizer in LispAmp and choose Edit")
      (return-from compile-remix nil))
    (handler-case
        (let* ((draft (or scene (make-scene :source (remix-source r)
                                              :settings (settings-for (view-controls view)))))
               (program (set-view-scene view draft))
               (specs (gx.shader:shader-uniform-specs program)))
          (generix.editor:buffer-replace-text
           (generix.workbench:code-buffer (remix-glsl r)) (gx.shader:shader-glsl program))
          (setf (ui-visible-p (remix-mapping r)) nil)
          (ui-rebuild-children (remix-parameters r)
            (loop for d in (view-controls view)
                  collect (parameter-row r d (find (drive-name d) specs :key #'gx.shader:shader-uniform-name))))
          (remix-message r "Compiled  |  Right-click a slider to map it")
          t)
      (error (e)
        (remix-message r (format nil "Edit failed  |  ~A" e))
        nil))))

(defun save-remix (r)
  (let* ((preview (remix-preview r)) (deck (view-deck preview))
         (name (string-trim " " (ui-value (remix-name r)))))
    (handler-case
        (progn
          (unless (and (<= 1 (length name) 32)
                       (every (lambda (c) (<= 32 (char-code c) 126)) name))
            (error "Choose a name of 1 to 32 printable ASCII characters"))
          (when (find name *factory-scenes* :test #'string-equal :key #'scene-title)
            (error "Give your remix a new name"))
          (when (and (find name (read-scenes) :test #'string-equal :key #'scene-title)
                     (not (and (remix-original r)
                               (string-equal name (scene-title (remix-original r))))))
            (error "Preset already exists. Choose another name or edit that preset."))
          (when (compile-remix r)
            (let* ((scene (make-scene :title name :source (remix-source r)
                                      :settings (settings-for (view-controls preview))))
                   (saved (write-scene scene)))
              (setf (remix-original r) scene)
              (unless (closed-p deck)
                (setf (visuals-saved (rack deck)) saved)
                (choose-scene deck scene)
                (unless (screen-active-p deck) (show-inline deck)))
              (remix-message r (format nil "Saved ~A  |  V cycles GLisp scenes" name))
              scene)))
      (error (e) (remix-message r (princ-to-string e)) nil))))

(defun leave-remix (workbench)
  (let* ((r (gethash workbench *remixes*)) (view (and r (remix-preview r)))
         (app (and view (view-deck view))))
    (when app
      (when (eq (visuals-preview (rack app)) view)
        (setf (visuals-preview (rack app)) nil)
        (unless (closed-p app) (sync-monitor app)))
      (release-view view))))

(defun enter-remix (workbench)
  (let* ((r (gethash workbench *remixes*)) (view (and r (remix-preview r)))
         (app (and view (view-deck view))))
    (when (and app (not (closed-p app)))
      (setf (visuals-preview (rack app)) view)
      (sync-monitor app)
      (shader-view-mark-dirty view)
      (ui-focus (ui-app-root workbench) (remix-editor r)))))

(defmethod win:app-window-closing :before ((app generix.workbench:workbench-app) win)
  (declare (ignore win))
  (when (gethash app *remixes*) (leave-remix app)))

(defun load-remix (workbench deck)
  (let* ((r (gethash workbench *remixes*))
         (scene (visuals-scene (rack deck))) (title (scene-title scene)))
    (leave-remix workbench)
    (setf (view-deck (remix-preview r)) deck
          (remix-original r) scene
          (ui-selected-index (remix-tabs r)) 0
          (ui-value (remix-name r)) (if (member scene *factory-scenes*)
                                        (concatenate 'string title " remix") title))
    (ui-text-set-caret (remix-name r) (length (ui-value (remix-name r))))
    (generix.editor:buffer-replace-text
     (generix.workbench:code-buffer (remix-editor r)) (scene-source scene))
    (compile-remix r scene)
    (enter-remix workbench)))

(defun build-remix (workbench)
  (let* ((r (make-remix))
         (editor (make-instance 'generix.workbench::shader-code-view :id :amp-editor :app workbench
                   :buffer (generix.editor:make-editor-buffer :name "visualizer.lisp" :syntax :lisp)
                   :on-compile (lambda () (compile-remix r))))
         (glsl (make-instance 'generix.workbench::shader-code-view :app workbench :read-only-p t
                 :buffer (generix.editor:make-editor-buffer :name "visualizer.frag" :syntax :c)))
         (tabs (make-instance 'ui-deck :weight 1 :min-w 260 :children (list editor glsl)))
         (view (make-instance 'visual-view :id :amp-preview :app nil :weight 3))
         (parameters (make-instance 'ui-vstack :padding 2 :gap 4))
         (mapping (make-instance 'ui-vstack :visible-p nil :padding 4 :gap 3 :raised-p t))
         (name (make-instance 'ui-text-input :id :remix-name :weight 1))
         (status (make-instance 'ui-wrapped-label :font :mono-small :text "Edit a scene from LispAmp"))
         (side (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1 :min-w 330
                 :children
                 (list view
                       (row (ui-lbl "Parameters" :font :ui-bold :weight 1)
                            (ui-btn "Reset" (lambda () (when (remix-original r)
                                                        (compile-remix r (make-scene :source (remix-source r)
                                                          :settings (scene-settings (remix-original r))))))))
                       mapping
                       (make-instance 'ui-scroll-view :weight 2 :min-h 60 :children (list parameters))
                       (row (ui-lbl "Preset") name
                            (ui-btn "Save" (lambda () (save-remix r)) :id :save-remix :primary t))
                       status))))
    (setf (remix-preview r) view (remix-editor r) editor (remix-glsl r) glsl (remix-tabs r) tabs
          (remix-parameters r) parameters (remix-mapping r) mapping (remix-name r) name
          (remix-status r) status (gethash workbench *remixes*) r)
    (make-instance 'ui-split-pane :orientation :horizontal :ratio 0.51 :preserve-ratio-p t
                   :weight 1 :children (list tabs side))))

(defun remix-header (workbench)
  (let ((r (gethash workbench *remixes*)))
    (row (ui-lbl "Shader Playground" :font :ui-bold)
         (ui-btn "Compile" (lambda () (compile-remix r)) :id :compile-remix
                 :hint "Ctrl+Enter | Keep last good preview on error")
         (ui-btn "GLSL" (lambda () (let ((tabs (remix-tabs r)))
                                     (setf (ui-selected-index tabs) (- 1 (ui-selected-index tabs)))))
                 :active-fn (lambda () (= 1 (ui-selected-index (remix-tabs r)))))
         (ui-btn "Load deck" (lambda ()
                               (let ((app (active-deck))) (when app (load-remix workbench app))))
                 :hint "Replace this draft with the deck's selected visualizer"))))

(defun resume-remix (workbench)
  ;; Stowing the Workbench destroys its native surface but retains the
  ;; active mode. It can come back without a mode transition.
  (let* ((r (gethash workbench *remixes*)) (view (and r (remix-preview r)))
         (app (and view (view-deck view))))
    (when (and app (not (closed-p app)) (not (visuals-preview (rack app))))
      (enter-remix workbench)))
  nil)

(defun edit-visual (app)
  (let* ((state (rack app)) (win (visuals-window state)))
    (when (and win (visual-fullscreen-p win)) (toggle-visual-fullscreen app))
    (unless (generix.workbench:find-workbench-mode :amp-shaders)
      (generix.workbench:define-workbench-mode :amp-shaders :label "LispAmp" :order 56 :icon :shaders
        :description "LispAmp | Shader Playground with live audio"
        :body-builder #'build-remix :header-builder #'remix-header
        :on-enter #'enter-remix :on-leave #'leave-remix :poll-fn #'resume-remix))
    (let* ((window (invoke-command 'generix.workbench:pop-out-super-workbench nil))
           (workbench (and window (win:native-window-app window)))
           (r (gethash workbench *remixes*)))
      (when r
        (generix.workbench:select-mode workbench :amp-shaders)
        (if (and (remix-original r)
                 (or (not (equal (remix-source r) (scene-source (remix-original r))))
                     (not (equalp (settings-for (view-controls (remix-preview r)))
                                  (scene-settings (remix-original r))))))
            (remix-message r "Draft preserved  |  Load deck to replace it")
            (load-remix workbench app))
        r))))
