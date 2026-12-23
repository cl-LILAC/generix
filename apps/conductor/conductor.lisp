;;;; Native Conductor workspace and cross-studio navigation.
(in-package #:generix.conductor)

(defun picker-row (app label badge detail action)
  (make-instance 'generix.palette:palette-item :kind :cmd :label label :badge badge :detail detail
    :action-fn (lambda ()
                 (when (and (not (closed-p app)) (sh:available-p session:*active-session*))
                   (with-feedback (app)
                     (require-stopped app)
                     (unless (eq (funcall action) :next-picker)
                       (reveal-board app)))))))

(defun signature-text (spec)
  (format nil "~A -> ~A" (or (spec-input spec) "EVENT") (or (spec-output spec) "ACTION")))

(defun choose-instrument (app spec source x y)
  (let ((parts (parts app)))
    (multiple-value-bind (keys reason) (studio-call "INSTRUMENT-LIBRARY")
      (unless keys (error "~A" (or reason "Save a patch in Afterimage first.")))
      (generix.palette:open-meta-run-picker
       "Conductor / Insert an independent instrument"
       (loop for key in keys
             collect (let* ((choice key) (preset (char= #\@ (char key 0))))
                       (picker-row app (if preset (subseq key 1) key) (if preset "[FACTORY]" "[SAVED]")
                                   "Copy this Afterimage patch into your board. The original stays unchanged."
                         (lambda ()
                           (unless (eq parts (parts app)) (error "Board changed. Choose a patch again."))
                           (add-node app spec source x y (library-instrument choice))
                           (message-line app "Instrument added. Edit inside or drag a level to a named input.")))))
       "No matching instrument."))
    :next-picker))

(defun choose-inlet (app node)
  (with-feedback (app)
    (require-stopped app)
    (let* ((b (board app)) (parts (parts app)) (source (pending b)))
      (clear-gesture b)
      (generix.palette:open-meta-run-picker
       (format nil "Conductor / ~A / Select input" (title node))
       (loop for k in (node-knobs node) when (knob-shown k)
             collect (let ((port (cons (part-id node) (knob-key k))))
                       (picker-row app (knob-label k) "[LEVEL]"
                                   (if (knob-from k) "Connected. Choose twice to unplug." "Unwired.")
                         (lambda ()
                           (unless (eq parts (parts app)) (error "Board changed. Choose an input again."))
                           (if source (connect app source port)
                               (progn
                                 (setf (mx b) (socket-x b node nil) (my b) (socket-y b node (cdr port)))
                                 (use-port b port (mx b) (my b))
                                 (setf (grip b) nil)))))))))))

(defun toggle-input (app node key)
  (let* ((copy (copy-graph (parts app))) (id (part-id node)) (next (by-id copy id))
         (k (knob-by-key next key)) (n (visible-knobs next)))
    (when (knob-from k) (error "Unplug ~A before hiding it." (knob-label k)))
    (if (knob-shown k)
        (when (= 1 n) (error "Leave at least one input visible."))
        (when (>= n +max-inputs+) (error "Hide an input first. At most ~D can be visible." +max-inputs+)))
    (setf (knob-shown k) (not (knob-shown k)))
    (change-graph app copy id :fit t)))

(defun choose-inputs (app node)
  (with-feedback (app)
    (require-stopped app)
    (let ((parts (parts app)))
      (generix.palette:open-meta-run-picker
       (format nil "Conductor / ~A / Show or hide an input" (title node))
       (loop for k in (node-knobs node)
             collect (let ((key (knob-key k)))
                       (picker-row app (knob-label k)
                                   (cond ((knob-from k) "[WIRED]") ((knob-shown k) "[HIDE]") (t "[SHOW]"))
                                   (if (knob-from k) "Unplug before hiding." "Other knobs keep playing their own patch.")
                         (lambda ()
                           (unless (eq parts (parts app)) (error "Board changed. Choose an input again."))
                           (toggle-input app node key)))))))))

(defun choose-module (app &optional source x y)
  (with-feedback (app)
    (require-stopped app)
    (let* ((parts (parts app)) (node (by-id parts source))
           (kind (when node (outlet node))))
      (clear-gesture (board app))
      (generix.palette:open-meta-run-picker
       (if kind (format nil "Conductor / Connect ~A to..." kind) "Conductor / Add module")
       (loop for spec in *operators*
             when (and (or (null kind) (eq kind (spec-input spec)))
                       (or (spec-input spec) (not (or (by-op parts :pin) (by-op parts :build))))
                       (if (eq :instrument (spec-op spec))
                           (< (count-if #'instrument-node-p parts) +max-instruments+)
                           (or (and (spec-input spec) (spec-output spec))
                               (not (by-op parts (spec-op spec))))))
               collect (let ((choice spec))
                         (picker-row app (spec-name choice) (signature-text choice) (spec-help choice)
                           (lambda ()
                             (unless (eq parts (parts app)) (error "Board changed. Select a module again."))
                             (if (eq (spec-op choice) :instrument)
                                 (choose-instrument app choice source x y)
                                 (add-node app choice source x y))))))
       "No more matching modules. Try a different output."))))

(defun choose-target (app)
  (with-feedback (app)
    (require-stopped app)
    (multiple-value-bind (targets unavailable) (studio-call "LIVE-TARGETS")
      (when unavailable (error "~A" unavailable))
      (unless targets
        (let ((open (find-symbol "OPEN-AFTERIMAGE" :generix.afterimage)))
          (when open (invoke-command open nil)))
        (setf targets (studio-call "LIVE-TARGETS")))
      (unless targets (error "Open an Afterimage patch with a control first."))
      (generix.palette:open-meta-run-picker
       "Conductor / Choose a live control"
       (loop for descriptor in targets
             collect (let ((d descriptor))
                       (picker-row app (target-text d) "[LIVE]"
                         (format nil "Map 0..1 into ~A .. ~A" (getf d :min) (getf d :max))
                         (lambda () (bind-target app d)))))
       "No matching control."))))

(defun save-document (app)
  (with-feedback (app)
    (let* ((name (ui-value (widget app :name))) (path (document-path name))
           (request (list name (patch-text (parts app)))))
      (cond ((and (probe-file path) (not (equal request (confirm app))))
             (setf (confirm app) request)
             (message-line app "Name in use. Click Save again to replace it, or edit the name."))
            (t
             (write-patch name (parts app))
             (setf (confirm app) nil)
             (message-line app "Saved the patch. Live controls, pins and traces stay out of the file."))))))

(defun open-document (app name parts)
  (require-stopped app)
  (graph-order parts)
  ;; An open or reset is itself undoable. Live bindings never enter history.
  (stop-patch app :forget t)
  (change-graph app parts (when parts (part-id (or (by-op parts :instrument) (first parts)))) :fit t :name name)
  (message-line app (cond ((null parts) "Choose + Module and start with Shelf pin or Build finished.")
                          ((by-op parts :build) "Test a Success or Failure sample. Arm to listen for builds in MicroBench.")
                          ((by-op parts :afterimage) "Stopped. Choose a live target or test a sample.")
                          ((by-op parts :instrument) "Test without opening a window. Arm opens your instrument copies in Afterimage.")
                          (t "Stopped. Step through a sample or arm the patch."))))

(defun choose-document (app)
  (with-feedback (app)
    (require-stopped app)
    (generix.palette:open-meta-run-picker
     "Conductor / Open a patch"
     (list* (picker-row app "Play a Color" "[EXAMPLE]" "Start from the original five modules."
              (lambda () (open-document app "Play a Color" (play-a-color))))
            (picker-row app "Color Duet" "[EXAMPLE]" "Play Hue and Glow on a copy of Corona."
              (lambda () (open-document app "Color Duet" (color-duet))))
            (picker-row app "Build Bell" "[EXAMPLE]" "Watch MicroBench builds. Click a failure notification to open its log."
              (lambda ()
                (multiple-value-bind (parts reason) (build-bell)
                  (open-document app "Build Bell" parts)
                  (when reason
                    (message-line app "Beacon unavailable. Loaded notifications and logs only. Check Afterimage.")))))
            (loop for name in (document-names)
                  collect (let ((saved name))
                            (picker-row app name "[SAVED]" "Open stopped, with no target attached."
                              (lambda () (open-document app saved (read-patch saved))))))))))

(defparameter *pin-options* '((#x25cabaff "Turquoise") (#xfa4d72ff "Rose") (#xe1ad32ff "Gold")
                              (#x828282ff "Gray") (:other "File")))
(defparameter *build-options* '((:build-ok "Success") (:build-failed "Failure")))

(defun test-sample (app single)
  (let ((sample (ui-value (widget app :sample))))
    (with-feedback (app)
      (preview-patch app (case sample (:build-ok *sample-success*) (:build-failed *sample-failure*)
                               (t sample))
                     :single single))))

(defun toggle-live (app)
  (with-feedback (app)
    (if (armed app)
        (progn (stop-patch app) (message-line app "Stopped. Live controls released."))
        (arm-patch app))))

(defun idle-caption (node app)
  (or (param-label node)
      (case (part-op node)
        ((:pin :build) (if (armed app) "Listening" "Event"))
        ((:swatch :succeeded :failed) "Filter")
        (:instrument (format nil "~A  /  ~D" (title node) (part-id node)))
        (:afterimage (or (getf (target app) :label) "No target"))
        ((:notify :announce :offer-log) "Action")
        (t "Level"))))

(defun open-node-lisp (app)
  ;; Follow the live source mapping (including a matching World fork) and
  ;; locate the definition in the actual Workbench buffer, unsaved edits too.
  (with-feedback (app)
    (let* ((node (by-id (parts app) (selected app)))
           (symbol (case (part-op node)
                     (:pin 'dispatch-pin) (:hue 'swatch-hue)
                     (:build 'snapshot-build) ((:announce :offer-log) 'notify-build)
                     (:pulse 'drive-level)
                     ((:lightness :saturation) 'hsl)
                     (:instrument 'drive-instrument)
                     ((:afterimage :notify) 'act)
                     (t 'evaluate-part))))
      (multiple-value-bind (path name) (generix.editor:buffer-source-location nil symbol)
        (unless path (error "No source for ~A on this desktop." symbol))
        (let* ((win (invoke-command 'session:open-workbench nil))
               (wb (and win (win:native-window-app win))))
          (unless wb (error "Open Workbench in a desktop session first."))
          (let* ((buffer (nth-value 1 (generix.workbench:open-file-at-line wb path)))
                 (line (generix.editor:buffer-definition-line buffer name)))
            (when line (generix.workbench:open-file-at-line wb path line))))))))

(defun inspect-reading (record)
  (let ((value (and record (reading-value record))))
    (cond ((null record) "No value yet")
          ((reading-inputs record) (reading-label record))
          ((null value) (reading-label record))
          ((build-result-p value) (format nil "~A / ~A" (build-result-project value) (result-label value)))
          ((reading-hold-ms record) (format nil "~A / Hold ~D ms" (level-text value) (reading-hold-ms record)))
          ((eq value :other) "Other pin")
          ((integerp value) (format nil "RGBA  #x~8,'0X" value))
          ((zerop (reading-ms record)) (format nil "Level  ~,5F" value))
          (t (format nil "~,5F  /  ~D ms" value (reading-ms record))))))

(defun selected-instrument (app)
  (let* ((parts (parts app)) (node (by-id parts (selected app))))
    (cond ((and node (instrument-node-p node)) node)
          ((and (not (by-op parts :afterimage)) (= 1 (count-if #'instrument-node-p parts)))
           (by-op parts :instrument)))))

(defun instrument-tools (app)
  (flet ((action (fn)
           (lambda ()
             (let ((node (selected-instrument app)))
               (when node (funcall fn app node))))))
    (ui-toolbar :id :instrument-tools
      (ui-lbl "Instrument" :font :ui-bold)
      (ui-lbl "" :id :instrument-info :weight 1 :shrink-p t :font :mono)
      (ui-btn "Inputs" (action #'choose-inputs) :id :inputs
              :hint "Show or hide an exposed knob on this card")
      (ui-btn "Duplicate" (action #'duplicate-instrument) :id :duplicate
              :hint "Copy the instrument and its incoming cables")
      (ui-btn "Edit inside" (action #'edit-inside) :id :inside
              :hint "Open this copy in Afterimage. Apply changes back to the board."))))

(defun refresh (app)
  (let* ((b (board app)) (list (parts app)) (active (armed app)) (run (displayed-run app))
         (panel (showing-runs-p app)) (sample (widget app :sample))
         (choices (if (by-op list :build) *build-options* *pin-options*))
         (node (by-id list (selected app))) (record (record-for run (selected app)))
         (spec (when node (description node))) (param (and node (param-label node)))
         (studio (by-op list :afterimage)) (voice (selected-instrument app)))
    (unless (eq choices (cycle-options sample))
      (setf (cycle-options sample) choices (ui-value sample) (caar choices)))
    (setf (captions b) (loop for n in list collect (cons n (idle-caption n app))))
    (flet ((label (id text) (setf (ui-label-text (widget app id)) text))
           (enable (id flag) (setf (ui-enabled-p (widget app id)) (and flag t)))
           (show (id flag) (setf (ui-visible-p (widget app id)) (and flag t))))
      (label :arm (if active "Stop" "Arm"))
      (setf (ui-button-latched-p (widget app :arm)) (and active t))
      (label :mode (cond ((reviewing app) "TRACE") (active "LIVE") (run "TEST") (t "STOPPED")))
      (label :runs (format nil "Runs ~D" (length (recent-runs app))))
      (enable :runs (recent-runs app))
      (show :runs (not panel))
      (show :latest (reviewing app))
      (label :event-info
             (cond ((and run (run-number run)) (run-label run))
                   ((and active (by-op list :build)) "Waiting for MicroBench")
                   (active "Waiting for a Shelf pin")
                   (t "")))
      (dolist (id '(:test :step :sample)) (show id (not (or active (reviewing app)))))
      (show :runs-pane panel)
      (show :editing (not panel))
      (show :board (not panel))
      (show :inspector (not panel))
      (when panel (refresh-runs app))
      (setf (led-state (widget app :light)) (cond (active :ok) (run :accent) (t :off)))
      (dolist (id '(:new :open :add :arrange :test :step :sample :target :param)) (enable id (not active)))
      (enable :undo (and (not active) (past app)))
      (enable :redo (and (not active) (future app)))
      (enable :remove (and node (not active)))
      (enable :lisp node)
      (show :param param)
      (when param (label :param param))
      (show :destination (and (not panel) studio (not voice)))
      (show :instrument-tools (and (not panel) (or voice (and (not studio) (by-op list :instrument)))))
      (enable :inputs (and voice (not active)))
      (enable :inside voice)
      (enable :duplicate (and voice (not active) (< (count-if #'instrument-node-p list) +max-instruments+)
                              (< (length list) +max-parts+)))
      (label :instrument-info (if voice
                                 (format nil "~A / ~D    ~D of ~D inputs" (title voice) (part-id voice)
                                         (visible-knobs voice) (length (node-knobs voice)))
                                 "Select an instrument to edit it."))
      (enable :reveal (target app))
      (label :target (target-text (target app)))
      (label :selection (if node (format nil "~A   /   ~A" (title node) (signature-text spec))
                            "Select a module to inspect it"))
      (label :help (if node (spec-help spec)
                       "Drag between sockets or click two. Drop a cable in empty space to add a module."))
      (label :reading (if node (inspect-reading record) "")))
    (ui-invalidate b)))

(defun title-row (app)
  (ui-toolbar
    (ui-lbl "Conductor" :font :ui-bold :color-role :accent)
    (make-instance 'ui-text-input :id :name :weight 1 :value "Play a Color" :min-w 110
                   :tooltip "Patch name, up to 40 characters")
    (ui-btn "New" (lambda () (with-feedback (app) (open-document app "Untitled" nil))) :id :new)
    (ui-btn "Open" (lambda () (choose-document app)) :id :open)
    (ui-btn "Save" (lambda () (save-document app)) :id :save :hint "Ctrl+S on the board")
    (ui-btn "Runs 0" (lambda () (review-run app (or (reviewing app) (first (recent-runs app))))) :id :runs
            :hint "Inspect the last 12 live events and their logs")
    (make-instance 'ui-status-led :id :light :state :off)
    (ui-lbl "STOPPED" :id :mode :font :mono-bold :min-w 70)
    (ui-btn "Arm" (lambda () (toggle-live app)) :id :arm :primary t :min-w 70 :align :center
            :hint "Listen for new events. Stop releases live controls.")))

(defun edit-row (app)
  (let ((b (board app)))
    (ui-toolbar :id :editing
     (ui-btn "+ Module" (lambda () (choose-module app)) :id :add :hint "A on the board")
     (ui-btn "Undo" (lambda () (history-step app nil)) :id :undo :hint "Ctrl+Z")
     (ui-btn "Redo" (lambda () (history-step app t)) :id :redo :hint "Ctrl+Y")
     (ui-btn "Arrange" (lambda () (arrange-board app)) :id :arrange :hint "Organize modules by cable order")
     (ui-btn "Fit" (lambda () (fit-board b)) :id :fit :hint "F on the board")
     (ui-btn "-" (lambda () (zoom-board b nil)) :hint "Zoom out")
     (ui-btn "+" (lambda () (zoom-board b t)) :hint "Zoom in")
     (ui-lbl "" :id :event-info :weight 1 :shrink-p t :align :right :font :mono-small :color-role :accent)
     (ui-btn "Latest" (lambda () (resume-latest app)) :id :latest :hint "Follow new events")
     (make-instance 'ui-cycle-button :id :sample :value #x25cabaff :prefix "Sample  "
                    :options *pin-options*
                    :on-change (lambda (widget value)
                                 (declare (ignore widget value))
                                 (unless (armed app)
                                   (setf (current-run app) nil (reviewing app) nil)
                                   (refresh app)
                                   (message-line app "Test plays the sample without sending actions.")))
                    :hint "Click to change the sample. Right-click for the previous one.")
     (ui-btn "Step" (lambda () (test-sample app t)) :id :step :hint "Follow one module at a time")
     (ui-btn "Test" (lambda () (test-sample app nil)) :id :test :primary t
             :hint "Preview every step without sending any actions"))))

(defun inspector (app)
  (ui-well :id :inspector :gap 4 :padding 6
    (ui-row :gap 8 :padding 0
      (ui-lbl "" :id :selection :font :mono-bold :color-role :accent :weight 1 :shrink-p t)
      (ui-lbl "" :id :reading :font :mono-small :color-role :ok)
      (ui-btn "" (lambda () (change-param app)) :id :param :hint "Cycle the parameter value")
      (ui-btn "Lisp" (lambda () (open-node-lisp app)) :id :lisp :hint "Show this module in Workbench")
      (ui-btn "Remove" (lambda () (remove-selected app)) :id :remove :hint "Delete selected module"))
    (ui-lbl "" :id :help :font :ui :shrink-p t)))

(defun workspace (app)
  (ui-col :gap 3 :padding 6 :weight 1 :raised-p t
    (title-row app) (edit-row app)
    (board app)
    (runs-pane app)
    (ui-toolbar :id :destination
     (ui-lbl "Afterimage" :font :ui-bold)
     (ui-btn "" (lambda () (choose-target app)) :id :target :weight 1
             :hint "Choose a live control. Opens Afterimage if needed.")
     (ui-btn "Edit in Afterimage" (lambda () (reveal-target app)) :id :reveal))
    (instrument-tools app)
    (inspector app)
    (ui-status-bar
      (ui-lbl "Step through a test, or choose Open > Color Duet to play an instrument." :id :message
              :font :mono-small :weight 1 :shrink-p t))))

(defmethod initialize-instance :after ((app conductor-app) &key)
  (setf (board app) (make-instance 'patch-board :app app))
  (ui-attach (ui-app-root app) (workspace app))
  (refresh app)
  (ui-focus (ui-app-root app) (board app)))

(define-application conductor (:title "Conductor")
  "Wire desktop events to live controls and step through sample events."
  (make-instance 'conductor-app))

(defun new-window ()
  (let* ((window (session:open-session-tool 'conductor))
         (engine (session:session-engine session:*active-session*)))
    (when window
      (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry window)) t
                              :width (max 320 (min 1080 (- (wm:engine-output-width engine) 32)))
                              :height (max 300 (min 628 (- (wm:engine-output-height engine) 112)))
                              :y 32))
    window))

(define-command open-conductor ((object presentation-object)) ()
  "Open Conductor with Play a Color stopped and ready for a test."
  (declare (ignore object))
  (when (sh:available-p session:*active-session*) (new-window)))

(defun open-for-target (descriptor)
  "Reveal a board for this live Afterimage control or prepare a stopped one.
Return its native window. Never replace another board's binding or arm it."
  (when (and (sh:available-p session:*active-session*) (valid-target-p descriptor))
    (let ((existing (bound-window descriptor)))
      (when existing (return-from open-for-target (session:reveal-window existing))))
    (let ((window (new-window)))
      (when window (bind-target (win:native-window-app window) descriptor))
      window)))

(when (generix.desktop-menu:find-desktop-menu-item :applications)
  (generix.desktop-menu:ensure-desktop-menu-item :conductor :parent :applications
    :label "Conductor" :command "OPEN-CONDUCTOR"))
