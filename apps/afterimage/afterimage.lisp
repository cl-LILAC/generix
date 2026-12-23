;;;; Afterimage: signal scopes and the two editors share one GLisp output.
(in-package #:generix.afterimage)

(defclass afterimage-app (ui-window-app)
  ((patch :accessor current-patch)
   (mix :accessor performance :initform (make-score))
   (players :accessor performers :initform nil)
   (performance-ui :accessor performance-ui :initform nil)
   (assignment :accessor selected-control :initform nil)
   (strip :accessor selected-strip :initform 1)
   (stage :accessor stage :initform nil)
   (writing :accessor recording :initform nil)
   (video :accessor video-reader :initform nil)
   (source-panel :accessor source-panel :initform nil)
   (live-ports :accessor live-ports :initform nil)
   (board-ticket :accessor board-ticket :initform nil)
   (board-callback :accessor board-callback :initform nil)
   (last-file :accessor last-file :initform nil)
   (port-choice :initform nil :accessor port-choice)
   (parents :initform nil :accessor parents)
   (path-line :initform (make-instance 'ui-hstack :gap 5 :padding 0) :reader path-line)
   (editing :initform nil :accessor editing-picture)
   (clock :accessor audio-clock)
   (reader :initform nil :accessor audio-reader)
   (source :initform :loop :accessor input-source)
   (paused :initform nil :accessor paused-p)
   (closed :initform nil :accessor closed-p)
   (last-tick :initform 0 :accessor last-tick)
   (view :initform (make-instance 'display-view :id :output :weight 5) :reader preview)
   (deck :initform nil :accessor deck)
   (board :initform nil :accessor board)
   (library :initform nil :accessor library-pane)
   (loaded :initform nil :accessor loaded-name)
   (clean :initform nil :accessor clean-state)
   (confirm :initform nil :accessor pending-confirmation)
   (scopes :accessor scopes)
   (glisp :accessor glisp-editor)
   (graph :accessor graph-editor)
   (controls :initform (make-instance 'ui-vstack :gap 5 :padding 2) :reader controls)
   (saved :accessor saved-names)
   (name :initform (make-instance 'ui-text-input :id :name :value "Corona" :min-w 110 :weight 1)
         :reader patch-name)
   (status :initform (make-instance 'ui-wrapped-label :font :mono-small :id :status)
           :reader notice)
   (monitor :initform (ui-lbl "Silent loop" :font :mono-small :weight 1 :min-w 50 :shrink-p t)
            :reader monitor))
  (:default-initargs :title "Afterimage")
  (:documentation "One native patch workspace with its own reader, signal graph and renderer."))

(declaim (ftype function refresh-live-targets advance-live-targets unlink-instrument-editor
                poll-video stop-video sync-event-panel build-source-panel refresh-inputs video-stop-button
                assignment-button build-performance-page rebuild-performance activate-score advance-performance
                resolve-score sync-stage close-stage finish-recording check-recording
                clear-history-frames switch-tab make-library-pane browse-library close-library update-library
                mark-clean save-thumbnail restore-factory confirm-switch request-save
                inlet-p instrument-bar enter-instrument leave-instrument insert-instrument collapse-selection
                board-scene remember-edit start-empty bins make-board-page board-layout reset-board clear-pending record-routing))

(defun running-graph (app)
  "Return the graph currently driving APP, including the state of its processors."
  (patch-graph (current-patch app)))

(defun row (&rest children)
  (make-instance 'ui-hstack :children children :padding 0 :gap 5))

(defun message-line (app text)
  (setf (ui-label-text (notice app))
        (if (> (length text) 260) (concatenate 'string (subseq text 0 257) "...") text)))

(defclass scope-bank (ui-node)
  ((lanes :initform nil :accessor lanes)
   (cursor :initform 0 :accessor cursor))
  (:default-initargs :weight 1 :min-w 224 :min-h 128))

(defparameter *levels*
  (coerce (loop for i from 0 to 100 collect (format nil "~,2F" (/ i 100f0))) 'vector))

(defstruct lane index name kind color (history (floats +trace-length+)))

(defun build-lanes (graph)
  (loop for u across (signal-nodes graph) for i from 0
        when (scalar-p u)
          collect (make-lane :index i :name (symbol-name (unit-id u))
                             :kind (string-downcase (symbol-name (unit-op u)))
                             :color (case (unit-op u)
                                      (:onset :warn) (:sine :kw) (:band (if (eq (unit-id u) :high) :str :ok))
                                      (:envelope :num) (otherwise :accent)))))

(defmethod ui-measure ((bank scope-bank) w h)
  (declare (ignore w h))
  (values 248 (* 64 (max 1 (length (lanes bank))))))

(defun draw-trace (c hist cursor x y w h ink)
  (declare (type samples hist) (type fixnum cursor x y w h) (optimize (speed 3)))
  (let ((px x) (py y))
    (dotimes (j +trace-length+)
      (let* ((sample (aref hist (mod (+ cursor j) +trace-length+)))
             (nx (+ x (floor (* j (1- w)) (1- +trace-length+))))
             (ny (+ y (round (* (1- h) (- 1f0 (min 1f0 (max 0f0 sample))))))))
        (unless (zerop j) (canvas-draw-line c px py nx ny ink :thickness 2))
        (setf px nx py ny)))))

(defmethod ui-render ((bank scope-bank) c theme root)
  (let* ((x (ui-draw-x bank root)) (y (ui-draw-y bank root)) (w (ui-w bank)) (h (ui-h bank))
         (base (theme-well-base theme)) (line (theme-hairline theme))
         (muted (theme-semantic-fg theme :muted)) (rows (max 1 (length (lanes bank))))
         (height (floor h rows)) (left (+ x 95)) (width (- w 104)))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h base)
      (loop for lane in (lanes bank) for top from y by (max 1 height)
            for ink = (theme-semantic-fg theme (lane-color lane))
            do (canvas-fill-rect c x top w 1 line)
               (canvas-fill-rect c (+ x 3) (+ top 7) 3 (max 1 (- height 14)) ink)
               (with-widget-clip (c (+ x 9) top 82 height)
                 (canvas-draw-text c (lane-name lane) (+ x 12) (+ top 7) ink :font :mono-bold)
                 (canvas-draw-text c (lane-kind lane) (+ x 12) (+ top 24) muted :font :mono-small)
                 (when (>= height 58)
                   (let ((v (aref (lane-history lane) (mod (1- (cursor bank)) +trace-length+))))
                     (canvas-draw-text c (svref *levels* (round (* 100 (clamp-to v 0f0 1f0))))
                                       (+ x 12) (+ top 41) ink :font :mono-small))))
               (when (and (> width 16) (> height 20))
                 (dotimes (j 9)
                   (canvas-fill-rect c (+ left (floor (* width j) 8)) (+ top 7) 1 (- height 14) line))
                 (canvas-fill-rect c left (+ top (floor height 2)) width 1 line)
                 (draw-trace c (lane-history lane) (cursor bank)
                             left (+ top 9) width (- height 18) ink))))))

(defun snapshot (app)
  ;; Copy, then release the mutex before calling any UI or GPU function.
  (let ((clock (audio-clock app)) (bank (and (deck app) (scopes app))) (view (preview app)))
    (sb-thread:with-mutex ((clock-lock clock))
      (loop for player in (performers app) for trigger = (conductor-trigger player)
            for counter = (conductor-counter player)
            do (cond (counter
                      (incf (score-beat (conductor-score player)) (pulse-counter-pulses counter))
                      (setf (pulse-counter-pulses counter) 0))
                     (trigger (setf (conductor-level player) (unit-value trigger)))))
      (sync-instruments (links view))
      (loop for u across (graph-nodes (clock-graph clock)) for pair in (signals view)
            do (setf (cdr pair) (unit-value u)))
      (when (and bank (member (ui-selected-index (deck app)) '(0 3)))
        (when (and (eql 3 (ui-selected-index (deck app))) (graph-fft (clock-graph clock)))
          (replace (bins (board app)) (spectrum-bins (graph-fft (clock-graph clock)))))
        (setf (cursor bank) (clock-cursor clock))
        (dolist (lane (lanes bank))
          (replace (lane-history lane) (svref (clock-traces clock) (lane-index lane))))))
    (advance-performance app (clock-blocks clock))
    (when bank
      (case (ui-selected-index (deck app))
        (0 (ui-invalidate bank))
        (3 (ui-invalidate (board app)))
        (5 (sync-event-panel app)))
      (when (library-pane app) (update-library app))
      (ui-invalidate (controls app)))))

(defun set-input (app source)
  (stop-reader (audio-reader app))
  (setf (input-source app) source
        (audio-reader app) (unless (paused-p app) (start-reader source (audio-clock app)))
        (ui-label-text (monitor app))
        (cond ((paused-p app) "Paused")
              ((eq source :loop) "Silent loop / 108 BPM")
              (t "Connecting to PipeWire...")))
  (ui-invalidate (ui-app-root app)))

(defun toggle-pause (app)
  (when (video-reader app) (stop-video app))
  (setf (paused-p app) (not (paused-p app))
        (shader-view-playing-p (preview app)) (not (paused-p app)))
  (set-input app (input-source app)))

(defun range-slider (app current lo hi fn)
  (let ((start (clamp-to (round (* 400 (- current lo)) (- hi lo)) 0 400))
        (before nil))
    (make-instance 'ui-slider :weight 1 :max 400 :value start
      :action (lambda (node)
                (let ((n (ui-value node)))
                  (if (= n start)
                      (progn (setf before nil) (funcall fn current))
                      (progn
                        (unless before (setf before (board-scene (board app))))
                        (funcall fn (+ lo (* (- hi lo) (/ n 400f0))))))))
      :on-commit (lambda (node n)
                   (declare (ignore node))
                   (when before
                     (remember-edit (board app) before)
                     (setf start n current (+ lo (* (- hi lo) (/ n 400f0))) before nil))))))

(defclass live-meter (ui-node)
  ((view :initarg :view :reader meter-view)
   (mapping :initarg :mapping :reader meter-link)
   (digits :reader digits :initform (copy-seq " 000.000")))
  (:default-initargs :min-w 63 :min-h 20))

(defun decimal-label (buffer v)
  ;; Keep the same string across frames. Unusually large uniforms still
  ;; show the full range as a bar, without drawing over the next control.
  (if (> (abs v) 999.999f0)
      "  >999  "
      (let ((n (round (* 1000 (abs v)))))
        (loop for i downfrom 7 to 0 unless (= i 4) do
          (setf (char buffer i)
                (cond ((and (< i 3) (zerop n))
                       (prog1 (if (minusp v) #\- #\Space) (setf v 0f0)))
                      (t (digit-char (mod n 10)))))
          (setf n (floor n 10)))
        buffer)))

(defmethod ui-render ((meter live-meter) c theme root)
  (let* ((m (meter-link meter)) (v (current-value (meter-view meter) m))
         (x (ui-draw-x meter root)) (y (ui-draw-y meter root))
         (w (ui-w meter)) (h (ui-h meter))
         (f (/ (- v (mapping-lo m)) (- (mapping-hi m) (mapping-lo m))))
         (driven (assoc (mapping-id m) (live-drivers (meter-view meter))))
         (ink (theme-semantic-fg theme (if driven :kw :ok))))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c x y w h (theme-well-base theme))
      (when driven (canvas-fill-rect c x y 2 h ink))
      (canvas-fill-rect c x (+ y h -3) (round (* w f)) 2 ink)
      (canvas-draw-text c (decimal-label (digits meter) v) (+ x 1) (+ y 2) ink :font :mono-small))))

(defun make-control (app link choices &optional (label (mapping-id link)))
  (let* ((lo (mapping-lo link)) (hi (mapping-hi link)) (span (- hi lo))
         (extent (max span (abs (mapping-depth link))))
         (base (ui-lbl (format nil "~,3F" (mapping-base link)) :font :mono-small :min-w 45))
         (drive (ui-lbl (format nil "~,2@F" (mapping-depth link)) :font :mono-small :min-w 43))
         (source (make-instance 'ui-cycle-button :options
                   (if (instrument-link-p link) (cons '(nil "Inside") (rest choices)) choices) :min-w 78
                   :value (mapping-source link) :hint "Source | Right-click to cycle back"
                   :on-change (lambda (node value)
                                (declare (ignore node))
                                (when (board app) (record-routing (board app)))
                                (setf (mapping-source link) value)
                                (shader-view-mark-dirty (preview app))))))
    (row (if (eql 4 (ui-selected-index (deck app))) (assignment-button app label link)
             (ui-lbl (string-downcase label) :font :mono-bold :min-w 62))
         (range-slider app (mapping-base link) lo hi
                       (lambda (v) (setf (mapping-base link) v (ui-label-text base) (format nil "~,3F" v))
                         (shader-view-mark-dirty (preview app))))
         base source
         (range-slider app (mapping-depth link) (- extent) extent
                       (lambda (v) (setf (mapping-depth link) v (ui-label-text drive) (format nil "~,2@F" v))
                         (shader-view-mark-dirty (preview app))))
         drive (make-instance 'live-meter :view (preview app) :mapping link
                              :id (list :live-meter (mapping-id link))))))

(declaim (ftype function focused-picture edit-picture))

(defun rebuild-links (app)
  (let ((choices (cons '(nil "Manual")
                       (loop for u across (signal-nodes (running-graph app)) when (scalar-p u)
                             collect (list (unit-id u) (string-capitalize (unit-id u)))))))
    (let ((p (focused-picture app)))
      (ui-rebuild-children (controls app)
        (cond (p (append
                  (if (instrument-p p) (instrument-bar app p)
                      (list (ui-lbl (format nil "~A  |  ~A" (picture-id p) (picture-op p)) :font :mono-bold)))
                  (loop for (name . m) in (picture-links (current-patch app) p)
                        collect (make-control app m choices name))))
              ((composition-p (current-patch app))
               (list (ui-lbl "Use + Modules to add your first picture.")))
              (t (loop for link in (links (preview app)) collect (make-control app link choices))))))))

(defun editor-text (view)
  (ed:buffer-text (ed:editor-view-buffer view)))

(defun install-patch (app patch &key replace-text within-document layout keep-history focus
                                     (score nil load-score) remap)
  ;; A shader-only recompile retains the actual running envelope and phase.
  (let* ((previous (and (slot-boundp app 'patch) (current-patch app)))
         (graph (patch-graph patch))
         (mix (if (or replace-text load-score) (or score (make-score))
                  (resolve-score app previous patch remap)))
         (keep (and previous (not (or (rack-p previous) (rack-p patch)))
                    (equal (graph-forms graph) (graph-forms (patch-graph previous))))))
    (when keep (setf (patch-graph patch) (patch-graph previous)))
    (when (and (video-reader app) (or replace-text (not (uses-media-p patch)))) (stop-video app))
    ;; Entering or leaving a part replaces both buffers within one document.
    ;; Every other load ends the association, even a reload of the same name.
    (when (and replace-text (not within-document) (board-ticket app))
      (unlink-instrument-editor app))
    (configure-view (preview app) patch)
    (setf (current-patch app) patch)
    (unless keep
      (if previous
          (let ((clock (audio-clock app)))
            (sb-thread:with-mutex ((clock-lock clock))
              (when (and keep-history (or (rack-p previous) (rack-p patch)))
                (continue-instruments previous patch))
              (setf (clock-graph clock) graph (clock-cursor clock) 0)
              (loop for hist across (clock-traces clock) do (fill hist 0f0))))
          (setf (audio-clock app) (make-performance-clock graph)))
      (setf (lanes (scopes app)) (build-lanes graph))
      (ui-invalidate (scopes app) :layout t))
    (when (or replace-text focus) (edit-picture app focus))
    (refresh-live-targets app replace-text)
    (activate-score app mix keep-history)
    (when replace-text
      (ed:buffer-replace-text (ed:editor-view-buffer (graph-editor app)) (graph-text graph)))
    (rebuild-links app)
    (when (board app)
      (reset-board (board app) replace-text layout
                   (or keep-history (and keep (not replace-text) (equal (patch-text patch) (patch-text previous))))))
    (snapshot app)
    (when replace-text (setf (loaded-name app) nil) (mark-clean app))
    (ui-invalidate (ui-app-root app) :layout t)
    patch))

(defun focused-picture (app)
  (picture-for (current-patch app) (editing-picture app)))

(defun editing-source (app)
  (let ((patch (current-patch app)) (pic (focused-picture app)))
    (cond ((inlet-p pic) ";; Input from the parent. Return with Up to edit the source.")
          ((instrument-p pic) ";; Double-click this instrument on Cables to edit its GLisp inside.")
          (pic (picture-text pic))
          ((composition-p patch) ";; Add a generator in Modules, then select it to edit its GLisp.")
          (t (patch-text patch)))))

(defun glisp-dirty-p (app)
  (not (equal (editing-source app) (editor-text (glisp-editor app)))))

(defun require-clean-glisp (app)
  (when (glisp-dirty-p app) (error "GLisp has unapplied edits. Compile or undo them in GLisp first.")))

(defun edit-picture (app id)
  (let* ((patch (current-patch app))
         (pic (and (composition-p patch)
                   (or (picture-for patch id) (picture-for patch (composition-output patch))
                       (first (composition-nodes patch))))))
    (setf (editing-picture app) (and pic (picture-id pic)))
    (let ((source (editing-source app)))
      (unless (equal (editor-text (glisp-editor app)) source)
        (ed:buffer-replace-text (ed:editor-view-buffer (glisp-editor app)) source)))))

(defun draft-source (app)
  ;; Just looking at another module is not an edit.
  (let* ((patch (current-patch app)) (text (editor-text (glisp-editor app)))
         (data (patch-source patch)))
    (if (composition-p patch)
        (let ((p (assoc (editing-picture app) (third data))))
          (cond ((and p (member (second p) '(:inlet-a :inlet-b :instrument)))
                 (if (glisp-dirty-p app) (list :draft text) data))
                (p (setf (third p) text) data)
                ((glisp-dirty-p app) (list :draft text))
                (t data)))
        text)))

(defun compile-draft (app &key before-install)
  (handler-case
      (let* ((before (and (board app) (board-scene (board app))))
             (source (draft-source app))
             (old (current-patch app))
             (forms (read-data (editor-text (graph-editor app))))
             (patch (if (and (consp source) (eq (first source) :draft))
                        (error "Open an instrument or add a picture before editing its source.")
                        (compile-source forms source (link-settings old))))
             (mix (resolve-score app old patch nil)))
        (when before-install (funcall before-install patch mix))
        (install-patch app patch :keep-history t :score mix)
        (when (and before (not (and (equal forms (graph-forms (patch-graph old)))
                                    (equal source (patch-source old)))))
          (remember-edit (board app) before))
        (message-line app "Compiled | Each slider sets the base. Source x depth adds motion.")
        patch)
    (error (c) (message-line app (format nil "Last good patch still running | ~A" c)) nil)))


(defun refresh-names (app)
  (let ((names (mapcar #'pathname-name (uiop:directory-files (patch-directory) "*.sexp"))))
    (setf (cycle-options (saved-names app)) (or names '("Saved"))
          (ui-value (saved-names app)) (or (find (ui-value (patch-name app)) names :test #'equal)
                                           (first names) "Saved"))))

(defun store-draft (app)
  (handler-case
      (let* ((name (ui-value (patch-name app))) (path (patch-path name))
             (patch (compile-draft app)))
        (when patch
          (save-patch patch name (when (board app) (board-layout (board app))) (performance app))
          (refresh-names app)
          (setf (loaded-name app) name)
          (mark-clean app)
          (save-thumbnail app name)
          (message-line app (format nil "Saved ~A" (namestring path)))))
    (error (c) (message-line app (format nil "Save failed | ~A" c)))))

(defun load-named (app)
  (handler-case
      (let ((name (ui-value (saved-names app))))
        (multiple-value-bind (patch layout mix) (load-patch name)
          (install-patch app patch :replace-text t :layout layout :score mix))
        (setf (ui-value (patch-name app)) name)
        (ui-text-set-caret (patch-name app) (length name))
        (setf (loaded-name app) name)
        (save-thumbnail app name)
        (message-line app (format nil "Loaded ~A" name))
        t)
    (error (c) (message-line app (format nil "Load failed | ~A" c)))))

(defclass patch-editor (ed:ui-editor-view)
  ((app :initarg :app :reader editor-app))
  (:default-initargs :mode :insert :read-only-p nil))

(defmethod ui-handle-key ((node patch-editor) kc ks mods state)
  (cond ((and (= state 1) (logbitp 2 mods) (member ks '(#xff0d #xff8d)))
         (compile-draft (editor-app node)) t)
        (t (call-next-method))))

(defmethod ed:editor-ex-command ((node patch-editor) cmd arg win eng)
  (if (member cmd '("w" "wq" "write") :test #'string=)
      (progn (request-save (editor-app node)) t)
      (call-next-method)))

(defun make-editor (app name)
  (make-instance 'patch-editor :app app
                 :buffer (ed:make-editor-buffer :name name :syntax :lisp)))

(defun switch-tab (app index)
  (when (and (= index 2) (instrument-p (focused-picture app)))
    (handler-case (enter-instrument app (editing-picture app))
      (error (c) (message-line app (princ-to-string c)) (return-from switch-tab))))
  (when (board app) (clear-pending (board app)))
  (when (= index 4) (browse-library app :controls) (rebuild-performance app))
  (let ((prior (ui-selected-index (deck app))))
    (setf (ui-selected-index (deck app)) index)
    (when (= index 5) (refresh-inputs app))
    (when (or (= 4 index) (= 4 prior))
      (let ((stop (ui-find-node (ui-app-root app) :stop-output)))
        (when stop (setf (ui-visible-p stop) (and (recording app) (/= 4 index)))))
      (rebuild-links app)))
  (snapshot app)
  (ui-focus (ui-app-root app) (case index (1 (graph-editor app)) (2 (glisp-editor app)) (3 (board app))))
  (message-line app
    (ecase index
      (0 "Signal history | 2 seconds. Change a source with left or right click.")
      (1 "Edit the signal chain. Ctrl+Enter applies both editors. Band limits are Hz.")
      (2 (cond ((editing-picture app)
                (format nil "Editing ~A | Ctrl+Enter to compile. Use (input uv) and (layer uv) for pictures."
                        (editing-picture app)))
               ((composition-p (current-patch app)) "Add a picture first, then select its tile to edit.")
               (t "Change (petals 5.0) to (petals 8.0) and press Ctrl+Enter.")))
      (3 "Drag between sockets or click two. Drag empty space to pan. Wheel to zoom.")
      (4 "Store A, change a few Base sliders, store B and play the fader. Drag across the eight steps to draw a pattern.")
      (5 "Choose a knob for Conductor or try Prismatica and paint on the input.")))
  (ui-invalidate (ui-app-root app) :layout t))

(defun tab-button (app text index)
  (ui-btn text (lambda () (switch-tab app index))
          :active-fn (lambda () (eql index (ui-selected-index (deck app))))))

(defun input-button (app text source)
  (ui-btn text (lambda () (set-input app source))
          :active-fn (lambda () (eq source (input-source app)))))

(defun build-workspace (app)
  (let* ((bank (make-instance 'scope-bank :id :signals))
         (graph (make-editor app "signals.lisp")) (glisp (make-editor app "corona.lisp"))
         (deck (make-instance 'ui-deck :weight 1 :min-w 330 :selected-index 3
                  :children (list (make-instance 'ui-scroll-view :children (list bank))
                                  graph glisp (make-board-page app) (build-performance-page app)
                                  (build-source-panel app))))
         (saved (make-instance 'ui-cycle-button :id :saved :options '("Saved") :value "Saved"
                  :hint "Select a saved patch, then Load"))
         (left (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1
                 :children (list (row (tab-button app "Cables" 3) (tab-button app "Signals" 0) (tab-button app "Patch" 1)
                                      (tab-button app "GLisp" 2) (tab-button app "Perform" 4)
                                      (tab-button app "Connect" 5)
                                      (ui-btn "Compile" (lambda () (compile-draft app))
                                              :primary t :id :compile :hint "Ctrl+Enter in either editor"))
                                 deck)))
         (right (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1 :min-w 470
                  :children
                  (list (row (ui-lbl "Output" :font :ui-bold)
                             (monitor app) (video-stop-button app)
                             (ui-btn "Stop REC" (lambda () (finish-recording app))
                                     :id :stop-output :visible-p nil :primary t)
                             (ui-btn "Clear" (lambda () (clear-history-frames app))
                                     :id :clear-echo :hint "Clear feedback history")
                             (ui-btn "Pause / Run" (lambda () (toggle-pause app)) :id :pause
                                     :active-fn (lambda () (paused-p app))))
                        (preview app)
                        (make-library-pane app)))))
    (setf (scopes app) bank (graph-editor app) graph (glisp-editor app) glisp
          (deck app) deck (saved-names app) saved)
    (make-instance 'ui-vstack :gap 5 :padding 6 :weight 1 :raised-p t
      :children
      (list (row (ui-lbl "Audio" :font :ui-bold)
                 (input-button app "Loop" :loop) (input-button app "Firefox" :firefox)
                 (input-button app "Output mix" :output)
                 (ui-btn "New" (lambda () (start-empty app)) :id :new :hint "Start with an empty canvas")
                 (patch-name app) (ui-btn "Save" (lambda () (request-save app)) :id :save)
                 (ui-btn "Gallery" (lambda () (browse-library app :patches)) :id :gallery
                         :hint "Browse saved and factory patches")
                 (ui-btn "Factory" (lambda () (restore-factory app)) :hint "Restore the Corona patch"))
            (path-line app)
            (make-instance 'ui-split-pane :orientation :horizontal :ratio .55 :preserve-ratio-p t
                           :weight 1 :children (list left right))
            (notice app)))))

(defmethod initialize-instance :after ((app afterimage-app) &key (play t) player-patch player-mix)
  (if player-patch
      (progn
        ;; A LispAmp scene shares the deck's surface and audio monitor.
        (setf (audio-clock app) (make-performance-clock (patch-graph player-patch))
              (current-patch app) player-patch)
        (configure-view (preview app) player-patch)
        (activate-score app (or player-mix (make-score))))
      (progn
        (ui-attach (ui-app-root app) (build-workspace app))
        (install-patch app (factory-patch) :replace-text t)
        (refresh-names app)
        (setf (paused-p app) (not play) (shader-view-playing-p (preview app)) play)
        (set-input app :loop)
        (message-line app "Try New and choose Plasma, or add an effect to Corona in + Modules."))))

(defun tick (app)
  (let ((now (get-internal-real-time)) (reader (audio-reader app)))
    (when (and reader (>= now (last-tick app)))
      (setf (last-tick app) (+ now (floor internal-time-units-per-second 30)))
      (cond ((reader-issue reader)
             (setf (ui-label-text (monitor app)) "Input stopped")
             (message-line app (reader-issue reader))
             (setf (audio-reader app) nil))
            (t
             (snapshot app)
             (when (and (reader-streaming reader)
                        (equal (ui-label-text (monitor app)) "Connecting to PipeWire..."))
               (setf (ui-label-text (monitor app))
                     (cond ((stringp (input-source app)) "App / 48 kHz")
                           ((eq :firefox (input-source app)) "Firefox / 48 kHz")
                           (t "Output mix / 48 kHz"))))
             (shader-view-poll (preview app)))))
    (when (gliding-p (preview app)) (advance-live-targets app now))
    (when (video-reader app) (poll-video app))
    (when (recording app) (check-recording app))
    (when (stage app) (sync-stage app))))

(defun poll-apps (session)
  (dolist (win (session:session-native-windows session))
    (let ((app (win:native-window-app win)))
      (when (and (typep app 'afterimage-app) (not (closed-p app))) (tick app)))))

(defun active-p (session)
  (dolist (win (session:session-native-windows session))
    (let ((app (win:native-window-app win)))
      (when (and (typep app 'afterimage-app) (not (closed-p app))
                 (or (audio-reader app) (recording app) (video-reader app) (gliding-p (preview app))))
        (return t)))))

(defmethod win:app-window-closing :before ((app afterimage-app) w)
  (declare (ignore w))
  (setf (closed-p app) t (live-ports app) nil
        (board-ticket app) nil (board-callback app) nil
        (live-drivers (preview app)) nil (gliding-p (preview app)) nil)
  (stop-reader (audio-reader app))
  (setf (audio-reader app) nil)
  (when (video-reader app) (stop-video app))
  (when (recording app) (finish-recording app :closing t))
  (when (stage app) (close-stage app))
  (when (library-pane app) (close-library app))
  (release-view (preview app)))

(define-application afterimage (:title "Afterimage")
  "Shape a live GLisp picture with audio, envelopes and oscillators."
  (make-instance 'afterimage-app))

(define-command open-afterimage ((object presentation-object)) ()
  "Open an Afterimage patch workspace with a silent reference loop."
  (declare (ignore object))
  (let* ((window (session:open-session-tool 'afterimage))
         (engine (session:session-engine session:*active-session*)))
    (when window
      (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry window)) t
                              :width (min 1160 (- (wm:engine-output-width engine) 32))
                              :height (max 280 (min 720 (- (wm:engine-output-height engine) 152))) :y 30))
    window))

(session:register-session-poller :afterimage 'poll-apps)
(session:register-session-high-rate-hook :afterimage 'active-p)
(when (generix.desktop-menu:find-desktop-menu-item :applications)
  (generix.desktop-menu:ensure-desktop-menu-item :afterimage :parent :applications
    :label "Afterimage" :command "OPEN-AFTERIMAGE"))

(pushnew '("afterimage" . "generix/afterimage") generix.packages:*builtin-package-systems*
         :key #'car :test #'string=)

(defun afterimage-package-version ()
  "Return the native Afterimage package version."
  "0.7.1")

(defun afterimage-package-self-check ()
  "Check the bundled GLisp shader and the real-time graph without opening an audio device."
  (let* ((patch (factory-patch)) (g (patch-graph patch)) (block (floats 1024)))
    (dotimes (i 5) (process-block g (fill-loop block (* i +hop+))))
    (assert (plusp (signal-value g :kick)))
    (assert (= 4 (length (patch-mappings patch))))
    (assert (picture-for (example-picture (brush-for :kaleido)) :example))
    (assert (uses-media-p (preset-patch "Prismatica")))
    (assert (find-signal (patch-graph (preset-patch "Relay")) :hit))
    (list :ok t :app :afterimage :version (afterimage-package-version))))
