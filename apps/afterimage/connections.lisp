;;;; Connect the patch to other Generix tools. All inputs in this file are
;;;; explicitly chosen on the UI thread. No path or capture lives in a patch.
(in-package #:generix.afterimage)

(defstruct (connection-panel (:conc-name ports-)) pad chips status stop
  (ink #xff7351ff) undo x y stroke last-item (gate nil) gate-button note cv)

(defun event-setting (graph kind)
  ;; Receivers of the same type share one broadcast. A part can be the
  ;; only receiver even when the top level has no signals of its own.
  (or (loop for unit across (graph-nodes graph)
            when (eq kind (unit-op unit)) return (unit-a unit))
      (when (ensemble-p graph)
        (loop for part across (ensemble-parts graph) thereis (event-setting part kind)))))

(defun sync-event-panel (app)
  (let* ((panel (source-panel app)) (clock (audio-clock app))
         (gate nil) (note 0) (cv 0))
    (sb-thread:with-mutex ((clock-lock clock))
      (let ((graph (clock-graph clock)))
        (setf gate (plusp (or (event-setting graph :gate) 0))
              note (round (* 100 (or (event-setting graph :note) 0)))
              cv (round (* 100 (or (event-setting graph :cv) 0))))))
    (unless (eq gate (ports-gate panel))
      (setf (ports-gate panel) gate)
      (ui-invalidate (ports-gate-button panel)))
    (unless (= note (ui-value (ports-note panel))) (setf (ui-value (ports-note panel)) note))
    (unless (= cv (ui-value (ports-cv panel))) (setf (ui-value (ports-cv panel)) cv))))

(defclass drawing-pad (ui-node)
  ((app :initarg :app :reader owner))
  (:default-initargs :id :pad :min-w 192 :min-h 108
                    :tooltip "Paint on the input. Right-drag to erase. Stop video before drawing."))

(defun invalidate-source (app)
  (let ((panel (source-panel app)))
    (when panel
      (let* ((slot (media-input (preview app))) (r (video-reader app))
             (status (ports-status panel))
             (label (if r (if (eq (stream-reader-source r) :camera) "CAMERA ON" "MOVIE ON")
                        (if slot (plate-label slot) "Test card"))))
        (unless (equal label (ui-label-text status)) (setf (ui-label-text status) label))
        (when (ports-stop panel)
          (let ((visible (not (null r))))
            (unless (eq visible (ui-visible-p (ports-stop panel)))
              (setf (ui-visible-p (ports-stop panel)) visible))))
        (when (and (deck app) (eql 5 (ui-selected-index (deck app))))
          (ui-invalidate (ports-pad panel)))))))

(defun forget-strokes (app)
  (let ((panel (source-panel app)))
    (when panel (setf (ports-undo panel) nil (ports-stroke panel) nil))))

(defun backup-pad (app)
  (let ((data (make-array +media-bytes+ :element-type '(unsigned-byte 8)))
        (c (plate-canvas (ensure-media (preview app)))))
    (sb-kernel:copy-ub8-from-system-area (canvas-sap c) 0 data 0 +media-bytes+)
    (setf (ports-undo (source-panel app)) data)))

(defun undo-drawing (app)
  (let ((old (ports-undo (source-panel app))))
    (when (video-reader app) (error "Stop video before drawing."))
    (unless old (error "Paint a stroke or clear the pad first."))
    (sb-kernel:copy-ub8-to-system-area old 0 (canvas-sap (plate-canvas (ensure-media (preview app))))
                                      0 +media-bytes+)
    (setf (ports-undo (source-panel app)) nil)
    (media-changed app "Drawing")))

(defun start-drawing (app)
  (when (video-reader app) (error "Stop video before drawing."))
  (use-media app)
  (backup-pad app)
  (canvas-clear (plate-canvas (ensure-media (preview app))) #x000000ff)
  (media-changed app "Drawing")
  (message-line app "Drag on the input to draw. Right-drag to erase. Save the output as a PNG below."))

(defmethod ui-render ((pad drawing-pad) canvas theme root)
  (let* ((left (ui-draw-x pad root)) (top (ui-draw-y pad root))
         (w (ui-w pad)) (h (ui-h pad)) (slot (media-input (preview (owner pad)))))
    (with-widget-clip (canvas left top w h)
      (if slot (blit-bgra-canvas-scaled canvas (plate-canvas slot) left top w h)
          (canvas-fill-rect canvas left top w h (theme-well-base theme))))))

(defmethod ui-pointer-action ((pad drawing-pad) (button (eql 272))) (values :drag "Paint the input"))
(defmethod ui-pointer-action ((pad drawing-pad) (button (eql 273))) (values :drag "Erase a stroke"))

(defun draw-stroke (app pad panel x y)
  (let* ((tx (clamp-to (floor (* 640 (- x (ui-x pad))) (max 1 (ui-w pad))) 0 639))
         (ty (clamp-to (floor (* 360 (- y (ui-y pad))) (max 1 (ui-h pad))) 0 359))
         (c (plate-canvas (ensure-media (preview app))))
         (ink (ports-stroke panel)))
    (when (ports-x panel)
      (canvas-draw-line c (ports-x panel) (ports-y panel) tx ty ink :thickness 14))
    (canvas-fill-disc c tx ty 7 ink)
    (setf (ports-x panel) tx (ports-y panel) ty)
    (media-changed app "Drawing")))

(defmethod ui-handle-pointer ((pad drawing-pad) phase x y button mods)
  (declare (ignore mods))
  (let* ((app (owner pad)) (panel (source-panel app)))
    (handler-case
        (cond ((and (eq phase :press) (member button '(272 273)))
               (when (video-reader app) (error "Stop video before drawing."))
               (use-media app)
               (backup-pad app)
               (setf (ports-stroke panel) (if (= 272 button) (ports-ink panel) #x000000ff)
                     (ports-x panel) nil)
               (draw-stroke app pad panel x y)
               (values t pad))
              ((and (ports-stroke panel) (eq phase :motion))
               (draw-stroke app pad panel x y) t)
              ((and (ports-stroke panel) (member phase '(:release :cancel)))
               (setf (ports-stroke panel) nil)
               (when (eq phase :cancel) (undo-drawing app))
               t))
      (error (e) (message-line app (princ-to-string e)) t))))

;; Older API 1 images predate the Object Shelf. Keep every reference out
;; of the Lisp reader, including when a newer package is compiled there.
(defvar *shelf-package* "GENERIX.SHELF")

(defun shelf-present-p ()
  (let ((package (find-package *shelf-package*)))
    (and package
         (loop for name in '("AVAILABLE-P" "SESSION-SHELF" "SHELF-ITEMS" "ITEM-KIND"
                             "ITEM-LABEL" "ITEM-COLOR" "PIN-OBJECT" "RESOLVE-ITEM")
               for sym = (find-symbol name package)
               always (and sym (fboundp sym))))))

(defun shelf-call (operation &rest args)
  (apply #'uiop:symbol-call *shelf-package* operation args))

(defun shelf-list ()
  (when (and (shelf-present-p) (shelf-call :available-p session:*active-session*))
    (shelf-call :shelf-items (shelf-call :session-shelf session:*active-session*))))

(defun pin-picture (app)
  (unless (shelf-present-p)
    (let ((file (save-still app)))
      (setf (ports-last-item (source-panel app)) file)
      (return-from pin-picture file)))
  (unless (shelf-call :available-p session:*active-session*) (error "The Shelf is unavailable."))
  (let ((file (save-still app)))
    (if (shelf-call :pin-object (generix.file-browser:intern-fs-entry file))
        (message-line app (format nil "Pinned ~A to the Object Shelf." (file-namestring file)))
        (message-line app (format nil "PNG saved to ~A. Shelf pin unavailable." file)))
    file))

(defun use-shelf-file (app)
  (unless (shelf-present-p)
    (let ((file (ports-last-item (source-panel app))))
      (unless (pathnamep file) (error "Save PNG in this window first."))
      (return-from use-shelf-file (read-still app file))))
  ;; Only resolve candidate image entries. A stale file never falls back to
  ;; a different file at the same path. The Shelf checks the file identity.
  (let* ((panel (source-panel app))
         (files (loop for item in (shelf-list)
                      when (and (equal "FILE" (shelf-call :item-kind item))
                                (member (pathname-type (sb-ext:parse-native-namestring
                                                        (shelf-call :item-label item)))
                                        '("png" "jpg" "jpeg" "bmp" "webp" "ppm" "pgm") :test #'string-equal))
                        collect item))
         (item (or (second (member (ports-last-item panel) files)) (first files))))
    (unless item (error "Pin an image in Files or use Pin PNG first."))
    (setf (ports-last-item panel) item)
    (multiple-value-bind (entry why) (shelf-call :resolve-item item)
      (unless (typep entry 'generix.file-browser:fs-entry) (error "~A" (or why "File unavailable.")))
      (read-still app (generix.file-browser:entry-path entry))
      (message-line app (format nil "Media from Shelf | ~A. Click Shelf image again to cycle."
                                (shelf-call :item-label item))))))

(defun tint-picture (app rgba)
  ;; Shelf colors become ordinary routable RGB knobs. Reusing a tint never
  ;; disconnects a modulation cable or writes a path into the patch.
  (let* ((b (board app)) (patch (current-patch app))
         (nodes (and (composition-p patch) (composition-nodes patch)))
         (selected (picture-for patch (selected-id b)))
         (old (if (and selected (eq :ink (picture-op selected))) selected
                  (find :ink nodes :key #'picture-op)))
         (p (or old (let ((id (add-picture b :ink))) (picture-for (current-patch app) id))))
         (links (picture-links (current-patch app) p))
         (channels (loop for key in '(:red :green :blue)
                         collect (or (cdr (assoc key links)) (error "Ink no longer has ~A." key)))))
    (when old (record-routing b))
    (loop for m in channels for offset in '(24 16 8) do
      (setf (mapping-base m) (/ (ldb (byte 8 offset) rgba) 255f0)))
    (setf (selected-id b) (picture-id p))
    (inspect-tile b)
    (rebuild-links app)
    (shader-view-mark-dirty (preview app))
    (message-line app (format nil "~A | #~6,'0X saved in the RGB controls. Ctrl+Z on Cables undoes it."
                              (picture-id p) (ash rgba -8)))
    p))

(defclass ink-chip (ui-button)
  ((color :initarg :color :reader chip-rgba))
  (:default-initargs :label "" :min-w 23 :min-h 26 :weight 1))

(defmethod ui-render :after ((n ink-chip) c theme root)
  (declare (ignore theme))
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n)))
    (with-widget-clip (c x y w h)
      (canvas-fill-rect c (+ x 4) (+ y 4) (max 1 (- w 8)) (max 1 (- h 8)) (chip-rgba n)))))

(defun color-chip (app panel rgba shelf)
  (let* ((color (logior rgba #xff))
         (title (format nil "~A #~6,'0X" (if shelf "Shelf" "Brush") (ash color -8))))
    (make-instance 'ink-chip :color color :hint title
                   :active-fn (lambda () (= (ports-ink panel) color))
                   :on-click (lambda ()
                               (setf (ports-ink panel) color)
                               (ui-invalidate (ports-chips panel))
                               (message-line app (format nil "~A | Draw on the input or use Tint to color the picture." title))))))

(defun refresh-inputs (app)
  (let* ((panel (source-panel app)) (seen nil)
         (recent (loop for item in (shelf-list) for c = (shelf-call :item-color item)
                       when (and c (not (member c seen))) collect (progn (push c seen) c)
                       until (= (length seen) 5))))
    (ensure-media (preview app))
    (invalidate-source app)
    (ui-rebuild-children
     (ports-chips panel)
     (append (when recent
               (cons (ui-lbl "Shelf" :font :mono-small)
                     (loop for c in recent collect (color-chip app panel c t))))
             (list (ui-lbl "Brush" :font :mono-small))
             (loop for c in '(#xff7351ff #xffca4aff #x4ddfc2ff #x2696f5ff #xba6df3ff #xfaf5deff)
                   collect (color-chip app panel c nil))))))

(defun send-to-player (app)
  (unless (fboundp 'amp::patch-scenes) (error "Install LispAmp 0.3.0 or later."))
  (let ((deck (amp::active-deck)) (name (loaded-name app)))
    (unless deck (error "Open the LispAmp player first."))
    (unless (and name (equal name (ui-value (patch-name app))) (equal (clean-state app) (draft-state app)))
      (error "Save the current patch first. LispAmp plays the saved copy."))
    (let ((scene (find name (uiop:symbol-call :generix.lispamp :patch-scenes)
                       :test #'equal :key (lambda (s) (uiop:symbol-call :generix.lispamp :patch-scene-key s)))))
      (unless scene (error "The saved patch is missing from the player."))
      (unless (amp::choose-scene deck scene) (error "LispAmp could not open the patch."))
      (unless (amp::visuals-window (amp::rack deck)) (amp::show-inline deck))
      (amp::focus-or-open-lispamp)
      (message-line app (if (uses-media-p (current-patch app))
                            "LispAmp loaded this patch. The current album cover feeds Media."
                            "LispAmp loaded the saved copy. Save and send again to update its picture.")))))

(defun report-event (app kind value)
  (let ((n (post-event app kind value)))
    (cond ((zerop n) (message-line app (format nil "Add a ~A module or try Relay first." kind)))
          ((paused-p app) (message-line app "Event queued. Choose Run to advance the signals."))
          (t (message-line app (format nil "~A  ~,2F   |   ~D receiver~:P" kind value n))))
    n))

(defun signal-fader (app id)
  (make-instance 'ui-slider :id id :weight 1 :min-w 52 :max 100 :value 0
    :action (lambda (slider) (report-event app id (/ (ui-value slider) 100f0)))))

(defun source-action (app fn)
  (handler-case (funcall fn)
    (error (e) (message-line app (princ-to-string e)) nil)))

(defun video-stop-button (app)
  (setf (ports-stop (source-panel app))
        (ui-btn "Stop video" (lambda () (stop-video app)) :id :stop-video
                :primary t :visible-p nil :hint "Close the active camera or movie input")))

;; Resolve the optional board at click time. A descriptor is scoped to
;; this editor even when another window is showing a patch of the same name.
(defvar *conductor-package* "GENERIX.CONDUCTOR")

(defun sync-drive-label (app)
  (let* ((root (ui-app-root app)) (picker (ui-find-node root :live-target)))
    (when picker
      (setf (ui-label-text (ui-find-node root :target-state))
            (if (assoc (ui-value picker) (live-drivers (preview app))) "DRIVEN" "TARGET")))))

(defun sync-target-picker (app replace)
  (let* ((root (ui-app-root app)) (picker (ui-find-node root :live-target))
         (ports (live-ports app)))
    (when picker
      (let ((selected (or (and (not replace) (find (ui-value picker) ports :key #'live-port-id))
                          (find-if #'live-port-hue-p ports) (first ports))))
        (setf (cycle-options picker)
              (or (loop for p in ports for label = (live-port-label p)
                        collect (list (live-port-id p)
                                      (if (<= (length label) 28) label
                                          (concatenate 'string (subseq label 0 12) "..."
                                                       (subseq label (- (length label) 12))))))
                  '((nil "No exposed knobs")))
              (ui-value picker) (and selected (live-port-id selected))
              (ui-enabled-p picker) (not (null ports))
              (ui-enabled-p (ui-find-node root :conductor)) (not (null ports)))
        (sync-drive-label app)))))

(defun open-conductor (app)
  (let* ((id (ui-value (ui-find-node (ui-app-root app) :live-target)))
         (port (find id (live-ports app) :key #'live-port-id))
         (window (and session:*active-session*
                      (find app (session:session-native-windows session:*active-session*) :key #'live-editor)))
         (package (find-package *conductor-package*))
         (open (and package (find-symbol "OPEN-FOR-TARGET" package))))
    (unless (and port window) (error "Choose an exposed knob in a live Afterimage window."))
    (unless (and open (fboundp open)) (error "Conductor is unavailable on this desktop."))
    (unless (funcall open (target-descriptor window app port))
      (error "Conductor could not open this target."))
    t))

(defun build-source-panel (app)
  (let* ((shelf (shelf-present-p))
         (pad (make-instance 'drawing-pad :app app))
         (status (ui-lbl "Test card" :font :mono-small :min-w 64 :shrink-p t :weight 1 :color-role :ok))
         (file (make-instance 'ui-text-input :id :media-path :weight 1 :value ""
                  :tooltip "Paste a local path to a still image or movie."))
         (device (make-instance 'ui-text-input :id :device :value "/dev/video0" :weight 1
                    :tooltip "Choose a V4L2 input. Start camera is always explicit."))
         (stream (make-instance 'ui-text-input :id :stream :value "" :weight 1
                   :tooltip "Match a single playing PipeWire app, node or track by name."))
         (chips (make-instance 'ui-hstack :weight 1 :padding 0 :gap 3 :id :chips))
         (panel (make-connection-panel :chips chips :status status :pad pad)))
    (setf (source-panel app) panel)
    (labels ((action (title id fn hint &rest opts)
               (apply #'ui-btn title (lambda () (source-action app fn)) :id id :hint hint opts))
             (head (text) (ui-lbl text :font :mono-bold :color-role :kw))
             (note (text) (make-instance 'ui-wrapped-label :text text :font :mono-small))
             (stack (&rest children)
               (make-instance 'ui-vstack :weight 1 :gap 5 :padding 0 :children children))
             (try (name id)
               (action name id (lambda () (open-preset app name)) "Load this example patch"))
             (place (kind label id)
               (row (action label id (lambda () (share-scene app kind))
                            "Save this GLisp scene with current values. Feedback is bypassed."
                            :weight 1)
                    (action "Restore" (if (eq kind :backdrop) :restore-backdrop :restore-saver)
                            (lambda () (restore-scene app kind)) "Revert the last scene change"))))
      (make-instance 'ui-scroll-view :auto-hide-p t :shrink-p t :min-h 158 :weight 1
        :children
        (list
         (make-instance 'ui-vstack :padding 5 :gap 3 :weight 1 :id :connect
           :children
           (list
            (row (ui-lbl "TARGET" :id :target-state :font :mono-bold :color-role :kw)
                 (make-instance 'ui-cycle-button :id :live-target :weight 1
                   :hint "Choose a knob for Conductor. Right-click to cycle backwards."
                   :on-change (lambda (picker id) (declare (ignore picker id)) (sync-drive-label app)))
                 (action "Conductor" :conductor (lambda () (open-conductor app))
                         "Open this knob in Conductor. Arm the rule there when ready."))
            (row (head "MEDIA") status
                 (try "Prismatica" :try-media)
                 (action (if shelf "Shelf image" "Use PNG") :shelf-image (lambda () (use-shelf-file app))
                         (if shelf "Cycle pinned and recent image files" "Open the last PNG saved here"))
                 (action "Clear media" :clear-media (lambda () (clear-media app))
                         "Release the video input and replace its last frame with a test card"))
            (row pad
                 (stack (row (ui-lbl "File") file)
                        (row (action "Open image" :open-image (lambda () (read-still app (ui-value file)))
                                     "Show a local image on the Media module" :weight 1)
                             (action "Loop movie" :open-movie (lambda () (start-video app :movie (ui-value file)))
                                     "Play a local movie without its audio" :weight 1))
                        (row device
                             (action "Start camera" :camera (lambda () (start-video app :camera (ui-value device)))
                                     "Open the specified camera until Stop video, Pause or close"))
                        (row (action "Blank pad" :blank (lambda () (start-drawing app)) "Draw on black" :weight 1)
                             (action "Undo stroke" :undo-stroke (lambda () (undo-drawing app)) "Undo one drawing change"
                                     :weight 1))))
            (row chips)
            (row (ui-lbl "Drag to paint. Right-drag erases." :font :mono-small :weight 1)
                 (action "Refresh" :get-swatches (lambda () (refresh-inputs app))
                         "Fetch colors from the Object Shelf" :visible-p shelf)
                 (action "Tint" :tint (lambda () (tint-picture app (ports-ink panel)))
                         "Apply the brush color as an Ink effect with RGB controls" :primary t))
            (row (head "AUDIO") (ui-lbl "Playing app") stream
                 (action "Listen" :listen
                         (lambda ()
                           (let ((name (string-trim " " (ui-value stream))))
                             (unless (<= 1 (length name) 96) (error "Type an app or track name first."))
                             (set-input app name)
                             (message-line app (format nil "Source | ~A. Choose Loop to disconnect." name))))
                         "Monitor only this playing app or song. Loop disconnects." :active-fn
                         (lambda () (stringp (input-source app)))))
            (row (head "EVENTS") (try "Relay" :try-events)
                 (action "Hit" :hit (lambda () (report-event app :hit 1f0)) "Trigger a short pulse" :primary t)
                 (setf (ports-gate-button panel)
                       (action "Gate" :gate
                               (lambda ()
                                 (report-event app :gate (if (ports-gate panel) 0f0 1f0))
                                 (sync-event-panel app))
                               "Latch the Gate module on or off" :active-fn (lambda () (ports-gate panel))))
                 (ui-lbl "Note") (setf (ports-note panel) (signal-fader app :note))
                 (ui-lbl "CV") (setf (ports-cv panel) (signal-fader app :cv)))
            (note "Try Relay, then tap Hit. Note and CV hold their values.")
            (row (head "OUTPUT")
                 (action "Play saved in LispAmp" :send-to-player (lambda () (send-to-player app))
                         "Load the last saved version on an open deck" :weight 1)
                 (action (if shelf "Pin PNG" "Save PNG") :pin-picture (lambda () (pin-picture app))
                         (if shelf "Save the displayed output as a PNG and pin the file to the Shelf"
                             "Save to Videos/Afterimage. Use PNG brings this picture back.")))
            (row (place :backdrop "Set backdrop" :apply-backdrop)
                 (place :screensaver "Set screensaver" :apply-saver))
            (note "Scenes keep time. Audio is frozen, feedback bypassed."))))))))

(defun add-connect-page (app)
  ;; Upgrade a 0.6 workspace without rebuilding its editors or restarting
  ;; its performance. Older layouts pick up Connect in their next window.
  (let* ((root (ui-app-root app)) (tabs (deck app)) (run (ui-find-node root :compile))
         (stop (ui-find-node root :stop-output)))
    (when (and tabs run stop (= 5 (length (ui-children tabs))) (not (source-panel app)))
      (flet ((before (next node)
               (let* ((row (ui-parent next)) (items (ui-children row)) (i (position next items)))
                 (ui-rebuild-children row (append (subseq items 0 i) (list node) (nthcdr i items))))))
        (ui-attach tabs (build-source-panel app))
        (refresh-live-targets app t)
        (before run (tab-button app "Connect" 5))
        (before stop (video-stop-button app))
        (ui-invalidate root :layout t)))))

(when session:*active-session*
  (dolist (window (session:session-native-windows session:*active-session*))
    (let ((app (win:native-window-app window)))
      (when (and (typep app 'afterimage-app) (not (closed-p app)))
        (add-connect-page app)))))
