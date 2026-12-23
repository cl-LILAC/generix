;;;; Triggers arrive from a Lisp producer. Resolve windows on the UI thread
;;;; first, then post directly to the target app at audio block boundaries.
(in-package #:generix.afterimage)

(defun target-app (target)
  (let ((app (cond ((typep target 'afterimage-app) target)
                   (target (win:native-window-app target))
                   (session:*active-session*
                    (loop for win in (session:session-native-windows session:*active-session*)
                          for candidate = (win:native-window-app win)
                          when (and (typep candidate 'afterimage-app) (not (closed-p candidate)))
                            return candidate)))))
    (unless (and (typep app 'afterimage-app) (not (closed-p app)))
      (error "Open an Afterimage window first."))
    app))

(defun post-event (target kind &optional (value 1f0))
  "Post a normalized VALUE from 0 to 1 to all matching modules in TARGET and its instruments.
:HIT triggers a short decay. :NOTE, :GATE and :CV hold their value until changed.
Pass a live Afterimage app from a producer thread. On the UI thread a window or
NIL (most recent workspace) is also accepted. Return the number of receivers."
  (check-type kind (member :hit :gate :note :cv))
  (let* ((clock (audio-clock (target-app target))) (v (number-in value 0 1)) (count 0))
    (labels ((post (graph)
               (loop for u across (graph-nodes graph)
                     when (eq kind (unit-op u)) do
                       (setf (unit-a u) v)
                       (incf count))
               (when (ensemble-p graph)
                 (loop for child across (ensemble-parts graph) do (post child)))))
      (sb-thread:with-mutex ((clock-lock clock))
        (post (clock-graph clock))
        (when (and (eq kind :hit) (plusp v) (performance-clock-p clock))
          (dolist (counter (performance-clock-counters clock))
            (when (eq :hit (unit-op (pulse-counter-unit counter)))
              (setf (pulse-counter-high-p counter) nil))))))
    count))

;;; Unlike POST-EVENT these controls belong to one editor and one exposed
;;; port. Only the UI thread touches them. The audio graph keeps running
;;; underneath the temporary override, including during a glide.
(declaim (ftype function sync-target-picker sync-drive-label))

(defun exposed-ports (patch old)
  ;; Reuse the same object across edits to the same control. A replaced
  ;; document passes no OLD ports, even when it has exactly the same name.
  (labels ((port (m name &optional picture)
             (let* ((id (mapping-id m)) (lo (mapping-lo m)) (hi (mapping-hi m))
                    (module (and picture (picture-id picture)))
                    (label (if module (format nil "~:(~A / ~A~)" module name)
                               (string-capitalize name)))
                    (new (make-live-port :id id :picture module :label label
                                         :op (and picture (picture-op picture))
                                         :lo lo :hi hi :hue-p (string-equal name "hue"))))
               (or (find new old :test #'equalp) new))))
    (if (composition-p patch)
        (loop for p in (composition-nodes patch) append
          (loop for (name . m) in (picture-links patch p) collect (port m name p)))
        (loop for m in (patch-mappings patch) collect (port m (mapping-id m))))))

(defun sync-glide-state (view)
  (setf (gliding-p view)
        (loop for (nil . handle) in (live-drivers view)
              thereis (plusp (live-handle-duration handle)))))

(defun refresh-live-targets (app replace)
  (let* ((view (preview app))
         (ports (exposed-ports (current-patch app) (unless replace (live-ports app)))))
    (setf (live-ports app) ports
          (live-drivers view)
          (loop for pair in (live-drivers view)
                when (member (live-handle-port (cdr pair)) ports) collect pair))
    (sync-glide-state view)
    (sync-target-picker app replace)))

(defun live-editor (window)
  (when (and window (win:native-window-live-p window))
    (let ((app (win:native-window-app window)))
      (and (typep app 'afterimage-app) (not (closed-p app))
           (slot-exists-p app 'live-ports) app))))

(defun target-descriptor (window app port)
  (list :handle (make-live-handle :window (sb-ext:make-weak-pointer window) :port port)
        :patch (copy-seq (ui-value (patch-name app)))
        :window-id (wm:surface-entry-id (win:window-entry window))
        :id (live-port-id port) :label (copy-seq (live-port-label port))
        :min (live-port-lo port) :max (live-port-hi port)))

(defun live-targets ()
  "On the desktop UI thread list exposed Afterimage controls as fresh plists.
Each has :PATCH, :WINDOW-ID, :ID, :LABEL, :MIN, :MAX and an opaque :HANDLE.
Retain the chosen handle through release. Never save it or search by name alone.
An older live package can disable the interface. In that case return NIL and a reason."
  ;; Loading a pre-Conductor app over the desktop leaves this function
  ;; bound, but redefines the editor class without its slot and reader.
  ;; Check before the caller opens a window, without relying on a version.
  (unless (find-method #'live-ports nil (list (find-class 'afterimage-app)) nil)
    (return-from live-targets
      (values nil "Older Afterimage active. For live controls use the desktop's bundled Afterimage in Epoch.")))
  (when session:*active-session*
    (loop for window in (session:session-native-windows session:*active-session*)
          for app = (live-editor window)
          when app append (loop for port in (live-ports app)
                                collect (target-descriptor window app port)))))

(defun resolve-live-target (handle)
  (when (and (live-handle-p handle) session:*active-session*)
    (let* ((window (sb-ext:weak-pointer-value (live-handle-window handle)))
           (app (and (member window (session:session-native-windows session:*active-session*))
                     (live-editor window))))
      (when (and app (member (live-handle-port handle) (live-ports app)))
        (values app window)))))

(defun live-target-valid-p (handle)
  "On the UI thread return T if HANDLE still names the same exposed control in this session."
  (not (null (resolve-live-target handle))))

(defun live-target-level (handle)
  "On the UI thread read HANDLE's current normalized drive level (0 to 1).
Return NIL unless HANDLE owns the knob. Reading never advances a glide."
  (let ((app (resolve-live-target handle)))
    (when (and app (rassoc handle (live-drivers (preview app))))
      (live-handle-level handle))))

(defun invalidate-driven-knobs (app)
  (shader-view-mark-dirty (preview app))
  (ui-invalidate (controls app))
  (ui-invalidate (board app)))

(defun glide-value (handle now)
  (let* ((port (live-handle-port handle)) (lo (live-port-lo port)) (hi (live-port-hi port))
         (duration (live-handle-duration handle))
         (elapsed (- now (live-handle-started handle)))
         (position
           (if (>= elapsed duration)
               (progn (setf (live-handle-duration handle) 0) (live-handle-to handle))
               (let* ((f (/ (float (max 0 elapsed) 1f0) duration))
                      (x (+ (live-handle-from handle)
                            (* (live-handle-delta handle) f f (- 3f0 (* 2f0 f))))))
                 (if (live-port-hue-p port)
                     (cond ((minusp x) (+ x 1f0)) ((> x 1f0) (- x 1f0)) (t x))
                     (clamp-to x 0f0 1f0))))))
    (setf (live-handle-level handle) position
          (live-handle-value handle)
          (cond ((>= position 1f0) hi) ((<= position 0f0) lo)
                (t (+ lo (* position (- hi lo))))))))

(defun advance-live-targets (app now)
  (let ((view (preview app)))
    (loop for (nil . handle) in (live-drivers view)
          when (plusp (live-handle-duration handle)) do (glide-value handle now))
    (sync-glide-state view)
    (invalidate-driven-knobs app)))

(defun drive-live-target (handle normalized &key (glide-ms 250))
  "On the UI thread drive HANDLE to NORMALIZED (0 to 1) over GLIDE-MS (0 to 3000).
The first drive claims the knob until release. Hue takes the shorter path.
Return T on success or NIL and an explanation for stale, busy or invalid input."
  (let ((app (resolve-live-target handle)))
    (unless app (return-from drive-live-target (values nil "Afterimage target changed or closed. Choose it again.")))
    (unless (and (typep normalized '(real 0 1)) (typep glide-ms '(real 0 3000)))
      (return-from drive-live-target (values nil "Use a value from 0 to 1 and a glide from 0 to 3000 ms.")))
    (let* ((view (preview app)) (port (live-handle-port handle)) (id (live-port-id port))
           (driver (cdr (assoc id (live-drivers view)))) (now (get-internal-real-time)))
      (when (and driver (not (eq driver handle)))
        (return-from drive-live-target (values nil "This Afterimage knob is already driven. Stop its owner first.")))
      (when (and driver (plusp (live-handle-duration driver))) (glide-value driver now))
      (let* ((m (find id (links view) :key #'mapping-id))
             (value (current-value view m)) (lo (mapping-lo m))
             (from (if driver (live-handle-level driver)
                       (clamp-to (/ (- value lo) (- (mapping-hi m) lo)) 0f0 1f0)))
             (to (float normalized 1f0)) (delta (- to from)))
        (when (live-port-hue-p port)
          (cond ((> delta .5f0) (decf delta 1f0)) ((< delta -.5f0) (incf delta 1f0))))
        (unless driver (push (cons id handle) (live-drivers view)))
        (setf (live-handle-value handle) value (live-handle-level handle) from
              (live-handle-started handle) now
              (live-handle-from handle) from (live-handle-to handle) to
              (live-handle-delta handle) delta
              (live-handle-duration handle)
              (if (zerop delta) 0 (round (* internal-time-units-per-second glide-ms) 1000)))
        (when (zerop (live-handle-duration handle)) (glide-value handle now))
        (sync-glide-state view)
        (unless driver (sync-drive-label app))
        (invalidate-driven-knobs app)
        t))))

(defun release-live-target (handle)
  "Release this UI-thread drive and restore the current patch value. Return T only for its owner."
  (let ((app (resolve-live-target handle)))
    (when app
      (let* ((view (preview app)) (entry (rassoc handle (live-drivers view))))
        (when entry
          (setf (live-drivers view) (delete entry (live-drivers view))
                (live-handle-duration handle) 0)
          (sync-glide-state view)
          (sync-drive-label app)
          (invalidate-driven-knobs app)
          t)))))

(defun show-live-knob (app port)
  (let* ((root (ui-app-root app)) (b (board app)) (id (live-port-picture port))
         (knob (live-port-id port)))
    ;; CHOOSE-PICTURE refuses to replace a dirty editor. Switching to
    ;; Cables on the same picture leaves both source buffers untouched.
    (choose-picture app id)
    (setf (selected-id b) id (marked b) nil)
    (inspect-tile b)
    (switch-tab app 3)
    (browse-library app :controls)
    (let ((picker (ui-find-node root :live-target)))
      (when picker (setf (ui-value picker) knob)))
    (sync-drive-label app)
    (message-line app (format nil "~A | A marked Live meter shows a drive. Stop in Conductor to restore patch control."
                              (live-port-label port)))
    (when (and (plusp (ui-w root)) (plusp (ui-h root)))
      (generix.ui::ensure-layout root (ui-w root) (ui-h root))
      (let* ((stack (controls app)) (scroll (ui-parent stack))
             (meter (ui-find-node stack (list :live-meter knob))))
        (when meter
          (ui-scroll-to scroll :y (- (ui-y meter) (ui-y stack) (floor (ui-h scroll) 3))))))))

(defun reveal-live-target (handle)
  "On the UI thread focus HANDLE's window and show its controls without discarding an editor draft.
Return T on success or NIL and an explanation if the target or editor is unavailable."
  (multiple-value-bind (app window) (resolve-live-target handle)
    (handler-case
        (cond ((not (and app (session:reveal-window window) (eq app (resolve-live-target handle))))
               (values nil "Afterimage target is no longer available. Choose it again."))
              (t (show-live-knob app (live-handle-port handle)) t))
      (error (e)
        (when (and app (not (closed-p app))) (message-line app (princ-to-string e)))
        (values nil (princ-to-string e))))))
