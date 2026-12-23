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

(defun port-description (port)
  (list :id (live-port-id port) :label (copy-seq (live-port-label port))
        :min (live-port-lo port) :max (live-port-hi port)))

(defun target-descriptor (window app port &optional ticket)
  (list* :handle (make-live-handle :window (sb-ext:make-weak-pointer window) :port port :ticket ticket)
         :patch (copy-seq (ui-value (patch-name app)))
         :window-id (wm:surface-entry-id (win:window-entry window))
         (port-description port)))

(defun resolve-editor-window (reference)
  (when session:*active-session*
    (let ((window (sb-ext:weak-pointer-value reference)))
      (when (member window (session:session-native-windows session:*active-session*))
        (values (live-editor window) window)))))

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
  (when (live-handle-p handle)
    (multiple-value-bind (app window) (resolve-editor-window (live-handle-window handle))
      (let ((ticket (live-handle-ticket handle)))
        (when (and app (member (live-handle-port handle) (live-ports app))
                   (or (not ticket) (and (slot-exists-p app 'board-ticket)
                                         (eq ticket (board-ticket app)))))
          (values app window))))))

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

;;; A board owns a document copy. Only the editor holds its callback.
;;; Tickets and targets retain neither the window nor its live resources.
(defclass instrument-ticket ()
  ((window :initarg :window :reader ticket-window)))

(defun instrument-support-p ()
  ;; Epoch can overlay an old app class without removing newer functions.
  (let ((classes (list (find-class 'afterimage-app))))
    (and (find-method #'live-ports nil classes nil)
         (find-method #'board-ticket nil classes nil))))

(defparameter *older-instrument-message*
  "Older Afterimage active. For instruments use the desktop's bundled Afterimage in Epoch.")

(defun instrument-library ()
  "List saved patch keys and @-prefixed studio presets without opening or compiling them.
Return NIL and a reason if an older live package disables the editor interface."
  (unless (instrument-support-p)
    (return-from instrument-library (values nil *older-instrument-message*)))
  (append (saved-patch-keys)
          (loop for (name) in *studio-presets* collect (concatenate 'string "@" name))
          (loop for (name) in *picture-presets* collect (concatenate 'string "@" name))
          (list (copy-seq "@Reflections"))))

(defun board-snapshot (name patch layout score)
  (list :name (copy-seq (check-patch-name name))
        :text (encode-patch patch layout score)
        :ports (mapcar #'port-description (exposed-ports patch nil))))

(defun instrument-snapshot (library-key)
  "On the UI thread copy a saved patch or @preset into a portable instrument.
Return :NAME, :TEXT (at most 512 KiB of UTF-8) and :PORTS with :ID, :LABEL,
:MIN and :MAX. No live handle, captured input or source path is stored."
  (unless (instrument-support-p) (error "~A" *older-instrument-message*))
  (let ((name (if (and (stringp library-key) (plusp (length library-key))
                       (char= #\@ (char library-key 0)))
                  (subseq library-key 1) library-key)))
    (check-patch-name name)
    (multiple-value-bind (patch layout score) (deck-document library-key)
      (board-snapshot name patch layout score))))

(defun resolve-instrument-editor (ticket)
  (when (typep ticket 'instrument-ticket)
    (multiple-value-bind (app window) (resolve-editor-window (ticket-window ticket))
      (when (and app (slot-exists-p app 'board-ticket) (eq ticket (board-ticket app)))
        (values app window)))))

(defun instrument-editor-valid-p (ticket)
  "Return T while TICKET still belongs to this session's original instrument document.
Descending into a part keeps the ticket. Closing, loading or detaching retires it."
  (not (null (resolve-instrument-editor ticket))))

(defun instrument-editor-targets (ticket)
  "On the UI thread return fresh live targets for this instrument's exposed knobs.
Return NIL if stale or inside a part. Detaching also invalidates these handles."
  (multiple-value-bind (app window) (resolve-instrument-editor ticket)
    (when (and app (not (parents app)))
      (loop for port in (live-ports app) collect (target-descriptor window app port ticket)))))

(defun instrument-editor-canvas (ticket)
  "Borrow the current top-level preview and its integer frame stamp, or return NIL.
Read the canvas only during this UI call. Never retain, mutate or free it.
Reading neither advances the clock nor renders a frame."
  (let ((app (resolve-instrument-editor ticket)))
    (when (and app (not (parents app)))
      (let* ((view (preview app)) (canvas (shader-view-canvas view)))
        (when (and canvas (not (shader-view-last-error view)))
          (values canvas (frame-stamp view)))))))

(defun reveal-instrument-editor (ticket)
  "On the UI thread show this editor as it is, returning T or NIL and a reason."
  (multiple-value-bind (app window) (resolve-instrument-editor ticket)
    (handler-case
        (if (and app (session:reveal-window window) (eq app (resolve-instrument-editor ticket)))
            t (values nil "That instrument editor is no longer available."))
      (error (e) (values nil (princ-to-string e))))))

(defun unlink-instrument-editor (app)
  (let ((ticket (board-ticket app)) (view (preview app)))
    ;; A separate live control selected in this editor has its own lifetime.
    (setf (live-drivers view)
          (delete ticket (live-drivers view) :key (lambda (cell) (live-handle-ticket (cdr cell))))
          (board-ticket app) nil (board-callback app) nil
          (frame-stamp view) nil
          (shader-view-prefer-tier0-p view) (prefer-tier0-p view (shader-view-shader view)))
    (sync-glide-state view)
    (sync-drive-label app)
    (show-path app)
    (invalidate-driven-knobs app)))

(defun detach-instrument-editor (ticket)
  "On the UI thread release this ticket's drives and board actions, preserving the open draft.
Return T on detach or NIL for a stale ticket."
  (let ((app (resolve-instrument-editor ticket)))
    (when app
      (unlink-instrument-editor app)
      (message-line app "Detached from Conductor. Keep editing here or save a patch.")
      t)))

(defun snapshot-for-board (app)
  (let ((name (check-patch-name (ui-value (patch-name app)))) (b (board app)))
    (finish-parts app)
    ;; A slider change is already live. Don't clear feedback or restart
    ;; the shader just to take a copy. Compile pending source edits once.
    (when (or (glisp-dirty-p app) (not (equal (synced-text b) (editor-text (graph-editor app)))))
      (unless (compile-draft app :before-install
               (lambda (patch score) (encode-patch patch (board-layout b) score)))
        (error "~A" (ui-label-text (notice app)))))
    (board-snapshot name (current-patch app) (board-layout b) (performance app))))

(defun call-board (app ticket apply-p)
  ;; A retained button from an old editor must never address its successor.
  (unless (eq app (resolve-instrument-editor ticket)) (return-from call-board nil))
  (handler-case
      (let ((copy (and apply-p (snapshot-for-board app))))
        (multiple-value-bind (ok why) (funcall (board-callback app) ticket copy)
          (unless ok (error "~A" (or why "The board is no longer available.")))
          (when (and apply-p (eq app (resolve-instrument-editor ticket)))
            (setf (pending-confirmation app) nil)
            (message-line app "Applied to Conductor. Save writes a patch file."))
          t))
    (error (e)
      (when (eq app (resolve-instrument-editor ticket))
        (reveal-instrument-editor ticket)
        (message-line app (princ-to-string e)))
      nil)))

(defun board-actions (app)
  (let ((ticket (board-ticket app)))
    (append
     (unless (parents app)
       (list (ui-lbl "CONDUCTOR" :font :mono-bold :color-role :kw)
             (ui-lbl "Instrument copy" :font :mono-small :weight 1 :shrink-p t)))
     (list (ui-btn "Back to board" (lambda () (call-board app ticket nil)) :id :back-to-board
                   :hint "Show the board and keep this draft open without applying it")
           (ui-btn "Apply to board" (lambda () (call-board app ticket t)) :id :apply-to-board
                   :primary t :hint "Finish inner edits and send the whole instrument to Conductor without saving a file")))))

(defun open-instrument-editor (name text callback)
  "Validate a document copy and open an independent Afterimage editor on the UI thread.
Return an opaque ticket. CALLBACK takes the ticket and either a fresh instrument
snapshot for Apply or NIL for Back. It returns success or NIL and a reason.
Opening never loads a source file, starts media capture or arms the board."
  (unless (instrument-support-p) (error "~A" *older-instrument-message*))
  (check-patch-name name)
  (unless (or (functionp callback)
              (and (symbolp callback) (fboundp callback)
                   (not (macro-function callback)) (not (special-operator-p callback))))
    (error "Supply an instrument editor callback."))
  (unless session:*active-session* (error "Open a desktop session to edit an instrument."))
  (multiple-value-bind (patch layout score) (decode-patch text)
    (let* ((window (or (open-afterimage nil) (error "Could not open an Afterimage editor.")))
           (app (win:native-window-app window))
           (ticket (make-instance 'instrument-ticket :window (sb-ext:make-weak-pointer window))))
      (handler-case
          (progn
            ;; Force a readable preview only for this instance. No thumbnail
            ;; renderer or second animation clock is needed on the board.
            (setf (frame-stamp (preview app)) 0)
            (install-patch app patch :replace-text t :layout layout :score score)
            (set-patch-name app (copy-seq name))
            (setf (board-ticket app) ticket (board-callback app) callback)
            (show-path app)
            (message-line app "Edit this copy, then Apply to board. Save writes a patch file.")
            ticket)
        (error (e)
          (when (win:native-window-live-p window)
            (invoke-command 'close-window-without-parking (win:window-entry window)))
          (error e))))))
