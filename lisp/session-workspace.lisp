(in-package #:generix.session)

;;; Workspace snapshots store descriptive data only. Reopening through the desktop
;;; commands installs the same callbacks, session references and cleanup as a user launch.
(defparameter *workspace-applications*
  '((:listener presentation-listener-app listener-win open-listener)
    (:inspector object-inspector-app inspector-win open-inspector)
    (:settings wm-settings-app settings-win open-settings)
    (:editor lisp-editor-app editor-win open-editor)
    (:shell lisp-shell-app shell-win open-shell)
    (:workbench generix.workbench:workbench-app workbench-win open-workbench)
    (:mission-control generix.side2-ui:mission-control-app side2-win open-side2-mission-control)
    (:documents document-examiner-app nil launch-docs-window)))

(define-setting :auto-save-session boolean nil
  "When non-NIL, automatically snapshot native windows to ~/.local/state/generix/session.sexp on clean session shutdown.")

(defun workspace-session-path ()
  (merge-pathnames ".local/state/generix/session.sexp" (user-homedir-pathname)))

(defun session-excluded-window-p (win)
  "Return T when native window WIN must never be persisted to session.sexp (e.g. Passwords vault)."
  (when (and win (native-window-live-p win))
    (let ((entry (window-entry win))
          (app (native-window-app win)))
      (or (string-equal "passwords" (or (surface-entry-app-id entry) ""))
          (and app (search "PASSWORDS-APP" (symbol-name (class-name (class-of app)))))))))

(defun window-application-spec (win)
  (unless (session-excluded-window-p win)
    (find-if (lambda (spec) (typep (native-window-app win) (second spec))) *workspace-applications*)))

(defun file-buffer-state (buffers selected)
  (flet ((file (buf) (when (and buf (buffer-pathname buf))
                       (namestring (uiop:ensure-absolute-pathname (buffer-pathname buf) *default-pathname-defaults*)))))
    (list :files (loop for buf in (reverse buffers) for path = (file buf) when path collect path)
          :selected (file selected))))

(defun workspace-window-record (win spec)
  (let ((app (native-window-app win)) (entry (window-entry win)))
    (list* (first spec) :activity (window-activity win)
           :geometry (when (surface-entry-floating-p entry)
                       (list (surface-entry-float-x entry) (surface-entry-float-y entry)
                             (surface-entry-float-width entry) (surface-entry-float-height entry)))
           (typecase app
             (lisp-editor-app (file-buffer-state (editor-buffers app) (editor-current-buffer app)))
             (generix.workbench:workbench-app
              (let* ((ws (generix.ui:ui-widget app :workspace-split))
                     (split (when (and ws (not (generix.ui:split-collapsed-p ws)))
                              (generix.ui:ui-split-orientation ws))))
                (append (file-buffer-state (generix.workbench::documents app)
                                           (generix.workbench:code-buffer (generix.workbench:workbench-code app)))
                        (list :mode (generix.workbench:workbench-mode app)
                              :drawer (not (null (generix.workbench:drawer-open-p app)))
                              :split split))))
             (lisp-shell-app (list :cwd (shell-app-cwd app)))))))

(defun workspace-native-windows (engine)
  ;; The surface table also includes peers created directly with LAUNCH-APPLICATION.
  (loop for entry in (engine-list-all-active-surfaces engine)
        for win = (surface-entry-peer entry)
        when (and (native-window-live-p win) (window-application-spec win)) collect win))

(defun save-workspace-session (&key (session *active-session*) (path (workspace-session-path)))
  "Atomically save workspace membership, layout, file-backed buffers and shell directories."
  (let* ((target (uiop:ensure-absolute-pathname path *default-pathname-defaults*))
         (snapshot (list :version 1
                         :activities (loop for a in (list-activities :session session)
                                           collect (list (activity-name a) (activity-layout a)))
                         :active (engine-active-activity (session-engine session))
                         :windows (loop for win in (workspace-native-windows (session-engine session))
                                        collect (workspace-window-record win (window-application-spec win))))))
    (ensure-directories-exist target)
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname target)
                               :direction :output :prefix ".workspace-")
      (with-standard-io-syntax
        (write snapshot :stream out :readably nil :pretty t :escape t)
        (terpri out))
      (close out)
      (uiop:rename-file-overwriting-target tmp target))
    target))

(defun valid-workspace-record-p (record activities)
  (destructuring-bind (kind &key activity geometry files selected cwd mode drawer split) record
    (and (assoc kind *workspace-applications*) (assoc activity activities)
         (or (null geometry)
             (destructuring-bind (x y w h) geometry
               (and (typep x 'fixnum) (typep y 'fixnum)
                    (typep w '(integer 1 #xffffffff)) (typep h '(integer 1 #xffffffff)))))
         (if (eq kind :shell) (stringp cwd) (null cwd))
         (if (eq kind :workbench)
             (and (or (null mode) (keywordp mode))
                  (typep drawer 'boolean)
                  (member split '(nil :horizontal :vertical)))
             (not (or mode drawer split)))
         (if (member kind '(:workbench :editor))
             (and (listp files) (every #'stringp files)
                  (or (null selected) (member selected files :test #'equal)))
             (not (or files selected))))))

(defun read-workspace-snapshot (path)
  (with-open-file (in path :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*readtable* (copy-readtable nil)) (eof (gensym)))
        ;; The wire format needs only lists, keywords, strings and integers.
        (set-macro-character #\# (lambda (stream char) (declare (ignore stream char))
                                   (error "Unexpected reader dispatch in workspace snapshot.")) t)
        (let ((snapshot (read in t)))
          (destructuring-bind (&key version activities active windows) snapshot
            (unless (and (eql version 1) (eq eof (read in nil eof))
                         (every (lambda (a)
                                  (destructuring-bind (name layout) a
                                    (and (keywordp name) (or (typep layout 'generix.tier1::activity-layout-mode)
                                                             (member layout '(:tiled :master-stack :monocle))))))
                                activities)
                         (consp activities) (assoc active activities)
                         (= (length activities) (length (remove-duplicates activities :key #'first)))
                         (every (lambda (record) (valid-workspace-record-p record activities)) windows))
              (error "Invalid or unsupported workspace snapshot ~A." path)))
          snapshot)))))

(defun restore-window-content (win options)
  (let ((app (native-window-app win))
        (files (getf options :files))
        (selected (getf options :selected)))
    (typecase app
      (lisp-editor-app
       (let ((scratch (find nil (editor-buffers app) :key #'buffer-pathname)))
         (dolist (path files) (editor-open-file app path))
         (cond (selected (editor-open-file app selected))
               (scratch (setf (editor-current-buffer app) scratch)))))
      (generix.workbench:workbench-app
       (let ((scratch (find nil (generix.workbench::documents app) :key #'buffer-pathname))
             (mode (getf options :mode))
             (has-drawer-p (member :drawer options))
             (drawer (getf options :drawer))
             (has-split-p (member :split options))
             (split (getf options :split)))
         (dolist (path files)
           (if (uiop:file-exists-p path) (generix.workbench::open-document app path)
               (warn "Workbench file is missing: ~A" path)))
         (cond ((and selected (uiop:file-exists-p selected)) (generix.workbench::open-document app selected))
               (scratch (generix.workbench::select-buffer app scratch)))
         (when (and mode (generix.workbench::find-workbench-mode mode))
           (generix.workbench:select-mode app mode))
         (when has-drawer-p
           (unless (eq (not (null drawer)) (generix.workbench:drawer-open-p app))
             (generix.workbench:toggle-drawer app)))
         (when has-split-p
           (let ((ws (generix.ui:ui-widget app :workspace-split)))
             (when ws
               (setf (generix.ui:split-collapsed-p ws) (null split))
               (when (member split '(:horizontal :vertical))
                 (setf (generix.ui:ui-split-orientation ws) split)))))))
      (lisp-shell-app
       (let ((cwd (getf options :cwd)))
         (if (uiop:directory-exists-p cwd) (setf (shell-app-cwd app) cwd)
             (warn "Shell directory is missing: ~A" cwd)))))))

(defun reopen-workspace-window (session spec)
  (let* ((slot (third spec)) (previous (and slot (slot-value session slot))))
    ;; Multiple instances can have been opened via LAUNCH-APPLICATION.
    (when slot (setf (slot-value session slot) nil))
    (unwind-protect (invoke-command (fourth spec) nil)
      (when (and slot (null (slot-value session slot))) (setf (slot-value session slot) previous)))))

(defun restore-workspace-session (&key (session *active-session*) (path (workspace-session-path)))
  "Restore a versioned workspace, reopening files from disk and replacing the set
of managed native applications. Foreign clients stay connected. Return SESSION."
  (destructuring-bind (&key version activities active windows) (read-workspace-snapshot path)
    (declare (ignore version))
    (let* ((*active-session* session) (*window-mapped-hook* nil)
           (engine (session-engine session))
           (existing (workspace-native-windows engine))
           (others (- (length (engine-list-all-active-surfaces engine :include-parked t)) (length existing)))
           (reusable (loop for record in windows
                           for spec = (assoc (first record) *workspace-applications*)
                           for win = (find spec existing :key #'window-application-spec)
                           when win do (setf existing (remove win existing))
                           collect win)))
      (when (> (+ others (length windows)) generix.tier1::+max-managed-surfaces+)
        (error "Insufficient surface slots for this workspace."))
      (generix.tier1::restore-activity-layouts engine activities active)
      (dolist (obsolete existing) (invoke-command 'close-window (window-entry obsolete)))
      (loop for record in windows for previous in reusable do
        (let* ((spec (assoc (first record) *workspace-applications*))
               (options (rest record))
               (win (or previous (reopen-workspace-window session spec)))
               (sid (surface-entry-id (window-entry win)))
               (geometry (getf options :geometry)))
          (pushnew win (session-native-windows session))
          (when (third spec) (setf (slot-value session (third spec)) win))
          (engine-move-surface-to-activity engine sid (getf options :activity))
          (if geometry
              (destructuring-bind (x y w h) geometry
                (engine-set-floating engine sid t :x x :y y :width w :height h))
              (engine-set-floating engine sid nil))
          (restore-window-content win options)))
      (invoke-command 'switch-activity active)
      session)))

;;; ---------------------------------------------------------------------------
;;; Thread-Safe Main-Loop Eval Mailbox & Idle-Aware Session Step
;;; ---------------------------------------------------------------------------

(defun %session-enqueue-eval (session form)
  "Enqueue FORM for race-free execution on the desktop main thread and wait for its result."
  (let ((req (make-%eval-request :form form))
        (lock (%session-eval-lock session))
        (cond (%session-eval-cond session)))
    (sb-thread:with-mutex (lock)
      (setf (%session-eval-queue session)
            (nconc (%session-eval-queue session) (list req))))
    ;; Interrupt an idle wlroots backend-wait-events immediately so remote MCP/REPL
    ;; calls don't wait up to ~150ms for the next idle poll cycle.
    (let ((backend (session-backend session)))
      (when (and (typep backend 'c-hal-backend)
                 (sb-sys:find-foreign-symbol-address "hal_wake"))
        (ignore-errors (hal-wake backend))))
    (loop until (or (%eval-request-done-p req)
                    (not (session-running-p session)))
          do (unwind-protect
                  (when (sb-thread:grab-mutex lock :timeout 0.05)
                    (when (and (not (%eval-request-done-p req))
                               (session-running-p session))
                      ;; SBCL condition-wait with :timeout returns NIL without holding LOCK;
                      ;; release only when still owned so unwinding never signals.
                      (sb-thread:condition-wait cond lock :timeout 0.05)))
               (when (sb-thread:holding-mutex-p lock)
                 (sb-thread:release-mutex lock))))
    (values (%eval-request-values req) (%eval-request-error-string req))))

(defun %session-drain-eval-queue (session)
  "Execute any pending REPL forms on the desktop main thread."
  (let ((pending nil))
    (sb-thread:with-mutex ((%session-eval-lock session))
      (setf pending (%session-eval-queue session)
            (%session-eval-queue session) nil))
    (when pending
      (let ((*active-session* session))
        (dolist (req pending)
          (handler-case
              (let ((vals (with-bounded-interactive-evaluation
                            (multiple-value-list (eval (%eval-request-form req))))))
                (setf (%eval-request-values req) vals)
                (%mark-all-native-dirty session)
                (when (session-hud session)
                  (setf (hud-dirty-p (session-hud session)) t)))
            (error (c)
              (setf (%eval-request-error-string req) (princ-to-string c))))))
      (sb-thread:with-mutex ((%session-eval-lock session))
        (dolist (req pending)
          (setf (%eval-request-done-p req) t))
        (sb-thread:condition-broadcast (%session-eval-cond session))))))

(defvar *panel-pollers* nil "Compatibility callbacks taking a Front Panel and monotonic ticks.")
(defvar *session-step-pollers* nil "Named callbacks invoked with the session before rendering.")
(defvar *session-high-rate-hooks* nil "Named zero-alloc predicates returning T when 60 Hz event-loop polling is needed.")

(defun unregister-session-poller (name)
  (setf *session-step-pollers* (remove name *session-step-pollers* :key #'car)))

(defun register-session-poller (name fn)
  "Install or replace NAME. FN receives the desktop session once per step."
  (check-type fn (or function symbol))
  (unregister-session-poller name)
  (push (cons name fn) *session-step-pollers*)
  name)

(defun unregister-session-high-rate-hook (name)
  (setf *session-high-rate-hooks* (remove name *session-high-rate-hooks* :key #'car)))

(defun register-session-high-rate-hook (name fn)
  "Install or replace NAME. Zero-alloc predicate FN returns T while active 60 Hz polling is needed."
  (check-type fn (or function symbol))
  (unregister-session-high-rate-hook name)
  (push (cons name fn) *session-high-rate-hooks*)
  name)

(defun session-high-rate-active-p (session)
  (declare (optimize (speed 3) (safety 1)))
  (let ((hooks *session-high-rate-hooks*))
    (when hooks
      (dolist (entry hooks nil)
        (when (funcall (cdr entry) session)
          (return t))))))

(defun poll-session-widgets (session)
  (let ((panel (session-front-panel session)))
    (when (and panel
               (or (not (session-minimal-p session))
                   (%session-minimal-top-strip-visible-p session)))
      (let* ((now (get-internal-real-time))
             (fast-p (or (session-high-rate-active-p session)
                         (generix.bar-widgets::now-playing-active-p)))
             (interval (if fast-p
                           (floor internal-time-units-per-second 10)
                           (* 4 internal-time-units-per-second)))
             (next (next-widget-poll session)))
        (cond
          ((zerop next)
           ;; Defer first background telemetry poll past startup / short warmup bursts.
           (setf (next-widget-poll session) (+ now interval)))
          ((>= now next)
           (setf (next-widget-poll session) (+ now interval))
           (generix.bar-widgets::poll-widgets panel now))
          ((and fast-p
                (< next (ash most-positive-fixnum -1))
                (> (- next now) interval))
           ;; Wake promptly when playback or high-rate activity starts while idle.
           (setf (next-widget-poll session) (+ now interval))))))))

;; Transfer the standalone panel registration to the pre-render session phase.
(setf *panel-pollers* (remove 'generix.bar-widgets::poll-widgets *panel-pollers*))
(register-session-poller :bar-widgets 'poll-session-widgets)

;;; ---------------------------------------------------------------------------
;;; Screensaver timing, input ownership and per-output surfaces
;;; ---------------------------------------------------------------------------

(defvar *screensaver-renderer* nil
  "Optional function of elapsed milliseconds returning a GLisp program, time in
seconds, CPU uniform alist and GPU bindings for the current screensaver.")

(defstruct saver
  (start (get-internal-real-time) :type fixnum)
  (next-frame 0 :type fixnum)
  (generation -1 :type fixnum)
  (edge 1280 :type fixnum)
  (fast-frames 0 :type fixnum)
  (outputs nil :type list))

(defun session-screensaver-active-p (session)
  "True while SESSION is showing a dismissible screensaver."
  (not (null (session-screensaver session))))

(defun limit-session-wait (session milliseconds)
  "Let a poller shorten the upcoming event wait for SESSION to at most MILLISECONDS."
  (setf (session-wait-limit session) (min milliseconds (session-wait-limit session))))

(defun %schedule-screensaver-frame (session)
  (let ((remaining (- (saver-next-frame (session-screensaver session)) (get-internal-real-time))))
    (limit-session-wait session (max 0 (ceiling (* remaining 1000) internal-time-units-per-second)))))

(defun %stop-screensaver (session &key shutdown)
  (let ((saver (session-screensaver session))
        (eng (session-engine session)))
    (when saver
      (setf (session-screensaver session) nil
            (session-last-input session) (get-internal-real-time))
      (remf (engine-ext eng) :screensaver-textures)
      (%free-output-backing-list (session-backend session) (saver-outputs saver))
      (unless shutdown
        (%set-cursor-shape-cached session +hal-cursor-default+)
        (sync-input-grab session)
        (engine-mark-dirty eng)))))

(defun %screensaver-input (session kind a c d)
  ;; Ignore the release of the button or Return key that launched the preview.
  (unless (or (and (eq kind :key) (/= d +hal-key-pressed+))
              (and (eq kind :pointer-button) (zerop d)))
    (case kind
      (:key (setf (session-wake-key session) a))
      (:pointer-button (setf (session-wake-button session) c)))
    (%stop-screensaver session)))

(defun %start-screensaver (session)
  (let ((eng (session-engine session)))
    (when (and *screensaver-renderer* (eq :workspace (session-workspace-mode session))
               (not (session-screensaver session)) (not (engine-locked-p eng))
               (not (quit-confirmation-p session)))
      (%disarm-key-repeat session)
      (cancel-ui-capture session)
      (%end-window-drag session)
      (setf (swipe-active-p session) nil
            (session-screensaver session) (make-saver)
            (getf (engine-ext eng) :screensaver-textures)
            (make-array (length (engine-output-lock-textures eng))
                        :element-type '(unsigned-byte 64) :initial-element +hal-handle-null+))
      (sync-input-grab session)
      (%set-cursor-shape-cached session +hal-cursor-hidden+)
      (engine-mark-dirty eng)
      t)))

(define-command start-screensaver ((ignored presentation-object)) ()
  "Start the selected screensaver now. Move the pointer or press a key to return."
  (declare (ignore ignored))
  (when *active-session* (%start-screensaver *active-session*)))

(defun %pace-saver (saver now cost)
  ;; Reduce work promptly, recover only after a sustained run of cheap frames.
  ;; A slower cadence also leaves time for input on software-only machines.
  (let ((budget (round internal-time-units-per-second 30)))
    (cond ((> cost budget)
           (setf (saver-edge saver) (max 320 (floor (saver-edge saver) 2))
                 (saver-fast-frames saver) 0))
          ((< cost (floor budget 3))
           (when (>= (incf (saver-fast-frames saver)) 60)
             (setf (saver-edge saver) (min 1920 (+ 320 (saver-edge saver)))
                   (saver-fast-frames saver) 0)))
          (t (setf (saver-fast-frames saver) 0)))
    (setf (saver-next-frame saver) (+ now (max budget (+ cost (floor budget 2)))))))

(defun %draw-saver-outputs (session saver now resize)
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (textures (getf (engine-ext eng) :screensaver-textures))
         (edge (saver-edge saver))
         (elapsed (floor (* 1000 (- now (saver-start saver))) internal-time-units-per-second)))
    (when resize
      (%free-output-backing-list backend (saver-outputs saver))
      (setf (saver-outputs saver) nil
            (saver-generation saver) (engine-output-generation eng))
      (fill textures +hal-handle-null+))
    (multiple-value-bind (shader seconds cpu gpu) (funcall *screensaver-renderer* elapsed)
      (dotimes (i (engine-output-count eng))
        (let ((out (svref (engine-outputs eng) i)))
          (when (output-entry-active-p out)
            (let* ((id (output-entry-id out))
                   (ob (or (%find-output-backing (saver-outputs saver) id)
                           (let ((new (make-output-backing :output-id id)))
                             (push new (saver-outputs saver))
                             new)))
                   (w (output-entry-width out)) (h (output-entry-height out))
                   (divisor (max edge w h))
                   (rw (max 1 (round (* edge w) divisor)))
                   (rh (max 1 (round (* edge h) divisor)))
                   (changed (or (/= rw (ob-logical-w ob)) (/= rh (ob-logical-h ob)))))
              (%draw-output-shader session backend ob shader rw rh 1.0f0 seconds cpu gpu changed
                                   :cpu-limit (max 96 (floor edge 6)))
              (when (= (ob-texture ob) +hal-handle-null+)
                (error "Could not create screensaver texture."))
              (setf (ob-logical-w ob) rw (ob-logical-h ob) rh
                    (aref textures i) (ob-texture ob)))))))
    (%pace-saver saver now (- (get-internal-real-time) now))
    (engine-mark-dirty eng)))

(defun %step-screensaver (session)
  ;; Decide only after draining input, so a queued keystroke wins a timeout race.
  (let ((eng (session-engine session)))
    (unless (session-screensaver session)
      (let ((minutes (setting-value :screensaver-minutes)))
        (unless (and (plusp minutes) *screensaver-renderer*
                     (>= (- (get-internal-real-time) (session-last-input session))
                         (* minutes 60 internal-time-units-per-second))
                     (zerop (engine-fullscreen-surface-id eng))
                     (not (%modal-input-p session))
                     (not (capture-window session)) (not (%session-drag-mode session))
                     (not (%session-repeat-active-p session))
                     (%start-screensaver session))
          (return-from %step-screensaver nil))))
    (when (or (engine-locked-p eng) (null *screensaver-renderer*))
      (return-from %step-screensaver (%stop-screensaver session)))
    (let* ((saver (session-screensaver session))
           (now (get-internal-real-time))
           (resize (/= (saver-generation saver) (engine-output-generation eng))))
      (when (or resize (>= now (saver-next-frame saver)))
        (handler-case
            (%draw-saver-outputs session saver now resize)
          (error (condition)
            (%stop-screensaver session)
            (record-compositor-incident session condition)))))))

;;; ---------------------------------------------------------------------------
;;; Animated desktop background
;;; ---------------------------------------------------------------------------

(defun poll-backdrop-shader (session)
  "Advance animated CL->GLSL desktop backdrop shaders at ~30 Hz.
Strictly 0 B allocated when :BACKDROP-SHADER is NIL, static, paused, locked, minimal, or between ticks."
  (declare (optimize (speed 3) (safety 1)))
  (when (and session (not (session-minimal-p session)) *shader-backdrop-animate-p*)
    (let ((sh-name (setting-value :backdrop-shader)))
      (when sh-name
        (let ((sh (gx.shader:find-shader sh-name)))
          (when (and sh (gx.shader:shader-animated-p sh))
            (let ((eng (session-engine session)))
              (when (and eng (not (engine-locked-p eng)) (not (session-screensaver session)))
                (let ((now (get-internal-real-time))
                      (next (%session-backdrop-shader-next-tick session)))
                  (when (or (zerop next) (>= now next))
                    (let ((step (max 1 (floor internal-time-units-per-second 30)))
                          (t0 (%session-backdrop-shader-t0 session)))
                      (when (zerop t0)
                        (setf t0 now
                              (%session-backdrop-shader-t0 session) now))
                      (setf (%session-backdrop-shader-next-tick session) (+ now step)
                            (%session-backdrop-shader-time session)
                            (/ (float (- now t0) 1.0f0)
                               (float internal-time-units-per-second 1.0f0))
                            (%session-backdrop-shader-dirty-p session) t)
                      (engine-mark-dirty eng)
                      t)))))))))))

(register-session-poller :backdrop-shader 'poll-backdrop-shader)

(defmethod front-panel-dirty-p :before ((panel front-panel-state))
  ;; The pre-render getter also invokes compatibility methods from other apps.
  (when *panel-pollers*
    (let ((ticks (get-internal-real-time)))
      (dolist (poller *panel-pollers*) (funcall poller panel ticks)))))

(defun poll-session (session)
  (let ((*active-session* session) (fp (session-front-panel session)))
    (dolist (poller *session-step-pollers*) (funcall (cdr poller) session))
    (when fp (front-panel-dirty-p fp))))

;;; ---------------------------------------------------------------------------
;;; Live TCP REPL / SLIME-Ready Server (Dispatches via Main-Loop Eval Mailbox)
;;; ---------------------------------------------------------------------------

(defun %try-start-swank (port)
  (let ((swank-pkg (find-package :swank)))
    (when swank-pkg
      (let ((fn (find-symbol "CREATE-SERVER" swank-pkg)))
        (when (and fn (fboundp fn))
          (funcall fn :port port :dont-close t)
          (return-from %try-start-swank :swank)))))
  nil)

(defun %start-repl-server (session port)
  (or (%try-start-swank port)
      (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
        (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
        (handler-case
            (progn (sb-bsd-sockets:socket-bind sock #(127 0 0 1) port)
                   (sb-bsd-sockets:socket-listen sock 4))
          (sb-bsd-sockets:socket-error (c)
            (sb-bsd-sockets:socket-close sock)
            (error c)))
        (setf (session-repl-socket session) sock)
        (setf (session-repl-thread session)
              (sb-thread:make-thread
               (lambda ()
                 (loop while (session-running-p session) do
                   (let ((client (handler-case (sb-bsd-sockets:socket-accept sock)
                                   (error () (return)))))
                     (handler-case
                         (let ((stream (sb-bsd-sockets:socket-make-stream
                                        client :input t :output t :buffering :line)))
                           (unwind-protect
                                (progn
                                  (format stream ";; generix live SBCL REPL (127.0.0.1:~D) — main-thread mailbox active~%" port)
                                  (loop while (session-running-p session) do
                                    (format stream "GENERIX> ")
                                    (finish-output stream)
                                    (multiple-value-bind (form read-err)
                                        (handler-case
                                            (let ((*read-eval* nil))
                                              (values (read stream nil :eof) nil))
                                          (end-of-file () (values :eof nil))
                                          (stream-error () (values :eof nil))
                                          (error (c)
                                            (ignore-errors (read-line stream nil))
                                            (values :read-error (princ-to-string c))))
                                      (cond
                                        ((eq form :eof) (return))
                                        ((eq form :read-error)
                                         (format stream ";; READ ERROR: ~A~%" read-err))
                                        (t
                                         (multiple-value-bind (vals err-str)
                                             (%session-enqueue-eval session form)
                                           (if err-str
                                               (format stream ";; ERROR: ~A~%" err-str)
                                               (let ((*print-circle* t) (*print-level* 8) (*print-length* 64))
                                                 (format stream "~{~S~^~%~}~%" vals)))))))))
                             (ignore-errors (close stream))
                             (ignore-errors (sb-bsd-sockets:socket-close client))))
                       (error () (ignore-errors (sb-bsd-sockets:socket-close client)))))))
               :name "generix-repl"))
        :tcp-repl)))

(defun session-start-repl-server (session &key (port 4005))
  (handler-case (%start-repl-server session port)
    (sb-bsd-sockets:socket-error (c)
      (format *error-output* "~&[generix] REPL on port ~D unavailable: ~A~%" port c)
      (push-notification :app-name "Generix" :summary "REPL unavailable"
                         :body (format nil "Port ~D: ~A" port c))
      nil)))
