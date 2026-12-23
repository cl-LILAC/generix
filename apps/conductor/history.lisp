;;;; Run history belongs to one open board. Keep sequence numbers across
;;;; clears so a delayed notification can never select a different event.
(in-package #:generix.conductor)

(defconstant +max-runs+ 12)

(defun run-label (run &optional compact)
  (let ((sample (run-sample run)))
    (multiple-value-bind (s m h) (decode-universal-time (run-time run))
      (format nil "#~D  ~2,'0D:~2,'0D:~2,'0D  ~A" (run-number run) h m s
              (cond ((build-result-p sample) (result-label sample))
                    ((observation-p sample)
                     (if compact (short-name (observation-name sample) 17) (event-summary sample)))
                    ((eq :other sample) "Other pin")
                    (t (color-text sample)))))))

(defun run-heading (run)
  (let ((sample (run-sample run)))
    (cond ((build-result-p sample)
           (format nil "~A   ~A~@[   Exit ~D~]~@[   ~D ms~]"
                   (build-result-project sample) (result-label sample)
                   (build-result-exit-code sample) (build-result-elapsed-ms sample)))
          ((observation-p sample) (event-summary sample))
          (t "Shelf pin"))))

(defun run-lines (run)
  (let ((sample (run-sample run)))
    (if (build-result-p sample)
        (let ((lines (build-result-lines sample)))
          (if (plusp (length lines)) lines #("No output captured.")))
        (let ((entries nil))
          (dolist (r (reverse (run-records run)))
            (let ((node (reading-node r)))
              (push (format nil "~A    ~A" (title node) (reading-label r)) entries)
              (when (and (module-node-p node) (reading-subrun r))
                (let ((data (part-param node)))
                  (dolist (sr (reverse (run-records (reading-subrun r))))
                    (push (format nil "  ~A / ~A    ~A" (title node)
                                  (interior-title (reading-node sr)
                                                  (subpatch-inputs data) (subpatch-outputs data))
                                  (reading-label sr))
                          entries))))))
          (let ((lines (coerce (nreverse entries) 'vector)))
            (if (observation-p sample)
                (concatenate 'vector (list (event-summary sample nil))
                             (when (observation-detail sample) (list (observation-detail sample)))
                             '("") lines)
                lines))))))

(defclass run-output (ui-node)
  ((number :initform nil :accessor output-number)
   (lines :initform #() :accessor output-lines)
   (line-height :initform 18 :accessor output-height)))

(defmethod ui-measure ((node run-output) w h)
  (declare (ignore h))
  (setf (output-height node) (+ 5 (nth-value 1 (font-metrics :font :mono))))
  (values (max w (+ 24 (loop for line across (output-lines node)
                             maximize (measure-text line :font :mono) into width
                             finally (return (or width 0)))))
          (+ 16 (* (length (output-lines node)) (output-height node)))))

(defmethod ui-render ((node run-output) c theme root)
  (let* ((x (+ 10 (ui-draw-x node root))) (y (+ 8 (ui-draw-y node root)))
         (view (ui-parent node)) (top (ui-draw-y view root)) (bottom (+ top (ui-h view)))
         (lh (output-height node)) (lines (output-lines node)))
    (with-widget-clip (c (ui-draw-x view root) top (ui-w view) (ui-h view))
      (loop for i from (max 0 (floor (- top y) lh)) below (length lines)
            for yy = (+ y (* i lh)) while (< yy bottom) do
              (canvas-draw-text c (aref lines i) x yy (theme-well-fg theme) :font :mono)))))

(defun show-output (app run)
  (let* ((output (widget app :output)) (view (ui-parent output))
         (sample (when run (run-sample run))) (build (build-result-p sample)))
    ;; Keep the scroll position fixed while inspecting an earlier result.
    (unless (eql (output-number output) (and run (run-number run)))
      (setf (output-number output) (and run (run-number run))
            (output-lines output) (if run (run-lines run) #())
            (ui-label-text (widget app :run-title)) (if run (run-heading run) "")
            (ui-label-text (widget app :log-title))
            (cond ((not run) "") ((not build) "Module trace")
                  ((build-result-truncated-p sample) "Build log  /  Output shortened")
                  (t "Build log"))
            (ui-scroll-x view) 0 (ui-scroll-y view) (if build most-positive-fixnum 0))
      (ui-invalidate output :layout t))))

(defun withdraw-notices (run)
  (dolist (id (run-notifications run))
    (generix.notifications:dismiss-notification id)))

(declaim (ftype function resident-log-action))

(defun clear-runs (app)
  (let ((owner (live-owner app)))
    (mapc #'withdraw-notices (recent-runs owner))
    (setf (recent-runs owner) nil (current-run owner) nil))
  (when (tracing-module-p app) (setf (module-view app) nil))
  (setf (recent-runs app) nil (current-run app) nil (reviewing app) nil (showing-runs-p app) nil
        (ui-rows (widget app :run-list)) nil (ui-value (widget app :run-list)) nil)
  (show-output app nil))

(defun remember-run (host run)
  (push run (recent-runs host))
  (when (> (length (recent-runs host)) +max-runs+)
    (let ((old (car (last (recent-runs host)))))
      (withdraw-notices old)
      (setf (recent-runs host) (nbutlast (recent-runs host)))
      (when (typep host 'conductor-app)
        (when (eq (reviewing host) old)
          (when (tracing-module-p host) (setf (module-view host) nil))
          (setf (reviewing host) nil (showing-runs-p host) nil))
        (when (eql (run-number old) (output-number (widget host :output)))
          (show-output host nil))))))

(defun refresh-runs (app)
  (let* ((table (widget app :run-list)) (run (reviewing app))
         (runs (live-recent-runs app)))
    (unless (and (eql (length (ui-rows table)) (length runs))
                 (eql (caar (ui-rows table)) (and (first runs) (run-number (first runs)))))
      (setf (ui-rows table) (loop for r in runs collect (list (run-number r) (run-label r t)))))
    (setf (ui-value table) (and run (run-number run)))
    (show-output app run)))

(defun review-run (app run &key trace)
  (when run
    (when (tracing-module-p app) (setf (module-view app) nil))
    (clear-gesture (board app))
    (setf (reviewing app) run (showing-runs-p app) (not trace) (showing-resident-p app) nil)
    (refresh app)
    (message-line app (format nil "~A   /   ~A" (run-label run)
                              (if (live-armed app) "Still listening. Latest returns to live events."
                                  "Read only. No actions replayed.")))
    (ui-focus (ui-app-root app) (if trace (board app) (widget app :run-list)))))

(defun resume-latest (app)
  (when (tracing-module-p app) (setf (module-view app) nil))
  (setf (reviewing app) nil (showing-runs-p app) nil (showing-resident-p app) nil)
  (refresh app)
  (ui-focus (ui-app-root app) (board app))
  (message-line app (cond ((live-current-run app) (trace-status (live-current-run app) (live-armed app)))
                          ((live-armed app) "Listening for new events.")
                          (t "Stopped. Test a sample or arm the patch."))))

(defun log-action (host number)
  ;; The desktop owns the toast. It may outlive the board, log or session.
  (if (not (typep host 'conductor-app))
      (resident-log-action host number)
      (let ((pointer (sb-ext:make-weak-pointer host)))
        (lambda ()
          (let* ((owner (sb-ext:weak-pointer-value pointer))
                 (s session:*active-session*)
                 (run (and owner (not (closed-p owner)) (sh:available-p s)
                           (find owner (session:session-native-windows s) :key #'win:native-window-app)
                           (find number (live-recent-runs owner) :key #'run-number))))
            (when run (reveal-board owner) (review-run owner run)))))))

(defun notify-event (app record)
  (let* ((run (current-run app)) (event (reading-value record))
         (note (generix.notifications:push-notification
                :app-name "Conductor" :summary (event-summary event)
                :body (format nil "Click to inspect run #~D" (run-number run))
                :timeout-ms 6000 :action-fn (log-action app (run-number run)))))
    (push (generix.notifications:notification-id note) (run-notifications run))))

(defun notify-build (app record)
  (let* ((run (current-run app)) (result (reading-value record))
         (log-p (eq :offer-log (part-op (reading-node record))))
         (note (generix.notifications:push-notification
                :app-name "Conductor"
                :summary (format nil "Build ~A / ~A" (if (passed-p result) "passed" "failed")
                                 (build-result-project result))
                :body (if log-p (format nil "Click to view log for run #~D" (run-number run))
                          (format nil "Run #~D~@[   ~D ms~]" (run-number run) (build-result-elapsed-ms result)))
                :timeout-ms (if log-p 12000 6000)
                :action-fn (when log-p (log-action app (run-number run))))))
    (push (generix.notifications:notification-id note) (run-notifications run))))

(defun runs-pane (app)
  (ui-col :id :runs-pane :visible-p nil :weight 1 :gap 4 :padding 0
    (ui-toolbar
      (ui-btn "Latest" (lambda () (resume-latest app)) :id :back
              :hint "Return to the board and follow new events")
      (ui-btn "Trace on board" (lambda () (review-run app (reviewing app) :trace t)) :id :trace
              :hint "Inspect the selected event without replaying its actions")
      (ui-lbl "" :id :run-title :weight 1 :shrink-p t :font :mono-bold)
      (ui-btn "Clear" (lambda () (clear-runs app) (resume-latest app)) :id :clear-runs
              :hint "Forget these runs and dismiss their notifications"))
    (ui-row :weight 1 :padding 0 :gap 6
      (ui-scroll (make-instance 'ui-table :id :run-list :headers '("Recent runs") :fit-viewport-p t
                                :action (lambda (n)
                                          (review-run app (find (ui-value n) (live-recent-runs app)
                                                                :key #'run-number))))
                 :min-w 215 :weight 0 :well-p t :auto-hide-p t)
      (ui-col :padding 0 :weight 1 :gap 3
        (ui-lbl "" :id :log-title :font :ui-bold :color-role :accent)
        (ui-scroll (make-instance 'run-output :id :output) :well-p t :auto-hide-p t)))))
