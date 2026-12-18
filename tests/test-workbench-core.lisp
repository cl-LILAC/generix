(require :asdf)
(require :sb-posix)
(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.workbench-core-test
  (:use #:cl)
  (:local-nicknames (#:ev #:generix.workbench-eval) (#:tour #:generix.workbench-tour)
                    (#:ed #:generix.editor) (#:w #:generix.worker)))
(in-package #:generix.workbench-core-test)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *identity* (list :live))
(defvar *cleanup* nil)

(defmacro check (label &body body)
  `(handler-case
       (if (progn ,@body)
           (progn (incf *passed*) (format t "~&[PASS] ~A~%" ,label))
           (error "Assertion returned NIL"))
     (error (c) (incf *failed*) (format t "~&[FAIL] ~A ~A~%" ,label c))))

(defun until (fn &optional (seconds 5))
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop for value = (funcall fn) when value return value
          when (> (get-internal-real-time) deadline) do (error "Timed out")
          do (sleep .005))))

(defun await-state (job state &optional (generation 0))
  (until (lambda ()
           (let ((model (ev:job-snapshot job)))
             (cond ((and (eq state (getf model :state))
                         (>= (getf model :generation) generation)) model)
                   ((not (member (getf model :state) '(:running :stopped)))
                    (error "Expected ~S, got ~S / ~S" state (getf model :state)
                           (getf model :value))))))))

(defun row-for (snapshot key value)
  (or (find value (getf (getf snapshot :stop) :restarts) :test #'equal
            :key (lambda (row) (getf row key)))
      (error "Missing restart ~S = ~S" key value)))

(defun choose (job snapshot row &optional input)
  (ev:resume-job job (getf snapshot :id) (getf snapshot :generation) (getf row :index) input))

(defun result (job) (getf (await-state job :ok) :value))

(defun editor-tests ()
  (let* ((app (make-instance 'ed:lisp-editor-app))
         (buf (ed:editor-current-buffer app))
         (source "(list
  :abc)"))
    (ed:buffer-replace-text buf source)
    (check "Legacy editor and embedded document share cursor, form, and scanner"
      (and (equal (multiple-value-list (ed:buffer-matching-paren buf)) '(1 6))
           (equal (multiple-value-list (ed:buffer-form-at-point buf)) (list source 0 1))
           (ed:buffer-syntax-spans buf 0)
           (ed:buffer-move buf :goto-bottom :insert-p t)
           (= 1 (ed:buffer-cursor-line (ed:editor-current-buffer app)))))
    (let ((before (ed:buffer-revision buf)))
      (ed:buffer-insert-text buf "1
2")
      (check "Multiline edit undoes once; revision advances through undo"
        (and (> (ed:buffer-revision buf) before) (ed:buffer-undo buf)
             (string= (ed:buffer-text buf) source)
             (> (ed:buffer-revision buf) (1+ before)))))
    (ed:buffer-replace-text buf "(list 1) nil #| ignore (this) |# (list 2)")
    (setf (ed:buffer-cursor-col buf) 10)
    (check "Eval Form selects a literal between adjacent forms"
      (equal "nil" (ed:buffer-form-at-point buf)))
    (ed:buffer-replace-text buf "generix.editor:buffer-save")
    (multiple-value-bind (path name) (ed:buffer-source-location buf)
      (check "Definition lookup works without a source window"
        (and path (probe-file path) (string= name "BUFFER-SAVE"))))))

(defun restart-tests (owner target)
  (dolist (choice '("Inner choice" "Outer choice"))
    (let* ((job (ev:submit-evaluation owner
                 "(restart-case
                    (restart-case (error \"nested\") (choose () :report \"Inner choice\" 11))
                    (choose () :report \"Outer choice\" 22))" :target target))
           (model (await-state job :stopped))
           (row (row-for model :description choice))
           (expected (if (equal choice "Inner choice") 11 22)))
      (check (format nil "~A selects ~A by index among two CHOOSE restarts" target choice)
        (and (= 2 (count "CHOOSE" (getf (getf model :stop) :restarts)
                         :test #'equal :key (lambda (r) (getf r :name))))
             (not (ev:resume-job job -1 (getf model :generation) (getf row :index)))
             (choose job model row) (not (choose job model row))
             (equal (result job) (if (eq target :live) expected (princ-to-string expected)))))))
  (let* ((job (ev:submit-evaluation owner
               "(flet ((ask () (restart-case (error \"Enter n\")
                                 (use-value (x) x) (needs-arg (x y) (+ x y)))))
                  (+ (ask) (ask)))" :target target))
         (first (await-state job :stopped)) (r (row-for first :name "USE-VALUE")))
    (check (format nil "~A publishes bounded pre-unwind diagnostics and argument schemas" target)
      (let ((frames (getf (getf (getf first :stop) :incident) :frames)))
        (and (<= 1 (length frames) 24) (eq (getf r :input) :value)
             (eq (getf (row-for first :name "NEEDS-ARG") :input) :unsupported)
             (not (choose job first r)))))
    (unless (choose job first r ")") (error "Missing value input"))
    (let ((retry (await-state job :stopped 2)))
      (check (format nil "~A invalid literal leaves USE-VALUE available" target)
        (and (not (choose job first r "0"))
             (choose job retry (row-for retry :name "USE-VALUE") "18"))))
    (let* ((second (await-state job :stopped 3)) (r2 (row-for second :name "USE-VALUE")))
      (check (format nil "~A rejects the first generation at a second stop" target)
        (and (not (choose job first r "0")) (choose job second r2 "24")
             (equal (result job) (if (eq target :live) 42 "42"))))))
  (let* ((job (ev:submit-evaluation owner "(error \"stop\")" :target target))
         (model (await-state job :stopped)))
    (check (format nil "~A job-local abort expires the ticket" target)
      (let ((row (row-for model :name "ABORT")))
        (and (choose job model row) (await-state job :aborted) (not (choose job model row)))))))

(defun lifecycle-tests (target)
  (dolist (reason '(:cancelled :closed))
    (let ((owner (ev:make-evaluator)))
      (unwind-protect
           (let* ((job (ev:submit-evaluation owner "(error \"park\")" :target target :timeout 10))
                  (model (await-state job :stopped)) (row (row-for model :name "ABORT")))
             (case reason (:closed (ev:close-evaluator owner)) (:cancelled (ev:cancel-job job)))
             (check (format nil "~A ~A revokes a parked ticket" target reason)
               (and (null (getf (await-state job reason) :stop)) (not (choose job model row)))))
        (ev:close-evaluator owner))))
  (let ((owner (ev:make-evaluator)))
    (unwind-protect
         (let* ((job (ev:submit-evaluation owner "(error \"park\")" :target target :timeout 0.5))
                (model (await-state job :stopped)) (row (row-for model :name "ABORT")))
           (sleep 0.7)
           (check (format nil "~A timeout stays paused while stopped in the debugger" target)
             (and (eq :stopped (getf (ev:job-snapshot job) :state))
                  (choose job model row) (await-state job :aborted))))
      (ev:close-evaluator owner)))
  (let ((owner (ev:make-evaluator)))
    (unwind-protect
         (let ((job (ev:submit-evaluation owner "(loop (sleep 0.05))" :target target :timeout 0.8)))
           (check (format nil "~A running evaluation still times out" target)
             (eq :timed-out (getf (await-state job :timed-out) :state))))
      (ev:close-evaluator owner))))

(defun ownership-tests (owner)
  (let* ((job (ev:submit-evaluation owner "(error \"park\")"))
         (model (await-state job :stopped)) (worker (ev::evaluator-sandbox owner)))
    (sb-ext:process-kill (w::worker-process worker) 15)
    (check "Disconnect expires the stop; the Listener cannot consume the owned result"
      (and (await-state job :disconnected) (null (w:worker-poll-result worker))
           (not (choose job model (row-for model :name "ABORT"))))))
  (let* ((job (ev:submit-evaluation owner "(error \"park\")" :target :live))
         (model (await-state job :stopped)))
    (ev:expire-evaluations)
    (check "Reload expires the ticket and leaves the view able to submit again"
      (and (await-state job :reloaded) (not (choose job model (row-for model :name "ABORT")))
           (equal "42" (result (ev:submit-evaluation owner "42")))))))

(defun live-tests (owner)
  (check "Live job preserves identity and local error handlers get first refusal"
    (eq *identity*
        (result (ev:submit-evaluation owner
                 "(handler-case (error \"local\") (error () *identity*))"
                 :package (package-name *package*) :target :live))))
  (let ((command (result (ev:submit-evaluation owner
                  "(generix.workbench-eval:queue-desktop-command
                    (lambda () sb-thread:*current-thread*))" :target :live))))
    (check "Queued desktop command runs on the draining thread"
      (and (eq (ev:command-snapshot command) :queued)
           (= 1 (ev:drain-desktop-commands owner))
           (equal (multiple-value-list (ev:command-snapshot command))
                  (list :ok sb-thread:*current-thread*)))))
  (setf *cleanup* nil)
  (let ((job (ev:submit-evaluation owner
             "(unwind-protect (progn (setf *cleanup* :started) (sleep 90))
                (setf *cleanup* :unwound))" :target :live :package (package-name *package*))))
    (until (lambda () (eq *cleanup* :started)))
    (ev:cancel-job job)
    (check "Cancel unwinds a running trusted job and discards late results"
      (and (until (lambda () (eq *cleanup* :unwound))) (await-state job :cancelled)))))

(defun frame-tests ()
  (let* ((message (list :eval 501 (format nil "line one~%λ \"two\"") "CL-USER" t))
         (frame (with-output-to-string (out) (w::%write-frame message out))))
    (check "Framing round-trips Unicode, embedded newlines, and quotes"
      (with-input-from-string (in frame) (equal message (w::%read-frame in)))))
  (check "Frame decoder rejects dispatch syntax and excessive nesting"
    (every (lambda (text) (handler-case (progn (w::%decode-frame text) nil) (error () t)))
           '("#:foreign" "((((((((((((NIL))))))))))))" "(:READY) NIL"))))

(defun partial-reply-test ()
  ;; A real OS pipe with the production framing and delivery functions. Hold
  ;; the last fragment until the foreground finishes its polls; no timing race.
  (multiple-value-bind (rfd wfd) (sb-posix:pipe)
    (let* ((r (sb-sys:make-fd-stream rfd :input t :element-type 'character))
           (s (sb-sys:make-fd-stream wfd :output t :element-type 'character :buffering :none))
           (worker (make-instance 'w:sbcl-worker :status :ready))
           (id (w:worker-eval-async worker "(+ 20 22)"))
           (frame (with-output-to-string (out) (w::%write-frame (list :ok id "42" 0) out)))
           (started (sb-thread:make-semaphore))
           (reader (sb-thread:make-thread
                    (lambda ()
                      (w::%serve-worker worker r (make-broadcast-stream)
                                        (lambda () (sb-thread:signal-semaphore started) t))))))
      (unwind-protect
           (progn
             (write-string frame s :end 9)
             (sb-thread:wait-on-semaphore started)
             (check "Foreground polls and document edits finish with a reply held mid-frame"
               (sb-ext:with-timeout 1
                 (let ((buf (ed:make-editor-buffer)))
                   (and (loop repeat 2000 never (w:worker-poll-result worker))
                        (ed:buffer-insert-text buf "still responsive")
                        (equal (ed:buffer-text buf) "still responsive")
                        (sb-thread:thread-alive-p reader)))))
             (write-string frame s :start 9)
             (check "Single reader delivers assembled frame exactly once"
               (and (equal "42" (w:worker-eval-result-value-str
                                  (until (lambda () (w:worker-poll-result worker)))))
                    (null (w:worker-poll-result worker)))))
        (w:kill-worker worker) (close s) (sb-thread:join-thread reader :timeout 2 :default nil) (close r)))))

(defclass slot-test () ((absent) (present :initform nil)))
(defun model-tests ()
  (check "The Inspector cannot drill into the backing string of a masked control"
    (let* ((field (make-instance 'generix.ui:ui-secret-input :value "fixture-live"))
           (row (find "STORAGE" (tour:inspector-rows field :limit 100) :key #'tour:row-label :test #'equal)))
      (and row (equal "[redacted]" (tour:row-preview row))
           (null (tour:row-value row)) (not (tour:row-bound-p row))
           (equal "fixture-live" (generix.ui:ui-take-secret field)))))
  (let ((generix.protocol::*settings* (make-hash-table :test #'eq))
        (generix.protocol:*setting-change-hook* nil))
    (generix.protocol:define-setting :lock-passphrase string "fixture-default" "Private")
    (generix.protocol:define-setting :example integer 42 "Public")
    (setf (generix.protocol:setting-value :lock-passphrase) "fixture-live")
    (let* ((setting (generix.protocol:find-setting :lock-passphrase))
           (view (tour:make-inspector setting))
           (rows (tour:inspector-rows setting)))
      (check "A private setting has neither a readable value nor a clickable target"
        (and (loop for label in '("VALUE" "DEFAULT-VALUE")
                   for row = (find label rows :key #'tour:row-label :test #'equal)
                   always (and row (equal "[redacted]" (tour:row-preview row))
                               (null (tour:row-value row)) (not (tour:inspect-row view row))))
             (eq setting (tour:inspector-object view))
             (equal "fixture-live" (generix.protocol:setting-value :lock-passphrase))))
      (check "Public setting values remain navigable"
        (let* ((ordinary (generix.protocol:find-setting :example))
               (row (find "VALUE" (tour:inspector-rows ordinary) :key #'tour:row-label :test #'equal)))
          (and (tour:inspect-row view row) (eql 42 (tour:inspector-object view)))))))
  (let* ((obj (make-instance 'slot-test)) (rows (tour:inspector-rows obj))
         (a (find "ABSENT" rows :key #'tour:row-label :test #'equal))
         (p (find "PRESENT" rows :key #'tour:row-label :test #'equal))
         (view (tour:make-inspector obj)))
    (check "Unbound slot is distinct from navigable NIL; Back restores identity"
      (and (not (tour:row-bound-p a)) (not (tour:inspect-row view a))
           (tour:row-bound-p p) (tour:inspect-row view p) (null (tour:inspector-object view))
           (tour:inspector-back view) (eq obj (tour:inspector-object view)))))
  (let* ((cycle (list :root)) (view (tour:make-inspector cycle)))
    (setf (cdr cycle) cycle)
    (dotimes (i 32) (tour:inspect-row view (second (tour:inspector-rows cycle))))
    (check "Cyclic preview and breadcrumb retention are bounded"
      (and (search "<cycle>" (tour:object-preview cycle))
           (<= (length (tour:inspector-breadcrumbs view)) 24)
           (eq cycle (tour:inspector-object view)))))
  (check "System Explorer expands each live registry and preserves descriptor identity"
    (and (= 4 (length (tour:explorer-rows)))
         (every (lambda (row) (tour:explorer-rows (tour:row-value row))) (tour:explorer-rows))
         (find (generix.protocol:find-setting :window-gap) (tour:explorer-rows :settings)
               :key #'tour:row-value))))

(defun tour-tests ()
  (dolist (card (tour:tour-cards))
    (let* ((lesson (tour:open-lesson card)) (buf (tour:lesson-buffer lesson)))
      (unwind-protect
           (case (tour:card-id card)
             (:arithmetic
              (check "Run Live and Run Sandbox use the target selected for the arithmetic card"
                (and (eql 42 (result (tour:run-lesson lesson :target :live)))
                     (equal "42" (result (tour:run-lesson lesson :target :sandbox)))))
              (ed:buffer-replace-text buf "(+ 10 11)")
              (let ((job (tour:run-lesson lesson)))
                (check "Snippet Revert restores text in the same buffer; result carries submitted revision"
                  (and (equal "21" (result job))
                       (= (ed:buffer-revision buf) (getf (ev:job-snapshot job) :revision))
                       (eq :snippet (tour:revert-lesson lesson))
                       (eq buf (tour:lesson-buffer lesson))
                       (equal (ed:buffer-text buf) (tour:card-source card))))))
             (:functions
              (check "A direct lesson submission refuses LIVE before creating a job"
                (and (handler-case (progn (tour:submit-lesson-source lesson "(+ 1 2)" :live "CL-USER") nil)
                       (error (e) (search "RUN SANDBOX" (princ-to-string e))))
                     (null (ev::evaluator-current (tour:lesson-evaluator lesson)))))
              (result (tour:run-lesson lesson))
              (ed:buffer-replace-text buf "(not (null (fboundp 'square)))")
              (check "Sandbox Revert discards definitions and preserves edited source"
                (and (equal "T" (result (tour:run-lesson lesson)))
                     (eq :sandbox (tour:revert-lesson lesson))
                     (equal "NIL" (result (tour:run-lesson lesson))))))
             (:objects
              (check "Live Tour object can be inspected by identity"
                (eq (result (tour:run-lesson lesson))
                    (generix.protocol:find-command 'generix.protocol:open-editor))))
             (:setting
              (let ((before (generix.protocol:setting-value :window-gap)))
                (unwind-protect
                     (progn
                       (result (tour:run-lesson lesson))
                       (ev:drain-desktop-commands (tour:lesson-evaluator lesson))
                       (check "Setting Revert restores the recorded value"
                         (and (= 20 (generix.protocol:setting-value :window-gap))
                              (eq :setting (tour:revert-lesson lesson))
                              (= before (generix.protocol:setting-value :window-gap))))
                       (result (tour:run-lesson lesson))
                       (tour:revert-lesson lesson)
                       (check "Revert also expires a queued lesson mutation"
                         (zerop (ev:drain-desktop-commands (tour:lesson-evaluator lesson)))))
                  (setf (generix.protocol:setting-value :window-gap) before))))
             (:restarts
              (let* ((job (tour:run-lesson lesson)) (model (await-state job :stopped)))
                (check "Expert card resumes its original calculation"
                  (and (choose job model (row-for model :name "USE-VALUE") "21")
                       (equal "42" (result job)))))))
        (tour:close-lesson lesson)))))

(defun incident-test ()
  (let ((incident nil) (unwound nil) (was-live nil))
    (ignore-errors
      (ev:with-incident-capture ((lambda (snapshot)
                                  (setf incident snapshot was-live (not unwound))) :test :paint)
        (unwind-protect (error "paint failed") (setf unwound t))))
    (check "Incident captures the guarded stack before unwind, without restart handles"
      (and was-live unwound (getf incident :frames) (eq :paint (getf incident :phase))
           (null (getf incident :restarts))))))

(defun run ()
  (editor-tests)
  (frame-tests)
  (partial-reply-test)
  (incident-test)
  (let ((owner (ev:make-evaluator)))
    (unwind-protect
         (progn
           (dolist (target '(:sandbox :live)) (restart-tests owner target) (lifecycle-tests target))
           (ownership-tests owner)
           (live-tests owner))
      (ev:close-evaluator owner)))
  (model-tests)
  (tour-tests)
  (format t "~&Workbench core summary: ~D passed, ~D failed~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run)
