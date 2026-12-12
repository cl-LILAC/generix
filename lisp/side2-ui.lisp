(in-package #:generix.side2-ui)

;;; Side2 Mission Control: a retained generix.ui view of the side2d object
;;; model, plus the desktop toasts for agents that need the user.
;;;
;;; Everything here runs on the compositor thread. MISSION-CONTROL-SYNC is
;;; called every step and compares one generation counter; the widget tree is
;;; only touched when the model actually changed.
;;;
;;; The Reviewer tab shows one side2d buffer with an agent's proposed hunks in
;;; place. A hunk to a Lisp file can be compiled in a sandbox worker before it
;;; is accepted, and a verified hunk to Generix's own source can be accepted
;;; and loaded into the running image in one step.

(defvar *side2-auto-connect* t
  "When true, opening Mission Control with no endpoint configured connects to
the default side2d socket.")

(defun ensure-side2-connection ()
  (when (and *side2-auto-connect* (null (side2-endpoints)))
    (side2-connect))
  (side2-endpoints))

;;; ---------------------------------------------------------------------------
;;; Attention toasts
;;; ---------------------------------------------------------------------------

(defvar *attention-queue* nil "Model events awaiting SIDE2-FLUSH-ATTENTION, newest first.")

(defun note-side2-event (kind object)
  "Hook for GENERIX.SIDE2: remember events that may deserve a toast."
  (when (member kind '(:agent-blocked :prompt-opened :link))
    (push (cons kind object) *attention-queue*)))
(setf *side2-event-hook* 'note-side2-event)

(defun open-mission-control ()
  (ignore-errors (invoke-command 'open-side2-mission-control nil)))

(defun side2-flush-attention ()
  "Turn the events of one poll into toasts. An agent that blocks because it
opened a prompt gets the prompt toast only."
  (let ((events (nreverse (shiftf *attention-queue* nil))))
    (dolist (event events)
      (destructuring-bind (kind . object) event
        (ecase kind
          (:prompt-opened
           (when (side2-prompt-open-p object)
             (let ((agent (side2-prompt-agent object)))
               (push-notification
                :app-name "side2"
                :summary (display-text (format nil "~A asks"
                                               (if agent (side2-agent-name agent) "An agent"))
                                       40)
                :body (display-text (side2-prompt-question object) 90)
                :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))
          (:agent-blocked
           (when (and (eq (side2-agent-state object) :blocked)
                      (notany (lambda (prompt)
                                (= (side2-prompt-session-id prompt) (side2-object-id object)))
                              (side2-open-prompts)))
             (push-notification
              :app-name "side2"
              :summary (display-text (format nil "~A is blocked" (side2-agent-name object)) 40)
              :body (display-text (let ((detail (side2-agent-detail object)))
                                    (if (plusp (length detail)) detail "Waiting for you"))
                                  90)
              :timeout-ms 9000 :action-fn #'open-mission-control)))
          (:link
           (when (eq (endpoint-state object) :version-mismatch)
             (push-notification
              :app-name "side2"
              :summary "side2d protocol mismatch"
              :body (display-text (endpoint-message object) 110)
              :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))))
    (and events t)))

;;; ---------------------------------------------------------------------------
;;; Widgets
;;; ---------------------------------------------------------------------------

(defclass mission-control-app (ui-window-app)
  ((widgets :initform (make-hash-table) :reader widgets)
   (generation :initform -1 :accessor seen-generation)
   (prompt :initform nil :accessor selected-prompt)
   (card-key :initform :unset :accessor card-key)
   (chips :initform (make-hash-table) :reader chip-table)
   (auto-expanded :initform (make-hash-table) :reader auto-expanded)
   (note :initform "" :accessor note)
   (on-close :initform nil :accessor on-close)
   ;; Reviewer
   (last-tab :initform -1 :accessor last-tab)
   (review-buffer :initform nil :accessor review-buffer)
   (review-hunk :initform nil :accessor review-hunk)
   (review-key :initform nil :accessor review-key)
   (review-target :initform nil :accessor review-target)
   (review-note :initform "" :accessor review-note)
   (revealed :initform nil :accessor revealed)
   (watched :initform nil :accessor watched-buffers)
   (checks :initform (make-hash-table :test #'eq) :reader checks)
   (last-check :initform nil :accessor last-check)
   (evaluators :initform nil :accessor evaluators)
   (job :initform nil :accessor active-job)
   (job-kind :initform nil :accessor job-kind)
   (job-check :initform nil :accessor job-check)
   (job-state :initform :running :accessor job-state)
   (job-generation :initform 0 :accessor job-generation)
   (closed :initform nil :accessor closed-p))
  (:default-initargs :title "Side2 Mission Control"))

(defun widget (app id) (gethash id (widgets app)))
(defun control (app type id &rest args)
  (setf (gethash id (widgets app)) (apply #'make-instance type :id id args)))
(defun button (text action &rest args)
  (apply #'make-instance 'ui-button :label text
         :action (lambda (node) (declare (ignore node)) (funcall action)) args))
(defun column (&rest children) (make-instance 'ui-vstack :children children))
(defun strip (&rest children) (make-instance 'ui-hstack :children children))
(defun scroller (content) (make-instance 'ui-scroll-view :children (list content) :weight 1))
(defun label (text) (make-instance 'ui-label :text text))

(defclass status-badge (ui-label) ())
(defmethod ui-render ((node status-badge) canvas theme root)
  (let ((ramp (theme-chrome-ramp theme)))
    (canvas-fill-bevel-rect canvas (ui-draw-x node root) (ui-draw-y node root)
                            (ui-w node) (ui-h node) (bevel-ramp-base ramp)
                            (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :sunken-p t)
    (call-next-method)))

;;; A question wraps against the card's width instead of widening the window.
(defclass wrapped-label (ui-label) ())
(defun wrapped-lines (text width)
  (let ((limit (max 24 (- width 12))) (lines nil) (line ""))
    (dolist (word (uiop:split-string text :separator " "))
      (let ((candidate (if (plusp (length line)) (concatenate 'string line " " word) word)))
        (if (or (zerop (length line)) (<= (measure-text candidate :font :ui) limit))
            (setf line candidate)
            (progn (push line lines) (setf line word)))))
    (nreverse (cons line lines))))
(defmethod ui-measure ((node wrapped-label) w h)
  (values 56 (+ 6 (* 18 (length (wrapped-lines (ui-label-text node) w))))))
(defmethod ui-render ((node wrapped-label) canvas theme root)
  (loop for line in (wrapped-lines (ui-label-text node) (ui-w node))
        for y from (+ (ui-draw-y node root) 3) by 18
        do (canvas-draw-text canvas line (+ (ui-draw-x node root) 5) y
                             (bevel-ramp-fg (theme-chrome-ramp theme)) :font :ui)))

;;; The sash starts at a fraction of the pane until the user drags it.
(defclass fraction-split (ui-split-pane)
  ((fraction :initarg :fraction :reader split-fraction)))
(defmethod ui-layout :before ((node fraction-split) x y w h)
  (let ((extent (if (eq (generix.ui::split-orientation node) :horizontal) w h)))
    (when (and (null (ui-sash-position node)) (plusp extent))
      (setf (ui-sash-position node) (floor (* (split-fraction node) (max 0 (- extent 8))))))))

(defun set-text (node text)
  (unless (string= text (ui-label-text node)) (setf (ui-label-text node) text)))
(defun set-rows (table rows)
  (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows)))

;;; ---------------------------------------------------------------------------
;;; Model -> rows
;;; ---------------------------------------------------------------------------

(defun link-text (endpoint)
  (let ((daemon (endpoint-daemon endpoint)))
    (ecase (endpoint-state endpoint)
      (:connected (format nil "CONNECTED rev ~D~:[ (syncing)~;~]"
                          (if daemon (side2-daemon-version daemon) 0)
                          (endpoint-synced-p endpoint)))
      (:connecting "CONNECTING")
      (:disconnected "OFFLINE, reconnecting")
      (:version-mismatch "PROTOCOL MISMATCH")
      (:unavailable "UNAVAILABLE")
      (:closed "CLOSED"))))

(defun tree-rows ()
  (loop for endpoint in (side2-endpoints)
        for daemon = (endpoint-daemon endpoint)
        for text = (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 60)
        collect
        (if daemon
            (list* daemon text
                   (loop for space in (side2-daemon-spaces daemon)
                         collect
                         (list* space
                                (display-text
                                 (format nil "~A~:[~;  (active)~]" (side2-space-name space)
                                         (= (side2-object-id space)
                                            (side2-daemon-active-space-id daemon)))
                                 48)
                                (loop for tab in (side2-space-tabs space)
                                      collect
                                      (list* tab
                                             (display-text
                                              (format nil "~A~:[~;  [pinned]~]"
                                                      (side2-tab-title tab) (side2-tab-pinned-p tab))
                                              48)
                                             (loop for pane in (side2-tab-panes tab)
                                                   collect (list pane (side2-pane-label pane))))))))
            (list endpoint text))))

(defun agent-rank (agent)
  (or (position (side2-agent-state agent) '(:blocked :working :idle :exited :unknown)) 5))

(defun agent-rows ()
  (loop for agent in (stable-sort (side2-all-agents) #'< :key #'agent-rank)
        collect (list agent (side2-agent-name agent)
                      (agent-state-label (side2-agent-state agent))
                      (display-text (side2-agent-detail agent) 44))))

(defun terminal-rows ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for terminal in (side2-daemon-terminals daemon)
                       collect
                       (list terminal
                             (format nil "terminal #~D" (side2-object-id terminal))
                             (format nil "~Dx~D" (side2-terminal-cols terminal)
                                     (side2-terminal-rows terminal))
                             (format nil "~:[exited ~D~;alive~*~]~:[~; attention~]~:[~; unread~]"
                                     (side2-terminal-alive-p terminal)
                                     (side2-terminal-exit-status terminal)
                                     (side2-terminal-attention-p terminal)
                                     (side2-terminal-unread-p terminal))))))

(defun buffer-rows ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for buffer in (side2-daemon-buffers daemon)
                       collect
                       (list buffer
                             (display-text (file-namestring (side2-buffer-path buffer)) 36)
                             (format nil "rev ~D" (side2-buffer-revision buffer))
                             (if (side2-buffer-dirty-p buffer) "modified" "clean")))))

(defun prompt-rows ()
  (loop for prompt in (side2-open-prompts)
        for agent = (side2-prompt-agent prompt)
        collect (list prompt (format nil "prompt #~D" (side2-object-id prompt))
                      (if agent (side2-agent-name agent) "--")
                      (display-text (side2-prompt-question prompt) 44))))

;;; ---------------------------------------------------------------------------
;;; Reviewer: sandbox checks
;;; ---------------------------------------------------------------------------

(defparameter *tab-titles* '("Agents" "Status" "Prompts" "Reviewer"))
(defparameter *reviewer-tab* 3)

(defclass sandbox-check ()
  ((hunk :initarg :hunk :reader check-hunk)
   ;; :generix when the file belongs to the running Generix, else :bare.
   (mode :initarg :mode :reader check-mode)
   ;; What was verified: the buffer revision, the hunk's range at that
   ;; revision, the patched text and the characters the hunk put in it.
   (revision :initarg :revision :reader check-revision)
   (start :initarg :start :reader check-start)
   (end :initarg :end :reader check-end)
   (patched :initarg :patched :reader check-patched)
   (mark :initarg :mark :reader check-mark)
   ;; :running, :pass, :fail or :unverified.
   (state :initform :running :accessor check-state)
   (summary :initform "The sandbox is compiling the patched file" :accessor check-summary)
   (details :initform nil :accessor check-details)
   ;; NIL, :accepting, :running, :done, :failed or :skipped.
   (reload :initform nil :accessor check-reload)
   (reload-note :initform "" :accessor check-reload-note))
  (:documentation "One TEST IN SANDBOX run of one hunk, and what came of it."))

(define-presentation-type sandbox-check (presentation-object)
  "The result of compiling a proposed hunk in a sandbox worker.")

(defun check-label (check)
  (if (null check)
      "--"
      (case (check-reload check)
        (:accepting "ACCEPTING") (:running "RELOADING") (:done "RELOADED")
        (:failed "RELOAD FAILED") (:skipped "NOT RELOADED")
        (t (ecase (check-state check)
             (:running "RUNNING") (:pass "PASS") (:fail "FAIL") (:unverified "UNVERIFIED"))))))

(defmethod present-object ((object sandbox-check))
  (values 'sandbox-check
          (format nil "#<SANDBOX ~A  ~A>" (check-label object)
                  (display-text (if (check-reload object)
                                    (check-reload-note object)
                                    (check-summary object))
                                64))))

(defmethod inspect-object ((object sandbox-check) pane)
  (flet ((line (control &rest args)
           (pane-text-line pane (display-text (apply #'format nil control args) 160)
                           :font :mono-small)))
    (pane-text-line pane (format nil "SANDBOX CHECK  ~A" (check-label object)) :font :ui-bold)
    (line "HUNK:     ~A" (side2-hunk-name (check-hunk object)))
    (line "SANDBOX:  ~:[a bare Lisp, holding only this file~;a second Generix image~]"
          (eq (check-mode object) :generix))
    (line "VERIFIED: buffer revision ~D, ~D characters" (check-revision object)
          (length (check-patched object)))
    (line "RESULT:   ~A" (check-summary object))
    (dolist (detail (check-details object)) (line "  ~A" detail))
    (when (check-reload object) (line "RELOAD:   ~A" (check-reload-note object)))
    (pane-divider pane)
    (multiple-value-bind (ptype label) (present-object (check-hunk object))
      (pane-pill pane label (check-hunk object) ptype))))

(defun check-current-p (check)
  "True while CHECK still describes its hunk: same buffer text, same range."
  (let* ((hunk (check-hunk check)) (buffer (side2-hunk-buffer hunk)))
    (and (side2-hunk-open-p hunk)
         (= (check-revision check) (side2-buffer-revision buffer))
         (= (check-start check) (side2-hunk-start hunk))
         (= (check-end check) (side2-hunk-end hunk)))))

(defun current-check (app hunk)
  (let ((check (and hunk (gethash hunk (checks app)))))
    (and check (check-current-p check) check)))

(defun shown-check (app hunk)
  "The check to show beside HUNK: its own while current, else the last one
whose accept and reload is under way or just finished."
  (or (current-check app hunk)
      (let ((last (last-check app))) (and last (check-reload last) last))))

(defun lisp-source-p (path)
  (let ((dot (position #\. path :from-end t)))
    (and dot (member (subseq path (1+ dot)) '("lisp" "lsp" "cl" "asd") :test #'string-equal) t)))

(defun generix-relative-path (path)
  "PATH relative to the Generix tree it lies in, when the running Generix has
that file too; else NIL. Looks at the file system, so call it for a user action."
  (ignore-errors
   (let ((root (asdf:system-source-directory :generix)))
     (loop with end = (length path)
           repeat 12
           for slash = (position #\/ path :end end :from-end t)
           while slash
           do (when (probe-file (uiop:parse-native-namestring
                                 (concatenate 'string (subseq path 0 (1+ slash)) "generix.asd")))
                (let ((relative (subseq path (1+ slash))))
                  (return (and root
                               (probe-file (merge-pathnames
                                            (uiop:parse-native-namestring relative) root))
                               relative))))
              (setf end slash)))))

;;; The verifier runs in the worker, which may be a bare Lisp with nothing of
;;; Generix in it, so it is plain Common Lisp. It reads the patched file form
;;; by form and compiles and loads each, as LOAD would, collecting what the
;;; compiler says. Only the worker's image changes.
(defparameter *verifier*
  '((let ((forms 0) (problems nil) (notes nil) (line 1) (verdict "PASS") (summary nil))
      (labels ((say (condition)
                 (let ((text (substitute #\Space #\Newline (princ-to-string condition))))
                   (subseq text 0 (min 300 (length text)))))
               (undefined-p (text) (eql 0 (search "undefined " text)))
               (hear (condition)
                 (let* ((text (say condition)) (placed (format nil "line ~D: ~A" line text)))
                   (cond ((typep condition 'sb-kernel:redefinition-warning))
                         ((undefined-p text)
                          ;; A bare sandbox holds one file of a larger system.
                          (if strict
                              (pushnew text problems :test #'string=)
                              (pushnew text notes :test #'string=)))
                         ;; A call with the wrong number of arguments is only
                         ;; a style warning to the compiler. It fails when run.
                         ((or (not (typep condition 'style-warning))
                              (search " is called with " text))
                          (pushnew placed problems :test #'string=))
                         (t (pushnew placed notes :test #'string=))))
                 (muffle-warning condition)))
        (handler-case
            (handler-bind ((warning #'hear))
              (with-compilation-unit (:override t)
                (let ((*package* (find-package "COMMON-LISP-USER"))
                      (*readtable* (copy-readtable nil))
                      (*read-eval* t)
                      (end (list nil)))
                  (with-input-from-string (in text)
                    (loop
                      ;; Count lines to the form itself, past its comments.
                      (loop while (eql #\; (peek-char t in nil nil))
                            do (read-line in nil nil))
                      (setf line (1+ (count #\Newline text :end (file-position in))))
                      (let ((form (read in nil end)))
                        (when (eq form end) (return))
                        (incf forms)
                        (eval form)))))))
          (end-of-file ()
            (setf verdict "FAIL"
                  summary (format nil "line ~D: the form that starts here is never closed" line)))
          (error (condition)
            (setf verdict (if (and (not strict) (typep condition 'package-error)) "SKIP" "FAIL")
                  summary (format nil "line ~D: ~A" line (say condition)))))
        (setf problems (reverse problems) notes (reverse notes))
        (when (and (string= verdict "PASS") problems)
          (setf verdict "FAIL" summary (pop problems)))
        (format nil "~A~%~A~{~%~A~}"
                verdict
                (cond ((string= verdict "PASS")
                       (format nil "~D form~:P compiled and loaded~[~;, 1 note~:;, ~:*~D notes~]"
                               forms (length notes)))
                      ((string= verdict "SKIP")
                       (format nil "this file needs a package the bare sandbox lacks (~A)" summary))
                      (t summary))
                (let ((rest (append problems notes)))
                  (subseq rest 0 (min 8 (length rest)))))))))

(defun verification-program (text mode)
  "Source of the job that verifies TEXT in a sandbox worker of MODE."
  (with-standard-io-syntax
    ;; Printed from this package, the verifier's own symbols carry no package
    ;; prefix and the worker reads them into its CL-USER.
    (let ((*package* (find-package '#:generix.side2-ui)) (*print-readably* nil))
      (prin1-to-string `(let ((text ,text) (strict ,(eq mode :generix))) ,@*verifier*)))))

(defun parse-verdict (value)
  "Values: the verdict, its one-line summary and detail lines, from the printed
string a verifier job returned."
  (let ((text (and (stringp value) (plusp (length value)) (char= #\" (char value 0))
                   (ignore-errors
                    (with-standard-io-syntax
                      (let ((*read-eval* nil)) (read-from-string value)))))))
    (if (not (stringp text))
        (values :fail "The sandbox returned no verdict" nil)
        (let ((lines (uiop:split-string text :separator '(#\Newline))))
          (values (cond ((string= (first lines) "PASS") :pass)
                        ((string= (first lines) "SKIP") :unverified)
                        (t :fail))
                  (or (second lines) "")
                  (cddr lines))))))

(defun skip-blank (text start end)
  "First position at or after START that is neither white space nor a ; comment."
  (loop while (< start end)
        do (let ((ch (char text start)))
             (cond ((member ch '(#\Space #\Tab #\Newline #\Return #\Page)) (incf start))
                   ((char= ch #\;) (setf start (or (position #\Newline text :start start :end end) end)))
                   (t (return)))))
  start)

(defun in-package-name (text start end)
  "The package named by the IN-PACKAGE form in TEXT[START, END), or NIL."
  (let ((at (skip-blank text start end)) (prefix "(in-package"))
    (when (and (<= (+ at (length prefix)) end)
               (string-equal prefix text :start2 at :end2 (+ at (length prefix))))
      (ignore-errors
       (let ((form (with-standard-io-syntax
                     (let ((*read-eval* nil) (*package* (find-package :keyword)))
                       (read-from-string text t nil :start at :end end)))))
         (and (consp form) (typep (second form) '(or symbol string))
              (string (second form))))))))

(defun toplevel-forms (text)
  "The toplevel forms of TEXT as (start end package): character bounds, START
being where the previous form ended, and the package the form is read in. NIL
when TEXT does not read."
  (let ((spans nil) (package "COMMON-LISP-USER") (position 0) (end (list nil)))
    (handler-case
        (with-input-from-string (in text)
          (let ((*read-suppress* t) (*readtable* (copy-readtable nil)))
            (loop
              (when (eq end (read in nil end)) (return))
              (let ((stop (file-position in)))
                (push (list position stop package) spans)
                (setf package (or (in-package-name text position stop) package)
                      position stop)))))
      (error () (return-from toplevel-forms nil)))
    (nreverse spans)))

(defun reload-source (text from to)
  "Source that re-evaluates the toplevel forms of TEXT that hold the characters
[FROM, TO), each in its own package. Second value: how many forms."
  (let ((chosen (loop for (start end package) in (toplevel-forms text)
                      when (and (< start (max to (1+ from))) (> end from))
                        collect (list start end package))))
    (values (and chosen
                 (with-output-to-string (out)
                   (loop for (start end package) in chosen
                         do (format out "(in-package ~S)~%~A~%" package (subseq text start end)))))
            (length chosen))))

(defun evaluator-for (app mode)
  (or (getf (evaluators app) mode)
      (setf (getf (evaluators app) mode)
            (generix.workbench-eval:make-evaluator :sandbox-mode mode))))

(defun review-say (app control &rest args)
  (setf (review-note app) (display-text (apply #'format nil control args) 200)))

(defun start-job (app kind check job)
  (setf (active-job app) job (job-kind app) kind (job-check app) check
        (job-state app) :running (job-generation app) 0))

(defun start-sandbox-check (app hunk)
  "Compile HUNK's buffer, with the hunk applied in memory, in a sandbox worker.
Returns at once; MISSION-CONTROL-SYNC collects the verdict."
  (let ((buffer (side2-hunk-buffer hunk)))
    (multiple-value-bind (patched from to) (side2-hunk-patched-string hunk)
      (cond ((active-job app) (review-say app "A sandbox job is already running"))
            ((not (side2-hunk-open-p hunk)) (review-say app "That hunk is no longer pending"))
            ((null patched) (review-say app "The buffer text is not loaded yet"))
            ((> (length patched) 200000)
             (review-say app "This file is too large for the sandbox worker"))
            (t
             (let* ((mode (if (generix-relative-path (side2-buffer-path buffer)) :generix :bare))
                    (check (make-instance 'sandbox-check
                                          :hunk hunk :mode mode :patched patched
                                          :mark (cons from to)
                                          :revision (side2-buffer-revision buffer)
                                          :start (side2-hunk-start hunk)
                                          :end (side2-hunk-end hunk))))
               (handler-case
                   (progn
                     (start-job app :check check
                                (generix.workbench-eval:submit-evaluation
                                 (evaluator-for app mode) (verification-program patched mode)
                                 :target :sandbox :package "COMMON-LISP-USER"
                                 :timeout (if (eq mode :generix) 180 60)))
                     (setf (gethash hunk (checks app)) check (last-check app) check)
                     (review-say app "Testing ~A in a ~:[bare~;Generix~] sandbox"
                                 (side2-hunk-name hunk) (eq mode :generix)))
                 (error (c) (review-say app "The sandbox did not start: ~A" c))))))))
  (refresh app))

(defun finish-job (app state value)
  (let ((check (job-check app)) (kind (job-kind app)))
    (setf (active-job app) nil (job-kind app) nil (job-check app) nil)
    (ecase kind
      (:check
       ;; Every check gets a fresh worker: what one patch defined must not
       ;; vouch for the next, and no child process is kept while idle.
       (ignore-errors
        (generix.workbench-eval:reset-sandbox (evaluator-for app (check-mode check))))
       (multiple-value-bind (verdict summary details)
           (case state
             (:ok (parse-verdict value))
             (:timed-out (values :fail "The sandbox did not finish in time" nil))
             ((:failed :err)
              (values :fail (display-text (or value "The sandbox failed") 300) nil))
             (t (values :unverified
                        (format nil "The check was interrupted (~(~A~)); run it again" state)
                        nil)))
         (setf (check-state check) verdict (check-summary check) summary
               (check-details check) details)
         (review-say app "Sandbox ~A for ~A: ~A" (check-label check)
                     (side2-hunk-name (check-hunk check)) summary)))
      (:reload
       (cond ((eq state :ok)
              (setf (check-reload check) :done)
              (review-say app "~A" (check-reload-note check)))
             (t
              (setf (check-reload check) :failed
                    (check-reload-note check)
                    (format nil "accepted in side2d, but loading it here failed: ~A"
                            (display-text (or value state) 200)))
              (review-say app "~A: ~A" (side2-hunk-name (check-hunk check))
                          (check-reload-note check))))))
    (refresh app)))

(defun poll-job (app)
  "Collect a finished sandbox or reload job. True when something changed."
  (let ((job (active-job app)))
    (when (generix.workbench-eval:job-changed-p job (job-state app) (job-generation app))
      (let* ((model (generix.workbench-eval:job-snapshot job)) (state (getf model :state)))
        (setf (job-state app) state (job-generation app) (getf model :generation))
        (case state
          (:running nil)
          (:stopped
           ;; An error reached the evaluator's debugger. Nobody will answer
           ;; it here: record it and unwind the job.
           (let ((message (getf (getf model :stop) :message)))
             (generix.workbench-eval:cancel-job job)
             (finish-job app :failed message)
             t))
          (t (finish-job app state (getf model :value)) t))))))

(defun accepted-for-reload (app check source count event)
  "The reply to an ACCEPT & RELOAD accept: load the changed forms if side2d's
buffer now holds exactly the text the sandbox verified."
  (let* ((hunk (check-hunk check)) (buffer (side2-hunk-buffer hunk)))
    (cond ((closed-p app))
          ((not (eq (getf event :kind) :ack))
           (setf (check-reload check) :failed
                 (check-reload-note check)
                 (format nil "side2d did not accept the hunk: ~A"
                         (or (getf event :message) "no answer"))))
          ((not (equal (side2-buffer-string buffer) (check-patched check)))
           (setf (check-reload check) :skipped
                 (check-reload-note check)
                 "accepted in side2d; the buffer is not the text that was verified, so nothing was loaded here"))
          ((active-job app)
           (setf (check-reload check) :skipped
                 (check-reload-note check)
                 "accepted in side2d; another sandbox job was running, so nothing was loaded here"))
          (t
           (handler-case
               (progn
                 (start-job app :reload check
                            (generix.workbench-eval:submit-evaluation
                             (evaluator-for app :bare) source
                             :target :live :package "COMMON-LISP-USER" :timeout 60))
                 (setf (check-reload check) :running
                       (check-reload-note check)
                       (format nil "accepted in side2d and ~D form~:P loaded into the running Generix"
                               count)))
             (error (c)
               (setf (check-reload check) :failed
                     (check-reload-note check)
                     (format nil "accepted in side2d, but the reload did not start: ~A" c))))))
    (unless (closed-p app)
      (review-say app "~A: ~A" (side2-hunk-name hunk) (check-reload-note check))
      (refresh app))))

(defun accept-and-reload (app hunk)
  "Accept a sandbox-verified hunk to Generix's own source, then evaluate the
toplevel forms it changed in the running image. Nothing is written to disk:
side2d's buffer is left modified, as with any accepted hunk."
  (let ((check (current-check app hunk)))
    (cond ((active-job app) (review-say app "A sandbox job is already running"))
          ((not (and check (eq (check-state check) :pass)))
           (review-say app "Run TEST IN SANDBOX on this hunk first"))
          ((not (eq (check-mode check) :generix))
           (review-say app "Only files of the running Generix can be reloaded here"))
          (t
           (multiple-value-bind (source count)
               (reload-source (check-patched check) (car (check-mark check))
                              (cdr (check-mark check)))
             (if (null source)
                 (review-say app "No toplevel form holds this hunk; accept it without a reload")
                 (multiple-value-bind (sent problem)
                     (side2-resolve-hunk
                      hunk t (lambda (event) (accepted-for-reload app check source count event)))
                   (cond (sent
                          (setf (check-reload check) :accepting
                                (check-reload-note check) "waiting for side2d to apply the hunk"
                                (last-check app) check)
                          (review-say app "Accepting ~A" (side2-hunk-name hunk)))
                         (t (review-say app "~A" problem)))))))))
  (refresh app))

;;; ---------------------------------------------------------------------------
;;; Reviewer: the buffer view
;;; ---------------------------------------------------------------------------

(defparameter *review-row-height* 20)
(defparameter *review-gutter* 68)

(defun mix-rgba (base tint amount)
  "BASE with AMOUNT (0 to 1) of TINT blended in, opaque."
  (flet ((channel (shift)
           (let ((a (ldb (byte 8 shift) base)) (b (ldb (byte 8 shift) tint)))
             (round (+ a (* amount (- b a)))))))
    (logior (ash (channel 24) 24) (ash (channel 16) 16) (ash (channel 8) 8) #xFF)))

(defun display-columns (text)
  "TEXT as it is drawn: tabs run to the next multiple of 8 and control
characters show as ?. Second value: a vector from character index to display
column, or NIL when they are the same."
  (flet ((plain-p (ch) (let ((code (char-code ch))) (or (<= 32 code 126) (>= code 160)))))
    (if (every #'plain-p text)
        (values text nil)
        (let ((out (make-string-output-stream)) (columns (make-array (1+ (length text))))
              (column 0))
          (loop for ch across text for i from 0
                do (setf (svref columns i) column)
                   (cond ((char= ch #\Tab)
                          (let ((width (- 8 (mod column 8))))
                            (dotimes (k width) (write-char #\Space out))
                            (incf column width)))
                         (t (write-char (if (plain-p ch) ch #\?) out) (incf column))))
          (setf (svref columns (length text)) column)
          (values (get-output-stream-string out) columns)))))

(defun display-column (columns index)
  (if columns (svref columns (max 0 (min index (1- (length columns))))) index))

;;; One drawn row: a line of the buffer (:context), a line a hunk removes
;;; (:old) or a line it adds (:new). LINE is the 0-based buffer line, or NIL
;;; for an added line. FROM and TO bound the characters the hunk touches.
(defstruct (vrow (:type vector) (:constructor make-vrow (kind number line text from to hunk)))
  kind number line text from to hunk paint)

(defun review-rows (buffer proposal)
  "Rows for BUFFER's text with PROPOSAL's hunks in place: the lines a hunk
replaces, then the lines it puts there."
  (let* ((count (side2-buffer-line-count buffer))
         (previews (sort (loop for hunk in (and proposal (side2-proposal-hunks proposal))
                               for preview = (side2-hunk-preview hunk)
                               when preview collect (cons hunk preview))
                         #'< :key (lambda (entry) (getf (cdr entry) :first-line))))
         (rows (make-array (+ count 16) :adjustable t :fill-pointer 0))
         (line 0) (shift 0))
    (flet ((context (upto)
             (loop while (< line upto)
                   do (vector-push-extend (make-vrow :context (1+ line) line nil 0 0 nil) rows)
                      (incf line))))
      (loop for (hunk . preview) in previews
            do (let ((first (getf preview :first-line))
                     (old (getf preview :old)) (new (getf preview :new)))
                 ;; A hunk that overlaps the one before it is listed, not drawn.
                 (when (>= first line)
                   (context (min first count))
                   (loop for (text from to) in old for i from 0
                         do (vector-push-extend
                             (make-vrow :old (+ first i 1) (+ first i) text from to hunk) rows))
                   (loop for (text from to) in new for i from 0
                         do (vector-push-extend
                             (make-vrow :new (+ first i 1 shift) nil text from to hunk) rows))
                   (setf line (+ first (length old)))
                   (incf shift (- (length new) (length old))))))
      (context count))
    rows))

(defclass review-view (ui-node)
  ((buffer :initform nil :accessor view-buffer)
   (rows :initform #() :accessor view-rows)
   (hunk :initform nil :accessor view-hunk)
   (message :initform "" :accessor view-message)
   (max-columns :initform 0 :accessor view-max-columns)
   (line-spans :initform nil :accessor view-line-spans)
   (on-select :initarg :on-select :initform nil :reader view-on-select))
  (:documentation "A read-only view of one side2d buffer with a proposal's hunks in place."))

(defclass review-scroll (ui-scroll-view) ()
  (:documentation "A scroll view that takes the room it is given instead of asking for its content's."))
(defmethod ui-measure ((node review-scroll) width height) (values 42 42))

(defun mono-advance () (max 1 (measure-text "M" :font :mono)))

(defun set-review-model (view buffer proposal hunk message)
  (let ((ready (and buffer (eq (side2-buffer-text-state buffer) :ready))))
    (setf (view-buffer view) buffer
          (view-hunk view) hunk
          (view-message view) message
          (view-line-spans view) nil
          (view-rows view) (if ready (review-rows buffer proposal) #())
          (view-max-columns view)
          (if ready
              (max (loop with octets = (side2-buffer-octets buffer) with best = 0 with run = 0
                         for byte across octets
                         do (cond ((= byte 10) (setf best (max best run) run 0))
                                  ((= byte 9) (incf run 8))
                                  ((/= #x80 (logand #xC0 byte)) (incf run)))
                         finally (return (max best run)))
                   (loop for row across (view-rows view)
                         maximize (length (or (vrow-text row) ""))))
              0))
    (ui-invalidate view :layout t)))

(defmethod ui-measure ((view review-view) width height)
  (let ((buffer (view-buffer view)))
    (values (+ *review-gutter* 24 (* (view-max-columns view) (mono-advance))
               (if (and buffer (or (side2-buffer-diagnostics buffer)
                                   (side2-buffer-annotations buffer)))
                   420 0))
            (+ 6 (* *review-row-height* (max 1 (length (view-rows view))))))))

(defun line-spans (view)
  "Highlight spans of the view's buffer by line: a vector of (start end kind)
lists. Built once per model, when the first row asks."
  (or (view-line-spans view)
      (setf (view-line-spans view)
            (let* ((buffer (view-buffer view)) (spans (side2-buffer-highlights buffer))
                   (lines (make-array (1+ (side2-buffer-line-count buffer))
                                      :initial-element nil)))
              (when spans
                (loop for i from 0 below (length spans) by 3
                      do (let ((start (svref spans i)) (end (svref spans (1+ i))))
                           (when (< start end)
                             (loop for line from (side2-buffer-byte-line buffer start)
                                     to (side2-buffer-byte-line buffer (1- end))
                                   do (push (list start end (svref spans (+ 2 i)))
                                            (svref lines line)))))))
              lines))))

(defun row-notes (buffer line)
  "Diagnostics and annotations on 0-based LINE: (object kind text from to) each.
FROM and TO are 0-based character columns to underline, or NIL."
  (let ((number (1+ line)))
    (append
     (loop for diagnostic in (side2-buffer-diagnostics buffer)
           when (<= (side2-diagnostic-line diagnostic) number
                    (max (side2-diagnostic-line diagnostic) (side2-diagnostic-end-line diagnostic)))
             collect (list diagnostic
                           (case (side2-diagnostic-severity diagnostic)
                             (1 :error) (2 :warning) (t :info))
                           (and (= number (side2-diagnostic-line diagnostic))
                                (side2-diagnostic-message diagnostic))
                           (if (= number (side2-diagnostic-line diagnostic))
                               (max 0 (1- (side2-diagnostic-column diagnostic)))
                               0)
                           (and (= number (side2-diagnostic-end-line diagnostic))
                                (max 0 (1- (side2-diagnostic-end-column diagnostic))))))
     (loop for annotation in (side2-buffer-annotations buffer)
           when (= number (side2-annotation-line annotation))
             collect (list annotation :note (side2-annotation-text annotation) nil nil)))))

(defun row-paint (view row)
  "What drawing ROW needs, worked out the first time it is on screen: a plist of
:RUNS (x string kind), :MARK (x1 . x2), :UNDERLINES (x1 x2 kind), :NOTES
(kind . text), :MARKER and :WIDTH. X positions are pixels from the text origin,
measured with the font so wide and fallback glyphs stay aligned."
  (or (vrow-paint row)
      (setf (vrow-paint row)
            (let* ((buffer (view-buffer view)) (line (vrow-line row))
                   (text (or (vrow-text row) (side2-buffer-line-string buffer line))))
              (multiple-value-bind (shown columns) (display-columns text)
                (flet ((x-of (index)
                         (measure-text (subseq shown 0 (min (length shown)
                                                            (display-column columns index)))
                                       :font :mono)))
                  (let* ((length (length text))
                         (octets (side2-buffer-octets buffer))
                         (spans
                           (when (and line (< line (length (line-spans view))))
                             (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
                               (sort (loop for (from to kind) in (svref (line-spans view) line)
                                           collect (list (utf8-char-count octets start (max start from))
                                                         (utf8-char-count octets start (min end to))
                                                         kind))
                                     #'< :key #'first))))
                         (runs nil) (at 0))
                    (flet ((run (from to kind)
                             (when (< from to)
                               (push (list (x-of from)
                                           (subseq shown (display-column columns from)
                                                   (display-column columns to))
                                           kind)
                                     runs))))
                      (loop for (from to kind) in spans
                            do (let ((from (max from at)) (to (min to length)))
                                 (when (< from to)
                                   (run at from nil)
                                   (run from to kind)
                                   (setf at to))))
                      (run at length nil))
                    (let ((notes (and line (row-notes buffer line))))
                      (list :runs (nreverse runs)
                            :mark (and (< (vrow-from row) (vrow-to row))
                                       (cons (x-of (vrow-from row)) (x-of (vrow-to row))))
                            :underlines
                            (loop for (nil kind nil from to) in notes
                                  when from
                                    collect (let* ((from (min from length))
                                                   (to (max (min (or to length) length)
                                                            (min length (1+ from)))))
                                              (list (x-of from) (max (+ 6 (x-of from)) (x-of to)) kind)))
                            :notes (loop for (nil kind message) in notes
                                         when message collect (cons kind (display-text message 90)))
                            :marker (loop for kind in '(:error :warning :info :note)
                                          when (find kind notes :key #'second) return kind)
                            :width (x-of length))))))))))

(defun row-object (view row)
  "What a click on ROW presents: its hunk, a note on its line, or the buffer."
  (or (vrow-hunk row)
      (and (vrow-line row) (first (first (row-notes (view-buffer view) (vrow-line row)))))
      (view-buffer view)))

(defun note-rgba (theme kind)
  (ecase kind
    (:error (theme-err-fg theme)) (:warning (theme-warn-fg theme))
    (:info (theme-muted-fg theme)) (:note (theme-syn-kw theme))))

(defun syntax-rgba (theme kind)
  (case kind
    ((:keyword :property) (theme-syn-kw theme))
    ((:type :function) (theme-syn-def theme))
    (:string (theme-syn-str theme))
    (:comment (theme-syn-com theme))
    ((:number :constant) (theme-syn-num theme))
    (t (theme-well-fg theme))))

(defmethod ui-render ((view review-view) canvas theme root)
  (let* ((scroll (ui-parent view)) (scrolled (typep scroll 'ui-scroll-view))
         (x (ui-draw-x view root)) (y (ui-draw-y view root))
         (top (if scrolled (ui-scroll-y scroll) 0))
         (left (if scrolled (ui-scroll-x scroll) 0))
         (visible-w (if scrolled (generix.ui::viewport-width scroll) (ui-w view)))
         (visible-h (if scrolled (generix.ui::viewport-height scroll) (ui-h view)))
         (row-h *review-row-height*) (gutter *review-gutter*)
         (rows (view-rows view))
         (first (max 0 (floor top row-h)))
         (last (min (length rows) (1+ (ceiling (+ top visible-h) row-h))))
         ;; The gutter stays at the left edge of what is visible.
         (gx (+ x left)) (tx (+ x gutter 6))
         (well (theme-well-base theme)) (fg (theme-well-fg theme))
         (old-bg (mix-rgba well (theme-err-fg theme) 0.20))
         (new-bg (mix-rgba well (theme-ok-fg theme) 0.18))
         (old-mark (mix-rgba well (theme-err-fg theme) 0.46))
         (new-mark (mix-rgba well (theme-ok-fg theme) 0.42)))
    (canvas-fill-rect canvas gx (+ y top) visible-w visible-h well)
    (when (zerop (length rows))
      (canvas-draw-text canvas (view-message view) (+ gx 12) (+ y top 12)
                        (theme-muted-fg theme) :font :ui))
    (with-canvas-clip (canvas (+ gx gutter) (+ y top) (max 0 (- visible-w gutter)) visible-h)
      (loop for index from first below last
            for row = (aref rows index)
            for ry = (+ y 3 (* index row-h))
            do (let ((paint (row-paint view row)) (kind (vrow-kind row)))
                 (unless (eq kind :context)
                   (canvas-fill-rect canvas (+ gx gutter) ry visible-w row-h
                                     (if (eq kind :old) old-bg new-bg))
                   (let ((mark (getf paint :mark)))
                     (when mark
                       (canvas-fill-rect canvas (+ tx (car mark)) (+ ry 1)
                                         (- (cdr mark) (car mark)) (- row-h 2)
                                         (if (eq kind :old) old-mark new-mark)))))
                 (loop for (rx text span) in (getf paint :runs)
                       do (canvas-draw-text canvas text (+ tx rx) (+ ry 2)
                                            (if span (syntax-rgba theme span) fg) :font :mono))
                 (loop for (from to note) in (getf paint :underlines)
                       do (canvas-fill-rect canvas (+ tx from) (+ ry row-h -3) (- to from) 2
                                            (note-rgba theme note)))
                 (loop with nx = (+ tx (getf paint :width) 24)
                       for (note . text) in (getf paint :notes)
                       do (let ((label (format nil "~(~A~): ~A" note text)))
                            (canvas-draw-text canvas label nx (+ ry 3) (note-rgba theme note)
                                              :font :ui-small)
                            (incf nx (+ 18 (measure-text label :font :ui-small))))))))
    (canvas-fill-rect canvas gx (+ y top) gutter visible-h (theme-gutter-bg theme))
    (loop for index from first below last
          for row = (aref rows index)
          for ry = (+ y 3 (* index row-h))
          do (let ((kind (vrow-kind row)) (marker (getf (row-paint view row) :marker)))
               (canvas-draw-text canvas (format nil "~4D" (vrow-number row)) (+ gx 4) (+ ry 3)
                                 (theme-muted-fg theme) :font :mono-small)
               (unless (eq kind :context)
                 (canvas-draw-text canvas (if (eq kind :old) "-" "+") (+ gx 42) (+ ry 2)
                                   (if (eq kind :old) (theme-err-fg theme) (theme-ok-fg theme))
                                   :font :mono))
               (when marker
                 (canvas-fill-rect canvas (+ gx 54) (+ ry 6) 7 7 (note-rgba theme marker)))
               (when (and (vrow-hunk row) (eq (vrow-hunk row) (view-hunk view)))
                 (canvas-fill-rect canvas (+ gx gutter -3) ry 3 row-h
                                   (bevel-ramp-base (theme-active-ramp theme))))))))

(defmethod ui-handle-pointer ((view review-view) phase x y button mods)
  (when (eq phase :press)
    (let* ((rows (view-rows view))
           (index (floor (- y (ui-y view) 3) *review-row-height*))
           (row (and (< -1 index (length rows)) (aref rows index))))
      ;; Inspect and splice act on what is under the pointer.
      (setf (ui-object view) (or (and row (row-object view row)) (view-buffer view) view))
      (when (and row (= button 272) (vrow-hunk row) (view-on-select view))
        (funcall (view-on-select view) (vrow-hunk row))
        t))))

(defmethod ui-pointer-action ((view review-view) (button (eql 272)))
  (values :select "Select hunk"))

;;; ---------------------------------------------------------------------------
;;; Reviewer: the tab
;;; ---------------------------------------------------------------------------

(defun reviewer-shown-p (app)
  (eql *reviewer-tab* (ui-selected-index (widget app :tabs))))

(defun review-buffers ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon) append (copy-list (side2-daemon-buffers daemon))))

(defun choose-review-buffer (app)
  "The buffer under review: the user's choice while side2d still has it, else
the first buffer with something to review."
  (let ((buffer (review-buffer app)))
    (if (and buffer
             (member (side2-object-daemon buffer) (side2-daemons))
             (member buffer (side2-daemon-buffers (side2-object-daemon buffer))))
        buffer
        (setf (review-hunk app) nil
              (review-buffer app) (find-if #'side2-buffer-hunks (review-buffers))))))

(defun choose-review-hunk (app buffer)
  (let ((hunks (and buffer (side2-buffer-hunks buffer))))
    (if (member (review-hunk app) hunks)
        (review-hunk app)
        (setf (review-hunk app) (first hunks)))))

(defun sync-review-watch (app buffer)
  "Follow BUFFER's text only while the Reviewer is the tab on screen."
  (let ((wanted (and (reviewer-shown-p app) (not (closed-p app)) buffer)))
    (dolist (old (watched-buffers app))
      (unless (eq old wanted) (side2-unwatch-buffer old)))
    (setf (watched-buffers app) (and wanted (list wanted)))
    (when (and wanted (not (side2-buffer-watched-p wanted)))
      (side2-watch-buffer wanted))))

(defun review-agents ()
  "Agents a note can be sent to: sessions running a harness, busiest first."
  (remove-if (lambda (agent)
               (or (zerop (length (side2-agent-harness agent)))
                   (eq (side2-agent-state agent) :exited)))
             (stable-sort (side2-all-agents) #'< :key #'agent-rank)))

(defun choose-review-target (app)
  (let ((agents (review-agents)) (picked (ui-value (widget app :agents))))
    (cond ((member (review-target app) agents) (review-target app))
          (t (setf (review-target app)
                   (if (member picked agents) picked (first agents)))))))

(defun hunk-lines-text (hunk)
  (let ((preview (side2-hunk-preview hunk)))
    (if (null preview)
        "--"
        (let ((first (1+ (getf preview :first-line))) (old (length (getf preview :old))))
          (cond ((zerop old) (format nil "+~D" first))
                ((= old 1) (format nil "~D" first))
                (t (format nil "~D-~D" first (+ first old -1))))))))

;;; The selectors are narrow, so each row is one cell with what matters most
;;; first; the right end may be clipped.
(defun review-buffer-rows ()
  (loop for buffer in (review-buffers)
        collect (list buffer
                      (format nil "~A~:[~; *~]~[~:;   ~:*~D hunk~:P~]"
                              (display-text (side2-buffer-label buffer) 24)
                              (side2-buffer-dirty-p buffer)
                              (length (side2-buffer-hunks buffer))))))

(defun review-hunk-rows (app buffer)
  (loop for hunk in (and buffer (side2-buffer-hunks buffer))
        for check = (current-check app hunk)
        collect (list hunk
                      (format nil "~A~@[  ~A~]  ~A" (hunk-lines-text hunk)
                              (cond ((not (side2-hunk-open-p hunk))
                                     (string-upcase (side2-hunk-status hunk)))
                                    (check (check-label check)))
                              (side2-hunk-name hunk)))))

(defun review-note-rows (buffer)
  (when buffer
    (append
     (loop for diagnostic in (side2-buffer-diagnostics buffer)
           collect (list diagnostic
                         (format nil "~D:~D  ~A  ~A" (side2-diagnostic-line diagnostic)
                                 (side2-diagnostic-column diagnostic)
                                 (side2-diagnostic-severity-label diagnostic)
                                 (display-text (side2-diagnostic-message diagnostic) 60))))
     (loop for annotation in (side2-buffer-annotations buffer)
           collect (list annotation
                         (format nil "~D  note  ~A" (side2-annotation-line annotation)
                                 (display-text (side2-annotation-text annotation) 60)))))))

(defun review-message (buffer)
  (cond ((not (side2-reviewer-available-p))
         "Restart Generix to load the rebuilt side2 client library.")
        ((null buffer) "No buffer has pending hunks. Pick a buffer to read it.")
        (t (case (side2-buffer-text-state buffer)
             (:loading "Reading the buffer from side2d...")
             (:too-large "This buffer is too large to review here.")
             (:missing "side2d has closed this buffer.")
             (t "Reading the buffer from side2d...")))))

(defun reveal-row (app test)
  "Scroll the buffer view so the first row satisfying TEST is near the top."
  (let* ((view (widget app :review-view))
         (index (position-if test (view-rows view))))
    (when index
      (setf (ui-scroll-y (widget app :review-scroll))
            (max 0 (- (* index *review-row-height*) (* 5 *review-row-height*)))))
    index))

(defun reveal-review-object (app object)
  (typecase object
    (side2-hunk (reveal-row app (lambda (row) (eq object (vrow-hunk row)))))
    (side2-diagnostic
     (reveal-row app (lambda (row) (eql (vrow-line row) (1- (side2-diagnostic-line object))))))
    (side2-annotation
     (reveal-row app (lambda (row) (eql (vrow-line row) (1- (side2-annotation-line object))))))))

(defun select-review-buffer (app buffer)
  (unless (eq buffer (review-buffer app))
    (setf (review-buffer app) buffer (review-hunk app) nil (revealed app) nil
          (review-note app) "")
    (setf (ui-scroll-y (widget app :review-scroll)) 0))
  (refresh app))

(defun select-review-hunk (app hunk reveal)
  (setf (review-hunk app) hunk)
  (when reveal (setf (revealed app) nil))
  (refresh app))

(defun set-enabled (node value)
  (unless (eq (and value t) (and (ui-enabled-p node) t))
    (setf (ui-enabled-p node) (and value t))))

(defun review-chips (app objects)
  (let ((strip (widget app :review-chips)))
    (unless (equal objects (mapcar #'ui-object (ui-children strip)))
      (ui-rebuild-children
       strip (loop for object in objects
                   collect (make-instance 'ui-presentation-chip :object object
                                                                :ptype (present-object object)))))
    (ui-invalidate strip :layout t)))

(defun refresh-reviewer (app)
  (let* ((buffer (choose-review-buffer app))
         (hunk (choose-review-hunk app buffer))
         (proposal (and hunk (side2-hunk-proposal hunk)))
         (check (shown-check app hunk))
         (current (current-check app hunk))
         (target (choose-review-target app))
         (shown (reviewer-shown-p app))
         (idle (null (active-job app)))
         (open (and hunk (side2-hunk-open-p hunk)
                    (side2-daemon-live-p (side2-object-daemon hunk)))))
    (sync-review-watch app buffer)
    ;; The question card gives its room to the review unless an agent is asking.
    (let* ((right (widget app :right))
           (collapse (and shown (null (side2-open-prompts)))))
      (unless (eq collapse (and (generix.ui::split-collapsed-p right) t))
        (setf (generix.ui::split-collapsed-p right) collapse)
        (generix.ui::repair-root (ui-app-root app))))
    (set-rows (widget app :review-buffers) (review-buffer-rows))
    (set-rows (widget app :review-hunks) (review-hunk-rows app buffer))
    (set-rows (widget app :review-notes) (review-note-rows buffer))
    (dolist (entry (list (cons :review-buffers buffer) (cons :review-hunks hunk)))
      (unless (eq (cdr entry) (ui-value (widget app (car entry))))
        (setf (ui-value (widget app (car entry))) (cdr entry))
        (ui-invalidate (widget app (car entry)))))
    (let ((key (list buffer (and buffer (side2-buffer-stamp buffer)) proposal hunk
                     (review-message buffer))))
      (unless (equal key (review-key app))
        (setf (review-key app) key)
        (set-review-model (widget app :review-view) buffer proposal hunk (review-message buffer))))
    (when (and hunk (not (eq hunk (revealed app)))
               (reveal-review-object app hunk))
      (setf (revealed app) hunk))
    ;; The verdict comes first: a narrow window clips the strip from the right.
    (review-chips app (remove nil (list check hunk buffer)))
    (set-enabled (widget app :accept-hunk) open)
    (set-enabled (widget app :reject-hunk) open)
    (set-enabled (widget app :test-hunk)
                 (and open idle (lisp-source-p (side2-buffer-path buffer))
                      (eq (side2-buffer-text-state buffer) :ready)))
    (set-enabled (widget app :accept-reload)
                 (and open idle current (eq (check-state current) :pass)
                      (eq (check-mode current) :generix)))
    (set-enabled (widget app :send-hunk) (and hunk target t))
    (set-text (widget app :send-target)
              (if target (format nil "TO: ~A" (side2-agent-name target)) "TO: no agent"))
    (set-text (widget app :review-status)
              (cond ((plusp (length (review-note app))) (review-note app))
                    ((null buffer) "Nothing is waiting for review.")
                    ((null hunk)
                     (display-text (format nil "~A has no pending hunks." (side2-buffer-label buffer))
                                   120))
                    ((lisp-source-p (side2-buffer-path buffer))
                     "TEST IN SANDBOX compiles the patched file in a worker before you accept.")
                    (t "Accepting edits side2d's buffer. It does not save the file.")))))

(defun hunk-message (app hunk comment)
  "The note SEND TO AGENT pastes: where the hunk is, what it changes, what the
reviewer wrote, and the sandbox verdict if there is a current one."
  (let* ((buffer (side2-hunk-buffer hunk)) (preview (side2-hunk-preview hunk))
         (check (current-check app hunk))
         (text
           (with-output-to-string (out)
             (format out "Review of your proposed change to ~A (~A)~%"
                     (side2-buffer-path buffer) (side2-hunk-name hunk))
             (when (plusp (length comment)) (format out "Reviewer: ~A~%" comment))
             (when preview
               (format out "At line ~D:~%" (1+ (getf preview :first-line)))
               (loop for (line) in (getf preview :old) repeat 40 do (format out "- ~A~%" line))
               (loop for (line) in (getf preview :new) repeat 40 do (format out "+ ~A~%" line)))
             (when (and check (not (eq (check-state check) :running)))
               (format out "Sandbox check: ~A. ~A~%" (check-label check) (check-summary check))
               (loop for detail in (check-details check) repeat 6
                     do (format out "  ~A~%" detail))))))
    (subseq text 0 (min 8000 (length text)))))

(defun review-act (app action)
  "Run one action-bar button on the selected hunk."
  (let ((hunk (review-hunk app)))
    (cond
      ((null hunk) (review-say app "Select a hunk first"))
      (t
       (ecase action
         ((:accept :reject)
          (multiple-value-bind (sent problem)
              (invoke-command (if (eq action :accept) 'accept-hunk 'reject-hunk) hunk)
            (review-say app "~A" (if sent
                                     (format nil "~:[Rejecting~;Accepting~] ~A"
                                             (eq action :accept) (side2-hunk-name hunk))
                                     (or problem "side2d did not take the request")))))
         (:test (return-from review-act (start-sandbox-check app hunk)))
         (:reload (return-from review-act (accept-and-reload app hunk)))
         (:send
          (let ((agent (choose-review-target app)) (input (widget app :review-comment)))
            (if (null agent)
                (review-say app "No agent is running to send this to")
                (multiple-value-bind (sent problem)
                    (invoke-command 'send-to-side2-agent agent
                                    (hunk-message app hunk (ui-value input)))
                  (cond (sent
                         (setf (ui-value input) "")
                         (review-say app "Pasted into ~A's input; it is not submitted until Enter is pressed there"
                                     (side2-agent-name agent)))
                        (t (review-say app "~A" (or problem "side2d did not take the request")))))))))))
    (refresh app)))

(defun cycle-review-target (app)
  (let* ((agents (review-agents))
         (next (second (member (review-target app) agents))))
    (setf (review-target app) (or next (first agents)))
    (refresh app)))

(defun build-reviewer (app)
  "The Reviewer tab: selectors on the left, the buffer and its actions on the right."
  (flet ((action (id text key)
           (control app 'ui-button id :label text
                    :action (lambda (node) (declare (ignore node)) (review-act app key)))))
    (let* ((buffers (control app 'ui-table :review-buffers
                             :headers '("Buffer")
                             :action (lambda (n) (select-review-buffer app (ui-value n)))))
           (hunks (control app 'ui-table :review-hunks :headers '("Pending hunk")
                           :action (lambda (n) (select-review-hunk app (ui-value n) t))))
           (notes (control app 'ui-table :review-notes :headers '("Diagnostics and notes")
                           :action (lambda (n) (reveal-review-object app (ui-value n)))))
           (view (control app 'review-view :review-view
                          :on-select (lambda (hunk) (select-review-hunk app hunk nil))))
           (scroll (control app 'review-scroll :review-scroll :weight 1 :children (list view))))
      (control
       app 'fraction-split :reviewer :fraction 3/10
       :children
       (list (make-instance 'ui-scroll-view :min-w 80 :children (list (column buffers hunks notes)))
             (column (control app 'ui-hstack :review-chips)
                     scroll
                     (strip (action :accept-hunk "ACCEPT HUNK" :accept)
                            (action :reject-hunk "REJECT HUNK" :reject)
                            (action :test-hunk "TEST IN SANDBOX" :test)
                            (action :accept-reload "ACCEPT & RELOAD" :reload))
                     (strip (control app 'ui-button :send-target :label "TO: no agent"
                                     :action (lambda (node) (declare (ignore node))
                                               (cycle-review-target app)))
                            (control app 'ui-text-input :review-comment :weight 1)
                            (action :send-hunk "SEND TO AGENT" :send))
                     (control app 'status-badge :review-status)))))))

(defun ensure-reviewer (app)
  "Give a Mission Control built before the Reviewer existed its fourth tab."
  (unless (widget app :reviewer)
    (let ((tabs (widget app :tabs)))
      (setf (review-key app) nil (revealed app) nil)
      (ui-attach tabs (build-reviewer app))
      (setf (slot-value tabs 'generix.ui::titles) (copy-list *tab-titles*)))))

(defun close-reviewer (app)
  (setf (closed-p app) t)
  (when (active-job app)
    (ignore-errors (generix.workbench-eval:cancel-job (active-job app)))
    (setf (active-job app) nil))
  (loop for (nil evaluator) on (evaluators app) by #'cddr
        do (ignore-errors (generix.workbench-eval:close-evaluator evaluator)))
  (setf (evaluators app) nil)
  (mapc #'side2-unwatch-buffer (shiftf (watched-buffers app) nil)))

;;; ---------------------------------------------------------------------------
;;; Refresh
;;; ---------------------------------------------------------------------------

(defun expand-new-branches (app tree rows)
  "Open each daemon, Space and Tab the first time it appears. The user's later
collapses are theirs to keep."
  (labels ((visit (row)
             (when (cddr row)
               (unless (gethash (first row) (auto-expanded app))
                 (setf (gethash (first row) (auto-expanded app)) t)
                 (pushnew (first row) (generix.ui::tree-expanded tree)))
               (mapc #'visit (cddr row)))))
    (mapc #'visit rows)))

(defun refresh-chips (app)
  "One retained chip per live object of interest: daemons, busy agents, prompts."
  (let* ((objects (append (loop for endpoint in (side2-endpoints)
                                collect (or (endpoint-daemon endpoint) endpoint))
                          (remove-if-not (lambda (agent)
                                           (member (side2-agent-state agent) '(:blocked :working)))
                                         (stable-sort (side2-all-agents) #'< :key #'agent-rank))
                          (side2-open-prompts)))
         (shown (subseq objects 0 (min 6 (length objects))))
         (table (chip-table app)))
    (maphash (lambda (object chip) (declare (ignore chip))
               (unless (member object shown) (remhash object table)))
             table)
    (let ((chips (loop for object in shown
                       collect (or (gethash object table)
                                   (setf (gethash object table)
                                         (make-instance 'ui-presentation-chip :object object
                                                        :ptype (present-object object)))))))
      (unless (equal chips (ui-children (widget app :chips)))
        (ui-rebuild-children (widget app :chips) chips))
      ;; Chip captions are live presentations; their widths follow the model.
      (ui-invalidate (widget app :chips) :layout t))))

(defun current-prompt (app)
  (let ((open (side2-open-prompts)))
    (if (member (selected-prompt app) open)
        (selected-prompt app)
        (setf (selected-prompt app) (first open)))))

(defun answer (app prompt index)
  (multiple-value-bind (sent problem)
      (if (minusp index)
          (invoke-command 'side2-cancel-prompt prompt)
          (invoke-command 'side2-answer-prompt prompt index))
    (setf (note app) (if sent "Answer sent to side2d" (or problem "The answer was not sent")))
    (refresh app)))

(defun refresh-card (app)
  (let* ((prompt (current-prompt app))
         (key (if prompt (list prompt (side2-prompt-status prompt)) (list :idle (note app)))))
    (unless (equal key (card-key app))
      (setf (card-key app) key)
      (ui-rebuild-children
       (widget app :card)
       (if prompt
           (let ((agent (side2-prompt-agent prompt))
                 (open (eq (side2-prompt-status prompt) :open)))
             (append
              (list (apply #'strip
                           (loop for object in (list prompt agent)
                                 when object
                                   collect (make-instance 'ui-presentation-chip :object object
                                                          :ptype (present-object object))))
                    (label (format nil "~A asks:" (if agent (side2-agent-name agent) "An agent")))
                    (make-instance 'wrapped-label
                                   :text (display-text (side2-prompt-question prompt) 400)))
              (loop for option in (side2-prompt-options prompt) for index from 0
                    collect (let ((choice index))
                              (button (format nil "~D   ~A" (1+ index) (display-text option 60))
                                      (lambda () (answer app prompt choice))
                                      :id (list :option index) :enabled-p open
                                      :primary (zerop index))))
              (list (button "Dismiss question" (lambda () (answer app prompt -1))
                            :id :dismiss :enabled-p open)
                    (label (if open "Your answer goes to the waiting agent."
                               "Sending answer to side2d...")))))
           (list (label "No agent is waiting on you.")
                 (make-instance 'wrapped-label :text (note app))))))))

(defun refresh (app)
  (ensure-reviewer app)
  (let ((tree (widget app :tree)) (rows (tree-rows)))
    (expand-new-branches app tree rows)
    (unless (equal rows (ui-rows tree)) (setf (ui-rows tree) rows)))
  (set-rows (widget app :agents) (agent-rows))
  (set-rows (widget app :terminals) (terminal-rows))
  (set-rows (widget app :buffers) (buffer-rows))
  (set-rows (widget app :prompts) (prompt-rows))
  (refresh-chips app)
  (refresh-card app)
  (refresh-reviewer app)
  (let ((endpoint (first (side2-endpoints))))
    (set-text (widget app :link)
              (if endpoint
                  (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 48)
                  "No side2d endpoint"))
    (set-text (widget app :detail)
              (display-text
               (cond ((null endpoint) "Connect to a side2d to see its spaces and agents.")
                     ((plusp (length (endpoint-message endpoint))) (endpoint-message endpoint))
                     (t (multiple-value-bind (blocked working idle prompts) (side2-agent-summary)
                          (format nil "~D blocked   ~D working   ~D idle   ~D open prompt~:P"
                                  blocked working idle prompts))))
               110))))

(defun mission-control-sync (app)
  "Compositor thread only. An unchanged model leaves the retained tree untouched.
While nothing changed this reads one counter, one tab index and one slot."
  (let ((generation (side2-model-generation)) (changed nil))
    (when (active-job app)
      (when (poll-job app) (setf changed t)))
    (let ((tab (ui-selected-index (widget app :tabs))))
      (unless (eql tab (last-tab app))
        (setf (last-tab app) tab
              (seen-generation app) -1)))
    (unless (= generation (the fixnum (seen-generation app)))
      (setf (seen-generation app) generation)
      (refresh app)
      (setf changed t))
    changed))

(defun describe-selection (app object)
  (setf (note app) (nth-value 1 (present-object object)))
  (setf (card-key app) :unset)
  (refresh-card app))

(defmethod initialize-instance :after ((app mission-control-app) &key)
  (let* ((tree (control app 'ui-tree :tree :headers '("Daemons / Spaces / Tabs / Panes")
                        :action (lambda (n) (describe-selection app (ui-value n)))))
         (agents (control app 'ui-table :agents :headers '("Agent" "State" "Detail")
                          :action (lambda (n)
                                    (let* ((agent (ui-value n))
                                           (prompt (find (side2-object-id agent) (side2-open-prompts)
                                                         :key #'side2-prompt-session-id)))
                                      (when prompt (setf (selected-prompt app) prompt))
                                      (describe-selection app agent)))))
         (status (column
                  (control app 'ui-table :terminals :headers '("Terminal" "Size" "Status")
                           :action (lambda (n) (describe-selection app (ui-value n))))
                  (control app 'ui-table :buffers :headers '("Buffer" "Revision" "State")
                           :action (lambda (n) (describe-selection app (ui-value n))))))
         (prompts (control app 'ui-table :prompts :headers '("Prompt" "Agent" "Question")
                           :action (lambda (n)
                                     (setf (selected-prompt app) (ui-value n)
                                           (card-key app) :unset)
                                     (refresh-card app))))
         (tabs (control app 'ui-tab-view :tabs :min-w 120 :min-h 72
                        :titles (copy-list *tab-titles*)
                        :children (append (mapcar #'scroller (list agents status prompts))
                                          (list (build-reviewer app)))))
         (card (make-instance 'ui-scroll-view :weight 1
                              :children (list (control app 'ui-vstack :card))))
         (right (control app 'fraction-split :right :orientation :vertical :fraction 1/2
                         :children (list tabs card)))
         (outer (control app 'fraction-split :outer :fraction 3/10 :weight 1
                         :children (list (make-instance 'ui-scroll-view :min-w 80
                                                        :children (list tree))
                                         right)))
         (toolbar (strip (button "RECONNECT"
                                 (lambda ()
                                   (dolist (endpoint (or (side2-endpoints) (ensure-side2-connection)))
                                     (invoke-command 'side2-reconnect endpoint)))
                                 :id :reconnect)
                         (button "RESNAPSHOT"
                                 (lambda ()
                                   (dolist (endpoint (side2-endpoints))
                                     (invoke-command 'side2-refresh endpoint)))
                                 :id :resnapshot)
                         (control app 'status-badge :link)
                         (control app 'status-badge :detail :weight 1))))
    (ui-attach (ui-app-root app)
               (column toolbar (control app 'ui-hstack :chips) outer))
    (mission-control-sync app)
    (ui-focus (ui-app-root app) tabs)))

(defmethod app-window-closing :after ((app mission-control-app) win)
  (close-reviewer app)
  (when (on-close app) (funcall (shiftf (on-close app) nil) win)))

(define-application side2-mission-control
    (:title "Side2 Mission Control" :default-activity :dev)
  "Watch side2d spaces, tabs and coding agents live, and answer their questions."
  (make-instance 'mission-control-app))
