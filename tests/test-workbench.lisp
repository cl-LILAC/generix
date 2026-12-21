(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:tour #:generix.workbench-tour) (#:ev #:generix.workbench-eval)))
(in-package #:generix.workbench-tests)

(defvar *session*)
(defvar *real-output* nil)
(defvar *app*)
(defvar *win*)
(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun pump (&optional (n 1)) (dotimes (i n) (session-step *session* :timeout-ms (if *real-output* 16 0))))
(defun key (ks &optional (mods 0))
  (let ((backend (session-backend *session*)))
    (hal-inject-key backend 0 ks mods 1)
    (hal-inject-key backend 0 ks mods 0)
    (pump 2)))
(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))
(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))
(defun click-xy (x y &optional (button 272))
  (at x y) (press button 1) (press button 0))
(defun click (node &optional (button 272))
  (click-xy (+ (ui-x node) 5) (+ (ui-y node) 6) button))
(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))
(defun named-row (table name)
  (or (find name (ui-children table) :key #'ui-label-text :test #'string=)
      (find (concatenate 'string "● " name) (ui-children table) :key #'ui-label-text :test #'string=)
      (error "Missing row ~A" name)))
(defun view () (wb:workbench-code *app*))
(defun buffer () (wb:code-buffer (view)))
(defun note-view () (find-id :note-view))
(defun note-buffer () (wb:code-buffer (note-view)))
(defun mode () (wb:workbench-mode *app*))
(defun drawer-open () (wb:drawer-open-p *app*))
(defun showing-p (id)
  "True when the control can be seen and clicked in the current mode."
  (let ((node (find-id id)))
    (and node (generix.ui::eligible-p node (ui-app-root *app*)) (plusp (ui-w node)) t)))
(defun rail (name)
  (click (find-id (ecase name (:code :rail-code) (:repl :rail-repl) (:notes :rail-notes) (:docs :rail-docs))))
  (pump))
(defun drawer-tab (index)
  (let ((tabs (find-id :right)))
    (click-xy (+ (ui-x tabs) (nth index (wb::drawer-tab-edges tabs)) 3) (+ (ui-y tabs) 6))
    (pump)))
(defun replace-code (text)
  (ed:buffer-replace-text (buffer) text)
  (wb::edited (view))
  (pump))
(defun await-state (state)
  (let ((deadline (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop do (pump)
          when (eq state (wb::observed-state *app*)) return t
          when (> (get-internal-real-time) deadline)
            do (error "Expected ~S, got ~S (~S)" state (wb::observed-state *app*) (wb::output-lines *app*))
          do (sleep .005))))
(defun current-chip () (first (ui-children (view))))

(defun allocation-test (&optional (where "Open idle Workbench"))
  (let* ((prev-widget-poll (generix.session::next-widget-poll *session*))
         (quota-pkg (find-package :generix.ai-quota))
         (quota-sym (and quota-pkg (find-symbol "*NEXT-CHECK*" quota-pkg)))
         (quota-bound-p (and quota-sym (boundp quota-sym)))
         (prev-quota-check (and quota-bound-p (symbol-value quota-sym))))
    (unwind-protect
         (progn
           ;; Freeze periodic bar-widget and quota pollers and settle any active
           ;; 450 ms Front Panel Lambda-LED pulse from prior evaluations so a
           ;; timer cannot repaint the Front Panel mid-measurement.
           (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
           (when quota-bound-p
             (setf (symbol-value quota-sym) most-positive-fixnum))
           (let ((fp (session-front-panel *session*)))
             (when fp
               (setf (generix.front-panel::lambda-pulse-until fp) 0)
               (generix.front-panel::update-lambda-led fp)))
           (pump 80)
           (let* ((root (ui-app-root *app*)) (paints (ui-paint-count root)) (uploads (ui-upload-count root)))
             (sb-ext:gc :full t)
             ;; Garbage from compiling in this image has finalizers. Run them here, so
             ;; that SBCL's finalizer thread does not allocate during the count.
             (when (fboundp 'sb-impl::run-pending-finalizers) (funcall 'sb-impl::run-pending-finalizers))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (pump 4096)
               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                 (check (format nil "~A, 4096 session steps: ~D B" where bytes)
                   (and (zerop bytes) (= paints (ui-paint-count root)) (= uploads (ui-upload-count root))))))))
      (setf (generix.session::next-widget-poll *session*) prev-widget-poll)
      (when quota-bound-p
        (setf (symbol-value quota-sym) prev-quota-check)))))

(defun render-allocation-test (id)
  (let ((node (find-id id)) (canvas (native-window-canvas *win*))
        (theme (generix.theme:active-theme)) (root (ui-app-root *app*)))
    (dotimes (i 8) (ui-render node canvas theme root))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 256) (ui-render node canvas theme root))
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "~A, 256 steady renders: ~D B" id bytes) (zerop bytes))))))

;;; ---------------------------------------------------------------------------
;;; Two zones under one header
;;; ---------------------------------------------------------------------------

(declaim (ftype function wait-for-notes))
(defun all-nodes (&optional (node (ui-app-root *app*)))
  (cons node (and (typep node 'ui-container) (mapcan #'all-nodes (copy-list (ui-children node))))))

(defun studio-tests ()
  (let* ((root (ui-app-root *app*)) (split (find-id :inner)) (center (find-id :center))
         (drawer (find-id :right)) (rail (find-id :rail)))
    ;; The full rail grows to fit the widest registered mode, including
    ;; extensions. Labels vary with the active UI font.
    (check "The full mode rail fits its labels beside the workspace and drawer"
      (and (= 112 (ui-min-w rail))
           (= (ui-w rail) (ui-measure rail (ui-w root) (ui-h root)))
           (<= (+ (ui-x rail) (ui-w rail)) (ui-x center))
           (<= (+ (ui-x center) (ui-w center)) (ui-x drawer))
           (eq :code (mode))))
    (check "The drawer is the only tab strip left in the window"
      (equal (list drawer)
             (remove-if-not (lambda (n) (and (typep n 'ui-tab-view) (not (typep n 'wb::deck)))) (all-nodes))))
    (check "Docked, the drawer starts open and leaves the rail and workspace 75% of the window"
      (and (drawer-open) (>= (* 4 (- (ui-w root) (ui-w drawer) 8)) (* 3 (ui-w root)))
           (>= (ui-w drawer) 300)))
    (check "The drawer offers Inspector, Debugger, Buffers, System, Output, IDE and Margin"
      (equal '("Inspector" "Debugger" "Buffers" "System" "Output" "IDE" "Margin") (generix.ui::tab-titles drawer)))
    (flet ((controls () (remove-if-not #'showing-p
                                       '(:eval-form :eval-buffer :target :repl-clear :repl-run
                                         :note-status :new-note :sync-now :reload-notes :tour :refresh-docs))))
      (check "Code shows Eval Form, Eval Buffer and Sandbox/Live"
        (equal '(:eval-form :eval-buffer :target) (controls)))
      (check "REPL is hidden from the mode rail by default while remaining registered"
        (and (not (wb:workbench-show-repl-in-rail-p))
             (wb:find-workbench-mode :repl)
             (not (showing-p :rail-repl))
             (showing-p :rail-code)
             (showing-p :rail-notes)
             (showing-p :rail-docs)))
      (invoke-command 'wb:open-workbench-shell nil) (pump)
      (check "open-workbench-shell opens REPL, shows Clear/Run, and temporarily reveals its rail button"
        (and (eq :repl (mode)) (equal '(:repl-clear :repl-run) (controls))
             (eq (find-id :shell-input) (ui-focused-node root))
             (showing-p :rail-repl)))
      (rail :notes)
      (check "Leaving REPL hides its rail button again while Notes shows sync controls"
        (and (eq :notes (mode)) (not (showing-p :rail-repl))
             (equal '(:note-status :new-note :sync-now :reload-notes) (controls))))
      (setf (setting-value :workbench-show-repl-in-rail :by :test) t) (pump)
      (check "Enabling :workbench-show-repl-in-rail immediately shows :rail-repl on the rail"
        (showing-p :rail-repl))
      (rail :repl)
      (check "With :workbench-show-repl-in-rail enabled, clicking the rail button opens REPL"
        (and (eq :repl (mode)) (equal '(:repl-clear :repl-run) (controls))
             (eq (find-id :shell-input) (ui-focused-node root))))
      (setf (setting-value :workbench-show-repl-in-rail :by :test) nil) (pump)
      (rail :docs)
      (check "The rail opens Docs, whose header shows Tour and Refresh, and REPL hides again"
        (and (eq :docs (mode)) (not (showing-p :rail-repl))
             (equal '(:tour :refresh-docs) (controls))
             (eq (find-id :docs-filter) (ui-focused-node root))))
      (check "Dock, Drawer and ? stay pinned on the right in every mode"
        (and (every #'showing-p '(:dock :drawer :keys))
             (< (ui-x (find-id :status)) (ui-x (find-id :dock)) (ui-x (find-id :drawer)) (ui-x (find-id :keys)))
             (equal "?" (ui-label-text (find-id :keys)))))
      (rail :code)
      (check "The rail returns to Code and focuses the editor"
        (and (eq :code (mode)) (eq (view) (ui-focused-node root))
             (equal '(:eval-form :eval-buffer :target) (controls))))
      (key #x33 #x04)
      (check "Ctrl+3 shows Notes from the keyboard" (eq :notes (mode)))
      (key #x31 #x04)
      (check "Ctrl+1 shows Code again" (and (eq :code (mode)) (eq (view) (ui-focused-node root)))))
    (let ((sash (ui-sash-position split)) (text (ed:buffer-text (buffer))))
      (key #x5c #x04)
      (check "Ctrl+\\ collapses the drawer and gives the workspace all of its width"
        (and (not (drawer-open)) (not (showing-p :right))
             (= (ui-w center) (- (ui-w split) 8)) (eq (view) (ui-focused-node root))
             (equal text (ed:buffer-text (buffer)))))
      (key #x5c #x04)
      (check "Ctrl+\\ brings the drawer back at its old width"
        (and (drawer-open) (showing-p :right) (= sash (ui-sash-position split))))
      (click (find-id :drawer)) (pump)
      (check "[DRAWER] collapses the drawer" (not (drawer-open)))
      (click-xy (+ (ui-x split) (ui-w split) -4) (+ (ui-y split) 80)) (pump)
      (check "A click on the collapsed drawer's edge opens it" (drawer-open))
      (click (find-id :drawer)) (pump) (click (find-id :drawer)) (pump)
      (check "[DRAWER] opens it again" (and (drawer-open) (= sash (ui-sash-position split))))
      (let ((x (+ (ui-x split) sash 3)) (y (+ (ui-y split) 80)))
        (at x y) (press 272 1) (at (- x 18) y) (press 272 0)
        (check "Real pointer capture drags the drawer's sash" (= (- sash 18) (ui-sash-position split)))
        (at (- x 18) y) (press 272 1) (at x y) (press 272 0)
        (check "Dragging it back restores the width" (= sash (ui-sash-position split)))))
    (wait-for-notes)))

(defun navigation-tests ()
  (drawer-tab 3)
  (let* ((tree (find-id :explorer))
         (scroll (loop for p = (ui-parent tree) then (ui-parent p)
                       while p when (typep p 'ui-scroll-view) return p)))
    (check "The System tab lists the live registries" (and (showing-p :explorer) (named-row tree "Packages")))
    (click (named-row tree "Packages"))
    (let ((row (named-row tree "GENERIX.UI")))
      (check "System expands the live Generix packages" row)
      (when scroll
        (setf (ui-scroll-y scroll) (max 0 (- (ui-y row) (ui-y scroll) 40)))
        (pump))
      (click row))
    (check "Selecting a package presents the live package in the Inspector tab"
      (and (eq (find-package :generix.ui) (tour:inspector-object (wb::inspector *app*)))
           (zerop (ui-selected-index (find-id :right)))))
    (drawer-tab 3)
    (when scroll
      (setf (ui-scroll-y scroll) 0)
      (pump))
    (click (named-row tree "Packages"))
    (click (named-row tree "Windows"))
    (check "System contains the live Workbench window"
      (find (window-entry *win*) (ui-children tree) :key #'ui-object)))
  (check "The first lesson opens in Code with its prompt and Run buttons above the editor"
    (and (showing-p :lesson-bar) (showing-p :run-sandbox)
         (search "Your first form" (ui-label-text (find-id :lesson-title)))
         (search "Run the sum" (ui-label-text (find-id :prompt)))))
  (replace-code "(+ 40 2)")
  (click (find-id :run-sandbox))
  (await-state :ok)
  (check "Tour sandbox result is an inline worker proxy"
    (and (typep (ui-object (current-chip)) 'generix.worker:worker-eval-result)
         (string= "42" (generix.worker:worker-eval-result-value-str (ui-object (current-chip))))))
  (click (find-id :revert))
  (check "Tour Revert restores the snippet and removes its obsolete chip"
    (and (equal "(+ 20 22)" (ed:buffer-text (buffer))) (null (current-chip))))
  (rail :docs)
  (click (find-id :tour)) (pump)
  (check "Docs holds the Guided Tour behind its Tour button"
    (and (showing-p :cards) (not (showing-p :docs-items)) (= 8 (length (ui-rows (find-id :cards))))))
  (let ((lesson (buffer)))
    (click (named-row (find-id :cards) "Teach Lisp a function")) (pump)
    (check "Choosing a lesson opens it in Code under its own prompt"
      (and (eq :code (mode)) (not (eq lesson (buffer))) (showing-p :lesson-bar)
           (search "Teach Lisp a function" (ui-label-text (find-id :lesson-title)))
           (search "defun square" (ed:buffer-text (buffer)))))
    (drawer-tab 2)
    (check "The Buffers tab lists both lesson documents"
      (and (find lesson (ui-children (find-id :buffers)) :key #'ui-object)
           (find (buffer) (ui-children (find-id :buffers)) :key #'ui-object)))
    (click (find lesson (ui-children (find-id :buffers)) :key #'ui-object)) (pump)
    (check "Selecting a buffer shows it and its lesson again"
      (and (eq lesson (buffer)) (search "Your first form" (ui-label-text (find-id :lesson-title)))))
    (click (first (ui-children (ui-parent (find-id :buffers))))) (pump)
    (check "A new scratch buffer hides the lesson strip"
      (and (not (eq lesson (buffer))) (not (showing-p :lesson-bar)) (eq :code (mode))))
    (wb::select-buffer *app* lesson) (pump))
  (rail :docs)
  (click (find-id :tour)) (pump)
  (check "The Tour button returns Docs to the Examiner" (and (showing-p :docs-items) (not (showing-p :cards))))
  (rail :code)
  (drawer-tab 0))

(defclass inspector-fixture () ((empty :initform nil) (unbound)))
(defun code-tests ()
  (replace-code "(list)")
  (click-xy (+ (ui-x (view)) wb::+gutter+ (* 5 (wb::advance))) (+ (ui-y (view)) 6))
  (check "Code click maps to the requested column" (= 5 (ed:buffer-cursor-col (buffer))))
  (key (char-code #\X))
  (check "Typing inserts at the cursor" (equal "(listX)" (ed:buffer-text (buffer))))
  (key #x7a #x04)
  (click (find-id :target))
  (check "The Sandbox/Live button names the evaluation target" (equal "LIVE" (ui-label-text (find-id :target))))
  (click (find-id :eval-form))
  (await-state :ok)
  (let ((chip (current-chip)))
    (check "Inline live NIL presentation leaves document text intact"
      (and (ui-object-bound-p chip) (null (ui-object chip)) (equal "(list)" (ed:buffer-text (buffer)))))
    (key #x5c #x04)
    (click chip 273)
    (check "Right-click inspects NIL and opens the collapsed drawer on the Inspector"
      (and (wb::inspector *app*) (null (tour:inspector-object (wb::inspector *app*)))
           (drawer-open) (zerop (ui-selected-index (find-id :right)))))
    (click chip 274)
    (check "Middle-click inserts an evaluable, package-qualified live handle"
      (let* ((*read-eval* nil) (pos (search "(generix.workbench:result-object " (ed:buffer-text (buffer)))))
        (and pos (null (eval (read-from-string (ed:buffer-text (buffer)) t nil :start pos)))))))
  (replace-code "(make-instance 'generix.workbench-tests::inspector-fixture)")
  (click (find-id :eval-buffer)) (await-state :ok) (click (current-chip) 273)
  (let ((table (find-id :slots)))
    (check "Inspector table distinguishes NIL from an unbound slot"
      (and (tour:row-bound-p (ui-object (named-row table "EMPTY")))
           (not (tour:row-bound-p (ui-object (named-row table "UNBOUND"))))))
    (click (named-row table "EMPTY"))
    (check "Slot selection drills down and records a breadcrumb"
      (and (null (tour:inspector-object (wb::inspector *app*)))
           (search "EMPTY" (ui-label-text (find-id :crumbs)))))
    (click (first (ui-children (ui-parent (find-id :crumbs)))))
    (check "Back restores the parent object" (typep (tour:inspector-object (wb::inspector *app*)) 'inspector-fixture))))

(defun debugger-timeout-test ()
  (let ((owner (ev:make-evaluator)))
    (unwind-protect
         (let ((job (ev:submit-evaluation owner
                       "(restart-case (error \"choose\") (continue () (sleep 5)))"
                       :target :live :timeout 0.4)))
           (loop repeat 1000 until (eq :stopped (getf (ev:job-snapshot job) :state)) do (sleep .002))
           (sleep .5)
           (let* ((snapshot (ev:job-snapshot job))
                  (row (find "CONTINUE" (getf (getf snapshot :stop) :restarts)
                             :key (lambda (r) (getf r :name)) :test #'equal)))
             (check "A debugger stop outlives the running time budget"
               (and row (eq :stopped (getf snapshot :state)) (null (ev::job-timer job))))
             (check "The debugger resumes the budget when the chosen restart runs"
               (ev:resume-job job (getf snapshot :id) (getf snapshot :generation) (getf row :index))))
           (loop repeat 1000 while (eq :running (getf (ev:job-snapshot job) :state)) do (sleep .002))
           (check "A resumed job can still time out" (eq :timed-out (getf (ev:job-snapshot job) :state))))
      (ev:close-evaluator owner))))

(defun restart-tests (target)
  (unless (eq target (wb::run-target *app*)) (click (find-id :target)))
  (replace-code "(restart-case
  (restart-case (error \"Pick a branch\")
    (choose () :report \"Inner branch\" 11))
  (choose () :report \"Outer branch\" 22))")
  (key #x5c #x04)
  (check (format nil "~A: no Cancel button and no drawer before the evaluation" target)
    (and (not (drawer-open)) (not (showing-p :cancel))))
  (click (find-id :eval-buffer)) (await-state :stopped)
  (let* ((buttons (remove-if-not (lambda (n) (and (consp (ui-id n)) (eq (car (ui-id n)) :restart)))
                                 (ui-children (find-id :stop))))
         (outer (find-if (lambda (n) (search "Outer branch" (ui-label-text n))) buttons)))
    (check (format nil "~A stop opens the collapsed drawer on the Debugger and offers Cancel" target)
      (and (drawer-open) (= 1 (ui-selected-index (find-id :right))) (showing-p :cancel)))
    (check (format nil "~A debugger shows distinct same-named choices and stack" target)
      (and (= 2 (count-if (lambda (n) (search "CHOOSE" (ui-label-text n))) buttons))
           (find "Backtrace" (ui-children (find-id :stop)) :test #'equal :key #'ui-label-text)))
    (click outer) (await-state :ok)
    (check (format nil "~A resumes selected outer restart" target)
      (and (search "22" (ui-label-text (current-chip))) (not (showing-p :cancel)))))
  (replace-code "(* 2 (restart-case (error \"Missing factor\") (use-value (n) n)))")
  (click (find-id :eval-buffer)) (await-state :stopped)
  (click (find-id :restart-value)) (key #x32) (key #x31)
  (click (find-if (lambda (n) (search "USE-VALUE  /" (ui-label-text n))) (ui-children (find-id :stop))))
  (await-state :ok)
  (check (format nil "~A USE-VALUE input resumes the suspended calculation" target)
    (search "42" (ui-label-text (current-chip)))))

(defun edit-during-stop ()
  (replace-code "(restart-case (error \"Edit before resuming\") (continue () 42))")
  (click (find-id :eval-form)) (await-state :stopped)
  (click (view)) (key #x20)
  (let ((edited (ed:buffer-text (buffer))))
    (click (find-if (lambda (node) (uiop:string-prefix-p "CONTINUE " (ui-label-text node)))
                    (ui-children (find-id :stop))))
    (await-state :ok)
    (check "Editing while stopped preserves the new revision and logs the older result"
      (and (null (current-chip)) (equal edited (ed:buffer-text (buffer)))
           (search "42" (first (wb::output-lines *app*)))))
    (drawer-tab 4)
    (check "The Output tab lists the evaluation"
      (and (showing-p :output) (search "42" (ui-label-text (first (ui-children (find-id :output)))))))
    (drawer-tab 0)))

(defun scroll-test ()
  (replace-code (format nil "~{~A~%~}" (loop for i below 64 collect (format nil "(list ~D)" i))))
  (ui-handle-scroll (view) 0 1 1) (pump)
  (let ((first (ed:buffer-scroll-line (buffer))))
    (click (view))
    (check "Click-to-cursor follows the scrolled code viewport"
      (and (plusp first) (= first (ed:buffer-cursor-line (buffer)))))))

(defun doc-section (section) (click (find-id (list :docs section))))
(defun doc-rows () (ui-rows (find-id :docs-items)))
(defun filter-docs (text) (setf (ui-value (find-id :docs-filter)) text) (pump))

(defun docs-tests ()
  (let ((prior (buffer)) (source-command (find-command 'open-editor)))
    (check "Exported Docs command opens the singleton Workbench"
      (and (eq *win* (invoke-command 'wb:open-workbench-docs nil)) (eq :docs (mode))))
    (pump)
    (loop for (section object) in
          (list (list :protocols (find-protocol 'generix.hal:display-backend))
                (list :apps (find-application 'wb:lisp-workbench))
                (list :settings (find-setting :window-gap))
                (list :commands source-command)
                (list :keymaps (find-keymap :global-wm))
                (list :workers (first (generix.worker:list-workers))))
          do (doc-section section)
             (check (format nil "Docs ~A presents current registry entries" section)
               (and (eq section (wb::docs-section *app*))
                    (if object (assoc object (doc-rows))
                        (search "No active" (ui-label-text (find-id :docs-context))))))
             (when object
               (generix.ui::activate (find object (ui-children (find-id :docs-items)) :key #'ui-object))
               (generix.ui::activate (find-id :doc-source)) (pump)
               (multiple-value-bind (path operator name) (tour::doc-definition object)
                 (declare (ignore name))
                 (check (format nil "~A entry visits its defining form" section)
                   (and (eq :code (mode))
                        (equal (truename path) (ed:buffer-pathname (buffer)))
                        (search operator (aref (ed:buffer-lines (buffer)) (ed:buffer-cursor-line (buffer)))
                                :test #'char-equal))))
               (invoke-command 'wb:open-workbench-docs *app*) (pump)))
    (wb::select-buffer *app* prior)
    (invoke-command 'wb:open-workbench-docs *app*) (pump)
    (doc-section :commands)
    (click (find-id :docs-filter))
    (loop for ch across "OpEn-EdItOr" do (key (char-code ch)))
    (check "Typing filters command documentation case-insensitively"
      (and (= 1 (length (doc-rows))) (eq source-command (caar (doc-rows)))))
    (key #x5c #x04)
    (let ((row (first (ui-children (find-id :docs-items)))))
      (click row)
      (check "Docs chip selects the actual descriptor and opens the Inspector for it"
        (and (typep row 'ui-presentation-chip) (eq source-command (tour:inspector-object (wb::inspector *app*)))
             (drawer-open) (zerop (ui-selected-index (find-id :right))) (ui-enabled-p (find-id :doc-source))))
      (click row 274)
      (check "Middle click splices an evaluable reference into the current buffer"
        (let* ((text (ed:buffer-text prior)) (at (search "(generix.workbench:result-object " text)))
          (and (eq prior (buffer)) (eq :code (mode))
               at (eq source-command (eval (read-from-string text t nil :start at)))))))
    (invoke-command 'wb:open-workbench-docs *app*) (pump)
    (click (first (ui-children (find-id :docs-items))) 273)
    (click (find-id :doc-source))
    (check "Open Source visits the defining command line inside the Workbench"
      (and (eq :code (mode)) (eq (view) (ui-focused-node (ui-app-root *app*)))
           (equal (truename (command-source-location source-command)) (ed:buffer-pathname (buffer)))
           (search "(define-command open-editor " (aref (ed:buffer-lines (buffer)) (ed:buffer-cursor-line (buffer))))
           (null (session-editor-win *session*))))
    (click (find-id :keys))
    (check "? opens shortcuts and unfiltered live keymaps"
      (and (eq :docs (mode)) (eq :keymaps (wb::docs-section *app*)) (equal "" (ui-value (find-id :docs-filter)))
           (search "keymaps" (nth-value 1 (ui-mouse-doc (find-id :keys))))
           (every (lambda (key) (find key (ui-rows (find-id :shortcuts)) :key #'second :test #'string=))
                  '("Ctrl+1 / 2 / 3 / 4" "Ctrl+\\" "Ctrl+Enter" "Ctrl+S" "Ctrl+Z" "Tab / Shift+Tab"
                    "Middle-click" "Right-click"))))
    (let* ((km (find-keymap :global-wm)) (ks #x1008ffff) (mods #x41)
           (key (cons mods ks)) (saved (gethash key (keymap-bindings km))) (chord (format-key-chord mods ks)))
      (unwind-protect
           (progn (filter-docs chord) (bind-key km mods ks 'open-editor) (pump)
                  (check "An open Docs page discovers a new WM binding"
                    (and (equal chord (second (first (doc-rows)))) (eq source-command (caar (doc-rows)))))
                  (bind-key km mods ks 'open-workbench) (pump)
                  (check "Rebinding the same chord refreshes its command"
                    (eq (find-command 'open-workbench) (caar (doc-rows)))))
        (if saved (setf (gethash key (keymap-bindings km)) saved) (unbind-key km mods ks))))
    (filter-docs "")
    (click (find-id :refresh-docs)) (pump)
    (check "Refresh reads the registries again" (assoc (find-keymap :global-wm) (doc-rows)))
    (allocation-test "Idle Docs")
    (wb::select-buffer *app* prior) (pump)))

(defun new-tour-tests ()
  (let ((original (wb::selected-lesson *app*)))
    (flet ((select (id)
             (generix.ui::activate (find id (ui-children (find-id :cards))
                                        :key (lambda (n) (tour:card-id (ui-object n))))))
           (run ()
             (generix.ui::activate (find-id :run-live)) (await-state :ok)
             (ui-object (current-chip)))
           (revert () (generix.ui::activate (find-id :revert)) (pump)))
      (select :functions) (pump)
      (let* ((owner (tour:lesson-evaluator (wb::selected-lesson *app*)))
             (prior (ev::evaluator-current owner)))
        ;; Use a harmless probe even if the regression returns.
        (replace-code "(+ 20 22)")
        (click (find-id :target))
        (dolist (id '(:eval-form :eval-buffer))
          (wb::status *app* "Ready")
          (click (find-id id))
          (check (format nil "~A refuses LIVE on a sandbox-only lesson before submission" id)
            (and (search "RUN SANDBOX" (ui-label-text (find-id :status)))
                 (null (wb::active-job *app*)) (eq prior (ev::evaluator-current owner)))))
        (click (find-id :run-sandbox))
        (await-state :ok)
        (check "The suggested lesson button runs the same text in the sandbox"
          (typep (ui-object (current-chip)) 'generix.worker:worker-eval-result)))
      (select :keymaps) (pump)
      (click (find-id :target))
      (click (find-id :eval-buffer))
      (check "A live-only lesson suggests RUN LIVE"
        (and (search "RUN LIVE" (ui-label-text (find-id :status)))
             (null (wb::active-job *app*))))
      (let ((expected (find-command 'wb:toggle-super-workbench)))
        (check "Super+E resolves the actual Workbench command in the Keybinding Tour"
          (and expected (eq expected (run)))))
      (multiple-value-bind (cmd arg bound-p) (lookup-key :global-wm #x40 #x65)
        (unwind-protect
             (progn
               (bind-key :global-wm #x40 #x65 'open-editor)
               (let ((expected (find-command 'open-editor)))
                 (check "The same lesson follows a changed binding"
                   (and expected (eq expected (run))))))
          (if bound-p (bind-key :global-wm #x40 #x65 cmd arg)
              (unbind-key :global-wm #x40 #x65))))
      ;; The selected lesson is remembered even when its strip is hidden.
      (wb::select-buffer *app* (ed:make-editor-buffer :text "(+ 20 22)"))
      (pump)
      (click (find-id :target))
      (click (find-id :eval-buffer))
      (await-state :ok)
      (check "A scratch buffer can use SANDBOX after a LIVE-only lesson"
        (typep (ui-object (current-chip)) 'generix.worker:worker-eval-result))
      (select :themes)
      (let ((theme (setting-value :active-theme)) (backdrop (setting-value :backdrop-pattern)))
        (unwind-protect
             (let ((first (progn (run) (setting-value :active-theme))))
               (run)
               (check "Theme preview alternates Genera BeOS and Amiga Workbench"
                 (equal '(:amiga-wb3 :genera-beos)
                        (sort (list first (setting-value :active-theme)) #'string<))))
          (revert))
        (check "Theme Revert restores the recorded theme and backdrop"
          (and (eq theme (setting-value :active-theme)) (eq backdrop (setting-value :backdrop-pattern)))))
      (select :workspace)
      (let ((old (list-window-rules)) (activities (list-activities))
            (before (engine-active-activity (session-engine *session*))))
        (unwind-protect
             (destructuring-bind (activity rules) (run)
               (let ((name (activity-name activity)))
                 (check "Activity Tour returns a live descriptor and a matching routing rule"
                   (and (member activity (list-activities)) (eq name (getf (cdr (assoc name rules)) :activity))
                        (eq name (getf (cdr (assoc name (match-window-rules "tour.notebook" ""))) :activity))))
                 (check "Repeating the lesson reuses its Activity" (eq activity (first (run))))))
          (revert))
        (check "Workspace Revert removes only the Tour rule and Activity"
          (and (equal activities (list-activities)) (equal old (list-window-rules))
               (eq before (engine-active-activity (session-engine *session*))))))
      (let* ((activity (first (run))) (name (activity-name activity)))
        (unwind-protect
             (progn
               (generix.session::register-window-rule name :app-id "personal.notes" :activity name)
               (revert)
               (check "Revert preserves an edited rule and the Activity it references"
                 (and (member activity (list-activities))
                      (assoc name (match-window-rules "personal.notes" "")))))
          (remove-window-rule name)
          (delete-activity name :session *session*)))
      (wb::select-card *app* (tour:lesson-card original))
      (setf (wb::run-target *app*) :live)
      (pump))))

(defun lifecycle-tests ()
  (replace-code "(error \"Reload this stop\")")
  (click (find-id :eval-buffer)) (await-state :stopped)
  (invoke-command 'wb:open-workbench-docs nil) (pump)
  (let ((b (buffer)) (sash (ui-sash-position (find-id :inner))) (job (wb::active-job *app*)))
    (check "reload-generix succeeds with a parked Workbench" (invoke-command 'reload-generix nil))
    (await-state :reloaded)
    (check "Live reload preserves the Docs workspace and the editor buffer"
      (and (eq :docs (mode)) (eq b (buffer))
           (assoc (find-keymap :global-wm) (doc-rows))))
    (check "Reload retains document, drawer and sash and expires the live restart ticket"
      (and (eq b (buffer)) (drawer-open) (= sash (ui-sash-position (find-id :inner)))
           (not (ev:resume-job job (ev:job-id job) 1 0)))))
  (key #x5c #x04)
  (session-step-guarded *session* :step-fn (lambda (s) (declare (ignore s)) (error "Workbench incident test")))
  (pump 2)
  (check "Pre-unwind compositor incident opens the Debugger and the next frame renders"
    (let ((incident (first (session-incidents *session*))))
      (and (getf incident :frames) (equal (getf incident :message) "Workbench incident test")
           (eq incident (first (wb::incidents *app*))) (find-id :incidents)
           (drawer-open) (= 1 (ui-selected-index (find-id :right)))
           (zerop (count-if (lambda (n) (consp (ui-id n))) (ui-children (find-id :stop))))))))

;;; ---------------------------------------------------------------------------
;;; REPL
;;; ---------------------------------------------------------------------------

(defun shell-eval (source)
  (let ((field (find-id :shell-input)))
    (ui-focus (ui-app-root *app*) field)
    (setf (ui-value field) source)
    (key #xff0d)
    (await-state :ok)
    (let* ((rows (generix.shell::shell-rows (wb::shell-model *app*)))
           (row (car (last (ui-children rows)))))
      (first (ui-children (second (ui-children row)))))))

(defun repl-tests ()
  (invoke-command 'wb:open-workbench-shell nil) (pump)
  (let ((model (wb::shell-model *app*)))
    (check "The transcript fills the REPL workspace above its command line"
      (and (eq :repl (mode)) (> (ui-h (generix.shell::shell-view model)) (/ (ui-h (find-id :center)) 2))
           (not (ui-visible-p (generix.shell::shell-submit model)))))
    (let ((chip (shell-eval "(+ 20 22)")))
      (check "REPL produces a clickable live integer" (and (typep chip 'ui-presentation-chip) (= 42 (ui-object chip))))
      (key #x5c #x04)
      (click chip)
      (check "A REPL result click inspects the original object in the reopened drawer"
        (and (eql 42 (tour:inspector-object (wb::inspector *app*))) (drawer-open))))
    (let ((chip (shell-eval "(list)")))
      (click chip 273)
      (check "A NIL REPL result can be inspected"
        (and (ui-object-bound-p chip) (null (tour:inspector-object (wb::inspector *app*))))))
    (ui-focus (ui-app-root *app*) (find-id :shell-input))
    (key #xff52)
    (check "REPL history recalls the previous form" (equal "(list)" (ui-value (find-id :shell-input))))
    (setf (ui-value (find-id :shell-input)) "(* 6 7)")
    (click (find-id :repl-run)) (await-state :ok)
    (check "Interactive live REPL jobs have no kill budget"
      (null (ev::job-remaining (ev::evaluator-current (wb::evaluator *app*)))))
    (check "The header's Run evaluates the command line"
      (find "(* 6 7)" (generix.shell:shell-app-lines model) :key #'generix.shell::shell-line-raw :test #'search))
    (setf (ui-value (find-id :shell-input)) "printf 'hello from the Workbench\\n'")
    (key #xff0d)
    (loop repeat 1000 while (generix.shell:shell-app-active-job model) do (pump) (sleep .002))
    (check "The embedded Shell drains real PTY output and retains a typed job result"
      (and (find "hello from the Workbench" (generix.shell:shell-app-lines model)
                 :key #'generix.shell::shell-line-raw :test #'equal)
           (eq :done (generix.shell:shell-job-status (first (generix.shell:shell-app-jobs model))))))
    (setf (ui-value (find-id :shell-input)) "sleep 30")
    (key #xff0d) (pump 2)
    (check "Run becomes Interrupt while a command is running"
      (and (generix.shell:shell-app-active-job model) (equal "INTERRUPT" (ui-label-text (find-id :repl-run)))))
    (click (find-id :repl-run))
    (loop repeat 2500 while (generix.shell:shell-app-active-job model) do (pump) (sleep .002))
    (pump 2)
    (check "Interrupt stops the command and the button offers Run again"
      (and (null (generix.shell:shell-app-active-job model)) (equal "RUN" (ui-label-text (find-id :repl-run)))))
    (click (find-id :repl-clear)) (pump)
    (check "Clear empties the transcript and keeps the keyboard on the command line"
      (and (zerop (length (generix.shell:shell-app-lines model)))
           (eq (find-id :shell-input) (ui-focused-node (ui-app-root *app*)))))))

;;; ---------------------------------------------------------------------------
;;; Notes. The Switchyard below is a table in this process, and every page is a
;;; file in a temporary directory. Nothing here reads the user's notebook.
;;; ---------------------------------------------------------------------------

(defvar *sw-lock* (sb-thread:make-mutex :name "Fake Switchyard"))
(defvar *sw-notes* nil "Each note is (id title content revision).")
(defvar *sw-calls* nil "Each call is (operation id expected-revision), newest first.")
(defvar *sw-offline* nil)
(defvar *sw-gate* nil "A semaphore that parks the next request.")
(defvar *now* 0 "Milliseconds on the injected notes clock.")

(defun fake-switchyard (op &key id title content revision)
  (let ((gate (sb-thread:with-mutex (*sw-lock*) (shiftf *sw-gate* nil))))
    (when gate (assert (sb-thread:wait-on-semaphore gate :timeout 10))))
  (sb-thread:with-mutex (*sw-lock*)
    (push (list op id revision) *sw-calls*)
    (when *sw-offline* (error "Could not reach Switchyard"))
    (flet ((page (note)
             (wb:make-page :kind :switchyard :id (first note) :title (second note)
                           :revision (princ-to-string (fourth note)))))
      (ecase op
        (:list (append (mapcar #'page *sw-notes*)
                       (list (wb:make-page :kind :artifact :id "demo" :title "Demo artifact"))))
        (:read (let ((note (or (assoc id *sw-notes* :test #'equal) (error "No note ~A" id))))
                 (values (third note) (princ-to-string (fourth note)))))
        (:publish
         (let ((note (and id (or (assoc id *sw-notes* :test #'equal) (error "No note ~A" id)))))
           (cond (note
                  (when (and revision (not (equal revision (princ-to-string (fourth note)))))
                    ;; Opaque for the structural (read-after-error) conflict test.
                    (error "Update refused for ~A" id))
                  (setf (third note) content)
                  (incf (fourth note)))
                 (t (setf note (list (format nil "note-~D" (1+ (length *sw-notes*))) title content 1)
                          *sw-notes* (append *sw-notes* (list note)))))
           (page note)))))))

(defun sw-count (op &optional (id nil id-p))
  (sb-thread:with-mutex (*sw-lock*)
    (count-if (lambda (call) (and (eq op (first call)) (or (not id-p) (equal id (second call))))) *sw-calls*)))
(defun sw-note (id) (sb-thread:with-mutex (*sw-lock*) (copy-list (assoc id *sw-notes* :test #'equal))))
(defun sw-content (id) (third (sw-note id)))

(defun write-fixture (relative text)
  (let ((path (merge-pathnames relative wb:*notes-dir*)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string text s))))

(defun file-write-tests ()
  (let ((old (buffer))
        (a (merge-pathnames "original.txt" wb:*notes-dir*))
        (b (merge-pathnames "second draft.txt" wb:*notes-dir*))
        (c (merge-pathnames "scratch.txt" wb:*notes-dir*)))
    (flet ((ex (raw) (ed::%execute-ex-command (view) nil nil raw) (pump)))
      (write-fixture "original.txt" "first")
      (wb::open-document *app* a)
      (replace-code "second")
      (ex (format nil "w ~A" b))
      (check ":w <new path> creates and visits the new file, preserving the old one"
        (and (equal "first" (uiop:read-file-string a)) (equal "second" (uiop:read-file-string b))
             (equal (ed:buffer-pathname (buffer)) (truename b))
             (not (ed:buffer-modified-p (buffer)))
             (search "second draft.txt" (ui-label-text (find-id :document-name)))))
      (replace-code "third")
      (ex (format nil "write ~A" a))
      (check "An existing Save As target leaves both files and the dirty buffer intact"
        (and (equal "first" (uiop:read-file-string a)) (equal "second" (uiop:read-file-string b))
             (equal (ed:buffer-pathname (buffer)) (truename b))
             (ed:buffer-modified-p (buffer))))
      (ex "w")
      (check "Plain :w continues at the new destination"
        (and (equal "third" (uiop:read-file-string b)) (not (ed:buffer-modified-p (buffer)))))
      (write-fixture "second draft.txt" "other")
      (replace-code "edits")
      (ex "w")
      (check "An ordinary write catches a same-size edit on disk"
        (and (equal "other" (uiop:read-file-string b)) (ed:buffer-modified-p (buffer))))
      (ui-handle-key (view) 0 #x53 5 1)
      (check "Explicit Ctrl+Shift+S advances the saved version"
        (and (equal "edits" (uiop:read-file-string b))
             (not (ed:buffer-modified-p (buffer))) (wb::save-document *app* (buffer))))
      (wb::select-buffer *app* (ed:make-editor-buffer :text "scratch"))
      (ex (format nil "write ~A" c))
      (check "An unnamed buffer can acquire a file with :write"
        (and (equal "scratch" (uiop:read-file-string c))
             (equal (truename c) (ed:buffer-pathname (buffer)))))
      (wb::select-buffer *app* old))))

(defun wait-for-notes ()
  "Let the background worker finish and the UI thread read its replies."
  (loop repeat 4000 do (pump)
        unless (wb::notes-busy-p *app*) return (progn (pump 2) t)
        do (sleep .001)
        finally (error "Notes worker timed out")))
(defun sync-label () (ui-label-text (find-id :note-status)))
(defun note-row (title) (named-row (find-id :note-pages) title))
(defun open-note (title) (click (note-row title)) (pump))
(defun type-in-note (text)
  (ui-focus (ui-app-root *app*) (note-view))
  (loop for ch across text do (key (char-code ch))))

(defun notebook-tests ()
  ;; The rail tests already opened the notebook. Start again from nothing.
  (wait-for-notes)
  (wb::close-notes *app*)
  (check "Closing the notebook empties its page list" (null (ui-rows (find-id :note-pages))))
  (setf *sw-calls* nil
        *sw-gate* (sb-thread:make-semaphore))
  (let ((gate *sw-gate*))
    (invoke-command 'wb:open-workbench-notes nil)
    (unwind-protect
         (progn
           (loop repeat 2000 until (ui-rows (find-id :note-pages)) do (pump) (sleep .002))
           (check "Local pages become available while the Switchyard listing is parked"
             (and (eq :notes (mode)) (wb::notes-busy-p *app*) (= 3 (length (ui-rows (find-id :note-pages))))
                  (equal "Reading Switchyard…" (sync-label)))))
      (sb-thread:signal-semaphore gate)))
  (wait-for-notes)
  (let ((table (find-id :note-pages)) (filter (find-id :note-filter)) (code (buffer)))
    (check "Notes combines three local pages, two Switchyard notes and an artifact"
      (and (= 6 (length (ui-rows table))) (equal "Synced" (sync-label))))
    (check "Listing Switchyard notes avoids eager per-note SSH read-ahead"
      (and (= 1 (sw-count :list)) (= 0 (sw-count :read "remote")) (= 0 (sw-count :read "plan"))))
    (setf (ui-value filter) "pjts/rd")
    (check "Fuzzy path filter finds the nested project" (equal "Projects/nested/Road" (wb:page-id (caar (ui-rows table)))))
    (setf (ui-value filter) "fstp")
    (check "Fuzzy heading filter finds First steps" (= 1 (length (ui-rows table))))
    (pump) (click (first (ui-children table))) (pump)
    (check "A local page opens beside the list, and Code keeps its own buffer"
      (and (eq :notes (mode)) (equal "Start.md" (ed:buffer-name (note-buffer))) (eq code (buffer))
           (showing-p :note-view) (showing-p :publish-note)
           (eq (note-view) (ui-focused-node (ui-app-root *app*)))))
    (setf (ed:buffer-cursor-line (note-buffer)) 1 (ed:buffer-cursor-col (note-buffer)) 9)
    (key #x2e #x08)
    (check "Alt+. follows a wiki-link into the Skills notebook" (equal "Guide.md" (ed:buffer-name (note-buffer))))
    (let* ((path (ed:buffer-pathname (note-buffer))) (inode (sb-posix:stat-ino (sb-posix:stat path))))
      (ed:buffer-replace-text (note-buffer) "# A changed guide")
      (wb::edited (note-view)) (pump)
      (let ((other (merge-pathnames "not-a-note.txt" wb:*notes-dir*)))
        (ed::%execute-ex-command (note-view) nil nil (format nil "w ~A" other))
        (check "A file argument in Notes cannot retarget the page or save through its identity"
          (and (not (probe-file other)) (ed:buffer-modified-p (note-buffer))
               (equal path (ed:buffer-pathname (note-buffer))) (equal "# Guide" (uiop:read-file-string path)))))
      (key #x73 #x04)
      (check "Ctrl+S atomically replaces the fixture page with the edited text"
        (and (equal "# A changed guide" (uiop:read-file-string path))
             (/= inode (sb-posix:stat-ino (sb-posix:stat path))) (not (ed:buffer-modified-p (note-buffer))))))
    (let ((path (ed:buffer-pathname (note-buffer))))
      (write-fixture "Skills/Guide.md" "# A changed GUide")
      (ed:buffer-replace-text (note-buffer) "# A changed guide")
      (wb::edited (note-view))
      (check "An external edit of the same size blocks a silent local overwrite"
        (and (handler-case (progn (wb::save-document *app* (note-buffer)) nil) (error () t))
             (ed:buffer-modified-p (note-buffer)) (equal "# A changed GUide" (uiop:read-file-string path))))
      (wb::save-document *app* (note-buffer) :force t)
      (check "Explicit force saves the local page and advances its disk version"
        (and (wb::save-document *app* (note-buffer)) (equal "# A changed guide" (uiop:read-file-string path)))))
    (key #xff0d #x04)
    (check "Ctrl+Enter in a note evaluates nothing" (and (null (wb::active-job *app*)) (eq :notes (mode))))
    (setf (ui-value filter) "") (pump)
    (click (find-id :publish-note)) (wait-for-notes)
    (check "Copy to Switchyard publishes the local page as a new note and lists it"
      (and (equal "# A changed guide" (sw-content "note-3")) (= 7 (length (ui-rows table)))))
    (click (note-row "Remote page")) (wait-for-notes)
    (check "Clicking a Switchyard note fetches it on demand and populates the cache"
      (and (equal "# Remote page" (ed:buffer-text (note-buffer))) (not (wb::notes-busy-p *app*))
           (= 1 (sw-count :read "remote")) (not (showing-p :publish-note))
           (search "Switchyard note" (ui-label-text (find-id :note-title)))))
    (click (note-row "Plan")) (wait-for-notes)
    (let ((requests (length *sw-calls*))
          (plan (note-buffer)))
      (click (note-row "Remote page"))
      (click (note-row "Plan"))
      (check "Switching between cached notes keeps their buffers and makes no request"
        (and (eq plan (note-buffer)) (equal "# Plan" (ed:buffer-text plan))
             (= requests (length *sw-calls*)) (not (wb::notes-busy-p *app*))))
      (rail :code) (rail :notes)
      (check "Leaving Notes and coming back makes no request and returns to the open note"
        (and (= requests (length *sw-calls*)) (not (wb::notes-busy-p *app*))
             (equal "# Plan" (ed:buffer-text (note-buffer)))
             (eq (note-view) (ui-focused-node (ui-app-root *app*))))))))

(defun sync-tests ()
  (let ((first-publishes (sw-count :publish)))
    (flet ((publishes () (- (sw-count :publish) first-publishes))
           (dirty () (wb::entry-dirty-p (find (note-buffer) (wb::open-entries (wb::notes-model *app*))
                                             :key #'wb::entry-buffer))))
      ;; Ten seconds without input.
      (setf *now* 1000)
      (open-note "Remote page")
      (type-in-note "a")
      (check "Typing in a Switchyard note edits it locally and starts no request"
        (and (equal "a# Remote page" (ed:buffer-text (note-buffer))) (not (wb::notes-busy-p *app*))
             (zerop (publishes)) (equal "Edited — auto-sync in 10s" (sync-label))))
      (setf *now* 3000) (pump)
      (check "The header counts down to the next sync" (equal "Edited — auto-sync in 8s" (sync-label)))
      (setf *now* 10999) (pump)
      (check "Nothing is sent 9.999 s after the edit" (and (zerop (publishes)) (not (wb::notes-busy-p *app*))))
      (type-in-note "b")
      (check "Another keystroke restarts the ten seconds" (equal "Edited — auto-sync in 10s" (sync-label)))
      (setf *now* 20998) (pump)
      (check "Nothing is sent 9.999 s after the second keystroke"
        (and (zerop (publishes)) (not (wb::notes-busy-p *app*))))
      (setf *now* 20999) (pump)
      (check "Ten idle seconds start one background sync without blocking the frame"
        (and (wb::notes-busy-p *app*) (equal "Syncing…" (sync-label))))
      (wait-for-notes)
      (check "The sync sends the whole note once and the header returns to Synced"
        (and (= 1 (publishes)) (equal "ab# Remote page" (sw-content "remote")) (equal "Synced" (sync-label))
             (not (dirty)) (not (ed:buffer-modified-p (note-buffer)))))
      (setf *now* 900000) (pump 4)
      (check "A synced note is not sent again" (and (= 1 (publishes)) (not (wb::notes-busy-p *app*))))
      ;; Ten minutes of continuous typing.
      (let ((start 1000000))
        (setf *now* start)
        (type-in-note "c")
        (loop for i from 1 to 66
              do (setf *now* (+ start (* i 9000)))
                 (type-in-note "c") (pump))
        (check "Typing every nine seconds for 9 min 54 s holds every sync back"
          (and (= 1 (publishes)) (not (wb::notes-busy-p *app*)) (equal "Edited — auto-sync in 6s" (sync-label))))
        (setf *now* (+ start 599999)) (pump)
        (check "Nothing is sent one millisecond before the ten-minute ceiling"
          (and (= 1 (publishes)) (not (wb::notes-busy-p *app*)) (equal "Edited — auto-sync in 1s" (sync-label))))
        (setf *now* (+ start 600000)) (pump)
        (check "Ten minutes after the first unsent edit a sync is forced, 6 s into the idle wait"
          (wb::notes-busy-p *app*))
        (wait-for-notes)
        (check "The forced sync carries all 67 keystrokes"
          (and (= 2 (publishes)) (= 67 (count #\c (sw-content "remote"))) (equal "Synced" (sync-label))))
        ;; Offline.
        (setf *sw-offline* t *now* (+ start 700000))
        (type-in-note "d")
        (setf *now* (+ start 710000)) (pump) (wait-for-notes)
        (check "A failed sync keeps the edit, marks the note dirty and reports Offline — queued"
          (and (= 3 (publishes)) (equal "Offline — queued" (sync-label)) (dirty)
               (ed:buffer-modified-p (note-buffer)) (not (search "d" (sw-content "remote")))
               (search "d" (ed:buffer-text (note-buffer)))))
        (type-in-note "d")
        (setf *now* (+ start 719999)) (pump 4)
        (check "Typing while offline stays local and waits for the retry"
          (and (= 3 (publishes)) (not (wb::notes-busy-p *app*)) (equal "Offline — queued" (sync-label))))
        (setf *now* (+ start 720000)) (pump) (wait-for-notes)
        (check "The first retry comes ten seconds after the failure" (= 4 (publishes)))
        (setf *now* (+ start 739999)) (pump 4)
        (check "The second retry waits twice as long" (and (= 4 (publishes)) (not (wb::notes-busy-p *app*))))
        (setf *sw-offline* nil *now* (+ start 740000)) (pump) (wait-for-notes)
        (check "Back online, the retry sends both queued edits and returns to Synced"
          (and (= 5 (publishes)) (= 2 (count #\d (sw-content "remote"))) (equal "Synced" (sync-label))
               (not (dirty)) (not (ed:buffer-modified-p (note-buffer)))))
        ;; Sync Now.
        (setf *now* (+ start 800000))
        (let ((lists (sw-count :list)) (gate (sb-thread:make-semaphore)))
          (type-in-note "e")
          (setf *sw-gate* gate)
          (click (find-id :sync-now))
          (check "[SYNC NOW] starts the sync on the click, ten seconds early"
            (and (wb::notes-busy-p *app*) (equal "Syncing…" (sync-label))))
          (sb-thread:signal-semaphore gate)
          (wait-for-notes)
          (check "[SYNC NOW] sent the edit and read the Switchyard list again"
            (and (= 6 (publishes)) (search "e" (sw-content "remote")) (= (1+ lists) (sw-count :list))
                 (equal "Synced" (sync-label)))))
        (type-in-note "f")
        (key #x73 #x04) (wait-for-notes)
        (check "Ctrl+S in a Switchyard note sends it at once"
          (and (= 7 (publishes)) (search "f" (sw-content "remote")) (equal "Synced" (sync-label))))
        ;; Another client changes a note.
        (sb-thread:with-mutex (*sw-lock*)
          (let ((note (assoc "plan" *sw-notes* :test #'equal)))
            (setf (third note) "# Plan B" (fourth note) 7)))
        (click (find-id :sync-now)) (wait-for-notes)
        (open-note "Plan")
        (check "A note changed on Switchyard is read again and shown, still clean"
          (and (equal "# Plan B" (ed:buffer-text (note-buffer))) (not (dirty)) (= 7 (publishes))
               (equal "Synced" (sync-label))))
        (type-in-note "g")
        (check "Real Switchyard wording is recognized" (wb::conflict-message-p "Note modified elsewhere"))
        (sb-thread:with-mutex (*sw-lock*)
          (let ((note (assoc "plan" *sw-notes* :test #'equal)))
            (setf (third note) "# Plan C" (fourth note) 8)))
        (setf *now* (+ start 900000)) (pump) (wait-for-notes)
        (check "A changed server revision is detected even with opaque CLI wording"
          (and (>= (sw-count :read "plan") 3) (= 8 (publishes)) (equal "# Plan C" (sw-content "plan")) (dirty)
               (uiop:string-prefix-p "Conflict" (sync-label))))
        (setf *now* (+ start 2000000)) (pump 4)
        (check "A conflict is never retried on a timer" (and (= 8 (publishes)) (not (wb::notes-busy-p *app*))))
        (wb::save-document *app* (note-buffer))
        (wb::save-document *app* (note-buffer) :force t)
        (ed::%execute-ex-command (note-view) nil nil "w")
        (click (find-id :sync-now)) (wait-for-notes)
        (check "Save, :w and SYNC NOW never settle a conflict"
          (and (= 8 (publishes)) (equal "# Plan C" (sw-content "plan")) (dirty)
               (showing-p :resolve-note) (equal "REVIEW REMOTE" (ui-label-text (find-id :resolve-note)))))
        (click (find-id :resolve-note)) (wait-for-notes)
        (check "Review opens a detached remote snapshot and preserves our draft"
          (and (eq (mode) :code) (null (ed:buffer-pathname (buffer))) (= 8 (publishes))
               (equal "# Plan C" (ed:buffer-text (buffer)))
               (equal "g# Plan B" (ed:buffer-text (note-buffer))) (dirty)))
        (rail :notes)
        (check "Keep Mine is an explicit choice on the reviewed note"
          (and (showing-p :resolve-note) (equal "KEEP MINE" (ui-label-text (find-id :resolve-note)))))
        (click (find-id :resolve-note)) (wait-for-notes)
        (check "Keep Mine publishes the current note against the reviewed revision"
          (and (= 9 (publishes)) (equal "g# Plan B" (sw-content "plan")) (equal "Synced" (sync-label))
               (equal '(:publish "plan" "8") (find :publish *sw-calls* :key #'first))
               (not (showing-p :resolve-note)) (not (dirty))))
        ;; New Note.
        (let ((notes (length *sw-notes*)) (rows (length (ui-rows (find-id :note-pages)))))
          (click (find-id :new-note)) (pump)
          (setf *now* (+ start 2100000)) (pump 4)
          (check "[NEW NOTE] opens an editable draft and creates nothing on Switchyard"
            (and (equal "Untitled note 1" (ed:buffer-name (note-buffer))) (= 9 (publishes))
                 (= notes (length *sw-notes*)) (= (1+ rows) (length (ui-rows (find-id :note-pages))))
                 (eq (note-view) (ui-focused-node (ui-app-root *app*)))))
          (ed:buffer-replace-text (note-buffer) (format nil "# Shopping~%milk"))
          (wb::edited (note-view)) (pump)
          (setf *now* (+ start 2110000)) (pump) (wait-for-notes)
          (check "The edited draft is created on Switchyard after ten idle seconds, titled by its heading"
            (and (= 10 (publishes)) (= (1+ notes) (length *sw-notes*))
                 (equal "Shopping" (second (first (last *sw-notes*))))
                 (equal "Shopping" (ed:buffer-name (note-buffer))) (note-row "Shopping")
                 (equal "Synced" (sync-label))))
          (type-in-note "x")
          (setf *now* (+ start 2120000)) (pump) (wait-for-notes)
          (check "Its next edit updates that note instead of creating another"
            (and (= 11 (publishes)) (= (1+ notes) (length *sw-notes*))
                 (uiop:string-prefix-p "x" (third (first (last *sw-notes*)))))))
        (rail :code) (rail :notes)
        ;; The incident and reload tests left desktop toasts on screen.
        (generix.notifications:dismiss-notification :all)
        (allocation-test "Idle Notes with three synced Switchyard notes open")))))

(defun reload-note-tests ()
  (open-note "Plan")
  (let* ((entry (wb::current-note-entry *app*))
         (base (wb::entry-revision entry))
         (buffer (note-buffer))
         (publishes (sw-count :publish))
         (server "# Plan from another client"))
    (flet ((advance (text)
             (sb-thread:with-mutex (*sw-lock*)
               (let ((note (assoc "plan" *sw-notes* :test #'equal)))
                 (setf (third note) text)
                 (incf (fourth note)))))
           (reload-server ()
             (click (find-id :reload-note))
             (key #xfe20 1) (key #xff0d)))
      ;; A journal can remain after a successful send if its removal failed.
      (let ((journal (wb::journal-entry *app* entry)) (reads (sw-count :read)))
        (unwind-protect
             (progn
               (click (find-id :reload-notes)) (wait-for-notes)
               (check "Reload protects a remaining journal even when the buffer appears clean"
                 (and (not (wb::entry-dirty-p entry)) (= reads (sw-count :read))
                      (probe-file journal) (equal journal (wb::entry-journal entry))
                      (search "Kept local edits" (ui-label-text (find-id :status))))))
          (wb::retire-journal *app* entry)))
      (let* ((gate (sb-thread:make-semaphore))
             (wb:*switchyard-notes-provider*
               (lambda (op &rest args)
                 (when (eq op :read) (assert (sb-thread:wait-on-semaphore gate :timeout 10)))
                 (apply #'fake-switchyard op args))))
        (unwind-protect
             (progn
               (click (find-id :reload-notes))
               (loop repeat 2000 until (wb::entry-fetching-p entry) do (pump) (sleep .001))
               (check "Reload requests a fresh read even with the same revision"
                 (and (wb::entry-fetching-p entry) (equal "Reading Switchyard…" (sync-label))))
               (type-in-note "x"))
          (sb-thread:signal-semaphore gate))
        (wait-for-notes))
      (let* ((draft (ed:buffer-text buffer)) (journal (wb::entry-journal entry))
             (pending (uiop:read-file-string journal)) (reads (sw-count :read)))
        (check "An edit during Reload survives the late reply in the buffer and journal"
          (and (wb::entry-dirty-p entry) (equal base (wb::entry-revision entry))
               (search "x" draft) (search draft pending)
               (search "Kept local edits" (ui-label-text (find-id :status)))))
        (click (find-id :reload-notes)) (wait-for-notes)
        (check "Reload skips a dirty note without publishing, discarding or rebasing its edits"
          (and (= reads (sw-count :read)) (= publishes (sw-count :publish))
               (equal draft (ed:buffer-text buffer)) (equal pending (uiop:read-file-string journal))
               (equal base (wb::entry-revision entry)) (wb::entry-dirty-p entry)
               (search "Kept local edits" (ui-label-text (find-id :status))))))
      (advance server)
      (click (find-id :reload-notes)) (wait-for-notes)
      (let ((draft (ed:buffer-text buffer)) (journal (wb::entry-journal entry)))
        (check "A changed listing stops auto-sync and offers review or reload for this note"
          (and (wb::entry-conflict-p entry) (showing-p :note-conflict)
               (showing-p :reload-note) (showing-p :resolve-note)
               (equal base (wb::entry-revision entry)) (= publishes (sw-count :publish))
               (uiop:string-prefix-p "conflict" (uiop:read-file-string journal))))
        (wb::accept-note-content *app* entry server (princ-to-string (fourth (sw-note "plan"))))
        (check "A late read cannot advance the base revision of a dirty note"
          (and (equal base (wb::entry-revision entry)) (equal draft (ed:buffer-text buffer))))
        (generix.notifications:dismiss-notification :all)
        (allocation-test "Idle Notes with conflict actions")
        (render-allocation-test :note-conflict)
        (click (find-id :reload-note))
        (check "Reload asks for confirmation" (showing-p :confirm-note-reload))
        (key #xff1b)
        (check "Escape cancels reload without losing the journal"
          (and (showing-p :reload-note) (not (showing-p :confirm-note-reload))
               (equal draft (ed:buffer-text buffer)) (probe-file journal)))
        (setf *sw-offline* t)
        (reload-server) (wait-for-notes)
        (setf *sw-offline* nil)
        (check "A failed reload keeps the draft and both choices"
          (and (wb::entry-conflict-p entry) (showing-p :reload-note) (showing-p :resolve-note)
               (equal draft (ed:buffer-text buffer)) (probe-file journal)))
        (let ((gate (sb-thread:make-semaphore)))
          (setf *sw-gate* gate)
          (unwind-protect (progn (reload-server) (open-note "Remote page"))
            (sb-thread:signal-semaphore gate))
          (wait-for-notes))
        (check "Changing notes during reload leaves the original draft untouched"
          (and (not (eq buffer (note-buffer))) (not (showing-p :note-conflict))
               (equal draft (ed:buffer-text buffer)) (probe-file journal)))
        (open-note "Plan")
        (let ((gate (sb-thread:make-semaphore)))
          (setf *sw-gate* gate)
          (unwind-protect
               (progn
                 (reload-server)
                 (check "Reload waits asynchronously with conflicting actions unavailable"
                   (and (wb::notes-busy-p *app*) (not (showing-p :resolve-note))
                        (not (showing-p :reload-note))))
                 (type-in-note "y"))
            (sb-thread:signal-semaphore gate))
          (wait-for-notes))
        (check "A delayed reload preserves newer edits"
          (and (wb::entry-conflict-p entry) (not (equal draft (ed:buffer-text buffer)))
               (search (ed:buffer-text buffer) (uiop:read-file-string journal))))
        (click (find-id :resolve-note)) (wait-for-notes) (rail :notes)
        (advance "# Latest plan")
        (wb::refresh-notes *app*) (wait-for-notes)
        (check "A newer listing revokes Keep Mine until the new revision is reviewed"
          (and (null (wb::entry-reviewed-revision entry))
               (equal "REVIEW REMOTE" (ui-label-text (find-id :resolve-note)))))
        (reload-server) (wait-for-notes)
        (incf *now* wb:*notes-max-sync-ms*) (pump 3)
        (let ((rev (princ-to-string (fourth (sw-note "plan")))))
          (check "Confirmed reload updates the same buffer, base and cache without publishing"
            (and (eq buffer (note-buffer)) (equal "# Latest plan" (ed:buffer-text buffer))
                 (equal rev (wb::entry-revision entry)) (equal rev (wb:page-revision (wb::entry-page entry)))
                 (equal "# Latest plan" (wb::read-cached-note "plan" rev))
                 (not (wb::entry-dirty-p entry)) (not (ed:buffer-modified-p buffer))
                 (not (probe-file journal)) (null (wb::entry-journal entry))
                 (null (wb::entry-first-dirty-ms entry)) (null (wb::entry-retry-ms entry))
                 (not (showing-p :note-conflict)) (equal "Synced" (sync-label))
                 (= publishes (sw-count :publish)))))))))

;;; ---------------------------------------------------------------------------
;;; Quick overlay, docking and reload
;;; ---------------------------------------------------------------------------

(defun workbench-keymap-tests ()
  (check "Super+e is advertised on the toggle and in the desktop menu"
    (and (equal "Super-e" (command-keybinding-hint (find-command 'wb:toggle-super-workbench)))
         (null (command-keybinding-hint (find-command 'open-workbench)))
         (equal "Super+e" (generix.desktop-menu:desktop-menu-item-shortcut
                           (generix.desktop-menu:find-desktop-menu-item :workbench)))))
  (let* ((generix.protocol::*keymaps* (make-hash-table :test #'eq))
         (km (define-keymap :global-wm "Before the upgrade" (#x40 #x65 open-workbench nil))))
    (generix.session::%install-global-keymap)
    (check "Live upgrade replaces the old Super+e default in place"
      (and (eq km (find-keymap :global-wm))
           (eq (lookup-key km #x40 #x65) 'wb:toggle-super-workbench)
           (equal (gethash '(#x40 . #x65) (keymap-default-bindings km))
                  (gethash '(#x40 . #x65) (keymap-bindings km)))))
    (bind-key km #x40 #x65 'open-workbench)
    (generix.session::%install-global-keymap)
    (check "A deliberate Super+e rebind to open-workbench survives reload"
      (eq (lookup-key km #x40 #x65) 'open-workbench))
    (unbind-key km #x40 #x65)
    (generix.session::%install-global-keymap)
    (check "An explicit Super+e unbind survives reload"
      (not (nth-value 2 (lookup-key km #x40 #x65))))))

(defun workbench-toggle-tests ()
  (let* ((eng (session-engine *session*)) (b (buffer)) (text (ed:buffer-text b))
         (here (engine-active-activity eng)) (away (find-if-not (lambda (a) (eq here a)) (engine-activities eng))))
    (check "Super+e starts docked with the editor focused"
      (and (not (surface-entry-floating-p (window-entry *win*)))
           (eq (view) (ui-focused-node (ui-app-root *app*)))))
    (key #x65 #x40)
    (check "Super+e inside the editor stows the surface without typing into the buffer"
      (and (not (native-window-live-p *win*)) (wb::stowed-p *app*) (equal text (ed:buffer-text b))))
    (key #x65 #x40)
    (setf *win* (session-workbench-win *session*))
    (check "Super+e restores the same docked editor and buffer exactly once"
      (and (native-window-live-p *win*) (eq *app* (native-window-app *win*)) (eq b (buffer))
           (= 1 (count *app* (session-native-windows *session*) :key #'native-window-app))
           (not (surface-entry-floating-p (window-entry *win*))) (drawer-open)))
    (invoke-command 'switch-activity away)
    (key #x65 #x40)
    (check "Super+e brings a Workbench on another Activity here"
      (and (native-window-live-p *win*) (eq away (surface-entry-activity (window-entry *win*)))
           (eq away (engine-active-activity eng))))
    (invoke-command 'switch-activity here)
    (key #x65 #x40)
    (let ((other (invoke-command 'open-listener nil)))
      (invoke-command 'switch-layout-mode :tabbed)
      (key #x65 #x40)
      (check "Super+e reveals the hidden Workbench tab"
        (and (native-window-live-p *win*) (= (surface-entry-id (window-entry *win*)) (engine-focused-surface-id eng))))
      (invoke-command 'switch-layout-mode :bsp)
      (invoke-command 'focus-window (window-entry other))
      (key #x65 #x40)
      (check "Super+e stows a visible unfocused tile and leaves focus on the other window"
        (and (not (native-window-live-p *win*))
             (= (surface-entry-id (window-entry other)) (engine-focused-surface-id eng))))
      (window-close-request other eng)
      (key #x65 #x40)
      (setf *win* (session-workbench-win *session*)))))

(defun overlay-tests ()
  (invoke-command 'wb:open-workbench-shell nil)
  (let* ((b (buffer)) (history (generix.shell:shell-app-history (wb::shell-model *app*)))
         (eng (session-engine *session*)) (here (engine-active-activity eng))
         (away (find-if (lambda (a) (not (eq a here))) (engine-activities eng))))
    (unless (drawer-open) (key #x5c #x04))
    (pump) (click (find-id :dock)) (pump)
    (check "Pop Out centers a large focused floating surface and collapses the drawer"
      (let ((e (window-entry *win*)))
        (and (surface-entry-floating-p e) (> (surface-entry-width e) (/ (engine-output-width eng) 2))
             (= (surface-entry-id e) (engine-focused-surface-id eng))
             (equal "DOCK" (ui-label-text (find-id :dock)))
             (not (drawer-open)) (= (ui-w (find-id :center)) (- (ui-w (find-id :inner)) 8)))))
    (invoke-command 'switch-activity away)
    (wb:sync-super-workbench-activity away) (pump)
    (check "The overlay follows the user to another Activity with its drawer still closed"
      (and (eq away (surface-entry-activity (window-entry *win*))) (not (drawer-open))))
    (let ((chip (shell-eval "(list 1 2 3)")))
      (click chip)
      (check "Inspecting a result opens the drawer inside the overlay"
        (and (drawer-open) (equal '(1 2 3) (tour:inspector-object (wb::inspector *app*))))))
    (setf history (generix.shell:shell-app-history (wb::shell-model *app*)))
    (key #x65 #x40)
    (check "Super+e stows the popped-out Workbench" (not (native-window-live-p *win*)))
    (key #x65 #x40)
    (setf *win* (session-workbench-win *session*))
    (check "Super+e restores the popped-out REPL with its inspector still open"
      (and (native-window-live-p *win*) (eq *app* (native-window-app *win*))
           (surface-entry-floating-p (window-entry *win*)) (eq :repl (mode)) (drawer-open)))
    (key #x60 #x40)
    (check "Super+grave stows the focused overlay" (not (native-window-live-p *win*)))
    (key #x60 #x40)
    (setf *win* (session-workbench-win *session*))
    (check "Super+grave drops the overlay down again as a calm console: REPL, drawer closed"
      (and (native-window-live-p *win*) (eq *app* (native-window-app *win*)) (wb::overlay-p *app*)
           (surface-entry-floating-p (window-entry *win*)) (eq :repl (mode)) (not (drawer-open))))
    (wb:open-workbench-inspector :overlay-object) (pump)
    (check "open-workbench-inspector opens the overlay's drawer"
      (and (drawer-open) (eq :overlay-object (tour:inspector-object (wb::inspector *app*)))))
    (click (find-id :drawer)) (pump)
    (click (find-id :dock)) (pump)
    (check "Dock returns the Workbench to the tiling layout and expands the drawer"
      (and (not (surface-entry-floating-p (window-entry *win*))) (equal "POP OUT" (ui-label-text (find-id :dock)))
           (drawer-open) (showing-p :right)))
    (wb:toggle-super-workbench nil) (pump)
    (check "Toggling a focused docked Workbench unmaps its surface" (not (native-window-live-p *win*)))
    (invoke-command 'switch-activity here)
    (setf *win* (wb:toggle-super-workbench nil)) (pump)
    (check "Resurfacing restores the workspace, buffer, drawer and shell history in the current Activity"
      (and (native-window-live-p *win*) (eq *app* (native-window-app *win*)) (eq b (buffer))
           (eq here (surface-entry-activity (window-entry *win*))) (eq :repl (mode)) (drawer-open)
           (eq history (generix.shell:shell-app-history (wb::shell-model *app*)))))
    (wb:pop-out-super-workbench nil) (invoke-command 'wb:open-workbench-notes nil)
    (let ((state (wb::notes-model *app*)) (note (note-buffer)))
      (check "Live reload preserves the notebook, its open note, Shell history and the popped-out workspace"
        (and (invoke-command 'reload-generix nil)
             (eq state (wb::notes-model *app*)) (eq b (buffer)) (eq note (note-buffer))
             (eq :notes (mode)) (wb::overlay-p *app*) (not (drawer-open))
             (eq history (generix.shell:shell-app-history (wb::shell-model *app*))))))
    ;; The incident/reload tests deliberately leave desktop toasts active.
    (generix.notifications:dismiss-notification :all)
    (allocation-test "Idle overlay")
    (wb:dock-super-workbench nil) (pump)
    ;; A window laid out by an earlier version is rebuilt in place on reload.
    (wb:select-mode *app* :repl) (pump)
    (let ((job (wb::active-job *app*)))
      (wb::upgrade-studio *app*) (pump 2)
      (check "Rebuilding the studio keeps the workspace, documents, Shell and drawer state"
        (and (eq :repl (mode)) (eq b (buffer)) (drawer-open) (eq job (wb::active-job *app*))
             (find b (ui-children (find-id :buffers)) :key #'ui-object)
             (eq history (generix.shell:shell-app-history (wb::shell-model *app*)))
             (eq (find-id :shell) (ui-parent (ui-parent (generix.shell::shell-view (wb::shell-model *app*)))))
             (null (wb::notes-model *app*)))))))

(defun outbox-tests ()
  (flet ((files () (directory (merge-pathnames "*.note" wb:*notes-outbox-dir*))))
    (open-note "Plan")
    (let* ((before (sw-note "plan")) (base (princ-to-string (fourth before)))
           (text (format nil "# Plan~%offline λ~%~%")))
      (setf *sw-offline* t)
      (ed:buffer-replace-text (note-buffer) text)
      (wb::edited (note-view))
      (check "An edit is durable before the next session step" (= 1 (length (files))))
      (wb::close-notes *app*)
      (check "Offline shutdown retains the journal and leaves the server untouched"
        (and (= 1 (length (files))) (equal before (sw-note "plan"))))
      (wb::open-notes *app*) (wait-for-notes)
      (open-note "Plan")
      (let ((entry (find (note-buffer) (wb::open-entries (wb::notes-model *app*)) :key #'wb::entry-buffer)))
        (check "Reopen offline recovers the exact UTF-8 text and pinned revision"
          (and entry (wb::entry-dirty-p entry) (equal base (wb::entry-revision entry))
               (equal text (ed:buffer-text (note-buffer)))))
        (setf *sw-offline* nil)
        (wb::sync-entry-now *app* entry)
        ;; No session step yet. The UI must own the base revision.
        (loop repeat 2000 while (wb::note-worker (wb::notes-model *app*)) do (sleep .001))
        (check "The worker posts success without touching the live base or journal"
          (and (equal text (sw-content "plan")) (equal base (wb::entry-revision entry)) (files)))
        (wait-for-notes)
        (check "Acknowledged replay retires the outbox" (and (null (files)) (not (wb::entry-dirty-p entry)))))
      (wb::refresh-notes *app*) (wait-for-notes)
      (let ((gate (sb-thread:make-semaphore)))
        (setf *sw-gate* gate)
        (type-in-note "p")
        (key #x73 #x04)
        (type-in-note "q")
        (sb-thread:signal-semaphore gate)
        (wb::close-notes *app*)
        (check "Closing during a publish flushes newer edits with the acknowledged revision"
          (and (equal (concatenate 'string "pq" text) (sw-content "plan")) (null (files)))))
      (wb::open-notes *app*) (wait-for-notes))))

(defun populate-rail ()
  (loop for i from 1 to 30
        do (wb:pin-workbench-item :note (format nil "daily-~D" i) :label (format nil "Day ~2,'0D" i)))
  (wb:pin-workbench-item :note "plan" :label "Plan")
  (pump 3))

(defun rail-scroll-tests ()
  ;; The preceding studio rebuild closed the notebook. Load the inventory
  ;; before using a pin that identifies a page in it.
  (wb:select-mode *app* :notes) (wait-for-notes)
  (wb:select-mode *app* :code)
  (populate-rail)
  (let* ((root (ui-app-root *app*)) (rail (find-id :rail))
         (full-w (ui-measure rail (ui-w root) (ui-h root)))
         (first (find-id :rail-code)) (last (find-id '(:rail-pin "note:plan"))))
    (flet ((in-view (button)
             (and (>= (ui-y button) (ui-y rail))
                  (<= (+ (ui-y button) (ui-h button))
                      (+ (ui-y rail) (generix.ui::viewport-height rail))))))
      (check "A long rail starts at the active mode and keeps the full width"
        (and (= full-w (ui-w rail)) (in-view first) (not (in-view last)) (plusp (ui-h last))))
      (at (+ (ui-x first) 6) (+ (ui-y first) 6))
      (check "Wheel events over rail buttons reach the scroll view"
        (and (window-handle-scroll *win* (session-engine *session*) 0 1 120)
             (plusp (ui-scroll-y rail))))
      (ui-focus root first)
      (key #xff56)
      (check "Page Down moves focus into the pins without opening a note"
        (and (> (ui-scroll-y rail) (floor (ui-h rail) 2))
             (typep (ui-focused-node root) 'wb::pin-button)
             (in-view (ui-focused-node root)) (eq :code (mode))))
      (key #xff57)
      (check "End reaches the final pin" (and (eq last (ui-focused-node root)) (in-view last)))
      (key #xff52) (key #xff09)
      (check "Up and Tab navigate the scrolled pins" (eq last (ui-focused-node root)))
      (ui-invalidate root :layout t) (pump 2)
      (check "Layout changes preserve a manual scroll" (and (in-view last) (not (in-view first))))
      (generix.notifications:dismiss-notification :all)
      (allocation-test "Scrolled rail with 31 pins")
      (render-allocation-test :rail)
      (click last) (wait-for-notes)
      (check "A scrolled pin opens its note and reveals the selected mode"
        (and (eq :notes (mode)) (equal "plan" (wb:page-id (wb::entry-page (wb::current-note-entry *app*))))
             (in-view (find-id :rail-notes))))
      (setf (wb:rail-mode *app*) :slim) (pump 2)
      (ui-focus root rail) (key #xff57)
      (check "The slim rail also reaches the last pin without horizontal scrolling"
        (and (= 40 (ui-w rail)) (in-view last) (zerop (ui-scroll-x rail))))
      (key #xff50)
      (check "Home returns to the first button"
        (and (zerop (ui-scroll-y rail)) (eq first (ui-focused-node root)) (in-view first)))
      (render-allocation-test :rail)
      (key #xff57)
      (setf (wb:rail-mode *app*) :hidden)
      (key #x31 4)
      (setf (wb:rail-mode *app*) :full) (pump 2)
      (check "Restoring the rail reveals a mode selected while hidden"
        (and (eq :code (mode)) (in-view first) (= full-w (ui-w rail)))))))

(defun flush-test ()
  "Closing the window with an unsent edit hands it to the worker once more."
  (invoke-command 'wb:open-workbench-notes nil) (wait-for-notes)
  (open-note "Remote page")
  (type-in-note "z")
  (let ((publishes (sw-count :publish)) (state (wb::notes-model *app*)))
    (window-close-request *win* (session-engine *session*))
    (loop repeat 4000 while (or (wb::note-worker state) (wb::note-queue state)) do (sleep .001))
    (check "Closing the window sends the unsent edit"
      (and (= (1+ publishes) (sw-count :publish)) (uiop:string-prefix-p "z" (sw-content "remote"))))))

;;; ---------------------------------------------------------------------------
;;; Screenshots from the headless wlroots output
;;; ---------------------------------------------------------------------------

(defun save-capture (path)
  (loop repeat 6 do (pump) (sleep .02))
  (capture-session-png *session* path)
  (check (format nil "Captured headless wlroots output ~A" path) (probe-file path)))

(defun capture-conflict-and-pins ()
  "GENERIX_WORKBENCH_CAPTURE=polish runs just these mock-notebook captures."
  (populate-rail)
  (wb:select-mode *app* :notes) (wait-for-notes)
  (wb::visit-note *app* (ui-object (note-row "Plan"))) (wait-for-notes)
  (ed:buffer-replace-text (note-buffer)
                          (format nil "# Plan~%~%Friday review~%~%- [x] Check the draft~%- [ ] Share the agenda"))
  (wb::edited (note-view))
  (sb-thread:with-mutex (*sw-lock*)
    (let ((plan (assoc "plan" *sw-notes* :test #'equal)))
      (setf (third plan) "# Revised plan")
      (incf (fourth plan))))
  (wb::refresh-notes *app*) (wait-for-notes)
  (save-capture "build/workbench-conflict-pins-top.png")
  (ui-handle-scroll (find-id :rail) 0 2000 0)
  (save-capture "build/workbench-conflict-pins-down.png")
  (generix.theme:switch-theme :motif-parchment)
  (wb::confirm-note-reload *app*)
  (save-capture "build/workbench-reload-parchment.png")
  (ui-handle-key (find-id :confirm-note-reload) 0 #xff1b 0 1)
  (wb::resolve-current-note *app*) (wait-for-notes)
  (wb:select-mode *app* :notes)
  (generix.theme:switch-theme :litho-stone)
  (save-capture "build/workbench-keep-mine-litho.png"))

(defun capture-demo ()
  ;; Code, docked: a stopped calculation has opened the drawer on the Debugger.
  (generix.ui::activate (named-row (find-id :cards) "Resume a stopped calculation"))
  (replace-code ";; Start with a known result.
(mapcar (lambda (x) (* 2 x)) '(3 5 8))

;; Evaluate this form, then supply 21 at the stop.
(* 2
   (restart-case
       (error \"Choose a value for the calculation\")
     (use-value (n)
       :report \"Supply the missing factor\"
       n)))")
  (setf (ed:buffer-cursor-line (buffer)) 1)
  (generix.ui::activate (find-id :eval-form))
  (await-state :ok)
  (setf (ed:buffer-cursor-line (buffer)) 4)
  (generix.ui::activate (find-id :eval-form))
  (await-state :stopped)
  (save-capture "build/workbench-demo.png")
  (generix.ui::activate (find-id :cancel))
  (await-state :cancelled)
  ;; Docs, docked: live keymaps with the selected keymap in the Inspector.
  (generix.ui::activate (named-row (find-id :cards) "Follow a live keybinding"))
  (generix.ui::activate (find-id :run-live))
  (await-state :ok)
  (generix.ui::activate (find-id :keys)) (pump)
  (generix.ui::activate (find (find-keymap :global-wm) (ui-children (find-id :docs-items)) :key #'ui-object))
  (save-capture "build/workbench-docs-demo.png")
  ;; Notes, docked: a Switchyard note with an edit waiting for its sync.
  (setf *now* 1000)
  (invoke-command 'wb:open-workbench-notes nil) (wait-for-notes)
  (open-note "Remote page")
  (ed:buffer-replace-text (note-buffer) "# Remote page

Edited here, in the Workbench. Nothing was sent while I typed.

- ten quiet seconds start a background sync
- ten minutes of typing force one
- [[Skills/Guide]] is a local page in the same list")
  (wb::edited (note-view)) (pump)
  (setf *now* 3000) (pump)
  (wb::toggle-drawer *app*)
  (save-capture "build/workbench-notes-demo.png")
  (wb::sync-notes-now *app*) (wait-for-notes)
  ;; Quick overlay: the drop-down console, then the drawer a result opens.
  (wb:pop-out-super-workbench nil)
  (invoke-command 'wb:open-workbench-shell nil)
  (pump)
  (let ((input (find-id :shell-input)))
    (setf (ui-value input) "(mapcar #'activity-name (list-activities))")
    (wb::submit-shell *app*) (await-state :ok)
    (setf (ui-value input) "(find-command 'generix.workbench:open-workbench-notes)")
    (wb::submit-shell *app*) (await-state :ok)
    (save-capture "build/super-workbench-console-demo.png")
    (let* ((rows (generix.shell::shell-rows (wb::shell-model *app*)))
           (result (car (last (ui-children rows)))))
      (generix.ui::activate (first (ui-children (second (ui-children result)))))))
  (save-capture "build/super-workbench-demo.png"))

(defun run-workbench-suite ()
  (let* ((capture (uiop:getenvp "GENERIX_WORKBENCH_CAPTURE"))
         (*real-output* capture)
         (*session* (make-workspace-session :library (if capture "build/libhal_wlroots.so" "build/libhal_mock.so")
                                            :headless-p t :nested-p nil :width 1280 :height 800
                                            :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (pump 4)
           (if capture (invoke-command 'open-workbench nil) (key #x65 #x40))
           (let* ((*win* (session-workbench-win *session*)) (*app* (native-window-app *win*)))
             (check (if capture "Headless Workbench opened" "Super+e opens the Workbench singleton")
               (and (typep *app* 'wb:workbench-app) (eq *win* (invoke-command 'open-workbench nil))))
             (pump 4)
             (if capture (if (equal capture "polish") (capture-conflict-and-pins) (capture-demo))
                 (progn (workbench-keymap-tests) (workbench-toggle-tests)
                        (allocation-test) (studio-tests) (navigation-tests) (code-tests)
                        (debugger-timeout-test) (restart-tests :sandbox) (restart-tests :live) (edit-during-stop) (scroll-test)
                        (docs-tests) (new-tour-tests) (lifecycle-tests) (repl-tests)
                        (file-write-tests) (notebook-tests) (sync-tests) (reload-note-tests)
                        (outbox-tests) (overlay-tests) (rail-scroll-tests)))
             (let ((job (wb::active-job *app*)))
               (if capture
                   (window-close-request *win* (session-engine *session*))
                   (flush-test))
               (check "Direct window close clears the session reference and expires jobs"
                 (and (null (session-workbench-win *session*))
                      (or (null job) (eq :closed (getf (ev:job-snapshot job) :state))))))))
      (destroy-desktop-session *session*))))

(with-checks ("Workbench UI")
  (with-temp-dir (dir "workbench-f3-")
    (let* ((wb:*workbench-state-path* (merge-pathnames "test-workbench-state.sexp" dir))
           (wb:*workbench-pins-path* (merge-pathnames "test-workbench-pins.sexp" dir))
           (wb:*notes-dir* dir)
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" dir))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" dir))
           (wb:*notes-clock-fn* (lambda () *now*))
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* 'fake-switchyard))
      (assert (not (uiop:subpathp dir (merge-pathnames "Documents/" (user-homedir-pathname)))))
      (assert (and (= 10000 wb:*notes-idle-sync-ms*) (= 600000 wb:*notes-max-sync-ms*)))
      (setf *sw-notes* (list (list "remote" "Remote page" "# Remote page" 1) (list "plan" "Plan" "# Plan" 1)))
      (write-fixture "Memory/Start.md" (format nil "# First steps~%Read [[Skills/Guide|the guide]]."))
      (write-fixture "Skills/Guide.md" "# Guide")
      (write-fixture "Projects/nested/Road.md" "# Road map")
      (run-workbench-suite))))
