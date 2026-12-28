(in-package #:generix.workbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(open-workbench-docs open-workbench-inspector open-workbench-shell open-workbench-notes
            open-workbench-lisp-shell open-workbench-terminal open-workbench-logs open-workbench-settings
            open-shader-playground ui-shader-preview shader-preview-canvas shader-preview-backend
            close-shader-playground
            toggle-super-workbench pop-out-super-workbench dock-super-workbench sync-super-workbench-activity
            workbench-mode select-mode drawer-open-p toggle-drawer
            rail-open-p toggle-rail rail-mode toggle-slim-rail cycle-rail-mode
            workbench-show-repl-in-rail-p sync-repl-rail-visibility
            notes-sidebar-open-p toggle-notes-sidebar zen-mode-p toggle-zen-mode
            set-mode-led mode-led-rgba
            list-workbench-pins pin-workbench-item unpin-workbench-item
            pin-current-context activate-workbench-pin workbench-pin-p
            *workbench-pins-path* *workbench-state-path*
            *notes-prose-max-width* *workbench-sparks-enabled-p*
            *lisp-shell-default-font-size* *terminal-default-font-size*
            workbench-set-font-size workbench-apply-font-scale workbench-reset-settings
            quick-jump-open-p toggle-quick-jump open-quick-jump open-command-palette
            open-file-finder open-agent-finder
            open-or-create-file resolve-new-buffer-path
            open-save-as-dialog close-save-as-dialog save-as-dialog-open-p
            *workbench-workspace-root* workbench-workspace-root
            set-workbench-workspace-root refresh-workspace-file-index
            *workbench-recent-files* record-recent-file
            build-attention-strip refresh-attention-strip attention-strip-visible-p
            save-workbench-state restore-workbench-state
            send-to-lisp-shell open-file-at-line
            define-workbench-mode remove-workbench-mode find-workbench-mode list-workbench-modes
            workbench-builtin-mode-p
            define-workbench-drawer remove-workbench-drawer find-workbench-drawer list-workbench-drawers
            extension-id extension-label extension-description extension-order refresh-workbench-extensions
            workbench-mode-icon open-workbench-handbook
            workbench-split-open-p workbench-split-mode workbench-split-direction
            workbench-focused-split workbench-split-open workbench-split-close
            workbench-split-swap workbench-split-focus-other workbench-split-set-secondary
            *tabular-object-predicate* *inspect-table-fn* inspect-table)))

;;; The Generix Super-Workbench (see docs/UI_GLOSSARY.md).
;;; The studio has two zones under one slim header: a mode rail with a single
;;; primary workspace and a collapsible context drawer. Each extension has
;;; its own retained view per Workbench.

;;; The notebook lives in workbench-notes.lisp and fills this protocol.
(defgeneric note-buffer-p (app buffer))
(defgeneric follow-note-link (app))
(defgeneric notes-page (app) (:documentation "Build the Notes workspace page."))
(defgeneric open-notes (app) (:documentation "Start the notebook on first entry and focus it."))
(defgeneric note-shown (app buffer) (:documentation "BUFFER became the note on display."))
(defgeneric new-note (app))
(defgeneric sync-notes-now (app))
(defgeneric reload-notes (app))
(defgeneric record-note-edit (app buffer))
(defgeneric save-document (app buffer &key force)
  (:documentation "Save BUFFER. FORCE explicitly permits replacing an externally changed local file."))
(defgeneric buffer-evictable-p (app buffer)
  (:documentation "True when BUFFER may be evicted from APP's bounded LRU document list."))
(defgeneric note-buffer-evicted (app buffer)
  (:method ((app t) buffer) (declare (ignore buffer)) nil))

;;; Terminal/Lisp-Shell and lilac-logd hooks filled by workbench-terminal.lisp and workbench-logs.lisp.
(defgeneric active-terminal-view (app &optional kind)
  (:method ((app t) &optional kind) (declare (ignore kind)) nil))
(defgeneric poll-terminal-host (app kind)
  (:method ((app t) kind) (declare (ignore kind)) nil))
(defgeneric close-all-terminals (app)
  (:method ((app t)) nil))
(defgeneric focus-logs-workspace (app)
  (:method ((app t)) nil))
(defgeneric close-logs-worker (app)
  (:method ((app t)) nil))

;;; Notes sidebar, Pinned rail dock, Quick-Jump, Session persistence & Editor<->glish hooks.
(defgeneric notes-sidebar-open-p (app)
  (:documentation "Return true when APP's Notes page-list sidebar is open.")
  (:method ((app t)) t))
(defgeneric (setf notes-sidebar-open-p) (open app)
  (:documentation "Show or hide APP's Notes page-list sidebar.")
  (:method (open (app t)) open))
(defgeneric toggle-notes-sidebar (app)
  (:documentation "Toggle visibility of APP's Notes page-list sidebar.")
  (:method ((app t)) nil))
(defgeneric refresh-notes-footer (app)
  (:documentation "Refresh APP's Notes footer word/line summary when buffer revision changes.")
  (:method ((app t)) nil))
(defgeneric rail-pin-nodes (app)
  (:documentation "Return the retained rail nodes for persisted Workbench pins.")
  (:method ((app t)) nil))
(defgeneric pin-current-context (app)
  (:documentation "Pin or unpin APP's currently active file, note, or inspected object.")
  (:method ((app t)) nil))
(defgeneric refresh-pin-buttons (app)
  (:documentation "Update PIN/UNPIN button labels in APP to match current pin state.")
  (:method ((app t)) nil))
(defgeneric build-quick-jump-bar (app)
  (:documentation "Build the retained inline Quick-Jump / Command Palette bar for APP.")
  (:method ((app t)) nil))
(defgeneric quick-jump-open-p (app)
  (:documentation "Return true while APP's inline Quick-Jump / Command Palette bar is visible.")
  (:method ((app t)) nil))
(defgeneric toggle-quick-jump (app)
  (:documentation "Toggle APP's inline Quick-Jump bar.")
  (:method ((app t)) nil))
(defgeneric open-quick-jump (app &optional initial-query)
  (:documentation "Open APP's inline Quick-Jump bar pre-populated with INITIAL-QUERY.")
  (:method ((app t) &optional initial-query) (declare (ignore initial-query)) nil))
(defgeneric open-command-palette (app)
  (:documentation "Open APP's inline Quick-Jump bar in command palette ('> ') mode.")
  (:method ((app t)) nil))
(defgeneric open-file-finder (app)
  (:documentation "Open APP's inline Quick-Jump bar pre-filtered to Files ('? ') mode.")
  (:method ((app t)) nil))
(defgeneric open-agent-finder (app)
  (:documentation "Open APP's inline Quick-Jump bar pre-filtered to SIDE2 Agents & Shells ('# ') mode.")
  (:method ((app t)) nil))
(defgeneric open-or-create-file (app query &key base-dir)
  (:documentation "Open an existing file matching QUERY, or open an empty Editor buffer targeting QUERY when sensible (otherwise an untitled buffer that prompts for a path on save).")
  (:method ((app t) query &key base-dir) (declare (ignore query base-dir)) nil))
(defgeneric open-save-as-dialog (app &optional buffer initial-path)
  (:documentation "Show the inline Save As path bar above the Editor so the user can specify a file path.")
  (:method ((app t) &optional buffer initial-path) (declare (ignore buffer initial-path)) nil))
(defgeneric close-save-as-dialog (app &key focus)
  (:documentation "Hide the inline Save As path bar without saving.")
  (:method ((app t) &key focus) (declare (ignore focus)) nil))
(defgeneric save-as-dialog-open-p (app)
  (:documentation "True when APP's inline Save As path bar is currently visible.")
  (:method ((app t)) nil))
(defgeneric record-recent-file (app path)
  (:documentation "Record PATH as a recently opened document for Quick-Jump ranking.")
  (:method ((app t) path) (declare (ignore path)) nil))
(defgeneric build-attention-strip (app)
  (:documentation "Build the retained inline waiting-agent Attention Strip for APP.")
  (:method ((app t)) nil))
(defgeneric refresh-attention-strip (app)
  (:documentation "Poll waiting Side2 prompts and update APP's Attention Strip (0 B when idle).")
  (:method ((app t)) nil))
(defgeneric attention-strip-visible-p (app)
  (:documentation "Return true while APP's waiting-agent Attention Strip is visible.")
  (:method ((app t)) nil))
(defgeneric save-workbench-state (app)
  (:documentation "Persist APP's layout, zoom, workspace root, and recent files to disk.")
  (:method ((app t)) nil))
(defgeneric restore-workbench-state (app)
  (:documentation "Restore APP's persisted layout, zoom, workspace root, and recent files.")
  (:method ((app t)) nil))
(defgeneric send-to-lisp-shell (app &optional text)
  (:documentation "Send TEXT (or the active Editor selection/form/line) to APP's glish shell.")
  (:method ((app t) &optional text) (declare (ignore text)) nil))

(defclass workbench-app (ui-window-app)
  ((widgets :initform (make-hash-table) :reader widgets)
   (published-modes :initform nil :accessor published-modes)
   (published-drawers :initform nil :accessor published-drawers)
   (extension-views :initform (make-hash-table) :reader extension-views)
   (core-panes :initform (make-hash-table :test #'equal) :reader core-panes)
   (badge-values :initform (make-hash-table) :reader badge-values)
   (badge-specs :initform nil :accessor badge-specs)
   (shell-model :initform nil :accessor shell-model)
   (repl-busy :initform nil :accessor repl-busy-p)
   (notes-model :initform nil :accessor notes-model)
   (file-versions :initform (make-hash-table) :reader file-versions)
   (overlay :initform nil :accessor overlay-p)
   (stowed :initform nil :accessor stowed-p)
   (code :reader workbench-code)
   (handbook-chapter :initform :quickstart :accessor handbook-chapter)
   (docs-section :initform :protocols :accessor docs-section)
   (docs-change-test :initform nil :accessor docs-change-test)
   (extension-error-p :initform nil :accessor extension-error-p)
   (doc-splices :initform nil :accessor doc-splices)
   (buffers :initform nil :accessor documents)
   (lessons :initform nil :accessor lessons)
   (lesson :initform nil :accessor selected-lesson)
   (evaluator :initform (ev:make-evaluator :sandbox-mode :generix) :reader evaluator)
   (target :initform :sandbox :accessor run-target)
   (job :initform nil :accessor active-job)
   (owner :initform nil :accessor active-owner)
   (submission-buffer :accessor submission-buffer)
   (submission-line :accessor submission-line)
   (submission-text :accessor submission-text)
   (state :initform :idle :accessor observed-state)
   (generation :initform 0 :accessor observed-generation)
   (output :initform nil :accessor output-lines)
   (inspector :initform nil :accessor inspector)
   (results :initform nil :accessor results)
   (incidents :initform nil :accessor incidents)
   (window-source :initform (constantly nil) :accessor window-source)
   (repaint-workspace :initform nil :accessor repaint-workspace)
   (on-close :initform nil :accessor on-close)
   (split-mode :initform nil :accessor workbench-split-mode)
   (split-direction :initform :right :accessor workbench-split-direction)
   (focused-split :initform :primary :accessor workbench-focused-split)
   (split-stashed-index :initform nil :accessor split-stashed-index)
   (split-stashed-pane :initform nil :accessor split-stashed-pane)
   (previous-mode :initform nil :accessor previous-workbench-mode))
  (:documentation "Retained desktop studio hosting editing, evaluation, notebook and documentation workspaces.")
  (:default-initargs :title "Generix Super-Workbench"))

(defmethod generix.windows::%app-covers-pane-p ((app workbench-app) theme)
  ;; UI-WINDOW-APP calls PANE-HEADER before any Workbench widgets paint.
  (generix.theme::opaque-window-frame-p theme))

(dolist (pair '((workbench-split-mode      . "Return the mode keyword mounted in APP's secondary workspace split, or NIL.")
                (workbench-split-direction . "Return APP's secondary split direction (:RIGHT or :BELOW).")
                (workbench-focused-split   . "Return which workspace split pane currently holds focus (:PRIMARY or :SECONDARY).")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun widget (app id) (gethash id (widgets app)))
(defun control (app type id &rest args)
  (setf (gethash id (widgets app)) (apply #'make-instance type :id id args)))
(defun button (text action &rest args)
  (apply #'make-instance 'ui-button :label text :on-click action args))
(defun column (&rest children) (make-instance 'ui-vstack :children children))
(defun strip (&rest children) (make-instance 'ui-hstack :children children))
(defun scroller (content) (make-instance 'ui-scroll-view :children (list content) :weight 1))
(defun label (text) (make-instance 'ui-label :text text))
(defun status (app text) (setf (ui-label-text (widget app :status)) text))

;;; A deck shows one child at a time and draws no tab strip. The rail selects
;;; the workspace page; the header shows the action page of the same mode.
(defclass deck (ui-deck)
  ()
  (:documentation "Headerless multi-page container (Workbench alias for UI-DECK)."))

(defvar *suppress-deck-hooks* nil
  "When true, programmatic index restoration skips extension on-leave/on-enter hooks.")

;;; Extensions are installed on the UI thread. Builders receive the Workbench
;;; and return a fresh, unattached retained node. Other callbacks take the app.
(defstruct extension id label order key-chord badge-fn header-builder body-builder
           on-enter on-leave poll-fn description error-handler)
(defvar *mode-registry* (make-hash-table))
(defvar *drawer-registry* (make-hash-table))
(defvar *builtin-modes* (make-hash-table))
(defvar *builtin-drawers* (make-hash-table))
(defvar *registering-builtins* nil)
(defvar *live-workbenches* (make-hash-table :weakness :key))
(defvar *extension-error-handler* nil "Bound by a plugin loader while installing definitions.")
;; A side table, so that a live reload does not change the layout of EXTENSION.
(defvar *mode-icons* (make-hash-table :test 'eq :weakness :key)
  "The icon each mode descriptor was defined with.")

(defun sorted-extensions (registry)
  (sort (loop for item being the hash-values of registry collect item)
        (lambda (a b)
          (if (= (extension-order a) (extension-order b))
              (string< (extension-id a) (extension-id b))
              (< (extension-order a) (extension-order b))))))
(defun list-workbench-modes ()
  "Return the registered mode descriptors in rail order."
  (sorted-extensions *mode-registry*))
(defun list-workbench-drawers ()
  "Return the registered context drawers in display order."
  (sorted-extensions *drawer-registry*))
(defun find-workbench-mode (id)
  "Look up a mode descriptor by its keyword ID, or return NIL."
  (gethash id *mode-registry*))
(defun workbench-builtin-mode-p (id)
  "Return T when ID has a built-in Workbench mode descriptor."
  (not (null (gethash id *builtin-modes*))))
(defun find-workbench-drawer (id)
  "Look up a drawer descriptor by its keyword ID, or return NIL."
  (gethash id *drawer-registry*))

(defun install-extension (registry id label order options)
  (check-type id keyword)
  (check-type order real)
  (check-type label (or null string))
  (check-type (getf options :key-chord) (or null string))
  (check-type (getf options :icon) (or null keyword))
  (let ((entry (apply #'make-extension :id id :label (or label (string-capitalize id))
                      :order order :error-handler *extension-error-handler*
                      :allow-other-keys t options)))
    ;; Recorded before the open Workbenches build this mode's rail button.
    (when (getf options :icon) (setf (gethash entry *mode-icons*) (getf options :icon)))
    (let ((defaults (if (eq registry *mode-registry*) *builtin-modes* *builtin-drawers*)))
      (when *registering-builtins*
        ;; A core reload updates the fallback beneath an active override.
        (let ((old (gethash id defaults)))
          (setf (gethash id defaults) entry)
          (when (and old (gethash id registry) (not (eq old (gethash id registry))))
            (return-from install-extension entry))))
      (setf (gethash id registry) entry))
    (refresh-workbench-extensions)
    entry))
(defun define-workbench-mode (id &key label (order 50) key-chord badge-fn header-builder body-builder
                                   on-enter on-leave poll-fn description icon)
  "Install or replace a workspace. KEY-CHORD is a chord string such as Ctrl+5 or
Ctrl+Alt+S matched by FORMAT-KEY-CHORD for dispatch and display.
BADGE-FN returns a string or NIL. All callbacks receive the Workbench instance.
ICON names the 16 pixel icon of the mode's rail button. A mode defined without
one takes the bundled icon that shares its name, if there is one."
  (install-extension *mode-registry* id label order
                     (list :key-chord key-chord :badge-fn badge-fn :header-builder header-builder
                           :body-builder body-builder :on-enter on-enter :on-leave on-leave
                           :poll-fn poll-fn :description description :icon icon)))
(defun workbench-mode-icon (mode)
  "The icon of MODE, a mode descriptor or the name of one: the :ICON it was
defined with, or else the bundled icon that shares its name, or NIL."
  (let ((spec (if (extension-p mode) mode (find-workbench-mode mode))))
    (when spec
      (or (gethash spec *mode-icons*)
          (and (generix.jewel:jewel-icon-known-p (extension-id spec)) (extension-id spec))))))
(defun define-workbench-drawer (id &key label title (order 50) badge-fn body-builder builder on-enter poll-fn refresh description)
  "Install or replace a context drawer. Builder and callbacks take the Workbench.
TITLE aliases LABEL, BUILDER aliases BODY-BUILDER, and REFRESH aliases POLL-FN/ON-ENTER."
  (install-extension *drawer-registry* id (or label title) order
                     (list :badge-fn badge-fn
                           :body-builder (or body-builder builder)
                           :on-enter (or on-enter refresh)
                           :poll-fn (or poll-fn refresh)
                           :description description)))
(defun remove-extension (registry defaults id)
  (let ((current (gethash id registry)) (builtin (gethash id defaults)))
    (when current
      (cond ((and builtin (not (eq builtin current))) (setf (gethash id registry) builtin))
            ((and (eq registry *mode-registry*) (eq id :code)) (return-from remove-extension nil))
            (t (remhash id registry)))
      (refresh-workbench-extensions)
      t)))
(defun remove-workbench-mode (id)
  "Remove the mode or restore the built-in descriptor beneath an override."
  (remove-extension *mode-registry* *builtin-modes* id))
(defun remove-workbench-drawer (id)
  "Remove the drawer or restore the built-in it overrides."
  (remove-extension *drawer-registry* *builtin-drawers* id))

(defun extension-problem (spec app condition)
  (when (extension-error-handler spec) (funcall (extension-error-handler spec) condition))
  (setf (extension-error-p app) t)
  (status app (princ-to-string condition)))
(defun call-extension (spec function app)
  (when function
    (handler-case (funcall function app)
      (error (c) (extension-problem spec app c) nil))))

;;; Private 32x32 pixel-art icons bundled for Super-Workbench modes & pins
;;; (kept separate from generix.icons::*icons* so the core 10-icon registry stays exact).
(defvar *workbench-icon-files*
  '((:repl       . "assets/icons/workbench/repl.png")
    (:lisp-shell . "assets/icons/workbench/lisp-shell.png")
    (:terminal   . "assets/icons/workbench/terminal.png")
    (:docs       . "assets/icons/workbench/docs.png")
    (:logs       . "assets/icons/workbench/logs.png")
    (:shaders    . "assets/icons/apps/theme.png")
    (:pin        . "assets/icons/workbench/pin.png")))
(defvar *workbench-icons* (make-hash-table :test #'eq :synchronized t))

(defun find-workbench-icon (id)
  (when id
    (let ((entry (gethash id *workbench-icons* :missing)))
      (if (not (eq entry :missing))
          entry
          (let* ((rel (cdr (assoc id *workbench-icon-files*)))
                 (path (and rel (ignore-errors (asdf:system-relative-pathname :generix rel))))
                 (found (and path (ignore-errors (probe-file path))))
                 (icon (when found
                         (ignore-errors
                           (generix.icons::%make-icon id found)))))
            (when icon (ignore-errors (generix.icons::realize-icon icon)))
            (setf (gethash id *workbench-icons*) icon))))))

(defun draw-workbench-icon (canvas id x y &key (size 16) (alpha 255))
  "Draw ID via generix.jewel if bundled globally, else via Super-Workbench's own icon cache."
  (cond ((null id) nil)
        ((and (generix.jewel:jewel-icon-known-p id) (generix.jewel:jewel-icons-available-p))
         (generix.jewel:jewel-icon canvas id x y :size size :alpha alpha))
        (t
         (let ((icon (find-workbench-icon id)))
           (when icon
             (generix.icons:canvas-draw-icon canvas icon x y :size size :alpha alpha)
             t)))))

(defun workbench-icon-known-p (id)
  (or (generix.jewel:jewel-icon-known-p id)
      (not (null (assoc id *workbench-icon-files*)))))

;;; Per-mode accent colors for the 2px machined header hairline and rail LEDs.
(defparameter *mode-accent-colors*
  '((:code       . #xD94E5EFF)
    (:repl       . #xE0AF68FF)
    (:lisp-shell . #x52D17AFF)
    (:terminal   . #x7DCFFFFF)
    (:notes      . #xE5B567FF)
    (:docs       . #x7AA2F7FF)
    (:logs       . #xF59E0BFF)
    (:shaders    . #xFF9E64FF)
    (:settings   . #xBB9AF7FF)))

(defun mode-accent-rgba (mode theme)
  (or (cdr (assoc mode *mode-accent-colors*))
      (bevel-ramp-hi (theme-active-ramp theme))))

;;; Per-Workbench auxiliary UI state (weak-keyed so live reloads keep slot layout stable).
(defvar *rail-modes* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> :full | :slim | :hidden.")
(defvar *rail-last-visible* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> :full | :slim (restored when unhiding rail).")
(defvar *mode-leds* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> hash-table of mode-id -> rgba (or NIL).")
(defvar *zen-snapshots* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> plist (:rail-mode ... :drawer ... :notes-sidebar ...) while in Zen mode.")

(defun mode-led-rgba (app mode)
  "Return the active LED RGBA color for MODE in APP, or NIL."
  (let ((tbl (gethash app *mode-leds*)))
    (and tbl (gethash mode tbl))))

(defun set-mode-led (app mode rgba)
  "Set or clear (RGBA=NIL) the 5x5 hardware activity LED on MODE's rail button."
  (let ((tbl (or (gethash app *mode-leds*)
                 (setf (gethash app *mode-leds*) (make-hash-table :test #'eq)))))
    (let ((old (gethash mode tbl)))
      (unless (eql old rgba)
        (if rgba (setf (gethash mode tbl) rgba) (remhash mode tbl))
        (let ((rail (widget app :rail)))
          (when rail (ui-invalidate rail))))))
  rgba)

(defun rail-mode (app)
  "Return APP's current mode rail presentation: :FULL, :SLIM (icon-only), or :HIDDEN."
  (or (gethash app *rail-modes*) :full))

(defun rail-slim-p (app)
  (eq :slim (rail-mode app)))

(defun workbench-show-repl-in-rail-p ()
  "Return T when the :REPL mode button is configured to stay visible in the Workbench mode rail."
  (and (find-setting :workbench-show-repl-in-rail)
       (not (null (setting-value :workbench-show-repl-in-rail)))))

(defun %repl-rail-button-visible-p (app)
  "Return T when APP's :RAIL-REPL button should be shown (setting enabled, or :REPL currently active/split)."
  (or (workbench-show-repl-in-rail-p)
      (and app
           (widget app :center)
           (or (eq :repl (ignore-errors (workbench-mode app)))
               (eq :repl (workbench-split-mode app))))))

(defun sync-repl-rail-visibility (app)
  "Synchronize APP's :RAIL-REPL button visibility with :WORKBENCH-SHOW-REPL-IN-RAIL and active mode."
  (let ((btn (and app (widget app :rail-repl))))
    (when btn
      (let ((want (not (null (%repl-rail-button-visible-p app)))))
        (unless (eq want (ui-visible-p btn))
          (setf (ui-visible-p btn) want)
          (let ((rail (widget app :rail))
                (root (ui-app-root app)))
            (when rail (setf (rail-last-mode rail) nil))
            (when root
              (ui-repair-root root)
              (ui-invalidate root :layout t)))))))
  app)

(defclass mode-deck (deck) ((app :initarg :app :reader deck-app)))
(defun workbench-mode (app)
  "Return the stable keyword of the selected workspace in APP."
  (let ((index (ui-selected-index (widget app :center))))
    (if (published-modes app)
        (extension-id (nth index (published-modes app)))
        (nth index '(:code :repl :notes :docs)))))
(declaim (ftype function workbench-split-open-p workbench-split-swap focus-workspace))
(defun select-mode (app mode)
  "Select MODE in APP, invoking the workspace transition hooks.
:TERMINAL aliases cleanly to :LISP-SHELL (glish).
When a split is open and MODE is currently the secondary split pane, swaps
primary and secondary so MODE becomes primary while keeping the split open."
  (let* ((mode (if (eq mode :terminal) :lisp-shell mode))
         (prev (ignore-errors (workbench-mode app))))
    (when (and (workbench-split-open-p app)
               (eq mode (workbench-split-mode app)))
      (workbench-split-swap app)
      (setf (workbench-focused-split app) :primary)
      (focus-workspace app)
      (let ((p (widget app :split-primary))
            (s (widget app :split-secondary)))
        (when p (ui-invalidate p))
        (when s (ui-invalidate s)))
      (return-from select-mode mode))
    (when (and prev (not (eq prev mode)))
      (setf (previous-workbench-mode app) prev))
    (when (workbench-split-open-p app)
      (setf (workbench-focused-split app) :primary))
    (setf (ui-selected-index (widget app :center))
          (or (position mode (published-modes app) :key #'extension-id)
              (error "Unknown Workbench mode ~S" mode)))
    ;; Entering a mode acknowledges its background activity LED.
    (set-mode-led app mode nil)
    (refresh-pin-buttons app)
    (unless (eq prev mode)
      (generix.jewel:jewel-sound :click))
    (when (workbench-split-open-p app)
      (let ((p (widget app :split-primary))
            (s (widget app :split-secondary)))
        (when p (ui-invalidate p))
        (when s (ui-invalidate s))))
    mode))

;;; One mode of the rail: its icon, label, and optional hardware activity LED.
(defclass rail-button (ui-button)
  ((app :initarg :app :initform nil :reader rail-button-app)
   (mode-id :initarg :mode-id :initform nil :reader rail-button-mode-id)))
(defconstant +rail-icon-size+ 16)
(defun rail-button-icon (node) (generix.ui:ui-button-icon node))
(defmethod ui-measure ((node rail-button) w h)
  (declare (ignore w h))
  (let ((slim (and (rail-button-app node) (rail-slim-p (rail-button-app node)))))
    (if slim
        (values 28 28)
        (values (+ 16
                   (if (and (rail-button-icon node) (workbench-icon-known-p (rail-button-icon node)))
                       (+ +rail-icon-size+ 4)
                       0)
                   (measure-text (ui-label-text node) :font :ui))
                24))))
(defmethod ui-render ((node rail-button) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (w (ui-w node)) (h (ui-h node))
         (app (rail-button-app node))
         (slim (and app (rail-slim-p app)))
         (afn (ui-button-active-fn node))
         (current (and afn (funcall afn)))
         (hovered (eq node (ui-hovered-node root)))
         (pressed (ui-pressed-p node))
         (enabled (ui-enabled-p node))
         (litho (litho-theme-p theme))
         (fg
           (if litho
               (cond ((not enabled) (theme-disabled-fg theme))
                     (current (if (theme-chrome-light-p theme)
                                  (theme-surface-2 theme)
                                  (theme-well-fg theme)))
                     (t (bevel-ramp-fg (theme-chrome-ramp theme))))
               (let ((ramp (if (or current hovered)
                               (theme-active-ramp theme)
                               (theme-chrome-ramp theme))))
                 (if enabled (bevel-ramp-fg ramp) (bevel-ramp-lo ramp))))))
    (if litho
        (progn
          (canvas-fill-rect canvas x y w h
                            (cond (current (if (theme-chrome-light-p theme)
                                               (theme-hairline theme)
                                               (theme-surface-2 theme)))
                                  ((or hovered pressed) (theme-surface-2 theme))
                                  (t (theme-surface-0 theme))))
          (if current
              (canvas-fill-rect canvas x y (min 3 w) h (theme-signal-accent theme))
              (when (> h 1)
                (canvas-fill-rect canvas x (+ y h -1) w 1 (theme-rule-muted theme)))))
        (let* ((ramp (if (or current hovered)
                         (theme-active-ramp theme)
                         (theme-chrome-ramp theme)))
               (accent (if (and current (rail-button-mode-id node))
                           (mode-accent-rgba (rail-button-mode-id node) theme)
                           (theme-chrome-warn-fg theme))))
          (if current
              (generix.jewel:jewel-bevel canvas x y w h (bevel-ramp-base ramp) (bevel-ramp-hi ramp)
                                         (bevel-ramp-lo ramp) :bevel 2 :sunken-p pressed
                                         :accent-top-rgba accent)
              (paint-bevel canvas x y w h (bevel-ramp-base ramp) (bevel-ramp-hi ramp)
                           (bevel-ramp-lo ramp) :sunken-p pressed))))
    (if slim
        (unless (draw-workbench-icon canvas (rail-button-icon node)
                                     (+ x (max 2 (floor (- w +rail-icon-size+) 2)))
                                     (+ y (max 2 (floor (- h +rail-icon-size+) 2)))
                                     :size +rail-icon-size+)
          (let ((lbl (ui-label-text node)))
            (when (plusp (length lbl))
              (canvas-draw-text canvas (subseq lbl 0 1) (+ x (max 4 (floor (- w 8) 2)))
                                (+ y (max 1 (floor (- h 15) 2)))
                                fg :font :ui-bold))))
        (let ((room (if (draw-workbench-icon canvas (rail-button-icon node) (+ x 6)
                                             (+ y (floor (- h +rail-icon-size+) 2))
                                             :size +rail-icon-size+)
                        (+ +rail-icon-size+ 4)
                        0)))
          (canvas-draw-text canvas (ui-label-text node) (+ x 6 room) (+ y (max 1 (floor (- h 15) 2)))
                            fg :font :ui)))
    ;; Hardware 5x5 activity LED in upper-right corner when signaled.
    (let ((led (and app (rail-button-mode-id node) (mode-led-rgba app (rail-button-mode-id node)))))
      (when (and led (> w 14) (> h 10))
        (let ((lx (+ x w -8)) (ly (+ y 4)))
          (canvas-fill-rect canvas (1- lx) (1- ly) 7 7 (theme-hairline theme))
          (canvas-fill-rect canvas lx ly 5 5 led))))))

;;; The header across the top of the studio: one machined bar that holds the
;;; current mode's actions, the status badge and the window controls, finished
;;; with a crisp 2px per-mode accent hairline along its lower bevel.
(defclass workbench-header (ui-hstack)
  ((app :initarg :app :initform nil :accessor header-app))
  (:default-initargs :padding 3 :gap 4))
(defmethod ui-render ((node workbench-header) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root))
        (w (ui-w node)) (h (ui-h node)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h (theme-chrome-base theme))
          (when (> h 1)
            (canvas-fill-rect canvas x (+ y h -1) w 1 (theme-rule-muted theme))))
        (let ((ramp (theme-chrome-ramp theme)))
          (generix.jewel:jewel-bevel canvas x y w h
                                     (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                     :bevel 1)
          (let ((app (header-app node)))
            (when (and app (> h 4))
              (canvas-fill-rect canvas x (+ y h -2) w 2 (mode-accent-rgba (workbench-mode app) theme)))))))
  (call-next-method))

;;; The rail owns the viewport. Its stack keeps the full height of every
;;; button, including pins below the fold, but never scrolls horizontally.
(defclass rail-items (ui-vstack) () (:default-initargs :gap 4 :padding 2))
(defmethod ui-measure ((items rail-items) w h)
  (multiple-value-bind (width height) (call-next-method)
    (values (min w width) height)))

(defmethod ui-layout ((items rail-items) x y w h)
  ;; Keep the original side margins when the scrollbar is hidden.
  (let ((inset (if (= w (ui-w (ui-parent items))) 4 0)))
    (call-next-method items (+ x inset) y (max 0 (- w (* 2 inset))) h)))

(defclass mode-rail (ui-scroll-view)
  ((app :initarg :app :reader rail-app)
   (last-mode :initform nil :accessor rail-last-mode)
   (last-height :initform 0 :accessor rail-last-height))
  (:default-initargs :min-w 112 :auto-hide-p t))

(defmethod ui-measure ((rail mode-rail) w h)
  ;; Preserve the old 6px margins in the preferred width. Let the scrollbar
  ;; use the spare space rather than widening the rail when pins are added.
  (values (+ 8 (ui-measure (first (ui-children rail)) w h)) (ui-min-h rail)))

(defun reveal-rail-button (rail button)
  (let* ((top (- (ui-y button) (ui-y rail)))
         (bottom (+ top (ui-h button)))
         (height (generix.ui::viewport-height rail)))
    (cond ((minusp top) (ui-scroll-to rail :y (+ (ui-scroll-y rail) top)))
          ((> bottom height) (ui-scroll-to rail :y (+ (ui-scroll-y rail) (- bottom height)))))))

(defmethod ui-layout :after ((rail mode-rail) x y w h)
  (declare (ignore x y w))
  ;; Reveal on navigation or resize only. An unrelated layout (e.g. the
  ;; Notes countdown) must leave a manually scrolled pin list alone.
  (let* ((app (rail-app rail))
         (mode (workbench-mode app))
         (focus (ui-focused-node (ui-app-root app)))
         (items (first (ui-children rail))))
    (unless (and (eq mode (rail-last-mode rail)) (= h (rail-last-height rail)))
      (setf (rail-last-mode rail) mode (rail-last-height rail) h)
      (let ((button (if (and focus (eq items (ui-parent focus))) focus
                        (third (gethash (find-workbench-mode mode) (extension-views app))))))
        (when (and button (ui-visible-p button)) (reveal-rail-button rail button))))))

(defmethod ui-handle-key ((rail mode-rail) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop (logand mods #x4d))
             (member ks '(#xff50 #xff52 #xff54 #xff55 #xff56 #xff57)))
    ;; Home/End and the arrow and page keys move focus, never activate a pin.
    (let* ((root (ui-root-of rail))
           (focus (or (ui-focused-node root) rail))
           (up (member ks '(#xff52 #xff55)))
           (height (generix.ui::viewport-height rail))
           (target (case ks
                     (#xff50 most-negative-fixnum)
                     (#xff57 most-positive-fixnum)
                     (#xff55 (- (ui-y focus) height))
                     (#xff56 (+ (ui-y focus) height))
                     (#xff52 (1- (ui-y focus)))
                     (#xff54 (1+ (ui-y focus)))))
           (choice nil))
      (dolist (item (ui-children (first (ui-children rail))))
        (when (and (ui-focusable-p item) (ui-visible-p item) (ui-enabled-p item))
          (when (or (not choice) (not up) (<= (ui-y item) target))
            (setf choice item))
          (when (and (not up) (>= (ui-y item) target)) (return))))
      (when choice
        (ui-focus root choice)
        (case ks
          (#xff50 (ui-scroll-to rail :y 0))
          (#xff57 (ui-scroll-to rail :y (ui-h (first (ui-children rail)))))
          ((#xff55 #xff56)
           (ui-scroll-to rail :y (+ (ui-scroll-y rail) (if up (- height) height)))
           (reveal-rail-button rail choice))
          (otherwise (reveal-rail-button rail choice)))
        t))))

(defmethod ui-render ((node mode-rail) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root))
        (w (ui-w node)) (h (ui-h node)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h (theme-surface-0 theme))
          (when (> w 1)
            (canvas-fill-rect canvas (+ x w -1) y 1 h (theme-hairline theme))))
        (let ((ramp (theme-chrome-ramp theme)))
          (paint-bevel canvas x y w h
                       (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :sunken-p t))))
  (call-next-method))

;;; Rail toggle button: left-click toggles Hide/Show; right-click cycles Full -> Slim -> Hidden.
(defclass rail-toggle-button (ui-button)
  ((app :initarg :app :reader rail-toggle-app)))
(defmethod ui-pointer-action ((node rail-toggle-button) (button (eql 273)))
  (values :cycle "Cycle Full / Slim (icons) / Hidden rail"))
(defmethod ui-handle-pointer ((node rail-toggle-button) phase x y button mods)
  (if (and (eq phase :press) (= button 273))
      (progn (cycle-rail-mode (rail-toggle-app node)) t)
      (call-next-method)))

;;; Zero-clutter workspace splits: invisible in single-pane mode (0 extra px,
;;; 0 extra chrome, 0 B idle allocation). While open, a split-placeholder holds
;;; the moved mode's slot in :center so mode indices never shift.
(defclass split-placeholder (ui-node)
  ((mode-id :initarg :mode-id :initform nil :reader placeholder-mode-id))
  (:default-initargs :visible-p nil :focusable-p nil))

(defclass split-pane-frame (ui-container)
  ((app :initarg :app :reader frame-app)
   (slot :initarg :slot :reader frame-slot))
  (:default-initargs :weight 1 :focusable-p nil))

(defun workbench-split-open-p (app)
  "Return true when APP currently displays a secondary split pane alongside primary."
  (not (null (workbench-split-mode app))))

(defun %split-slot-of-node (app node)
  "Return :PRIMARY, :SECONDARY, or NIL if NODE lies inside one of APP's split frames."
  (let ((primary (widget app :split-primary))
        (secondary (widget app :split-secondary)))
    (loop for n = node then (ui-parent n) while n
          do (cond ((eq n primary) (return :primary))
                   ((eq n secondary) (return :secondary))))))

(defun %set-focused-split (app slot)
  (when (and slot (not (eq slot (workbench-focused-split app))))
    (setf (workbench-focused-split app) slot)
    (let ((p (widget app :split-primary))
          (s (widget app :split-secondary)))
      (when p (ui-invalidate p))
      (when s (ui-invalidate s)))))

(defmethod ui-render :after ((node split-pane-frame) canvas theme root)
  (let ((app (frame-app node)))
    (when (and app (workbench-split-open-p app))
      (let ((x (ui-draw-x node root))
            (y (ui-draw-y node root))
            (w (ui-w node))
            (h (ui-h node)))
        (when (and (plusp w) (plusp h))
          (if (litho-theme-p theme)
              (if (eq (frame-slot node) (workbench-focused-split app))
                  (canvas-stroke-rect canvas x y w h 2 (theme-signal-accent theme))
                  (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme)))
              (if (eq (frame-slot node) (workbench-focused-split app))
                  (let* ((mode (if (eq (frame-slot node) :primary)
                                   (workbench-mode app)
                                   (workbench-split-mode app)))
                         (accent (mode-accent-rgba mode theme))
                         (border (bevel-ramp-base (theme-active-ramp theme))))
                    (canvas-stroke-rect canvas x y w h 1 border)
                    (canvas-fill-rect canvas x y w (min 2 h) accent))
                  (canvas-stroke-rect canvas x y w h 1
                                      (bevel-ramp-lo (theme-chrome-ramp theme))))))))))

(defmethod ui-handle-pointer :before ((node split-pane-frame) phase x y button mods)
  (declare (ignore x y mods))
  (let ((app (frame-app node)))
    (when (and app (eq phase :press) (member button '(272 273 274)) (workbench-split-open-p app))
      (%set-focused-split app (frame-slot node)))))

(defmethod app-pointer-button :after ((app workbench-app) win eng sx sy button state mods)
  (declare (ignore eng mods))
  (when (and (= state 1) (member button '(272 273 274)) (workbench-split-open-p app))
    (let* ((target (generix.ui::window-node-at win sx sy))
           (slot (and target (%split-slot-of-node app target))))
      (when slot
        (%set-focused-split app slot)))))

(defclass workspace-split (ui-split-pane)
  ((app :initarg :app :reader split-app))
  (:default-initargs :orientation :horizontal :collapsed-p t :hide-sash-when-collapsed-p t
                     :ratio 0.5f0 :preserve-ratio-p t :weight 1 :focusable-p nil)
  (:documentation "Zero-clutter workspace split pane hiding its sash when collapsed and preserving ratio across resizes."))

(defmethod ui-measure ((node workspace-split) w h)
  (if (split-collapsed-p node)
      (let ((child (first (ui-active-children node))))
        (if child (ui-measure child w h) (values 0 0)))
      (call-next-method)))

(defmethod ui-handle-key ((node workspace-split) kc ks mods state)
  (declare (ignore kc ks mods state))
  nil)

;;; The drawer keeps its share of the window when the window is resized, and
;;; a collapsed drawer gives all of its width to the workspace.
(defclass drawer-split (ui-split-pane)
  ((app :initarg :app :reader split-app)
   (share :initform nil :accessor drawer-share)
   (laid-w :initform 0 :accessor split-laid-w))
  (:default-initargs :click-sash-to-reopen-p t))
(defun window-width (node) (let ((root (ui-root-of node))) (max 1 (if root (ui-w root) (ui-w node)))))
(defmethod ui-layout :before ((node drawer-split) x y w h)
  (when (and (plusp w) (or (null (ui-sash-position node)) (/= w (split-laid-w node))))
    (let* ((window (window-width node))
           ;; A quarter of the window until the user drags the sash.
           (drawer (min (max 240 (round (* (or (drawer-share node) 1/4) window)))
                        (floor (* w 9) 20))))
      ;; Not the accessor: placing the sash here must not ask for another layout.
      (setf (slot-value node 'position) (max 0 (- w drawer)) (split-laid-w node) w))))
(defmethod (setf ui-sash-position) :after (value (node drawer-split))
  ;; Only a drag comes through the accessor; remember the width it chose.
  (when (plusp (ui-w node)) (setf (drawer-share node) (/ (max 0 (- (ui-w node) value)) (window-width node)))))

(defun drawer-open-p (app)
  "Return true if the context drawer occupies part of the workspace."
  (not (split-collapsed-p (widget app :inner))))
(defun (setf rail-mode) (mode app)
  (check-type mode (member :full :slim :hidden))
  (let ((rail (widget app :rail)) (root (ui-app-root app))
        (old (rail-mode app)))
    (setf (gethash app *rail-modes*) mode)
    (unless (eq mode :hidden)
      (setf (gethash app *rail-last-visible*) mode))
    (when rail
      (setf (rail-last-mode rail) nil
            (ui-min-w rail) (if (eq mode :slim) 40 112)
            (ui-visible-p rail) (not (eq mode :hidden)))
      (ui-repair-root root)
      (unless (ui-focused-node root) (focus-workspace app))
      (ui-invalidate root :layout t))
    (unless (eq old mode)
      (generix.jewel:jewel-sound :click))
    mode))

(defun rail-open-p (app)
  "Return true if the mode rail (Editor/REPL/Notes/etc bar) is visible (:FULL or :SLIM)."
  (let ((rail (widget app :rail)))
    (and rail (ui-visible-p rail) (not (eq :hidden (rail-mode app))) t)))
(defun (setf rail-open-p) (open app)
  (setf (rail-mode app) (if open (or (gethash app *rail-last-visible*) :full) :hidden))
  (not (null open)))
(defun toggle-rail (app)
  "Show or hide the mode rail (Editor/REPL/Notes/etc bar)."
  (setf (rail-open-p app) (not (rail-open-p app))))
(defun toggle-slim-rail (app)
  "Toggle between full (112px) and icon-only slim (40px) mode rail."
  (setf (rail-mode app) (if (eq :slim (rail-mode app)) :full :slim)))
(defun cycle-rail-mode (app)
  "Cycle mode rail between :FULL -> :SLIM -> :HIDDEN -> :FULL."
  (setf (rail-mode app)
        (ecase (rail-mode app)
          (:full :slim)
          (:slim :hidden)
          (:hidden :full))))

(defun zen-mode-p (app)
  "Return true while Super-Workbench is in distraction-free Zen mode."
  (not (null (gethash app *zen-snapshots*))))
(defun toggle-zen-mode (app)
  "Toggle Zen mode: collapse Rail, Context Drawer, and Notes sidebar together, or restore them."
  (let ((snap (gethash app *zen-snapshots*)))
    (if snap
        (progn
          (remhash app *zen-snapshots*)
          (setf (rail-mode app) (getf snap :rail-mode :full)
                (drawer-open-p app) (getf snap :drawer t)
                (notes-sidebar-open-p app) (getf snap :notes-sidebar t))
          (status app "Zen mode off"))
        (progn
          (setf (gethash app *zen-snapshots*)
                (list :rail-mode (rail-mode app)
                      :drawer (drawer-open-p app)
                      :notes-sidebar (notes-sidebar-open-p app)))
          (setf (rail-mode app) :hidden
                (drawer-open-p app) nil
                (notes-sidebar-open-p app) nil)
          (status app "Zen mode · F11 or Ctrl+Shift+Z to restore")))
    (generix.jewel:jewel-sound :click)
    (focus-workspace app)
    (zen-mode-p app)))
(defun %first-focusable-in (node)
  "Return the first visible, enabled, focusable descendant of NODE (or NODE itself)."
  (when (and node (ui-visible-p node) (ui-enabled-p node))
    (if (ui-focusable-p node)
        node
        (when (typep node 'ui-container)
          (loop for child in (ui-active-children node)
                thereis (%first-focusable-in child))))))

(defun %mode-pane-node (app mode)
  "Return the mounted pane widget for MODE in APP (in :CENTER or secondary split)."
  (if (and (workbench-split-open-p app) (eq mode (workbench-split-mode app)))
      (split-stashed-pane app)
      (let ((idx (position mode (published-modes app) :key #'extension-id))
            (center (widget app :center)))
        (when (and idx center)
          (nth idx (ui-children center))))))

(defun focus-mode-workspace (app mode)
  "Focus the primary interactive widget inside MODE's workspace pane."
  (let* ((root (ui-app-root app))
         (target
           (case mode
             (:code (workbench-code app))
             (:repl (and (shell-model app) (generix.shell::shell-field (shell-model app))))
             (:notes (if (and (widget app :note-view) (ui-visible-p (widget app :note-view)))
                         (widget app :note-view)
                         (widget app :note-filter)))
             ((:lisp-shell :terminal) (active-terminal-view app :lisp-shell))
             (:logs (focus-logs-workspace app))
             (:docs (case (ui-selected-index (widget app :docs-deck))
                      (0 (widget app :docs-filter)) (1 (widget app :cards))
                      (3 (ui-find-node (widget app :reader-host) :reader-scroll))
                      (2 (let ((table (widget app :chapters)))
                           (when table (find (handbook-chapter app) (ui-children table) :key #'ui-object))))))
             (otherwise
              (%first-focusable-in (%mode-pane-node app mode))))))
    (when target
      (ui-focus root target))))

(defun focus-workspace (app)
  (let ((mode (if (and (workbench-split-open-p app)
                       (eq (workbench-focused-split app) :secondary))
                  (workbench-split-mode app)
                  (workbench-mode app))))
    (focus-mode-workspace app mode)))

(defun %apply-split-direction (app direction &key uncollapse)
  (let* ((ws (widget app :workspace-split))
         (want-orient (if (eq direction :below) :vertical :horizontal)))
    (when ws
      (setf (workbench-split-direction app) direction)
      (unless (eq want-orient (ui-split-orientation ws))
        (setf (slot-value ws 'generix.ui::orientation) want-orient
              (slot-value ws 'position) nil))
      (when uncollapse
        (when (split-collapsed-p ws)
          (setf (slot-value ws 'position) nil))
        (setf (split-collapsed-p ws) nil))
      (ui-invalidate ws :layout t))))

(defun %restore-stashed-split-pane (app)
  "Move any stashed secondary split pane back into :CENTER without changing selection."
  (let ((pane (split-stashed-pane app))
        (idx (split-stashed-index app))
        (center (widget app :center))
        (secondary (widget app :split-secondary)))
    (when secondary
      (ui-rebuild-children secondary nil))
    (when (and pane center)
      (let* ((kids (copy-list (ui-children center)))
             (pos (cond
                    ((and (integerp idx) (< -1 idx (length kids))
                          (typep (nth idx kids) 'split-placeholder))
                     idx)
                    (t (position-if (lambda (n) (typep n 'split-placeholder)) kids)))))
        (when pos
          (setf (nth pos kids) pane)
          (ui-rebuild-children center kids))))
    (setf (workbench-split-mode app) nil
          (split-stashed-index app) nil
          (split-stashed-pane app) nil)))

(defun %mount-secondary-split-pane (app mode idx direction focused-slot)
  "Detach MODE's pane at IDX from :CENTER, leave a SPLIT-PLACEHOLDER, and mount it in :SPLIT-SECONDARY."
  (let* ((center (widget app :center))
         (secondary (widget app :split-secondary))
         (kids (copy-list (ui-children center)))
         (pane (nth idx kids))
         (placeholder (make-instance 'split-placeholder :mode-id mode)))
    (setf (nth idx kids) placeholder)
    (ui-rebuild-children center kids)
    (setf (ui-visible-p pane) t)
    (ui-rebuild-children secondary (list pane))
    (setf (workbench-split-mode app) mode
          (split-stashed-index app) idx
          (split-stashed-pane app) pane
          (workbench-split-direction app) direction
          (workbench-focused-split app) focused-slot)
    (%apply-split-direction app direction :uncollapse t)
    pane))

(defun workbench-split-open (app mode &key (direction :right))
  "Open MODE in APP's secondary workspace split (:DIRECTION :RIGHT or :BELOW)."
  (check-type direction (member :right :below))
  (let* ((mode (if (eq mode :terminal) :lisp-shell mode))
         (modes (published-modes app))
         (idx (position mode modes :key #'extension-id)))
    (unless idx
      (return-from workbench-split-open nil))
    (let ((primary (workbench-mode app))
          (old-split (workbench-split-mode app))
          (spec (nth idx modes)))
      (cond
        ((eq mode primary)
         (if (workbench-split-open-p app)
             (progn
               (%apply-split-direction app direction :uncollapse t)
               (%set-focused-split app :primary)
               (focus-mode-workspace app primary)
               (ui-invalidate (ui-app-root app) :layout t)
               t)
             (progn
               (status app (format nil "Choose a different mode to split alongside ~A"
                                   (extension-label spec)))
               nil)))
        ((and (workbench-split-open-p app) (eq mode old-split))
         (%apply-split-direction app direction :uncollapse t)
         (%set-focused-split app :secondary)
         (focus-mode-workspace app mode)
         (ui-invalidate (ui-app-root app) :layout t)
         (status app (format nil "Split ~A: ~A"
                             (if (eq direction :right) "right" "below")
                             (extension-label spec)))
         t)
        (t
         (when (workbench-split-open-p app)
           (let ((old-spec (find old-split modes :key #'extension-id)))
             (when old-spec
               (call-extension old-spec (extension-on-leave old-spec) app)))
           (%restore-stashed-split-pane app))
         (%mount-secondary-split-pane app mode idx direction :secondary)
         (sync-repl-rail-visibility app)
         (set-mode-led app mode nil)
         (when spec
           (call-extension spec (extension-on-enter spec) app))
         (ui-repair-root (ui-app-root app))
         (focus-mode-workspace app mode)
         (ui-invalidate (ui-app-root app) :layout t)
         (status app (format nil "Split ~A: ~A"
                             (if (eq direction :right) "right" "below")
                             (extension-label spec)))
         (generix.jewel:jewel-sound :click)
         t)))))

(defun workbench-split-set-secondary (app mode)
  "Switch the secondary split pane to MODE (opening a split if closed)."
  (workbench-split-open app mode :direction (workbench-split-direction app)))

(defun workbench-split-close (app &key (keep :focused))
  "Close the active workspace split, restoring its pane to :CENTER.
KEEP may be :FOCUSED (default), :PRIMARY, or :SECONDARY."
  (check-type keep (member :focused :primary :secondary))
  (unless (workbench-split-open-p app)
    (return-from workbench-split-close nil))
  (let* ((primary-mode (workbench-mode app))
         (secondary-mode (workbench-split-mode app))
         (target-mode (if (or (eq keep :secondary)
                              (and (eq keep :focused)
                                   (eq (workbench-focused-split app) :secondary)))
                          secondary-mode
                          primary-mode))
         (ws (widget app :workspace-split))
         (root (ui-app-root app)))
    (unless (eq target-mode secondary-mode)
      (let ((spec (find secondary-mode (published-modes app) :key #'extension-id)))
        (when spec
          (call-extension spec (extension-on-leave spec) app))))
    (%restore-stashed-split-pane app)
    (sync-repl-rail-visibility app)
    (setf (workbench-focused-split app) :primary)
    (when ws
      (setf (split-collapsed-p ws) t
            (slot-value ws 'position) nil))
    (if (and target-mode (not (eq target-mode primary-mode)))
        (select-mode app target-mode)
        (progn
          (ui-repair-root root)
          (focus-workspace app)))
    (ui-invalidate root :layout t)
    (status app "Split closed")
    (generix.jewel:jewel-sound :click)
    t))

(defun workbench-split-swap (app)
  "Swap APP's primary and secondary split panes while preserving split direction."
  (unless (workbench-split-open-p app)
    (return-from workbench-split-swap nil))
  (let* ((m1 (workbench-mode app))
         (m2 (workbench-split-mode app))
         (dir (workbench-split-direction app))
         (focused (workbench-focused-split app))
         (modes (published-modes app))
         (idx1 (position m1 modes :key #'extension-id))
         (idx2 (position m2 modes :key #'extension-id))
         (root (ui-app-root app)))
    (when (and idx1 idx2)
      (%restore-stashed-split-pane app)
      (setf (workbench-focused-split app) :primary)
      (setf (ui-selected-index (widget app :center)) idx2)
      (%mount-secondary-split-pane app m1 idx1 dir focused)
      (sync-repl-rail-visibility app)
      (ui-repair-root root)
      (focus-workspace app)
      (ui-invalidate root :layout t)
      (let ((s1 (nth idx2 modes))
            (s2 (nth idx1 modes)))
        (status app (format nil "Swapped split: ~A | ~A"
                            (if s1 (extension-label s1) m2)
                            (if s2 (extension-label s2) m1))))
      (generix.jewel:jewel-sound :click)
      t)))

(defun workbench-split-focus-other (app)
  "Toggle keyboard focus between primary and secondary split panes."
  (unless (workbench-split-open-p app)
    (return-from workbench-split-focus-other nil))
  (let* ((next (if (eq (workbench-focused-split app) :primary) :secondary :primary))
         (target-mode (if (eq next :primary) (workbench-mode app) (workbench-split-mode app)))
         (p (widget app :split-primary))
         (s (widget app :split-secondary)))
    (setf (workbench-focused-split app) next)
    (focus-mode-workspace app target-mode)
    (when p (ui-invalidate p))
    (when s (ui-invalidate s))
    next))

(defun workbench-quick-split-right (app)
  "Open a vertical side-by-side split with the most recently used other mode (or Notes / Side2 / Editor),
or toggle split direction between :RIGHT and :BELOW when already open."
  (if (workbench-split-open-p app)
      (let* ((next-dir (if (eq (workbench-split-direction app) :right) :below :right))
             (smode (workbench-split-mode app))
             (spec (find smode (published-modes app) :key #'extension-id)))
        (%apply-split-direction app next-dir :uncollapse t)
        (ui-invalidate (ui-app-root app) :layout t)
        (status app (format nil "Split ~A: ~A"
                            (if (eq next-dir :right) "right" "below")
                            (if spec (extension-label spec) smode)))
        (generix.jewel:jewel-sound :click)
        t)
      (let* ((primary (workbench-mode app))
             (prev (previous-workbench-mode app))
             (candidate
               (cond
                 ((and prev (not (eq prev primary)) (find-workbench-mode prev)) prev)
                 ((and (not (eq primary :notes)) (find-workbench-mode :notes)) :notes)
                 ((and (not (eq primary :side2)) (find-workbench-mode :side2)) :side2)
                 ((and (not (eq primary :code)) (find-workbench-mode :code)) :code)
                 (t (let ((other (find-if (lambda (spec) (not (eq (extension-id spec) primary)))
                                          (published-modes app))))
                      (and other (extension-id other)))))))
        (when candidate
          (workbench-split-open app candidate :direction :right)))))
(defun %refresh-active-drawer (app)
  "Invoke the active right-drawer's refresh/poll hook when the drawer is open (0 B when idle)."
  (when (and (widget app :inner) (drawer-open-p app))
    (let* ((right (widget app :right))
           (dspec (and right (nth (ui-selected-index right) (published-drawers app)))))
      (when (and dspec (extension-poll-fn dspec))
        (call-extension dspec (extension-poll-fn dspec) app)))))

(defun (setf drawer-open-p) (open app)
  (let ((split (widget app :inner)) (root (ui-app-root app)))
    (unless (eq (not open) (split-collapsed-p split))
      (setf (split-collapsed-p split) (not open))
      (when open
        (%refresh-active-drawer app))
      (ui-repair-root root)
      ;; Focus that was inside a closing drawer returns to the workspace.
      (unless (ui-focused-node root) (focus-workspace app)))
    open))
(defun toggle-drawer (app)
  "Show or hide the context drawer."
  (prog1 (setf (drawer-open-p app) (not (drawer-open-p app)))
    (generix.jewel:jewel-sound :click)))

;;; Drawer tabs adapt across three width tiers (full -> compact -> crisp narrow
;;; abbreviations in :ui-small) and cache their layout so steady-state rendering
;;; allocates 0 B and tab labels never clip.
(defclass drawer-tabs (ui-tab-view)
  ((app :initarg :app :reader tabs-app)
   (layout-cache-w :initform -1 :accessor drawer-tabs-cache-w)
   (layout-cache-gen :initform -1 :accessor drawer-tabs-cache-gen)
   (layout-cache-src :initform nil :accessor drawer-tabs-cache-src)
   (layout-cache-titles :initform nil :accessor drawer-tabs-cache-titles)
   (layout-cache-widths :initform nil :accessor drawer-tabs-cache-widths)
   (layout-cache-edges :initform nil :accessor drawer-tabs-cache-edges)
   (layout-cache-font :initform :ui :accessor drawer-tabs-cache-font)))

(defun tab-strip-width (titles &key (font :ui) (pad 8))
  (loop for title in titles sum (+ pad (measure-text title :font font))))

(defun %drawer-title-compact (title)
  (cond ((equal title "Inspector") "Inspect")
        ((equal title "Debugger") "Debug")
        (t title)))

(defun %drawer-title-short (title)
  (cond ((equal title "Inspector") "Insp")
        ((equal title "Debugger") "Dbg")
        ((equal title "Buffers") "Buf")
        ((equal title "System") "Sys")
        ((equal title "Output") "Out")
        ((equal title "IDE") "IDE")
        ((equal title "Margin") "Marg")
        ((> (length title) 5) (subseq title 0 4))
        (t title)))

(defun %drawer-titles-eq-p (a b)
  "0 B element-wise EQ check on two title lists (catches in-place badge updates)."
  (loop
    (cond
      ((and (null a) (null b)) (return t))
      ((or (null a) (null b)) (return nil))
      ((not (eq (car a) (car b))) (return nil))
      (t (setf a (cdr a) b (cdr b))))))

(defun %ensure-drawer-tabs-cache (tabs)
  "Recompute cached titles/widths/edges/font for TABS only when width, theme,
or source titles change. Strictly 0 B allocation on cache hit."
  (let ((w (ui-w tabs))
        (gen (theme-generation))
        (src (generix.ui::tab-titles tabs)))
    (unless (and (eql w (drawer-tabs-cache-w tabs))
                 (eql gen (drawer-tabs-cache-gen tabs))
                 (drawer-tabs-cache-edges tabs)
                 (%drawer-titles-eq-p src (drawer-tabs-cache-src tabs)))
      (let ((chosen-titles nil)
            (chosen-font :ui)
            (chosen-pad 8))
        (cond
          ((>= w (tab-strip-width src :font :ui :pad 8))
           (setf chosen-titles src
                 chosen-font :ui
                 chosen-pad 8))
          (t
           (let ((compact (mapcar #'%drawer-title-compact src)))
             (if (>= w (tab-strip-width compact :font :ui :pad 4))
                 (setf chosen-titles compact
                       chosen-font :ui
                       chosen-pad 4)
                 (setf chosen-titles (mapcar #'%drawer-title-short src)
                       chosen-font :ui-small
                       chosen-pad 4)))))
        (let* ((widths (loop for title in chosen-titles
                             collect (measure-text title :font chosen-font)))
               (wants (loop for tw in widths collect (+ chosen-pad tw)))
               (total (max 1 (reduce #'+ wants)))
               (sum 0)
               (edges (append (loop for want in wants
                                    collect (floor (* w sum) total)
                                    do (incf sum want))
                              (list w))))
          (setf (drawer-tabs-cache-w tabs) w
                (drawer-tabs-cache-gen tabs) gen
                (drawer-tabs-cache-src tabs) (copy-list src)
                (drawer-tabs-cache-titles tabs) chosen-titles
                (drawer-tabs-cache-widths tabs) widths
                (drawer-tabs-cache-edges tabs) edges
                (drawer-tabs-cache-font tabs) chosen-font))))
    tabs))

(defun drawer-tab-titles (tabs)
  (%ensure-drawer-tabs-cache tabs)
  (drawer-tabs-cache-titles tabs))

(defun drawer-tab-edges (tabs)
  "Left edge of every tab, then the right edge of the last."
  (%ensure-drawer-tabs-cache tabs)
  (drawer-tabs-cache-edges tabs))

(defmethod ui-render ((node drawer-tabs) canvas theme root)
  (dolist (child (ui-active-children node)) (ui-render child canvas theme root))
  (%ensure-drawer-tabs-cache node)
  (let* ((litho (litho-theme-p theme))
         (total-w (ui-w node))
         (font (drawer-tabs-cache-font node))
         (narrow-p (eq font :ui-small))
         (pad (if narrow-p 2 4))
         (text-y-off (if litho
                         (if narrow-p 6 5)
                         (if narrow-p 5 4))))
    (loop with x = (ui-draw-x node root) and y = (ui-draw-y node root)
          for (left right) on (drawer-tabs-cache-edges node)
          for title in (drawer-tabs-cache-titles node)
          for text-w in (drawer-tabs-cache-widths node)
          for i from 0
          for selected = (= i (ui-selected-index node))
          for tx = (+ x left)
          for tw = (- right left)
          for text-x = (+ tx (max pad (floor (- tw text-w) 2)))
          do (with-canvas-clip (canvas tx y tw 24)
               (if litho
                   (progn
                     (canvas-fill-rect canvas tx y tw 24
                                       (if selected (theme-chrome-base theme) (theme-surface-0 theme)))
                     (if selected
                         (progn
                           (canvas-fill-rect canvas tx y tw 3 (theme-signal-accent theme))
                           (when (plusp left)
                             (canvas-fill-rect canvas tx y 1 24 (theme-hairline theme)))
                           (when (< right total-w)
                             (canvas-fill-rect canvas (+ tx tw -1) y 1 24 (theme-hairline theme))))
                         (progn
                           (canvas-fill-rect canvas tx (+ y 23) tw 1 (theme-hairline theme))
                           (when (< right total-w)
                             (canvas-fill-rect canvas (+ tx tw -1) y 1 23 (theme-rule-muted theme)))))
                     (canvas-draw-text canvas title text-x (+ y text-y-off)
                                       (if selected
                                           (bevel-ramp-fg (theme-chrome-ramp theme))
                                           (theme-chrome-muted-fg theme))
                                       :font font))
                   (let ((ramp (if selected (theme-active-ramp theme) (theme-chrome-ramp theme))))
                     (canvas-fill-bevel-rect canvas tx y tw 24
                                             (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp))
                     (canvas-draw-text canvas title text-x (+ y text-y-off)
                                       (bevel-ramp-fg ramp) :font font)))))))
(defmethod ui-handle-pointer ((node drawer-tabs) phase x y button mods)
  (when (and (= button 272) (eq phase :press) (< (- y (ui-y node)) 24))
    (let ((edges (drawer-tab-edges node)) (point (- x (ui-x node))))
      (setf (ui-selected-index node)
            (max 0 (min (1- (length (ui-children node)))
                        (1- (or (position-if (lambda (edge) (> edge point)) edges) (length edges))))))
      t)))
(defun show-drawer (app id)
  (let ((index (if (integerp id) id (position id (published-drawers app) :key #'extension-id))))
    (when index
      (setf (drawer-open-p app) t)
      (unless (= index (ui-selected-index (widget app :right)))
        (setf (ui-selected-index (widget app :right)) index)))))

;;; The editor view of both Code and Notes. It mixes in the editing core of
;;; lisp/editor.lisp, so Evil modes, the / and : prompt, readline keys, mouse
;;; selection and the clipboard work the same on a Lisp file and on a note.
;;;
;;; One retained chip per document's latest matching revision. Neither result
;;; text nor the chip's display row participates in buffer text or undo.
(defclass ui-code-view (ui-container ed:editor-core)
  ((buffer :initarg :buffer :accessor code-buffer)
   (app :initarg :app :reader code-app)
   (unsaved-fn :initarg :unsaved-fn :initform nil :reader code-unsaved-fn)
   (last-scale-fp :initform generix.canvas:+canvas-scale-fp-one+ :accessor code-last-scale-fp)
   (scroll-remainder-y :initform 0.0f0 :accessor code-scroll-remainder-y)
   (scroll-remainder-x :initform 0.0f0 :accessor code-scroll-remainder-x))
  (:documentation "Focusable viewport presenting one editor buffer and its inline evaluation results.")
  ;; A view opens ready to type. Escape reaches Normal mode.
  (:default-initargs :focusable-p t :weight 1 :min-h 48 :mode :insert))
(defgeneric viewport-unsaved-p (view)
  (:method ((view ui-code-view))
    (or (ed:buffer-modified-p (code-buffer view))
        (let ((fn (code-unsaved-fn view)))
          (and fn (funcall fn view))))))
(defmethod ed:editor-current-buffer ((view ui-code-view)) (code-buffer view))
(defmethod update-instance-for-redefined-class :after ((view ui-code-view) added discarded plist &key)
  (declare (ignore discarded plist))
  ;; A view built before a live reload gained its editing core just now.
  (when (member 'ed::mode added) (setf (ed:editor-mode view) :insert)))
(defmethod (setf ed:editor-status-message) :after (text (view ui-code-view))
  ;; The core's messages ("Yanked 12 chars", "-- NORMAL --") go to the header.
  (let ((app (and (slot-boundp view 'app) (code-app view))))
    (when (and app (plusp (length text)) (widget app :status)) (status app text))))

(defclass result-chip (ui-presentation-chip)
  ((app :initarg :app :reader chip-app) (buffer :initarg :buffer :reader chip-buffer)
   (line :initarg :line :reader chip-line) (revision :initarg :revision :reader chip-revision)
   (target :initarg :target :reader chip-target) (id :initarg :job-id :reader chip-job-id)))

(defvar *live-results* (make-hash-table :synchronized t))
(defun result-object (id)
  "Resolve a spliced live result while its Workbench retains it, including NIL."
  (multiple-value-bind (object found) (gethash id *live-results*)
    (unless found (error "Workbench result ~D has expired" id))
    object))

(defun show-result (view)
  (let* ((buffer (code-buffer view))
         (chip (find buffer (results (code-app view)) :key #'chip-buffer))
         (shown (and chip (= (chip-revision chip) (ed:buffer-revision buffer))
                     (< (chip-line chip) (length (ed:buffer-lines buffer)))
                     chip)))
    ;; The chip takes one display row below the last visual row of its line.
    (setf (ed:buffer-extra-row-line buffer) (and shown (chip-line shown)))
    (ui-rebuild-children view (when shown (list shown)))))

(defconstant +row-height+ 21)
(defconstant +gutter+ 43)
(defconstant +prose-max-width+ 760)
(defun code-font (view) (ed:editor-font-spec view))
(defun code-gutter-font (view) (ed:editor-gutter-font-spec view))
(defun code-row-height (view)
  (let ((px (ed:editor-effective-font-size view)))
    (if (= px 13) +row-height+ (max 14 (+ px 8)))))
(defun code-advance (view)
  (max 1 (measure-text-at-scale "M" (code-last-scale-fp view) :font (code-font view))))
(defun code-gutter (view)
  (let ((px (ed:editor-effective-font-size view)))
    (if (= px 13) +gutter+ (max 36 (+ 19 (* 3 (max 6 (measure-text "0" :font (code-gutter-font view)))))))))
(defvar *notes-prose-max-width* nil
  "Maximum centered prose column width in Notes when sidebar is hidden, or NIL for full width.")
(defvar *workbench-sparks-enabled-p* t
  "When T, saving a document or evaluating a form shows subtle emerald/accent flash feedback.")

(defun code-prose-margin (view)
  "Horizontal centering inset when writing Notes full-width (Notes sidebar hidden on wide screens)."
  (let ((app (and (slot-boundp view 'app) (code-app view)))
        (max-w *notes-prose-max-width*))
    (if (and app (integerp max-w) (plusp max-w)
             (not (eq view (workbench-code app)))
             (not (notes-sidebar-open-p app))
             (> (ui-w view) (+ max-w 80)))
        (floor (- (ui-w view) max-w) 2)
        0)))
(defun code-content-width (view)
  (let ((m (code-prose-margin view)))
    (max 1 (- (ui-w view) (* 2 m)))))
(defun advance () (max 1 (measure-text "M" :font :mono)))
(defun visible-rows (view) (max 1 (floor (- (ui-h view) 6) (code-row-height view))))
(defun visible-cols (view) (max 1 (floor (- (code-content-width view) (code-gutter view) 6) (code-advance view))))
(defun wrap-cols (view)
  "The width at which this view wraps its lines, or NIL when it scrolls sideways.
One column stays free for the cursor after the last character of a row."
  (setf (ed:editor-wrap-cols view)
        (and (ed:editor-line-wrap-p) (> (code-content-width view) (+ (code-gutter view) 6))
             (max 8 (1- (visible-cols view))))))
(defun display-rows (view &optional (extra 0))
  "The display rows on screen, top to bottom: (LINE START END), or (LINE NIL NIL) for the chip."
  (ed:buffer-display-rows (code-buffer view) (+ (visible-rows view) extra) (wrap-cols view)))
(defun reveal-cursor (view)
  (ed:buffer-reveal-cursor (code-buffer view) (visible-rows view) (wrap-cols view) (visible-cols view))
  (ui-invalidate view :layout t))
(defun refresh-zoom-label (view)
  (let* ((app (and (slot-boundp view 'app) (code-app view)))
         (id (if (and app (eq view (workbench-code app))) :code-zoom-reset :note-zoom-reset))
         (btn (and app (widget app id))))
    (when btn
      (let ((txt (format nil "~Dpx" (ed:editor-effective-font-size view))))
        (unless (equal txt (ui-label-text btn))
          (setf (ui-label-text btn) txt))))))
(defun apply-code-zoom (view action)
  (ecase action
    (:in (ed:editor-zoom-in view))
    (:out (ed:editor-zoom-out view))
    (:reset (ed:editor-zoom-reset view)))
  (refresh-zoom-label view)
  (reveal-cursor view))
(defmethod ui-layout ((view ui-code-view) x y w h)
  (let ((chip (first (ui-children view)))
        (gutter (code-gutter view))
        (row-h (code-row-height view)))
    (when chip
      (let ((index (position-if (lambda (row) (null (second row))) (display-rows view 1))))
        ;; A chip scrolled out of the view is laid out below it, out of reach.
        (ui-layout chip (+ x gutter)
                   (if index (+ y 3 (* row-h index)) (+ y h row-h))
                   (min (max 0 (- w gutter 5)) (+ 16 (measure-text (ui-label-text chip) :font :ui)))
                   row-h)))))

(defun paint-code-overlay (view c theme x y)
  "The mode badge in the bottom right corner, or the : and / prompt along the bottom."
  (let* ((w (ui-w view)) (h (ui-h view)) (ramp (theme-chrome-ramp theme))
         (gutter (code-gutter view)))
    (if (ed:editor-minibuffer-active-p view)
        (let ((top (+ y (max 0 (- h +row-height+ 1)))))
          (canvas-fill-bevel-rect c (+ x 1) top (max 0 (- w 2)) +row-height+ (theme-well-base theme)
                                  (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :sunken-p t)
          (canvas-draw-text c (format nil "~A~A_" (ed:editor-minibuffer-prompt view)
                                      (ed:editor-minibuffer-text view))
                            (+ x 6) (+ top 3) (theme-well-fg theme) :font :mono))
        (let* ((label (ed:editor-mode-label view))
               (insert (eq :insert (ed:editor-mode view)))
               (badge (if insert ramp (theme-active-ramp theme)))
               (width (+ 10 (measure-text label :font :mono-small))))
          (when (> w (+ width gutter 24))
            (canvas-fill-rect c (- (+ x w) width 3) (- (+ y h) 19) width 16 (bevel-ramp-base badge))
            (canvas-draw-text c label (- (+ x w) width -2) (- (+ y h) 17)
                              (bevel-ramp-fg badge) :font :mono-small))))
    (when (fboundp 'ide-render-code-footer)
      (ide-render-code-footer view c theme x y))))

(defmethod ui-render ((view ui-code-view) c theme root)
  (setf (code-last-scale-fp view) (canvas-scale-fp c))
  (let* ((b (code-buffer view)) (lines (ed:buffer-lines b))
         (x (ui-draw-x view root)) (y (ui-draw-y view root))
         (margin (code-prose-margin view))
         (content-x (+ x margin)) (content-w (code-content-width view))
         (font (code-font view)) (gfont (code-gutter-font view))
         (row-h (code-row-height view)) (gutter (code-gutter view))
         (ch (nth-value 1 (generix.canvas:font-metrics :font font)))
         (text-dy (max 1 (floor (- row-h ch) 2)))
         (cursor-h (min (max 12 ch) (max 10 (- row-h 2))))
         (cursor-dy (max 1 (floor (- row-h cursor-h) 2)))
         (step (code-advance view)) (cols (wrap-cols view)) (cw (visible-cols view))
         (scroll (if cols 0 (ed:buffer-scroll-col b)))
         (text-x (+ content-x gutter))
         (focused (eq view (ui-focused-node root)))
         (mode (ed:editor-mode view))
         (cursor-line (ed:buffer-cursor-line b)) (cursor-col (ed:buffer-cursor-col b))
         (pattern (ed:editor-search-pattern view))
         (selected (bevel-ramp-base (theme-active-ramp theme)))
         (sel-fg (bevel-ramp-fg (theme-active-ramp theme)))
         (spark (ed:editor-spark-alpha b))
         (spark-rgba (ed:editor-spark-rgba b)))
    (canvas-fill-rect c x y (ui-w view) (ui-h view) (theme-well-base theme))
    (canvas-fill-rect c content-x y (- gutter 5) (ui-h view) (theme-gutter-bg theme))
    (multiple-value-bind (sl sc el ec linewise) (ed:editor-selection-range view)
      (loop for (line start end label) in (ed::editor-paint-rows view b (1+ (visible-rows view)) cols)
            for sy from (+ y 3) by row-h
            when start do
              (let* ((text (aref lines line)) (len (length text)) (lastp (= end len))
                     ;; The columns of TEXT that this row draws: LO up to HI.
                     (lo (if cols start (min len scroll)))
                     (hi (if cols end (min len (+ scroll cw 1))))
                     (in-sel-line (and sl (<= sl line el)))
                     (row-sel-lo (when in-sel-line
                                   (if linewise lo (max lo (if (= line sl) sc 0)))))
                     (row-sel-hi (when in-sel-line
                                   (if linewise hi (min hi (if (= line el) ec end))))))
                (flet ((px (col)
                         (let ((c-end (max lo (min col len))))
                           (if (<= c-end lo)
                               text-x
                               (+ text-x (canvas-measure-text c text :start lo :end c-end :font font))))))
                  (when (= line cursor-line)
                    (canvas-fill-rect c (- text-x 3) sy (max 0 (- content-w gutter)) row-h
                                      (theme-cur-line-bg theme)))
                  ;; The eval spark (gold) or save flash (emerald) + brighter gutter edge.
                  (when (and (plusp spark) (ed:editor-spark-line-p b line))
                    (canvas-fill-rect c (- text-x 3) sy (max 0 (- content-w gutter)) row-h
                                      (ed:editor-spark-tint (if (= line cursor-line)
                                                                (theme-cur-line-bg theme)
                                                                (theme-well-base theme))
                                                            spark spark-rgba))
                    (canvas-fill-rect c (- text-x 5) sy 2 row-h
                                      (ed:editor-spark-tint (theme-well-base theme)
                                                            (min 255 (* 2 spark)) spark-rgba)))
                  (when (plusp (length pattern))
                    (loop with at = lo
                          for hit = (and (< at hi) (search pattern text :start2 at :end2 hi :test #'char-equal))
                          while hit
                          do (let* ((hit-end (min hi (+ hit (length pattern))))
                                    (hx (px hit))
                                    (hw (max step (- (px hit-end) hx))))
                               (canvas-fill-rect c hx sy hw row-h (theme-search-bg theme))
                               (canvas-stroke-rect c hx sy hw row-h 1 (theme-search-border theme))
                               (setf at hit-end))))
                  (when in-sel-line
                    (if linewise
                        (canvas-fill-rect c (- text-x 3) sy (max 0 (- content-w gutter)) row-h selected)
                        (let ((from row-sel-lo)
                              (to row-sel-hi)
                              ;; A selection that runs on past this line includes its line break.
                              (break (if (and (< line el) lastp) step 0)))
                          (when (and (<= from hi) (or (< from to) (plusp break)))
                            (let* ((fx (px from))
                                   (tx (px to)))
                              (canvas-fill-rect c fx sy (+ (max 0 (- tx fx)) break)
                                                row-h selected))))))
                  ;; The real line number on a line's first row, a marker on its wrapped rows.
                  (if (zerop start)
                      (canvas-draw-text c label (+ content-x 1) (+ sy text-dy)
                                        (theme-muted-fg theme) :font gfont)
                      (canvas-draw-text c ed:*wrap-marker* (+ content-x (max 12 (- gutter 23))) (+ sy text-dy)
                                        (theme-muted-fg theme) :font gfont))
                  (dolist (span (ed:buffer-syntax-spans b line theme))
                    (destructuring-bind (a z color) span
                      (let ((a (max lo a)) (z (min z hi)))
                        (when (< a z)
                          (if (and row-sel-lo (< row-sel-lo row-sel-hi)
                                   (< a row-sel-hi) (< row-sel-lo z))
                              (let ((pre-z (min z row-sel-lo))
                                    (mid-a (max a row-sel-lo))
                                    (mid-z (min z row-sel-hi))
                                    (post-a (max a row-sel-hi)))
                                (when (< a pre-z)
                                  (canvas-draw-text c text (px a) (+ sy text-dy) color :font font :start a :end pre-z))
                                (when (< mid-a mid-z)
                                  (canvas-draw-text c text (px mid-a) (+ sy text-dy) sel-fg :font font :start mid-a :end mid-z))
                                (when (< post-a z)
                                  (canvas-draw-text c text (px post-a) (+ sy text-dy) color :font font :start post-a :end z)))
                              (canvas-draw-text c text (px a) (+ sy text-dy) color :font font :start a :end z))))))
                  (when (fboundp 'ide-render-line-decorations)
                    (ide-render-line-decorations view c theme line text lo hi sy text-x content-x step row-h font))
                  (when (and focused (= line cursor-line) (<= lo cursor-col)
                             (or (< cursor-col end) (and lastp (= cursor-col end))))
                    (let* ((cx-pos (px cursor-col))
                           (cursor-in-sel (and row-sel-lo
                                               (if linewise
                                                   t
                                                   (and (< row-sel-lo row-sel-hi)
                                                        (<= row-sel-lo cursor-col)
                                                        (< cursor-col row-sel-hi)))))
                           (caret-in-sel (and row-sel-lo
                                              (if linewise
                                                  t
                                                  (and (< row-sel-lo row-sel-hi)
                                                       (<= row-sel-lo cursor-col row-sel-hi))))))
                      (setf (ed::%editor-cursor-screen-x view) cx-pos
                            (ed::%editor-cursor-screen-y view) (+ sy cursor-dy)
                            (ed::%editor-cursor-screen-h view) cursor-h)
                      (if (eq mode :insert)
                          (canvas-fill-rect c cx-pos (+ sy cursor-dy) 2 cursor-h
                                            (if caret-in-sel sel-fg (theme-well-fg theme)))
                          ;; Normal and Visual modes: a block, with its character cut out of it.
                          (let ((cw-cur (if (< cursor-col len)
                                            (max 6 (canvas-measure-text c text :font font
                                                                        :start cursor-col :end (1+ cursor-col)))
                                            step))
                                (cur-bg (if cursor-in-sel sel-fg (theme-well-fg theme)))
                                (cur-fg (if cursor-in-sel selected (theme-well-base theme))))
                            (canvas-fill-rect c cx-pos (+ sy cursor-dy) cw-cur cursor-h cur-bg)
                            (when (< cursor-col len)
                              (canvas-draw-text c text cx-pos (+ sy text-dy)
                                                cur-fg :font font :start cursor-col :end (1+ cursor-col)))))))))))
    (call-next-method)
    (paint-code-overlay view c theme x y)
    (ed:render-editor-completion view c theme x y (ui-w view) (ui-h view))))

(defmethod ui-render :around ((view ui-code-view) canvas theme root)
  (call-next-method)
  ;; Paint after the toolkit focus outline; both rows remain visible while typing.
  (when (and (ui-visible-p view) (plusp (ui-h view)) (viewport-unsaved-p view))
    (ed::paint-unsaved-edge canvas (ui-draw-x view root) (ui-draw-y view root)
                            (ui-w view) (ui-h view))))

(defun %code-col-for-x (view text lo hi rel-x)
  "Binary-search exact column in [LO, HI] matching REL-X pixels at VIEW's font and HiDPI scale."
  (if (or (<= rel-x 0) (<= hi lo))
      lo
      (let* ((font (code-font view))
             (sfp (code-last-scale-fp view))
             (low lo)
             (high hi)
             (two-x (* 2 rel-x)))
        (loop while (< low high)
              for mid = (ash (+ low high) -1)
              for w0 = (if (= mid lo) 0 (measure-text-at-scale (subseq text lo mid) sfp :font font))
              for w1 = (measure-text-at-scale (subseq text lo (1+ mid)) sfp :font font)
              do (if (< two-x (+ w0 w1))
                     (setf high mid)
                     (setf low (1+ mid))))
        low)))

(defun pointer-position (view x y)
  "The buffer line and insertion column under a point in root coordinates."
  (let* ((rows (display-rows view)) (b (code-buffer view)) (cols (wrap-cols view))
         (margin (code-prose-margin view))
         (row-idx (floor (- y (ui-y view) 3) (code-row-height view)))
         (rel-x (- x (ui-x view) margin (code-gutter view)))
         (row (and (<= 0 row-idx) (nth row-idx rows))))
    (if (and row (second row))
        (destructuring-bind (line start end) row
          (let* ((text (aref (ed:buffer-lines b) line))
                 (len (length text))
                 (lo (if cols start (min len (ed:buffer-scroll-col b))))
                 (hi (if cols end len))
                 (col (%code-col-for-x view text lo hi rel-x)))
            (values line (min len (if (and cols (< end len)) (min col (max start (1- end))) col)))))
        (ed:buffer-row-position b rows row-idx
                                (+ (if cols 0 (ed:buffer-scroll-col b))
                                   (max 0 (round rel-x (code-advance view))))
                                cols t))))

(defmethod ui-pointer-action ((view ui-code-view) (button (eql 272)))
  (values :focus "Place cursor · drag to select · double/triple-click · Ctrl+click [[link]]"))

(defmethod ui-handle-pointer ((view ui-code-view) phase x y button mods)
  (let* ((b (code-buffer view))
         (rev-before (ed:buffer-revision b)))
    (when (ed:editor-completion-handle-pointer view phase x y button)
      (if (/= rev-before (ed:buffer-revision b))
          (edited view)
          (ui-invalidate view))
      (return-from ui-handle-pointer t)))
  (case phase
    (:press
     (when (= button 272)
       (multiple-value-bind (line col) (pointer-position view x y)
         (ed:editor-pointer-press view line col))
       (ui-invalidate view)
       ;; Ctrl+click in Notes follows a [[wiki-link]] directly.
       (let ((app (code-app view)) (b (code-buffer view)))
         (when (and (logbitp 2 mods) (notes-model app) (note-buffer-p app b))
           (follow-note-link app)
           (return-from ui-handle-pointer t)))
       ;; Capture the pointer: the drag goes on outside the view.
       (values t view)))
    (:motion
     (when (and (eq view generix.ui::*captured-target*) (ed:editor-dragging-p view))
       (multiple-value-bind (line col) (pointer-position view x y)
         (when (ed:editor-pointer-drag view line col) (reveal-cursor view)))
       t))
    ((:release :cancel)
     (when (ed:editor-dragging-p view)
       (ed:editor-pointer-release view)
       t))))

(defun %sync-code-chip-layout (view)
  "Reposition any inline evaluation result chip inside VIEW without dirtying root layout."
  (when (ui-children view)
    (ui-layout view (ui-x view) (ui-y view) (ui-w view) (ui-h view))))

(defun %code-scroll-delta (remainder raw discrete step-px detent-lines)
  (if (not (zerop discrete))
      (values (* detent-lines (generix.windows:normalize-scroll-steps raw discrete)) 0.0f0)
      (if (zerop raw)
          (values 0 remainder)
          (let ((accum (+ (float remainder 1.0f0)
                          (/ (float raw 1.0f0) (float (max 1 step-px) 1.0f0)))))
            (multiple-value-bind (whole rem) (truncate accum)
              (values whole (float rem 1.0f0)))))))

(defmethod ui-handle-scroll ((view ui-code-view) dx dy discrete)
  (let* ((b (code-buffer view))
         (cols (wrap-cols view))
         (col (ed:buffer-scroll-col b)))
    (multiple-value-bind (delta-y next-rem-y)
        (%code-scroll-delta (code-scroll-remainder-y view) dy discrete (max 8 (code-row-height view)) 3)
      (setf (code-scroll-remainder-y view) next-rem-y)
      (let ((moved (and (/= delta-y 0)
                        (ed:buffer-scroll-by b delta-y (visible-rows view) cols))))
        (when (and (null cols) (not (zerop dx)))
          (multiple-value-bind (delta-x next-rem-x)
              (%code-scroll-delta (code-scroll-remainder-x view) dx discrete (max 6 (code-advance view)) 4)
            (setf (code-scroll-remainder-x view) next-rem-x)
            (when (/= delta-x 0)
              (let ((max-col (loop for s across (ed:buffer-lines b) maximize (length s))))
                (setf (ed:buffer-scroll-col b) (max 0 (min (+ col delta-x) max-col)))))))
        (when (or moved (/= col (ed:buffer-scroll-col b)))
          (%sync-code-chip-layout view)
          (ui-invalidate view)
          t)))))

(defun edited (view)
  (if (eq view (workbench-code (code-app view)))
      (refresh-file-indicator (code-app view))
      (refresh-note-buffer-label (code-app view) (code-buffer view)))
  (when (notes-model (code-app view))
    (record-note-edit (code-app view) (code-buffer view)))
  (when (fboundp 'ide-sync-lsp-buffer)
    (ide-sync-lsp-buffer (code-app view) (code-buffer view)))
  (show-result view)
  (reveal-cursor view))
(defmethod ui-repeatable-key-p ((view ui-code-view) ks mods)
  (cond ((logtest mods #x40) nil)
        ;; Word motion and the readline deletes repeat with Ctrl or Alt held.
        ((logtest mods #x0c)
         (or (member ks '(#xff51 #xff53 #xff08))
             (and (logtest mods #x04) (member ks '(#x68 #x64 #x77)))
             (and (logtest mods #x08) (member ks '(#x62 #x66 #x64)))))
        (t (or (<= 32 ks 126) (member ks '(#xff08 #xffff #xff51 #xff52 #xff53 #xff54))))))

(defmethod ed:editor-host-action ((view ui-code-view) action window engine)
  (declare (ignore window engine))
  (let ((app (code-app view)) (b (code-buffer view)))
    (case action
      (:save-buffer
       (cond
         ((and (notes-model app) (note-buffer-p app b))
          (handler-case (let ((saved (save-document app b)))
                          (when saved (status app (format nil "Saved ~A" saved))))
            (error (c) (status app (princ-to-string c)))))
         ((null (ed:buffer-pathname b))
          (open-save-as-dialog app b))
         (t
          (handler-case (let ((saved (save-document app b)))
                          (when saved (status app (format nil "Saved ~A" saved))))
            (error (c)
              (let ((msg (princ-to-string c)))
                (status app msg)
                ;; When saving fails because the path/directory does not make sense,
                ;; surface the Save As bar so the user can pick a valid path immediately.
                (when (or (not (probe-file (ed:buffer-pathname b)))
                          (search "no file path" msg :test #'char-equal)
                          (search "does not exist" msg :test #'char-equal)
                          (search "No such file" msg :test #'char-equal))
                  (open-save-as-dialog app b (namestring (ed:buffer-pathname b)))))))))
       t)
      (:jump-to-definition
       (if (and (notes-model app) (note-buffer-p app b)) (follow-note-link app) (visit-definition view))
       t)
      ;; The SLIME chords of a host that keeps them: C-c C-c, C-c C-k and C-c C-p.
      ((:sandbox-eval-form :sandbox-eval-buffer :promote-pending)
       (cond ((not (eq view (workbench-code app))) (status app "Notes are not evaluated"))
             ((eq action :promote-pending)
              ;; Promoting is evaluating the form in the live image, this once.
              (let ((target (run-target app)))
                (setf (run-target app) :live)
                (unwind-protect (workbench-evaluate app :form)
                  (setf (run-target app) target)
                  (update-header app))))
             (t (workbench-evaluate app (if (eq action :sandbox-eval-buffer) :buffer :form))))
       t))))

(declaim (ftype function save-document-as))

(defmethod ed:editor-ex-command ((view ui-code-view) command argument window engine)
  (declare (ignore window engine))
  (let ((app (code-app view)))
    (cond ((member command '("w" "write") :test #'string=)
           (if (plusp (length argument))
               (let ((path (save-document-as app (code-buffer view) argument)))
                 (status app (format nil "Now editing ~A" path))
                 t)
               (ed:editor-host-action view :save-buffer nil nil)))
          ((and (member command '("e" "edit") :test #'string=) argument (plusp (length argument)))
           (open-document app argument) t)
          ((string= command "wrap") (setf (setting-value :editor-line-wrap) t)
           (ui-invalidate view :layout t) t)
          ((string= command "nowrap") (setf (setting-value :editor-line-wrap) nil)
           (ui-invalidate view :layout t) t))))

(defun visit-definition (view)
  (if (fboundp 'ide-jump-to-definition)
      (ide-jump-to-definition (code-app view))
      (let ((app (code-app view)))
        (multiple-value-bind (path name) (ed:buffer-source-location (code-buffer view))
          (if path
              (let ((code (workbench-code app)))
                (open-document app path)
                (let* ((opened (code-buffer code)) (line (ed:buffer-definition-line opened name)))
                  (when line (setf (ed:buffer-cursor-line opened) (1- line) (ed:buffer-cursor-col opened) 0)))
                (reveal-cursor code))
              (status app "No source at cursor"))))))

(defmethod ui-handle-key ((view ui-code-view) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((app (code-app view)) (b (code-buffer view))
           (ctrl (logbitp 2 mods)) (alt (logbitp 3 mods))
           (prompt (ed:editor-minibuffer-active-p view)))
      (cond ((logtest mods #x40) nil)   ; Super belongs to the desktop
            ;; The / and : prompt takes every key until Enter or Escape.
            (prompt (let ((old-px (ed:editor-effective-font-size view)))
                      (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
                      (when (/= old-px (ed:editor-effective-font-size view))
                        (refresh-zoom-label view))
                      (if (eq b (code-buffer view)) (reveal-cursor view) (ui-invalidate view :layout t)))
                    t)
            ;; Completion & hover documentation popup (intercepts Tab/Enter/Up/Down/Esc when open,
            ;; plus Ctrl+Space trigger and Normal-mode K hover card).
            ((and (eq view (workbench-code app))
                  (let ((rev-before (ed:buffer-revision b)))
                    (when (ed:editor-completion-handle-key
                           view ks mods
                           :on-async-update (lambda () (ui-invalidate view)))
                      (if (/= rev-before (ed:buffer-revision b))
                          (edited view)
                          (ui-invalidate view))
                      t)))
             t)
            ((and alt (= ks #x2e))
             (if (and (notes-model app) (note-buffer-p app b)) (follow-note-link app) (visit-definition view))
             t)
            ((and (fboundp 'ide-handle-code-key) (ide-handle-code-key view ks mods))
             t)
            ((and ctrl (= ks #xff0d))
             ;; In Editor, evaluate form/buffer. In Notes, toggle Markdown task checkboxes.
             (cond ((eq view (workbench-code app))
                    (workbench-evaluate app (if (logbitp 0 mods) :buffer :form)))
                   ((ed:buffer-toggle-markdown-checkbox b)
                    (edited view)
                    (status app "Toggled checkbox"))
                   (t (status app "Notes are not evaluated (put cursor on - [ ] to toggle)")))
             t)
            ((and ctrl (logbitp 0 mods) (member ks '(#x47 #x67)))
             (when (eq view (workbench-code app))
               (send-to-lisp-shell app))
             t)
            ((and ctrl (member ks '(#x7a #x5a)))
             (if (logbitp 0 mods) (ed:buffer-redo b) (ed:buffer-undo b))
             (edited view) t)
            ((and ctrl (member ks '(#x73 #x53)))
             (handler-case (let ((saved (save-document app b :force (logbitp 0 mods))))
                             (when saved (status app (format nil "Saved ~A" saved))))
               (error (c) (status app (princ-to-string c))))
             t)
            ;; Tab moves the keyboard focus, as everywhere in the Workbench.
            ((member ks '(#xff09 #xfe20)) nil)
            (t
             (let ((revision (ed:buffer-revision b))
                   (old-px (ed:editor-effective-font-size view)))
               (wrap-cols view)
               (when (ed:editor-handle-key view nil generix.ui::*input-engine* ks mods)
                 (when (/= old-px (ed:editor-effective-font-size view))
                   (refresh-zoom-label view))
                 (cond ((not (eq b (code-buffer view))) (ui-invalidate view :layout t))
                       ((/= revision (ed:buffer-revision b)) (edited view))
                       (t (reveal-cursor view)))
                 (when (eq view (workbench-code app))
                   (if (and (eq (ed:editor-mode view) :insert)
                            (/= revision (ed:buffer-revision b)))
                       (ed:editor-completion-after-edit view :on-async-update (lambda () (ui-invalidate view)))
                       (when (ed:editor-completion-open-p view)
                         (ed:editor-completion-dismiss view))))
                 t)))))))

(defun file-version (stat text)
  ;; Include the original text to catch same-size edits within one mtime tick.
  (list (sb-posix:stat-dev stat) (sb-posix:stat-ino stat)
        (sb-posix:stat-mtime stat) (sb-posix:stat-size stat) text))

(defun read-document (app file)
  (or (find file (documents app) :key #'ed:buffer-pathname :test #'equal)
      (with-open-file (in file :external-format :utf-8)
        (let* ((stat (sb-posix:fstat (sb-sys:fd-stream-fd in)))
               (text (uiop:slurp-stream-string in))
               (buffer (ed:make-editor-buffer :name (file-namestring file) :pathname file :text text)))
          (setf (gethash buffer (file-versions app)) (file-version stat text))
          buffer))))

(defun open-document (app path)
  (let ((true (truename path)))
    (record-recent-file app true)
    (let ((buffer (read-document app true)))
      (values (select-buffer app buffer) buffer))))

(defun %presentation-chip-ptype (object &key target)
  "Choose a semantic presentation-type keyword for left-bar chip coloring."
  (cond
    ((eq target :sandbox) :worker)
    ((typep object 'pathname) :file)
    ((typep object 'generix.shell:source-reference) :file)
    ((typep object 'ed:editor-buffer) :buffer)
    ((typep object 'command-descriptor) :command)
    ((typep object 'protocol-descriptor) :protocol)
    ((typep object 'setting-descriptor) :setting)
    ((typep object 'keymap-descriptor) :setting)
    ((typep object 'application-descriptor) :window)
    ((typep object 'generix.worker:worker-eval-result) :worker)
    (t (let ((pt (ignore-errors (present-object object))))
         (if (and pt (not (eq pt 'presentation-object)))
             pt
             :object)))))

(defvar *tabular-object-predicate* nil
  "Optional predicate (LAMBDA (OBJECT)) installed by generix/sheet to enable VIEW TABLE in the Inspector drawer.")

(defvar *inspect-table-fn* nil
  "Optional handler (LAMBDA (OBJECT &KEY TITLE COLUMNS SPLIT-P APP)) installed by generix/sheet.")

(defun fill-inspector (app)
  (let* ((model (inspector app))
         (obj (tour:inspector-object model))
         (chip (widget app :inspect-object-chip))
         (tbl-btn (widget app :inspect-as-table)))
    (when chip
      (let* ((preview (tour:object-preview obj))
             (short (if (> (length preview) 42)
                        (concatenate 'string (subseq preview 0 41) "…")
                        preview)))
        (setf (ui-object chip) obj
              (ui-ptype chip) (%presentation-chip-ptype obj)
              (ui-label-text chip) short
              (ui-visible-p chip) t)))
    (when tbl-btn
      (setf (ui-visible-p tbl-btn)
            (not (null (and (functionp *tabular-object-predicate*)
                            (ignore-errors (funcall *tabular-object-predicate* obj)))))))
    (setf (ui-label-text (widget app :crumbs)) (format nil "~{~A~^ / ~}" (tour:inspector-breadcrumbs model))
          (ui-rows (widget app :slots))
          (loop for row in (tour:inspector-rows obj)
                collect (list row (tour:row-label row) (tour:row-preview row))))))
(defun show-inspector (app)
  (fill-inspector app)
  (show-drawer app :inspect))
(defun inspect-value (app value)
  "Present VALUE in the Inspector. A collapsed drawer opens for it."
  (setf (inspector app) (tour:make-inspector value))
  (show-inspector app))
(defun splice-chip (chip)
  (let* ((app (chip-app chip)) (view (workbench-code app))
         (text (if (eq (chip-target chip) :live)
                   (format nil "(generix.workbench:result-object ~D)" (chip-job-id chip))
                   (with-standard-io-syntax
                     (write-to-string (generix.worker:worker-eval-result-value-str (ui-object chip)))))))
    (ed:buffer-insert-text (code-buffer view) text)
    (edited view)
    (when (eq (chip-target chip) :live) (status app "Inserted live result reference"))
    (ui-focus (ui-app-root app) view)))
(defmethod ui-pointer-action ((chip result-chip) (button (eql 274)))
  (values :splice (if (eq (chip-target chip) :live) "Insert live result reference" "Insert printed result as text")))
(defmethod ui-mouse-doc ((chip result-chip))
  ;; Hover uses the bounded label. A live result can specialize PRESENT-OBJECT.
  (values (ui-label-text chip) "Inspect result" (nth-value 1 (ui-pointer-action chip 274))
          "Inspect result"))
(defmethod ui-handle-pointer ((chip result-chip) phase x y button mods)
  (if (and (eq phase :press) (member button '(273 274)))
      (progn (if (= button 273) (inspect-value (chip-app chip) (ui-object chip)) (splice-chip chip)) t)
      (call-next-method)))

(defparameter *shortcut-rows*
  '((select-mode "Ctrl+1 / 2 / 3 / 4" "Show Editor / REPL / Notes / Docs")
    (select-mode "Ctrl+5 / 6 / 7 / 8 / 9" "Show glish / Logs / Settings / Shaders / Agent Bus")
    (select-mode "Ctrl+Alt+S" "Show Side2 Mission Control")
    (open-workbench-settings "Ctrl+," "Open Super-Workbench Settings tab (fonts, layout, shells, theme)")
    (toggle-quick-jump "Ctrl+P" "Quick-Jump across files, recent files, Side2, pins, buffers, notes & modes")
    (open-command-palette "Ctrl+Shift+P" "Workbench Command Palette (> commands, @ buffer symbols, : go to line)")
    (toggle-rail "Ctrl+Shift+\\" "Show or hide the mode rail (right-click RAIL or Ctrl+Alt+B for slim icon rail)")
    (toggle-notes-sidebar "Alt+P / Ctrl+Shift+N" "Show or hide the Notes page sidebar (centers prose)")
    (toggle-zen-mode "F11 / Ctrl+Shift+Z" "Zen mode: hide/restore Rail, Drawer, and Notes sidebar together")
    (toggle-drawer "Ctrl+\\" "Show or hide the context drawer")
    (toggle-semantic-marginalia "Ctrl+Alt+M" "Toggle Live Semantic Marginalia drawer")
    (workbench-split-open "Ctrl+Alt+V" "Quick Split Right with recent/Notes mode (or toggle Right / Below)")
    (workbench-split-focus-other "Ctrl+Alt+O" "Focus the other workspace split pane")
    (workbench-split-swap "Ctrl+Alt+X" "Swap primary and secondary split panes")
    (workbench-split-close "Ctrl+Alt+W" "Close the active workspace split pane")
    (send-to-lisp-shell "Ctrl+Shift+G" "Send Editor selection/form/line to Lisp Shell (glish)")
    (ed:editor-zoom-in "Ctrl+= / - / 0" "Zoom editor, notes, or terminal font in / out / reset")
    (workbench-evaluate "Ctrl+Enter" "Evaluate form at point (or toggle Markdown [ ] checkbox in Notes)")
    (workbench-evaluate "Ctrl+Shift+Enter" "Evaluate buffer")
    (ed:buffer-save "Ctrl+S" "Save the file, or sync a Switchyard note now")
    (ed:buffer-undo "Ctrl+Z" "Undo edit")
    (ed:buffer-redo "Ctrl+Shift+Z" "Redo edit")
    (ed:editor-copy "Ctrl+C" "Copy the selection, or the current line")
    (ed:editor-cut "Ctrl+X" "Cut the selection")
    (ed:buffer-insert-text "Ctrl+V" "Paste clipboard text, replacing the selection")
    (ed:editor-pointer-press "Drag / double-click / triple-click" "Select text / a word / a line")
    (ed:editor-handle-key "Esc, then i" "Evil Normal mode (v, y, d, p, u, / search, : commands) and back to Insert")
    (ed:buffer-word-left "Ctrl+Left / Right, Alt+B / F" "Jump a word back / forward")
    (ed:buffer-kill-word-rubout "Ctrl+W, Alt+Backspace / Alt+D" "Delete the word before / after the cursor")
    (ed:buffer-kill-to-eol "Ctrl+K / Ctrl+U" "Delete to the end / start of the line")
    (ed:buffer-move "Ctrl+A / Ctrl+E" "Start / end of the line")
    (submit-shell "Enter (REPL)" "Run a command or evaluate live Lisp")
    (open-document "Alt+." "Open definition (M-.) or follow note link")
    (ide-jump-back "Alt+," "Jump back (M-,) to previous location")
    (ide-indent-line-or-region "Alt+I" "Smart Common Lisp auto-indent (line or selection)")
    (ide-structural-op "Ctrl+Alt+→ / ←" "Paredit slurp / barf forward")
    (ide-structural-op "Alt+R / Alt+( / Alt+S" "Paredit raise / wrap-round / splice s-expression")
    (ide-show-outline "Ctrl+Shift+O / X / M / D / B" "IDE Drawer: Outline / Xref / Macroexpand / Check Diag / System Browser")
    (ide-toggle-cheatsheet "F1" "Toggle IDE & structural editing cheatsheet HUD in Editor")
    (ui-focus "Tab / Shift+Tab" "Focus next / previous control")
    (ed:buffer-move "Arrows / Home / End" "Move cursor / jump within line")
    (ed:buffer-move "PgUp / PgDn" "Move by page")
    (splice-chip "Middle-click" "Splice presentation into editor")
    (inspect-value "Right-click" "Inspect presentation")))

;; Keep both presentation columns in the viewport, including when a slot
;; contains a long source pathname or a multiline documentation string.
(defclass docs-table (ui-table)
  ((app :initarg :app :reader doc-app))
  (:default-initargs :fit-viewport-p t :min-w 240))

(defvar *last-doc-reference* 0)
(defparameter *doc-splices-limit* 64
  "Maximum number of documentation presentation references retained per Workbench.")
(defun splice-doc-object (app object)
  ;; Evaluation IDs are positive. Documentation references retain the exact
  ;; object even if a registry subsequently replaces the descriptor.
  (let* ((view (workbench-code app))
         (text (if (symbolp object)
                   (let ((*package* (find-package :keyword))) (format nil "'~S" object))
                   (let ((id (decf *last-doc-reference*)))
                     (push id (doc-splices app))
                     (setf (gethash id *live-results*) object)
                     (let ((tail (nthcdr (max 0 (1- *doc-splices-limit*)) (doc-splices app))))
                       (when tail
                         (dolist (old (cdr tail)) (remhash old *live-results*))
                         (setf (cdr tail) nil)))
                     (format nil "(generix.workbench:result-object ~D)" id)))))
    (unless (eq :code (workbench-mode app)) (select-mode app :code))
    (ed:buffer-insert-text (code-buffer view) text)
    (edited view)
    (ui-focus (ui-app-root app) view)
    (status app "Inserted presentation in editor")))

(defclass docs-row (generix.ui::data-row) ())
(defmethod (setf ui-rows) :after (rows (table docs-table))
  (dolist (row (ui-children table))
    (unless (typep row 'docs-row) (change-class row 'docs-row))))
(defmethod ui-pointer-action ((row docs-row) (button (eql 272)))
  (values :select "Show item in Workbench Inspector"))
(defmethod ui-pointer-action ((row docs-row) (button (eql 274)))
  (values :splice "Splice into Workbench editor"))
(defmethod ui-pointer-action ((row docs-row) (button (eql 273)))
  (values :inspect "Inspect in Workbench"))

(defun set-doc-selection (app object)
  (setf (ui-value (widget app :doc-source)) object
        (ui-enabled-p (widget app :doc-source))
        (and object (or (generix.world:packaged-p) (not (null (tour::doc-definition object))))))
  ;; A Workbench that predates the button can remain live during reload.
  (let ((button (widget app :doc-handbook)))
    (when button
      (setf (ui-enabled-p button)
            (and *handbook-reader*
                 (typep object '(or application-descriptor protocol-descriptor
                                    command-descriptor setting-descriptor)))))))

(defun select-doc (app object)
  (set-doc-selection app object)
  (inspect-value app object)
  (let ((description (typecase object
                       (protocol-descriptor (protocol-documentation object))
                       (application-descriptor (application-documentation object))
                       (setting-descriptor (setting-documentation object))
                       (command-descriptor (command-documentation object))
                       (keymap-descriptor (keymap-documentation object)))))
    (when (and description (plusp (length description)))
      (let ((crumbs (widget app :crumbs)))
        (setf (ui-label-text crumbs) (format nil "~A~%~A" (ui-label-text crumbs) description))))))

(defmethod ui-handle-pointer ((row docs-row) phase x y button mods)
  (if (and (eq phase :press) (member button '(273 274)))
      (let* ((table (generix.ui::row-owner row)) (app (doc-app table)) (object (ui-object row)))
        (setf (ui-value table) object)
        (if (= button 274) (splice-doc-object app object) (select-doc app object))
        t)
      (call-next-method)))

(defun open-doc-source (app)
  (multiple-value-bind (path operator name) (tour::doc-definition (ui-value (widget app :doc-source)))
    (handler-case
        (if (and path (probe-file path))
            (let* ((view (workbench-code app)))
              (open-document app path)
              (let* ((buffer (code-buffer view)) (line (tour::doc-definition-line buffer operator name)))
                (when line (setf (ed:buffer-cursor-line buffer) (1- line) (ed:buffer-cursor-col buffer) 0))
                (reveal-cursor view)
                (ui-focus (ui-app-root app) view)
                (status app (if line (format nil "~A · line ~D" (file-namestring path) line)
                                "Definition not found in the open buffer"))))
            (status app (if (generix.world:packaged-p)
                            "Source unavailable. Check this generation and its working copy in Epoch."
                            "No recorded source for this item")))
      (file-error (e) (status app (princ-to-string e))))))

(defun refresh-docs (app)
  (when (and (widget app :docs-deck) (plusp (ui-selected-index (widget app :docs-deck))))
    (setf (docs-change-test app) nil)
    (return-from refresh-docs))
  (let* ((section (docs-section app)) (keys (eq section :keymaps))
         (field (widget app :docs-filter)) (filter (ui-value field))
         (help (widget app :shortcuts)) (table (widget app :docs-items))
         (source (widget app :doc-source))
         (changed (tour::docs-change-test section)))
    (flet ((matches (row) (some (lambda (cell) (search filter cell :test #'char-equal)) (rest row))))
      (let ((rows (remove-if-not #'matches (tour::docs-rows section)))
            (local (when keys (remove-if-not #'matches *shortcut-rows*))))
        (setf (ui-rows table) rows (ui-rows help) local (ui-visible-p help) (not (null local))
              (ui-label-text (widget app :docs-context))
              (cond ((and (null rows) (null local))
                     (if (and (eq section :workers) (zerop (length filter))) "No active Layer 2 workers."
                         "No matching entries."))
                    (t (string-capitalize section))))
        (unless (or (assoc (ui-value source) rows) (assoc (ui-value source) local))
          (set-doc-selection app nil))
        (setf (docs-change-test app) changed)))))

(defclass docs-filter (ui-text-input) ((app :initarg :app :reader doc-app)))
(defmethod (setf ui-value) :after (text (field docs-filter))
  (when (widget (doc-app field) :docs-items)
    (setf (ui-scroll-y (widget (doc-app field) :docs-scroll)) 0)
    (refresh-docs (doc-app field))))

(defmethod (setf ui-selected-index) :before (index (deck mode-deck))
  (unless *suppress-deck-hooks*
    (let* ((app (deck-app deck)) (spec (nth (ui-selected-index deck) (published-modes app))))
      (when (and spec (/= index (ui-selected-index deck)))
        (call-extension spec (extension-on-leave spec) app)))))
(defmethod (setf ui-selected-index) :after (index (deck mode-deck))
  (unless *suppress-deck-hooks*
    (let* ((app (deck-app deck)) (spec (nth index (published-modes app))))
      ;; A shortcut can select the current mode again from below the fold.
      (setf (rail-last-mode (widget app :rail)) nil)
      (setf (ui-selected-index (widget app :actions)) index)
      (unless (eq :docs (extension-id spec)) (setf (docs-change-test app) nil))
      (sync-repl-rail-visibility app)
      (call-extension spec (extension-on-enter spec) app)
      (update-header app))))

(defun display-docs (app section &key clear-filter chapter)
  ;; The Examiner remembers its selected registry while a guide is open.
  (let ((deck (widget app :docs-deck)))
    (when (and (eq section :handbook)
               (or (not *handbook-reader*) (and chapter (symbolp chapter))))
      (setf section :quick-guides))
    (case section
      (:handbook
       ;; Add the fourth pane on demand, including to an already open Workbench.
       (let ((host (or (widget app :reader-host)
                       (ui-attach deck (control app 'ui-vstack :reader-host :padding 0 :weight 1)))))
         (funcall *handbook-reader* host chapter)
         (setf (ui-selected-index deck) 3)))
      (:quick-guides
       (let ((host (widget app :handbook)))
         (if (fboundp 'show-handbook-chapter)
             (show-handbook-chapter app (if (and chapter (symbolp chapter)) chapter (handbook-chapter app)))
             (unless (ui-children host)
               (ui-attach host (label "The Handbook module is not loaded.")))))
       (setf (ui-selected-index deck) 2))
      (:tour (setf (ui-selected-index deck) 1))
      (otherwise
       (setf (docs-section app) section (ui-selected-index deck) 0
             (ui-scroll-y (widget app :docs-scroll)) 0)
       (when clear-filter (setf (ui-value (widget app :docs-filter)) ""))))
    (select-mode app :docs)))

(defun toggle-tour (app)
  (display-docs app (if (= 1 (ui-selected-index (widget app :docs-deck)))
                        (docs-section app) :tour)))

(defun open-workbench-handbook (&optional chapter-id)
  "Open at a page ID, page#anchor or kind:name. A keyword selects a built-in quick guide."
  (let ((win (surface-workbench)))
    (when win (display-docs (native-window-app win) :handbook :chapter chapter-id) win)))

(defun docs-pane (app)
  (flet ((rows (id &optional headers)
           (control app 'docs-table id :app app :headers headers
                    :action (lambda (table) (select-doc app (ui-value table))))))
    (let ((filter (control app 'docs-filter :docs-filter :app app :weight 1))
          (sections (loop for section in '(:protocols :apps :settings :commands :keymaps :workers)
                          collect (let ((key section))
                                    (make-instance 'ui-button :id (list :docs key) :label (string-capitalize key)
                                                   :hint "Browse this live registry"
                                                   :active-fn (lambda () (eq key (docs-section app)))
                                                   :on-click (lambda () (display-docs app key))))))
          (source (control app 'ui-button :doc-source :label "OPEN SOURCE" :enabled-p nil
                           :hint "Visit the selected definition in Editor"
                           :on-click (lambda () (open-doc-source app))))
          (book (control app 'ui-button :doc-handbook :label "HANDBOOK" :enabled-p nil
                         :hint "Find this command, setting, app or protocol in the Handbook"
                         :on-click (lambda ()
                                     (let ((item (ui-value (widget app :doc-source))))
                                       (when (and *handbook-reader* item)
                                         (display-docs app :handbook :chapter item))))))
          (help (rows :shortcuts '("Workbench" "Action")))
          (items (rows :docs-items)))
      (column (apply #'strip sections)
              (strip (label "Filter") filter)
              (strip (control app 'ui-label :docs-context :weight 1) book source)
              (control app 'ui-scroll-view :docs-scroll :weight 1 :children (list (column help items)))))))

(defun tour-pane (app)
  ;; Lessons opened before a rebuild keep their card, buffer and evaluator.
  (let ((cards (loop for card in (tour:tour-cards)
                     collect (or (car (find (tour:card-id card) (lessons app)
                                            :key (lambda (pair) (tour:card-id (car pair)))))
                                 card))))
    (column (make-instance 'ui-wrapped-label :text "Guided Tour. Choose a lesson to open it in Editor, where its prompt and Run buttons sit above the editor.")
            (scroller (control app 'ui-table :cards :fit-viewport-p t :min-w 240 :headers '("Lesson" "Runs in")
                               :rows (loop for card in cards
                                           collect (list card (tour:card-title card)
                                                         (string-capitalize (tour:card-target card))))
                               :action (lambda (n) (select-card app (ui-value n))))))))

(define-command open-workbench-docs ((target presentation-object)) ()
  "Open Docs in the singleton Workbench. Also accepts an existing Workbench app."
  (let* ((win (unless (typep target 'workbench-app) (surface-workbench)))
         (app (if win (native-window-app win) target)))
    (when (typep app 'workbench-app)
      (ensure-studio app)
      (display-docs app (docs-section app))
      (or win app))))

(defun refresh-explorer (app)
  "Rebuild the System tree from the current registries and open windows."
  (setf (ui-rows (widget app :explorer))
        (append
         (list (cons :packages
                     (cons "Packages"
                           (loop for pkg in (sort (remove-if-not
                                                   (lambda (p) (uiop:string-prefix-p "GENERIX." (package-name p)))
                                                   (list-all-packages))
                                                  #'string< :key #'package-name)
                                 collect (list pkg (package-name pkg)))))
               (cons :windows (cons "Windows" (funcall (window-source app)))))
         (loop for group in (tour:explorer-rows)
               collect (list* (tour:row-value group) (tour:row-label group)
                              (loop for row in (tour:explorer-rows (tour:row-value group))
                                    collect (list (tour:row-value row) (tour:row-label row))))))))

(defmethod (setf ui-selected-index) :after (index (tabs drawer-tabs))
  (unless *suppress-deck-hooks*
    (let* ((app (tabs-app tabs)) (spec (nth index (published-drawers app))))
      (when spec (call-extension spec (extension-on-enter spec) app)))))

(defun buffer-display-name (buffer)
  (if (ed:buffer-modified-p buffer)
      (concatenate 'string (ed:buffer-name buffer) "*")
      (ed:buffer-name buffer)))

(defun refresh-buffer-list (app)
  (setf (ui-rows (widget app :buffers))
        (loop for b in (documents app) collect (list b (buffer-display-name b)))))

(defun refresh-note-buffer-label (app buffer)
  (let ((row (assoc buffer (ui-rows (widget app :buffers)))))
    (when row
      (let ((plain-name-p (string= (second row) (ed:buffer-name buffer))))
        (when (if (ed:buffer-modified-p buffer) plain-name-p (not plain-name-p))
          (refresh-buffer-list app))))))

(defun refresh-file-indicator (app)
  ;; Check only the dirty bit on idle steps, including edits from the live REPL.
  (let ((view (workbench-code app)) (badge (widget app :file-status)))
    (when (and badge (slot-boundp view 'buffer))
      (let* ((b (code-buffer view)) (dirty (ed:buffer-modified-p b))
             (role (if dirty :warn :ok)))
        (unless (eq role (ui-badge-color-role badge))
          (setf (ui-badge-color-role badge) role
                (ui-label-text badge) (if dirty "● UNSAVED" "✓ SAVED")
                (ui-label-text (widget app :document-name)) (buffer-display-name b))
          (refresh-buffer-list app)
          (ui-invalidate view))))))

(defun update-header (app)
  (let ((view (workbench-code app)))
    (when (slot-boundp view 'buffer)
      (let ((b (code-buffer view)))
        (setf (ui-label-text (widget app :target)) (if (eq (run-target app) :live) "LIVE" "SANDBOX")
              (ui-label-text (widget app :package)) (format nil "Package  ~A" (ed:buffer-package-name b))
              (ui-label-text (widget app :document-name)) (buffer-display-name b))
        (refresh-file-indicator app)))))

(defparameter *documents-lru-limit* 32
  "Maximum number of unmodified, non-active, unpinned buffers retained in (DOCUMENTS APP).")

(defmethod buffer-evictable-p ((app workbench-app) buffer)
  (let ((view (workbench-code app)))
    (and (not (ed:buffer-modified-p buffer))
         (not (and view (slot-boundp view 'buffer) (eq buffer (code-buffer view))))
         (not (buffer-lesson app buffer))
         (not (and (active-job app) (slot-boundp app 'submission-buffer)
                   (eq buffer (submission-buffer app))))
         (not (let ((path (ed:buffer-pathname buffer)))
                (and path (fboundp 'workbench-pin-p)
                     (funcall 'workbench-pin-p :file (namestring path))))))))

(defun %trim-documents-lru (app &optional keep-buffer)
  "Evict oldest unmodified, non-active, unpinned buffers beyond *DOCUMENTS-LRU-LIMIT*."
  (let ((evictable-kept 0)
        (kept nil)
        (evicted nil))
    (dolist (b (documents app))
      (cond ((or (eq b keep-buffer) (not (buffer-evictable-p app b)))
             (push b kept))
            ((< evictable-kept *documents-lru-limit*)
             (incf evictable-kept)
             (push b kept))
            (t
             (push b evicted))))
    (when evicted
      (setf (documents app) (nreverse kept))
      (dolist (old evicted)
        (remhash old (file-versions app))
        (note-buffer-evicted app old)))))

(defun register-buffer (app buffer)
  ;; Keep (documents app) ordered most-recently-used first, bounded by *documents-lru-limit*.
  (setf (documents app) (cons buffer (remove buffer (documents app) :test #'eq)))
  (%trim-documents-lru app buffer)
  (refresh-buffer-list app))

(defun buffer-lesson (app buffer)
  (cdr (find buffer (lessons app) :key (lambda (pair) (tour:lesson-buffer (cdr pair))))))

(defun show-lesson (app lesson)
  "A lesson buffer brings its prompt and Run buttons with it; other buffers hide them."
  (let ((bar (widget app :lesson-bar)))
    (when lesson
      (let* ((card (tour:lesson-card lesson)) (cards (mapcar #'first (ui-rows (widget app :cards)))))
        (setf (selected-lesson app) lesson
              (ui-value (widget app :cards)) card
              (ui-label-text (widget app :lesson-title))
              (format nil "Tour ~D/~D  ·  ~A" (1+ (or (position card cards) 0)) (length cards) (tour:card-title card))
              (ui-label-text (widget app :prompt)) (tour:card-prompt card)
              (ui-enabled-p (widget app :run-live)) (member :live (tour:card-targets card))
              (ui-enabled-p (widget app :run-sandbox)) (member :sandbox (tour:card-targets card)))))
    (unless (eq (ui-visible-p bar) (not (null lesson)))
      (setf (ui-visible-p bar) (not (null lesson))))))

(defun display-buffer (app buffer)
  "Show BUFFER in the editor of its kind and return that workspace. Leaves the mode alone."
  (register-buffer app buffer)
  (setf (ui-value (widget app :buffers)) buffer)
  (prog1
      (if (and (notes-model app) (note-buffer-p app buffer))
          (let ((view (widget app :note-view)))
            (setf (code-buffer view) buffer)
            (note-shown app buffer)
            (ui-invalidate view :layout t)
            :notes)
          (let ((view (workbench-code app)))
            (setf (code-buffer view) buffer)
            (show-lesson app (buffer-lesson app buffer))
            (show-result view)
            (update-header app)
            (ui-invalidate view :layout t)
            :code))
    (refresh-pin-buttons app)))

(defun select-buffer (app buffer)
  "Show BUFFER and the workspace that edits it: Notes for notebook pages, Editor otherwise."
  (let ((mode (display-buffer app buffer)))
    (unless (eq mode (workbench-mode app)) (select-mode app mode))))

(defun select-card (app card)
  (let ((lesson (or (cdr (assoc card (lessons app)))
                    (cdar (push (cons card (tour:open-lesson card)) (lessons app))))))
    (setf (run-target app) (tour:card-target card))
    (select-buffer app (tour:lesson-buffer lesson))
    lesson))

(defun log-line (app text)
  (push text (output-lines app))
  (let ((tail (nthcdr 39 (output-lines app)))) (when tail (setf (cdr tail) nil)))
  (setf (ui-rows (widget app :output))
        (loop for line in (output-lines app) collect (list line line))))

(defun start-job (app job owner b line text)
  (setf (active-job app) job (active-owner app) owner (observed-state app) :running
        (observed-generation app) 0 (submission-buffer app) b (submission-line app) line
        (submission-text app) text (ui-visible-p (widget app :cancel)) t)
  (status app (format nil "~A running" (ev:job-target job)))
  job)

(defun workbench-evaluate (app scope)
  "Submit the form at point or the whole buffer to the selected evaluation target."
  (when (active-job app) (status app "Evaluation in progress") (return-from workbench-evaluate nil))
  (let* ((b (code-buffer (workbench-code app))) (pkg (ed::%detect-buffer-package (ed:buffer-lines b)))
         (lesson (buffer-lesson app b))
         (refusal (and lesson (tour::target-refusal lesson (run-target app))))
         (owner (if lesson (tour:lesson-evaluator lesson) (evaluator app))))
    (when refusal
      (status app refusal)
      (return-from workbench-evaluate nil))
    (setf (ed:buffer-package-name b) pkg)
    (update-header app)
    (multiple-value-bind (text start end)
        (ecase scope
          (:form (ed:buffer-form-at-point b))
          (:buffer (values (ed:buffer-text b) 0 (1- (length (ed:buffer-lines b))))))
      (if text
          (prog1 (start-job app (if lesson
                                    (tour:submit-lesson-source lesson text (run-target app) pkg)
                                    (ev:submit-evaluation owner text :target (run-target app) :package pkg
                                                          :revision (ed:buffer-revision b)))
                            owner b end text)
            ;; The submitted lines glow and the Front Panel's lambda light pulses.
            (ed:editor-eval-feedback b start end))
          (status app "No form at cursor")))))

(defun run-card (app target)
  (when (active-job app) (status app "Evaluation in progress") (return-from run-card nil))
  (let* ((lesson (selected-lesson app)) (b (tour:lesson-buffer lesson)))
    (setf (run-target app) target)
    (select-buffer app b)
    (prog1 (start-job app (tour:run-lesson lesson :target target) (tour:lesson-evaluator lesson)
                      b (1- (length (ed:buffer-lines b))) (ed:buffer-text b))
      (ed:editor-eval-feedback b 0 (1- (length (ed:buffer-lines b)))))))

(defun revert-card (app)
  (let* ((lesson (selected-lesson app)) (b (tour:lesson-buffer lesson))
         (scope (tour:revert-lesson lesson)))
    (unless (eq scope :snippet)
      (setf (results app)
            (delete-if (lambda (chip)
                         (when (eq b (chip-buffer chip))
                           (remhash (chip-job-id chip) *live-results*) t))
                       (results app))))
    (select-buffer app b)
    (status app (ecase scope (:sandbox "Fresh sandbox") (:setting "Recorded setting restored")
                            (:theme "Theme preview reverted") (:workspace "Unused Tour resources released")
                            (:snippet "Snippet restored")))))

(defun remember-result (app job model)
  (let ((entry (gethash job ev::*live-definitions*)))
    (when entry
      (setf generix.world::*latest-definition* entry)
      (remhash job ev::*live-definitions*)))
  (unless (submission-buffer app)
    (shell-result app (getf model :value))
    (return-from remember-result))
  (let* ((b (submission-buffer app)) (live (eq (ev:job-target job) :live))
         (value (getf model :value)) (id (ev:job-id job))
         (summary (if live (tour:object-preview value) value))
         (revision (getf model :revision)))
    (log-line app (format nil "~A  ~A  =>  ~A" (ev:job-target job) (ed:buffer-name b) summary))
    (when (= revision (ed:buffer-revision b))
      (let* ((object (if live value (generix.worker:make-worker-eval-result
                                    :job-id id :worker-name "Workbench" :expr (submission-text app)
                                    :ok-p t :value-str value)))
             (chip (make-instance 'result-chip :app app :job-id id :target (ev:job-target job)
                                  :revision revision :buffer b :line (submission-line app)
                                  :object object
                                  :ptype (%presentation-chip-ptype object :target (ev:job-target job))
                                  :action (lambda (n) (inspect-value app (ui-object n)))
                                  :label (format nil "~A  =>  ~A" (if live "LIVE" "SANDBOX") summary))))
        (when live (setf (gethash id *live-results*) object))
        (push chip (results app))
        (let ((tail (nthcdr 31 (results app))))
          (when tail
            (dolist (old (cdr tail)) (remhash (chip-job-id old) *live-results*))
            (setf (cdr tail) nil)))
        (show-result (workbench-code app))))))

(defun frame-label (frame)
  (let ((path (getf frame :source)))
    (if path (format nil "~A   /   ~A" (getf frame :name) (file-namestring path)) (getf frame :name))))

(defun show-stop (app job model)
  (let* ((stop (getf model :stop)) (gen (getf model :generation)) (id (ev:job-id job))
         (input (control app 'ui-text-input :restart-value :value ""))
         (rows (getf stop :restarts)))
    (ui-rebuild-children
     (widget app :stop)
     (append
      (list (label (format nil "~A  /  stop ~D" (ev:job-target job) gen))
            (make-instance 'ui-wrapped-label :text (getf stop :message)))
      (when (find :value rows :key (lambda (r) (getf r :input)))
        (list (label "USE-VALUE argument") input))
      (loop for row in rows collect
        (let ((index (getf row :index)) (kind (getf row :input)))
          (button (format nil "~A  /  ~A" (getf row :name) (getf row :description))
                  (lambda () (when (ev:resume-job job id gen index (when (eq kind :value) (ui-value input)))
                               (status app "Resuming evaluation")))
                  :id (list :restart index) :enabled-p (not (eq kind :unsupported)))))
      (list (label "Backtrace"))
      (loop for frame in (getf (getf stop :incident) :frames) collect (label (frame-label frame)))))
    ;; A stop always brings the Debugger forward, opening a collapsed drawer.
    (show-drawer app :debug)
    (status app (format nil "~A stopped" (ev:job-target job)))))

(defun show-incidents (app snapshots)
  (setf (incidents app) snapshots)
  (ui-rebuild-children
   (widget app :incidents)
   (when snapshots
     (append (list (label "Compositor incidents")
                   (button "Retry repaint" (lambda ()
                                              (ui-invalidate (ui-app-root app) :layout t)
                                              (when (repaint-workspace app) (funcall (repaint-workspace app)))))
                   (button "Re-enable layout hook" (lambda () (invoke-command 'reset-layout-hook nil)))
                   (button "Reload Generix" (lambda () (invoke-command 'generix.session:reload-generix nil))))
             (loop for snapshot in snapshots append
               (cons (make-instance 'ui-wrapped-label :text (format nil "~A  /  ~A (~Dx)~%~A" (getf snapshot :phase)
                                                             (getf snapshot :condition) (getf snapshot :count 1)
                                                             (getf snapshot :message)))
                     (loop for frame in (getf snapshot :frames) collect (label (frame-label frame))))))))
  (when snapshots
    (show-drawer app :debug)
    (status app "Compositor incident")))


;;; Shell commands use the Presentation Shell's PTY, scrollback and history.
;;; Lisp forms share the Workbench's live evaluator and restart UI.
(defclass shell-input (ui-text-input) ((app :initarg :app :reader shell-host)))
(defclass shell-chip (ui-presentation-chip) ((app :initarg :app :reader shell-host)))

(defun inspect-shell-chip (chip)
  (let ((object (ui-object chip)) (app (shell-host chip)))
    (if (typep object 'generix.shell:source-reference)
        (progn
          (open-document app (generix.shell:source-reference-path object))
          (let* ((view (workbench-code app)) (b (code-buffer view)))
            (setf (ed:buffer-cursor-line b)
                  (max 0 (min (1- (length (ed:buffer-lines b)))
                              (1- (or (generix.shell:source-reference-line object) 1)))))
            (reveal-cursor view) (ui-focus (ui-app-root app) view)))
        (inspect-value app object))))
(defmethod ui-handle-pointer ((chip shell-chip) phase x y button mods)
  (cond ((and (eq phase :press) (= button 273)) (inspect-value (shell-host chip) (ui-object chip)) t)
        ((and (eq phase :press) (= button 274)) (splice-doc-object (shell-host chip) (ui-object chip)) t)
        (t (call-next-method))))
(defun wire-shell-rows (app)
  (labels ((visit (node)
             (typecase node
               (shell-chip)
               (ui-presentation-chip
                (change-class node 'shell-chip :app app)
                (when (or (null (ui-ptype node)) (eq (ui-ptype node) 'presentation-object))
                  (setf (ui-ptype node) (%presentation-chip-ptype (ui-object node))))
                (setf (ui-action node) #'inspect-shell-chip))
               (ui-container (mapc #'visit (ui-children node))))))
    (visit (generix.shell::shell-rows (shell-model app)))))

(defun shell-result (app value)
  (let* ((label (tour:object-preview value))
         (*print-circle* t) (*print-length* 6) (*print-level* 3)
         (type (or (ignore-errors (present-object value)) 'presentation-object)))
    (generix.shell::%shell-append-line (shell-model app) "=>"
      :presentations (list (list value type label)))
    (wire-shell-rows app) (log-line app (format nil "Shell => ~A" label))))

(defun shell-lisp-input-p (text)
  (let ((first (char text 0)))
    (or (find first "('`\":#")
        (multiple-value-bind (symbol found) (find-symbol (string-upcase text) :generix.session)
          (and found (boundp symbol)))
        (and (or (digit-char-p first) (find first "+-."))
             (some #'digit-char-p text)
             (every (lambda (ch) (find ch "0123456789+-./eEsSfFdDlL")) text)))))

(defun submit-shell (app)
  (let* ((model (shell-model app)) (field (generix.shell::shell-field model))
         (text (string-trim '(#\Space #\Tab #\Newline) (ui-value field))))
    (cond ((zerop (length text)) nil)
          ((shell-lisp-input-p text)
           (if (active-job app) (status app "Evaluation in progress")
               (let ((owner (evaluator app)))
                 (push text (generix.shell:shell-app-history model))
                 (setf (generix.shell::%shell-history-idx model) -1 (generix.shell:shell-app-input-buffer model) "")
                 (generix.shell::%shell-append-line model (format nil "λ ~A" text))
                 (start-job app (ev:submit-evaluation owner text :target :live :package "GENERIX.SESSION" :timeout nil)
                            owner nil 0 text))))
          (t (handler-case (generix.shell:shell-run-command model text)
               (error (e) (status app (princ-to-string e))))
             (wire-shell-rows app)))))

(defmethod ui-handle-key ((field shell-input) kc ks mods state)
  (let* ((app (shell-host field)) (model (shell-model app)))
    (cond ((and (= state 1) (= ks #xff0d)) (submit-shell app) t)
          ((and (= state 1)
                (or (and (= ks #xff09) (zerop mods) (plusp (length (ui-value field))))
                    (member ks '(#xff52 #xff54 #xff55 #xff56))
                    (and (logbitp 2 mods) (member ks '(#x63 #x6c)))))
           (setf (generix.shell:shell-app-input-buffer model) (ui-value field))
           (app-handle-key model nil generix.ui::*input-engine* kc ks mods state))
          (t (call-next-method)))))

(defun generix.session::describe-command (name)
  "Return the registered help for NAME in the live desktop REPL."
  (let ((command (find-command name)))
    (if command (command-documentation command) (error "Unknown command ~S" name))))

(defun guide-link (app id title section &key (ptype :command))
  (control app 'ui-presentation-chip id :label title :object section :ptype ptype
           :action (lambda (node)
                     (display-docs app (ui-object node) :clear-filter t))))

(defun enter-shell (app)
  (unless (shell-model app)
    (let* ((model (make-instance 'generix.shell:lisp-shell-app))
           (field (generix.shell::shell-field model))
           (content (first (ui-children (ui-app-root model)))))
      (setf (shell-model app) model)
      (ui-detach content)
      (setf (ui-weight content) 1)
      (generix.shell::clear-shell-lines model)
      (dolist (line (list (format nil ";;; Generix Live Lisp Workstation — ~A ~A"
                                  (lisp-implementation-type) (lisp-implementation-version))
                          ";;; Introspect live: (list-windows)  |  (describe-command 'switch-layout-mode)  |  (apropos \"THEME\")"
                          ";;; Click a guide link above to explore the Generix Handbook, Guided Tour, or Keymaps."))
        (generix.shell::%shell-append-line model line))
      (ui-attach (widget app :shell) content)
      (change-class field 'shell-input :app app :id :shell-input)
      ;; The header's RUN and CLEAR replace the pane's own button.
      (setf (ui-visible-p (generix.shell::shell-submit model)) nil)))
  (ui-focus (ui-app-root app) (generix.shell::shell-field (shell-model app))))

(defun run-repl (app)
  "Run the command line, or interrupt the PTY job that is running."
  (let ((model (shell-model app)))
    (when model
      (if (generix.shell:shell-app-active-job model)
          (generix.shell:shell-interrupt-job model)
          (submit-shell app))
      (ui-focus (ui-app-root app) (generix.shell::shell-field model)))))

(defun clear-repl (app)
  (let ((model (shell-model app)))
    (when model
      (generix.shell::clear-shell-lines model)
      (ui-focus (ui-app-root app) (generix.shell::shell-field model)))))

(defun close-shell (app)
  (let ((model (shell-model app)))
    (when model
      (let ((job (generix.shell:shell-app-active-job model)))
        (when job
          (let ((pid (generix.shell:shell-job-pid job)))
            (generix.shell::%pty-signal pid 9)
            (generix.shell::%pty-close (generix.shell::%shell-job-fd job))
            (setf (generix.shell::%shell-job-fd job) -1)
            (sb-thread:make-thread (lambda () (ignore-errors (sb-posix:waitpid pid 0)))
                                   :name "Reap Workbench PTY"))))
      (sb-alien:free-alien (generix.shell::%shell-read-buf model))
      (setf (shell-model app) nil))))

(defun document-written (app buffer path)
  (setf (gethash buffer (file-versions app)) (file-version (sb-posix:stat path) (ed:buffer-text buffer)))
  (when (and buffer *workbench-sparks-enabled-p*)
    (ed:editor-trigger-save-flash buffer))
  (when (and buffer (fboundp 'ide-sync-lsp-buffer))
    (ide-sync-lsp-buffer app buffer :save-p t))
  (refresh-file-indicator app)
  path)

(defun save-document-as (app buffer path)
  ;; Notes have a separate page identity, outbox and conflict protocol.
  (when (and (notes-model app) (note-buffer-p app buffer))
    (error "Save As is unavailable in Notes. Copy the text to a new Editor buffer."))
  (let ((saved (ed:buffer-save-as buffer path)))
    (document-written app buffer saved)
    (record-recent-file app saved)
    ;; A clean buffer can acquire a new name without a change of badge.
    (when (widget app :document-name)
      (setf (ui-label-text (widget app :document-name)) (buffer-display-name buffer))
      (refresh-buffer-list app)
      (refresh-pin-buttons app))
    saved))

(defun check-document-version (app buffer force)
  ;; Compare with the version at open or the last successful save. This
  ;; catches a replacement or a same-size edit within one mtime tick.
  (let ((base (gethash buffer (file-versions app)))
        (path (ed:buffer-pathname buffer)))
    (when (and base path)
      (let ((stat (ignore-errors (sb-posix:lstat path))))
        (unless (and stat (sb-posix:s-isreg (sb-posix:stat-mode stat)))
          (error "File missing or no longer a regular file. Save to a new path with :w <path>."))
        (unless (or force
                    (and (= (fourth base) (sb-posix:stat-size stat))
                         (equal base (file-version stat (uiop:read-file-string path :external-format :utf-8)))))
          (error "File changed on disk. Review it before Ctrl+Shift+S or use :w <new path>."))))))

(defun %sensible-path-string-p (raw)
  "True when RAW looks like a sensible file path (not a free-form search query or wildcard)."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (or raw "")))
         (len (length s)))
    (and (plusp len)
         (not (char= (char s (1- len)) #\/))
         (not (member (char s 0) '(#\> #\@ #\: #\# #\? #\! #\;)))
         (not (some (lambda (ch)
                      (or (< (char-code ch) 32)
                          (member ch '(#\* #\? #\[ #\] #\Nul))))
                    s))
         (let ((has-slash (position #\/ s))
               (has-dot (position #\. s))
               (has-space (position #\Space s)))
           (or (and has-slash (not (string= s "/")) (not (string= s "~/")))
               (and has-dot (not has-space) (> len 1)
                    (not (string= s ".")) (not (string= s ".."))))))))

(defun %expand-user-path (raw base-dir)
  "Resolve RAW (expanding leading ~/) against BASE-DIR into a pathname, or NIL."
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (or raw ""))))
    (when (plusp (length s))
      (handler-case
          (let* ((home (user-homedir-pathname))
                 (expanded (cond
                             ((and (>= (length s) 2) (string= s "~/" :end1 2))
                              (merge-pathnames (sb-ext:parse-native-namestring (subseq s 2)) home))
                             ((char= (char s 0) #\/)
                              (sb-ext:parse-native-namestring s))
                             (t
                              (merge-pathnames (sb-ext:parse-native-namestring s)
                                               (or base-dir (workbench-workspace-root)))))))
            (when (and (pathname-name expanded) (not (wild-pathname-p expanded)))
              expanded))
        (error () nil)))))

(defun %path-parent-plausible-p (path base-dir)
  "True when PATH's parent directory exists or lies inside BASE-DIR / HOME with an existing ancestor."
  (let* ((dir (uiop:pathname-directory-pathname path))
         (existing (ignore-errors (probe-file dir))))
    (or (not (null existing))
        (let ((home (ignore-errors (truename (user-homedir-pathname))))
              (root (ignore-errors (truename (or base-dir (workbench-workspace-root))))))
          (or (and root (uiop:subpathp dir root))
              (and home (uiop:subpathp dir home)))))))

(defun resolve-new-buffer-path (raw &optional base-dir)
  "Interpret user query RAW against BASE-DIR for opening or creating a file.
Returns (VALUES PATHNAME SENSIBLE-P DISPLAY-STRING)."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or raw "")))
         (root (or base-dir (workbench-workspace-root))))
    (if (not (%sensible-path-string-p trimmed))
        (values nil nil trimmed)
        (let ((resolved (%expand-user-path trimmed root)))
          (if (and resolved (%path-parent-plausible-p resolved root))
              (let* ((full (namestring resolved))
                     (root-str (namestring root))
                     (disp (if (uiop:string-prefix-p root-str full)
                               (subseq full (length root-str))
                               full)))
                (values resolved t disp))
              (values resolved nil trimmed))))))

(defclass save-as-input (ui-text-input)
  ((app :initarg :app :reader save-as-input-app))
  (:documentation "Inline Save As path input above the Workbench Editor."))

(defmethod ui-handle-key ((node save-as-input) kc ks mods state)
  (let ((app (save-as-input-app node)))
    (cond
      ((and (= state 1) (= ks #xff1b))
       (close-save-as-dialog app :focus t)
       t)
      ((and (= state 1) (= ks #xff0d))
       (%commit-save-as-dialog app)
       t)
      (t (call-next-method)))))

(defvar *save-as-targets* (make-hash-table :test #'eq :weakness :key)
  "Weak map from WORKBENCH-APP -> target EDITOR-BUFFER for the inline Save As bar.")

(defun %commit-save-as-dialog (app)
  (let* ((bar (widget app :save-as-bar))
         (input (widget app :save-as-input))
         (buf (or (gethash app *save-as-targets*)
                  (and (workbench-code app) (code-buffer (workbench-code app)))))
         (raw (and input (string-trim '(#\Space #\Tab #\Newline #\Return) (ui-value input)))))
    (when (and bar input buf)
      (multiple-value-bind (path sensible-p) (resolve-new-buffer-path raw (workbench-workspace-root))
        (cond
          ((not (and path sensible-p))
           (status app "Enter a valid file path (e.g. src/file.lisp or ~/notes.txt)."))
          (t
           (handler-case
               (progn
                 (ensure-directories-exist path)
                 (let ((saved (if (probe-file path)
                                  (progn
                                    (setf (ed:buffer-pathname buf) (truename path)
                                          (ed:buffer-name buf) (file-namestring (truename path)))
                                    (save-document app buf :force t))
                                  (save-document-as app buf path))))
                   (close-save-as-dialog app :focus t)
                   (status app (format nil "Saved ~A" saved))
                   saved))
             (error (c)
               (status app (princ-to-string c))))))))))

(defmethod save-as-dialog-open-p ((app workbench-app))
  (let ((bar (widget app :save-as-bar)))
    (and bar (ui-visible-p bar) t)))

(defmethod open-save-as-dialog ((app workbench-app) &optional buffer initial-path)
  (let* ((bar (widget app :save-as-bar))
         (input (widget app :save-as-input))
         (buf (or buffer (and (workbench-code app) (code-buffer (workbench-code app))))))
    (when (and bar input buf)
      (unless (eq :code (workbench-mode app)) (select-mode app :code))
      (let* ((seed (or (and (stringp initial-path) (plusp (length initial-path)) initial-path)
                       (and (ed:buffer-pathname buf) (namestring (ed:buffer-pathname buf)))
                       (namestring (workbench-workspace-root)))))
        (setf (gethash app *save-as-targets*) buf
              (ui-visible-p bar) t
              (ui-value input) seed)
        (ui-text-set-caret input (length seed))
        (ui-invalidate (ui-app-root app) :layout t)
        (ui-focus (ui-app-root app) input)
        (status app "Specify file path and press Enter to save (Esc to cancel)")
        t))))

(defmethod close-save-as-dialog ((app workbench-app) &key (focus t))
  (let ((bar (widget app :save-as-bar)))
    (when (and bar (ui-visible-p bar))
      (remhash app *save-as-targets*)
      (setf (ui-visible-p bar) nil)
      (ui-repair-root (ui-app-root app))
      (ui-invalidate (ui-app-root app) :layout t)
      (when focus (focus-workspace app))
      t)))

(defmethod open-or-create-file ((app workbench-app) query &key base-dir)
  (let ((root (or base-dir (workbench-workspace-root))))
    (multiple-value-bind (path sensible-p disp) (resolve-new-buffer-path query root)
      (cond
        ((and path sensible-p (probe-file path) (not (uiop:directory-exists-p path)))
         (multiple-value-bind (_view buf) (open-document app path)
           (declare (ignore _view))
           (focus-workspace app)
           (status app (format nil "Opened ~A" (file-namestring path)))
           buf))
        ((and path sensible-p)
         (let ((existing (find path (documents app) :key #'ed:buffer-pathname :test #'equal)))
           (if existing
               (progn
                 (select-buffer app existing)
                 (focus-workspace app)
                 existing)
               (let ((buf (ed:make-editor-buffer :name (file-namestring path)
                                                 :pathname path :text "")))
                 (setf (ed:buffer-modified-p buf) t)
                 (select-buffer app buf)
                 (focus-workspace app)
                 (status app (format nil "New file ~A (Ctrl+S to write)" disp))
                 buf))))
        (t
         (let ((buf (ed:make-editor-buffer :name "*untitled*" :pathname nil :text "")))
           (setf (ed:buffer-modified-p buf) t)
           (select-buffer app buf)
           (focus-workspace app)
           (status app "New untitled buffer (Ctrl+S to choose save path)")
           buf))))))

(defmethod save-document ((app workbench-app) buffer &key force)
  (check-document-version app buffer force)
  (let ((path (ed:buffer-pathname buffer)))
    (when (and path (not (probe-file path)))
      (let ((dir (uiop:pathname-directory-pathname path)))
        (when (and (not (probe-file dir))
                   (%path-parent-plausible-p path (workbench-workspace-root)))
          (ensure-directories-exist path))))
    (let ((saved (ed:buffer-save buffer)))
      (document-written app buffer saved)
      (record-recent-file app saved)
      (when (widget app :document-name)
        (setf (ui-label-text (widget app :document-name)) (buffer-display-name buffer))
        (refresh-buffer-list app)
        (refresh-pin-buttons app))
      saved)))
(defgeneric sync-notes (app))
(defgeneric close-notes (app))

(defun current-session ()
  (declare (special generix.session:*active-session*))
  generix.session:*active-session*)

(defun surface-workbench ()
  (let* ((s (current-session)) (win (and s (generix.session:session-workbench-win s))))
    (when (native-window-live-p win)
      (let ((activity (generix.tier1:engine-active-activity (generix.session:session-engine s))))
        (unless (eq activity (generix.tier1:surface-entry-activity (window-entry win)))
          (invoke-command 'move-window-to-activity (window-entry win) activity))))
    (invoke-command 'open-workbench nil)))

(defun set-docking (win overlay &key (drawer :keep))
  "Float or tile the Workbench. DRAWER opens or closes the context drawer with it."
  (let* ((s (current-session)) (engine (generix.session:session-engine s))
         (app (native-window-app win)) (id (generix.tier1:surface-entry-id (window-entry win))))
    (multiple-value-bind (top width height) (generix.tier1::%work-bounds engine)
      (let ((w (max 1 (floor (* width .9)))) (h (max 1 (floor (* height .9)))))
        (generix.tier1:engine-set-floating engine id overlay :width w :height h
                                          :x (floor (- width w) 2)
                                          :y (+ (floor top) (floor (- height h) 2)))))
    (ensure-studio app)
    (setf (overlay-p app) overlay (ui-label-text (widget app :dock)) (if overlay "DOCK" "POP OUT"))
    (unless (eq drawer :keep) (setf (drawer-open-p app) drawer))
    (invoke-command 'open-workbench nil)))

(defun sync-super-workbench-activity (activity-id)
  "Bring a visible popped-out Workbench to the newly active Activity."
  (let* ((s (current-session)) (win (and s (generix.session:session-workbench-win s))))
    (when (and (native-window-live-p win) (overlay-p (native-window-app win)))
      (let* ((engine (generix.session:session-engine s)) (entry (window-entry win)))
        (when (and (eq activity-id (generix.tier1:engine-active-activity engine))
                   (or (not (eq activity-id (generix.tier1:surface-entry-activity entry)))
                       (not (generix.tier1:surface-entry-floating-p entry))))
          (invoke-command 'move-window-to-activity entry activity-id)
          (set-docking win t))))))
(defun sync-super-state (app)
  (when (and (overlay-p app) (not (stowed-p app)) (current-session))
    (sync-super-workbench-activity
     (generix.tier1:engine-active-activity (generix.session:session-engine (current-session))))))

(define-command pop-out-super-workbench ((object presentation-object)) ()
  "Float the Workbench above the current Activity as a calm overlay: the context drawer closes."
  (declare (ignore object)) (let ((win (surface-workbench))) (when win (set-docking win t :drawer nil))))
(define-command dock-super-workbench ((object presentation-object)) ()
  "Tile the Workbench in the current Activity with its context drawer open."
  (declare (ignore object)) (let ((win (surface-workbench))) (when win (set-docking win nil :drawer t))))

(defun workbench-shown-p (engine entry)
  (generix.tier1:engine-surface-presented-p engine entry))

(defvar *stowing* nil)
(define-command toggle-super-workbench ((object presentation-object))
    (:keybinding "Super-e")
  "Show or stow the Workbench here without closing its buffers.
With :VISIBILITY, toggle even when another window has focus and retain the
docking and drawer state. The default drop-down stows only when focused."
  (let* ((s (current-session)) (old (and s (generix.session:session-workbench-win s)))
         (engine (and s (generix.session:session-engine s)))
         (old-entry (and (native-window-live-p old) (window-entry old)))
         (visibility-p (eq object :visibility)))
    (when s
      (if (and old-entry
               (if visibility-p
                   (workbench-shown-p engine old-entry)
                   (eq old-entry (generix.session::focused-entry engine))))
          (let ((*stowing* t))
            (generix.motion:motion-cancel :workbench-slide)
            (generix.sound:play-ui-sound :close)
            (generix.session::cancel-ui-capture s)
            (destroy-native-lisp-window old engine)
            ;; The engine may immediately recycle the old surface slot. Keep a
            ;; detached owner for background jobs and normal session teardown.
            (setf (slot-value old 'generix.windows::entry) (generix.tier1::make-surface-entry)
                  (stowed-p (native-window-app old)) t)
            (generix.session::%sync-focus-to-backend s)
            (generix.session::%mark-all-native-dirty s)
            nil)
          (let ((win (surface-workbench)))
            ;; Super+e starts docked. Super+grave starts as a console with the drawer closed.
            (when (and win (or (and (null old) (not visibility-p)) (overlay-p (native-window-app win))))
              (set-docking win t :drawer (if visibility-p :keep nil))
              (let ((entry (window-entry win)))
                (generix.motion:motion-start :workbench-slide -110.0f0 0.0f0)
                (if (generix.motion:motion-active-p :workbench-slide)
                    (setf (getf (generix.tier1:surface-entry-ext entry) :render-y-offset)
                          (round (generix.motion:motion-value :workbench-slide)))
                    (remf (generix.tier1:surface-entry-ext entry) :render-y-offset))
                (generix.tier1:engine-mark-dirty engine)))
            (generix.sound:play-ui-sound :open)
            win)))))

(defun open-mode (target mode)
  (let* ((win (unless (typep target 'workbench-app) (surface-workbench)))
         (app (if win (native-window-app win) target)))
    (when (typep app 'workbench-app)
      (ensure-studio app)
      (select-mode app mode)
      (or win app))))
(define-command open-workbench-shell ((target presentation-object)) ()
  "Open the Workbench REPL: live Lisp forms and shell commands." (open-mode target :repl))
(define-command open-workbench-notes ((target presentation-object)) ()
  "Browse local Markdown pages and Switchyard notes." (open-mode target :notes))
(define-command open-workbench-inspector ((object presentation-object)) ()
  "Inspect the supplied object in the Workbench."
  (let ((win (surface-workbench)))
    (when win
      (ensure-studio (native-window-app win))
      (inspect-value (native-window-app win) object))
    win))

(defun open-file-at-line (app path &optional line column)
  "Open PATH in its owning view and optionally jump to 1-based LINE and COLUMN.
Return T and the displayed buffer. An existing local note stays in Notes."
  (let* ((b (nth-value 1 (open-document app path)))
         (view (ecase (workbench-mode app)
                 (:code (workbench-code app))
                 (:notes (widget app :note-view)))))
    (unless (eq b (code-buffer view))
      (error "Document selection changed while opening ~A" path))
    (when (and (integerp line) (plusp line))
      (let* ((lines (ed:buffer-lines b))
             (row (min (1- (length lines)) (1- line))))
        (setf (ed:buffer-cursor-line b) row
              (ed:buffer-cursor-col b) (if (and (integerp column) (plusp column))
                                           (min (length (aref lines row)) (1- column))
                                           0))))
    (reveal-cursor view)
    (ui-focus (ui-app-root app) view)
    (status app (if line (format nil "Opened ~A:~D" (file-namestring path) (1+ (ed:buffer-cursor-line b)))
                    (format nil "Opened ~A" (file-namestring path))))
    (values t b)))

(defun %workbench-mounted-side2-mc (app)
  "Return the embedded Side2 MISSION-CONTROL-APP mounted in Workbench APP, or NIL."
  (let* ((pkg (find-package :generix.side2-ui))
         (mc-sym (and pkg (find-symbol "*MOUNTED-CONTROLS*" pkg)))
         (emb-sym (and pkg (find-symbol "EMBEDDED-CONTROL" pkg)))
         (root (and app (ui-app-root app))))
    (when (and root mc-sym (boundp mc-sym) emb-sym (fboundp emb-sym))
      (dolist (view (symbol-value mc-sym))
        (when (eq (ui-root-of view) root)
          (return (funcall emb-sym view)))))))

(defun %workbench-toggle-side2-finder (app &key switch-mode-p)
  "Toggle the embedded Side2 universal fuzzy finder in Workbench APP.
When SWITCH-MODE-P is true, switches to :SIDE2 mode first if registered."
  (let* ((pkg (find-package :generix.side2-ui))
         (toggle-sym (and pkg (find-symbol "TOGGLE-SIDE2-FINDER" pkg)))
         (open-sym (and pkg (find-symbol "OPEN-SIDE2-FINDER" pkg))))
    (when (and toggle-sym (fboundp toggle-sym))
      (when (and switch-mode-p
                 (not (or (eq :side2 (workbench-mode app))
                          (eq :side2 (workbench-split-mode app))))
                 (find-workbench-mode :side2))
        (select-mode app :side2))
      (let ((mc (%workbench-mounted-side2-mc app)))
        (when mc
          (if (and switch-mode-p open-sym (fboundp open-sym)
                   (not (funcall (find-symbol "SIDE2-FINDER-OPEN-P" pkg) mc)))
              (funcall open-sym mc)
              (funcall toggle-sym mc))
          t)))))

(defmethod app-handle-key :around ((app workbench-app) win eng kc ks mods state)
  (when (and (= state 1) (widget app :rail))
    (let ((clean (logand mods #x4d)))
      ;; F11 or Ctrl+Shift+Z toggles Zen mode
      (when (or (and (zerop clean) (= ks #xffc8))
                (and (= 5 clean) (member ks '(#x5a #x7a))))
        (unless (and (= 5 clean) (eq (workbench-mode app) :code)
                     (eq (ui-focused-node (ui-app-root app)) (workbench-code app)))
          ;; Keep Ctrl+Shift+Z as Redo when focused in Editor; F11 always toggles Zen.
          (toggle-zen-mode app)
          (return-from app-handle-key t)))
      ;; Ctrl+Shift+K opens/toggles unified Quick-Jump in Agents mode (# ) from any Workbench mode
      (when (and (= 5 clean) (member ks '(#x6b #x4b))
                 (find-workbench-mode :side2))
        (if (quick-jump-open-p app)
            (toggle-quick-jump app)
            (open-agent-finder app))
        (return-from app-handle-key t))
      ;; Ctrl+K opens/toggles unified Quick-Jump in Agents mode when Side2 is active/focused
      ;; (preserving Ctrl+K kill-to-EOL when focused inside the Editor!)
      (when (and (= 4 clean) (member ks '(#x6b #x4b))
                 (or (eq :side2 (workbench-mode app))
                     (eq :side2 (workbench-split-mode app))))
        (let* ((focused (ui-focused-node (ui-app-root app)))
               (slot (and (workbench-split-open-p app) (%split-slot-of-node app focused)))
               (focused-mode (case slot
                               (:primary (workbench-mode app))
                               (:secondary (workbench-split-mode app))
                               (otherwise (workbench-mode app)))))
          (when (eq focused-mode :side2)
            (if (quick-jump-open-p app)
                (toggle-quick-jump app)
                (open-agent-finder app))
            (return-from app-handle-key t))))
      ;; Ctrl+Shift+A toggles the in-view Side2 Activity/Thinking overlay when :SIDE2 is active.
      (when (and (= 5 clean) (member ks '(#x41 #x61))
                 (or (eq :side2 (workbench-mode app))
                     (eq :side2 (workbench-split-mode app))))
        (let* ((focused (ui-focused-node (ui-app-root app)))
               (slot (and (workbench-split-open-p app) (%split-slot-of-node app focused)))
               (focused-mode (case slot
                               (:primary (workbench-mode app))
                               (:secondary (workbench-split-mode app))
                               (otherwise (workbench-mode app)))))
          (when (eq focused-mode :side2)
            (let* ((pkg (find-package :generix.side2-ui))
                   (toggle-sym (and pkg (find-symbol "TOGGLE-SIDE2-ACTIVITY-OVERLAY" pkg)))
                   (mc (%workbench-mounted-side2-mc app)))
              (when (and mc toggle-sym (fboundp toggle-sym))
                (funcall toggle-sym mc)
                (return-from app-handle-key t))))))
      ;; Ctrl+Shift+P opens Command Palette (Quick-Jump pre-populated with "> ")
      (when (and (= 5 clean) (member ks '(#x70 #x50)))
        (open-command-palette app)
        (return-from app-handle-key t))
      ;; Ctrl+P opens/closes Quick-Jump palette
      (when (and (= 4 clean) (member ks '(#x70 #x50)))
        (toggle-quick-jump app)
        (return-from app-handle-key t))
      ;; Ctrl+, opens Workbench Settings
      (when (and (= 4 clean) (= ks #x2c))
        (select-mode app :settings)
        (return-from app-handle-key t))
      ;; Ctrl+\ toggles drawer
      (when (and (= 4 clean) (= ks #x5c))
        (toggle-drawer app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+M toggles Live Semantic Marginalia drawer
      (when (and (= 12 clean) (member ks '(#x6d #x4d)))
        (when (fboundp 'toggle-semantic-marginalia)
          (funcall 'toggle-semantic-marginalia app))
        (return-from app-handle-key t))
      ;; Ctrl+Shift+\ or Ctrl+Shift+B toggles rail hide/show
      (when (and (= 5 clean) (member ks '(#x5c #x7c #x62 #x42)))
        (toggle-rail app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+B toggles slim icon rail
      (when (and (= 12 clean) (member ks '(#x62 #x42)))
        (toggle-slim-rail app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+O focuses the other split pane
      (when (and (= 12 clean) (member ks '(#x6f #x4f)))
        (workbench-split-focus-other app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+W closes the active split pane
      (when (and (= 12 clean) (member ks '(#x77 #x57)))
        (workbench-split-close app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+X swaps primary and secondary split panes
      (when (and (= 12 clean) (member ks '(#x78 #x58)))
        (workbench-split-swap app)
        (return-from app-handle-key t))
      ;; Ctrl+Alt+V opens a quick side-by-side split (or toggles right/below)
      (when (and (= 12 clean) (member ks '(#x76 #x56)))
        (workbench-quick-split-right app)
        (return-from app-handle-key t))
      ;; Alt+P or Ctrl+Shift+N toggles Notes page sidebar
      (when (and (or (eq :notes (workbench-mode app))
                     (eq :notes (workbench-split-mode app)))
                 (or (and (= 8 clean) (member ks '(#x70 #x50)))
                     (and (= 5 clean) (member ks '(#x6e #x4e)))))
        (toggle-notes-sidebar app)
        (return-from app-handle-key t)))
    (let ((spec (find (format-key-chord mods ks) (published-modes app)
                      :test #'string-equal :key #'extension-key-chord)))
      (when spec (select-mode app (extension-id spec)) (return-from app-handle-key t))))
  (multiple-value-prog1 (call-next-method)
    (when (and (= state 1) (member ks '(#xff09 #xfe20)))
      (let ((focus (ui-focused-node (ui-app-root app))))
        (when (and focus (eq (ui-parent focus) (widget app :rail-items)))
          (reveal-rail-button (widget app :rail) focus))))
    (when (workbench-split-open-p app)
      (let ((slot (%split-slot-of-node app (ui-focused-node (ui-app-root app)))))
        (when slot (%set-focused-split app slot))))))

(defun buffers-pane (app)
  (let ((path (control app 'ui-text-input :path)))
    (column
     (button "New buffer" (lambda ()
                            (select-buffer app (ed:make-editor-buffer
                                                :name (format nil "scratch-~D" (1+ (length (documents app))))))))
     (label "File path") path
     (button "Open file" (lambda ()
                           (handler-case
                               (open-document app (ui-value path))
                             (error (c) (status app (princ-to-string c))))))
     (control app 'ui-table :buffers :action (lambda (n) (select-buffer app (ui-value n)))))))

(defclass rail-divider (ui-node) ())
(defmethod ui-render ((node rail-divider) canvas theme root)
  (canvas-fill-rect canvas (ui-draw-x node root) (ui-draw-y node root) (ui-w node) 1
                    (if (litho-theme-p theme)
                        (theme-hairline theme)
                        (bevel-ramp-lo (theme-chrome-ramp theme)))))

;;; Guard toolkit dispatch as well as construction. A custom node may fail only
;;; after it receives a real paint or width. Retire that subtree on first error.
(defclass extension-frame (ui-container)
  ((app :initarg :app :reader frame-app)
   (spec :initarg :spec :reader frame-extension)))
(defun quarantine-pane (frame condition)
  (extension-problem (frame-extension frame) (frame-app frame) condition)
  (ui-rebuild-children frame (list (label (princ-to-string condition)))))
(defmethod ui-measure :around ((frame extension-frame) w h)
  (handler-case (call-next-method)
    (error (c) (quarantine-pane frame c) (call-next-method))))
(defmethod ui-layout :around ((frame extension-frame) x y w h)
  (handler-case (call-next-method)
    (error (c) (quarantine-pane frame c) (call-next-method))))
(defmethod ui-render :around ((frame extension-frame) canvas theme root)
  (handler-case (call-next-method)
    (error (c) (quarantine-pane frame c) (call-next-method))))

(defun extension-pane (app spec builder builtin)
  (cond ((null builder) (or builtin (column)))
        (t (handler-case
               (let ((node (funcall builder app)))
                 (unless (and (typep node 'ui-node) (not (typep node 'ui-root)) (null (ui-parent node)))
                   (error "~A builder must return an unattached UI node" (extension-id spec)))
                 (make-instance 'extension-frame :app app :spec spec :children (list node)))
             (error (c) (extension-problem spec app c) (label (princ-to-string c)))))))

(defun %dedupe-extension-header-buttons (node)
  "Rename extension header buttons labeled \"Pop Out\" to \"DETACH\" so they do not duplicate Workbench's :DOCK button."
  (when (typep node 'ui-button)
    (when (string-equal "Pop Out" (ui-label-text node))
      (setf (ui-label-text node) "DETACH")
      (unless (ui-button-hint node)
        (setf (ui-button-hint node) "Open this mode in its own standalone window"))))
  (when (typep node 'ui-container)
    (dolist (child (ui-children node))
      (%dedupe-extension-header-buttons child)))
  node)

(defun extension-view (app spec mode-p)
  ;; Each descriptor owns its per-window view until replaced or unloaded.
  (or (gethash spec (extension-views app))
      (let* ((id (extension-id spec))
             (body (extension-pane app spec (extension-body-builder spec)
                                   (gethash (cons (if mode-p :mode :drawer) id) (core-panes app)))))
        (setf (gethash spec (extension-views app))
              (if mode-p
                  (let ((header (extension-pane app spec (extension-header-builder spec)
                                                (gethash (cons :header id) (core-panes app)))))
                    (when (extension-header-builder spec)
                      (%dedupe-extension-header-buttons header))
                    (list body header
                          (control app 'rail-button (intern (format nil "RAIL-~A" id) :keyword)
                                   :app app :mode-id id
                                   :visible-p (or (not (eq id :repl)) (%repl-rail-button-visible-p app))
                                   :min-h 34 :label (extension-label spec)
                                   :icon (or (workbench-mode-icon spec)
                                             (and (workbench-icon-known-p id) id))
                                   :hint (or (extension-description spec) (extension-label spec))
                                   :active-fn (lambda () (eq (workbench-mode app) id))
                                   :on-click (lambda () (select-mode app id)))))
                  (list body))))))

(defun refresh-extension-badges (app)
  (dolist (spec (badge-specs app))
    (let* ((view (gethash spec (extension-views app))) (button (third view))
           (badge (call-extension spec (extension-badge-fn spec) app)))
      (unless (equal badge (gethash spec (badge-values app)))
        (setf (gethash spec (badge-values app)) badge)
        (let ((text (if badge (format nil "~A  ~A" (extension-label spec) badge) (extension-label spec))))
          (if button (setf (ui-label-text button) text)
              (setf (nth (position spec (published-drawers app))
                         (generix.ui::tab-titles (widget app :right))) text))
          (ui-invalidate (ui-app-root app) :layout t))))))

(defun refresh-one-workbench (app)
  (when (extension-error-p app)
    (setf (extension-error-p app) nil)
    (status app "Ready"))
  (let* ((saved-split-mode (workbench-split-mode app))
         (saved-split-dir (workbench-split-direction app))
         (saved-split-focus (workbench-focused-split app)))
    (when saved-split-mode
      (%restore-stashed-split-pane app))
    (let* ((modes (list-workbench-modes)) (drawers (list-workbench-drawers))
           (center (widget app :center)) (right (widget app :right))
           (focus (ui-focused-node (ui-app-root app)))
           (old (nth (ui-selected-index center) (published-modes app)))
           (drawer (nth (ui-selected-index right) (published-drawers app)))
           (index (or (and old (position (extension-id old) modes :key #'extension-id))
                      (position :code modes :key #'extension-id) 0))
           (draw-index (or (and drawer (position (extension-id drawer) drawers :key #'extension-id)) 0))
           (views (mapcar (lambda (spec) (extension-view app spec t)) modes))
           (drawer-views (mapcar (lambda (spec) (extension-view app spec nil)) drawers)))
      (dolist (spec (append (published-modes app) (published-drawers app)))
        (unless (or (member spec modes) (member spec drawers))
          (let ((button (third (gethash spec (extension-views app)))))
            (when (and button (eq button (widget app (ui-id button)))) (remhash (ui-id button) (widgets app))))
          (remhash spec (extension-views app))))
      (setf (published-modes app) modes (published-drawers app) drawers
            (badge-specs app) (remove-if-not #'extension-badge-fn (append modes drawers))
            (slot-value right 'generix.ui::titles) (mapcar #'extension-label drawers))
      (clrhash (badge-values app))
      (ui-rebuild-children (widget app :actions) (mapcar #'second views))
      (ui-rebuild-children center (mapcar #'first views))
      (ui-rebuild-children right (mapcar #'first drawer-views))
      (ui-rebuild-children
       (widget app :rail-items)
       (append
        (when (find-class 'rail-section-label nil)
          (list (make-instance 'rail-section-label :app app :text "WORKBENCH")))
        (loop with separated = nil for spec in modes for view in views
              when (and (not separated) (>= (extension-order spec) 50))
                collect (progn (setf separated t) (make-instance 'rail-divider :min-h 2))
              collect (third view))
        (rail-pin-nodes app)))
      (let ((*suppress-deck-hooks* t))
        (setf (ui-selected-index right) draw-index
              (ui-selected-index center) index
              (ui-selected-index (widget app :actions)) index))
      (when (and old (not (eq old (nth index modes))))
        (call-extension old (extension-on-leave old) app)
        (setf (ui-selected-index center) index))
      (when (and drawer (nth draw-index drawers) (not (eq drawer (nth draw-index drawers))))
        (setf (ui-selected-index right) draw-index))
      ;; Preserve an open workspace split across mode/extension rebuilds.
      (when saved-split-mode
        (let ((sidx (position saved-split-mode modes :key #'extension-id)))
          (if (and sidx (/= sidx index))
              (%mount-secondary-split-pane app saved-split-mode sidx saved-split-dir saved-split-focus)
              (let ((ws (widget app :workspace-split)))
                (setf (workbench-focused-split app) :primary)
                (when ws
                  (setf (split-collapsed-p ws) t
                        (slot-value ws 'position) nil))))))
      (refresh-extension-badges app)
      (sync-repl-rail-visibility app)
      (%refresh-active-drawer app)
      ;; A studio laid out before a live reload gets the machined header now.
      (let ((header (ui-parent (widget app :actions))))
        (when (and header (eq (type-of header) 'ui-hstack)) (change-class header 'workbench-header))
        (when (typep header 'workbench-header) (setf (header-app header) app)))
      (ui-repair-root (ui-app-root app))
      (when (and focus (eq old (nth index modes))) (ui-focus (ui-app-root app) focus))
      (ui-invalidate (ui-app-root app) :layout t))))

(defun refresh-workbench-extensions ()
  "Reconcile the retained trees of open and stowed Workbenches on the UI thread."
  ;; ENSURE-STUDIO upgrades pre-scroll Workbenches after the reload finishes.
  (maphash (lambda (app ignored)
             (declare (ignore ignored))
             (when (widget app :rail-items) (refresh-one-workbench app)))
           *live-workbenches*))

(when (find-setting :workbench-show-repl-in-rail)
  (register-setting-observer
   :workbench-show-repl-in-rail
   (lambda (name value)
     (declare (ignore name value))
     (maphash (lambda (app ignored)
                (declare (ignore ignored))
                (sync-repl-rail-visibility app))
              *live-workbenches*))
   :key 'workbench-repl-rail-observer))

(let ((*registering-builtins* t))
  (define-workbench-mode :code :label "Editor" :order 10 :key-chord "Ctrl+1" :icon :workbench
    :description "Ctrl+1 · Text, Lisp & source file editor" :on-enter #'focus-workspace)
  (define-workbench-mode :repl :label "REPL" :order 20 :key-chord "Ctrl+2" :icon :repl
    :description "Ctrl+2 · live Lisp forms and shell commands" :on-enter #'enter-shell)
  (define-workbench-mode :notes :label "Notes" :order 30 :key-chord "Ctrl+3" :icon :notes
    :description "Ctrl+3 · Markdown pages and Switchyard notes" :on-enter #'open-notes)
  (define-workbench-mode :docs :label "Docs" :order 40 :key-chord "Ctrl+4" :icon :docs
    :description "Ctrl+4 · live system Examiner and Guided Tour"
    :on-enter (lambda (app) (if (zerop (ui-selected-index (widget app :docs-deck)))
                                (refresh-docs app) (setf (docs-change-test app) nil))
                            (focus-workspace app)))
  (define-workbench-drawer :inspect :label "Inspector" :order 10)
  (define-workbench-drawer :debug :label "Debugger" :order 20)
  (define-workbench-drawer :buffers :label "Buffers" :order 30)
  (define-workbench-drawer :system :label "System" :order 40 :on-enter #'refresh-explorer)
  (define-workbench-drawer :output :label "Output" :order 50))

(defun build-studio (app)
  "Build the retained tree: header, mode rail, one workspace deck and the context drawer."
  (labels ((pane (kind id node) (setf (gethash (cons kind id) (core-panes app)) node))
           (drawer (id node) (pane :drawer id (scroller node)))
           (bar (id &rest children)
             (pane :header id (make-instance 'ui-hstack :padding 0 :children children))))
    (let* ((code (if (slot-boundp app 'code) (workbench-code app)
                     (setf (slot-value app 'code) (make-instance 'ui-code-view :id :code :app app))))
           (code-page
             (make-instance 'ui-vstack :padding 0 :children
               (list (strip (control app 'ui-label :document-name :weight 1)
                            (control app 'ui-button :code-pin :label "PIN"
                                     :hint "Pin or unpin this file in the left rail"
                                     :on-click (lambda () (pin-current-context app)))
                            (control app 'ui-button :code-send-glish :label "→ GLISH"
                                     :hint "Ctrl+Shift+G · send selection/form/line to glish"
                                     :on-click (lambda () (send-to-lisp-shell app)))
                            (control app 'ui-button :code-zoom-out :label "-" :min-w 24
                                     :hint "Ctrl+- · decrease editor font size"
                                     :on-click (lambda () (apply-code-zoom code :out)))
                            (control app 'ui-button :code-zoom-reset :min-w 44
                                     :label (format nil "~Dpx" (ed:editor-effective-font-size code))
                                     :hint "Ctrl+0 · reset editor font size"
                                     :on-click (lambda () (apply-code-zoom code :reset)))
                            (control app 'ui-button :code-zoom-in :label "+" :min-w 24
                                     :hint "Ctrl+= · increase editor font size"
                                     :on-click (lambda () (apply-code-zoom code :in)))
                            (control app 'ui-badge :file-status :font :ui)
                            (control app 'ui-badge :package :font :ui))
                     (control app 'ui-hstack :save-as-bar :padding 4 :gap 4 :visible-p nil :children
                       (list (make-instance 'ui-label :text "SAVE AS:" :font :ui-bold :color-role :accent)
                             (control app 'save-as-input :save-as-input :app app :weight 1 :value "")
                             (control app 'ui-button :save-as-confirm :label "SAVE" :primary t
                                      :on-click (lambda () (%commit-save-as-dialog app)))
                             (control app 'ui-button :save-as-cancel :label "CANCEL"
                                      :on-click (lambda () (close-save-as-dialog app :focus t)))))
                     (control app 'ui-vstack :lesson-bar :padding 0 :visible-p nil :children
                       (list (strip (control app 'ui-label :lesson-title :weight 1)
                                    (control app 'ui-button :run-live :label "RUN LIVE"
                                             :on-click (lambda () (run-card app :live)))
                                    (control app 'ui-button :run-sandbox :label "RUN SANDBOX"
                                             :on-click (lambda () (run-card app :sandbox)))
                                    (button "REVERT" (lambda () (revert-card app)) :id :revert))
                             (control app 'ui-wrapped-label :prompt)))
                     code
                     (ui-status-bar
                      (ui-lbl "Ctrl+Enter Eval  /  F1 IDE Help  /  Alt+I Indent  /  Alt+./, Def/Back  /  Ctrl+Shift+O/X/M/D/B IDE Drawer"
                              :font :mono-small :color-role :muted)))))
           (center (control app 'mode-deck :center :app app :min-w 240 :children
                     (list (pane :mode :code code-page)
                           (pane :mode :repl (control app 'ui-vstack :shell :padding 0 :weight 1
                              :children (list (strip (guide-link app :repl-handbook "Handbook" :handbook :ptype :file)
                                                     (guide-link app :repl-tour "Guided Tour" :tour :ptype :command)
                                                     (guide-link app :repl-keymaps "Keymaps" :keymaps :ptype :setting)))))
                           (pane :mode :notes (notes-page app))
                           (pane :mode :docs
                                 (column
                                  (strip (guide-link app :handbook-link "Handbook" :handbook :ptype :file)
                                         (guide-link app :guides-link "Quick guides" :quick-guides :ptype :file)
                                         (guide-link app :examiner-link "Examiner" :protocols :ptype :protocol))
                                  (control app 'deck :docs-deck :weight 1
                                           :children (list (docs-pane app) (tour-pane app)
                                                           (control app 'ui-vstack :handbook :weight 1))))))))
           (inspection
             (column (strip (button "Back" (lambda () (when (and (inspector app) (tour:inspector-back (inspector app)))
                                                        (show-inspector app))))
                            (control app 'ui-presentation-chip :inspect-pin :label "PIN REF" :ptype :command
                                     :hint "Pin the inspected symbol/object into the left rail"
                                     :action (lambda (n) (declare (ignore n)) (pin-current-context app)))
                            (control app 'ui-button :inspect-shelf :label "Shelf"
                                     :hint "Pin this object to the session Object Shelf"
                                     :on-click (lambda ()
                                                 (when (inspector app)
                                                   (generix.shelf:pin-object
                                                    (tour:inspector-object (inspector app))))))
                            (control app 'ui-button :inspect-as-table :label "VIEW TABLE" :visible-p nil
                                     :hint "Open this tabular object in Lisp Sheet"
                                     :on-click (lambda ()
                                                 (when (and (inspector app) (functionp *inspect-table-fn*))
                                                   (funcall *inspect-table-fn*
                                                            (tour:inspector-object (inspector app))
                                                            :app app)))))
                     (control app 'ui-wrapped-label :crumbs :text "Select a result, a Docs entry or a System row.")
                     (control app 'ui-presentation-chip :inspect-object-chip :label "" :ptype :object
                              :visible-p nil :align :left
                              :hint "Click to splice inspected object into Editor"
                              :action (lambda (n) (splice-doc-object app (ui-object n))))
                     (control app 'ui-table :slots :fit-viewport-p t :min-w 240 :headers '("Slot" "Value")
                              :action (lambda (n) (when (tour:inspect-row (inspector app) (ui-value n))
                                                    (show-inspector app))))))
           (debugger (column (control app 'ui-vstack :incidents)
                             (control app 'ui-vstack :stop :children (list (label "No suspended evaluation")))))
           (explorer
             (column (button "Refresh system" (lambda () (refresh-explorer app)))
                     (control app 'ui-tree :explorer :action
                              (lambda (n) (if (keywordp (ui-value n)) (refresh-explorer app)
                                              (inspect-value app (ui-value n)))))))
           (right (control app 'drawer-tabs :right :app app :min-w 100
                           :children (list (drawer :inspect inspection) (drawer :debug debugger)
                                           (drawer :buffers (buffers-pane app)) (drawer :system explorer)
                                           (drawer :output (control app 'ui-table :output :headers '("Evaluations"))))))
           (primary-frame (control app 'split-pane-frame :split-primary :app app :slot :primary
                                   :min-w 80 :min-h 60 :children (list center)))
           (secondary-frame (control app 'split-pane-frame :split-secondary :app app :slot :secondary
                                     :min-w 80 :min-h 60))
           (workspace-split (control app 'workspace-split :workspace-split :app app
                                     :orientation :horizontal :collapsed-p t :min-w 240 :weight 1
                                     :children (list primary-frame secondary-frame)))
           (inner (control app 'drawer-split :inner :app app :weight 1 :children (list workspace-split right)))
           (rail (control app 'mode-rail :rail :app app
                          :children (list (control app 'rail-items :rail-items))))
           (actions
             (control app 'deck :actions :children
               (list (bar :code (button "EVAL FORM" (lambda () (workbench-evaluate app :form)) :id :eval-form
                                  :hint "Ctrl+Enter · evaluate the form at point" :primary t)
                          (button "EVAL BUFFER" (lambda () (workbench-evaluate app :buffer)) :id :eval-buffer
                                  :hint "Ctrl+Shift+Enter · evaluate the active buffer")
                          (control app 'ui-button :target :label "SANDBOX"
                                   :hint "Evaluate in an isolated sandbox worker, or in the live desktop image"
                                   :on-click (lambda ()
                                               (setf (run-target app) (if (eq (run-target app) :sandbox) :live :sandbox))
                                               (update-header app)))
                          (button "EPOCH" (lambda () (invoke-command 'generix.world:review-world-definition app))
                                  :id :epoch-review-code :visible-p (generix.world:packaged-p)
                                  :hint "Review the latest LIVE definition in Generix Epoch"))
                     (bar :repl (button "CLEAR" (lambda () (clear-repl app)) :id :repl-clear
                                  :hint "Ctrl+L · clear the transcript")
                          (control app 'ui-button :repl-run :label "RUN" :primary t
                                   :hint "Enter · run the command line, or interrupt the running job"
                                   :on-click (lambda () (run-repl app)))
                          (button "EPOCH" (lambda () (invoke-command 'generix.world:review-world-definition app))
                                  :id :epoch-review-repl :visible-p (generix.world:packaged-p)
                                  :hint "Review the latest LIVE definition in Generix Epoch")
                          (label "Live image  ·  GENERIX.SESSION"))
                     (bar :notes (control app 'ui-button :pages-toggle :label "PAGES"
                                   :hint "Alt+P · show or hide the Notes page sidebar"
                                   :active-fn (lambda () (notes-sidebar-open-p app))
                                   :on-click (lambda () (toggle-notes-sidebar app)))
                          (control app 'ui-badge :note-status :text "Synced" :min-w 190 :font :ui)
                          (button "NEW NOTE" (lambda () (new-note app)) :id :new-note
                                  :hint "Start a Switchyard note. It is created there after your first edit")
                          (button "SYNC NOW" (lambda () (sync-notes-now app)) :id :sync-now
                                  :hint "Send edits without conflicts and read the Switchyard list again")
                          (button "RELOAD" (lambda () (reload-notes app)) :id :reload-notes
                                  :hint "Refresh the Switchyard list and reread the open note, keeping local edits"))
                     (bar :docs (control app 'ui-button :tour :label "Guided Tour" :hint "Guided Tour lessons"
                                   :active-fn (lambda () (= 1 (ui-selected-index (widget app :docs-deck))))
                                   :on-click (lambda () (toggle-tour app)))
                          (button "REFRESH" (lambda () (refresh-docs app) (refresh-explorer app)) :id :refresh-docs
                                  :hint "Read the live registries again")))))
           (header
             (make-instance 'workbench-header :app app :children
               (list (control app 'rail-toggle-button :rail-toggle :app app :label "RAIL"
                              :hint "Ctrl+Shift+\\ · hide/show rail · right-click for Slim icon rail"
                              :active-fn (lambda () (rail-open-p app))
                              :on-click (lambda () (toggle-rail app)))
                     (control app 'ui-button :zen-toggle :label "ZEN"
                              :hint "F11 · toggle distraction-free Zen mode"
                              :active-fn (lambda () (zen-mode-p app))
                              :on-click (lambda () (toggle-zen-mode app)))
                     actions
                    (control app 'ui-badge :status :text "Ready" :weight 1 :min-w 80 :font :ui
                             :hint "Use ? for Workbench and desktop shortcuts")
                    (control app 'ui-button :cancel :label "CANCEL" :visible-p nil
                             :on-click (lambda () (when (active-job app) (ev:cancel-job (active-job app)))))
                    (control app 'ui-button :dock :label (if (overlay-p app) "DOCK" "POP OUT")
                             :hint "Float Workbench above Activities or return to tiling"
                             :on-click (lambda () (if (overlay-p app) (dock-super-workbench nil)
                                                      (pop-out-super-workbench nil))))
                    (control app 'ui-button :drawer :label "DRAWER"
                             :hint "Ctrl+\\ · show or hide Inspector, Debugger, Buffers, System and Output"
                             :active-fn (lambda () (drawer-open-p app))
                             :on-click (lambda () (toggle-drawer app)))
                    (control app 'ui-button :keys :label "?"
                             :hint "Show Workbench shortcuts and live desktop keymaps"
                             :on-click (lambda () (display-docs app :keymaps :clear-filter t)))))))
      (let ((qjump (build-quick-jump-bar app))
            (attn (build-attention-strip app)))
        (ui-rebuild-children
         (ui-app-root app)
         (list (make-instance 'ui-vstack :padding 0 :gap 0 :children
                 (remove nil
                         (list header
                               qjump
                               attn
                               (make-instance 'ui-hstack :padding 4 :gap 4 :weight 1 :children (list rail inner))))))))
      (refresh-one-workbench app)
      (setf (gethash app *live-workbenches*) t)
      (refresh-explorer app))))

(defun upgrade-studio (app)
  "Rebuild the tree around the documents, lessons, jobs and Shell of an open Workbench.
A live reload calls this for a window that was laid out by an earlier version."
  (let* ((root (ui-app-root app)) (studio (widget app :rail)) (old (widget app :center))
         (mode (cond (studio (workbench-mode app))
                     ;; The tabbed layout ordered its pages Editor, Docs, Shell, Notes.
                     (old (or (nth (ui-selected-index old) '(:code :docs :repl :notes)) :code))
                     (t :code)))
         (open (if studio (drawer-open-p app) (not (overlay-p app))))
         (rmode (if studio (rail-mode app) :full))
         (smode (and studio (workbench-split-mode app)))
         (sdir (if studio (workbench-split-direction app) :right))
         (text (let ((badge (widget app :status))) (if badge (ui-label-text badge) "Ready")))
         (view (workbench-code app))
         (buffer (and (slot-boundp view 'buffer) (code-buffer view)))
         (shell (and (shell-model app) (ui-parent (generix.shell::shell-view (shell-model app))))))
    ;; The notebook's widgets go with the old tree. Unsynced notes are sent first.
    (when (notes-model app) (close-notes app))
    (when (fboundp 'close-shader-playground) (close-shader-playground app))
    (setf (workbench-split-mode app) nil
          (split-stashed-index app) nil
          (split-stashed-pane app) nil
          (workbench-focused-split app) :primary)
    (clrhash (widgets app))
    (clrhash (extension-views app))
    (clrhash (core-panes app))
    (setf (published-modes app) nil (published-drawers app) nil)
    (build-studio app)
    (when shell
      (ui-attach (widget app :shell) shell)
      (setf (ui-visible-p (generix.shell::shell-submit (shell-model app))) nil
            (repl-busy-p app) nil))
    (refresh-buffer-list app)
    (setf (ui-rows (widget app :output)) (loop for line in (output-lines app) collect (list line line))
          (ui-visible-p (widget app :cancel)) (not (null (active-job app)))
          ;; The next sync shows a parked stop and any incidents again.
          (observed-state app) :rebuilt
          (incidents app) nil)
    (when buffer (display-buffer app buffer))
    (when (inspector app) (fill-inspector app))
    (status app text)
    (setf (drawer-open-p app) open
          (rail-mode app) rmode)
    (select-mode app mode)
    (when (and smode (not (eq smode mode)) (find-workbench-mode smode))
      (workbench-split-open app smode :direction sdir))
    (ui-invalidate root :layout t)
    app))

(defun ensure-studio (app)
  (unless (widget app :rail-items) (upgrade-studio app)))

(defun workbench-sync (app snapshots)
  "UI thread only. Unchanged and parked jobs leave the retained tree untouched."
  (ensure-studio app)
  (refresh-file-indicator app)
  (let ((spec (nth (ui-selected-index (widget app :center)) (published-modes app))))
    (when (and spec (extension-poll-fn spec))
      (call-extension spec (extension-poll-fn spec) app)))
  (let ((smode (workbench-split-mode app)))
    (when smode
      (dolist (sspec (published-modes app))
        (when (eq smode (extension-id sspec))
          (when (extension-poll-fn sspec)
            (call-extension sspec (extension-poll-fn sspec) app))
          (return)))))
  ;; Keep background terminal PTYs drained even while editing in another mode (0 B when idle).
  (let ((mode (workbench-mode app))
        (smode (workbench-split-mode app)))
    (unless (or (eq mode :lisp-shell) (eq smode :lisp-shell)) (poll-terminal-host app :lisp-shell))
    (unless (or (eq mode :terminal) (eq smode :terminal)) (poll-terminal-host app :terminal)))
  (refresh-extension-badges app)
  (%refresh-active-drawer app)
  (sync-super-state app)
  (let ((model (shell-model app)))
    (when model
      (when (and (generix.shell:shell-app-active-job model) (generix.shell:shell-poll-output model))
        (wire-shell-rows app))
      (let ((busy (not (null (generix.shell:shell-app-active-job model)))))
        (unless (eq busy (repl-busy-p app))
          (setf (repl-busy-p app) busy
                (ui-label-text (widget app :repl-run)) (if busy "INTERRUPT" "RUN"))))))
  (when (notes-model app) (sync-notes app))
  (when (and (docs-change-test app) (funcall (docs-change-test app))) (refresh-docs app))
  ;; An eval spark or save flash is painted again on every step until it has faded.
  (let ((view (workbench-code app)))
    (when (and (slot-boundp view 'buffer) (ed:editor-spark-tick (code-buffer view)))
      (ui-invalidate view)))
  (let ((nview (widget app :note-view)))
    (when (and nview (slot-boundp nview 'buffer) (ed:editor-spark-tick (code-buffer nview)))
      (ui-invalidate nview)))
  (refresh-notes-footer app)
  (refresh-attention-strip app)
  (when (fboundp 'ide-poll-lsp) (ide-poll-lsp app))
  (let ((job (active-job app)) (owner (active-owner app)))
    (when job
      (when (ev:desktop-commands-pending-p owner) (ev:drain-desktop-commands owner))
      (when (ev:job-changed-p job (observed-state app) (observed-generation app))
        (let* ((model (ev:job-snapshot job)) (state (getf model :state)))
          (setf (observed-state app) state (observed-generation app) (getf model :generation))
          (case state
            (:stopped (show-stop app job model))
            (:running (ui-rebuild-children (widget app :stop) (list (label "Evaluation running"))))
            (otherwise
             (if (eq state :ok)
                 (remember-result app job model)
                 (log-line app (format nil "~A  ~A  ~A" (ev:job-target job) state (or (getf model :value) ""))))
             (status app (format nil "~A  /  ~A" (ev:job-target job) state))
             (ui-rebuild-children (widget app :stop) (list (label "No suspended evaluation")))
             ;; Every enqueue precedes job completion. Finish the bounded queue
             ;; even if the final command arrived just after the first check.
             (ev:drain-desktop-commands owner :limit 16)
             (setf (active-job app) nil (active-owner app) nil (ui-visible-p (widget app :cancel)) nil)))))))
  (unless (eq snapshots (incidents app)) (show-incidents app snapshots)))

(defmethod initialize-instance :after ((app workbench-app) &key)
  (build-studio app)
  (select-card app (first (first (ui-rows (widget app :cards)))))
  (restore-workbench-state app)
  (ui-focus (ui-app-root app) (workbench-code app)))

(defmethod app-window-closing :after ((app workbench-app) win)
  (unless *stowing*
    (save-workbench-state app)
    (remhash app *live-workbenches*)
    (remhash app *rail-modes*)
    (remhash app *rail-last-visible*)
    (remhash app *mode-leds*)
    (remhash app *zen-snapshots*)
    (close-shell app)
    (close-all-terminals app)
    (close-logs-worker app)
    (when (fboundp 'close-shader-playground) (close-shader-playground app))
    (when (fboundp 'ide-close-lsp-servers) (ide-close-lsp-servers app))
    (when (notes-model app) (close-notes app))
    (dolist (id (doc-splices app)) (remhash id *live-results*))
    (ev:close-evaluator (evaluator app))
    (dolist (entry (lessons app)) (tour:close-lesson (cdr entry)))
    (dolist (chip (results app)) (remhash (chip-job-id chip) *live-results*))
    (let* ((pkg (find-package :generix.switchyard))
           (fn (and pkg (find-symbol "PRUNE-EMBEDDED-DESKS-FOR-ROOT" pkg))))
      (when (and fn (fboundp fn))
        (funcall fn (ui-app-root app))))
    (setf (active-job app) nil (active-owner app) nil (results app) nil)
    (when (on-close app) (funcall (shiftf (on-close app) nil) win))
    (setf (window-source app) (constantly nil) (repaint-workspace app) nil)))

(define-application lisp-workbench (:title "Generix Super-Workbench" :default-activity :dev)
  "Edit Common Lisp, inspect live objects, and resume evaluations at a restart."
  (let* ((session (current-session)) (old (and session (generix.session:session-workbench-win session)))
         (app (and old (native-window-app old))))
    (if (and app (stowed-p app))
        (progn
          (setf (stowed-p app) nil
                (generix.session:session-native-windows session)
                (remove old (generix.session:session-native-windows session)))
          app)
        (make-instance 'workbench-app))))

;; Public readers generated by DEFCLASS or DEFSTRUCT.
(setf (documentation 'workbench-code 'function)
      "Return the retained Editor viewport of a Workbench."
      (documentation 'code-buffer 'function)
      "Return the document currently displayed by an Editor or Notes viewport."
      (documentation 'extension-id 'function)
      "Return the registration keyword for a mode or drawer."
      (documentation 'extension-label 'function)
      "Return the user-visible title of an extension."
      (documentation 'extension-description 'function)
      "Return the help text supplied when the extension was registered."
      (documentation 'extension-order 'function)
      "Return the numeric sort position of the mode or drawer.")
