;;;; apps/side2/side2-dialogs.lisp — Unified Create / Rename / Delete Modal w/ Live ASCII Tree Preview
;;;;
;;;; Provides a single cohesive, surface-aware modal for Side2 workspace tree operations:
;;;;   - Mode tabs:    CREATE | RENAME | DELETE
;;;;   - Target kinds: SPACE  | TAB    | SHELL / AGENT
;;;;   - Explicit hierarchy pickers: Host -> Space -> Tab -> Shell / Pane (never hidden/implicit)
;;;;   - Live ASCII Tree Preview panel (cached on state/input change; 0 B steady-state render)
;;;;   - Full workspace-revision & terminal-delete-receipt safety invariants
;;;;   - Keyboard shortcuts: Ctrl+Shift+M (Manage), Ctrl+N (Create), Ctrl+Shift+D (Delete),
;;;;     F2 (Quick-Rename viewed shell), Ctrl+Shift+T / [ / ] (flat shell controls), Escape.

(in-package #:generix.side2-ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(;; Unified Tree Ops Modal API
            side2-tree-ops-dialog-panel
            side2-tree-preview-widget
            side2-open-tree-ops-dialog
            side2-close-tree-ops-dialog
            side2-tree-ops-set-mode
            side2-tree-ops-set-kind
            side2-tree-ops-cycle-host
            side2-tree-ops-cycle-space
            side2-tree-ops-cycle-tab
            side2-tree-ops-cycle-shell
            side2-tree-ops-set-template
            side2-tree-ops-set-place-mode
            side2-tree-ops-commit
            side2-tree-ops-preview-lines
            ;; Backward-compatible Add / Delete dialog aliases
            side2-open-add-dialog
            side2-close-add-dialog
            side2-commit-add-dialog
            side2-add-dialog-set-kind
            side2-add-dialog-set-template
            side2-add-dialog-set-place-mode
            side2-add-dialog-cycle-host
            side2-open-delete-dialog
            side2-close-delete-dialog
            side2-delete-dialog-set-kind
            side2-confirm-delete-dialog
            side2-add-dialog-panel
            side2-delete-dialog-panel
            ensure-side2-dialogs
            refresh-side2-dialogs)))

;;; ---------------------------------------------------------------------------
;;; 1. Shared Dialog Helpers & Surface-Aware Widgets (0 B steady-state render)
;;; ---------------------------------------------------------------------------

(defparameter *side2-starter-templates* '("shell" "claude" "codex" "agy")
  "Starter templates supported by the Side2 Create/Manage dialog.")

(defclass side2-dialog-input (ui-text-input)
  ((on-cancel :initarg :on-cancel :initform nil :accessor dialog-input-on-cancel))
  (:documentation "Single-line text input that invokes ON-CANCEL on Escape."))

(defmethod ui-handle-key ((node side2-dialog-input) kc ks mods state)
  (declare (ignore kc mods))
  (if (and (= state 1) (= ks #xff1b) (dialog-input-on-cancel node))
      (progn (funcall (dialog-input-on-cancel node)) t)
      (call-next-method)))

(defclass side2-dialog-panel (ui-vstack)
  ((danger-p :initarg :danger-p :initform nil :accessor dialog-panel-danger-p)
   (on-escape :initarg :on-escape :initform nil :accessor dialog-panel-on-escape))
  (:default-initargs :padding 8 :gap 5 :visible-p nil)
  (:documentation "Elevated inline dialog panel with surface-aware semantic accent bar (0 B render)."))

(defmethod ui-handle-key ((node side2-dialog-panel) kc ks mods state)
  (declare (ignore kc mods))
  (if (and (= state 1) (= ks #xff1b) (dialog-panel-on-escape node))
      (progn (funcall (dialog-panel-on-escape node)) t)
      (call-next-method)))

(defmethod ui-render :around ((n side2-dialog-panel) c theme root)
  (declare (ignore c theme root))
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n side2-dialog-panel) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (litho-p (and (fboundp 'litho-theme-p) (litho-theme-p theme)))
         (bg (theme-well-base theme))
         (border (theme-hairline theme))
         (accent (if (dialog-panel-danger-p n)
                     (theme-semantic-fg theme :err :surface :well)
                     (theme-signal-accent theme))))
    (when (and (plusp w) (plusp h))
      (if litho-p
          (progn
            (canvas-fill-rect c x y w h bg)
            (canvas-stroke-rect c x y w h 1 border))
          (let ((r (theme-chrome-ramp theme)))
            (paint-bevel c x y w h bg (bevel-ramp-hi r) (bevel-ramp-lo r)
                         :bevel 1 :sunken-p nil)))
      (canvas-fill-rect c x y (min 3 w) h accent))))

;;; Live ASCII Tree Preview widget (0 B steady-state idle render)

(defclass side2-tree-preview-widget (ui-node)
  ((rows :initform nil :accessor preview-rows)
   (line-h :initform 15 :accessor preview-line-h)
   (cached-gen :initform -1 :accessor preview-cached-gen))
  (:default-initargs :min-w 160 :min-h 54 :weight 0 :focusable-p nil)
  (:documentation "Cached ASCII tree preview panel for the Side2 Create/Rename/Delete modal (0 B steady-state render)."))

(defun %ensure-preview-metrics (node)
  (let ((gen (theme-generation)))
    (unless (eql gen (preview-cached-gen node))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (setf (preview-line-h node) (max 14 (+ ch 3))
              (preview-cached-gen node) gen))))
  (preview-line-h node))

(defmethod ui-measure ((node side2-tree-preview-widget) w h)
  (declare (ignore h))
  (let* ((lh (%ensure-preview-metrics node))
         (n (max 2 (min 10 (length (preview-rows node))))))
    (values (max (ui-min-w node) (if (plusp w) w 240))
            (max (ui-min-h node) (+ 10 (* n lh))))))

(defmethod ui-render ((node side2-tree-preview-widget) canvas theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (lh (%ensure-preview-metrics node))
         (litho-p (and (fboundp 'litho-theme-p) (litho-theme-p theme))))
    (when (and (plusp w) (plusp h))
      (if litho-p
          (progn
            (canvas-fill-rect canvas x y w h (theme-well-base theme))
            (when (and (> w 1) (> h 1))
              (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme))))
          (let ((r (theme-chrome-ramp theme)))
            (paint-bevel canvas x y w h (theme-well-base theme)
                         (bevel-ramp-hi r) (bevel-ramp-lo r)
                         :bevel 1 :sunken-p t)))
      (let ((clip-x (+ x 6))
            (clip-y (+ y 4))
            (clip-w (max 0 (- w 12)))
            (clip-h (max 0 (- h 8))))
        (when (and (plusp clip-w) (plusp clip-h))
          (with-widget-clip (canvas clip-x clip-y clip-w clip-h)
            (let ((ry clip-y)
                  (max-y (+ clip-y clip-h)))
              (dolist (entry (preview-rows node))
                (when (>= ry max-y) (return))
                (let* ((text (car entry))
                       (role (cdr entry))
                       (wash (case role
                               (:ok (theme-diff-add-bg theme))
                               (:warn (theme-warn-bg theme))
                               (:err (theme-diff-del-bg theme))
                               (otherwise nil)))
                       (fg (theme-semantic-fg theme role :surface :well)))
                  (when wash
                    (canvas-fill-rect canvas (- clip-x 2) ry (+ clip-w 4) lh wash))
                  (canvas-draw-text canvas text clip-x (+ ry 1) fg :font :mono-small))
                (incf ry lh)))))))))

(defun %dialog-root-repair (app &optional focus-node)
  (let* ((body (widget app :body))
         (root (or (and body (ui-root-of body)) (ui-app-root app))))
    (when root
      (ui-repair-root root)
      (ui-invalidate root :layout t)
      (when focus-node
        (ui-focus root focus-node)))))

(defun %live-side2-endpoints ()
  "Return all currently connected live SIDE2-ENDPOINT objects."
  (loop for ep in (side2-endpoints)
        for d = (endpoint-daemon ep)
        when (and d (side2-daemon-live-p d))
          collect ep))

(defun %endpoint-display-name (ep)
  (if ep
      (or (and (stringp (endpoint-name ep)) (plusp (length (endpoint-name ep)))
               (endpoint-name ep))
          (endpoint-label ep)
          "local")
      "none"))

(defun %object-endpoint (obj)
  (typecase obj
    (side2-endpoint obj)
    (side2-daemon (side2-daemon-endpoint obj))
    (side2-object (let ((d (side2-object-daemon obj)))
                    (and d (side2-daemon-endpoint d))))
    (otherwise nil)))

(defun %object-belongs-to-daemon-p (obj daemon)
  (and obj daemon
       (typecase obj
         (side2-endpoint (eq daemon (endpoint-daemon obj)))
         (side2-daemon (eq daemon obj))
         (side2-terminal (and (eq daemon (side2-object-daemon obj))
                              (not (null (member obj (side2-daemon-terminals daemon) :test #'eq)))))
         (side2-object (and (eq daemon (side2-object-daemon obj))
                            (side2-object-current-p obj)))
         (otherwise nil))))

(defun %resolve-context-for-app (app)
  "Resolve (VALUES endpoint daemon space tab pane terminal) from APP's current selection,
guaranteeing every returned object belongs to the same live host/daemon (zero cross-host drift)."
  (let* ((lt (layout-target app))
         (sc (scope-target app))
         (live-eps (%live-side2-endpoints)))
    (multiple-value-bind (v-ep v-daemon v-space v-tab v-pane v-term)
        (%viewed-terminal-context-for-app app)
      (declare (ignore v-daemon))
      (let* ((lt-ep (let ((e (%object-endpoint lt)))
                      (and e (member e live-eps :test #'eq) e)))
             (sc-ep (let ((e (%object-endpoint sc)))
                      (and e (member e live-eps :test #'eq) e)))
             (sh-ep (let ((sh (selected-host app)))
                      (and sh (member sh live-eps :test #'eq) sh)))
             (ep (or lt-ep
                     (and v-ep (member v-ep live-eps :test #'eq) v-ep)
                     sc-ep
                     sh-ep
                     (first live-eps)))
             (daemon (and ep (endpoint-daemon ep)))
             (space nil)
             (tab nil)
             (pane nil)
             (term nil))
        (when (and daemon (side2-daemon-live-p daemon))
          ;; 1. Extract concrete targets from layout-target when on this daemon.
          (when (%object-belongs-to-daemon-p lt daemon)
            (typecase lt
              (side2-space (setf space lt))
              (side2-tab (setf tab lt
                               space (side2-tab-space lt)))
              (side2-pane (setf pane lt
                                tab (side2-pane-tab lt)
                                space (and tab (side2-tab-space tab))
                                term (side2-pane-terminal lt)))
              (side2-terminal (setf term lt
                                    pane (let ((p (side2-terminal-pane lt)))
                                           (and p (side2-object-current-p p) p))
                                    tab (and pane (side2-pane-tab pane))
                                    space (and tab (side2-tab-space tab))))
              (side2-agent (let ((tm (side2-agent-terminal lt)))
                             (when (%object-belongs-to-daemon-p tm daemon)
                               (setf term tm
                                     pane (let ((p (side2-terminal-pane tm)))
                                            (and p (side2-object-current-p p) p))
                                     tab (and pane (side2-pane-tab pane))
                                     space (and tab (side2-tab-space tab))))))))
          ;; 2. Fill missing levels from the currently viewed terminal ONLY if on this same daemon.
          (when (and v-term (%object-belongs-to-daemon-p v-term daemon))
            (when (null space) (setf space v-space))
            (when (and (null tab) (or (null space) (and v-tab (eq space (side2-tab-space v-tab)))))
              (setf tab v-tab))
            (when (and (null pane) (or (null tab) (and v-pane (eq tab (side2-pane-tab v-pane)))))
              (setf pane v-pane))
            (when (and (null term) (or (null pane) (eq v-term (side2-pane-terminal pane))))
              (setf term v-term)))
          ;; 3. Fill missing levels from scope-target ONLY if on this same daemon.
          (when (%object-belongs-to-daemon-p sc daemon)
            (when (and (null space) (typep sc 'side2-space)) (setf space sc))
            (when (and (null tab) (typep sc 'side2-tab)
                       (or (null space) (eq space (side2-tab-space sc))))
              (setf tab sc
                    space (or space (side2-tab-space sc)))))
          ;; 4. Fill remaining downward defaults from daemon -> space -> tab -> pane -> terminal.
          (when (null space)
            (setf space (or (side2-daemon-active-space daemon)
                            (first (side2-daemon-spaces daemon)))))
          (when (and space (null tab))
            (setf tab (or (side2-space-active-tab space)
                          (first (side2-space-tabs space)))))
          (when (and tab (null pane))
            (setf pane (or (side2-tab-active-pane tab)
                           (first (side2-tab-panes tab)))))
          (when (and pane (null term))
            (setf term (side2-pane-terminal pane)))
          (when (and (null term) (null pane) (null space))
            (setf term (first (side2-daemon-terminals daemon)))))
        (values ep daemon space tab pane term)))))

(defun %default-cwd-for-target (pane space)
  (let ((cand (or (and pane (stringp (side2-pane-cwd pane))
                       (plusp (length (side2-pane-cwd pane)))
                       (side2-pane-cwd pane))
                  (and space (stringp (side2-space-cwd space))
                       (plusp (length (side2-space-cwd space)))
                       (side2-space-cwd space))
                  (namestring (user-homedir-pathname)))))
    (if (and (stringp cand) (> (length cand) 1) (char= #\/ (char cand (1- (length cand)))))
        (string-right-trim "/" cand)
        (or cand ""))))

(defun %set-btn-selected (btn active-p)
  (when btn
    (let ((want (not (null active-p))))
      (unless (eq (not (null (generix.ui:ui-button-primary-p btn))) want)
        (setf (generix.ui:ui-button-primary-p btn) want)))))

(defun %close-other-side2-overlays (app &key except)
  (unless (eq except :finder)
    (when (fboundp 'close-side2-finder)
      (funcall 'close-side2-finder app :focus nil)))
  (unless (member except '(:tree-ops :add :delete))
    (let ((p (widget app :side2-tree-ops-dialog)))
      (when (and p (ui-visible-p p))
        (setf (tree-ops-dialog-busy-p p) nil
              (ui-visible-p p) nil))))
  (unless (eq except :rename)
    (let ((bar (widget app :target-rename-bar)))
      (when (and bar (ui-visible-p bar))
        (side2-cancel-rename-target app :focus nil))))
  (unless (eq except :cleanup)
    (when (fboundp 'side2-close-cleanup-dialog)
      (funcall 'side2-close-cleanup-dialog app))))

;;; ---------------------------------------------------------------------------
;;; 2. Unified Create / Rename / Delete Modal Class & Hierarchy Helpers
;;; ---------------------------------------------------------------------------

(defclass side2-tree-ops-dialog-panel (side2-dialog-panel)
  ((mode        :initarg :mode       :initform :create      :accessor tree-ops-dialog-mode)
   (kind        :initarg :kind       :initform :shell       :accessor tree-ops-dialog-kind
                                                            :accessor add-dialog-kind
                                                            :accessor delete-dialog-kind)
   (template    :initarg :template   :initform "shell"      :accessor tree-ops-dialog-template
                                                            :accessor add-dialog-template)
   (place-mode  :initarg :place-mode :initform :current-tab :accessor tree-ops-dialog-place-mode
                                                            :accessor add-dialog-place-mode)
   (endpoint    :initarg :endpoint   :initform nil          :accessor tree-ops-dialog-endpoint
                                                            :accessor add-dialog-endpoint)
   (daemon      :initarg :daemon     :initform nil          :accessor tree-ops-dialog-daemon
                                                            :accessor add-dialog-daemon)
   (revision    :initarg :revision   :initform nil          :accessor tree-ops-dialog-revision
                                                            :accessor add-dialog-revision
                                                            :accessor delete-dialog-revision)
   (space       :initarg :space      :initform nil          :accessor tree-ops-dialog-space
                                                            :accessor add-dialog-space
                                                            :accessor delete-dialog-space)
   (tab         :initarg :tab        :initform nil          :accessor tree-ops-dialog-tab
                                                            :accessor add-dialog-tab
                                                            :accessor delete-dialog-tab)
   (pane        :initarg :pane       :initform nil          :accessor tree-ops-dialog-pane
                                                            :accessor add-dialog-pane
                                                            :accessor delete-dialog-pane)
   (terminal    :initarg :terminal   :initform nil          :accessor tree-ops-dialog-terminal
                                                            :accessor delete-dialog-terminal)
   (busy-p      :initform nil                               :accessor tree-ops-dialog-busy-p
                                                            :accessor add-dialog-busy-p
                                                            :accessor delete-dialog-busy-p)
   (preview-key :initform nil                               :accessor tree-ops-preview-key)
   (suppress-change-p :initform nil                         :accessor tree-ops-suppress-change-p))
  (:documentation "Unified Create / Rename / Delete modal with explicit Host/Space/Tab/Shell pickers and Live ASCII Tree Preview."))

(defclass side2-add-dialog-panel (side2-tree-ops-dialog-panel) ()
  (:default-initargs :mode :create :danger-p nil)
  (:documentation "Backward-compatible Create specialization of SIDE2-TREE-OPS-DIALOG-PANEL."))

(defclass side2-delete-dialog-panel (side2-tree-ops-dialog-panel) ()
  (:default-initargs :mode :delete :danger-p t)
  (:documentation "Backward-compatible Delete specialization of SIDE2-TREE-OPS-DIALOG-PANEL."))

(defun %tree-ops-pane-label (pane)
  (when pane
    (let ((tm (side2-pane-terminal pane)))
      (if tm
          (terminal-name tm)
          (or (side2-pane-label pane) "shell")))))

(defun %shell-entry-label (entry)
  (typecase entry
    (side2-pane (%tree-ops-pane-label entry))
    (side2-terminal (terminal-name entry))
    (otherwise "shell")))

(defun %panel-shell-candidates (panel)
  "Return the selectable shell candidates (panes of selected tab, or detached daemon terminals)."
  (let* ((tb (tree-ops-dialog-tab panel))
         (d (tree-ops-dialog-daemon panel))
         (panes (and tb (side2-object-current-p tb) (side2-tab-panes tb))))
    (cond (panes panes)
          ((and d (side2-daemon-live-p d)) (side2-daemon-terminals d))
          (t nil))))

(defun %add-dialog-sync-host-targets (panel)
  "Capture the destination hierarchy on open or an explicit Host/Space/Tab change."
  (let* ((ep (tree-ops-dialog-endpoint panel))
         (daemon (and ep (endpoint-daemon ep))))
    (setf (tree-ops-dialog-daemon panel) daemon
          (tree-ops-dialog-revision panel) (and daemon (side2-daemon-workspace-rev daemon)))
    (cond
      ((not (and daemon (side2-daemon-live-p daemon)))
       (setf (tree-ops-dialog-space panel) nil
             (tree-ops-dialog-tab panel) nil
             (tree-ops-dialog-pane panel) nil
             (tree-ops-dialog-terminal panel) nil))
      (t
       (unless (and (tree-ops-dialog-space panel)
                    (eq daemon (side2-object-daemon (tree-ops-dialog-space panel)))
                    (side2-object-current-p (tree-ops-dialog-space panel)))
         (setf (tree-ops-dialog-space panel)
               (or (side2-daemon-active-space daemon)
                   (first (side2-daemon-spaces daemon)))))
       (let ((sp (tree-ops-dialog-space panel)))
         (unless (and (tree-ops-dialog-tab panel)
                      (eq daemon (side2-object-daemon (tree-ops-dialog-tab panel)))
                      (side2-object-current-p (tree-ops-dialog-tab panel))
                      (or (null sp) (eq sp (side2-tab-space (tree-ops-dialog-tab panel)))))
           (setf (tree-ops-dialog-tab panel)
                 (and sp (or (side2-space-active-tab sp)
                             (first (side2-space-tabs sp)))))))
       (let ((tb (tree-ops-dialog-tab panel)))
         (unless (and (tree-ops-dialog-pane panel)
                      (eq daemon (side2-object-daemon (tree-ops-dialog-pane panel)))
                      (side2-object-current-p (tree-ops-dialog-pane panel))
                      (or (null tb) (eq tb (side2-pane-tab (tree-ops-dialog-pane panel)))))
           (setf (tree-ops-dialog-pane panel)
                 (and tb (or (side2-tab-active-pane tb)
                             (first (side2-tab-panes tb)))))))
       (let ((p (tree-ops-dialog-pane panel)))
         (cond
           (p (setf (tree-ops-dialog-terminal panel) (side2-pane-terminal p)))
           ((not (and (tree-ops-dialog-terminal panel)
                      (%object-belongs-to-daemon-p (tree-ops-dialog-terminal panel) daemon)))
            (setf (tree-ops-dialog-terminal panel) (first (side2-daemon-terminals daemon))))))))))

(defun %delete-target-alive-p (obj)
  (and obj
       (let ((d (side2-object-daemon obj)))
         (and d (side2-daemon-live-p d)))
       (typecase obj
         (side2-terminal (not (null (member obj (side2-daemon-terminals (side2-object-daemon obj)) :test #'eq))))
         (side2-pane (side2-object-current-p obj))
         (side2-tab (side2-object-current-p obj))
         (side2-space (side2-object-current-p obj))
         (otherwise nil))))

(defun %add-dialog-current-p (panel)
  (let ((daemon (tree-ops-dialog-daemon panel))
        (ep (tree-ops-dialog-endpoint panel)))
    (and ep daemon (eq daemon (endpoint-daemon ep)) (side2-daemon-live-p daemon)
         (eql (tree-ops-dialog-revision panel) (side2-daemon-workspace-rev daemon))
         (every (lambda (obj) (or (null obj) (side2-object-current-p obj)))
                (list (tree-ops-dialog-space panel)
                      (tree-ops-dialog-tab panel)
                      (tree-ops-dialog-pane panel))))))

(defun %tree-ops-selected-object (panel)
  "Return the currently targeted object for RENAME/DELETE according to KIND."
  (case (tree-ops-dialog-kind panel)
    (:space (tree-ops-dialog-space panel))
    (:tab (tree-ops-dialog-tab panel))
    (:shell (or (tree-ops-dialog-terminal panel)
                (tree-ops-dialog-pane panel)))))

(defun %tree-ops-selected-name (panel)
  (let ((obj (%tree-ops-selected-object panel)))
    (typecase obj
      (side2-space (or (side2-space-name obj) ""))
      (side2-tab (or (side2-tab-title obj) ""))
      (side2-terminal (or (side2-terminal-custom-name obj) (terminal-name obj) ""))
      (side2-pane (%tree-ops-pane-label obj))
      (otherwise ""))))

(defun %tree-ops-set-input-text (app widget-id text &key select-all)
  (let ((panel (widget app :side2-tree-ops-dialog))
        (inp (widget app widget-id)))
    (when (and panel inp)
      (let ((str (or text "")))
        (setf (tree-ops-suppress-change-p panel) t)
        (unwind-protect
             (progn
               (setf (ui-value inp) str)
               (if select-all
                   (progn
                     (ui-text-set-caret inp 0 nil)
                     (ui-text-set-caret inp (length str) t))
                   (ui-text-set-caret inp (length str) nil)))
          (setf (tree-ops-suppress-change-p panel) nil))))))

(defun %tree-ops-prefill-inputs (app panel)
  "Pre-fill Name / CWD inputs cleanly for the current mode and selected target."
  (case (tree-ops-dialog-mode panel)
    (:create
     (%tree-ops-set-input-text app :side2-ops-cwd
                               (%default-cwd-for-target (tree-ops-dialog-pane panel)
                                                        (tree-ops-dialog-space panel))))
    (:rename
     (%tree-ops-set-input-text app :side2-ops-name (%tree-ops-selected-name panel) :select-all t))
    (otherwise nil)))

;;; ---------------------------------------------------------------------------
;;; 3. Live ASCII Tree Preview Generator (cached; 0 B on idle render)
;;; ---------------------------------------------------------------------------

(defun %append-capped-context-rows (items limit formatter &optional (role :fg))
  "Format up to LIMIT context items with ASCII `|-- ` prefixes, summarizing overflow."
  (let ((rows nil)
        (total (length items)))
    (loop for item in items
          for idx from 0
          while (< idx limit)
          do (push (cons (funcall formatter item) role) rows))
    (when (> total limit)
      (push (cons (format nil "|-- ... (+~D more)" (- total limit)) :muted) rows))
    (nreverse rows)))

(defun %build-tree-ops-preview-rows (panel name-text)
  "Build the cached list of (ASCII-LINE . COLOR-ROLE) rows showing the exact
Host -> Space -> Tab -> Shells slice affected by PANEL's current mode, kind,
hierarchy pickers, and NAME-TEXT."
  (let* ((ep (tree-ops-dialog-endpoint panel))
         (daemon (tree-ops-dialog-daemon panel))
         (mode (tree-ops-dialog-mode panel))
         (kind (tree-ops-dialog-kind panel))
         (tpl (tree-ops-dialog-template panel))
         (place (tree-ops-dialog-place-mode panel))
         (sp (tree-ops-dialog-space panel))
         (tb (tree-ops-dialog-tab panel))
         (pane (tree-ops-dialog-pane panel))
         (term (tree-ops-dialog-terminal panel))
         (trimmed (%trim-ws (or name-text ""))))
    (unless (and ep daemon (side2-daemon-live-p daemon))
      (return-from %build-tree-ops-preview-rows
        (list (cons "Host: (no live side2d host)" :muted))))
    (let ((host-line (cons (format nil "Host: ~A" (%endpoint-display-name ep)) :muted))
          (rows nil))
      (ecase mode
        (:create
         (ecase kind
           (:space
            (let* ((spaces (side2-daemon-spaces daemon))
                   (new-name (if (plusp (length trimmed)) trimmed "<new space>"))
                   (tab-name (if (string= tpl "shell") "shell" tpl)))
              (setf rows
                    (append (list host-line)
                            (%append-capped-context-rows
                             spaces 3 (lambda (s) (format nil "|-- Space: ~A" (side2-space-name s))))
                            (list (cons (format nil "`-- [+ Space: ~A]" new-name) :ok)
                                  (cons (format nil "    `-- [+ Tab: ~A (~A)]" tab-name tpl) :ok))))))
           (:tab
            (if (null sp)
                (setf rows (list host-line (cons "`-- (create a Space on this host first)" :warn)))
                (let* ((tabs (side2-space-tabs sp))
                       (new-tab (if (plusp (length trimmed)) trimmed tpl)))
                  (setf rows
                        (append (list host-line
                                      (cons (format nil "`-- Space: ~A" (side2-space-name sp)) :fg))
                                (loop for t0 in tabs
                                      for i from 0
                                      while (< i 3)
                                      collect (cons (format nil "    |-- Tab: ~A" (side2-tab-title t0)) :fg))
                                (when (> (length tabs) 3)
                                  (list (cons (format nil "    |-- ... (+~D more)" (- (length tabs) 3)) :muted)))
                                (list (cons (format nil "    `-- [+ Tab: ~A (~A)]" new-tab tpl) :ok)))))))
           (:shell
            (cond
              ((null sp)
               (setf rows (list host-line (cons "`-- (create a Space on this host first)" :warn))))
              ((and (eq place :current-tab) tb (side2-object-current-p tb))
               (let* ((panes (side2-tab-panes tb))
                      (new-sh (if (plusp (length trimmed)) trimmed tpl)))
                 (setf rows
                       (append (list host-line
                                     (cons (format nil "`-- Space: ~A" (side2-space-name sp)) :fg)
                                     (cons (format nil "    `-- Tab: ~A" (side2-tab-title tb)) :fg))
                               (loop for p0 in panes
                                     for i from 0
                                     while (< i 3)
                                     collect (cons (format nil "        |-- Shell: ~A" (%tree-ops-pane-label p0)) :fg))
                               (when (> (length panes) 3)
                                 (list (cons (format nil "        |-- ... (+~D more)" (- (length panes) 3)) :muted)))
                               (list (cons (format nil "        `-- [+ ~A (~A)]" new-sh tpl) :ok))))))
              (t
               (let* ((tabs (side2-space-tabs sp))
                      (new-tab (if (plusp (length trimmed)) trimmed tpl))
                      (new-sh (if (plusp (length trimmed)) trimmed tpl)))
                 (setf rows
                       (append (list host-line
                                     (cons (format nil "`-- Space: ~A" (side2-space-name sp)) :fg))
                               (loop for t0 in tabs
                                     for i from 0
                                     while (< i 2)
                                     collect (cons (format nil "    |-- Tab: ~A" (side2-tab-title t0)) :fg))
                               (when (> (length tabs) 2)
                                 (list (cons (format nil "    |-- ... (+~D more)" (- (length tabs) 2)) :muted)))
                               (list (cons (format nil "    `-- [+ New Tab: ~A]" new-tab) :ok)
                                     (cons (format nil "        `-- [+ ~A (~A)]" new-sh tpl) :ok))))))))))
        (:rename
         (let ((new-lbl (if (plusp (length trimmed)) trimmed "<new name>")))
           (ecase kind
             (:space
              (if (null sp)
                  (setf rows (list host-line (cons "`-- (no Space selected)" :muted)))
                  (let ((nt (length (side2-space-tabs sp))))
                    (setf rows
                          (list host-line
                                (cons (format nil "`-- [~~ Space: ~A -> ~A]"
                                              (side2-space-name sp) new-lbl) :warn)
                                (cons (format nil "    `-- (~D tab~:P)" nt) :muted))))))
             (:tab
              (if (null tb)
                  (setf rows (list host-line (cons "`-- (no Tab selected)" :muted)))
                  (let ((np (length (side2-tab-panes tb))))
                    (setf rows
                          (list host-line
                                (cons (format nil "`-- Space: ~A" (if sp (side2-space-name sp) "?")) :fg)
                                (cons (format nil "    `-- [~~ Tab: ~A -> ~A]"
                                              (side2-tab-title tb) new-lbl) :warn)
                                (cons (format nil "        `-- (~D shell~:P)" np) :muted))))))
             (:shell
              (let ((old-lbl (cond (term (or (side2-terminal-custom-name term) (terminal-name term)))
                                   (pane (%tree-ops-pane-label pane))
                                   (t nil))))
                (cond
                  ((null old-lbl)
                   (setf rows (list host-line (cons "`-- (no Shell selected)" :muted))))
                  ((and sp tb (side2-object-current-p tb))
                   (let* ((panes (side2-tab-panes tb))
                          (count (length panes)))
                     (setf rows
                           (append
                            (list host-line
                                  (cons (format nil "`-- Space: ~A" (side2-space-name sp)) :fg)
                                  (cons (format nil "    `-- Tab: ~A" (side2-tab-title tb)) :fg))
                            (loop for p0 in panes
                                  for idx from 0
                                  for last-p = (= idx (1- count))
                                  for branch = (if last-p "        `-- " "        |-- ")
                                  for hit-p = (or (and pane (eq p0 pane))
                                                  (and term (eq term (side2-pane-terminal p0))))
                                  when (or (< idx 4) hit-p)
                                    collect (if hit-p
                                                (cons (format nil "~A[~~ ~A -> ~A]" branch old-lbl new-lbl) :warn)
                                                (cons (format nil "~AShell: ~A" branch (%tree-ops-pane-label p0)) :fg)))))))
                  (t
                   (setf rows
                         (list host-line
                               (cons (format nil "`-- [~~ ~A -> ~A]" old-lbl new-lbl) :warn))))))))))
        (:delete
         (ecase kind
           (:space
            (if (null sp)
                (setf rows (list host-line (cons "`-- (no Space selected)" :muted)))
                (let* ((tabs (side2-space-tabs sp))
                       (nt (length tabs))
                       (ns (loop for t0 in tabs sum (length (side2-tab-panes t0)))))
                  (setf rows
                        (append
                         (list host-line
                               (cons (format nil "`-- [- Space: ~A] (~D tab~:P, ~D shell~:P)"
                                             (side2-space-name sp) nt ns)
                                     :err))
                         (loop for t0 in tabs
                               for idx from 0
                               while (< idx 3)
                               for last-p = (and (= idx (1- (min nt 3))) (<= nt 3))
                               for branch = (if last-p "    `-- " "    |-- ")
                               collect (cons (format nil "~A[- Tab: ~A (~D shell~:P)]"
                                                     branch (side2-tab-title t0)
                                                     (length (side2-tab-panes t0)))
                                             :err))
                         (when (> nt 3)
                           (list (cons (format nil "    `-- [- ... (+~D more tab~:P)]" (- nt 3)) :err))))))))
           (:tab
            (if (null tb)
                (setf rows (list host-line (cons "`-- (no Tab selected)" :muted)))
                (let* ((panes (side2-tab-panes tb))
                       (np (length panes)))
                  (setf rows
                        (append
                         (list host-line
                               (cons (format nil "`-- Space: ~A" (if sp (side2-space-name sp) "?")) :fg)
                               (cons (format nil "    `-- [- Tab: ~A] (~D shell~:P)"
                                             (side2-tab-title tb) np)
                                     :err))
                         (loop for p0 in panes
                               for idx from 0
                               while (< idx 3)
                               for last-p = (and (= idx (1- (min np 3))) (<= np 3))
                               for branch = (if last-p "        `-- " "        |-- ")
                               collect (cons (format nil "~A[- Shell: ~A]" branch (%tree-ops-pane-label p0))
                                             :err))
                         (when (> np 3)
                           (list (cons (format nil "        `-- [- ... (+~D more shell~:P)]" (- np 3)) :err))))))))
           (:shell
            (let ((lbl (cond (term (terminal-name term))
                             (pane (%tree-ops-pane-label pane))
                             (t nil))))
              (cond
                ((null lbl)
                 (setf rows (list host-line (cons "`-- (no Shell selected)" :muted))))
                ((and sp tb (side2-object-current-p tb))
                 (let* ((panes (side2-tab-panes tb))
                        (count (length panes))
                        (sole-p (and (= count 1)
                                     (or (and pane (eq pane (first panes)))
                                         (and term (eq term (side2-pane-terminal (first panes))))))))
                   (setf rows
                         (append
                          (list host-line
                                (cons (format nil "`-- Space: ~A" (side2-space-name sp)) :fg)
                                (cons (format nil "    `-- Tab: ~A~A"
                                              (side2-tab-title tb)
                                              (if sole-p " (tab closes with last shell)" ""))
                                      (if sole-p :warn :fg)))
                          (loop for p0 in panes
                                for idx from 0
                                for last-p = (= idx (1- count))
                                for branch = (if last-p "        `-- " "        |-- ")
                                for hit-p = (or (and pane (eq p0 pane))
                                                (and term (eq term (side2-pane-terminal p0))))
                                when (or (< idx 4) hit-p)
                                  collect (if hit-p
                                              (cons (format nil "~A[- ~A]" branch lbl) :err)
                                              (cons (format nil "~AShell: ~A" branch (%tree-ops-pane-label p0)) :fg)))))))
                (t
                 (setf rows
                       (list host-line
                             (cons (format nil "`-- [- ~A]" lbl) :err))))))))))
      rows)))

(defun %tree-ops-sync-preview (app panel)
  "Rebuild the cached Live ASCII Tree Preview rows only when dialog state/inputs change."
  (let ((preview (widget app :side2-ops-preview))
        (name-in (widget app :side2-ops-name)))
    (when (and panel preview)
      (let* ((name-val (if name-in (ui-value name-in) ""))
             (daemon (tree-ops-dialog-daemon panel))
             (rev (and daemon (side2-daemon-workspace-rev daemon)))
             (key (list (tree-ops-dialog-mode panel)
                        (tree-ops-dialog-kind panel)
                        (tree-ops-dialog-place-mode panel)
                        (tree-ops-dialog-template panel)
                        (tree-ops-dialog-endpoint panel)
                        daemon rev
                        (tree-ops-dialog-space panel)
                        (tree-ops-dialog-tab panel)
                        (tree-ops-dialog-pane panel)
                        (tree-ops-dialog-terminal panel)
                        name-val)))
        (unless (equal key (tree-ops-preview-key panel))
          (setf (tree-ops-preview-key panel) key
                (preview-rows preview) (%build-tree-ops-preview-rows panel name-val))
          (ui-invalidate preview :layout t)))
      (preview-rows preview))))

(defun side2-tree-ops-preview-lines (target)
  "Return the cached Live ASCII Tree Preview rows as a list of (STRING . COLOR-ROLE)
for TARGET's Side2 Tree Ops modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (preview (and app (widget app :side2-ops-preview))))
    (when (and panel preview)
      (%tree-ops-sync-preview app panel)
      (preview-rows preview))))

;;; ---------------------------------------------------------------------------
;;; 4. Unified Modal Refresh & Widget Construction
;;; ---------------------------------------------------------------------------

(defun %format-cycler-label (name idx total empty-label)
  (if (and name (plusp total))
      (if (> total 1)
          (format nil "~A (~D/~D) [v]" (display-text name 24) (1+ idx) total)
          (format nil "~A (1/1)" (display-text name 26)))
      empty-label))

(defun %refresh-tree-ops-dialog-ui (app &optional error-text)
  (let ((panel (widget app :side2-tree-ops-dialog)))
    (when (and panel (ui-visible-p panel))
      (let* ((mode (tree-ops-dialog-mode panel))
             (kind (tree-ops-dialog-kind panel))
             (tpl (tree-ops-dialog-template panel))
             (place (tree-ops-dialog-place-mode panel))
             (eps (%live-side2-endpoints))
             (ep (tree-ops-dialog-endpoint panel))
             (daemon (tree-ops-dialog-daemon panel))
             (current (%add-dialog-current-p panel))
             (spaces (if (and daemon (side2-daemon-live-p daemon)) (side2-daemon-spaces daemon) nil))
             (sp (and (tree-ops-dialog-space panel)
                      (%delete-target-alive-p (tree-ops-dialog-space panel))
                      (tree-ops-dialog-space panel)))
             (tabs (if sp (side2-space-tabs sp) nil))
             (tb (and (tree-ops-dialog-tab panel)
                      (%delete-target-alive-p (tree-ops-dialog-tab panel))
                      (tree-ops-dialog-tab panel)))
             (shells (%panel-shell-candidates panel))
             (pane (and (tree-ops-dialog-pane panel)
                        (%delete-target-alive-p (tree-ops-dialog-pane panel))
                        (tree-ops-dialog-pane panel)))
             (term (and (tree-ops-dialog-terminal panel)
                        (%delete-target-alive-p (tree-ops-dialog-terminal panel))
                        (tree-ops-dialog-terminal panel)))
             (idle (not (tree-ops-dialog-busy-p panel)))
             (can-append (and tb (side2-object-current-p tb)
                              (or (side2-cl-endpoint-p ep)
                                  (and (side2-tab-editable-p tb)
                                       (< (length (side2-tab-nodes tb)) 64)))))
             (del-avail (side2-delete-available-p))
             (receipt (and (tree-ops-dialog-terminal panel)
                           (generix.side2::%terminal-delete-status (tree-ops-dialog-terminal panel))))
             (shell-del-ok (and idle current
                                (cond (term (and del-avail (not receipt)))
                                      (pane (side2-layout-available-p))
                                      (t nil))))
             (tab-del-ok (and idle current tb (side2-layout-available-p)))
             (space-del-ok (and idle current sp del-avail)))
        ;; Danger accent bar when in DELETE mode
        (setf (dialog-panel-danger-p panel) (eq mode :delete))
        ;; Header title & badge
        (let ((title (widget app :side2-ops-title))
              (badge (widget app :side2-ops-badge)))
          (when title
            (set-text title
                      (ecase mode
                        (:create "CREATE SPACE / TAB / SHELL")
                        (:rename "RENAME SPACE / TAB / SHELL")
                        (:delete "DELETE SPACE / TAB / SHELL"))))
          (when badge
            (set-text badge
                      (display-text
                       (cond
                         ((null ep) "No connected side2d host")
                         ((eq kind :space)
                          (format nil "Host: ~A~@[ / ~A~]" (%endpoint-display-name ep)
                                  (and (not (eq mode :create)) sp (side2-space-name sp))))
                         ((eq kind :tab)
                          (format nil "Host: ~A~@[ / ~A~]~@[ / ~A~]"
                                  (%endpoint-display-name ep)
                                  (and sp (side2-space-name sp))
                                  (and (not (eq mode :create)) tb (side2-tab-title tb))))
                         (t
                          (format nil "Host: ~A~@[ / ~A~]~@[ / ~A~]"
                                  (%endpoint-display-name ep)
                                  (and sp (side2-space-name sp))
                                  (and tb (side2-tab-title tb)))))
                       64))))
        ;; Mode tabs: CREATE | RENAME | DELETE
        (%set-btn-selected (widget app :side2-ops-mode-create) (eq mode :create))
        (%set-btn-selected (widget app :side2-ops-mode-rename) (eq mode :rename))
        (%set-btn-selected (widget app :side2-ops-mode-delete) (eq mode :delete))
        (set-enabled (widget app :side2-ops-mode-create) idle)
        (set-enabled (widget app :side2-ops-mode-rename) idle)
        (set-enabled (widget app :side2-ops-mode-delete) idle)
        ;; Target kind buttons: SPACE | TAB | SHELL / AGENT
        (%set-btn-selected (widget app :side2-ops-kind-space) (eq kind :space))
        (%set-btn-selected (widget app :side2-ops-kind-tab) (eq kind :tab))
        (%set-btn-selected (widget app :side2-ops-kind-shell) (eq kind :shell))
        (set-enabled (widget app :side2-ops-kind-space)
                     (and idle (or (eq mode :create) (not (null sp)))))
        (set-enabled (widget app :side2-ops-kind-tab)
                     (and idle (if (eq mode :create) (not (null sp)) (not (null tb)))))
        (set-enabled (widget app :side2-ops-kind-shell)
                     (and idle (if (eq mode :create)
                                   (not (null sp))
                                   (or (not (null term)) (not (null pane))))))
        ;; Explicit hierarchy pickers (Host / Space / Tab / Shell)
        (let* ((host-row (widget app :side2-ops-host-row))
               (host-btn (widget app :side2-ops-host-btn))
               (space-lbl (widget app :side2-ops-space-lbl))
               (space-btn (widget app :side2-ops-space-btn))
               (tab-row (widget app :side2-ops-tab-row))
               (tab-lbl (widget app :side2-ops-tab-lbl))
               (tab-btn (widget app :side2-ops-tab-btn))
               (shell-lbl (widget app :side2-ops-shell-lbl))
               (shell-btn (widget app :side2-ops-shell-btn))
               (show-host (not (null eps)))
               (show-space (and show-host (not (and (eq mode :create) (eq kind :space)))))
               (show-tab (and show-host
                              (or (and (eq mode :create) (eq kind :shell) (eq place :current-tab))
                                  (and (member mode '(:rename :delete))
                                       (member kind '(:tab :shell))))))
               (show-shell (and show-host
                                (member mode '(:rename :delete))
                                (eq kind :shell))))
          (when host-row (setf (ui-visible-p host-row) show-host))
          (when host-btn
            (let ((idx (or (position ep eps :test #'eq) 0)))
              (set-text host-btn (%format-cycler-label (and ep (%endpoint-display-name ep))
                                                       idx (length eps) "(no live host)"))
              (set-enabled host-btn (and idle (> (length eps) 1)))))
          (when space-lbl (setf (ui-visible-p space-lbl) show-space))
          (when space-btn
            (setf (ui-visible-p space-btn) show-space)
            (let ((idx (or (position sp spaces :test #'eq) 0)))
              (set-text space-btn (%format-cycler-label (and sp (side2-space-name sp))
                                                        idx (length spaces) "(no spaces)"))
              (set-enabled space-btn (and idle (> (length spaces) 1)))))
          (when tab-row (setf (ui-visible-p tab-row) (or show-tab show-shell)))
          (when tab-lbl (setf (ui-visible-p tab-lbl) show-tab))
          (when tab-btn
            (setf (ui-visible-p tab-btn) show-tab)
            (let ((idx (or (position tb tabs :test #'eq) 0)))
              (set-text tab-btn (%format-cycler-label (and tb (side2-tab-title tb))
                                                      idx (length tabs) "(no tabs)"))
              (set-enabled tab-btn (and idle (> (length tabs) 1)))))
          (when shell-lbl (setf (ui-visible-p shell-lbl) show-shell))
          (when shell-btn
            (setf (ui-visible-p shell-btn) show-shell)
            (let* ((cur-shell (or pane term))
                   (idx (or (position cur-shell shells :test #'eq) 0)))
              (set-text shell-btn (%format-cycler-label (and cur-shell (%shell-entry-label cur-shell))
                                                        idx (length shells) "(no shells)"))
              (set-enabled shell-btn (and idle (> (length shells) 1))))))
        ;; Mode-specific rows: Place, Starter, Name/CWD, Delete warning
        (let ((place-row (widget app :side2-ops-place-row))
              (tpl-row (widget app :side2-ops-tpl-row))
              (inputs-row (widget app :side2-ops-inputs-row))
              (name-lbl (widget app :side2-ops-name-lbl))
              (cwd-lbl (widget app :side2-ops-cwd-lbl))
              (cwd-in (widget app :side2-ops-cwd))
              (warn-lbl (widget app :side2-delete-warning))
              (submit-btn (widget app :side2-ops-submit))
              (del-btn (widget app :side2-delete-confirm))
              (status-lbl (widget app :side2-ops-status)))
          ;; Placement row: CREATE + SHELL only
          (when place-row
            (setf (ui-visible-p place-row) (and (eq mode :create) (eq kind :shell))))
          (%set-btn-selected (widget app :side2-ops-place-current) (eq place :current-tab))
          (%set-btn-selected (widget app :side2-ops-place-new) (eq place :new-tab))
          (set-enabled (widget app :side2-ops-place-current) (and idle (not (null can-append))))
          (set-enabled (widget app :side2-ops-place-new) (and idle (not (null sp))))
          ;; Starter template row: CREATE mode only
          (when tpl-row
            (setf (ui-visible-p tpl-row) (eq mode :create)))
          (%set-btn-selected (widget app :side2-ops-tpl-shell) (string= tpl "shell"))
          (%set-btn-selected (widget app :side2-ops-tpl-claude) (string= tpl "claude"))
          (%set-btn-selected (widget app :side2-ops-tpl-codex) (string= tpl "codex"))
          (%set-btn-selected (widget app :side2-ops-tpl-agy) (string= tpl "agy"))
          ;; Inputs row: CREATE and RENAME modes
          (when inputs-row
            (setf (ui-visible-p inputs-row) (member mode '(:create :rename))))
          (when name-lbl
            (set-text name-lbl
                      (ecase mode
                        (:create (case kind (:space "Space:") (:tab "Tab:") (otherwise "Name:")))
                        (:rename (case kind (:space "New Space:") (:tab "New Tab:") (otherwise "New Name:")))
                        (:delete "Name:"))))
          (let ((show-cwd (and (eq mode :create) (member kind '(:space :shell)))))
            (when cwd-lbl (setf (ui-visible-p cwd-lbl) show-cwd))
            (when cwd-in (setf (ui-visible-p cwd-in) show-cwd)))
          ;; Delete warning summary: DELETE mode only
          (when warn-lbl
            (setf (ui-visible-p warn-lbl) (eq mode :delete))
            (when (eq mode :delete)
              (let ((host (%endpoint-display-name ep)))
                (set-text warn-lbl
                          (cond
                            ((and (eq kind :shell) receipt)
                             (format nil "Shell #~D. ~A"
                                     (side2-object-id (tree-ops-dialog-terminal panel))
                                     (display-text receipt 160)))
                            ((and (eq kind :shell) term)
                             (let* ((p (side2-terminal-pane term))
                                    (ptab (and p (side2-pane-tab p)))
                                    (psp (and ptab (side2-tab-space ptab)))
                                    (state-label (cond ((side2-terminal-alive-p term) "alive")
                                                       ((eq (side2-terminal-lifecycle term) :detached) "no PTY")
                                                       (t "exited"))))
                               (format nil "Confirm permanent deletion: close Shell '~A' (session #~D, ~A)~@[ in ~A~] on ~A via TerminalClose? ~:[Remove its detached pane (last pane closes tab).~;Request SIGHUP~:[.~;, then remove its pane (last pane closes tab).~]~]"
                                       (terminal-name term)
                                       (side2-object-id term)
                                       state-label
                                       (when psp (format nil "'~A / ~A'" (side2-space-name psp) (side2-tab-title ptab)))
                                       host
                                       (or (side2-terminal-alive-p term)
                                           (not (eq (side2-terminal-lifecycle term) :detached)))
                                       (not (null p)))))
                            ((and (eq kind :shell) pane)
                             (let* ((ptab (side2-pane-tab pane))
                                    (psp (and ptab (side2-tab-space ptab))))
                               (format nil "Confirm permanent deletion: remove Pane '~A'~@[ in '~A / ~A'~] on ~A? Removing the last pane closes its tab."
                                       (%tree-ops-pane-label pane)
                                       (and psp (side2-space-name psp))
                                       (and ptab (side2-tab-title ptab))
                                       host)))
                            ((and (eq kind :tab) tb)
                             (let ((psp (side2-tab-space tb))
                                   (np (length (side2-tab-panes tb))))
                               (format nil "Confirm permanent deletion: close Tab '~A' (~D shell~:P)~@[ in Space '~A'~] on ~A via TabClose? This removes the tab from the workspace."
                                       (side2-tab-title tb) np
                                       (and psp (side2-space-name psp))
                                       host)))
                            ((and (eq kind :space) sp)
                             (let ((nt (length (side2-space-tabs sp))))
                               (format nil "Confirm permanent deletion: delete Space '~A' (~D tab~:P) on ~A via SpaceDelete? The Space and ALL of its tabs will be permanently removed."
                                       (side2-space-name sp) nt host)))
                            ((not del-avail)
                             "The daemon does not support deleting workspaces.")
                            (t "Select a Shell, Tab, or Space to delete."))))))
          ;; Sync cached Live ASCII Tree Preview
          (%tree-ops-sync-preview app panel)
          ;; Footer action buttons & status line
          (let ((can-create (and idle current
                                 (or (not (eq kind :shell)) (not (eq place :current-tab)) can-append)
                                 (or (eq kind :space) (not (null sp)))))
                (can-rename (and idle current
                                 (case kind
                                   (:space (not (null sp)))
                                   (:tab (and tb (side2-tab-editable-p tb)))
                                   (:shell (or (not (null term)) (not (null pane)))))))
                (can-delete (case kind
                              (:shell shell-del-ok)
                              (:tab tab-del-ok)
                              (:space space-del-ok))))
            (when submit-btn
              (setf (ui-visible-p submit-btn) (member mode '(:create :rename)))
              (set-text submit-btn (if (eq mode :rename) "RENAME" "CREATE"))
              (set-enabled submit-btn (if (eq mode :rename) can-rename can-create)))
            (when del-btn
              (setf (ui-visible-p del-btn) (eq mode :delete))
              (set-enabled del-btn (not (null can-delete))))
            (when status-lbl
              (set-text status-lbl
                        (display-text
                         (cond
                           ((and (stringp error-text) (plusp (length error-text))) error-text)
                           ((not idle)
                            (ecase mode
                              (:create "Creating on side2d...")
                              (:rename "Renaming on side2d...")
                              (:delete "Deleting on side2d...")))
                           ((not current) "Workspace changed. Reopen dialog to verify the target.")
                           ((null ep) "Connect to a side2d host first.")
                           ((eq mode :create)
                            (cond
                              ((eq kind :space)
                               (format nil "Creates Space + starter ~A tab via SpaceCreate / TabCreate" tpl))
                              ((eq kind :tab)
                               (if sp
                                   (format nil "Creates ~A tab in '~A' via TabCreate" tpl (side2-space-name sp))
                                   "Create a Space first before adding a Tab."))
                              ((and (eq kind :shell) (eq place :current-tab) can-append)
                               (format nil "Appends ~A shell to tab '~A' via AddShell" tpl (side2-tab-title tb)))
                              (sp
                               (format nil "Creates ~A tab in '~A' via TabCreate" tpl (side2-space-name sp)))
                              (t "Create a Space first.")))
                           ((eq mode :rename)
                            (if can-rename
                                "Edit name and press Enter or RENAME."
                                "Select a live Space, Tab, or Shell to rename."))
                           (t
                            (cond
                              ((and (eq kind :shell) receipt)
                               "Dismiss and RESNAPSHOT before checking the pane.")
                              (can-delete "Press CONFIRM DELETE to proceed, or CANCEL / Esc to abort.")
                              (t "Nothing selected to delete."))))
                         86)))))
        (ui-invalidate panel :layout t)))))

(defun build-side2-tree-ops-dialog (app)
  "Build the hidden unified Create / Rename / Delete modal with Live ASCII Tree Preview."
  (let* ((panel (control app 'side2-tree-ops-dialog-panel :side2-tree-ops-dialog
                         :danger-p nil
                         :on-escape (lambda () (side2-close-tree-ops-dialog app))))
         (header (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (control app 'ui-label :side2-ops-title
                                           :text "CREATE SPACE / TAB / SHELL" :font :ui-bold)
                                  (control app 'ui-badge :side2-ops-badge :weight 1)
                                  (control app 'ui-button :side2-ops-close :label "x" :font :ui-small
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-close-tree-ops-dialog app))))))
         (mode-kind-row
           (make-instance
            'ui-hstack :padding 0 :gap 6
            :children
            (list (make-instance 'ui-label :text "Mode:" :font :ui-small)
                  (control app 'ui-button :side2-ops-mode-create :label "CREATE" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-mode app :create)))
                  (control app 'ui-button :side2-ops-mode-rename :label "RENAME" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-mode app :rename)))
                  (control app 'ui-button :side2-ops-mode-delete :label "DELETE" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-mode app :delete)))
                  (make-instance 'ui-label :text "|" :font :ui-small :color-role :muted)
                  (make-instance 'ui-label :text "Target:" :font :ui-small)
                  (control app 'ui-button :side2-ops-kind-space :label "SPACE" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-kind app :space)))
                  (control app 'ui-button :side2-ops-kind-tab :label "TAB" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-kind app :tab)))
                  (control app 'ui-button :side2-ops-kind-shell :label "SHELL / AGENT" :font :ui-small
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-set-kind app :shell))))))
         (host-space-row
           (control app 'ui-hstack :side2-ops-host-row :padding 0 :gap 6
                    :children (list (make-instance 'ui-label :text "Host:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-host-btn
                                             :label "local (1/1)" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-cycle-host app)))
                                    (control app 'ui-label :side2-ops-space-lbl :text "Space:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-space-btn
                                             :label "(no spaces)" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-cycle-space app))))))
         (tab-shell-row
           (control app 'ui-hstack :side2-ops-tab-row :padding 0 :gap 6
                    :children (list (control app 'ui-label :side2-ops-tab-lbl :text "Tab:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-tab-btn
                                             :label "(no tabs)" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-cycle-tab app)))
                                    (control app 'ui-label :side2-ops-shell-lbl :text "Shell:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-shell-btn
                                             :label "(no shells)" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-cycle-shell app))))))
         (place-row
           (control app 'ui-hstack :side2-ops-place-row :padding 0 :gap 4
                    :children (list (make-instance 'ui-label :text "Place:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-place-current
                                             :label "CURRENT TAB" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-place-mode app :current-tab)))
                                    (control app 'ui-button :side2-ops-place-new
                                             :label "NEW TAB" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-place-mode app :new-tab))))))
         (tpl-row
           (control app 'ui-hstack :side2-ops-tpl-row :padding 0 :gap 4
                    :children (list (make-instance 'ui-label :text "Starter:" :font :ui-small)
                                    (control app 'ui-button :side2-ops-tpl-shell :label "shell" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-template app "shell")))
                                    (control app 'ui-button :side2-ops-tpl-claude :label "claude" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-template app "claude")))
                                    (control app 'ui-button :side2-ops-tpl-codex :label "codex" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-template app "codex")))
                                    (control app 'ui-button :side2-ops-tpl-agy :label "agy" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-set-template app "agy"))))))
         (inputs-row
           (control app 'ui-hstack :side2-ops-inputs-row :padding 0 :gap 6
                    :children (list (control app 'ui-label :side2-ops-name-lbl :text "Name:" :font :ui-small)
                                    (control app 'side2-dialog-input :side2-ops-name :weight 1
                                             :on-change (lambda (n val)
                                                          (declare (ignore n val))
                                                          (unless (tree-ops-suppress-change-p panel)
                                                            (%tree-ops-sync-preview app panel)))
                                             :on-cancel (lambda () (side2-close-tree-ops-dialog app))
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-commit app)))
                                    (control app 'ui-label :side2-ops-cwd-lbl :text "CWD:" :font :ui-small)
                                    (control app 'side2-dialog-input :side2-ops-cwd :weight 1
                                             :on-cancel (lambda () (side2-close-tree-ops-dialog app))
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-tree-ops-commit app))))))
         (warn (control app 'ui-wrapped-label :side2-delete-warning :text "" :visible-p nil))
         (preview (control app 'side2-tree-preview-widget :side2-ops-preview))
         (cancel-btn (control app 'ui-button :side2-ops-cancel :label "CANCEL"
                              :action (lambda (n) (declare (ignore n))
                                        (side2-close-tree-ops-dialog app))))
         (submit-btn (control app 'ui-button :side2-ops-submit :label "CREATE" :primary t
                              :action (lambda (n) (declare (ignore n))
                                        (side2-tree-ops-commit app))))
         (del-btn (control app 'ui-button :side2-delete-confirm :label "CONFIRM DELETE" :primary t
                           :visible-p nil
                           :action (lambda (n) (declare (ignore n))
                                     (side2-tree-ops-commit app))))
         (footer (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (control app 'ui-label :side2-ops-status :text "" :font :ui-small
                                           :color-role :muted :shrink-p t :weight 1)
                                  submit-btn
                                  del-btn
                                  cancel-btn))))
    ;; Register compatibility widget aliases so existing tests and callers find the unified controls.
    (setf (gethash :side2-add-dialog (widgets app)) panel
          (gethash :side2-delete-dialog (widgets app)) panel
          (gethash :side2-add-name (widgets app)) (widget app :side2-ops-name)
          (gethash :side2-add-cwd (widgets app)) (widget app :side2-ops-cwd)
          (gethash :side2-add-submit (widgets app)) submit-btn
          (gethash :side2-delete-cancel (widgets app)) cancel-btn)
    (ui-rebuild-children
     panel
     (list header mode-kind-row host-space-row tab-shell-row
           place-row tpl-row inputs-row warn preview footer))
    panel))

;;; ---------------------------------------------------------------------------
;;; 5. Unified Modal Public Operations (Open / Close / Pickers / Commit)
;;; ---------------------------------------------------------------------------

(defun %default-kind-for-mode (mode lt space tab term)
  (case mode
    (:create (if space :shell :space))
    ((:rename :delete)
     (typecase lt
       (side2-space :space)
       (side2-tab :tab)
       (otherwise (cond (term :shell) (tab :tab) (space :space) (t :shell)))))
    (otherwise :shell)))

(defun %tree-ops-focus-widget (app mode)
  (if (eq mode :delete)
      (widget app :side2-ops-cancel)
      (widget app :side2-ops-name)))

(defun side2-open-tree-ops-dialog (target &key mode kind template host space tab pane terminal)
  "Open the unified Side2 Create / Rename / Delete modal with Live ASCII Tree Preview.
MODE is :CREATE, :RENAME, or :DELETE (defaults to current mode or :CREATE).
KIND is :SPACE, :TAB, or :SHELL. Explicit HOST/SPACE/TAB/PANE/TERMINAL override context."
  (let ((app (%resolve-mc-app target)))
    (when app
      (ensure-side2-dialogs app)
      (let ((panel (widget app :side2-tree-ops-dialog)))
        (when panel
          (%close-other-side2-overlays app :except :tree-ops)
          (multiple-value-bind (ctx-ep _daemon ctx-space ctx-tab ctx-pane ctx-term)
              (%resolve-context-for-app app)
            (declare (ignore _daemon))
            (let* ((explicit-ep (or (and (typep host 'side2-endpoint) host)
                                    (and (stringp host) (side2-find-endpoint host))
                                    (%object-endpoint space)
                                    (%object-endpoint tab)
                                    (%object-endpoint pane)
                                    (%object-endpoint terminal)))
                   (chosen-ep (or explicit-ep ctx-ep))
                   (same-host-p (and chosen-ep (eq chosen-ep ctx-ep)))
                   (chosen-space (or space (and tab (side2-tab-space tab))
                                     (and pane (side2-pane-tab pane) (side2-tab-space (side2-pane-tab pane)))
                                     (and same-host-p ctx-space)))
                   (chosen-tab (or tab (and pane (side2-pane-tab pane))
                                   (and same-host-p ctx-tab)))
                   (chosen-pane (or pane (and terminal (side2-terminal-pane terminal))
                                    (and same-host-p ctx-pane)))
                   (chosen-term (or terminal (and chosen-pane (side2-pane-terminal chosen-pane))
                                    (and same-host-p ctx-term)))
                   (chosen-mode (if (member mode '(:create :rename :delete))
                                    mode
                                    (or (tree-ops-dialog-mode panel) :create)))
                   (chosen-kind (if (member kind '(:space :tab :shell))
                                    kind
                                    (%default-kind-for-mode chosen-mode (layout-target app)
                                                            chosen-space chosen-tab chosen-term)))
                   (chosen-tpl (if (and (stringp template)
                                        (member (string-downcase template) *side2-starter-templates*
                                                :test #'string=))
                                   (string-downcase template)
                                   "shell")))
              (setf (tree-ops-dialog-mode panel) chosen-mode
                    (tree-ops-dialog-kind panel) chosen-kind
                    (tree-ops-dialog-template panel) chosen-tpl
                    (tree-ops-dialog-endpoint panel) chosen-ep
                    (tree-ops-dialog-space panel) chosen-space
                    (tree-ops-dialog-tab panel) chosen-tab
                    (tree-ops-dialog-pane panel) chosen-pane
                    (tree-ops-dialog-terminal panel) chosen-term
                    (tree-ops-dialog-busy-p panel) nil
                    (tree-ops-preview-key panel) nil
                    (ui-visible-p panel) t)
              (%add-dialog-sync-host-targets panel)
              (setf (tree-ops-dialog-place-mode panel)
                    (if (tree-ops-dialog-tab panel) :current-tab :new-tab))
              (if (eq chosen-mode :create)
                  (progn
                    (%tree-ops-set-input-text app :side2-ops-name "")
                    (%tree-ops-prefill-inputs app panel))
                  (%tree-ops-prefill-inputs app panel))
              (%refresh-tree-ops-dialog-ui app)
              ;; Focus CANCEL by default in :DELETE mode for safety; Name input in :CREATE/:RENAME.
              (%dialog-root-repair app (%tree-ops-focus-widget app chosen-mode))
              panel)))))))

(defun side2-close-tree-ops-dialog (target)
  "Close the unified Side2 Create / Rename / Delete modal without sending any RPC."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((panel (widget app :side2-tree-ops-dialog)))
        (when (and panel (ui-visible-p panel))
          (setf (tree-ops-dialog-busy-p panel) nil
                (ui-visible-p panel) nil)
          (%dialog-root-repair app)
          t)))))

(defun side2-tree-ops-set-mode (target mode)
  "Switch the unified Tree Ops modal mode (:CREATE, :RENAME, or :DELETE)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog))))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) (member mode '(:create :rename :delete)))
      (setf (tree-ops-dialog-mode panel) mode
            (tree-ops-preview-key panel) nil)
      (when (eq mode :create)
        (%tree-ops-set-input-text app :side2-ops-name ""))
      (%tree-ops-prefill-inputs app panel)
      (%refresh-tree-ops-dialog-ui app)
      (%dialog-root-repair app (%tree-ops-focus-widget app mode))
      mode)))

(defun side2-tree-ops-set-kind (target kind)
  "Switch the unified Tree Ops modal target kind (:SPACE, :TAB, or :SHELL)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog))))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) (member kind '(:space :tab :shell)))
      (setf (tree-ops-dialog-kind panel) kind
            (tree-ops-preview-key panel) nil)
      (%tree-ops-prefill-inputs app panel)
      (%refresh-tree-ops-dialog-ui app)
      (%dialog-root-repair app (%tree-ops-focus-widget app (tree-ops-dialog-mode panel)))
      kind)))

(defun side2-tree-ops-set-template (target template)
  "Select the starter template (\"shell\", \"claude\", \"codex\", or \"agy\") in the modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (norm (cond ((symbolp template) (string-downcase (symbol-name template)))
                     ((stringp template) (string-downcase (%trim-ws template)))
                     (t "shell"))))
    (when (and panel (member norm *side2-starter-templates* :test #'string=))
      (setf (tree-ops-dialog-template panel) norm
            (tree-ops-preview-key panel) nil)
      (%refresh-tree-ops-dialog-ui app)
      (%dialog-root-repair app)
      norm)))

(defun side2-tree-ops-set-place-mode (target mode)
  "Select shell placement mode (:CURRENT-TAB or :NEW-TAB) in the modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog))))
    (when (and panel (member mode '(:current-tab :new-tab)))
      (setf (tree-ops-dialog-place-mode panel) mode
            (tree-ops-preview-key panel) nil)
      (%refresh-tree-ops-dialog-ui app)
      (%dialog-root-repair app)
      mode)))

(defun side2-tree-ops-cycle-host (target &optional endpoint)
  "Pick ENDPOINT (or cycle to the next live connected Host) in the Tree Ops modal,
cleanly updating Space, Tab, and Shell pickers to the chosen Host."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (eps (%live-side2-endpoints)))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) eps)
      (let ((next (cond
                    ((and (typep endpoint 'side2-endpoint) (member endpoint eps :test #'eq))
                     endpoint)
                    ((stringp endpoint)
                     (find endpoint eps :key #'endpoint-name :test #'string=))
                    (t
                     (let ((pos (position (tree-ops-dialog-endpoint panel) eps :test #'eq)))
                       (nth (if pos (mod (1+ pos) (length eps)) 0) eps))))))
        (when next
          (setf (tree-ops-dialog-endpoint panel) next
                (tree-ops-dialog-space panel) nil
                (tree-ops-dialog-tab panel) nil
                (tree-ops-dialog-pane panel) nil
                (tree-ops-dialog-terminal panel) nil
                (tree-ops-preview-key panel) nil)
          (%add-dialog-sync-host-targets panel)
          (setf (tree-ops-dialog-place-mode panel)
                (if (tree-ops-dialog-tab panel) :current-tab :new-tab))
          (%tree-ops-prefill-inputs app panel)
          (%refresh-tree-ops-dialog-ui app)
          (%dialog-root-repair app)
          next)))))

(defun side2-tree-ops-cycle-space (target &optional space)
  "Pick SPACE (or cycle to the next Space on the chosen Host) in the Tree Ops modal,
cleanly updating Tab and Shell pickers."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (daemon (and panel (tree-ops-dialog-daemon panel)))
         (spaces (and daemon (side2-daemon-live-p daemon) (side2-daemon-spaces daemon))))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) spaces)
      (let ((next (cond
                    ((and (typep space 'side2-space) (member space spaces :test #'eq)) space)
                    ((stringp space) (find space spaces :key #'side2-space-name :test #'string=))
                    (t (let ((pos (position (tree-ops-dialog-space panel) spaces :test #'eq)))
                         (nth (if pos (mod (1+ pos) (length spaces)) 0) spaces))))))
        (when next
          (setf (tree-ops-dialog-space panel) next
                (tree-ops-dialog-tab panel) nil
                (tree-ops-dialog-pane panel) nil
                (tree-ops-dialog-terminal panel) nil
                (tree-ops-preview-key panel) nil)
          (%add-dialog-sync-host-targets panel)
          (setf (tree-ops-dialog-place-mode panel)
                (if (tree-ops-dialog-tab panel) :current-tab :new-tab))
          (%tree-ops-prefill-inputs app panel)
          (%refresh-tree-ops-dialog-ui app)
          (%dialog-root-repair app)
          next)))))

(defun side2-tree-ops-cycle-tab (target &optional tab)
  "Pick TAB (or cycle to the next Tab in the chosen Space) in the Tree Ops modal,
cleanly updating the Shell picker."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (sp (and panel (tree-ops-dialog-space panel)))
         (tabs (and sp (side2-object-current-p sp) (side2-space-tabs sp))))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) tabs)
      (let ((next (cond
                    ((and (typep tab 'side2-tab) (member tab tabs :test #'eq)) tab)
                    ((stringp tab) (find tab tabs :key #'side2-tab-title :test #'string=))
                    (t (let ((pos (position (tree-ops-dialog-tab panel) tabs :test #'eq)))
                         (nth (if pos (mod (1+ pos) (length tabs)) 0) tabs))))))
        (when next
          (setf (tree-ops-dialog-tab panel) next
                (tree-ops-dialog-pane panel) nil
                (tree-ops-dialog-terminal panel) nil
                (tree-ops-preview-key panel) nil)
          (%add-dialog-sync-host-targets panel)
          (%tree-ops-prefill-inputs app panel)
          (%refresh-tree-ops-dialog-ui app)
          (%dialog-root-repair app)
          next)))))

(defun side2-tree-ops-cycle-shell (target &optional shell)
  "Pick SHELL (a SIDE2-PANE or SIDE2-TERMINAL, or cycle to the next Shell in the chosen Tab)
in the Tree Ops modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog)))
         (shells (and panel (%panel-shell-candidates panel))))
    (when (and panel (not (tree-ops-dialog-busy-p panel)) shells)
      (let* ((cur (or (tree-ops-dialog-pane panel) (tree-ops-dialog-terminal panel)))
             (next (cond
                     ((and (typep shell 'side2-pane) (member shell shells :test #'eq)) shell)
                     ((typep shell 'side2-terminal)
                      (or (find shell shells :key (lambda (s) (if (typep s 'side2-pane) (side2-pane-terminal s) s)) :test #'eq)
                          (find shell shells :test #'eq)))
                     (t (let ((pos (position cur shells :test #'eq)))
                          (nth (if pos (mod (1+ pos) (length shells)) 0) shells))))))
        (when next
          (typecase next
            (side2-pane
             (setf (tree-ops-dialog-pane panel) next
                   (tree-ops-dialog-terminal panel) (side2-pane-terminal next)))
            (side2-terminal
             (setf (tree-ops-dialog-pane panel) (side2-terminal-pane next)
                   (tree-ops-dialog-terminal panel) next)))
          (setf (tree-ops-preview-key panel) nil)
          (%tree-ops-prefill-inputs app panel)
          (%refresh-tree-ops-dialog-ui app)
          (%dialog-root-repair app)
          next)))))

(defun %focus-created-tab-terminal (app tab &optional custom-name)
  "Select TAB's active pane/terminal in APP, optionally renaming it via TerminalRename."
  (when (typep tab 'side2-tab)
    (let* ((pane (or (side2-tab-active-pane tab) (first (side2-tab-panes tab))))
           (term (and pane (side2-pane-terminal pane))))
      (setf (layout-target app) (or pane tab))
      (when term
        (when (and (stringp custom-name) (plusp (length custom-name))
                   (fboundp 'side2-rename-terminal))
          (funcall 'side2-rename-terminal term custom-name :sync-tab nil))
        (setf (term-choice app) term))
      (let ((tree (widget app :tree)))
        (when tree (setf (ui-value tree) (or pane tab))))
      (refresh app))))

(defun %tree-ops-commit-create (app panel)
  (unless (%add-dialog-current-p panel)
    (%refresh-tree-ops-dialog-ui app "Workspace changed. Reopen dialog to verify the target.")
    (return-from %tree-ops-commit-create nil))
  (let* ((ep (tree-ops-dialog-endpoint panel))
         (kind (tree-ops-dialog-kind panel))
         (tpl (tree-ops-dialog-template panel))
         (mode (tree-ops-dialog-place-mode panel))
         (sp (tree-ops-dialog-space panel))
         (tb (or (tree-ops-dialog-tab panel)
                 (and (tree-ops-dialog-pane panel) (side2-pane-tab (tree-ops-dialog-pane panel)))))
         (name-in (widget app :side2-ops-name))
         (cwd-in (widget app :side2-ops-cwd))
         (name (if name-in (%trim-ws (ui-value name-in)) ""))
         (cwd (if cwd-in (%trim-ws (ui-value cwd-in)) "")))
    (labels ((fail (msg)
               (setf (tree-ops-dialog-busy-p panel) nil)
               (%refresh-tree-ops-dialog-ui app msg)
               (%dialog-root-repair app)
               nil)
             (done (note-str)
               (setf (tree-ops-dialog-busy-p panel) nil
                     (ui-visible-p panel) nil
                     (layout-note app) note-str)
               (refresh app)
               (%dialog-root-repair app)
               t))
      (cond
        ((or (null ep) (null (endpoint-daemon ep))
             (not (side2-daemon-live-p (endpoint-daemon ep))))
         (fail "Selected host is not connected."))
        ((and (member kind '(:space :shell))
              (plusp (length cwd))
              (not (char= #\/ (char cwd 0))))
         (fail "CWD must be empty or an absolute path starting with /."))
        ((eq kind :space)
         (when (zerop (length name))
           (return-from %tree-ops-commit-create (fail "Enter a Space name.")))
         (setf (tree-ops-dialog-busy-p panel) t)
         (%refresh-tree-ops-dialog-ui app)
         (side2-create-space
          ep name :cwd cwd
          :continuation
          (lambda (new-space problem)
            (unless (closed-p app)
              (if (eq new-space :committed)
                  (done problem)
                  (if (not (typep new-space 'side2-space))
                      (fail (or problem "Could not create Space."))
                      (progn
                        (side2-select-space new-space)
                        (let ((tab-title (if (string= tpl "shell") "shell" tpl)))
                          (side2-create-tab
                           new-space :title tab-title :cwd cwd :template tpl
                           :continuation
                           (lambda (new-tab tab-prob)
                             (unless (closed-p app)
                               (if (typep new-tab 'side2-tab)
                                   (%focus-created-tab-terminal app new-tab)
                                   (setf (layout-target app) new-space))
                               (done (or tab-prob (format nil "Created Space ~A (~A)"
                                                          (side2-space-name new-space) tpl))))))))))))))
        ((eq kind :tab)
         (when (null sp)
           (return-from %tree-ops-commit-create (fail "Create a Space on this host first.")))
         (let ((tab-title (if (plusp (length name)) name tpl)))
           (setf (tree-ops-dialog-busy-p panel) t)
           (%refresh-tree-ops-dialog-ui app)
           (side2-create-tab
            sp :title tab-title :cwd (or (side2-space-cwd sp) "") :template tpl
            :continuation
            (lambda (new-tab problem)
              (unless (closed-p app)
                (if (not (typep new-tab 'side2-tab))
                    (if (eq new-tab :committed) (done problem) (fail (or problem "Could not create Tab.")))
                    (progn
                      (%focus-created-tab-terminal app new-tab)
                      (done (format nil "Created Tab ~A (~A)"
                                    (side2-tab-title new-tab) tpl)))))))))
        (t
         (when (null sp)
           (return-from %tree-ops-commit-create (fail "Create a Space on this host first.")))
         (let ((can-append (and (eq mode :current-tab)
                                tb (side2-object-current-p tb)
                                (or (side2-cl-endpoint-p ep)
                                    (side2-tab-editable-p tb)))))
           (when (and (eq mode :current-tab) (not can-append))
             (return-from %tree-ops-commit-create (fail "Current tab unavailable.")))
           (setf (tree-ops-dialog-busy-p panel) t)
           (%refresh-tree-ops-dialog-ui app)
           (if can-append
               (side2-add-shell
                tb :cwd cwd :template tpl
                :continuation
                (lambda (updated-tab problem)
                  (unless (closed-p app)
                    (if (not (typep updated-tab 'side2-tab))
                        (if (eq updated-tab :committed) (done problem) (fail (or problem "Could not add shell to tab.")))
                        (progn
                          (%focus-created-tab-terminal app updated-tab name)
                          (done (format nil "Added ~A shell in ~A"
                                        tpl (side2-tab-title updated-tab))))))))
               (let ((tab-title (if (plusp (length name)) name tpl)))
                 (side2-create-tab
                  sp :title tab-title :cwd cwd :template tpl
                  :continuation
                  (lambda (new-tab problem)
                    (unless (closed-p app)
                      (if (not (typep new-tab 'side2-tab))
                          (if (eq new-tab :committed) (done problem) (fail (or problem "Could not create terminal tab.")))
                          (progn
                            (%focus-created-tab-terminal app new-tab name)
                            (done (format nil "Added ~A tab in ~A"
                                          tpl (side2-space-name sp))))))))))))))))

(defun %tree-ops-commit-rename (app panel)
  (let* ((kind (tree-ops-dialog-kind panel))
         (obj (%tree-ops-selected-object panel))
         (name-in (widget app :side2-ops-name))
         (new-name (if name-in (%trim-ws (ui-value name-in)) "")))
    (labels ((fail (msg)
               (setf (tree-ops-dialog-busy-p panel) nil)
               (%refresh-tree-ops-dialog-ui app msg)
               (%dialog-root-repair app)
               nil)
             (done (note-str)
               (setf (tree-ops-dialog-busy-p panel) nil
                     (ui-visible-p panel) nil
                     (layout-note app) note-str)
               (refresh app)
               (%dialog-root-repair app)
               t))
      (unless (and obj (%delete-target-alive-p obj) (%add-dialog-current-p panel))
        (return-from %tree-ops-commit-rename
          (fail "Workspace changed. Reopen dialog to verify the target.")))
      (when (zerop (length new-name))
        (return-from %tree-ops-commit-rename
          (fail (case kind
                  (:space "Enter a Space name.")
                  (:tab "Enter a Tab title.")
                  (otherwise "Enter a Shell name.")))))
      (setf (tree-ops-dialog-busy-p panel) t)
      (%refresh-tree-ops-dialog-ui app)
      (ecase kind
        (:space
         (side2-rename-space
          obj new-name
          (lambda (result problem)
            (unless (closed-p app)
              (if result
                  (done (or problem (format nil "Renamed Space to ~A" new-name)))
                  (fail (or problem "Could not rename Space.")))))))
        (:tab
         (unless (side2-tab-editable-p obj)
           (return-from %tree-ops-commit-rename (fail "Tab layout cannot be edited.")))
         (side2-update-tab-layout
          obj (side2-tab-layout obj) :title new-name
          :continuation
          (lambda (result problem)
            (unless (closed-p app)
              (if result
                  (done (or problem (format nil "Renamed Tab to ~A" new-name)))
                  (fail (or problem "Could not rename Tab.")))))))
        (:shell
         (let ((term (typecase obj
                       (side2-terminal obj)
                       (side2-pane (side2-pane-terminal obj)))))
           (if term
               (let* ((daemon (side2-object-daemon term))
                      (async-p (and daemon (side2-terminal-rename-available-p daemon))))
                 (side2-rename-terminal
                  term new-name :sync-tab nil
                  :continuation
                  (lambda (result problem)
                    (unless (closed-p app)
                      (if result
                          (done (or problem (format nil "Renamed Shell to ~A" new-name)))
                          (fail (or problem "Could not rename Shell."))))))
                 (unless async-p
                   (done (format nil "Renamed Shell to ~A" new-name))))
               (fail "Selected pane has no terminal to rename."))))))))

(defun %tree-ops-commit-delete (app panel)
  (let ((kind (tree-ops-dialog-kind panel))
        (term (tree-ops-dialog-terminal panel))
        (pane (tree-ops-dialog-pane panel))
        (tab (tree-ops-dialog-tab panel))
        (sp (tree-ops-dialog-space panel)))
    (labels ((fail (msg)
               (setf (tree-ops-dialog-busy-p panel) nil)
               (%refresh-tree-ops-dialog-ui app msg)
               (%dialog-root-repair app)
               nil)
             (finish (next-target note-str)
               (setf (tree-ops-dialog-busy-p panel) nil
                     (ui-visible-p panel) nil
                     (layout-note app) note-str)
               (when next-target
                 (setf (layout-target app) next-target))
               (refresh app)
               (%dialog-root-repair app)
               t))
      (let ((object (ecase kind (:shell (or term pane)) (:tab tab) (:space sp))))
        (unless (and (%delete-target-alive-p object)
                     (eql (tree-ops-dialog-revision panel)
                          (side2-daemon-workspace-rev (side2-object-daemon object))))
          (return-from %tree-ops-commit-delete
            (fail "Workspace changed. Reopen Delete to verify the target."))))
      (ecase kind
        (:shell
         (cond
           (term
            (when (generix.side2::%terminal-delete-status term)
              (return-from %tree-ops-commit-delete (fail "Close already requested. Check the workspace.")))
            (unless (eq pane (side2-terminal-pane term))
              (return-from %tree-ops-commit-delete (fail "Pane changed. Reopen Delete to verify the target.")))
            (let* ((label (terminal-name term))
                   (tpane (side2-terminal-pane term))
                   (parent-tab (and tpane (side2-pane-tab tpane)))
                   (parent-sp (and parent-tab (side2-tab-space parent-tab)))
                   (daemon (side2-object-daemon term)))
              (setf (tree-ops-dialog-busy-p panel) term)
              (%refresh-tree-ops-dialog-ui app)
              (side2-delete-terminal
               term :signal 0 :remove-pane t
               :continuation
               (lambda (ok problem)
                 (when (and (not (closed-p app)) (eq term (tree-ops-dialog-busy-p panel)))
                   (cond ((not ok) (fail (or problem "Could not close Shell.")))
                         ((eq ok :committed)
                          (setf (layout-note app) "Close acknowledged. Check pane after RESNAPSHOT.")
                          (fail "Check pane after RESNAPSHOT."))
                         (t
                          (when (eq term (term-choice app))
                            (setf (term-choice app) nil))
                          (finish (or (and parent-tab (side2-object-current-p parent-tab) parent-tab)
                                      (and parent-sp (side2-object-current-p parent-sp) parent-sp)
                                      daemon)
                                  (format nil "Close acknowledged for Shell ~A" label)))))))))
           (pane
            (let* ((label (%tree-ops-pane-label pane))
                   (parent-tab (side2-pane-tab pane))
                   (parent-sp (and parent-tab (side2-tab-space parent-tab))))
              (setf (tree-ops-dialog-busy-p panel) t)
              (%refresh-tree-ops-dialog-ui app)
              (side2-close-shell
               pane
               (lambda (ok problem)
                 (unless (closed-p app)
                   (if (not ok)
                       (fail (or problem "Could not close Pane."))
                       (finish (or (and (typep ok 'side2-tab) (side2-tab-active-pane ok))
                                   (and parent-sp (side2-object-current-p parent-sp) parent-sp))
                               (format nil "Closed Pane ~A" label))))))))
           (t (fail "No Shell selected to delete."))))
        (:tab
         (unless (%delete-target-alive-p tab)
           (return-from %tree-ops-commit-delete (fail "That Tab is no longer live.")))
         (let ((title (side2-tab-title tab))
               (parent-sp (side2-tab-space tab)))
           (setf (tree-ops-dialog-busy-p panel) t)
           (%refresh-tree-ops-dialog-ui app)
           (side2-close-tab
            tab
            (lambda (ok problem)
              (unless (closed-p app)
                (if (not ok)
                    (fail (or problem "Could not close Tab."))
                    (finish (and parent-sp (side2-object-current-p parent-sp) parent-sp)
                            (format nil "Deleted Tab ~A" title))))))))
        (:space
         (unless (%delete-target-alive-p sp)
           (return-from %tree-ops-commit-delete (fail "That Space is no longer live.")))
         (let ((sname (side2-space-name sp))
               (daemon (side2-object-daemon sp)))
           (setf (tree-ops-dialog-busy-p panel) t)
           (%refresh-tree-ops-dialog-ui app)
           (side2-delete-space
            sp
            (lambda (ok problem)
              (unless (closed-p app)
                (if (not ok)
                    (fail (or problem "Could not delete Space."))
                    (progn
                      (when (eq sp (scope-target app))
                        (setf (scope-target app) nil))
                      (let ((tc (term-choice app)))
                        (when (and tc (let* ((p (side2-terminal-pane tc))
                                             (tb (and p (side2-pane-tab p))))
                                        (or (null tb) (eq sp (side2-tab-space tb)))))
                          (setf (term-choice app) nil)))
                      (finish (or (and daemon (first (side2-daemon-spaces daemon))) daemon)
                              (format nil "Deleted Space ~A" sname)))))))))))))

(defun side2-tree-ops-commit (target)
  "Commit the active operation (:CREATE, :RENAME, or :DELETE) in TARGET's Tree Ops modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog))))
    (when (and panel (ui-visible-p panel) (not (tree-ops-dialog-busy-p panel)))
      (ecase (tree-ops-dialog-mode panel)
        (:create (%tree-ops-commit-create app panel))
        (:rename (%tree-ops-commit-rename app panel))
        (:delete (%tree-ops-commit-delete app panel))))))

;;; ---------------------------------------------------------------------------
;;; 6. Backward-Compatible Add / Delete Dialog Wrappers
;;; ---------------------------------------------------------------------------

(defun side2-open-add-dialog (target &key kind template host)
  "Open the unified Side2 Tree Ops modal directly on the CREATE tab."
  (side2-open-tree-ops-dialog target :mode :create :kind kind :template template :host host))

(defun side2-close-add-dialog (target)
  "Hide the Side2 Tree Ops modal without sending any RPC."
  (side2-close-tree-ops-dialog target))

(defun side2-add-dialog-set-kind (target kind)
  "Switch the Create/Tree Ops modal kind (:SPACE, :TAB, or :SHELL)."
  (side2-tree-ops-set-kind target kind))

(defun side2-add-dialog-set-template (target template)
  "Select the starter template (\"shell\", \"claude\", \"codex\", or \"agy\") in the modal."
  (side2-tree-ops-set-template target template))

(defun side2-add-dialog-set-place-mode (target mode)
  "Select shell placement mode (:CURRENT-TAB or :NEW-TAB) in the modal."
  (side2-tree-ops-set-place-mode target mode))

(defun side2-add-dialog-cycle-host (target &optional endpoint)
  "Pick ENDPOINT (or cycle to the next live connected Host) in the modal."
  (side2-tree-ops-cycle-host target endpoint))

(defun side2-commit-add-dialog (target)
  "Submit the Create operation in the unified Side2 Tree Ops modal."
  (side2-tree-ops-commit target))

(defun side2-open-delete-dialog (target &key kind host space tab pane terminal)
  "Open the unified Side2 Tree Ops modal directly on the DELETE tab with explicit confirmation.
NEVER deletes anything until confirmed via SIDE2-CONFIRM-DELETE-DIALOG."
  (side2-open-tree-ops-dialog target :mode :delete :kind kind
                              :host host :space space :tab tab :pane pane :terminal terminal))

(defun side2-close-delete-dialog (target)
  "Cancel and hide the Delete confirmation modal without deleting anything."
  (side2-close-tree-ops-dialog target))

(defun side2-delete-dialog-set-kind (target kind)
  "Switch the Delete modal target kind (:SHELL, :TAB, or :SPACE)."
  (side2-tree-ops-set-kind target kind))

(defun side2-confirm-delete-dialog (target)
  "Execute the confirmed deletion RPC (TerminalClose, TabClose, or SpaceDelete)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-tree-ops-dialog))))
    (when (and panel (ui-visible-p panel) (eq (tree-ops-dialog-mode panel) :delete))
      (side2-tree-ops-commit app))))

;;; ---------------------------------------------------------------------------
;;; 7. Mounting, Toolbar Wiring, Refresh & Shortcuts (0 B steady-state idle)
;;; ---------------------------------------------------------------------------

(defun build-side2-dialog-buttons (app)
  "Return the crisp + NEW, MANAGE, and DELETE toolbar buttons for Mission Control / Workbench Side2."
  (list
   (control app 'ui-button :side2-add-btn :label "+ NEW" :font :ui-small
            :tooltip "Create Space, Tab, or Shell/Agent (Ctrl+N)"
            :action (lambda (n) (declare (ignore n))
                      (let ((p (widget app :side2-tree-ops-dialog)))
                        (if (and p (ui-visible-p p) (eq (tree-ops-dialog-mode p) :create))
                            (side2-close-tree-ops-dialog app)
                            (side2-open-tree-ops-dialog app :mode :create)))))
   (control app 'ui-button :side2-manage-btn :label "MANAGE" :font :ui-small
            :tooltip "Create / Rename / Delete Spaces, Tabs & Shells (Ctrl+Shift+M)"
            :action (lambda (n) (declare (ignore n))
                      (let ((p (widget app :side2-tree-ops-dialog)))
                        (if (and p (ui-visible-p p))
                            (side2-close-tree-ops-dialog app)
                            (side2-open-tree-ops-dialog app)))))
   (control app 'ui-button :side2-delete-btn :label "DELETE" :font :ui-small
            :tooltip "Delete Shell, Tab, or Space with confirmation (Ctrl+Shift+D)"
            :action (lambda (n) (declare (ignore n))
                      (let ((p (widget app :side2-tree-ops-dialog)))
                        (if (and p (ui-visible-p p) (eq (tree-ops-dialog-mode p) :delete))
                            (side2-close-tree-ops-dialog app)
                            (side2-open-tree-ops-dialog app :mode :delete)))))))

(defun ensure-side2-dialogs (app)
  "Idempotently mount + NEW / MANAGE / DELETE toolbar buttons and the hidden unified Tree Ops modal."
  (let ((toolbar (widget app :toolbar))
        (main-col (widget app :main-col)))
    (when (and toolbar (not (widget app :side2-add-btn)))
      (let* ((kids (ui-children toolbar))
             (btns (build-side2-dialog-buttons app))
             (find-pos (position :side2-find-btn kids :key #'ui-id))
             (nav-pos (position :nav-toggle kids :key #'ui-id))
             (pos (or find-pos nav-pos)))
        (ui-rebuild-children
         toolbar
         (if pos
             (append (subseq kids 0 (1+ pos)) btns (nthcdr (1+ pos) kids))
             (append btns kids)))))
    (when (and main-col (not (widget app :side2-tree-ops-dialog)))
      (let* ((kids (ui-children main-col))
             (tabs-pos (position :tabs kids :key #'ui-id))
             (panel (build-side2-tree-ops-dialog app)))
        (ui-rebuild-children
         main-col
         (if tabs-pos
             (append (subseq kids 0 tabs-pos) (list panel) (nthcdr tabs-pos kids))
             (cons panel kids)))))))

(defun refresh-side2-dialogs (app)
  "Sync + NEW / MANAGE / DELETE button enablement and refresh the Tree Ops modal if visible (0 B when hidden)."
  (let ((add-btn (widget app :side2-add-btn))
        (mgr-btn (widget app :side2-manage-btn))
        (del-btn (widget app :side2-delete-btn))
        (panel (widget app :side2-tree-ops-dialog)))
    (when (or add-btn mgr-btn del-btn)
      (let ((any-live nil))
        (dolist (ep generix.side2::*endpoints*)
          (let ((d (endpoint-daemon ep)))
            (when (and d (side2-daemon-live-p d))
              (setf any-live t)
              (return))))
        (when add-btn (set-enabled add-btn any-live))
        (when mgr-btn (set-enabled mgr-btn any-live))
        (when del-btn (set-enabled del-btn any-live))))
    (when (and panel (ui-visible-p panel))
      (%refresh-tree-ops-dialog-ui app))))

(defun side2-handle-dialog-shortcut (app ks mods state)
  "Handle F2 (Quick-Rename viewed shell), Ctrl+Shift+M (Unified Manage modal),
Ctrl+N (Create tab), Ctrl+Shift+D (Delete tab), Ctrl+Shift+T (Add Shell in active tab),
Ctrl+Shift+[ / ] (Prev / Next Shell in active tab), and Escape. Returns T if handled."
  (when (= state 1)
    (let ((clean-mods (logand mods #x4d))) ; Shift=#x1, Ctrl=#x4, Alt=#x8, Super=#x40
      (cond
        ;; F2 -> toggle lightweight quick-rename bar for currently viewed shell (fallback layout-target)
        ((and (zerop clean-mods) (= ks #xffbf))
         (let ((bar (widget app :target-rename-bar)))
           (if (and bar (ui-visible-p bar))
               (side2-cancel-rename-target app :focus t)
               (side2-begin-rename-target app)))
         t)
        ;; Ctrl+Shift+M -> toggle Unified Create / Rename / Delete modal (current/default mode)
        ((and (= clean-mods 5) (member ks '(#x4d #x6d)))
         (let ((p (widget app :side2-tree-ops-dialog)))
           (if (and p (ui-visible-p p))
               (side2-close-tree-ops-dialog app)
               (side2-open-tree-ops-dialog app)))
         t)
        ;; Ctrl+N -> open Unified modal directly on CREATE tab (toggle off if already on CREATE)
        ((and (= clean-mods 4) (member ks '(#x6e #x4e)))
         (let ((p (widget app :side2-tree-ops-dialog)))
           (if (and p (ui-visible-p p) (eq (tree-ops-dialog-mode p) :create))
               (side2-close-tree-ops-dialog app)
               (side2-open-tree-ops-dialog app :mode :create)))
         t)
        ;; Ctrl+Shift+D -> open Unified modal directly on DELETE tab (toggle off if already on DELETE)
        ((and (= clean-mods 5) (member ks '(#x64 #x44)))
         (let ((p (widget app :side2-tree-ops-dialog)))
           (if (and p (ui-visible-p p) (eq (tree-ops-dialog-mode p) :delete))
               (side2-close-tree-ops-dialog app)
               (side2-open-tree-ops-dialog app :mode :delete)))
         t)
        ;; Ctrl+Shift+T -> append a new flat shell to the active tab
        ((and (= clean-mods 5) (member ks '(#x74 #x54)))
         (side2-add-shell-in-active-tab app)
         t)
        ;; Ctrl+Shift+[ (or {) -> previous shell in active tab
        ((and (= clean-mods 5) (member ks '(#x5b #x7b)))
         (side2-prev-shell-in-tab app)
         t)
        ;; Ctrl+Shift+] (or }) -> next shell in active tab
        ((and (= clean-mods 5) (member ks '(#x5d #x7d)))
         (side2-next-shell-in-tab app)
         t)
        ;; Escape closes an open Tree Ops modal, Cleanup modal, or quick-rename bar even when focus is on a button
        ((= ks #xff1b)
         (cond
           ((let ((p (widget app :side2-tree-ops-dialog))) (and p (ui-visible-p p)))
            (side2-close-tree-ops-dialog app) t)
           ((let ((p (widget app :side2-cleanup-dialog))) (and p (ui-visible-p p)))
            (when (fboundp 'side2-close-cleanup-dialog)
              (funcall 'side2-close-cleanup-dialog app))
            t)
           ((let ((b (widget app :target-rename-bar))) (and b (ui-visible-p b)))
            (side2-cancel-rename-target app :focus t) t)
           (t nil)))))))
