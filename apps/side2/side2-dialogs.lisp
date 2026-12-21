;;;; apps/side2/side2-dialogs.lisp — Add & Delete (with confirmation) dialogs for Side2 UI
;;;;
;;;; Provides feature parity with cadrlet inside Generix Super-Workbench & Mission Control:
;;;;   1. Add Space / Add Tab / Add Shell-or-Agent (shell, claude, codex, agy) dialog:
;;;;      pick Host (in fleet mode), Kind, starter template, Name/Title, optional CWD,
;;;;      and placement mode (Current Tab / New Tab), wired to side2d's native
;;;;      SpaceCreate, TabCreate, TerminalCreate(argv), and flat TabUpdate / tab.add_shell RPCs.
;;;;   2. Delete Shell / Delete Tab / Delete Space dialog with explicit confirmation prompt:
;;;;      wired to side2d's TerminalClose, TabClose, and SpaceDelete RPCs.
;;;;
;;;; Keeps apps/side2/side2-ui.lisp below the Reviewer sandbox size budget and maintains
;;;; strict 0 B idle allocation when dialogs are hidden.

(in-package #:generix.side2-ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(side2-open-add-dialog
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
;;; 1. Shared Dialog Helpers & Widgets (0 B when hidden)
;;; ---------------------------------------------------------------------------

(defparameter *side2-starter-templates* '("shell" "claude" "codex" "agy")
  "Starter templates supported by the Side2 Add dialog.")

(defclass side2-dialog-input (ui-text-input)
  ((on-cancel :initarg :on-cancel :initform nil :accessor dialog-input-on-cancel))
  (:documentation "Single-line text input that invokes ON-CANCEL on Escape."))

(defmethod ui-handle-key ((node side2-dialog-input) kc ks mods state)
  (declare (ignore kc mods))
  (if (and (= state 1) (= ks #xff1b) (dialog-input-on-cancel node))
      (progn (funcall (dialog-input-on-cancel node)) t)
      (call-next-method)))

(defclass side2-dialog-panel (ui-vstack)
  ((danger-p :initarg :danger-p :initform nil :reader dialog-panel-danger-p)
   (on-escape :initarg :on-escape :initform nil :accessor dialog-panel-on-escape))
  (:default-initargs :padding 8 :gap 6 :visible-p nil)
  (:documentation "Elevated inline dialog panel with semantic accent bar (0 B render)."))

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
         (accent (cond
                   ((dialog-panel-danger-p n) #xC93A2BFF)
                   (litho-p (theme-signal-accent theme))
                   (t #x4A8FE7FF))))
    (canvas-fill-rect c x y w h bg)
    (canvas-stroke-rect c x y w h 1 border)
    (canvas-fill-rect c x y 3 h accent)))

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

(defun %resolve-context-for-app (app)
  "Resolve (VALUES endpoint daemon space tab pane terminal) from APP's current selection."
  (let* ((lt (layout-target app))
         (sc (scope-target app))
         (tv (widget app :terminal-view))
         (term (or (typecase lt
                     (side2-terminal lt)
                     (side2-pane (side2-pane-terminal lt))
                     (side2-agent (side2-agent-terminal lt)))
                   (term-choice app)
                   (and tv (term-terminal tv))))
         (pane (or (typecase lt
                     (side2-pane lt)
                     (side2-terminal (side2-terminal-pane lt))
                     (side2-agent (let ((tm (side2-agent-terminal lt)))
                                    (and tm (side2-terminal-pane tm)))))
                   (and term (side2-terminal-pane term))))
         (tab (or (and (typep lt 'side2-tab) lt)
                  (and pane (side2-pane-tab pane))
                  (and (typep sc 'side2-tab) sc)))
         (space (or (and (typep lt 'side2-space) lt)
                    (and tab (side2-tab-space tab))
                    (and (typep sc 'side2-space) sc)))
         (ep (or (%object-endpoint lt)
                 (%object-endpoint sc)
                 (%object-endpoint term)
                 (let ((sh (selected-host app)))
                   (and sh (endpoint-daemon sh) (side2-daemon-live-p (endpoint-daemon sh)) sh))
                 (first (%live-side2-endpoints))))
         (daemon (and ep (endpoint-daemon ep))))
    (when (and daemon (null space))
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
    (values ep daemon space tab pane term)))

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
  (unless (eq except :add)
    (let ((p (widget app :side2-add-dialog)))
      (when (and p (ui-visible-p p))
        (setf (ui-visible-p p) nil))))
  (unless (eq except :delete)
    (let ((p (widget app :side2-delete-dialog)))
      (when (and p (ui-visible-p p))
        (setf (ui-visible-p p) nil)))))

;;; ---------------------------------------------------------------------------
;;; 2. Add Dialog (Space / Tab / Shell-or-Agent with Host & Starter Template)
;;; ---------------------------------------------------------------------------

(defclass side2-add-dialog-panel (side2-dialog-panel)
  ((kind       :initform :shell       :accessor add-dialog-kind)
   (template   :initform "shell"      :accessor add-dialog-template)
   (place-mode :initform :current-tab :accessor add-dialog-place-mode)
   (endpoint   :initform nil          :accessor add-dialog-endpoint)
   (daemon     :initform nil          :accessor add-dialog-daemon)
   (revision   :initform nil          :accessor add-dialog-revision)
   (space      :initform nil          :accessor add-dialog-space)
   (tab        :initform nil          :accessor add-dialog-tab)
   (pane       :initform nil          :accessor add-dialog-pane)
   (busy-p     :initform nil          :accessor add-dialog-busy-p))
  (:documentation "Add Space / Tab / Shell-or-Agent dialog for Side2."))

(defun %add-dialog-sync-host-targets (panel)
  "Capture the destination on open or an explicit change of host."
  (let* ((ep (add-dialog-endpoint panel))
         (daemon (and ep (endpoint-daemon ep))))
    (setf (add-dialog-daemon panel) daemon
          (add-dialog-revision panel) (and daemon (side2-daemon-workspace-rev daemon)))
    (cond
      ((not (and daemon (side2-daemon-live-p daemon)))
       (setf (add-dialog-space panel) nil
             (add-dialog-tab panel) nil
             (add-dialog-pane panel) nil))
      (t
       (unless (and (add-dialog-space panel)
                    (eq daemon (side2-object-daemon (add-dialog-space panel)))
                    (side2-object-current-p (add-dialog-space panel)))
         (setf (add-dialog-space panel)
               (or (side2-daemon-active-space daemon)
                   (first (side2-daemon-spaces daemon)))))
       (unless (and (add-dialog-tab panel)
                    (eq daemon (side2-object-daemon (add-dialog-tab panel)))
                    (side2-object-current-p (add-dialog-tab panel)))
         (let ((sp (add-dialog-space panel)))
           (setf (add-dialog-tab panel)
                 (and sp (or (side2-space-active-tab sp)
                             (first (side2-space-tabs sp)))))))
       (unless (and (add-dialog-pane panel)
                    (eq daemon (side2-object-daemon (add-dialog-pane panel)))
                    (side2-object-current-p (add-dialog-pane panel)))
         (let ((tb (add-dialog-tab panel)))
           (setf (add-dialog-pane panel)
                 (and tb (or (side2-tab-active-pane tb)
                             (first (side2-tab-panes tb)))))))))))

(defun %add-dialog-current-p (panel)
  (let ((daemon (add-dialog-daemon panel))
        (ep (add-dialog-endpoint panel)))
    (and ep daemon (eq daemon (endpoint-daemon ep)) (side2-daemon-live-p daemon)
         (eql (add-dialog-revision panel) (side2-daemon-workspace-rev daemon))
         (every (lambda (obj) (or (null obj) (side2-object-current-p obj)))
                (list (add-dialog-space panel) (add-dialog-tab panel) (add-dialog-pane panel))))))

(defun %refresh-add-dialog-ui (app &optional error-text)
  (let ((panel (widget app :side2-add-dialog)))
    (when (and panel (ui-visible-p panel))
      (let* ((eps (%live-side2-endpoints))
             (ep (add-dialog-endpoint panel))
             (current (%add-dialog-current-p panel))
             (kind (add-dialog-kind panel))
             (tpl (add-dialog-template panel))
             (sp (add-dialog-space panel))
             (tb (or (add-dialog-tab panel)
                     (and (add-dialog-pane panel) (side2-pane-tab (add-dialog-pane panel)))))
             (can-append (and tb (side2-object-current-p tb)
                              (or (side2-cl-endpoint-p ep)
                                  (and (side2-tab-editable-p tb)
                                       (< (length (side2-tab-nodes tb)) 64)))))
             (mode (add-dialog-place-mode panel))
             (host-row (widget app :side2-add-host-row))
             (host-btn (widget app :side2-add-host-btn))
             (place-row (widget app :side2-add-place-row))
             (name-lbl (widget app :side2-add-name-lbl))
             (badge (widget app :side2-add-target-badge))
             (status (widget app :side2-add-status))
             (submit (widget app :side2-add-submit)))
        ;; Fleet host picker: shown when multiple live daemons are connected
        (when host-row
          (setf (ui-visible-p host-row) (> (length eps) 1)))
        (when host-btn
          (let ((idx (if ep (1+ (or (position ep eps :test #'eq) 0)) 0)))
            (set-text host-btn
                      (if ep
                          (format nil "~A (~D/~D) ▾" (%endpoint-display-name ep) idx (max 1 (length eps)))
                          "(no live host)")))
          (set-enabled host-btn (> (length eps) 1)))
        ;; Kind buttons
        (%set-btn-selected (widget app :side2-add-kind-space) (eq kind :space))
        (%set-btn-selected (widget app :side2-add-kind-tab) (eq kind :tab))
        (%set-btn-selected (widget app :side2-add-kind-shell) (eq kind :shell))
        (set-enabled (widget app :side2-add-kind-tab) (not (null sp)))
        (set-enabled (widget app :side2-add-kind-shell) (not (null sp)))
        ;; Placement row (visible only for :shell: Current Tab vs New Tab)
        (when place-row
          (setf (ui-visible-p place-row) (eq kind :shell)))
        (%set-btn-selected (widget app :side2-add-mode-current) (eq mode :current-tab))
        (%set-btn-selected (widget app :side2-add-mode-tab) (eq mode :new-tab))
        (set-enabled (widget app :side2-add-mode-current) (not (null can-append)))
        (set-enabled (widget app :side2-add-mode-tab) (not (null sp)))
        ;; Starter template buttons
        (%set-btn-selected (widget app :side2-add-tpl-shell) (string= tpl "shell"))
        (%set-btn-selected (widget app :side2-add-tpl-claude) (string= tpl "claude"))
        (%set-btn-selected (widget app :side2-add-tpl-codex) (string= tpl "codex"))
        (%set-btn-selected (widget app :side2-add-tpl-agy) (string= tpl "agy"))
        ;; Name label adapts to kind
        (when name-lbl
          (set-text name-lbl
                    (case kind
                      (:space "Space:")
                      (:tab "Tab:")
                      (otherwise "Name:"))))
        ;; Target context badge
        (when badge
          (set-text badge
                    (display-text
                     (cond
                       ((null ep) "No connected side2d host")
                       ((eq kind :space)
                        (format nil "Host: ~A" (%endpoint-display-name ep)))
                       ((and (eq kind :shell) (eq mode :current-tab) tb)
                        (format nil "Host: ~A · ~A / ~A"
                                (%endpoint-display-name ep)
                                (if sp (side2-space-name sp) "?")
                                (side2-tab-title tb)))
                       (sp
                        (format nil "Host: ~A · Space: ~A"
                                (%endpoint-display-name ep)
                                (side2-space-name sp)))
                       (t (format nil "Host: ~A (no Space yet)" (%endpoint-display-name ep))))
                     64)))
        ;; Action preview / inline error
        (when status
          (set-text status
                    (display-text
                     (cond
                       ((and (stringp error-text) (plusp (length error-text))) error-text)
                       ((add-dialog-busy-p panel) "Creating on side2d...")
                       ((not current) "Workspace changed. Reopen Add to verify the target.")
                       ((null ep) "Connect to a side2d host first.")
                       ((eq kind :space)
                        (format nil "Creates Space + starter ~A tab via SpaceCreate / TabCreate" tpl))
                       ((eq kind :tab)
                        (if sp
                            (format nil "Creates ~A tab in '~A' via TabCreate" tpl (side2-space-name sp))
                            "Create a Space first before adding a Tab."))
                       ((and (eq kind :shell) (eq mode :current-tab) can-append)
                        (format nil "Appends ~A shell to tab '~A' via TerminalCreate + flat TabUpdate"
                                tpl (side2-tab-title tb)))
                       (sp
                        (format nil "Creates ~A tab in '~A' via TerminalCreate + TabCreate"
                                tpl (side2-space-name sp)))
                       (t "Create a Space first."))
                     86)))
        (when submit
          (set-enabled submit
                       (and current (not (add-dialog-busy-p panel))
                            (or (not (eq kind :shell)) (not (eq mode :current-tab)) can-append)
                            (or (eq kind :space) (not (null sp))))))
        (ui-invalidate panel :layout t)))))

(defun build-side2-add-dialog (app)
  (let* ((panel (control app 'side2-add-dialog-panel :side2-add-dialog
                         :danger-p nil
                         :on-escape (lambda () (side2-close-add-dialog app))))
         (header (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (make-instance 'ui-label :text "ADD SPACE / TAB / AGENT"
                                                 :font :ui-bold)
                                  (control app 'ui-badge :side2-add-target-badge :weight 1)
                                  (control app 'ui-button :side2-add-close :label "×" :font :ui-small
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-close-add-dialog app))))))
         (host-row (control app 'ui-hstack :side2-add-host-row :padding 0 :gap 6 :visible-p nil
                            :children (list (make-instance 'ui-label :text "Host:" :font :ui-small)
                                            (control app 'ui-button :side2-add-host-btn
                                                     :label "local (1/1) ▾" :font :ui-small
                                                     :action (lambda (n) (declare (ignore n))
                                                               (side2-add-dialog-cycle-host app))))))
         (kind-row (make-instance
                    'ui-hstack :padding 0 :gap 4
                    :children (list (make-instance 'ui-label :text "Kind:" :font :ui-small)
                                    (control app 'ui-button :side2-add-kind-space :label "SPACE" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-add-dialog-set-kind app :space)))
                                    (control app 'ui-button :side2-add-kind-tab :label "TAB" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-add-dialog-set-kind app :tab)))
                                    (control app 'ui-button :side2-add-kind-shell :label "SHELL / AGENT" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-add-dialog-set-kind app :shell))))))
         (place-row (control app 'ui-hstack :side2-add-place-row :padding 0 :gap 4
                             :children (list (make-instance 'ui-label :text "Place:" :font :ui-small)
                                             (control app 'ui-button :side2-add-mode-current :label "CURRENT TAB" :font :ui-small
                                                      :action (lambda (n) (declare (ignore n))
                                                                (side2-add-dialog-set-place-mode app :current-tab)))
                                             (control app 'ui-button :side2-add-mode-tab :label "NEW TAB" :font :ui-small
                                                      :action (lambda (n) (declare (ignore n))
                                                                (side2-add-dialog-set-place-mode app :new-tab))))))
         (tpl-row (make-instance
                   'ui-hstack :padding 0 :gap 4
                   :children (list (make-instance 'ui-label :text "Starter:" :font :ui-small)
                                   (control app 'ui-button :side2-add-tpl-shell :label "shell" :font :ui-small
                                            :action (lambda (n) (declare (ignore n))
                                                      (side2-add-dialog-set-template app "shell")))
                                   (control app 'ui-button :side2-add-tpl-claude :label "claude" :font :ui-small
                                            :action (lambda (n) (declare (ignore n))
                                                      (side2-add-dialog-set-template app "claude")))
                                   (control app 'ui-button :side2-add-tpl-codex :label "codex" :font :ui-small
                                            :action (lambda (n) (declare (ignore n))
                                                      (side2-add-dialog-set-template app "codex")))
                                   (control app 'ui-button :side2-add-tpl-agy :label "agy" :font :ui-small
                                            :action (lambda (n) (declare (ignore n))
                                                      (side2-add-dialog-set-template app "agy"))))))
         (inputs-row (make-instance
                      'ui-hstack :padding 0 :gap 6
                      :children (list (control app 'ui-label :side2-add-name-lbl :text "Name:" :font :ui-small)
                                      (control app 'side2-dialog-input :side2-add-name :weight 1
                                               :on-cancel (lambda () (side2-close-add-dialog app))
                                               :action (lambda (n) (declare (ignore n))
                                                         (side2-commit-add-dialog app)))
                                      (make-instance 'ui-label :text "CWD:" :font :ui-small)
                                      (control app 'side2-dialog-input :side2-add-cwd :weight 1
                                               :on-cancel (lambda () (side2-close-add-dialog app))
                                               :action (lambda (n) (declare (ignore n))
                                                         (side2-commit-add-dialog app))))))
         (footer (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (control app 'ui-label :side2-add-status :text "" :font :ui-small
                                           :color-role :muted :shrink-p t :weight 1)
                                  (control app 'ui-button :side2-add-submit :label "CREATE" :primary t
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-commit-add-dialog app)))
                                  (control app 'ui-button :side2-add-cancel :label "CANCEL"
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-close-add-dialog app)))))))
    (ui-rebuild-children panel (list header host-row kind-row place-row tpl-row inputs-row footer))
    panel))

(defun side2-open-add-dialog (target &key kind template host)
  "Open the Side2 Add Space / Tab / Shell-or-Agent dialog."
  (let ((app (%resolve-mc-app target)))
    (when app
      (ensure-side2-dialogs app)
      (let ((panel (widget app :side2-add-dialog))
            (name-in (widget app :side2-add-name))
            (cwd-in (widget app :side2-add-cwd)))
        (when panel
          (%close-other-side2-overlays app :except :add)
          (multiple-value-bind (ep _daemon space tab pane _term) (%resolve-context-for-app app)
            (declare (ignore _daemon _term))
            (let* ((chosen-ep (or (and (typep host 'side2-endpoint) host)
                                  (and (stringp host) (side2-find-endpoint host))
                                  ep))
                   (chosen-kind (or kind (if space :shell :space)))
                   (chosen-tpl (if (and (stringp template)
                                        (member (string-downcase template) *side2-starter-templates*
                                                :test #'string=))
                                   (string-downcase template)
                                   "shell")))
              (setf (add-dialog-endpoint panel) chosen-ep
                    (add-dialog-space panel) space
                    (add-dialog-tab panel) tab
                    (add-dialog-pane panel) pane
                    (add-dialog-kind panel) chosen-kind
                    (add-dialog-template panel) chosen-tpl
                    (add-dialog-place-mode panel) (if tab :current-tab :new-tab)
                    (add-dialog-busy-p panel) nil
                    (ui-visible-p panel) t)
              (%add-dialog-sync-host-targets panel)
              (when name-in
                (setf (ui-value name-in) "")
                (ui-text-set-caret name-in 0 nil))
              (when cwd-in
                (setf (ui-value cwd-in)
                      (%default-cwd-for-target (add-dialog-pane panel) (add-dialog-space panel)))
                (ui-text-set-caret cwd-in (length (ui-value cwd-in)) nil))
              (%refresh-add-dialog-ui app)
              (%dialog-root-repair app name-in)
              panel)))))))

(defun side2-close-add-dialog (target)
  "Hide the Side2 Add dialog without sending any RPC."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((panel (widget app :side2-add-dialog)))
        (when (and panel (ui-visible-p panel))
          (setf (add-dialog-busy-p panel) nil
                (ui-visible-p panel) nil)
          (%dialog-root-repair app)
          t)))))

(defun side2-add-dialog-set-kind (target kind)
  "Switch the Add dialog kind (:SPACE, :TAB, or :SHELL)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-add-dialog))))
    (when (and panel (member kind '(:space :tab :shell)))
      (setf (add-dialog-kind panel) kind)
      (%refresh-add-dialog-ui app)
      (%dialog-root-repair app (widget app :side2-add-name))
      kind)))

(defun side2-add-dialog-set-template (target template)
  "Select the starter template (\"shell\", \"claude\", \"codex\", or \"agy\") in the Add dialog."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-add-dialog)))
         (norm (cond ((symbolp template) (string-downcase (symbol-name template)))
                     ((stringp template) (string-downcase (%trim-ws template)))
                     (t "shell"))))
    (when (and panel (member norm *side2-starter-templates* :test #'string=))
      (setf (add-dialog-template panel) norm)
      (%refresh-add-dialog-ui app)
      (%dialog-root-repair app)
      norm)))

(defun side2-add-dialog-set-place-mode (target mode)
  "Select shell placement mode (:CURRENT-TAB or :NEW-TAB) in the Add dialog."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-add-dialog))))
    (when (and panel (member mode '(:current-tab :new-tab)))
      (setf (add-dialog-place-mode panel) mode)
      (%refresh-add-dialog-ui app)
      (%dialog-root-repair app)
      mode)))

(defun side2-add-dialog-cycle-host (target &optional endpoint)
  "Pick ENDPOINT (or cycle to the next live connected host) in the Add dialog."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-add-dialog)))
         (eps (%live-side2-endpoints)))
    (when (and panel eps)
      (let ((next (cond
                    ((and (typep endpoint 'side2-endpoint) (member endpoint eps :test #'eq))
                     endpoint)
                    ((stringp endpoint)
                     (find endpoint eps :key #'endpoint-name :test #'string=))
                    (t
                     (let ((pos (position (add-dialog-endpoint panel) eps :test #'eq)))
                       (nth (if pos (mod (1+ pos) (length eps)) 0) eps))))))
        (when next
          (setf (add-dialog-endpoint panel) next
                (add-dialog-space panel) nil
                (add-dialog-tab panel) nil
                (add-dialog-pane panel) nil)
          (%add-dialog-sync-host-targets panel)
          (let ((cwd-in (widget app :side2-add-cwd)))
            (when cwd-in
              (setf (ui-value cwd-in)
                    (%default-cwd-for-target (add-dialog-pane panel) (add-dialog-space panel)))))
          (%refresh-add-dialog-ui app)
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

(defun side2-commit-add-dialog (target)
  "Submit the Add dialog, dispatching SpaceCreate / TabCreate / flat Add Shell (TerminalCreate + TabUpdate or tab.add_shell)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-add-dialog))))
    (when (and panel (ui-visible-p panel) (not (add-dialog-busy-p panel)))
      (unless (%add-dialog-current-p panel)
        (%refresh-add-dialog-ui app "Workspace changed. Reopen Add to verify the target.")
        (return-from side2-commit-add-dialog nil))
      (let* ((ep (add-dialog-endpoint panel))
             (kind (add-dialog-kind panel))
             (tpl (add-dialog-template panel))
             (mode (add-dialog-place-mode panel))
             (sp (add-dialog-space panel))
             (tb (or (add-dialog-tab panel)
                     (and (add-dialog-pane panel) (side2-pane-tab (add-dialog-pane panel)))))
             (name-in (widget app :side2-add-name))
             (cwd-in (widget app :side2-add-cwd))
             (name (if name-in (%trim-ws (ui-value name-in)) ""))
             (cwd (if cwd-in (%trim-ws (ui-value cwd-in)) "")))
        (labels ((fail (msg)
                   (setf (add-dialog-busy-p panel) nil)
                   (%refresh-add-dialog-ui app msg)
                   (%dialog-root-repair app)
                   nil)
                 (done (note-str)
                   (setf (add-dialog-busy-p panel) nil
                         (ui-visible-p panel) nil
                         (layout-note app) note-str)
                   (refresh app)
                   (%dialog-root-repair app)
                   t))
          (cond
            ((or (null ep) (null (endpoint-daemon ep))
                 (not (side2-daemon-live-p (endpoint-daemon ep))))
             (fail "Selected host is not connected."))
            ((and (plusp (length cwd)) (not (char= #\/ (char cwd 0))))
             (fail "CWD must be empty or an absolute path starting with /."))
            ((eq kind :space)
             (when (zerop (length name))
               (return-from side2-commit-add-dialog (fail "Enter a Space name.")))
             (setf (add-dialog-busy-p panel) t)
             (%refresh-add-dialog-ui app)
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
               (return-from side2-commit-add-dialog (fail "Create a Space on this host first.")))
             (let ((tab-title (if (plusp (length name)) name tpl)))
               (setf (add-dialog-busy-p panel) t)
               (%refresh-add-dialog-ui app)
               (side2-create-tab
                sp :title tab-title :cwd cwd :template tpl
                :continuation
                (lambda (new-tab problem)
                  (unless (closed-p app)
                    (if (not (typep new-tab 'side2-tab))
                        (if (eq new-tab :committed) (done problem) (fail (or problem "Could not create Tab.")))
                        (progn
                          (%focus-created-tab-terminal app new-tab)
                          (done (format nil "Created Tab ~A (~A)"
                                        (side2-tab-title new-tab) tpl)))))))))
            (t ;; :shell (Shell or Agent appended flat to Current Tab, or New Tab)
             (when (null sp)
               (return-from side2-commit-add-dialog (fail "Create a Space on this host first.")))
             (let ((can-append (and (eq mode :current-tab)
                                    tb (side2-object-current-p tb)
                                    (or (side2-cl-endpoint-p ep)
                                        (side2-tab-editable-p tb)))))
               (when (and (eq mode :current-tab) (not can-append))
                 (return-from side2-commit-add-dialog (fail "Current tab unavailable.")))
               (setf (add-dialog-busy-p panel) t)
               (%refresh-add-dialog-ui app)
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
                                              tpl (side2-space-name sp))))))))))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Delete Dialog with Explicit Confirmation (TerminalClose / TabClose / SpaceDelete)
;;; ---------------------------------------------------------------------------

(defclass side2-delete-dialog-panel (side2-dialog-panel)
  ((kind     :initform :shell :accessor delete-dialog-kind)
   (revision :initform nil    :accessor delete-dialog-revision)
   (terminal :initform nil    :accessor delete-dialog-terminal)
   (pane     :initform nil    :accessor delete-dialog-pane)
   (tab      :initform nil    :accessor delete-dialog-tab)
   (space    :initform nil    :accessor delete-dialog-space)
   (busy-p   :initform nil    :accessor delete-dialog-busy-p))
  (:default-initargs :danger-p t)
  (:documentation "Explicit-confirmation Delete Shell / Tab / Space dialog for Side2."))

(defun %delete-target-alive-p (obj)
  (and obj
       (let ((d (side2-object-daemon obj)))
         (and d (side2-daemon-live-p d)))
       (typecase obj
         (side2-terminal (not (null (member obj (side2-daemon-terminals (side2-object-daemon obj)) :test #'eq))))
         (side2-tab (side2-object-current-p obj))
         (side2-space (side2-object-current-p obj))
         (otherwise nil))))

(defun %refresh-delete-dialog-ui (app &optional error-text)
  (let ((panel (widget app :side2-delete-dialog)))
    (when (and panel (ui-visible-p panel))
      (let* ((term (and (%delete-target-alive-p (delete-dialog-terminal panel))
                        (delete-dialog-terminal panel)))
             (tab (and (%delete-target-alive-p (delete-dialog-tab panel))
                       (delete-dialog-tab panel)))
             (sp (and (%delete-target-alive-p (delete-dialog-space panel))
                      (delete-dialog-space panel)))
             (kind (delete-dialog-kind panel))
             (del-avail (side2-delete-available-p))
             (receipt (and (delete-dialog-terminal panel)
                           (generix.side2::%terminal-delete-status (delete-dialog-terminal panel))))
             (idle (not (delete-dialog-busy-p panel)))
             (shell-ok (and idle term del-avail (not receipt)))
             (tab-ok (and idle tab (side2-layout-available-p)))
             (space-ok (and idle sp del-avail)))
        ;; Never turn a pending shell deletion into a tab or space deletion.
        (%set-btn-selected (widget app :side2-delete-kind-shell) (eq kind :shell))
        (%set-btn-selected (widget app :side2-delete-kind-tab) (eq kind :tab))
        (%set-btn-selected (widget app :side2-delete-kind-space) (eq kind :space))
        (set-enabled (widget app :side2-delete-kind-shell) (not (null shell-ok)))
        (set-enabled (widget app :side2-delete-kind-tab) (not (null tab-ok)))
        (set-enabled (widget app :side2-delete-kind-space) (not (null space-ok)))
        (let* ((active-obj (case kind (:shell term) (:tab tab) (:space sp)))
               (ep (and active-obj (%object-endpoint active-obj)))
               (host (%endpoint-display-name ep))
               (badge (widget app :side2-delete-badge))
               (warn (widget app :side2-delete-warning))
               (status (widget app :side2-delete-status))
               (confirm (widget app :side2-delete-confirm))
               (can-confirm (case kind
                              (:shell shell-ok)
                              (:tab tab-ok)
                              (:space space-ok))))
          (when badge
            (set-text badge
                      (display-text
                       (case kind
                         (:shell (if term
                                     (format nil "Shell: ~A (#~D) on ~A"
                                             (terminal-name term) (side2-object-id term) host)
                                     "No Shell selected"))
                         (:tab (if tab
                                   (format nil "Tab: ~A on ~A" (side2-tab-title tab) host)
                                   "No Tab selected"))
                         (:space (if sp
                                     (format nil "Space: ~A on ~A" (side2-space-name sp) host)
                                     "No Space selected")))
                       64)))
          (when warn
            (set-text warn
                      (cond
                        ((and (eq kind :shell) receipt)
                         (format nil "Shell #~D. ~A" (side2-object-id (delete-dialog-terminal panel))
                                 (display-text receipt 160)))
                        ((and (eq kind :shell) term)
                         (let* ((pane (side2-terminal-pane term))
                                (ptab (and pane (side2-pane-tab pane)))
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
                                   (not (null pane)))))
                        ((and (eq kind :tab) tab)
                         (let ((psp (side2-tab-space tab))
                               (np (length (side2-tab-panes tab))))
                           (format nil "Confirm permanent deletion: close Tab '~A' (~D shell~:P)~@[ in Space '~A'~] on ~A via TabClose? This removes the tab from the workspace."
                                   (side2-tab-title tab) np
                                   (and psp (side2-space-name psp))
                                   host)))
                        ((and (eq kind :space) sp)
                         (let ((nt (length (side2-space-tabs sp))))
                           (format nil "Confirm permanent deletion: delete Space '~A' (~D tab~:P) on ~A via SpaceDelete? The Space and ALL of its tabs will be permanently removed."
                                   (side2-space-name sp) nt host)))
                        ((not del-avail)
                         "The daemon does not support deleting workspaces.")
                        (t "Select a Shell, Tab, or Space in the sidebar first."))))
          (when status
            (set-text status
                      (display-text
                       (cond
                         ((and (stringp error-text) (plusp (length error-text))) error-text)
                         ((delete-dialog-busy-p panel) "Deleting on side2d...")
                         ((and (eq kind :shell) receipt) "Dismiss and RESNAPSHOT before checking the pane.")
                         (can-confirm "Press CONFIRM DELETE to proceed, or CANCEL / Esc to abort.")
                         (t "Nothing selected to delete."))
                       86)))
          (when confirm
            (set-enabled confirm (not (null can-confirm))))
          (ui-invalidate panel :layout t))))))

(defun build-side2-delete-dialog (app)
  (let* ((panel (control app 'side2-delete-dialog-panel :side2-delete-dialog
                         :danger-p t
                         :on-escape (lambda () (side2-close-delete-dialog app))))
         (header (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (make-instance 'ui-label :text "CONFIRM DELETE"
                                                 :font :ui-bold)
                                  (control app 'ui-badge :side2-delete-badge :weight 1)
                                  (control app 'ui-button :side2-delete-close :label "×" :font :ui-small
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-close-delete-dialog app))))))
         (kind-row (make-instance
                    'ui-hstack :padding 0 :gap 4
                    :children (list (make-instance 'ui-label :text "Target:" :font :ui-small)
                                    (control app 'ui-button :side2-delete-kind-shell :label "SHELL" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-delete-dialog-set-kind app :shell)))
                                    (control app 'ui-button :side2-delete-kind-tab :label "TAB" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-delete-dialog-set-kind app :tab)))
                                    (control app 'ui-button :side2-delete-kind-space :label "SPACE" :font :ui-small
                                             :action (lambda (n) (declare (ignore n))
                                                       (side2-delete-dialog-set-kind app :space))))))
         (warn (control app 'ui-wrapped-label :side2-delete-warning :text ""))
         (footer (make-instance
                  'ui-hstack :padding 0 :gap 6
                  :children (list (control app 'ui-label :side2-delete-status :text "" :font :ui-small
                                           :color-role :muted :shrink-p t :weight 1)
                                  (control app 'ui-button :side2-delete-confirm :label "CONFIRM DELETE" :primary t
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-confirm-delete-dialog app)))
                                  (control app 'ui-button :side2-delete-cancel :label "CANCEL"
                                           :action (lambda (n) (declare (ignore n))
                                                     (side2-close-delete-dialog app)))))))
    (ui-rebuild-children panel (list header kind-row warn footer))
    panel))

(defun side2-open-delete-dialog (target &key kind)
  "Open the explicit-confirmation Delete Shell / Tab / Space dialog.
NEVER deletes anything until the user confirms via SIDE2-CONFIRM-DELETE-DIALOG."
  (let ((app (%resolve-mc-app target)))
    (when app
      (ensure-side2-dialogs app)
      (let ((panel (widget app :side2-delete-dialog)))
        (when panel
          (%close-other-side2-overlays app :except :delete)
          (multiple-value-bind (_ep _daemon space tab _pane term) (%resolve-context-for-app app)
            (declare (ignore _ep _pane))
            (let* ((lt (layout-target app))
                   (default-kind (or kind
                                     (typecase lt
                                       (side2-space :space)
                                       (side2-tab :tab)
                                       (otherwise (cond (term :shell) (tab :tab) (space :space) (t :shell)))))))
              (setf (delete-dialog-revision panel) (and _daemon (side2-daemon-workspace-rev _daemon))
                    (delete-dialog-terminal panel) term
                    (delete-dialog-pane panel) (and term (if (typep lt 'side2-pane) lt
                                                            (side2-terminal-pane term)))
                    (delete-dialog-tab panel) tab
                    (delete-dialog-space panel) space
                    (delete-dialog-kind panel) default-kind
                    (delete-dialog-busy-p panel) nil
                    (ui-visible-p panel) t)
              (%refresh-delete-dialog-ui app)
              ;; Focus CANCEL by default so an accidental keypress can never destroy data!
              (%dialog-root-repair app (widget app :side2-delete-cancel))
              panel)))))))

(defun side2-close-delete-dialog (target)
  "Cancel and hide the Delete confirmation dialog without deleting anything."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((panel (widget app :side2-delete-dialog)))
        (when (and panel (ui-visible-p panel))
          (setf (delete-dialog-busy-p panel) nil
                (ui-visible-p panel) nil)
          (%dialog-root-repair app)
          t)))))

(defun side2-delete-dialog-set-kind (target kind)
  "Switch the Delete dialog target kind (:SHELL, :TAB, or :SPACE)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-delete-dialog))))
    (when (and panel (not (delete-dialog-busy-p panel)) (member kind '(:shell :tab :space)))
      (setf (delete-dialog-kind panel) kind)
      (%refresh-delete-dialog-ui app)
      (%dialog-root-repair app)
      kind)))

(defun side2-confirm-delete-dialog (target)
  "Execute the confirmed deletion RPC (TerminalClose, TabClose, or SpaceDelete)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-delete-dialog))))
    (when (and panel (ui-visible-p panel) (not (delete-dialog-busy-p panel)))
      (let ((kind (delete-dialog-kind panel))
            (term (delete-dialog-terminal panel))
            (tab (delete-dialog-tab panel))
            (sp (delete-dialog-space panel)))
        (labels ((fail (msg)
                   (setf (delete-dialog-busy-p panel) nil)
                   (%refresh-delete-dialog-ui app msg)
                   (%dialog-root-repair app)
                   nil)
                 (finish (next-target note-str)
                   (setf (delete-dialog-busy-p panel) nil
                         (ui-visible-p panel) nil
                         (layout-note app) note-str)
                   (when next-target
                     (setf (layout-target app) next-target))
                   (refresh app)
                   (%dialog-root-repair app)
                   t))
          (let ((object (ecase kind (:shell term) (:tab tab) (:space sp))))
            (unless (and (%delete-target-alive-p object)
                         (eql (delete-dialog-revision panel)
                              (side2-daemon-workspace-rev (side2-object-daemon object))))
              (return-from side2-confirm-delete-dialog
                (fail "Workspace changed. Reopen Delete to verify the target."))))
          (ecase kind
            (:shell
             (when (generix.side2::%terminal-delete-status term)
               (return-from side2-confirm-delete-dialog (fail "Close already requested. Check the workspace.")))
             (unless (eq (delete-dialog-pane panel) (side2-terminal-pane term))
               (return-from side2-confirm-delete-dialog (fail "Pane changed. Reopen Delete to verify the target.")))
             (let* ((label (terminal-name term))
                    (pane (side2-terminal-pane term))
                    (parent-tab (and pane (side2-pane-tab pane)))
                    (parent-sp (and parent-tab (side2-tab-space parent-tab)))
                    (daemon (side2-object-daemon term)))
               ;; The panel can be dismissed and reused while the RPCs run.
               (setf (delete-dialog-busy-p panel) term)
               (%refresh-delete-dialog-ui app)
               (side2-delete-terminal
                term :signal 0 :remove-pane t
                :continuation
                (lambda (ok problem)
                  (when (and (not (closed-p app)) (eq term (delete-dialog-busy-p panel)))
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
            (:tab
             (unless (%delete-target-alive-p tab)
               (return-from side2-confirm-delete-dialog (fail "That Tab is no longer live.")))
             (let ((title (side2-tab-title tab))
                   (parent-sp (side2-tab-space tab)))
               (setf (delete-dialog-busy-p panel) t)
               (%refresh-delete-dialog-ui app)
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
               (return-from side2-confirm-delete-dialog (fail "That Space is no longer live.")))
             (let ((sname (side2-space-name sp))
                   (daemon (side2-object-daemon sp)))
               (setf (delete-dialog-busy-p panel) t)
               (%refresh-delete-dialog-ui app)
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
                                  (format nil "Deleted Space ~A" sname)))))))))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Mounting, Toolbar Wiring, Refresh & Shortcuts (0 B steady-state idle)
;;; ---------------------------------------------------------------------------

(defun build-side2-dialog-buttons (app)
  "Return the compact + NEW and DELETE toolbar buttons for Mission Control / Workbench Side2."
  (list
   (control app 'ui-button :side2-add-btn :label "+ NEW" :font :ui-small
            :tooltip "Add Space, Tab, or Shell/Agent (Ctrl+N)"
            :action (lambda (n) (declare (ignore n))
                      (let ((p (widget app :side2-add-dialog)))
                        (if (and p (ui-visible-p p))
                            (side2-close-add-dialog app)
                            (side2-open-add-dialog app)))))
   (control app 'ui-button :side2-rename-btn :label "RENAME" :font :ui-small
            :tooltip "Rename selected Space, Tab, or Terminal (F2)"
            :action (lambda (n) (declare (ignore n))
                      (let ((bar (widget app :target-rename-bar)))
                        (if (and bar (ui-visible-p bar))
                            (side2-cancel-rename-target app :focus t)
                            (side2-begin-rename-target app)))))
   (control app 'ui-button :side2-delete-btn :label "DELETE" :font :ui-small
            :tooltip "Delete selected Shell, Tab, or Space with confirmation (Ctrl+Shift+D)"
            :action (lambda (n) (declare (ignore n))
                      (let ((p (widget app :side2-delete-dialog)))
                        (if (and p (ui-visible-p p))
                            (side2-close-delete-dialog app)
                            (side2-open-delete-dialog app)))))))

(defun ensure-side2-dialogs (app)
  "Idempotently mount + NEW / DELETE toolbar buttons and hidden Add / Delete dialog panels."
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
    (when (and main-col (not (widget app :side2-add-dialog)))
      (let* ((kids (ui-children main-col))
             (tabs-pos (position :tabs kids :key #'ui-id))
             (panels (list (build-side2-add-dialog app)
                           (build-side2-delete-dialog app))))
        (ui-rebuild-children
         main-col
         (if tabs-pos
             (append (subseq kids 0 tabs-pos) panels (nthcdr tabs-pos kids))
             (append panels kids)))))))

(defun refresh-side2-dialogs (app)
  "Sync + NEW / RENAME / DELETE button enablement and any currently visible dialog (0 B when dialogs hidden)."
  (let ((add-btn (widget app :side2-add-btn))
        (ren-btn (widget app :side2-rename-btn))
        (del-btn (widget app :side2-delete-btn))
        (add-panel (widget app :side2-add-dialog))
        (del-panel (widget app :side2-delete-dialog)))
    (when (or add-btn ren-btn del-btn)
      (let ((any-live nil))
        (dolist (ep generix.side2::*endpoints*)
          (let ((d (endpoint-daemon ep)))
            (when (and d (side2-daemon-live-p d))
              (setf any-live t)
              (return))))
        (when add-btn
          (set-enabled add-btn any-live))
        (when ren-btn
          (set-enabled ren-btn any-live))
        (when del-btn
          (set-enabled del-btn any-live))))
    (when (and add-panel (ui-visible-p add-panel))
      (%refresh-add-dialog-ui app))
    (when (and del-panel (ui-visible-p del-panel))
      (%refresh-delete-dialog-ui app))))

(defun side2-handle-dialog-shortcut (app ks mods state)
  "Handle Ctrl+N (Add dialog), Ctrl+Shift+D (Delete dialog), F2 (Rename target),
Ctrl+Shift+T (Add Shell in active tab), Ctrl+Shift+[ / Ctrl+Shift+] (Prev / Next Shell in active tab),
and Escape. Returns T if handled."
  (when (= state 1)
    (let ((clean-mods (logand mods #x4d))) ; Shift=#x1, Ctrl=#x4, Alt=#x8, Super=#x40
      (cond
        ;; F2 -> toggle unified Space / Tab / Terminal rename bar
        ((and (zerop clean-mods) (= ks #xffbf))
         (let ((bar (widget app :target-rename-bar)))
           (if (and bar (ui-visible-p bar))
               (side2-cancel-rename-target app :focus t)
               (side2-begin-rename-target app)))
         t)
        ;; Ctrl+N -> toggle Add Space / Tab / Agent dialog
        ((and (= clean-mods 4) (member ks '(#x6e #x4e)))
         (let ((p (widget app :side2-add-dialog)))
           (if (and p (ui-visible-p p))
               (side2-close-add-dialog app)
               (side2-open-add-dialog app)))
         t)
        ;; Ctrl+Shift+D -> toggle Delete Shell / Tab / Space dialog
        ((and (= clean-mods 5) (member ks '(#x64 #x44)))
         (let ((p (widget app :side2-delete-dialog)))
           (if (and p (ui-visible-p p))
               (side2-close-delete-dialog app)
               (side2-open-delete-dialog app)))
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
        ;; Escape closes an open Add/Delete dialog or target rename bar even when focus is on a button
        ((= ks #xff1b)
         (cond
           ((let ((p (widget app :side2-add-dialog))) (and p (ui-visible-p p)))
            (side2-close-add-dialog app) t)
           ((let ((p (widget app :side2-delete-dialog))) (and p (ui-visible-p p)))
            (side2-close-delete-dialog app) t)
           ((let ((b (widget app :target-rename-bar))) (and b (ui-visible-p b)))
            (side2-cancel-rename-target app :focus t) t)
           (t nil)))))))
