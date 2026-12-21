;;;; Built-in Side2 Super-Workbench Mode Registration
;;;;
;;;; Loaded late in generix/base (after workbench and side2-dialogs, before session)
;;;; so :SIDE2 is registered under the Workbench registry's built-in binding with
;;;; zero ASDF package or load-order cycles.

(in-package #:generix.side2-ui)

(defclass side2-workbench-host (ui-vstack)
  ((view :initform nil :accessor side2-host-view))
  (:default-initargs :id :side2-workbench-host :weight 1 :gap 0 :padding 0)
  (:documentation "Lightweight lazy host container for the built-in :SIDE2 Super-Workbench mode.
Defers constructing the embedded MISSION-CONTROL-APP widget tree until :SIDE2 is entered
or laid out, preserving single-tab-view Workbench startup invariants and zero idle overhead."))

(defun %pop-out-side2-mission-control ()
  "Open or focus the standalone Side2 Mission Control window."
  (invoke-command 'open-side2-mission-control nil))

(defun %register-mounted-control (view)
  "Register VIEW in *MOUNTED-CONTROLS* once it is attached to a live UI root."
  (when (and view (ui-root-of view) (not (member view *mounted-controls*)))
    (let ((mc (embedded-control view)))
      (unless *mounted-controls*
        (generix.session:register-session-poller :side2-view-cleanup 'prune-controls))
      (push view *mounted-controls*)
      (setf (closed-p mc) nil (seen-generation mc) -1)))
  view)

(defun %ensure-side2-host-mounted (host)
  "Lazily instantiate and attach the embedded Mission Control view inside HOST."
  (when host
    (let ((view (side2-host-view host)))
      (unless view
        (setf view (make-side2-workbench-view :on-pop-out #'%pop-out-side2-mission-control
                                              :auto-connect-p nil)
              (side2-host-view host) view)
        (ui-attach host view))
      (%register-mounted-control view))))

(defmethod ui-layout :before ((host side2-workbench-host) x y w h)
  (declare (ignore x y w h))
  (%ensure-side2-host-mounted host))

(defun %workbench-side2-mc (wb-app)
  "Return the mounted embedded MISSION-CONTROL-APP inside WB-APP, or NIL."
  (let* ((root (and wb-app (ui-app-root wb-app)))
         (host (and root (ui-find-node root :side2-workbench-host)))
         (view (and host (side2-host-view host))))
    (and view (embedded-control view))))

(defun %build-side2-workbench-header (app)
  "Build the Super-Workbench action header for the built-in :SIDE2 mode."
  (make-instance
   'ui-hstack :padding 4 :gap 6
   :children
   (list (make-instance 'ui-label :text "Side2 Mission Control" :weight 1)
         (make-instance 'ui-button
                        :id :side2-detach-host
                        :label "DETACH HOST"
                        :hint "Open active Side2 host in a scoped detached window"
                        :on-click (lambda () (detach-side2-host (%workbench-side2-mc app))))
         (make-instance 'ui-button
                        :id :side2-detach-space
                        :label "DETACH SPACE"
                        :hint "Open active Side2 Space in a scoped detached window"
                        :on-click (lambda () (detach-side2-space (%workbench-side2-mc app))))
         (make-instance 'ui-button
                        :id :side2-detach-tab
                        :label "DETACH TAB"
                        :hint "Open active Side2 Tab in a scoped detached window"
                        :on-click (lambda () (detach-side2-tab (%workbench-side2-mc app))))
         (make-instance 'ui-button
                        :id :side2-detach-agent
                        :label "DETACH AGENT"
                        :hint "Open active Side2 Agent/Terminal in a minimal detached window"
                        :on-click (lambda () (detach-side2-agent (%workbench-side2-mc app))))
         (make-instance 'ui-button
                        :id :side2-pop-out
                        :label "DETACH"
                        :hint "Open Side2 Mission Control in its own standalone window"
                        :on-click #'%pop-out-side2-mission-control))))

(defun %build-side2-workbench-body (app)
  "Build the lazy host container for the built-in :SIDE2 mode.
Interactive desktop sessions auto-connect on Workbench open so the rail badge
tracks live agents; the heavy Mission Control subtree mounts on first entry or layout."
  (declare (ignore app))
  (when generix.settings:*auto-save-config-p*
    (ensure-side2-connection))
  (make-instance 'side2-workbench-host))

(defun %enter-side2-workbench-mode (app)
  "Ensure the embedded Side2 view is mounted, connect when auto-connect is enabled, and sync."
  (ensure-side2-connection)
  (let* ((root (and app (ui-app-root app)))
         (host (and root (ui-find-node root :side2-workbench-host))))
    (when host
      (%ensure-side2-host-mounted host)))
  (side2-workbench-poll))

(defun %side2-workbench-badge-cb (app)
  "Workbench rail badge callback delegating to SIDE2-WORKBENCH-BADGE."
  (declare (ignore app))
  (side2-workbench-badge))

(defun %side2-workbench-poll-cb (app)
  "Workbench poll callback delegating to SIDE2-WORKBENCH-POLL."
  (declare (ignore app))
  (side2-workbench-poll))

(defun register-builtin-side2-workbench-mode ()
  "Register :SIDE2 as a built-in Super-Workbench mode."
  (let ((generix.workbench::*registering-builtins* t))
    (generix.workbench:define-workbench-mode :side2
      :label "Side2"
      :icon :side2
      :order 60
      :key-chord "Ctrl+Alt+S"
      :description "Ctrl+Alt+S · Side2 Mission Control embedded inside Generix Super-Workbench."
      :badge-fn #'%side2-workbench-badge-cb
      :header-builder #'%build-side2-workbench-header
      :body-builder #'%build-side2-workbench-body
      :on-enter #'%enter-side2-workbench-mode
      :poll-fn #'%side2-workbench-poll-cb)))

(register-builtin-side2-workbench-mode)
