;;;; On-demand actions for one Meta-Run result. Keep the source's activation
;;;; semantics, expose typed objects to the existing presentation command set.
(in-package #:generix.atlas)

;; A provider's payload can be a closure, a private ID or an entire live model.
;; Give the Inspector detached metadata. Never pass through a chat message,
;; its identifiers or any of the callbacks that can reach the original entry.
(defstruct result-info source title location)

(defmethod present-object ((info result-info))
  (values 'presentation-object (result-info-title info)))

(defmethod inspect-object ((info result-info) pane)
  (win:pane-text-line pane (result-info-title info))
  (win:pane-text-line pane (format nil "Atlas source  ~A" (result-info-source info)))
  (when (result-info-location info)
    (win:pane-text-line pane (result-info-location info))))

(defun file-target (path)
  ;; Never treat a Handbook page ID, URL or a custom provider's arbitrary
  ;; string as a filename. Resolve on demand, outside ranking and paint.
  (when (and (pathnamep path) (uiop:absolute-pathname-p path))
    (handler-case
        (when (equal path (truename path))
          (let ((entry (fb:intern-fs-entry path)))
            (when (generix.shelf:describe-item entry) entry)))
      (file-error () nil)
      (sb-posix:syscall-error () nil))))

(defun action-target (item)
  (let ((obj (p:palette-item-object item)) (source (p:palette-item-provider-id item)))
    (or (cond
          ((typep item 'p::passage-item)
           (case source
             (:buffers (second (p::passage-key item)))
             ((:notes :folders) (file-target obj))))
          ((and (eq :win (p:palette-item-kind item)) (typep obj 'generix.tier1:surface-entry)) obj)
          ((typep obj '(or command-descriptor application-descriptor protocol-descriptor
                           setting-descriptor keymap-descriptor ed:editor-buffer))
           obj)
          ((member (p:palette-item-kind item) '(:file :doc)) (file-target obj)))
        (make-result-info
         :source (or source (p:palette-item-kind item)) :title (p:palette-item-label item)
         :location (when (typep item 'p::passage-item)
                     (case source
                       (:side2 (format nil "Line ~D in the message" (1+ (fifth (p::passage-key item)))))
                       (:handbook (format nil "Chapter  ~A" obj))))))))

(defun target-current-p (item target stamp engine)
  (and (or (not (p::window-candidate-p item))
           (let ((entry (p::candidate-window-entry engine item)))
             (and entry (generix.tier1:surface-entry-active-p entry)
                  (or (not (eq :win (p:palette-item-kind item))) (eq entry target)))))
       (or (not (typep item 'p::passage-item))
           (not (p::passage-current-p item)) (funcall (p::passage-current-p item)))
       (typecase target
         (fb:fs-entry (and (eq target (generix.shelf:resolve-item stamp))
                           (equal (fb:entry-path target) (ignore-errors (truename (fb:entry-path target))))))
         (command-descriptor (eq target (find-command (command-name target))))
         (application-descriptor (eq target (find-application (application-name target))))
         (setting-descriptor (eq target (find-setting (setting-name target))))
         (protocol-descriptor (eq target (find-protocol (protocol-name target))))
         (keymap-descriptor (eq target (find-keymap (keymap-name target))))
         (ed:editor-buffer (or (typep item 'p::passage-item) (member target (editor-buffers))
                               (member target (workbench-buffers))))
         (t t))))

(defun applicable-actions (target ptype)
  ;; The command accepts FS-ENTRY, but the studio only loads cartridges.
  (let ((commands (pm:presentation-menu-applicable-commands ptype)))
    (if (and (typep target 'fb:fs-entry) (not (fb::rom-file-entry-p target)))
        (remove 'fb::open-in-gbc-studio commands :key #'command-name)
        commands)))

(defun copy-path (target)
  (let ((session generix.session:*active-session*))
    (when (generix.hal:copy-clipboard-text (generix.session:session-backend session)
                                           (sb-ext:native-namestring (fb:entry-path target)) :history nil)
      (generix.shelf:record-use target session))))

(defun action-rows (app win engine item target ptype stamp)
  (let ((rows nil))
    (labels ((add (id text fn &optional hint key)
               (push (make-instance 'pm:presentation-menu-item :id id :label text
                                    :action fn :shortcut hint :key key) rows))
             (finish (fn)
               (lambda () (when (p::dismiss-meta-run win engine) (funcall fn))))
             (activate (&key bring chat)
               (p:meta-run-execute-selected app win engine :selected-only-p t
                                            :force-raw-p bring :ctrl-p chat)))
      (push (make-instance 'pm:presentation-menu-item
              :id :atlas :kind :header :enabled-p nil
              :label (generix.canvas:truncate-text (p:palette-item-label item) 32)
              :shortcut (or (p:palette-item-badge item) (p:candidate-badge (p:palette-item-kind item))))
            rows)
      (add :atlas-open (if (and (typep item 'p::passage-item) (p::passage-whole-fn item))
                           "Open passage" (p::atlas-action-label item))
           #'activate "Enter")
      (cond
        ((p::chat-passage-p item)
         (add :show-chat "Show in Chat" (lambda () (activate :chat t)) "Ctrl+Enter" '(#xff0d 4)))
        ((and (typep item 'p::passage-item) (p::passage-whole-fn item))
         (add :whole "View whole document" (finish (p::passage-whole-fn item))))
        ((and (p::window-candidate-p item) (not (p::parked-window-candidate-p item)))
         (add :bring "Pull to this display" (lambda () (activate :bring t)) "Shift+Enter" '(#xff0d 1))))
      (push (make-instance 'pm:presentation-menu-item :kind :separator :enabled-p nil) rows)
      (dolist (descriptor (applicable-actions target ptype))
        (let ((name (command-name descriptor)) (original descriptor))
          (push (make-instance 'pm:presentation-menu-item
                  :id name :kind :command :command name :label (pm::%command-display-label name)
                  :action (lambda ()
                            ;; A command can be redefined while the menu is up.
                            (when (and (eq original (find-command name))
                                       (p::dismiss-meta-run win engine))
                              (invoke-command name target))))
                rows)))
      (unless (member (p:palette-item-kind item) '(:proto :setting :keymap))
        (add :inspect "Inspect result" (finish (lambda () (invoke-command 'inspect-anything target)))))
      (when (typep target 'fb:fs-entry)
        (add :copy "Copy path" (finish (lambda () (copy-path target)))))
      (when stamp
        (add :pin "Pin to Shelf" (finish (lambda () (generix.shelf:pin-object target)))))
      (add :cancel "Cancel" (constantly nil) "Esc" '(#xffc1 0))
      (nreverse rows))))

(defun open-actions (app item)
  (let* ((session generix.session:*active-session*) (win (p:meta-run-window))
         (engine (and session (generix.session:session-engine session))))
    (when (and engine win (eq app (win:native-window-app win)))
      (let* ((root (ui:ui-app-root app)) (button (p::atlas-actions app))
             (entry (win:window-entry win)) (query (p:meta-run-query app))
             (target (action-target item)) (stamp (generix.shelf:describe-item target))
             (ptype (pm:presentation-menu-resolve-ptype target)))
        (flet ((current-p ()
                 (let ((selected (nth (p:meta-run-selected-index app) (p:meta-run-results app))))
                   (and (eq win (p:meta-run-window)) (equal query (p:meta-run-query app))
                        (p::atlas-actionable-p app selected)
                        (or (eq item selected)
                            (and (typep item 'p::passage-item) (typep selected 'p::passage-item)
                                 (equal (p::passage-key item) (p::passage-key selected))
                                 (equal (p:palette-item-detail item) (p:palette-item-detail selected))))
                        (target-current-p item target stamp engine)))))
          (unless (current-p)
            (return-from open-actions (stale-live-result)))
          (setf (p::atlas-navigated-p app) t)
          (generix.session:open-presentation-menu
           session (+ (generix.tier1:surface-entry-x entry) (ui:ui-draw-x button root))
           (+ (generix.tier1:surface-entry-y entry) (ui:ui-draw-y button root) (ui:ui-h button) 2)
           target ptype :label (p:palette-item-label item) :validate #'current-p
           :actions (action-rows app win engine item target ptype stamp)))))))

(defun reconcile-actions (&optional closing)
  ;; Drop callbacks holding passages as soon as the source is withdrawn.
  (let* ((session generix.session:*active-session*)
         (menu (and session (generix.session:session-presentation-menu session)))
         (items (when menu (pm:presentation-menu-items menu))))
    (when (and (plusp (length items)) (eq :atlas (pm:presentation-menu-item-id (aref items 0)))
               (pm::%menu-validate menu)
               (or closing (not (funcall (pm::%menu-validate menu)))))
      (generix.session:close-presentation-menu session))))

(defmethod win:app-window-closing :after ((app p:meta-run-app) win)
  (declare (ignore win))
  (reconcile-actions t))

(setf p::*atlas-actions-function* #'open-actions)
