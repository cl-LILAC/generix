(in-package #:generix.side2)

;;; Workbench continuations receive (object problem) for edits, or one event
;;; for notifications. The shared client handles correlation and disconnects.
(defun %id (object key)
  (cl-side2:parse-u64-id (or (cl-side2:jget object key) 0)))

(defun %request (endpoint continuation operation args &optional project raw-error-p)
  (let ((client (and endpoint (cl-endpoint-client endpoint))) (done nil))
    (unless (and client (eq (endpoint-state endpoint) :connected))
      (return-from %request (%refuse continuation "side2d is not connected")))
    (labels ((finish (value problem)
               (unless done
                 (setf done t)
                 (when continuation
                   (handler-case (funcall continuation value problem)
                     (error (e) (warn "Workbench callback failed: ~A" e))))))
             (fail (condition) (finish nil (if raw-error-p condition (princ-to-string condition))))
             (success (&rest result)
               (handler-case
                   ;; A projection can report an unchanged model without
                   ;; suppressing its caller's completion or error handling.
                   (multiple-value-bind (value change) (if project (apply project result) t)
                     (finish value nil)
                     (unless (eq change :unchanged) (%touch)))
                 (error (e) (fail e)))))
      (handler-case
          (progn (apply operation client (append args (list :on-success #'success :on-error #'fail))) t)
        (error (e) (fail e) (values nil (princ-to-string e)))))))

(defun %event-callback (fn)
  (when fn
    (lambda (value problem)
      (funcall fn (cond (problem (list :kind :error :message problem))
                        ((consp value) value)
                        (t (list :kind :ack)))))))

(defun %edit-identity (daemon result op)
  ;; Never retain a command, title or other edit arguments in a receipt.
  (let ((key (when (hash-table-p result)
               (find-if (lambda (field) (cl-side2:jget result field))
                        '("session_id" "tab_id" "space_id")))))
    (list (side2-daemon-id daemon) key (and key (ignore-errors (%id result key))) op)))

(defun %reconcile-edits (ep)
  ;; Only call after projecting an authoritative workspace.get for this link.
  (let ((daemon (endpoint-daemon ep)))
    (when (and daemon (saved-edits ep))
      (setf (endpoint-message ep)
            (if (every
                 (lambda (receipt)
                   (destructuring-bind (owner key id op) receipt
                     (declare (ignore op))
                     (and (= owner (side2-daemon-id daemon))
                          (cond ((not id) t)
                                ((equal key "space_id") (side2-find-space daemon id))
                                ((equal key "tab_id") (side2-find-tab daemon id))
                                ((equal key "session_id") (side2-find-terminal daemon id))))))
                 (saved-edits ep))
                "Saved. Workspace refreshed."
                "Saved earlier. The workspace has changed since then.")
            (saved-edits ep) nil)
      (%touch))))

(defun %workspace-edit (daemon continuation op args &optional lookup applied-p)
  ;; The mutation and its readback have independent outcomes. A committed
  ;; result is never reported as a rejected create, even across reconnects.
  (let* ((ep (side2-daemon-endpoint daemon))
         (client (cl-endpoint-client ep))
         (revision (side2-daemon-workspace-rev daemon))
         (previous (find op (saved-edits ep) :key #'fourth)))
    (labels ((finish (value problem)
               (when continuation (funcall continuation value problem)))
             (saved (identity)
               (pushnew identity (saved-edits ep) :test #'equal)
               (setf (endpoint-message ep) "Saved. Refresh pending.")
               (%touch)
               (finish :committed (endpoint-message ep)))
             (readback (result receipt)
               (%request ep
                         (lambda (value problem)
                           (declare (ignore problem))
                           (if value
                               (finish value (when (eq value :committed) (endpoint-message ep)))
                               (saved receipt)))
                         #'cl-side2:get-workspace nil
                         (lambda (snapshot)
                           (unless (and (eq client (cl-endpoint-client ep))
                                        (eq daemon (endpoint-daemon ep))
                                        (hash-table-p snapshot)
                                        (vectorp (cl-side2:jget snapshot "tabs"))
                                        (vectorp (cl-side2:jget snapshot "spaces")))
                             (error "Workspace refresh incomplete"))
                           (%cl-project-workspace daemon (cl-side2:client-fleet client))
                           (%reconcile-edits ep)
                           (cond ((not result) :committed)
                                 (lookup (funcall lookup result))
                                 (t t))))))
      (if previous
          ;; The first repeat after a failed refresh only reconciles. Use the
          ;; exact owner and ID even if another item has the same name.
          (readback nil previous)
          (%request ep (lambda (result problem)
                         ;; side2d can send workspace.updated before the ack.
                         ;; A newer projection on this connection can confirm
                         ;; a selection without fetching the workspace again.
                         (cond ((not result) (finish nil problem))
                               ((and applied-p (null (saved-edits ep))
                                     (eq client (cl-endpoint-client ep))
                                     (eq daemon (endpoint-daemon ep))
                                     (> (side2-daemon-workspace-rev daemon) revision)
                                     (funcall applied-p))
                                (finish (funcall lookup result) nil))
                               (t (readback result (%edit-identity daemon result op)))))
                    op args #'identity)))))

(defun side2-create-space (endpoint name &key (cwd "") continuation)
  "Create a Space on ENDPOINT and return it through CONTINUATION."
  (let ((daemon (endpoint-daemon endpoint)) (issue (%name-problem name "Space name")))
    (cond (issue (%refuse continuation issue))
          ((not daemon) (%refuse continuation "side2d is not connected"))
          ((not (and (stringp cwd) (or (zerop (length cwd)) (char= #\/ (char cwd 0)))))
           (%refuse continuation "the working directory must be an absolute path"))
          (t (%workspace-edit daemon continuation #'cl-side2:create-space (list name :cwd cwd)
                              (lambda (res) (side2-find-space daemon (%id res "space_id"))))))))

(defun side2-rename-space (space name &optional continuation)
  "Rename SPACE without changing its contents."
  (let ((issue (%name-problem name "Space name")))
    (if issue (%refuse continuation issue)
        (%workspace-edit (side2-object-daemon space) continuation #'cl-side2:rename-space
                         (list (side2-object-id space) name) (constantly space)))))

(defun side2-select-space (space &optional continuation)
  "Select SPACE on the owning daemon."
  (%workspace-edit (side2-object-daemon space) continuation #'cl-side2:select-space
                   (list (side2-object-id space)) (constantly space)))

(defun side2-delete-space (space &optional continuation)
  "Remove SPACE and its tabs."
  (%workspace-edit (side2-object-daemon space) continuation #'cl-side2:delete-space
                   (list (side2-object-id space))))

(defun side2-create-terminal (daemon &key (cwd "") (cols 80) (rows 24) template argv continuation)
  "Start an independent terminal session."
  (%request (side2-daemon-endpoint daemon) continuation #'cl-side2:create-terminal
            (list :cwd cwd :cols cols :rows rows :argv (or argv (side2-template-argv template)))
            (lambda (res) (%ensure-terminal daemon (%id res "session_id")))))

(defun %request-terminal-close (terminal signal continuation &key raw-error-p)
  (%request (side2-daemon-endpoint (side2-object-daemon terminal)) continuation
            #'cl-side2:close-terminal (list (side2-object-id terminal) :signal signal) nil raw-error-p))

(defun side2-close-terminal (terminal &key (signal 0) continuation)
  "Close the terminal session."
  (%request-terminal-close terminal signal continuation))

(defun side2-clear-terminal-flags (terminal &optional continuation)
  "Clear attention on the daemon as well as in the UI."
  (%request (side2-daemon-endpoint (side2-object-daemon terminal)) continuation
            #'cl-side2:clear-flags (list (side2-object-id terminal))
            (lambda (res)
              (declare (ignore res))
              (setf (side2-terminal-attention-p terminal) nil (side2-terminal-unread-p terminal) nil)
              t)))

(defun side2-rename-terminal-protocol (terminal name &optional continuation)
  "Change the name of a terminal on side2d."
  (%workspace-edit (side2-object-daemon terminal) continuation #'cl-side2:rename-terminal
                   (list (side2-object-id terminal) name) (constantly terminal)))

(defun %node-json (node)
  (if (>= (layout-node-origin node) 0)
      (cl-side2:jhash "origin" (layout-node-origin node))
      (cl-side2:jhash "kind" (string-downcase (layout-node-kind node))
                      "session_id" (cl-side2:format-u64-id (layout-node-session-id node))
                      "buffer_id" (cl-side2:format-u64-id (layout-node-buffer-id node)))))

(defun side2-create-tab (space &key (title "shell") (cwd (side2-space-cwd space))
                                 terminal buffer template argv continuation)
  "Create a tab containing an existing session, an editor or a new shell."
  (let* ((daemon (side2-object-daemon space))
         (item (or terminal buffer)) (issue (%name-problem title "Tab title")))
    (when issue (return-from side2-create-tab (%refuse continuation issue)))
    (when (and item (not (eq daemon (side2-object-daemon item))))
      (return-from side2-create-tab (%refuse continuation "Tab contents belong to a different daemon")))
    (%workspace-edit
     daemon continuation (if item #'cl-side2:create-tab #'cl-side2:create-shell-tab)
     (list* (side2-object-id space) :title title :cwd cwd
            (cond (terminal (list :session-id (side2-object-id terminal)))
                  (buffer (list :nodes (vector (%node-json (make-layout-node
                                                            :kind :editor :buffer-id (side2-object-id buffer))))))
                  (t (list :template (or (%normalize-template-name template) "shell") :argv argv))))
     (lambda (res) (side2-find-tab daemon (%id res "tab_id"))))))

(defun side2-close-tab (tab &optional continuation)
  "Close TAB through the shared client."
  (unless (%tab-current-p tab)
    (return-from side2-close-tab (%refuse continuation "That tab is gone")))
  (%workspace-edit (side2-object-daemon tab) continuation #'cl-side2:close-tab
                   (list (side2-object-id tab))))

(defun side2-select-tab (tab &optional continuation)
  "Activate TAB within its space."
  (let ((space (side2-tab-space tab)))
    (%workspace-edit (side2-object-daemon tab) continuation #'cl-side2:select-tab
                     (list (side2-object-id space) (side2-object-id tab)) (constantly tab)
                     (lambda () (and (%tab-current-p tab) (eq (side2-space-active-tab space) tab))))))

(defun side2-update-tab-layout (tab layout &key active-leaf title (pinned :keep) cwd template continuation)
  "Apply a flat shell edit against the current workspace revision."
  (declare (ignore cwd template))
  (let ((daemon (side2-object-daemon tab)) (idx (or active-leaf (side2-tab-active-leaf tab))))
    (unless (and (%tab-current-p tab) (side2-layout-valid-p layout) (%layout-leaf-p layout idx))
      (return-from side2-update-tab-layout (%refuse continuation "Invalid or obsolete shell layout")))
    (%workspace-edit daemon continuation #'cl-side2:update-tab
                     (list (side2-object-id tab) (side2-daemon-workspace-rev daemon)
                           (map 'vector #'%node-json layout) idx :title title
                           :pinned (unless (eq pinned :keep) (if pinned :true :false)))
                     (constantly tab))))

(defun side2-add-shell (target &key terminal buffer cwd template argv continuation)
  "Append a shell or existing item to TARGET's tab."
  (let* ((pane (when (typep target 'side2-pane) target))
         (tab (if pane (side2-pane-tab pane) target))
         (item (or terminal buffer)))
    (unless (and (typep tab 'side2-tab) (%tab-current-p tab)
                 (or (null pane) (%pane-current-p pane)))
      (return-from side2-add-shell (%refuse continuation "Select a tab first")))
    (when (and item (not (eq (side2-object-daemon item) (side2-object-daemon tab))))
      (return-from side2-add-shell (%refuse continuation "Item belongs to a different daemon")))
    (if item
        (multiple-value-bind (nodes active)
            (side2-layout-append (side2-tab-layout tab)
                                 (if buffer (make-layout-node :kind :editor :buffer-id (side2-object-id buffer))
                                     (make-layout-node :session-id (side2-object-id terminal))))
          (side2-update-tab-layout tab nodes :active-leaf active :continuation continuation))
        (%workspace-edit (side2-object-daemon tab) continuation #'cl-side2:add-shell
                         (list (side2-object-id tab) :cwd (if (plusp (length cwd)) cwd (%tab-cwd tab pane))
                               :argv (or argv (side2-template-argv template)))
                         (constantly tab)))))

(defun side2-close-shell (pane &optional continuation)
  "Remove PANE. Closing the last shell closes its tab."
  (unless (%pane-current-p pane)
    (return-from side2-close-shell (%refuse continuation "That shell is gone")))
  (let* ((tab (side2-pane-tab pane)) (layout (side2-tab-layout tab)))
    (if (= 1 (length layout))
        (side2-close-tab tab continuation)
        (multiple-value-bind (nodes idx)
            (side2-layout-remove layout (side2-pane-index pane) (side2-tab-active-leaf tab))
          (side2-update-tab-layout tab nodes :active-leaf idx :continuation continuation)))))

(defun side2-close-pane (pane &optional continuation)
  "Remove PANE from its tab."
  (side2-close-shell pane continuation))

(defun side2-select-shell (target &key (select-tab t) continuation)
  "Make TARGET active and optionally select its tab."
  (let* ((pane (typecase target (side2-terminal (side2-terminal-pane target)) (side2-pane target)))
         (tab (and pane (side2-pane-tab pane))))
    (unless (and tab (%pane-current-p pane))
      (return-from side2-select-shell (%refuse continuation "That shell is gone")))
    (%workspace-edit
     (side2-object-daemon tab)
     (lambda (ok error)
       (if (and ok (not (eq ok :committed)) select-tab (not (eq tab (side2-space-active-tab (side2-tab-space tab)))))
           (side2-select-tab tab continuation)
           (when continuation (funcall continuation ok error))))
     #'cl-side2:select-shell
     (let ((term (side2-pane-terminal pane)))
       (if term
           (list (side2-object-id tab) :session-id (side2-object-id term))
           (list (side2-object-id tab) :index (side2-pane-index pane))))
     (constantly tab)
     (lambda () (and (%pane-current-p pane) (side2-pane-active-p pane))))))

(defun %select-view-pane (pane)
  "Sync a view change, keeping only the last queued choice in each space."
  (let* ((tab (side2-pane-tab pane))
         (space (and tab (side2-tab-space tab)))
         (daemon (and tab (side2-object-daemon tab))))
    (when (and space daemon (%pane-current-p pane) (side2-daemon-live-p daemon)
               (or (side2-cl-endpoint-p (side2-daemon-endpoint daemon))
                   (and (side2-layout-available-p) (side2-tab-editable-p tab))))
      ;; Even the currently active pane must supersede an outstanding
      ;; request. Recheck the final choice against the resulting workspace.
      (flet ((finished (value problem)
               (declare (ignore value problem))
               (let ((next (shiftf (%pending-pane-selection space) nil)))
                 (when (and next (not (eq next pane))
                            (eq space (side2-tab-space (side2-pane-tab next))))
                   (%select-view-pane next)))))
        (cond ((%pending-pane-selection space) (setf (%pending-pane-selection space) pane))
              ((not (side2-pane-active-p pane))
               (setf (%pending-pane-selection space) pane)
               (side2-select-shell pane :continuation #'finished))
              ((not (eq tab (side2-space-active-tab space)))
               (setf (%pending-pane-selection space) pane)
               (side2-select-tab tab #'finished)))))))

(defun side2-fetch-image (target path &key (cwd "") (max-bytes (* 2 1024 1024)) continuation)
  "Ask TARGET for an inline image."
  (let ((daemon (%transcript-daemon target)))
    (%request (and daemon (side2-daemon-endpoint daemon)) (%event-callback continuation)
              #'cl-side2:fetch-image (list path :cwd cwd :max-bytes max-bytes)
              (lambda (bytes meta)
                (list :kind :image-data :path path :octets bytes
                      :mime-type (cl-side2:jget meta "mime_type") :mtime-ms (%id meta "mtime_ms"))))))

;;; Desktop review. Only watched files retain text. Coalesce invalidations
;;; in the poll loop, and don't request details for unrelated buffers.
(defun side2-reviewer-available-p ()
  "The local WebSocket desktop protocol includes review operations."
  (some (lambda (ep) (and (cl-endpoint-client ep)
                          (cl-side2:client-desktop-p (cl-endpoint-client ep)))) *endpoints*))

(defun %buffer-properties (obj)
  (list :id (%id obj "id") :path (cl-side2:jget obj "path")
        :dirty (cl-side2:jtruthy (cl-side2:jget obj "dirty")) :revision (%id obj "revision")))

(defun %snapshot (daemon obj)
  (%apply-buffer-text daemon
                      (list* :text (sb-ext:string-to-octets (cl-side2:jget obj "text") :external-format :utf-8)
                             :truncated (cl-side2:jtruthy (cl-side2:jget obj "truncated"))
                             (%buffer-properties obj)))
  (side2-find-buffer daemon (%id obj "id")))

(defun %review-items (items fields)
  (loop for item across items
        collect (loop for (key field) on fields by #'cddr
                      append (list key (cl-side2:jget item field)))))

(defun %apply-review (daemon id op obj)
  (let ((items (cl-side2:jget obj "items")))
    (ecase op
      (:get (%snapshot daemon obj))
      (:highlights
       (let ((spans (make-array (* 3 (length items)))))
         (loop for span across items for i from 0 by 3
               do (setf (aref spans i) (aref span 0)
                        (aref spans (+ i 1)) (aref span 1)
                        (aref spans (+ i 2)) (when (< -1 (aref span 2) (length *highlight-kinds*))
                                               (aref *highlight-kinds* (aref span 2)))))
         (%apply-highlights daemon (list :id id :revision (%id obj "revision") :spans spans))))
      (:diagnostics
       (%apply-diagnostics daemon (list :id id :items
                                       (%review-items items '(:line "line" :column "column"
                                                              :end-line "end_line" :end-column "end_column"
                                                              :severity "severity" :message "message")))))
      (:annotations
       (%apply-annotations daemon (list :id id :items (%review-items items '(:line "line" :text "text")))))
      (:proposals
       (%apply-proposals
        daemon
        (list :id id :items
              (loop for proposal across items
                    collect (list :proposal-id (%id proposal "proposal_id")
                                  :label (cl-side2:jget proposal "label")
                                  :hunks (loop for h across (cl-side2:jget proposal "hunks")
                                               collect (list :start (%id h "start") :end (%id h "end")
                                                             :index (%id h "index")
                                                             :replacement
                                                             (sb-ext:string-to-octets
                                                              (cl-side2:jget h "replacement")
                                                              :external-format :utf-8)))))))))))

(defun %refresh-buffer (buffer)
  (let* ((daemon (side2-object-daemon buffer)) (id (side2-object-id buffer))
         (ep (side2-daemon-endpoint daemon)))
    (dolist (operation (if (side2-buffer-watched-p buffer)
                          '(:get :highlights :proposals :diagnostics :annotations) '(:proposals)))
      (let ((op operation))
        (%request ep
                  (lambda (result problem)
                    (when (and (eq buffer (side2-find-buffer daemon id))
                               (or (eq op :proposals) (side2-buffer-watched-p buffer)))
                      (cond (result (%apply-review daemon id op result))
                            ((and problem (eq op :get))
                             (%apply-buffer-text daemon (list :id id :missing t))))))
                  #'cl-side2:review-request (list op :buffer-id id) #'identity)))))

(defun %refresh-buffers (ep &optional changed)
  (let ((daemon (endpoint-daemon ep)))
    (%request ep nil #'cl-side2:review-request '(:list)
              (lambda (result)
                (%apply-buffers daemon (list :items (map 'list #'%buffer-properties
                                                         (cl-side2:jget result "buffers"))))
                (dolist (b (side2-daemon-buffers daemon))
                  (when (or (null changed) (member (side2-object-id b) changed))
                    (%refresh-buffer b)))
                (%cl-project-workspace daemon (cl-side2:client-fleet (cl-endpoint-client ep)))
                t))))

(defun side2-watch-buffer (buffer)
  "Keep the buffer's text and review details current."
  (unless (side2-daemon-live-p (side2-object-daemon buffer))
    (return-from side2-watch-buffer (values nil "side2d is not connected")))
  (setf (side2-buffer-watched-p buffer) t)
  (unless (side2-buffer-octets buffer) (setf (side2-buffer-text-state buffer) :loading))
  (%refresh-buffer buffer)
  (%bump buffer)
  (%touch)
  t)

(defun side2-open-buffer (endpoint path &optional continuation)
  "Open PATH in the daemon and return the corresponding review buffer."
  (%request endpoint continuation #'cl-side2:review-request (list :open :path path)
            (lambda (res) (%snapshot (endpoint-daemon endpoint) res))))

(defun side2-resolve-hunk (hunk accept &optional continuation)
  "Accept or reject a pending hunk, without saving the file."
  (unless (side2-hunk-open-p hunk)
    (return-from side2-resolve-hunk (values nil "that hunk is no longer pending")))
  (let ((buffer (side2-hunk-buffer hunk)))
    (setf (side2-hunk-status hunk) (if accept :accepting :rejecting)
          (side2-hunk-note hunk) "")
    (%bump buffer)
    (%request (side2-daemon-endpoint (side2-object-daemon buffer))
              (lambda (ok problem)
                (setf (side2-hunk-status hunk) (if ok (if accept :accepted :rejected) :open)
                      (side2-hunk-note hunk) (or problem ""))
                (%bump buffer)
                (when continuation (funcall (%event-callback continuation) ok problem)))
              #'cl-side2:review-request
              (list :resolve :buffer-id (side2-object-id buffer)
                    :proposal-id (side2-object-id (side2-hunk-proposal hunk))
                    :index (side2-hunk-index hunk) :accept accept))))

(defun %peer-fields (obj)
  (flet ((field (k) (or (cl-side2:jget obj k) "")))
    (list :id (field "id") :label (field "label") :ssh (field "ssh")
          :state (or (find (field "state") '(:connected :connecting :reconnecting)
                           :test #'string-equal) :disconnected)
          :active-target (field "active_target") :transport (field "transport")
          :error (field "error") :rtt-ms (%id obj "rtt_ms") :daemon-id (%id obj "daemon_id")
          :protocol-version (%id obj "protocol_version") :capabilities (%id obj "capabilities"))))

(defun side2-list-fleet-peers (&optional (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Refresh the fleet list reported by the hub."
  (%request endpoint (%event-callback continuation) #'cl-side2:fleet-request '(:list)
            (lambda (result)
              (let ((event (list :kind :fleet-peers :full t
                                 :peers (loop for h across (cl-side2:jget result "hosts")
                                              unless (cl-side2:jtruthy (cl-side2:jget h "local"))
                                                collect (%peer-fields h)))))
                (values event (unless (%apply-fleet-peers endpoint event) :unchanged))))))

(defun %peer-edit (endpoint continuation args)
  (%request endpoint (%event-callback continuation) #'cl-side2:fleet-request args
            (lambda (reply) (declare (ignore reply)) (side2-list-fleet-peers endpoint) t)))

(defun side2-upsert-fleet-peer (id ssh &key label (auto-connect t)
                                   (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Register or update a fleet peer."
  (%peer-edit endpoint continuation (list :upsert :id id :ssh ssh :label label :auto-connect auto-connect)))

(defun side2-remove-fleet-peer (id &key (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Remove a registered peer."
  (%peer-edit endpoint continuation (list :remove :id id)))

(defun side2-reconnect-fleet-peer (id &key (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Reconnect an existing fleet peer."
  (%peer-edit endpoint continuation (list :reconnect :id id)))

(defun %refresh-endpoint (ep &key initial)
  (let ((client (cl-endpoint-client ep)))
    (when (and client (eq :connected (endpoint-state ep)) (not (refreshing ep)))
      (let ((count 0))
        (labels ((refresh (fn &rest args)
                   (incf count)
                   (%request ep (lambda (ok problem)
                                  (when (and ok (eq fn #'cl-side2:get-workspace)
                                             (eq client (cl-endpoint-client ep)) (saved-edits ep))
                                    (%cl-project-workspace (endpoint-daemon ep)
                                                           (cl-side2:client-fleet client))
                                    (%reconcile-edits ep))
                                  (when problem (setf (endpoint-message ep) problem))
                                  (when (zerop (decf count))
                                    (setf (refreshing ep) nil)
                                    (when (and (eq client (cl-endpoint-client ep))
                                               (cl-side2:client-connected-p client))
                                      (%cl-project-full-fleet ep)
                                      (%touch))))
                             fn args)))
          (setf (refreshing ep) t)
          (when (or (not initial) (saved-edits ep) (typep ep 'side2-fleet-endpoint))
            (refresh #'cl-side2:get-workspace)
            (refresh #'cl-side2:list-terminals))
          (refresh #'cl-side2:list-prompts)
          (when (cl-side2:client-desktop-p client)
            (refresh #'cl-side2:list-agents)
            (%refresh-buffers ep)
            (when (side2-fleet-mesh-available-p ep) (side2-list-fleet-peers ep)))
          t)))))

(defun %restore-subscriptions (ep)
  (let ((client (cl-endpoint-client ep)))
    (maphash (lambda (sid grid)
               (remhash sid (terminal-errors ep))
               (cl-side2:attach-terminal client sid :sizing-policy "observer" :binary-frames-p t
                                         :on-error (%terminal-failure ep sid grid)))
             (cl-endpoint-grids ep))
    (maphash (lambda (sid token)
               (declare (ignore token))
               (cl-side2:subscribe-transcript client sid))
             (cl-endpoint-transcript-subs ep))))

(sb-alien:define-alien-routine ("side2_grid_set_scrollback" %grid-set-scrollback) sb-alien:int
  (handle (sb-alien:unsigned 64)) (total (sb-alien:unsigned 64)) (start (sb-alien:unsigned 64))
  (lines sb-sys:system-area-pointer) (count sb-alien:unsigned-int))

(defun %install-history (grid session)
  ;; The painter copies UTF-8 synchronously. Pin a single packed payload.
  (let* ((lines (cl-side2:session-scrollback-rows session)) (count (length lines))
         (pointers (make-array (max 1 count) :element-type '(unsigned-byte 64)))
         (text (with-output-to-string (out)
                 (loop for line across lines do (write-string line out) (write-char (code-char 0) out))))
         (bytes (sb-ext:string-to-octets text :external-format :utf-8 :null-terminate t)))
    (sb-sys:with-pinned-objects (pointers bytes)
      (loop with address = (sb-sys:sap-int (sb-sys:vector-sap bytes))
            for i below count for offset = 0 then (1+ (position 0 bytes :start offset))
            do (setf (aref pointers i) (+ address offset)))
      (%grid-set-scrollback (%grid-addr grid) (cl-side2:session-scrollback-total session)
                            (cl-side2:session-scrollback-start session)
                            (sb-sys:vector-sap pointers) count))))

(defun %cl-scroll-terminal (term how amount)
  (let* ((ep (side2-daemon-endpoint (side2-object-daemon term)))
         (client (cl-endpoint-client ep)) (id (side2-object-id term))
         (grid (%cl-terminal-grid term)))
    (when grid
      (let* ((info (side2-grid-info grid))
             (offset (side2-grid-scroll grid how amount))
             (target (case how
                       (:top most-positive-fixnum) (:tail 0)
                       (t (max 0 (+ (getf info :offset)
                                    (* amount (if (eq how :pages) (max 1 (1- (getf info :rows))) 1))))))))
        (labels ((fetch (start retry)
                   (%request
                    ep nil #'cl-side2:read-scrollback (list id :start-row start :max-rows 512)
                    (lambda (reply)
                      (declare (ignore reply))
                      (let ((s (cl-side2:fleet-find-session (cl-side2:client-fleet client) id)))
                        (when (and s (eq grid (%cl-terminal-grid term))
                                   (eql offset (getf (side2-grid-info grid) :offset)))
                          (let* ((total (cl-side2:session-scrollback-total s))
                                 (want (min total target)) (first (- total want)))
                            (if (and retry (or (< first start) (> (+ first (min want (getf info :rows)))
                                                                   (+ start 512))))
                                (fetch first nil)
                                (progn (%install-history grid s)
                                       (side2-grid-scroll grid :lines (- want offset)))))))))))
          (when (plusp target) (fetch (max 0 (- (getf info :history) target)) t)))
        offset))))
