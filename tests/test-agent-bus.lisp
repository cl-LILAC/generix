;;;; make test-agent-bus. No display, external agent or user's queue required.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system "generix/agent-bus")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.agent-bus-tests
  (:use #:cl #:generix.agent-bus #:generix.test-helpers)
  (:local-nicknames (#:bus #:generix.agent-bus) (#:agent #:generix.agentic)
                    (#:proto #:generix.protocol) (#:net #:sb-bsd-sockets)
                    (#:session #:generix.session) (#:tier #:generix.tier1))
  (:import-from #:generix.json #:parse-json #:encode-json))
(in-package #:generix.agent-bus-tests)

(defun field (obj &rest path)
  (reduce (lambda (v k) (gethash k v)) path :initial-value obj))

(defun rpc (method &optional params)
  (let* ((request (bus::object "jsonrpc" "2.0" "method" method "id" "client-1"
                               "params" (or params (bus::object))))
         (reply (parse-json (handle-bus-mcp-json-line (encode-json request)))))
    (assert (equal "client-1" (gethash "id" reply)))
    reply))

(defun call-result (name &rest fields)
  (rpc "tools/call" (bus::object "name" name "arguments" (apply #'bus::object fields))))

(defun tool (name &rest fields)
  (let* ((reply (apply #'call-result name fields)) (result (field reply "result")))
    (when (gethash "error" reply) (error "~A" (field reply "error" "message")))
    (when (eq t (field result "isError")) (error "~A" (field (aref (field result "content") 0) "text")))
    (field result "structuredContent")))

(defun check-record (row)
  (run-check (format nil "Presentation, inspector and agent packet for ~S" (type-of row))
    (let ((pane (make-instance 'generix.apps::item-list))
          (packet (agent:serialize-for-agent row :detail-level :standard)))
      (proto:inspect-object row pane)
      (multiple-value-bind (kind label) (proto:present-object row)
        (and (eq kind (type-of row)) (proto:find-presentation-type kind) (plusp (length label))
             (generix.apps::list-model pane) (typep packet 'agent:agent-context-packet)
             (string= (symbol-name (agent:packet-kind packet)) (symbol-name kind))
             (agent:packet-fields packet))))))

(defun mcp-tests ()
  (run-check "MCP handshake, notifications and ping"
    (and (equal "2025-06-18" (field (rpc "initialize") "result" "protocolVersion"))
         (null (handle-bus-mcp-json-line "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"))
         (hash-table-p (field (rpc "ping") "result"))))
  (run-check "Parse errors, unknown methods, unknown tools and invalid parameters"
    (and (= -32700 (field (parse-json (handle-bus-mcp-json-line "{")) "error" "code"))
         (= -32601 (field (rpc "missing") "error" "code"))
         (= -32602 (field (call-result "unknown") "error" "code"))
         (= -32602 (field (call-result "sys_launch_app" "name" 123) "error" "code"))))
  (let* ((catalog (field (rpc "tools/list") "result" "tools"))
         (names (map 'list (lambda (d) (field d "name")) catalog)))
    (run-check "Unified 18-tool catalog (12 sys_* + 6 wb_*) with zero bus_* or merge_* MCP tools"
      (and (= 18 (length names))
           (= (length names) (length (remove-duplicates names :test #'equal)))
           (every (lambda (name) (member name names :test #'equal))
                  '("sys_status" "sys_list_windows" "sys_focus_window" "sys_notify" "sys_list_apps"
                    "sys_launch_app" "sys_screenshot" "sys_inspect_ui" "sys_list_commands"
                    "sys_run_command" "sys_meta_run" "sys_staged_context"
                    "wb_status" "wb_ui" "wb_eval_lisp" "wb_buffers" "wb_query_logs" "wb_handbook"))
           (notany (lambda (name) (or (uiop:string-prefix-p "bus_" name)
                                      (uiop:string-prefix-p "merge_" name)))
                   names))))
  (let ((custom (register-bus-tool "wb_status" "Local override" (bus::schema)
                                 (lambda (args) (declare (ignore args)) (bus::object "local" t))
                                 :namespace "extension")))
    (unwind-protect
         (progn
           (run-check "Local registration wins a collision and records calls"
             (and (equal (list custom) (list-bus-tools :namespace "extension"))
                  (eq t (field (tool "wb_status") "local")) (= 1 (bus-tool-call-count custom))))
           (check-record custom))
      (unregister-bus-tool "wb_status"))
    (run-check "Unregister restores the federated tool"
      (find "wb_status" (list-bus-tools :namespace "wb") :key #'bus-tool-name :test #'equal)))
  (run-check "Status and application discovery work without a display"
    (let ((status (tool "sys_status")))
      (and (= (sb-posix:getpid) (field status "server_pid"))
           (zerop (field status "window_count")) (equalp #() (field status "outputs"))
           (zerop (field status "merge_train" "total"))
           (plusp (length (field (tool "sys_list_apps") "apps")))
           (equalp #() (field (tool "sys_list_windows") "windows"))
           (eq t (field (call-result "sys_focus_window" "title" "absent") "result" "isError"))
           (eq t (field (call-result "sys_launch_app" "name" "absent") "result" "isError"))
           (eq t (field (call-result "sys_screenshot") "result" "isError")))))
  (run-check "Notification tool creates a Generix toast"
    (let ((id (field (tool "sys_notify" "summary" "Train ready") "id")))
      (prog1 (find id (generix.notifications:list-notifications) :key #'generix.notifications:notification-id)
        (generix.notifications:dismiss-notification id))))
  (bus-clear-events)
  (bus-register-agent "explicit" :harness :codex :state :waiting :pid 123)
  (run-check "Internal agent table merges a passive record by PID and retains declared state"
    (let ((found (make-instance 'bus-agent :id "proc:123" :source :proc :pid 123
                                :worktree "/fixture" :branch "topic")))
      (bus::refresh-processes (list found))
      (let ((rows (bus-list-agents)))
        (and (= 1 (length rows)) (equal "topic" (agent-branch (first rows)))
             (eq :waiting (agent-state (first rows)))))))
  (check-record (first (bus-list-agents)))
  (bus-post-event :merge "explicit" "Review λ")
  (check-record (first (bus-list-events)))
  (run-check "Events are newest first, bounded, and internal agents can be removed"
    (and (equal "Review λ" (bus-event-summary (first (bus-list-events))))
         (= 2 (length (bus-list-events :limit 2)))
         (bus-unregister-agent "explicit")
         (null (bus-list-agents))))
  (run-check "sys_list_commands returns registered commands and filters by query"
    (let* ((all (tool "sys_list_commands" "limit" 20))
           (hit (tool "sys_list_commands" "query" "inspector")))
      (and (plusp (field all "total"))
           (plusp (length (field hit "commands"))))))
  (run-check "sys_run_command refuses destructive commands and unknown names"
    (and (eq t (field (call-result "sys_run_command" "name" "nonexistent-command-xyz") "result" "isError"))
         (eq t (field (call-result "sys_run_command" "name" "quit-generix") "result" "isError"))))
  (run-check "sys_staged_context reads staged agentic packets and resolves attention items"
    (let* ((att (agent:enqueue-attention-item :agent-id "test-ag" :agent-name "Tester"
                                              :kind :approval :title "Ship?" :summary "Confirm"))
           (ctx (tool "sys_staged_context" "detail_level" "brief"))
           (res (tool "sys_staged_context" "resolve_attention_id" (agent:attention-item-id att)
                      "resolution" "approve")))
      (and (>= (field ctx "pending_attention_count") 1)
           (eq t (field res "resolved")))))
  (run-check "Executable detection ignores arbitrary arguments"
    (and (eq :claude (bus::command-harness "/usr/bin/claude"))
         (eq :agy (bus::command-harness "/usr/local/bin/agy"))
         (eq :codex (bus::command-harness (format nil "/bin/node~C/opt/bin/codex.js~C--help"
                                                   (code-char 0) (code-char 0))))
         (eq :opencode (bus::command-harness "opencode"))
         (null (bus::command-harness (format nil "grep~Ccodex" (code-char 0)))))))

(defun socket-tests (dir)
  (let ((path (namestring (merge-pathnames "bus.sock" dir))))
    (unwind-protect
         (progn
           (start-agent-bus-server :socket-path path)
           (run-check "Socket is private, running and idempotent"
             (and (agent-bus-running-p) (equal path (agent-bus-socket-path))
                  (start-agent-bus-server :socket-path path)
                  (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path))))))
           (run-check "Multiple newline requests, notification and UTF-8 over one socket"
             (let ((client (make-instance 'net:local-socket :type :stream)))
               (unwind-protect
                    (progn
                      (net:socket-connect client path)
                      (with-open-stream (io (net:socket-make-stream client :input t :output t :timeout 4
                                                                           :element-type 'character
                                                                           :external-format :utf-8))
                        (write-line "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}" io)
                        (write-line "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" io)
                        (write-line "{\"jsonrpc\":\"2.0\",\"id\":\"λ\",\"method\":\"tools/call\",\"params\":{\"name\":\"sys_status\"}}" io)
                        (finish-output io)
                        (let ((first (parse-json (read-line io))) (second (parse-json (read-line io))))
                          (and (= 1 (field first "id")) (equal "λ" (field second "id"))
                               (eq :false (field second "result" "isError"))))))
                 (ignore-errors (net:socket-close client))))))
      (stop-agent-bus-server))
    (run-check "Stop joins listener and removes the socket"
      (and (not (agent-bus-running-p)) (not (probe-file path)) (null (stop-agent-bus-server))))
    (with-open-file (out path :direction :output) (write-line "keep" out))
    (run-check "An existing regular file is never replaced"
      (and (not (ignore-errors (start-agent-bus-server :socket-path path)))
           (equal '("keep") (uiop:read-file-lines path))))))

(defun put-file (tree file text)
  (with-open-file (out (format nil "~A/~A" tree file) :direction :output :if-exists :supersede)
    (write-line text out)))

(defun commit-file (tree file text)
  (put-file tree file text)
  (bus::git! tree "add" "--" file)
  (bus::git! tree "commit" "-qm" text))

(defun concurrent-claims (repo)
  (let* ((store *merge-train-store-path*)
         (workers (loop repeat 6 collect
                    (sb-thread:make-thread
                     (lambda ()
                       (let ((*merge-train-store-path* store))
                         (merge-queue-claim-next repo :agent-id "integrator")))))))
    (remove nil (mapcar #'sb-thread:join-thread workers))))

(defun train-tests (dir)
  (let* ((repo (namestring (merge-pathnames "main" dir)))
         (one (namestring (merge-pathnames "tree one" dir)))
         (two (namestring (merge-pathnames "tree two" dir)))
         (three (namestring (merge-pathnames "tree three" dir))))
    (ensure-directories-exist (uiop:ensure-directory-pathname repo))
    (bus::git! repo "init" "-q" "-b" "main")
    (bus::git! repo "config" "user.email" "bus@example.test")
    (bus::git! repo "config" "user.name" "Merge Master Tests")
    (bus::git! repo "config" "commit.gpgSign" "false")
    (commit-file repo "Makefile" "MODE = base")
    (loop for tree in (list one two three) for name in '("one" "two" "three")
          do (bus::git! repo "worktree" "add" "-q" "-b" name tree "main"))
    (commit-file one "Makefile" "MODE = one")
    (commit-file two "second file.txt" "Independent change")
    (commit-file three "Makefile" "MODE = three")
    (run-check "Passive Git resolution follows a linked checkout's commondir"
      (equal (list repo two "two") (multiple-value-list (bus::git-location two))))
    (put-file two "draft notes" "dirty")
    (let* ((trees (scan-repo-worktrees repo)) (overlaps (compute-worktree-overlaps trees))
           (second (find "two" trees :test #'equal :key #'wt-branch)))
      (run-check "Four checkouts, divergence, committed paths, dirty and untracked paths"
        (and (= 4 (length trees)) (= 1 (count-if #'wt-main-p trees))
             (= 1 (wt-dirty-count second)) (= 1 (wt-ahead second)) (zerop (wt-behind second))
             (equal '("draft notes" "second file.txt") (wt-touched-files second))))
      (run-check "Lisp worktree overlap detector reports Makefile overlap"
        (and (equal '("Makefile") (mapcar #'overlap-file overlaps))
             (equal '("one" "three") (overlap-worktrees (first overlaps)))))
      (check-record second)
      (check-record (first overlaps)))
    (delete-file (format nil "~A/draft notes" two))
    (let* ((a (merge-queue-enqueue repo one "one" :gate-command "make test"))
           (b (merge-queue-enqueue repo two "two"))
           (c (merge-queue-enqueue repo three "three"))
           (id1 (train-entry-id a)) (id2 (train-entry-id b)) (id3 (train-entry-id c)))
      (check-record a)
      (run-check "Queue reorder and hold are reversible"
        (and (merge-queue-promote id2)
             (equal id2 (train-entry-id (first (merge-queue-list repo))))
             (merge-queue-demote id2)
             (eq :held (train-entry-status (merge-queue-toggle-hold id1)))
             (equal id2 (train-entry-id (merge-queue-claim-next repo)))
             (eq :queued (train-entry-status (merge-queue-release id2)))
             (eq :queued (train-entry-status (merge-queue-toggle-hold id1)))))
      (multiple-value-bind (trees overlaps queue) (merge-queue-refresh-repo repo)
        (run-check "Refresh joins per-branch overlap evidence into the queue"
          (and (= 4 (length trees)) (= 1 (length overlaps))
               (equal '("Makefile") (train-entry-overlaps (first queue))))))
      (let ((winners (concurrent-claims repo)))
        (run-check "Six simultaneous claims yield one active entry across checkout aliases"
          (and (= 1 (length winners)) (equal id1 (train-entry-id (first winners)))
               (not (merge-queue-claim-next two)) (not (merge-queue-release id2 :status :active))
               (not (merge-queue-remove id1)))))
      (dolist (status '(:testing :rebasing :active))
        (merge-queue-release id1 :status status)
        (run-check (format nil "A ~A owner excludes further claims" status) (not (merge-queue-claim-next repo))))
      (run-check "First entry rebases and fast-forwards main"
        (and (merge-queue-rebase-entry id1) (merge-queue-merge-entry id1)
             (equal (bus::git! repo "rev-parse" "HEAD") (bus::git! one "rev-parse" "HEAD"))))
      (let ((old (bus::git! two "rev-parse" "HEAD")))
        (run-check "Second branch needs rebase before a clean fast-forward"
          (and (equal id2 (train-entry-id (merge-queue-claim-next repo)))
               (not (merge-queue-merge-entry id2))
               (merge-queue-rebase-entry id2)
               (not (equal old (bus::git! two "rev-parse" "HEAD")))
               (merge-queue-merge-entry id2)
               (probe-file (format nil "~A/second file.txt" repo)))))
      (let ((old (bus::git! three "rev-parse" "HEAD")))
        (merge-queue-claim-next repo)
        (multiple-value-bind (ok msg) (merge-queue-rebase-entry id3)
          (run-check "Conflicting Makefile blocks the train and restores a clean checkout"
            (and (not ok) (search "Makefile" msg)
                 (eq :blocked (train-entry-status (third (merge-queue-list repo))))
                 (equal old (bus::git! three "rev-parse" "HEAD")) (not (bus::dirty-files three))
                 (not (bus::operation-in-progress-p three))
                 (eq :merge (bus-event-kind (first (bus-list-events))))
                 (search "Makefile" (bus-event-summary (first (bus-list-events))))))))
      (let ((before (sb-posix:stat-ino (sb-posix:stat *merge-train-store-path*))))
        (merge-queue-release id3 :status :blocked :note "Resolve Makefile")
        (setf bus::*cached-store* nil bus::*queue* nil)
        (run-check "Atomic inode replacement and a fresh disk read preserve queue state and order"
          (and (/= before (sb-posix:stat-ino (sb-posix:stat *merge-train-store-path*)))
               (equal '(:merged :merged :blocked) (mapcar #'train-entry-status (merge-queue-list repo)))
               (equal "Resolve Makefile" (train-entry-note (third (merge-queue-list repo))))
               (equal "make test" (train-entry-gate-command (first (merge-queue-list repo))))
               (= 3 (length (merge-queue-list repo)))
               (merge-queue-remove id3) (not (merge-queue-remove id3))))))))

(defun focus-identity-tests ()
  ;; No live session, transport, renderer or capture. Recycle the very same
  ;; entry inside each command callback and check where the request stops.
  (let* ((bus::*surface->mcp-window-id* (make-hash-table :test 'eql))
         (bus::*mcp-window-id->surface* (make-hash-table :test 'eql))
         (bus::*next-mcp-window-id* 0)
         (generix.mcp-core:*mcp-in-worker-thread-p* nil)
         (proto::*commands* (make-hash-table :test 'eq))
         (sid #x8000000000000001)
         (id (bus::mcp-window-id sid))
         (entry (tier::make-surface-entry :id sid :active-p t :activity :web))
         (eng (tier::%make-tier1-engine :surfaces (vector entry) :surface-count 1
                :layout-hook (generix.isolation:make-guarded-hook :fixture 'identity)))
         (session:*active-session* (make-instance 'session:desktop-session :engine eng :backend :fixture))
         (focus-count 0))
    (flet ((stub (name fn)
             ;; INVOKE-COMMAND prefers a live definition. Use an unbound
             ;; descriptor name to select the closure in this private table.
             (setf (gethash name proto::*commands*)
                   (make-instance 'proto:command-descriptor :name (gensym) :function fn)))
           (changed-p (reply)
             (and (eq t (field reply "result" "isError"))
                  (search "Window target changed" (field reply "result" "structuredContent" "error")))))
      (let ((other (tier::make-surface-entry :id id :active-p t)))
        (run-check "A stale short id cannot be reinterpreted as a different raw id"
          (and (null (bus::%find-window-by-id id (list other)))
               (eq entry (bus::%find-window-by-id (princ-to-string sid) (list entry))))))
      (stub 'proto:switch-activity
            (lambda (ws)
              (setf (tier:engine-active-activity eng) ws
                    (tier:surface-entry-id entry) (1+ sid))))
      (stub 'proto:focus-window
            (lambda (target)
              (incf focus-count)
              (setf (tier:surface-entry-id target) (+ 2 sid))))
      (dolist (name '("sys_focus_window" "sys_screenshot"))
        (flet ((request ()
                 (if (equal name "sys_focus_window")
                     (call-result name "id" id)
                     (call-result name "window_id" id "focus" t))))
          (setf (tier:engine-active-activity eng) :dev (tier:surface-entry-id entry) sid
                focus-count 0)
          (run-check (format nil "~A stops before focus on Activity slot reuse" name)
            (and (changed-p (request)) (zerop focus-count)))
          (setf (tier:engine-active-activity eng) :web (tier:surface-entry-id entry) sid
                focus-count 0)
          (run-check (format nil "~A stops after focus on callback slot reuse" name)
            (and (changed-p (request)) (= focus-count 1))))))))

(defun desktop-tests (dir)
  (let ((s (session:make-workspace-session :library "build/libhal_mock.so" :nested-p nil :headless-p t
                                           :launch-inspector-p nil :launch-listener-p nil)))
    (unwind-protect
         (progn
           (start-agent-bus-server :socket-path (merge-pathnames "idle.sock" dir))
           (let* ((launched (tool "sys_launch_app" "name" "object-inspector"))
                  (id (field launched "id")) (title (field launched "title")))
             (run-check "Live window and output discovery, launch and focus by title and id"
               (let* ((wins (field (tool "sys_list_windows") "windows"))
                      (w (find id wins :key (lambda (x) (field x "id")))))
                 (and (plusp (length (field (tool "sys_status") "outputs")))
                      w
                      (equal "native" (field w "kind"))
                      (integerp (field w "width"))
                      (eq :false (field w "shadow_realm"))
                      (= id (field (tool "sys_focus_window" "title" title) "id"))
                      (= id (field (tool "sys_focus_window" "id" id) "id")))))
             (run-check "sys_inspect_ui dumps native widget tree and bounds"
               (let ((ui-dump (tool "sys_inspect_ui" "window_id" id "max_depth" 4)))
                 (and (plusp (field ui-dump "node_count"))
                      (hash-table-p (field ui-dump "tree"))
                      (equal id (field ui-dump "window" "id")))))
             (run-check "sys_meta_run searches live candidates without flashing UI"
               (let ((mr (tool "sys_meta_run" "query" "inspector" "limit" 10)))
                 (and (plusp (field mr "total"))
                      (plusp (length (field mr "results"))))))
             ;; sys_screenshot tests: full screen (+ inline MCP image/png), window, region, validation
             (let* ((screen-path (namestring (merge-pathnames "mcp-screen.png" dir)))
                    (win-path (namestring (merge-pathnames "mcp-window.png" dir)))
                    (reg-path (namestring (merge-pathnames "mcp-region.png" dir)))
                    (screen-reply (call-result "sys_screenshot" "path" screen-path))
                    (screen-res (field screen-reply "result"))
                    (screen-meta (field screen-res "structuredContent"))
                    (screen-content (field screen-res "content"))
                    (img-block (and (>= (length screen-content) 2) (aref screen-content 1)))
                    (win-reply (call-result "sys_screenshot" "window_id" id "path" win-path
                                            "include_image" :false))
                    (win-res (field win-reply "result"))
                    (win-meta (field win-res "structuredContent"))
                    (reg-meta (tool "sys_screenshot" "mode" "region" "x" 10 "y" 20
                                    "width" 120 "height" 80 "path" reg-path "include_image" :false))
                    (auto-meta (tool "sys_screenshot" "include_image" :false)))
               (unwind-protect
                    (progn
                      (run-check "sys_screenshot screen captures valid PNG and inline MCP image/png block"
                        (and (eq :false (field screen-res "isError"))
                             (equal "screen" (field screen-meta "mode"))
                             (plusp (field screen-meta "width"))
                             (plusp (field screen-meta "height"))
                             (plusp (field screen-meta "bytes"))
                             (= 8 (length (field screen-meta "pixel_hash")))
                             (eq t (field screen-meta "image_included"))
                             (probe-file screen-path)
                             (= 2 (length screen-content))
                             (equal "image" (field img-block "type"))
                             (equal "image/png" (field img-block "mimeType"))
                             (>= (length (field img-block "data")) 16)
                             (string= "iVBORw0KGgo" (subseq (field img-block "data") 0 11))))
                      (run-check "sys_screenshot window & region modes crop accurately and honor include_image=false"
                        (and (eq :false (field win-res "isError"))
                             (equal "window" (field win-meta "mode"))
                             (= id (field win-meta "window_id"))
                             (equal title (field win-meta "window_title"))
                             (= 1 (length (field win-res "content")))
                             (eq :false (field win-meta "image_included"))
                             (probe-file win-path)
                             (equal "region" (field reg-meta "mode"))
                             (= 120 (field reg-meta "width"))
                             (= 80 (field reg-meta "height"))
                             (probe-file reg-path)
                             (probe-file (field auto-meta "path"))))
                      (run-check "sys_screenshot rejects invalid mode, missing region dimensions, and unknown window"
                        (and (eq t (field (call-result "sys_screenshot" "mode" "bogus") "result" "isError"))
                             (eq t (field (call-result "sys_screenshot" "mode" "region") "result" "isError"))
                             (eq t (field (call-result "sys_screenshot" "window_id" 999999) "result" "isError")))))
                 (when (and auto-meta (field auto-meta "path") (probe-file (field auto-meta "path")))
                   (ignore-errors (delete-file (field auto-meta "path"))))))
             ;; Regression: Bug #2 (window_id < 2^53 + string/int/surface_id compatibility)
             (let* ((sid-str (field launched "surface_id"))
                    (sid-int (parse-integer sid-str))
                    (id-str (princ-to-string id)))
               (run-check "window_id is IEEE-754 safe (< 2^53) and accepts int/string/surface_id inputs"
                 (and (integerp id) (plusp id) (< id (expt 2 53))
                      (stringp sid-str) (> sid-int (expt 2 53))
                      (= id (field (tool "sys_focus_window" "id" id) "id"))
                      (= id (field (tool "sys_focus_window" "id" id-str) "id"))
                      (= id (field (tool "sys_focus_window" "id" sid-str) "id"))
                      (= id (field (tool "sys_focus_window" "id" sid-int) "id"))
                      (= id (field (tool "sys_screenshot" "window_id" id-str "include_image" :false
                                         "path" (namestring (merge-pathnames "mcp-id-str.png" dir)))
                                   "window_id"))
                      (= id (field (tool "sys_screenshot" "window_id" sid-str "include_image" :false
                                         "path" (namestring (merge-pathnames "mcp-sid-str.png" dir)))
                                   "window_id")))))
             ;; Regression: Bug #3 (dynamic app-title matching) & Bug #1 (cross-workspace commit barrier)
             (let* ((eng (session:session-engine s))
                    (backend (session:session-backend s))
                    (dyn-app (make-instance 'generix.ui:ui-window-app :title "CHROMA Studio"))
                    (dyn-win (generix.windows:make-native-lisp-window eng dyn-app
                                                                      :title "CHROMA Studio"
                                                                      :app-id "chroma-studio"
                                                                      :activity :web))
                    (dyn-entry (generix.windows:window-entry dyn-win)))
               ;; Register native window with session and mutate live app-title dynamically
               (push dyn-win (generix.session:session-native-windows s))
               (setf (slot-value dyn-app 'generix.ui::title) "CHROMA Studio — DEADWEIGHT")
               (generix.tier1:engine-set-activity eng :dev)
               (let* ((dyn-id (generix.agent-bus::mcp-window-id (generix.tier1:surface-entry-id dyn-entry)))
                      (listed (find dyn-id (field (tool "sys_list_windows") "windows")
                                    :key (lambda (w) (field w "id"))))
                      (off-ws-err (field (call-result "sys_screenshot" "window_title" "CHROMA Studio — DEADWEIGHT"
                                                      "include_image" :false)
                                         "result" "isError"))
                      (commits-before (generix.hal:hal-mock-get-scanout-count backend))
                      (cross-shot (tool "sys_screenshot" "window_title" "deadweight" "focus" t
                                        "include_image" :false
                                        "path" (namestring (merge-pathnames "mcp-cross-ws.png" dir))))
                      (commits-after (generix.hal:hal-mock-get-scanout-count backend)))
                 (run-check "sys_list_windows, sys_focus_window, and sys_screenshot match live dynamic app-title, base title, and substring"
                   (and listed
                        (equal "CHROMA Studio — DEADWEIGHT" (field listed "title"))
                        (equal "CHROMA Studio" (field listed "base_title"))
                        (= dyn-id (field (tool "sys_focus_window" "title" "CHROMA Studio — DEADWEIGHT") "id"))
                        (= dyn-id (field (tool "sys_focus_window" "title" "CHROMA Studio") "id"))
                        (= dyn-id (field (tool "sys_focus_window" "title" "deadweight") "id"))))
                 (run-check "sys_screenshot across workspaces enforces focus=true and flushes a compositor commit before capture"
                   (and (eq t off-ws-err)
                        (> commits-after commits-before)
                        (equal "web" (field cross-shot "workspace"))
                        (= dyn-id (field cross-shot "window_id"))
                        (equal "CHROMA Studio — DEADWEIGHT" (field cross-shot "window_title"))
                        (probe-file (field cross-shot "path")))))))
           ;; Regression: %session-enqueue-eval must survive multiple 50ms condition-wait timeouts
           ;; without throwing "The current thread is not holding #<SB-THREAD:MUTEX generix-eval-lock>".
           (let* ((err nil)
                  (vals nil)
                  (worker (sb-thread:make-thread
                           (lambda ()
                             (handler-case
                                 (multiple-value-bind (v e)
                                     (session::%session-enqueue-eval s '(+ 40 2))
                                   (setf vals v err e))
                               (error (c) (setf err (princ-to-string c)))))
                           :name "test-eval-timeout-waiter")))
             (sleep 0.14)
             (session::%session-drain-eval-queue s)
             (sb-thread:join-thread worker)
             (run-check "Delayed %session-enqueue-eval survives >100ms condition-wait timeouts cleanly"
               (and (null err) (equal vals '(42)))))
           ;; Regression: wb_eval_lisp(target="sandbox") runs directly on the MCP worker
           ;; thread (never blocking on %session-enqueue-eval), while live target marshals.
           (let ((sandbox-req (bus::object "method" "tools/call"
                                           "params" (bus::object "name" "wb_eval_lisp"
                                                                 "arguments" (bus::object "code" "(+ 1 2)" "target" "sandbox"))))
                 (default-req (bus::object "method" "tools/call"
                                           "params" (bus::object "name" "wb_eval_lisp"
                                                                 "arguments" (bus::object "code" "(+ 1 2)"))))
                 (live-req (bus::object "method" "tools/call"
                                        "params" (bus::object "name" "wb_eval_lisp"
                                                              "arguments" (bus::object "code" "(+ 1 2)" "target" "live")))))
             (run-check "Workbench MCP classifies sandbox/default wb_eval_lisp off main thread and live on main thread"
               (and (generix.workbench::%wb-sandbox-eval-request-p sandbox-req)
                    (generix.workbench::%wb-sandbox-eval-request-p default-req)
                    (not (generix.workbench::%wb-sandbox-eval-request-p live-req)))))
           (let* ((worker-res nil)
                  (werr nil)
                  (wthread
                    (sb-thread:make-thread
                     (lambda ()
                       (handler-case
                           (let ((generix.mcp-core:*mcp-in-worker-thread-p* t))
                             (setf worker-res (tool "wb_eval_lisp" "code" "(+ 20 22)" "target" "sandbox")))
                         (error (c) (setf werr (princ-to-string c)))))
                     :name "test-sandbox-off-main")))
             (sb-thread:join-thread wthread)
             (run-check "wb_eval_lisp(target=sandbox) completes directly on MCP worker thread without main-thread drain"
               (and (null werr) (eq t (field worker-res "ok"))
                    (equal "42" (field worker-res "value")))))
           (dotimes (i 16) (session:session-step s :timeout-ms 8))
           (sb-ext:gc :full t)
           (sleep 0.05)
           (dotimes (i 64) (session:session-step s :timeout-ms 0))
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session:session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (run-check (format nil "Idle desktop with system bus, 4096 steps allocated ~D B" bytes)
                 (zerop bytes)))))
      (stop-agent-bus-server)
      (session:destroy-desktop-session s))))

(with-checks ("Agent Bus and Merge Master")
  (with-temp-dir (dir "bus-" :in "build/")
    (let ((*merge-train-store-path* (namestring (merge-pathnames "queues/train.sexp" dir)))
          (*watched-repos* nil))
      (mcp-tests)
      (focus-identity-tests)
      (socket-tests dir)
      (train-tests dir)
      (unless (equal "1" (uiop:getenv "GENERIX_BUS_UNIT_ONLY")) (desktop-tests dir))
      (let ((saved (uiop:read-file-string *merge-train-store-path*)))
        (make-demo-agent-bus-state)
        (multiple-value-bind (trees conflicts queue) (merge-queue-refresh-repo (first *watched-repos*))
          (run-check "Demo preview is rich and leaves the real store untouched"
            (and (= 5 (length trees)) (= 2 (length conflicts)) (= 4 (length queue))
                 (>= (length (bus-list-agents)) 4)
                 (merge-queue-promote (train-entry-id (third queue)))
                 (equal saved (uiop:read-file-string *merge-train-store-path*)))))))))
