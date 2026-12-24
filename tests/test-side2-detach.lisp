;;;; Headless tests for multi-window scoped detached Side2 views
;;;; Covers:
;;;; 1. Exported docstring audit & command registration
;;;; 2. Scoped tree-rows filtering (:host, :space, :tab, :agent) & descriptive titles
;;;; 3. Sidebar-only toggle & agent-click routing (Workbench -> primary -> inline)
;;;; 4. Multi-window registration, %live-mission-control-apps, %terminal-currently-viewed-p,
;;;;    %sync-side2, deduplication, and refcount-safe close cleanup (*terminal-readers* / *buffer-readers*)
;;;; 5. Focus-wins PTY resize coordination (auto-claim-p / claim-terminal-size)
;;;; 6. Graceful disconnect & removal status banners (no crashes)
;;;; 7. UI triggers (Hosts bar, Side2 toolbar picker, Workbench :side2 header)
;;;; 8. Strict 0 B steady-state idle allocation with detached Side2 windows live

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.side2-detach-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications #:generix.test-helpers)
  (:local-nicknames (#:mc #:generix.side2-ui)
                    (#:wb #:generix.workbench)))
(in-package #:generix.side2-detach-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defvar *directory*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-detach-test-~D" (string-right-trim "/" base) (sb-posix:getpid))))
    (sb-posix:mkdir dir #o700)
    dir))
(sb-posix:setenv "SIDE2_WS_SOCKET" (format nil "~A/nothing.sock" *directory*) 1)
(setf mc:*side2-auto-connect* nil
      mc:*side2-names-persist-p* nil)

(defvar *session* nil)
(defun pump (&optional (n 1) (timeout-ms 0))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun deliver (tr msg)
  (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
  (side2-poll))

(defun drain-sent-types (tr)
  "Pop all queued outbound JSON messages from TR and return list of (TYPE . PARSED-HASH)."
  (loop for entry = (cl-side2:mock-transport-pop-sent tr)
        while entry
        for parsed = (ignore-errors (cl-side2:json-parse (cdr entry)))
        when parsed
          collect (cons (cl-side2:jget parsed "type") parsed)))

(defun make-workspace-payload (spaces-spec)
  "Build a side2.v2 workspace JSON hash with spaces, tabs, and flat shells."
  (let ((spaces-vec (make-array (length spaces-spec)))
        (tabs-list nil))
    (loop for sp in spaces-spec
          for idx from 0
          do (destructuring-bind (sp-id sp-name tab-specs) sp
               (let ((tab-ids (mapcar #'first tab-specs)))
                 (setf (aref spaces-vec idx)
                       (cl-side2:jhash "space_id" (format nil "~D" sp-id)
                                       "name" sp-name
                                       "tab_order" (coerce (mapcar (lambda (id) (format nil "~D" id)) tab-ids) 'vector)
                                       "active_tab_id" (format nil "~D" (first tab-ids))))
                 (dolist (tb tab-specs)
                   (destructuring-bind (tb-id tb-title pane-sids) tb
                     (let ((shells (coerce
                                    (loop for sid in pane-sids
                                          collect (cl-side2:jhash "kind" "terminal"
                                                                  "session_id" (format nil "~D" sid)))
                                    'vector)))
                       (push (cl-side2:jhash "tab_id" (format nil "~D" tb-id)
                                             "space_id" (format nil "~D" sp-id)
                                             "title" tb-title
                                             "active_shell" 0
                                             "shells" shells)
                             tabs-list)))))))
    (cl-side2:jhash
     "active_space_id" (format nil "~D" (first (first spaces-spec)))
     "spaces" spaces-vec
     "tabs" (coerce (nreverse tabs-list) 'vector))))

(defun make-workspace-welcome (peer-id daemon-id spaces-spec terminals-spec)
  "Build a side2.v2 welcome JSON hash with workspace (spaces/tabs/shells) and terminals."
  (cl-side2:jhash
   "type" "welcome"
   "protocol" "side2.v2"
   "peer_id" peer-id
   "epoch" "1"
   "daemon_id" (format nil "~D" daemon-id)
   "workspace" (make-workspace-payload spaces-spec)
   "terminals"
   (coerce
    (loop for (sid harness state detail) in terminals-spec
          collect (cl-side2:jhash "session_id" (format nil "~D" sid)
                                  "alive" :true "cols" 80 "rows" 24
                                  "harness" harness "state" state
                                  "detail" detail))
    'vector)))

(defun collect-tree-objects (rows)
  "Flatten all object heads from nested tree-rows."
  (loop for row in rows
        append (cons (first row) (collect-tree-objects (cddr row)))))

(defun doc-and-command-tests ()
  (let* ((new-syms '(generix.protocol:detach-side2-host
                     generix.protocol:detach-side2-space
                     generix.protocol:detach-side2-tab
                     generix.protocol:detach-side2-agent
                     generix.session:session-side2-detached-windows
                     mc:side2-toggle-sidebar-only
                     mc:side2-detach-scope
                     mc:side2-sidebar-only-p
                     mc:set-side2-sidebar-only
                     mc:make-side2-detach-scope
                     mc:open-detached-side2-window
                     mc:find-detached-side2-window
                     mc:side2-app-may-claim-terminal-p))
         (missing (remove-if-not (lambda (e) (member (second e) new-syms))
                                 (wb:audit-exported-docstrings '(:generix.side2-ui :generix.session :generix.protocol)))))
    (check "All new exported detach symbols in :generix.side2-ui, :generix.session, and :generix.protocol pass audit-exported-docstrings"
      (null missing))
    (check "Scoped detach desktop commands are registered with docstrings"
      (every (lambda (sym)
               (let ((cmd (find-command sym)))
                 (and cmd (stringp (command-documentation cmd))
                      (plusp (length (command-documentation cmd))))))
             '(detach-side2-host detach-side2-space detach-side2-tab detach-side2-agent
               mc:side2-toggle-sidebar-only)))))

(defun scoped-detach-tests ()
  (let* ((tr-a (cl-side2:make-mock-transport :auto-open-p t))
         (ep-a (side2-connect :name "host-alpha" :transport tr-a))
         (tr-b (cl-side2:make-mock-transport :auto-open-p t))
         (ep-b (side2-connect :name "host-beta" :transport tr-b)))
    (unwind-protect
         (progn
           (deliver tr-a
                    (make-workspace-welcome
                     "host-alpha" 701
                     '((101 "AlphaMain" ((201 "Build" (301 302))
                                         (202 "Logs" (303))))
                       (102 "AlphaAux"  ((203 "Notes" (304)))))
                     '((301 "codex"  "working" "Building core")
                       (302 "claude" "idle"    "Ready")
                       (303 "shell"  "unknown" "")
                       (304 "codex"  "idle"    "Aux idle"))))
           (deliver tr-b
                    (make-workspace-welcome
                     "host-beta" 702
                     '((111 "BetaSpace" ((211 "BetaTab" (311)))))
                     '((311 "claude" "working" "Beta job"))))
           (let* ((da (endpoint-daemon ep-a))
                  (db (endpoint-daemon ep-b))
                  (sp-main (side2-find-space da 101))
                  (sp-aux  (side2-find-space da 102))
                  (tb-build (side2-find-tab da 201))
                  (tb-logs  (side2-find-tab da 202))
                  (term-301 (side2-find-terminal da 301))
                  (term-302 (side2-find-terminal da 302))
                  (term-311 (side2-find-terminal db 311)))
             (check "Mock multi-host fleet projected cleanly"
               (and da db sp-main sp-aux tb-build tb-logs term-301 term-302 term-311))

             ;; 1. Spawn detached windows for :host, :space, :tab, :agent
             (let* ((w-host  (detach-side2-host ep-a))
                    (w-space (detach-side2-space sp-main))
                    (w-tab   (detach-side2-tab tb-build))
                    (w-agent (detach-side2-agent term-301))
                    (a-host  (and w-host  (native-window-app w-host)))
                    (a-space (and w-space (native-window-app w-space)))
                    (a-tab   (and w-tab   (native-window-app w-tab)))
                    (a-agent (and w-agent (native-window-app w-agent))))
               (pump 3)
               (check "All four detached native windows created, registered, and titled descriptively"
                 (and w-host w-space w-tab w-agent
                      (= 4 (length (session-side2-detached-windows *session*)))
                      (string= "Side2 · host-alpha" (window-title w-host))
                      (string= "Side2 · AlphaMain" (window-title w-space))
                      (string= "Side2 · Build" (window-title w-tab))
                      (search "Side2 · " (window-title w-agent))
                      (every (lambda (w) (member w (session-native-windows *session*)))
                             (list w-host w-space w-tab w-agent))))

               ;; Deduplication: re-detaching same scope focuses existing window, no duplicate
               (let ((w-host-2 (detach-side2-host ep-a))
                     (w-tab-2  (detach-side2-tab tb-build)))
                 (check "Re-detaching an already open scope returns and focuses the existing window"
                   (and (eq w-host w-host-2)
                        (eq w-tab w-tab-2)
                        (= 4 (length (session-side2-detached-windows *session*)))
                        (= (surface-entry-id (window-entry w-tab))
                           (engine-focused-surface-id (session-engine *session*))))))

               ;; 2. Verify scoped tree-rows filtering for all 4 kinds
               (let ((host-objs  (collect-tree-objects (ui-rows (mc::widget a-host :tree))))
                     (space-objs (collect-tree-objects (ui-rows (mc::widget a-space :tree))))
                     (tab-objs   (collect-tree-objects (ui-rows (mc::widget a-tab :tree))))
                     (agent-objs (collect-tree-objects (ui-rows (mc::widget a-agent :tree)))))
                 (check ":host detached tree-rows contains ONLY host-alpha (no host-beta) and hides hosts bar"
                   (and (member da host-objs)
                        (member sp-main host-objs)
                        (member sp-aux host-objs)
                        (not (member db host-objs))
                        (not (member ep-b host-objs))
                        (not (ui-visible-p (mc::widget a-host :hosts-bar)))
                        (ui-visible-p (mc::widget a-host :sidebar-only-toggle))
                        (string= "SIDEBAR ONLY" (ui-label-text (mc::widget a-host :sidebar-only-toggle)))))
                 (check ":space detached tree-rows contains ONLY AlphaMain (no AlphaAux or host-beta)"
                   (and (member sp-main space-objs)
                        (member tb-build space-objs)
                        (member tb-logs space-objs)
                        (not (member sp-aux space-objs))
                        (not (member db space-objs))))
                 (check ":tab detached tree-rows contains ONLY Build tab and its shells (no Logs tab)"
                   (and (member tb-build tab-objs)
                        (= 2 (length (side2-tab-panes tb-build)))
                        (every (lambda (p) (member p tab-objs)) (side2-tab-panes tb-build))
                        (not (member tb-logs tab-objs))
                        (not (member sp-aux tab-objs))))
                 (check ":agent detached view hides sidebar by default, shows compact breadcrumb + BACK TO WB + SHOW TREE"
                   (and (not (mc:side2-nav-open-p a-agent))
                        (eq :second (mc::split-only-child (mc::widget a-agent :outer)))
                        (not (ui-visible-p (mc::widget a-agent :toolbar)))
                        (ui-visible-p (mc::widget a-agent :detach-bar))
                        (ui-visible-p (mc::widget a-agent :detach-back-wb))
                        (ui-visible-p (mc::widget a-agent :detach-show-tree))
                        (string= "SHOW TREE" (ui-label-text (mc::widget a-agent :detach-show-tree)))
                        (search "host-alpha / AlphaMain / Build"
                                (ui-label-text (mc::widget a-agent :detach-header-label)))
                        (= 1 (length agent-objs))
                        (eq term-301 (mc::term-terminal (mc::widget a-agent :terminal-view)))))
                 ;; Toggle SHOW TREE on :agent detached window
                 (mc:set-side2-nav-open a-agent t)
                 (check "Toggling SHOW TREE on :agent window expands tree and updates button to HIDE TREE"
                   (and (mc:side2-nav-open-p a-agent)
                        (null (mc::split-only-child (mc::widget a-agent :outer)))
                        (string= "HIDE TREE" (ui-label-text (mc::widget a-agent :detach-show-tree))))))

               ;; A detail list can still be filtered to Aux after picking a
               ;; shell in Main. The displayed session owns its prompt dock.
               (mc::pick-tree-row a-host sp-aux)
               (mc::pick-tree-row a-host (first (side2-tab-panes tb-build)))
               (deliver tr-a (cl-side2:jhash
                              "type" "event" "event" "prompt.created"
                              "payload" (cl-side2:jhash "session_id" "301" "prompt_id" "37"
                                                        "prompt_epoch" "1" "question" "Continue?"
                                                        "options" #("Yes" "No"))))
               (pump 2)
               (let ((p (side2-session-prompt term-301)))
                 (check "Detached host PTY shows its question despite an unrelated space filter"
                   (and p (eq sp-aux (mc::effective-scope a-host))
                        (eq term-301 (mc::term-terminal (mc::widget a-host :terminal-view)))
                        (eq p (mc::selected-prompt a-host))
                        (mc:side2-prompt-sheet-visible-p a-host)
                        (plusp (ui-h (mc::widget a-host :card)))
                        (search "BLK" (mc::%compact-pane-label (first (side2-tab-panes tb-build))))
                        (eq :blocked (mc:side2-node-status-dot (first (side2-tab-panes tb-build))))
                        (eq :blocked (mc:side2-node-status-dot sp-main))
                        (eq :idle (mc:side2-node-status-dot sp-aux))))
                 (mc:set-side2-terminal-view-mode a-host :chat)
                 (pump 2)
                 (check "Chat shows the same question and blocked status"
                   (and (eq p (mc::selected-prompt a-host))
                        (mc:side2-prompt-sheet-visible-p a-host)
                        (search "BLOCKED" (mc::pill-meta (mc::widget a-host :chat-session-pill)))))
                 (mc::pick-tree-row a-host term-302)
                 (check "Switching shells never reuses the other shell's prompt"
                   (and (null (mc::selected-prompt a-host))
                        (not (mc:side2-prompt-sheet-visible-p a-host))))
                 (mc::pick-tree-row a-host term-301)
                 (check "Returning to the shell restores the same prompt"
                   (eq p (mc::selected-prompt a-host))))
               (deliver tr-a (cl-side2:jhash "type" "prompt.resolved" "prompt_id" "37" "prompt_epoch" "1"))
               (pump 2)
               (check "Resolving the prompt restores working in both the shell tree and Chat"
                 (and (not (mc:side2-prompt-sheet-visible-p a-host))
                      (eq :working (mc:side2-node-status-dot term-301))
                      (search "WORKING" (mc::pill-meta (mc::widget a-host :chat-session-pill)))))
               (mc:set-side2-terminal-view-mode a-host :pty)
               (mc:clear-side2-scope a-host)
               (pump 2)
               (let* ((mc:*status-spinner-animate-p* t)
                      (mc::*status-spinner-next-tick* 0)
                      (mc::*status-spinner-frame* 0)
                      (now (get-internal-real-time)))
                 (check "Each visible working tree refreshes once on the same spinner tick"
                   (and (mc:side2-tick-status-spinner a-host now)
                        (mc:side2-tick-status-spinner a-tab now)
                        (not (mc:side2-tick-status-spinner a-host now))
                        (not (mc:side2-tick-status-spinner a-tab now))
                        (= 1 mc::*status-spinner-frame*)))
                 (let ((next mc::*status-spinner-next-tick*))
                   (check "Reversed window polling order advances both trees together"
                     (and (mc:side2-tick-status-spinner a-tab next)
                          (mc:side2-tick-status-spinner a-host next)
                          (= 2 mc::*status-spinner-frame*)))))

               ;; 3. Multi-window %live-mission-control-apps, %terminal-currently-viewed-p, %sync-side2
               (let ((live-apps (mc::%live-mission-control-apps)))
                 (check "%live-mission-control-apps includes all 4 live detached Side2 apps"
                   (every (lambda (a) (member a live-apps :test #'eq))
                          (list a-host a-space a-tab a-agent)))
                 (check "%terminal-currently-viewed-p sees terminal viewed in detached window"
                   (and (mc::%terminal-currently-viewed-p term-301)
                        (not (mc::%terminal-currently-viewed-p term-311)))))

               ;; Deliver a live workspace.updated event (rename space 101) and verify %sync-side2 updates all detached windows
               (deliver tr-a
                        (cl-side2:jhash
                         "type" "event" "event" "workspace.updated" "host" "host-alpha"
                         "payload"
                         (make-workspace-payload
                          '((101 "AlphaRenamed" ((201 "Build" (301 302))
                                                 (202 "Logs" (303))))
                            (102 "AlphaAux"     ((203 "Notes" (304))))))))
               (generix.session::%sync-side2 *session*)
               (check "%sync-side2 updates detached windows and refreshes descriptive window title on rename"
                 (and (string= "Side2 · AlphaRenamed" (window-title w-space))
                      (search "AlphaRenamed" (ui-label-text (mc::widget a-agent :detach-header-label)))))

               ;; 4. Sidebar-only toggle & agent-click routing (Workbench -> standalone -> inline)
               (mc:set-side2-sidebar-only a-host t)
               (check "Host SIDEBAR ONLY mode hides right pane (:first), updates button to FULL, and releases terminal reader"
                 (and (mc:side2-sidebar-only-p a-host)
                      (eq :first (mc::split-only-child (mc::widget a-host :outer)))
                      (not (mc::terminal-shown-p a-host))
                      (null (mc::observed-terminal a-host))
                      (string= "FULL" (ui-label-text (mc::widget a-host :sidebar-only-toggle)))))

               ;; Route Case 3 (inline fallback: neither Workbench nor primary Side2 open)
               (let* ((pane-302 (side2-terminal-pane term-302))
                      (route (mc::handle-sidebar-only-tree-pick a-host pane-302)))
                 (check "Sidebar-only click expands inline when neither Workbench nor primary Side2 is open"
                   (and (eq :inline route)
                        (not (mc:side2-sidebar-only-p a-host))
                        (null (mc::split-only-child (mc::widget a-host :outer)))
                        (eq term-302 (mc::term-choice a-host)))))

               ;; Route Case 2 (primary standalone Side2 open, Workbench closed)
               (mc:set-side2-sidebar-only a-host t)
               (let* ((w-primary (invoke-command 'open-side2-mission-control nil))
                      (a-primary (native-window-app w-primary))
                      (pane-302 (side2-terminal-pane term-302)))
                 (pump 2)
                 (let ((route (mc::handle-sidebar-only-tree-pick a-host pane-302)))
                   (check "Sidebar-only click routes to primary standalone Side2 when Workbench is closed"
                     (and (eq :standalone route)
                          (mc:side2-sidebar-only-p a-host)
                          (eq term-302 (mc::term-choice a-primary))
                          (= (surface-entry-id (window-entry w-primary))
                             (engine-focused-surface-id (session-engine *session*))))))

                 ;; Verify toolbar picker & Hosts bar triggers on primary Side2
                 (check "Primary Side2 has Hosts bar DETACH HOST / SIDEBAR buttons and toolbar DETACH picker"
                   (and (mc::widget a-primary :host-detach)
                        (mc::widget a-primary :host-detach-sidebar)
                        (mc::widget a-primary :detach-menu-toggle)
                        (mc::widget a-primary :detach-picker)
                        (mc::widget a-primary :detach-pick-host)
                        (mc::widget a-primary :detach-pick-space)
                        (mc::widget a-primary :detach-pick-tab)
                        (mc::widget a-primary :detach-pick-agent)))

                 ;; Route Case 1 (Workbench open) + Workbench :side2 header triggers
                 (let* ((w-wb (invoke-command 'open-workbench nil))
                        (a-wb (native-window-app w-wb)))
                   (wb:select-mode a-wb :side2)
                   (pump 3)
                   (let* ((wb-root (ui-app-root a-wb))
                          (route (mc::handle-sidebar-only-tree-pick a-host (side2-terminal-pane term-301)))
                          (wb-mc (mc::%workbench-side2-mc a-wb)))
                     (check "Workbench :side2 header exposes scoped DETACH HOST/SPACE/TAB/AGENT + DETACH buttons"
                       (and (ui-find-node wb-root :side2-detach-host)
                            (ui-find-node wb-root :side2-detach-space)
                            (ui-find-node wb-root :side2-detach-tab)
                            (ui-find-node wb-root :side2-detach-agent)
                            (ui-find-node wb-root :side2-pop-out)))
                     (check "Sidebar-only click routes to Workbench :side2 when Workbench is open"
                       (and (eq :workbench route)
                            (mc:side2-sidebar-only-p a-host)
                            wb-mc
                            (eq term-301 (mc::term-choice wb-mc))
                            (= (surface-entry-id (window-entry w-wb))
                               (engine-focused-surface-id (session-engine *session*))))))
                   (window-close-request w-wb (session-engine *session*))
                   (pump 2))

                 ;; 5. Refcount-safe close cleanup for *terminal-readers* and *buffer-readers*
                 ;; Ensure both a-primary and a-agent observe term-301 (and close a-space/a-tab first).
                 (window-close-request w-space (session-engine *session*))
                 (window-close-request w-tab (session-engine *session*))
                 (pump 2)
                 (mc:set-side2-active-view a-primary :terminal)
                 (setf (mc::term-choice a-primary) term-301)
                 (mc::refresh a-primary)
                 (mc::refresh a-agent)
                 (let ((readers-before (gethash term-301 mc::*terminal-readers* 0)))
                   (drain-sent-types tr-a)
                   ;; Close detached w-agent; w-primary MUST keep reading!
                   (window-close-request w-agent (session-engine *session*))
                   (pump 2)
                   (let ((sent-after-detach-close (drain-sent-types tr-a)))
                     (check "Closing detached window removes it from session tracking and decrements *terminal-readers* without detaching shared terminal"
                       (and (= 2 readers-before)
                            (= 1 (gethash term-301 mc::*terminal-readers* 0))
                            (not (member w-agent (session-side2-detached-windows *session*)))
                            (not (member w-agent (session-native-windows *session*)))
                            (not (assoc "terminal.detach" sent-after-detach-close :test #'string=)))))
                   ;; Also test *buffer-readers* refcount safety with two windows on the Reviewer tab
                   (let* ((buf (generix.side2::%intern da 'side2-buffer 901))
                          (w-sp2 (detach-side2-space sp-main))
                          (a-sp2 (native-window-app w-sp2)))
                     (setf (generix.side2::side2-daemon-buffers da)
                           (adjoin buf (generix.side2::side2-daemon-buffers da)))
                     (mc:set-side2-active-view a-primary :reviewer)
                     (mc:set-side2-active-view a-sp2 :reviewer)
                     (setf (mc::review-buffer a-primary) buf
                           (mc::review-buffer a-sp2) buf)
                     (mc::sync-review-watch a-primary buf)
                     (mc::sync-review-watch a-sp2 buf)
                     (let ((buf-readers-before (gethash buf mc::*buffer-readers* 0)))
                       (window-close-request w-sp2 (session-engine *session*))
                       (pump 2)
                       (let ((buf-readers-mid (gethash buf mc::*buffer-readers* 0)))
                         (window-close-request w-primary (session-engine *session*))
                         (pump 2)
                         (check "Closing detached/primary Reviewer windows decrements *buffer-readers* 2 -> 1 -> 0 cleanly"
                           (and (= 2 buf-readers-before)
                                (= 1 buf-readers-mid)
                                (= 0 (gethash buf mc::*buffer-readers* 0))
                                (= 0 (gethash term-301 mc::*terminal-readers* 0))
                                (null (session-side2-win *session*)))))))))

               ;; Clean up remaining w-host
               (when (native-window-live-p w-host)
                 (window-close-request w-host (session-engine *session*)))
               (pump 2))))
      (dolist (w (copy-list (session-side2-detached-windows *session*)))
        (when (native-window-live-p w)
          (ignore-errors (window-close-request w (session-engine *session*)))))
      (when (and (session-side2-win *session*) (native-window-live-p (session-side2-win *session*)))
        (ignore-errors (window-close-request (session-side2-win *session*) (session-engine *session*))))
      (pump 2)
      (side2-disconnect ep-a)
      (side2-disconnect ep-b)
      (dismiss-notification :all))))

(defun focus-wins-pty-resize-tests ()
  "Verify that when two live Side2 windows view the same terminal, only the focused window
claims PTY size, unfocused duplicate stays observer, and switching focus transfers the claim."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "focus-host" :transport tr)))
    (unwind-protect
         (progn
           (deliver tr
                    (make-workspace-welcome
                     "focus-host" 710
                     '((10 "Work" ((20 "Main" (30)))))
                     '((30 "codex" "working" "Coding"))))
           (let* ((daemon (endpoint-daemon ep))
                  (term (side2-find-terminal daemon 30))
                  (w-a (invoke-command 'open-side2-mission-control nil))
                  (a-a (native-window-app w-a))
                  (w-b (detach-side2-agent term))
                  (a-b (native-window-app w-b)))
             (pump 2)
             ;; Make sure both windows are on Terminal tab with AUTO-CLAIM-P = T
             (mc:set-side2-compact-chrome a-a t)
             (mc:set-side2-active-view a-a :terminal)
             (setf (mc::auto-claim-p a-a) t
                   (mc::auto-claim-p a-b) t
                   (mc::term-choice a-a) term
                   (mc::term-choice a-b) term)
             ;; Deliver a binary S2F2 snapshot so terminal transitions to attached/ready (state = 2)
             (let ((snap (cl-side2:encode-s2f2-frame
                          :snapshot t :cols 80 :rows 24 :session-id 30 :generation 1
                          :dirty-rows (list (cons 0 (list (list :text "ready")))))))
               (cl-side2:mock-transport-inject-binary tr snap)
               (side2-poll))
             (mc::refresh a-a)
             (mc::refresh a-b)
             ;; Lay out Window A and Window B to distinct sizes so each wants a different PTY grid
             (ui-layout (ui-app-root a-a) 0 0 960 640)
             (ui-layout (ui-app-root a-b) 0 0 520 360)
             (setf (mc::term-claim a-a) nil (mc::term-claimed-size a-a) nil (mc::term-pending-size a-a) nil
                   (mc::term-claim a-b) nil (mc::term-claimed-size a-b) nil (mc::term-pending-size a-b) nil
                   (mc::last-window-focused-p a-a) nil (mc::last-window-focused-p a-b) nil)
             (drain-sent-types tr)

             ;; Focus Window A: A may claim, B must NOT claim!
             (invoke-command 'focus-window (window-entry w-a))
             (let* ((a-may (mc:side2-app-may-claim-terminal-p a-a term))
                    (b-may (mc:side2-app-may-claim-terminal-p a-b term))
                    (b-res (mc::claim-terminal-size a-b))
                    (sent-after-b (drain-sent-types tr))
                    (a-res (mc::claim-terminal-size a-a))
                    (sent-after-a (drain-sent-types tr)))
               (check "With Window A focused, only Window A claims PTY size; unfocused Window B stays observer"
                 (and a-may
                      (not b-may)
                      (null b-res)
                      (null (assoc "terminal.resize" sent-after-b :test #'string=))
                      a-res
                      (not (null (assoc "terminal.resize" sent-after-a :test #'string=)))
                      (eq term (mc::term-claim a-a))
                      (null (mc::term-claim a-b)))))

             ;; Now switch compositor focus to Window B and run %sync-side2!
             (invoke-command 'focus-window (window-entry w-b))
             (drain-sent-types tr)
             (generix.session::%sync-side2 *session*)
             (let ((sent-after-focus-b (drain-sent-types tr)))
               (check "Focusing Window B triggers focus-wins claim on B and demotes A to observer"
                 (and (mc:side2-app-may-claim-terminal-p a-b term)
                      (not (mc:side2-app-may-claim-terminal-p a-a term))
                      (not (null (assoc "terminal.resize" sent-after-focus-b :test #'string=)))
                      (eq term (mc::term-claim a-b))
                      (null (mc::term-claim a-a)))))

             ;; Closing Window B makes Window A the sole viewer -> A may claim again even if unfocused!
             (window-close-request w-b (session-engine *session*))
             (pump 2)
             (check "After closing duplicate viewer, sole remaining viewer may claim PTY size"
               (mc:side2-app-may-claim-terminal-p a-a term))

             (window-close-request w-a (session-engine *session*))
             (pump 2)))
      (side2-disconnect ep)
      (dismiss-notification :all))))

(defun reconnect-choice-tests ()
  "A daemon replacement changes object identity, even for a surviving PTY."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (other (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "return" :transport tr))
         (peer (side2-connect :name "other" :transport other)))
    (labels ((welcome (transport name id harness external)
               (let ((msg (make-workspace-welcome
                           name id '((10 "Main" ((20 "Test" (30 31)))))
                           (list '(30 "shell" "unknown" "") (list 31 harness "working" "")))))
                 (setf (gethash "external_session_id" (aref (gethash "terminals" msg) 1)) external)
                 (deliver transport msg)))
             (term (endpoint id) (side2-find-terminal (endpoint-daemon endpoint) id)))
      (unwind-protect
           (progn
             (welcome tr "return" 811 "codex" "thread-a")
             (welcome other "other" 812 "codex" "thread-a")
             (let* ((old (term ep 31))
                    (scope (mc:make-side2-detach-scope :kind :host :endpoint-name "return" :daemon-id 811))
                    (app (make-instance 'mc:mission-control-app :detach-scope scope))
                    (full (make-instance 'mc:mission-control-app)))
               (dolist (view (list app full))
                 (setf (ui-selected-index (mc::widget view :tabs)) mc::*terminal-tab*
                       (mc::term-choice view) old
                       (mc::layout-target view) old
                       (mc::prompt-target view) (side2-terminal-agent old)))
               (setf (endpoint-state ep) :disconnected)
               (check "Both views keep a disconnected agent out of the input path"
                 (and (null (mc::choose-terminal app)) (null (mc::term-choice app))
                      (null (mc::choose-terminal full)) (null (mc::term-choice full))
                      (eq old (mc::reconnect-choice app))))
               (deliver other (cl-side2:jhash
                               "type" "event" "event" "prompt.created"
                               "payload" (cl-side2:jhash "session_id" "31" "prompt_id" "60"
                                                         "prompt_epoch" "1" "question" "Other host?"
                                                         "options" #("Wait"))))
               (setf (mc::prompt-target full) nil)
               (check "While waiting for a new list the matching number on another host cannot offer its question"
                 (and (side2-session-prompt (term peer 31)) (null (mc::current-prompt full))))
               (welcome tr "return" 813 "codex" "thread-a")
               (let ((new (term ep 31)))
                 (check "The same host, terminal and agent thread restore both detached and full views"
                   (and (not (eq old new)) (eq new (mc::choose-terminal app))
                        (eq new (mc::choose-terminal full))
                        (eq new (mc::layout-target app))
                        (eq (side2-terminal-agent new) (mc::prompt-target app))
                        (not (eq new (term peer 31)))))
                 (deliver tr (cl-side2:jhash
                              "type" "event" "event" "prompt.created"
                              "payload" (cl-side2:jhash "session_id" "31" "prompt_id" "60"
                                                        "prompt_epoch" "1" "question" "Restored?"
                                                        "options" #("Continue"))))
                 (mc::show-terminal app new)
                 (check "Only the restored session owns the prompt dock, including a reused ID and epoch"
                   (and (side2-session-prompt new)
                        (eq (side2-session-prompt new) (mc::current-prompt app))
                        (eq :blocked (mc:side2-node-status-dot new))))
                 (welcome tr "return" 814 "codex" "different")
                 (check "A reused number cannot silently redirect input to another thread or host"
                   (and (null (mc::choose-terminal app)) (null (mc::choose-terminal full))
                        (null (mc::term-choice app)) (null (mc::term-choice full))))
                 (mc::show-terminal app nil)
                 (welcome tr "return" 815 "claude" "thread-a")
                 (check "The same external ID under a different harness is not a match"
                   (null (mc::choose-terminal app)))
                 (setf (mc::term-choice full) (term peer 30))
                 (welcome tr "return" 816 "codex" "thread-a")
                 (check "An explicit choice during resync wins over the former session"
                   (and (eq (term peer 30) (mc::choose-terminal full))
                        (null (mc::reconnect-choice full))
                        (eq (term ep 31) (mc::choose-terminal app))))
                 (setf (mc::detach-scope app)
                       (mc:make-side2-detach-scope :kind :agent :endpoint-name "return"
                                                   :daemon-id 816 :terminal-id 30))
                 (welcome tr "return" 817 "codex" "thread-a")
                 (check "A surviving shell outside the detached scope cannot be restored"
                   (not (eq (term ep 31) (mc::choose-terminal app)))))))
        (side2-disconnect ep)
        (side2-disconnect peer)
        (dismiss-notification :all)))))

(defun graceful-disconnect-and-removal-tests ()
  "Verify graceful status banners (no crash) when scoped host disconnects or space/tab/agent is removed."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "flaky-host" :transport tr)))
    (unwind-protect
         (progn
           (deliver tr
                    (make-workspace-welcome
                     "flaky-host" 720
                     '((10 "EphemeralSpace" ((20 "EphemeralTab" (30 31)))))
                     '((30 "codex" "working" "Job 1")
                       (31 "claude" "idle" "Job 2"))))
           (let* ((daemon (endpoint-daemon ep))
                  (sp (side2-find-space daemon 10))
                  (tb (side2-find-tab daemon 20))
                  (tm (side2-find-terminal daemon 30))
                  (w-host (detach-side2-host ep))
                  (w-space (detach-side2-space sp))
                  (w-tab (detach-side2-tab tb))
                  (w-agent (detach-side2-agent tm))
                  (a-host (native-window-app w-host))
                  (a-space (native-window-app w-space))
                  (a-tab (native-window-app w-tab))
                  (a-agent (native-window-app w-agent)))
             (pump 3)
             ;; 1. Remove terminal 30 while host stays live
             (deliver tr
                      (make-workspace-welcome
                       "flaky-host" 720
                       '((10 "EphemeralSpace" ((20 "EphemeralTab" (31)))))
                       '((31 "claude" "idle" "Job 2"))))
             (generix.session::%sync-side2 *session*)
             (pump 2)
             (check "Removing scoped agent shows graceful status banner without crashing"
               (and (ui-visible-p (mc::widget a-agent :detach-status-banner))
                    (search "exited or was removed"
                            (ui-label-text (mc::widget a-agent :detach-banner-label)))
                    (null (mc::term-terminal (mc::widget a-agent :terminal-view)))
                    (not (ui-visible-p (mc::widget a-host :detach-status-banner)))))

             ;; 2. Disconnect host altogether
             (cl-side2:mock-transport-inject-close tr)
             (side2-poll)
             (generix.session::%sync-side2 *session*)
             (pump 2)
             (check "Disconnecting scoped host shows reconnect status banner on all detached windows cleanly"
               (and (ui-visible-p (mc::widget a-host :detach-status-banner))
                    (ui-visible-p (mc::widget a-host :detach-banner-reconnect))
                    (search "disconnected"
                            (ui-label-text (mc::widget a-host :detach-banner-label)))
                    (ui-visible-p (mc::widget a-space :detach-status-banner))
                    (ui-visible-p (mc::widget a-tab :detach-status-banner))))

             (dolist (w (list w-host w-space w-tab w-agent))
               (when (native-window-live-p w)
                 (window-close-request w (session-engine *session*))))
             (pump 2)))
      (side2-disconnect ep)
      (dismiss-notification :all))))

(defun idle-zero-alloc-tests ()
  "Prove 0 B steady-state idle allocation across 4,096 session-step iterations AND
64 steady-state detached UI renders (including detach header bar & disconnect banner)
using SETTLED-HEAP-BYTES."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "idle-host" :transport tr)))
    (unwind-protect
         (progn
           (deliver tr
                    (make-workspace-welcome
                     "idle-host" 730
                     '((10 "IdleSpace" ((20 "IdleTab" (30)))))
                     '((30 "codex" "idle" "Waiting"))))
           (let* ((daemon (endpoint-daemon ep))
                  (term (side2-find-terminal daemon 30))
                  (w-prim (invoke-command 'open-side2-mission-control nil))
                  (w-host (detach-side2-host ep))
                  (w-agent (detach-side2-agent term))
                  (a-host (native-window-app w-host))
                  (a-agent (native-window-app w-agent))
                  (next (generix.session::next-widget-poll *session*)))
             (unwind-protect
                  (progn
                    (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
                    (dismiss-notification :all)
                    ;; Warm up rendering and caches completely
                    (pump 16)
                    ;; Fast hosts can run thousands of cycles before the tab
                    ;; indicator finishes gliding. Advance its animation clock
                    ;; and drain the final repaints before measuring idle.
                    (generix.motion:motion-step-all (+ 2000 (funcall generix.motion:*motion-now-fn*)))
                    (pump 2)
                    (check "Detached windows have reached idle before sampling"
                      (not (generix.motion:motion-any-active-p)))
                    (let ((b0 (settled-heap-bytes)))
                      (dotimes (i 4096)
                        (session-step *session* :timeout-ms 0))
                      (let ((delta (- (settled-heap-bytes) b0)))
                        (check (format nil "4,096 idle session-steps with primary + 2 detached Side2 windows allocate 0 B (got ~D B)" delta)
                          (zerop delta))))
                    ;; Also verify 0 B steady-state ui-render for detach header bar & status banner!
                    (let ((canvas (make-rgba-canvas 640 480))
                          (theme (generix.theme:active-theme)))
                      (unwind-protect
                           (progn
                             (dolist (app (list a-host a-agent))
                               (let ((root (ui-app-root app))
                                     (dbar (mc::widget app :detach-bar)))
                                 (ui-layout root 0 0 640 480)
                                 (dotimes (i 4) (ui-render dbar canvas theme root))
                                 (let ((b0 (settled-heap-bytes)))
                                   (dotimes (i 64) (ui-render dbar canvas theme root))
                                   (let ((delta (- (settled-heap-bytes) b0)))
                                     (check (format nil "64 steady-state renders of :detach-bar (~S) allocate 0 B (got ~D B)"
                                                    (getf (mc:side2-detach-scope app) :kind) delta)
                                       (zerop delta))))))
                             ;; Disconnect and check banner steady-state 0 B render
                             (cl-side2:mock-transport-inject-close tr)
                             (side2-poll)
                             (generix.session::%sync-side2 *session*)
                             (let ((root (ui-app-root a-host))
                                   (banner (mc::widget a-host :detach-status-banner)))
                               (ui-layout root 0 0 640 480)
                               (dotimes (i 4) (ui-render banner canvas theme root))
                               (let ((b0 (settled-heap-bytes)))
                                 (dotimes (i 64) (ui-render banner canvas theme root))
                                 (let ((delta (- (settled-heap-bytes) b0)))
                                   (check (format nil "64 steady-state renders of :detach-status-banner allocate 0 B (got ~D B)" delta)
                                     (zerop delta))))))
                        (destroy-rgba-canvas canvas))))
               (setf (generix.session::next-widget-poll *session*) next)
               (dolist (w (list w-prim w-host w-agent))
                 (when (native-window-live-p w)
                   (window-close-request w (session-engine *session*))))
               (pump 2))))
      (side2-disconnect ep)
      (dismiss-notification :all))))

(with-checks ("Side2 Scoped Detached Windows")
  (unwind-protect
       (progn
         (doc-and-command-tests)
         (let ((*session* (make-workspace-session
                           :library "build/libhal_mock.so"
                           :headless-p t :nested-p nil
                           :width 1280 :height 800
                           :launch-listener-p nil :launch-inspector-p nil)))
           (unwind-protect
                (progn
                  (scoped-detach-tests)
                  (focus-wins-pty-resize-tests)
                  (reconnect-choice-tests)
                  (graceful-disconnect-and-removal-tests)
                  (idle-zero-alloc-tests))
             (destroy-desktop-session *session*))))
    (side2-disconnect-all)
    (ignore-errors (sb-posix:rmdir *directory*))))
