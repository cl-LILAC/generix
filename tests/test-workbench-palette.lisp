(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-palette-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:s2 #:generix.side2)))
(in-package #:generix.workbench-palette-tests)

(defvar *session*)
(defvar *app*)
(defvar *win*)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun pump (&optional (n 1) (timeout-ms 0))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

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

(defun press (button state &optional (mods 0))
  (hal-inject-pointer-button (session-backend *session*) button state mods)
  (pump))

(defun click (node &optional (button 272) (mods 0))
  (at (+ (ui-x node) (max 5 (floor (ui-w node) 2)))
      (+ (ui-y node) (max 6 (floor (ui-h node) 2))))
  (press button 1 mods)
  (press button 0 mods))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun all-nodes (&optional (node (ui-app-root *app*)))
  (cons node (when (typep node 'ui-container)
               (loop for kid in (ui-children node) append (all-nodes kid)))))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
  (let* ((root (ui-app-root *app*))
         (quiet-ticks (round (* 0.25 internal-time-units-per-second)))
         (deadline (+ (get-internal-real-time)
                      (round (* 2.5 internal-time-units-per-second))))
         (quiet-since (get-internal-real-time))
         (last-paints (ui-paint-count root))
         (last-uploads (ui-upload-count root)))
    (loop
      (setf (generix.session::next-widget-poll *session*)
            (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
      (pump 4 0)
      (let ((now (get-internal-real-time))
            (p (ui-paint-count root))
            (u (ui-upload-count root)))
        (if (and (= p last-paints) (= u last-uploads))
            (when (>= (- now quiet-since) quiet-ticks) (return))
            (setf last-paints p last-uploads u quiet-since now))
        (when (> now deadline) (return))
        (sleep 0.01))))
  (pump 60 0)
  (setf (generix.session::next-widget-poll *session*)
        (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
  (let* ((root (ui-app-root *app*))
         (paints (ui-paint-count root))
         (uploads (ui-upload-count root)))
    (sb-ext:gc :full t)
    (when (fboundp 'sb-impl::run-pending-finalizers)
      (funcall 'sb-impl::run-pending-finalizers))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump 4096 0)
      (let ((bytes (- (sb-ext:get-bytes-consed) before))
            (dp (- (ui-paint-count root) paints))
            (du (- (ui-upload-count root) uploads)))
        (check (format nil "~A, 4096 idle steps: ~D B (paints=+~D uploads=+~D)" label bytes dp du)
          (and (zerop bytes) (zerop dp) (zerop du)))))))

;;; ---------------------------------------------------------------------------
;;; 1. Tree Invariants, Lazy Workspace File Index & Ctrl+P Opening
;;; ---------------------------------------------------------------------------

(defun workspace-index-and-file-open-tests (ws-dir)
  ;; Single ui-tab-view invariant (only drawer-tabs may be a non-deck ui-tab-view)
  (let ((tab-views (remove-if-not (lambda (n)
                                    (and (typep n 'ui-tab-view)
                                         (not (typep n 'wb::deck))))
                                  (all-nodes))))
    (check "Workbench maintains single-ui-tab-view invariant with palette + attention strip mounted"
      (and (= 1 (length tab-views))
           (typep (find-id :quick-jump-bar) 'ui-vstack)
           (typep (find-id :attention-strip) 'ui-hstack)
           (not (wb:attention-strip-visible-p *app*)))))

  ;; Populate sample workspace with valid files and ignored artifacts
  (let ((alpha (write-text (merge-pathnames "src/alpha-widget.lisp" ws-dir)
                           (format nil "(in-package #:cl-user)~%~%(defun alpha-init (x)~%  (+ x 1))~%~%(defclass alpha-box () ())~%~%(defstruct alpha-rec name val)~%~%(defparameter *alpha-flag* t)~%")))
        (guide (write-text (merge-pathnames "docs/guide.md" ws-dir)
                           (format nil "# Guide Title~%~%Intro paragraph.~%~%## Deep Section~%~%Details here.~%")))
        (logs-file (write-text (merge-pathnames "src/logs-helper.lisp" ws-dir)
                               (format nil "(defun helper-log () nil)~%"))))
    (declare (ignore guide logs-file))
    (write-text (merge-pathnames ".git/HEAD" ws-dir) "ref: refs/heads/main")
    (write-text (merge-pathnames "build/artifact.o" ws-dir) "ELF")
    (write-text (merge-pathnames "src/stale.fasl" ws-dir) "FASL")

    ;; Set workspace root -> index must remain lazy (:unindexed) across idle pumps
    (wb:set-workbench-workspace-root ws-dir *app*)
    (pump 6)
    (check "Setting workspace root stays lazy across idle sync (never scans during idle)"
      (eq :unindexed wb::*workspace-file-index-root*))

    ;; Ctrl+P opens Quick-Jump and lazily scans workspace files
    (key #x70 #x04)
    (pump 3)
    (let* ((idx wb::*workspace-file-index*)
           (rels (mapcar #'car idx)))
      (check "Ctrl+P lazily indexes workspace files while skipping .git, build, and *.fasl"
        (and (wb:quick-jump-open-p *app*)
             (eq (find-id :quick-jump-input) (ui-focused-node (ui-app-root *app*)))
             (member "src/alpha-widget.lisp" rels :test #'string=)
             (member "docs/guide.md" rels :test #'string=)
             (not (some (lambda (r) (search ".git" r)) rels))
             (not (some (lambda (r) (search "build/" r)) rels))
             (not (some (lambda (r) (search ".fasl" r)) rels)))))

    ;; Filter to alpha-widget.lisp and press Enter -> opens in Editor and focuses it
    (setf (ui-value (find-id :quick-jump-input)) "alpha-widget.lisp")
    (pump 2)
    (key #xFF0D 0)
    (pump 3)
    (check "Selecting a workspace file in Ctrl+P opens it in Editor and closes palette"
      (and (not (wb:quick-jump-open-p *app*))
           (eq :code (wb:workbench-mode *app*))
           (equal (truename alpha) (ed:buffer-pathname (wb:code-buffer (wb:workbench-code *app*))))
           (eq (wb:workbench-code *app*) (ui-focused-node (ui-app-root *app*)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Recent Files Tracking & State Persistence
;;; ---------------------------------------------------------------------------

(defun recent-files-and-persistence-tests (ws-dir)
  (let ((alpha (truename (merge-pathnames "src/alpha-widget.lisp" ws-dir)))
        (guide (truename (merge-pathnames "docs/guide.md" ws-dir))))
    (wb::open-document *app* guide)
    (pump 2)
    (check "Opening documents records most-recent-first entries in *workbench-recent-files*"
      (and (string= (namestring guide) (first wb:*workbench-recent-files*))
           (string= (namestring alpha) (second wb:*workbench-recent-files*))))

    ;; Persist state, wipe live values, restore from disk
    (wb:save-workbench-state *app*)
    (wb:set-workbench-workspace-root nil)
    (setf wb:*workbench-recent-files* nil)
    (wb:restore-workbench-state *app*)
    (pump 2)
    (check "save/restore-workbench-state persists :workspace-root and :recent-files cleanly"
      (and (equal (truename ws-dir) (wb:workbench-workspace-root))
           (string= (namestring guide) (first wb:*workbench-recent-files*))
           (string= (namestring alpha) (second wb:*workbench-recent-files*))))))

;;; ---------------------------------------------------------------------------
;;; 3. Smart Fuzzy Scoring & "Logs" Ranking
;;; ---------------------------------------------------------------------------

(defun fuzzy-ranking-tests ()
  (let ((s-exact  (wb::%fuzzy-score "Logs" "Logs"))
        (s-prefix (wb::%fuzzy-score "Logs" "Logs Viewer"))
        (s-wb     (wb::%fuzzy-score "Logs" "Open Logs"))
        (s-sub    (wb::%fuzzy-score "Logs" "Catalogs"))
        (s-seq    (wb::%fuzzy-score "Logs" "Local Object Group Settings"))
        (s-none   (wb::%fuzzy-score "Logs" "Editor")))
    (check "Fuzzy scoring ranks exact > prefix > word-boundary > substring > subsequence > nil"
      (and s-exact s-prefix s-wb s-sub s-seq (null s-none)
           (> s-exact s-prefix s-wb s-sub s-seq 0))))

  ;; Even with src/logs-helper.lisp in the workspace, typing "Logs" picks Logs mode #1
  (wb:select-mode *app* :code)
  (pump 2)
  (key #x70 #x04)
  (pump 2)
  (setf (ui-value (find-id :quick-jump-input)) "Logs")
  (pump 2)
  (let* ((st (wb::%get-jump-state *app*))
         (top (first (wb::jump-state-items st))))
    (check "Typing 'Logs' in Ctrl+P ranks MODE 'Logs' #1 ahead of workspace files"
      (and top
           (string= "MODE" (wb::jump-item-kind top))
           (string= "Logs" (wb::jump-item-label top)))))
  (key #xFF0D 0)
  (pump 3)
  (check "Pressing Enter on 'Logs' jumps straight to :logs mode"
    (and (not (wb:quick-jump-open-p *app*))
         (eq :logs (wb:workbench-mode *app*)))))

;;; ---------------------------------------------------------------------------
;;; 4. Ctrl+Shift+P / > Command Palette Execution
;;; ---------------------------------------------------------------------------

(defun command-palette-tests ()
  (wb:select-mode *app* :code)
  (setf (wb:rail-mode *app*) :full)
  (pump 2)
  ;; Ctrl+Shift+P opens Command Palette pre-populated with "> "
  (key #x50 #x05)
  (pump 3)
  (check "Ctrl+Shift+P opens Quick-Jump pre-populated with '> ' in command mode"
    (and (wb:quick-jump-open-p *app*)
         (string= "> " (ui-value (find-id :quick-jump-input)))
         (string= "COMMANDS >" (ui-label-text (find-id :quick-jump-badge)))))

  ;; Execute "Toggle Slim Rail" via Command Palette
  (setf (ui-value (find-id :quick-jump-input)) "> Toggle Slim Rail")
  (pump 2)
  (key #xFF0D 0)
  (pump 3)
  (check "Executing '> Toggle Slim Rail' switches rail to :SLIM and closes palette"
    (and (not (wb:quick-jump-open-p *app*))
         (eq :slim (wb:rail-mode *app*))))
  (setf (wb:rail-mode *app*) :full)
  (pump 2)

  ;; Execute "Switch Theme: Indigo" via Command Palette
  (let ((orig-theme (setting-value :active-theme)))
    (unwind-protect
         (progn
           (wb:open-command-palette *app*)
           (pump 2)
           (setf (ui-value (find-id :quick-jump-input)) "> Switch Theme: Indigo")
           (pump 2)
           (key #xFF0D 0)
           (pump 3)
           (check "Executing '> Switch Theme: Indigo' updates active theme live"
             (eq :motif-indigo (setting-value :active-theme))))
      (when orig-theme
        (generix.theme:switch-theme orig-theme)
        (pump 2))))

  ;; Verify registered Generix list-commands entries appear under >
  (wb:open-command-palette *app*)
  (pump 2)
  (check "Command palette reuses the shared Generix UI chooser toolkit (ui-chooser-panel + ui-readline-input)"
    (and (typep (find-id :quick-jump-bar) 'ui-chooser-panel)
         (typep (find-id :quick-jump-input) 'ui-readline-input)
         (= 6 (length (chooser-panel-chips (find-id :quick-jump-bar))))))
  ;; Readline chords (Ctrl+U kills to start of line) and Tab mode cycling
  (setf (ui-value (find-id :quick-jump-input)) "> open-workbench")
  (generix.ui::text-move (find-id :quick-jump-input) 16 nil)
  (pump 2)
  (let* ((st (wb::%get-jump-state *app*))
         (items (wb::jump-state-items st)))
    (check "Command palette includes registered Generix list-commands entries and renders ui-chooser-row items"
      (and (some (lambda (it) (string= "GX-CMD" (wb::jump-item-kind it))) items)
           (typep (first (ui-children (find-id :quick-jump-results))) 'ui-chooser-row))))
  (key #x75 #x04) ; Ctrl+U clears line via ui-readline-input
  (pump 2)
  (check "Ctrl+U kills query text via shared ui-readline-input"
    (string= "" (ui-value (find-id :quick-jump-input))))
  (key #xFF09 0) ; Tab cycles All -> > Cmds
  (pump 2)
  (check "Tab cycles palette mode chips to > Cmds"
    (string= "COMMANDS >" (ui-label-text (find-id :quick-jump-badge))))
  (key #xFF09 0) ; Tab cycles > Cmds -> ? Files
  (pump 2)
  (check "Tab cycles palette mode chips to ? Files"
    (string= "FILES ?" (ui-label-text (find-id :quick-jump-badge))))
  (key #xFF09 0) ; Tab cycles ? Files -> # Agts
  (pump 2)
  (check "Tab cycles palette mode chips to # Agts"
    (string= "AGENTS #" (ui-label-text (find-id :quick-jump-badge))))
  (key #xFF1B 0)
  (pump 2)
  ;; Verify unified File Finder create-on-miss + Save As dialog + smooth zero-layout scroll
  (wb:open-file-finder *app*)
  (pump 2)
  (setf (ui-value (find-id :quick-jump-input)) "? src/newly-created-test.lisp")
  (pump 2)
  (key #xFF0D 0)
  (pump 3)
  (let* ((code (wb:workbench-code *app*))
         (buf (wb:code-buffer code))
         (created-path (ed:buffer-pathname buf)))
    (check "Unmatched valid path in unified File Finder opens empty buffer targeting that path"
      (and (not (wb:quick-jump-open-p *app*))
           created-path
           (search "newly-created-test.lisp" (namestring created-path))
           (ed:buffer-modified-p buf)))
    ;; Save writes straight to the new path!
    (ed:editor-host-action code :save-buffer *win* (session-engine *session*))
    (pump 2)
    (check "Ctrl+S on new-path buffer writes directly to disk"
      (and (probe-file created-path) (not (ed:buffer-modified-p buf))))
    (ignore-errors (delete-file created-path)))
  ;; Invalid path opens untitled buffer and Ctrl+S surfaces inline Save As bar!
  (wb:open-file-finder *app*)
  (pump 2)
  (setf (ui-value (find-id :quick-jump-input)) "? not a valid???path")
  (pump 2)
  (key #xFF0D 0)
  (pump 3)
  (let* ((code (wb:workbench-code *app*))
         (buf (wb:code-buffer code)))
    (check "Unmatched invalid path opens untitled buffer"
      (null (ed:buffer-pathname buf)))
    (ed:editor-host-action code :save-buffer *win* (session-engine *session*))
    (pump 2)
    (check "Ctrl+S on untitled buffer surfaces inline Save As path dialog"
      (wb:save-as-dialog-open-p *app*))
    (wb:close-save-as-dialog *app* :focus t)
    (pump 2))
  ;; Verify smooth ui-code-view scroll does NOT trigger full-root layout!
  (let* ((code (wb:workbench-code *app*))
         (root (ui-app-root *app*))
         (long-buf (ed:make-editor-buffer
                    :name "scroll-test.lisp"
                    :text (with-output-to-string (s)
                            (dotimes (i 120) (format s "(defun line-~D () ~D)~%" i i))))))
    (wb::select-buffer *app* long-buf)
    (pump 3)
    (let ((layouts-before (ui-layout-count root)))
      (dotimes (i 4)
        (ui-handle-scroll code 0.0f0 15.0f0 1)
        (pump 1))
      (check "Workbench ui-code-view wheel scroll advances viewport with ZERO full-root re-layouts"
        (and (>= (ed:buffer-scroll-line long-buf) 12)
             (= layouts-before (ui-layout-count root)))))))

;;; ---------------------------------------------------------------------------
;;; 5. @ Buffer Symbols & : Line Jump
;;; ---------------------------------------------------------------------------

(defun symbols-and-line-jump-tests (ws-dir)
  (let ((alpha (merge-pathnames "src/alpha-widget.lisp" ws-dir))
        (guide (merge-pathnames "docs/guide.md" ws-dir)))
    (wb:select-mode *app* :code)
    (wb::open-document *app* alpha)
    (pump 2)
    (let ((buf (wb:code-buffer (wb:workbench-code *app*))))
      (setf (ed:buffer-cursor-line buf) 0 (ed:buffer-cursor-col buf) 0)
      ;; @ symbol scan
      (wb:open-quick-jump *app* "@ ")
      (pump 2)
      (let* ((st (wb::%get-jump-state *app*))
             (labels (mapcar #'wb::jump-item-label (wb::jump-state-items st))))
        (check "@ prefix scans top-level Lisp definitions in active buffer"
          (and (string= "SYMBOLS @" (ui-label-text (find-id :quick-jump-badge)))
               (member "alpha-init" labels :test #'string=)
               (member "alpha-box" labels :test #'string=)
               (member "alpha-rec" labels :test #'string=)
               (member "*alpha-flag*" labels :test #'string=))))
      ;; Jump directly to alpha-rec (1-based line 8 -> 0-based index 7)
      (setf (ui-value (find-id :quick-jump-input)) "@ alpha-rec")
      (pump 2)
      (key #xFF0D 0)
      (pump 3)
      (check "@ alpha-rec + Enter jumps cursor directly to defstruct line"
        (and (not (wb:quick-jump-open-p *app*))
             (= 7 (ed:buffer-cursor-line buf))))

      ;; :3 line jump (1-based line 3 -> 0-based index 2)
      (wb:open-quick-jump *app* ":3")
      (pump 2)
      (check ": prefix switches badge to GO TO LINE :"
        (string= "GO TO LINE :" (ui-label-text (find-id :quick-jump-badge))))
      (key #xFF0D 0)
      (pump 3)
      (check ":3 + Enter jumps cursor directly to line 3 (0-based 2)"
        (and (not (wb:quick-jump-open-p *app*))
             (= 2 (ed:buffer-cursor-line buf)))))

    ;; Markdown headings with @
    (wb::open-document *app* guide)
    (pump 2)
    (let ((gbuf (wb:code-buffer (wb:workbench-code *app*))))
      (setf (ed:buffer-cursor-line gbuf) 0 (ed:buffer-cursor-col gbuf) 0)
      (wb:open-quick-jump *app* "@ Deep Section")
      (pump 2)
      (key #xFF0D 0)
      (pump 3)
      (check "@ heading jump navigates directly to Markdown ## Deep Section (line 5 / index 4)"
        (= 4 (ed:buffer-cursor-line gbuf))))))

;;; ---------------------------------------------------------------------------
;;; 6. Live Side2 Discovery & Inline Waiting-Agent Attention Strip
;;; ---------------------------------------------------------------------------

(defun side2-and-attention-strip-tests ()
  (let ((orig-endpoints s2::*endpoints*)
        (orig-gen s2::*model-generation*))
    (unwind-protect
         (let* ((ep (make-instance 's2:side2-cl-endpoint :name "mock-host" :socket-path "/tmp/mock-s2.sock"))
                (daemon (make-instance 's2:side2-daemon :id 99 :endpoint ep))
                (space (s2::%intern daemon 's2:side2-space 1))
                (tab (s2::%intern daemon 's2:side2-tab 10))
                (term (s2::%intern daemon 's2:side2-terminal 7))
                (agent (s2::%intern daemon 's2:side2-agent 7))
                (prompt1 (s2::%intern daemon 's2:side2-prompt 101 :epoch 1)))
           (setf (s2:endpoint-state ep) :connected
                 (s2:endpoint-daemon ep) daemon
                 (s2:side2-space-name space) "generix-space"
                 (s2:side2-space-cwd space) "/home/user/generix"
                 (s2:side2-tab-space tab) space
                 (s2:side2-tab-title tab) "build-tab"
                 (s2:side2-space-tabs space) (list tab)
                 (s2:side2-terminal-cols term) 120
                 (s2:side2-terminal-rows term) 40
                 (s2:side2-terminal-alive-p term) t
                 (s2:side2-agent-state agent) :blocked
                 (s2:side2-agent-harness agent) "claude"
                 (s2:side2-agent-detail agent) "Waiting for patch approval"
                 (s2:side2-prompt-session-id prompt1) 7
                 (s2:side2-prompt-question prompt1) "Apply patch to workbench?"
                 (s2:side2-prompt-options prompt1) '("Approve" "Skip" "Abort")
                 (s2:side2-prompt-status prompt1) :open
                 (s2:side2-daemon-spaces daemon) (list space)
                 (s2:side2-daemon-terminals daemon) (list term)
                 (s2:side2-daemon-agents daemon) (list agent)
                 (s2:side2-daemon-prompts daemon) (list prompt1)
                 s2::*endpoints* (list ep))
           (s2::%touch)
           (pump 4)

           ;; 1. Verify Quick-Jump discovers S2-AGENT, S2-TERM, S2-SPACE, S2-TAB
           (let* ((cands (wb::%collect-jump-candidates *app*))
                  (kinds (mapcar #'wb::jump-item-kind cands)))
             (check "Quick-Jump discovers live Side2 Agents, Terminals, Spaces, and Tabs"
               (and (member "S2-AGENT" kinds :test #'string=)
                    (member "S2-TERM" kinds :test #'string=)
                    (member "S2-SPACE" kinds :test #'string=)
                    (member "S2-TAB" kinds :test #'string=))))

           ;; 2. Verify Attention Strip appears with badge and 3 quick-answer buttons
           (let ((badge (find-id :attention-badge))
                 (opt0 (find-id :attention-opt-0))
                 (opt1 (find-id :attention-opt-1))
                 (opt2 (find-id :attention-opt-2)))
             (check "Inline Attention Strip appears when a Side2 agent prompt is open"
               (and (wb:attention-strip-visible-p *app*)
                    (search "AGENT WAITING:" (ui-label-text badge))
                    (search "Apply patch to workbench?" (ui-label-text badge))
                    (ui-visible-p opt0) (string= "1 Approve" (ui-label-text opt0))
                    (ui-visible-p opt1) (string= "2 Skip" (ui-label-text opt1))
                    (ui-visible-p opt2) (string= "3 Abort" (ui-label-text opt2)))))

           ;; 3. Dismiss [x] hides strip for this prompt
           (click (find-id :attention-dismiss))
           (pump 3)
           (check "Clicking [×] dismisses the Attention Strip for the current prompt"
             (not (wb:attention-strip-visible-p *app*)))

           ;; 4. A new prompt brings the Attention Strip back
           (let ((prompt2 (s2::%intern daemon 's2:side2-prompt 102 :epoch 2)))
             (setf (s2:side2-prompt-session-id prompt2) 7
                   (s2:side2-prompt-question prompt2) "Run test suite now?"
                   (s2:side2-prompt-options prompt2) '("Yes" "No")
                   (s2:side2-prompt-status prompt2) :open
                   (s2:side2-daemon-prompts daemon) (list prompt1 prompt2))
             (s2::%touch)
             (pump 4)
             (check "A newly opened prompt re-shows the Attention Strip with 2 option buttons"
               (and (wb:attention-strip-visible-p *app*)
                    (search "Run test suite now?" (ui-label-text (find-id :attention-badge)))
                    (ui-visible-p (find-id :attention-opt-0))
                    (ui-visible-p (find-id :attention-opt-1))
                    (not (ui-visible-p (find-id :attention-opt-2)))))

             ;; 4b. Clicking quick-answer button invokes side2-answer-prompt cleanly
             (let ((answered nil)
                   (orig-fn (fdefinition 's2:side2-answer-prompt)))
               (unwind-protect
                    (progn
                      (setf (fdefinition 's2:side2-answer-prompt)
                            (lambda (p opt)
                              (setf answered (list p opt))
                              (setf (s2:side2-prompt-status p) "answered")
                              (s2::%touch)
                              t))
                      (click (find-id :attention-opt-0))
                      (pump 3)
                      (check "Clicking quick-answer button 1 invokes side2-answer-prompt with (prompt 0)"
                        (and (eq prompt2 (first answered))
                             (eql 0 (second answered)))))
                 (setf (fdefinition 's2:side2-answer-prompt) orig-fn))))

           ;; 5. Resolving all prompts automatically hides the Attention Strip
           (setf (s2:side2-daemon-prompts daemon) nil)
           (s2::%touch)
           (pump 4)
           (check "Resolving all prompts automatically hides the Attention Strip"
             (not (wb:attention-strip-visible-p *app*))))
      ;; Always restore Side2 globals cleanly
      (setf s2::*endpoints* orig-endpoints
            s2::*model-generation* orig-gen)
      (s2::%touch)
      (pump 3))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Workbench Unified Palette, Workspace Root & Attention Strip Suite")
  (with-temp-dir (home "workbench-palette-home-" :in "build/")
    (let* ((ws-dir (merge-pathnames "workspace/" home))
           (wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb::*workbench-pins-loaded-path* :unloaded)
           (wb:*workbench-workspace-root* nil)
           (wb:*workbench-recent-files* nil)
           (wb::*workspace-file-index* nil)
           (wb::*workspace-file-index-root* :unindexed)
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* nil))
      (ensure-directories-exist ws-dir)
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (ensure-fonts-loaded)
      (let ((*session* (make-workspace-session
                         :library "build/libhal_mock.so"
                         :headless-p t :nested-p nil :width 1280 :height 800
                         :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 4)
               (setf *win* (invoke-command 'open-workbench nil)
                     *app* (native-window-app *win*))
               (pump 8)
               (workspace-index-and-file-open-tests ws-dir)
               (recent-files-and-persistence-tests ws-dir)
               (fuzzy-ranking-tests)
               (command-palette-tests)
               (symbols-and-line-jump-tests ws-dir)
               (side2-and-attention-strip-tests)
               ;; Strict 0 B idle allocation gate after all palette & attention-strip activity
               (wb:select-mode *app* :code)
               (allocation-gate "Workbench idle (Unified Palette + Workspace Root + Attention Strip)"))
          (ignore-errors (destroy-desktop-session *session*)))))))
