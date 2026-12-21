;;;; Exercise the real Workbench and reload command. A private stub stands in
;;;; for lilac-ctl so the test cannot change any installed desktop generation.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/core")
(asdf:load-system "generix/epoch")
(load "tests/test-helpers.lisp")

(defpackage #:generix.world-workbench-tests
  (:use #:cl #:generix.test-helpers #:generix.protocol #:generix.session #:generix.ui)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:world #:generix.world) (#:ep #:generix.epoch) (#:settings #:generix.settings)))
(in-package #:generix.world-workbench-tests)

(defvar *startup-count* 0)
(defvar *plugin-count* 0)
(defvar *app*)
(defvar *session*)
(defvar *capture* (uiop:getenvp "GENERIX_WORLD_CAPTURE"))

(defun put (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun pump (&optional (count 1))
  (dotimes (i count) (session-step *session* :timeout-ms (if *capture* 16 0))))

(defun epoch-app ()
  (and ep::*epoch-window* (generix.windows:native-window-app ep::*epoch-window*)))

(defun epoch-widget (id)
  (or (ui-find-node (ui-app-root (epoch-app)) id)
      (error "Missing Epoch control ~A. ~A" id (ep::message (epoch-app)))))

(defun wait-for-job ()
  (loop with deadline = (+ (get-internal-real-time) (* 8 internal-time-units-per-second))
        do (pump)
        until (and (not world::*pending-job*) (not (wb::active-job *app*))
                   (not (and (epoch-app) (or (ep::loading (epoch-app)) (ep::pending-local (epoch-app))))))
        when (> (get-internal-real-time) deadline)
          do (error "Operation timed out. ~A" world::*world-message*)
        do (sleep 0.005))
  (pump 2))

(defun activate (name)
  (generix.ui::activate (epoch-widget name))
  (wait-for-job))

(defun buffer () (wb:code-buffer (wb:workbench-code *app*)))

(defun jump ()
  (wb::select-buffer *app* (ed:make-editor-buffer :text "generix.protocol:format-key-chord"))
  (wb:ide-jump-to-definition *app*)
  (pump 2)
  (ed:buffer-pathname (buffer)))

(defun trial-readiness ()
  (let* ((rpc 'generix.hostd:hostd-rpc)
         (original (symbol-function rpc))
         (call nil))
    (run-check "Normal sessions never report a trial" (null (world:report-trial-ready)))
    (unwind-protect
         (progn
           (setf (symbol-function rpc)
                 (lambda (op &key args)
                   (setf call (list (sb-posix:getpid) op args))
                   (values nil t nil)))
           (sb-posix:setenv "LILAC_WORLD_TRIAL" "1" 1)
           (sb-posix:setenv "XDG_SESSION_ID" "session-a" 1)
           (sb-thread:join-thread (world:report-trial-ready) :timeout 3 :default :timeout)
           (pump 2)
           (run-check "Trial readiness calls hostd from the compositor PID with the login session ID"
             (and (equal call (list (sb-posix:getpid) :world-ready
                                    '(:id "gen-001" :session-id "session-a")))
                  (search "Trial gen-001 is ready" world::*world-message*))))
      (sb-posix:unsetenv "LILAC_WORLD_TRIAL")
      (setf (symbol-function rpc) original))))

(defun exercise (dir base work)
  (trial-readiness)
  (run-check "M-. lands in the original installed generation before a fork"
    (equal (merge-pathnames "lisp/protocol.lisp" base) (jump)))
  (run-check "The editor refuses to write an original, even if writable in this fixture"
    (handler-case (progn (ed:buffer-save (buffer)) nil) (error () t)))
  (world:open-workbench-world *app*)
  (wait-for-job)
  (run-check "Workbench hands management off to an independent Epoch window"
    (and (not (eq :world (wb:workbench-mode *app*)))
         (eq :map (ep:epoch-view (epoch-app)))
         (plusp (ui-w (epoch-widget :world-fork)))
         (not (wb::extension-error-p *app*))))
  (let ((alias (world::world-directory)))
    (ensure-directories-exist (uiop:pathname-parent-directory-pathname alias))
    (sb-posix:symlink (namestring work) (string-right-trim "/" (namestring alias))))
  (unless (zerop (sb-posix:geteuid))
    (activate :world-fork)
    (activate :apply)
    (run-check "Fork uses a literal current-generation argument"
      (search "world fork --id gen-001" (uiop:read-file-string (merge-pathnames "calls" dir)))))
  (run-check "The same M-. target becomes editable without restarting"
    (equal (merge-pathnames "lisp/protocol.lisp" work) (jump)))
  (wb:open-workbench-docs *app*)
  (wb::select-doc *app* (find-command 'open-editor))
  (wb::open-doc-source *app*)
  (run-check "OPEN SOURCE uses the same fork and resolves the command line"
    (and (equal (merge-pathnames "lisp/session.lisp" work) (ed:buffer-pathname (buffer)))
         (search "define-command open-editor" (aref (ed:buffer-lines (buffer)) (ed:buffer-cursor-line (buffer))))))
  (jump)
  (let* ((source (ed:buffer-text (buffer)))
         (at (search "(#xFF0D " source)))
    (run-check "The test binding starts out unmapped"
      (equal "0xF123" (format-key-chord 0 #xf123)))
    (ed:buffer-replace-text (buffer)
      (concatenate 'string (subseq source 0 at) "(#xF123 \"Test1\") " (subseq source at)))
    (run-check "Save World catches an unsaved working source buffer"
      (and (null (world:save-world nil)) (search "open buffer" world::*world-message*)))
    (wb::save-document *app* (buffer)))
  (let* ((startup (settings:settings-startup-path))
         (text "(incf generix.world-workbench-tests::*startup-count*)")
         (settings:*auto-save-config-p* t))
    (put startup text)
    (settings:auto-save-user-config)
    (run-check "Studio writes are isolated from handwritten startup Lisp"
      (and (probe-file (settings:settings-default-config-path))
           (equal text (uiop:read-file-string startup))))
    (let ((backend (session-backend *session*)))
      (generix.hal:hal-inject-key backend 0 #x72 #x41 1)
      (generix.hal:hal-inject-key backend 0 #x72 #x41 0)
      (wait-for-job))
    (run-check "Super+Shift+R applies a real source edit, config and external plugin"
      (and (equal "Test1" (format-key-chord 0 #xf123))
           (= 1 *startup-count* *plugin-count*)
           (search "Loaded 1" world::*world-message*)))
    (invoke-command 'reload-generix nil)
    (wait-for-job)
    (run-check "An unchanged reload reports no code changes, still reapplying config and plugins"
      (and (= 2 *startup-count* *plugin-count*) (search "No changes" world::*world-message*)))
    (put startup "(error \"startup failed\")")
    (invoke-command 'reload-generix nil)
    (wait-for-job)
    (run-check "Faulty startup code is reported and does not suppress trusted plugin reload"
      (and (= 3 *plugin-count*) (search "startup failed" world::*world-message*)))
    (put startup text))
  (let ((journal (merge-pathnames ".lilac/changes.lisp" work)))
    (wb:open-workbench-shell *app*)
    (setf (ui-value (generix.shell::shell-field (wb::shell-model *app*)))
          "(defun world-workbench-result () 73)")
    (wb::submit-shell *app*)
    (wait-for-job)
    (world:open-workbench-world *app*)
    (pump 2)
    (activate :map-fork)
    (activate :world-review)
    (run-check "A LIVE REPL definition has a visible review and remains off disk"
      (and world::*pending-review* (not (probe-file journal))
           (ui-visible-p (epoch-widget :world-preview))))
    (when *capture*
      (generix.notifications:dismiss-notification :all)
      (pump 8)
      (capture-session-png *session* "build/world-review.png"))
    (run-check "Save cannot skip an open review" (not (world:save-world nil)))
    (activate :world-record)
    (run-check "Explicit Record persists the submitted package and definition"
      (let ((text (uiop:read-file-string journal)))
        (and (search "GENERIX.SESSION" text) (search "world-workbench-result" text))))
    (activate :world-journal)
    (let ((old (buffer)))
      (wb::select-buffer *app* (ed:make-editor-buffer :text "(defun world-editor-result () 17)"))
      (setf (wb::run-target *app*) :live)
      (wb:workbench-evaluate *app* :form)
      (wait-for-job)
      (world:review-world-definition *app*)
      (setf (ed:buffer-modified-p old) t)
      (run-check "Record never silently diverges from an unsaved journal"
        (and (not (world:record-world-definition *app*))
             (not (search "world-editor-result" (uiop:read-file-string journal)))))
      (setf (ed:buffer-modified-p old) nil)
      (world:record-world-definition *app*)
      (run-check "A LIVE Editor definition is separate from the REPL entry"
        (let ((text (uiop:read-file-string journal)))
          (and (search "COMMON-LISP-USER" text) (search "world-editor-result" text)
               (search "world-workbench-result" text))))
      (run-check "A prior journal buffer cannot overwrite a later append"
        (handler-case (progn (ed:buffer-save old) nil) (error () t)))
      (run-check "Save As cannot bypass a journal's stale write protection"
        (handler-case (progn (ed:buffer-save (ed:make-editor-buffer :text "overwrite") journal) nil)
          (error () t)))
      (let ((buffer (ed:make-editor-buffer :text "new"))
            (file (merge-pathnames "new-source.lisp" work)))
        (ed:buffer-save buffer file)
        (ed:buffer-replace-text buffer "updated")
        (ed:buffer-save buffer)
        (run-check "Save As can create and revisit a new file in the working tree"
          (equal "updated" (uiop:read-file-string file))))))
  ;; A second live login for this UID may be the host's default. Exercise
  ;; the direct command as well as Epoch, which selects a fork on its map.
  (world:save-world nil)
  (wait-for-job)
  (run-check "Save World builds the fork whose open buffers were checked"
    (and (equal world::*saved-id* "gen-direct")
         (member "world save --base gen-001"
                 (uiop:read-file-lines (merge-pathnames "calls" dir)) :test #'equal)))
  (world:open-workbench-world *app*)
  (activate :map-fork)
  (activate :world-save)
  (activate :apply)
  (run-check "Save completes asynchronously and supplies an explicit trial ID"
    (and (equal world::*saved-id* "gen-002")
         (member "world save --base gen-001 --sexp"
                 (uiop:read-file-lines (merge-pathnames "calls" dir)) :test #'equal)
         (equal "gen-002" (ep::shown (epoch-app)))))
  (activate :world-trial)
  (run-check "First trial action only requests confirmation"
    (not (search "world trial" (uiop:read-file-string (merge-pathnames "calls" dir)))))
  (activate :apply)
  (activate :world-confirm)
  (activate :apply)
  (ep::show-page (epoch-app) :local :desktop "gen-001")
  (activate :world-rollback)
  (activate :apply)
  (run-check "Trial, confirmation and rollback have distinct literal argv"
    (let ((calls (uiop:read-file-string (merge-pathnames "calls" dir))))
      (and (search "world trial gen-002" calls)
           (search "world confirm" calls)
           (search "world rollback" calls))))
  (run-check "Option-like, traversal and shell arguments cannot become generation IDs"
    (every (lambda (id) (not (world:world-trial id))) '("--help" "../../bad" ";touch BAD")))
  (generix.notifications:dismiss-notification :all)
  (pump 16)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096)
      (world:poll-world-jobs *session*)
      (ep:poll-epoch *session*))
    (run-check "Idle World and job polls are allocation-free" (= before (sb-ext:get-bytes-consed)))))

(with-checks ("World Workbench and reload")
  (with-temp-dir (dir "generix-world-ui-")
    (let* ((base (merge-pathnames "installed/" dir))
           (work (merge-pathnames "fork/" dir))
           (plugin (merge-pathnames "plugins/" dir))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" dir))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" dir))
           (wb:*switchyard-notes-provider* nil))
      (dolist (root (list base work))
        (dolist (name '("generix.asd" "lisp/protocol.lisp" "lisp/session.lisp"))
          (put (merge-pathnames name root) (uiop:read-file-string name :external-format :utf-8))))
      (put (merge-pathnames "generation.sexp" base)
           "(:id \"gen-001\" :metadata (:bundle-sha256 \"digest\"))")
      (put (merge-pathnames ".lilac/base.sexp" work)
           "(:format 1 :base \"gen-001\" :digest \"digest\")")
      (put (merge-pathnames "test.lisp" plugin) "(incf generix.world-workbench-tests::*plugin-count*)")
      (sb-posix:setenv "LILAC_DESKTOP_GENERATION" "gen-001" 1)
      (sb-posix:setenv "LILAC_GENERATION_DIR" (namestring base) 1)
      (sb-posix:unsetenv "LILAC_WORLD_TRIAL")
      (sb-posix:setenv "LILAC_HOSTD_SOCKET" (namestring (merge-pathnames "offline.sock" dir)) 1)
      (sb-posix:setenv "XDG_CONFIG_HOME" (namestring dir) 1)
      (sb-posix:setenv "XDG_DATA_HOME" (namestring dir) 1)
      (setf world::*ctl-program* (namestring (merge-pathnames "test-ctl" dir)))
      (put (merge-pathnames "offline.sock" dir) "")
      (put world::*ctl-program* "#!/bin/sh
cd \"$XDG_DATA_HOME\" || exit 1
printf '%s\\n' \"$*\" >> calls
if [ \"$1\" = gen ]; then echo '()'; exit; fi
status='(:running \"gen-001\" :active \"gen-001\" :known-good \"gen-001\")'
if [ -e trial ]; then status='(:running \"gen-002\" :active \"gen-002\" :trial \"gen-002\" :known-good \"gen-001\" :ready-p t)'; fi
if [ -e confirmed ]; then status='(:running \"gen-002\" :active \"gen-002\" :known-good \"gen-002\" :previous-good \"gen-001\")'; fi
case \"$2\" in
  inventory)
    forks=
    child=
    if [ -e forked ]; then forks=\"(:id \\\"gen-001\\\" :path \\\"$PWD/fork/\\\")\"; fi
    if [ -e saved ]; then child='(:id \"gen-002\" :metadata (:parent \"gen-001\"))'; fi
    echo \"(:status $status :desktops ((:id \\\"gen-001\\\") $child) :forks ($forks))\" ;;
  status) echo \"$status\" ;;
  fork) touch forked; echo \"(:id \\\"gen-001\\\" :path \\\"$PWD/fork/\\\")\" ;;
  save)
    case \"$*\" in
      'world save') echo gen-other-login ;;
      'world save --base gen-001') echo gen-direct ;;
      'world save --base gen-001 --sexp') touch saved; echo '(:id \"gen-002\")' ;;
      *) exit 64 ;;
    esac ;;
  trial) touch trial; echo '(:trial \"gen-002\")' ;;
  confirm) touch confirmed; echo '(:confirmed t)' ;;
  rollback) echo '(:active \"gen-001\")' ;;
  *) exit 64 ;;
esac
")
      (sb-posix:chmod world::*ctl-program* #o700)
      (world:prepare-image)
      (setf world::*source-order* '("lisp/protocol.lisp"))
      (world:install-world-tools)
      (setf (setting-value :plugin-search-paths) (vector (namestring plugin)))
      (let ((*session* (make-workspace-session
                        :library (if *capture* "build/libhal_wlroots.so" "build/libhal_mock.so")
                        :headless-p t :nested-p nil :width 1280 :height 800
                        :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 4)
               (let ((*app* (generix.windows:native-window-app (invoke-command 'open-workbench nil))))
                 (pump 4)
                 (exercise dir base work)))
          (destroy-desktop-session *session*))))))
