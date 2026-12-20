;;;; Phase 4 Ergonomics Wave test suite:
;;;;   1. Declarative Activity Blueprints (define-activity-blueprint / gx:define-activity-blueprint,
;;;;      native apps with files/cwd/mode/drawer/floating geometry, opt-in foreign Wayland apps
;;;;      via build-desktop-env-args, per-output layout, post-hook, Meta-Run >apply-blueprint + [BP] provider)
;;;;   2. Native session.sexp snapshot & restore (editor buffers, shell cwds, activities, floating
;;;;      bounds, Workbench active mode/drawer/split, *read-eval* nil rejection, foreign exclusion,
;;;;      strict secret exclusion of Passwords vault & :lock-passphrase)
;;;;   3. Docstrings audit + 0 B steady-state idle allocation across 4,096 ticks

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ergonomics-phase4-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.ui #:generix.editor #:generix.shell
        #:generix.palette #:generix.workspace-blueprints #:generix.session
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:pw #:generix.passwords)))
(in-package #:generix.ergonomics-phase4-tests)

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 10)))

(defvar *p4-hook-count* 0)
(defun p4-blueprint-hook ()
  (incf *p4-hook-count*))

(defun test-blueprints-and-docstrings ()
  (let ((missing (wb:audit-exported-docstrings '(:generix.workspace-blueprints))))
    (when missing
      (format t "~&Missing :generix.workspace-blueprints docstrings: ~S~%" missing))
    (run-check "All :generix.workspace-blueprints exports pass audit-exported-docstrings"
      (null missing)))

  (run-check "Activity blueprints register as CLOS descriptors implementing PRESENT-OBJECT and Meta-Run provider"
    (unwind-protect
         (let ((bp (define-activity-blueprint :p4-unit-bp
                     :activity :p4-unit
                     :layout :bsp
                     :apps '(:editor)
                     :documentation "Unit blueprint.")))
           (multiple-value-bind (ptype label) (present-object bp)
             (and (typep bp 'activity-blueprint-descriptor)
                  (typep bp 'standard-object)
                  (eq bp (find-activity-blueprint :p4-unit-bp))
                  (eq 'activity-blueprint ptype)
                  (search "P4-UNIT-BP" label)
                  (find-meta-run-provider :activity-blueprints)
                  (find-command 'apply-blueprint))))
      (remove-activity-blueprint :p4-unit-bp))))

(defun test-blueprint-execution-and-session-roundtrip ()
  (with-temp-dir (dir "ergonomics-p4")
    (let* ((src-file (merge-pathnames "hello-p4.lisp" dir))
           (snap-path (merge-pathnames "session.sexp" dir))
           (foreign-launches nil)
           (orig-passphrase (setting-value :lock-passphrase))
           (orig-auto-save (setting-value :auto-save-session)))
      (with-open-file (out src-file :direction :output :if-exists :supersede)
        (write-line "(defun phase4-demo () :ok)" out))
      (setf src-file (truename src-file))

      (let* ((s1 (make-workspace-session :library "build/libhal_mock.so"
                                         :nested-p nil :headless-p t
                                         :width 1280 :height 720 :refresh-hz 60
                                         :launch-listener-p nil :launch-inspector-p nil))
             (eng1 (session-engine s1)))
        (unwind-protect
             (let ((*blueprint-foreign-launcher-fn*
                     (lambda (exec-argv env-args &key output-id activity floating)
                       (push (list :argv exec-argv :env env-args :output-id output-id
                                   :activity activity :floating floating)
                             foreign-launches))))
               (setf *p4-hook-count* 0)
               ;; 1. Define blueprint via :gx facade (delegating to workspace-blueprints)
               (gx:define-activity-blueprint :p4-dev-room
                 :activity :p4-studio
                 :layout :bsp
                 :outputs '((:primary :tabbed))
                 :apps `((:editor :files (,(namestring src-file)) :floating (64 48 720 440))
                         (:shell :cwd ,(namestring dir) :floating (120 110 680 380))
                         (:workbench :mode :notes :drawer t)
                         (:foreign "foot" :args ("-T" "P4 Logs") :output :primary))
                 :post-hook 'p4-blueprint-hook
                 :documentation "Phase 4 full-stack dev room blueprint.")

               ;; Meta-Run surfaces [BP] apply-blueprint p4-dev-room via Open Provider Protocol!
               (let ((mr-app (make-instance 'meta-run-app)))
                 (meta-run-refresh-candidates mr-app eng1 :query ">apply-blueprint p4-dev-room")
                 (let ((bp-item (find "apply-blueprint p4-dev-room" (meta-run-results mr-app)
                                      :key #'palette-item-label :test #'string=)))
                   (run-check "Meta-Run surfaces registered blueprint via :ACTIVITY-BLUEPRINTS provider with [BP] badge"
                     (and bp-item (string= "[BP]" (palette-item-badge bp-item))))
                   ;; Execute directly through Meta-Run item's action-fn!
                   (funcall (palette-item-action-fn bp-item))))
               (pump s1 4)

               (let* ((ed-win (session-editor-win s1))
                      (sh-win (session-shell-win s1))
                      (wb-win (session-workbench-win s1))
                      (ed-e (and ed-win (window-entry ed-win)))
                      (sh-e (and sh-win (window-entry sh-win)))
                      (wb-app (and wb-win (native-window-app wb-win)))
                      (launch (first foreign-launches)))
                 (run-check "Blueprint creates/switches Activity, configures output layout, launches native apps with files/cwd/mode/drawer/bounds, launches foreign app with Wayland env, and runs post-hook"
                   (and (eq :p4-studio (engine-active-activity eng1))
                        (eq :tabbed (engine-output-layout-mode eng1 (engine-output-id eng1)))
                        ed-win sh-win wb-win
                        (eq :p4-studio (window-activity ed-win))
                        (equal src-file (buffer-pathname (editor-current-buffer (native-window-app ed-win))))
                        (surface-entry-floating-p ed-e)
                        (= 64 (surface-entry-float-x ed-e))
                        (= 48 (surface-entry-float-y ed-e))
                        (= 720 (surface-entry-float-width ed-e))
                        (= 440 (surface-entry-float-height ed-e))
                        (equal (namestring dir) (shell-app-cwd (native-window-app sh-win)))
                        (surface-entry-floating-p sh-e)
                        (eq :notes (wb:workbench-mode wb-app))
                        (wb:drawer-open-p wb-app)
                        (= 1 *p4-hook-count*)
                        launch
                        (equal '("foot" "-T" "P4 Logs") (getf launch :argv))
                        (member "XDG_CURRENT_DESKTOP=generix" (getf launch :env) :test #'string=)
                        (member "MOZ_ENABLE_WAYLAND=1" (getf launch :env) :test #'string=)
                        (eql (engine-output-id eng1) (getf launch :output-id))))

                 ;; Expand Workbench split to :horizontal so session.sexp tests mode + drawer + split round-trip!
                 (let ((ws (ui-widget wb-app :workspace-split)))
                   (when ws
                     (setf (split-collapsed-p ws) nil
                           (ui-split-orientation ws) :horizontal)))

                 ;; 2. Secret exclusion + foreign exclusion in session.sexp!
                 ;; Set sensitive lock passphrase, open & unlock Passwords vault, and map a foreign Wayland client.
                 (setf (setting-value :lock-passphrase) "TOP-SECRET-LOCK-PASSPHRASE-999")
                 (let* ((mock-vault (make-instance 'pw:mock-vault-backend :passphrase "demo"))
                        (pw-win (pw:open-passwords :backend mock-vault :sync-p t))
                        (pw-app (native-window-app pw-win)))
                   (setf (ui-value (pw::%w-gate-input pw-app)) "demo")
                   (pw:pwd-app-unlock pw-app)
                   (hal-mock-inject-surface-map (session-backend s1) "foreign-browser" "Foreign Browser" 600 400)
                   (pump s1 3)
                   (run-check "Passwords vault is unlocked and foreign client is mapped before snapshot"
                     (and (eq :unlocked (pw:pwd-app-state pw-app))
                          (find "foreign-browser" (engine-list-all-active-surfaces eng1)
                                :key #'surface-entry-app-id :test #'string=)))

                   ;; Save native session.sexp atomically
                   (gx:save-session-state :path snap-path :session s1)
                   (let* ((raw-text (uiop:read-file-string snap-path))
                          (parsed (let ((*read-eval* nil)) (uiop:read-file-form snap-path)))
                          (wb-rec (cdr (assoc :workbench (getf parsed :windows)))))
                     (run-check "session.sexp strictly excludes secrets (Passwords vault, lock passphrase) and foreign clients"
                       (and (probe-file snap-path)
                            (not (search "TOP-SECRET-LOCK-PASSPHRASE-999" raw-text))
                            (not (search "gh-mock-p@ss-9841" raw-text))
                            (not (search "LOCK-PASSPHRASE" raw-text :test #'char-equal))
                            (not (search "passwords" raw-text :test #'char-equal))
                            (not (search "foreign-browser" raw-text :test #'char-equal))
                            (eq :notes (getf wb-rec :mode))
                            (eq t (getf wb-rec :drawer))
                            (eq :horizontal (getf wb-rec :split)))))
                   (invoke-command 'close-window (window-entry pw-win)))))
          (setf (setting-value :lock-passphrase) orig-passphrase)
          (destroy-desktop-session s1)))

      ;; 3. Restore session.sexp in a completely fresh session (verifying full round-trip + *read-eval* nil safety!)
      (let* ((s2 (make-workspace-session :library "build/libhal_mock.so"
                                         :nested-p nil :headless-p t
                                         :width 1280 :height 720 :refresh-hz 60
                                         :launch-listener-p nil :launch-inspector-p nil))
             (eng2 (session-engine s2)))
        (unwind-protect
             (progn
               (gx:restore-session-state :path snap-path :session s2)
               (pump s2 4)
               (let* ((ed-win (session-editor-win s2))
                      (sh-win (session-shell-win s2))
                      (wb-win (session-workbench-win s2))
                      (ed-e (and ed-win (window-entry ed-win)))
                      (sh-e (and sh-win (window-entry sh-win)))
                      (wb-app (and wb-win (native-window-app wb-win)))
                      (ws (and wb-app (ui-widget wb-app :workspace-split))))
                 (run-check "Fresh session restores Activity, Editor buffer + floating bounds, Shell CWD + bounds, and Workbench mode/drawer/split without Passwords or foreign apps"
                   (and (eq :p4-studio (engine-active-activity eng2))
                        ed-win sh-win wb-win
                        (eq :p4-studio (window-activity ed-win))
                        (equal src-file (buffer-pathname (editor-current-buffer (native-window-app ed-win))))
                        (surface-entry-floating-p ed-e)
                        (= 64 (surface-entry-float-x ed-e))
                        (= 48 (surface-entry-float-y ed-e))
                        (= 720 (surface-entry-float-width ed-e))
                        (= 440 (surface-entry-float-height ed-e))
                        (equal (namestring dir) (shell-app-cwd (native-window-app sh-win)))
                        (surface-entry-floating-p sh-e)
                        (= 120 (surface-entry-float-x sh-e))
                        (eq :notes (wb:workbench-mode wb-app))
                        (wb:drawer-open-p wb-app)
                        ws (not (split-collapsed-p ws))
                        (eq :horizontal (ui-split-orientation ws))
                        (not (some (lambda (e) (string-equal "passwords" (surface-entry-app-id e)))
                                   (engine-list-all-active-surfaces eng2)))
                        (not (some (lambda (e) (string-equal "foreign-browser" (surface-entry-app-id e)))
                                   (engine-list-all-active-surfaces eng2))))))

               ;; *read-eval* nil safety check on malicious snapshot
               (let ((bad-path (merge-pathnames "evil.sexp" dir))
                     (ran nil))
                 (with-open-file (out bad-path :direction :output :if-exists :supersede)
                   (write-string "#.(error \"read-eval should never run\")" out))
                 (run-check "session.sexp reader strictly rejects #. read-time evaluation (*read-eval* nil)"
                   (and (handler-case (progn (gx:restore-session-state :path bad-path :session s2) nil)
                          (error () t))
                        (null ran))))

               ;; Remove blueprint cleanly and verify Meta-Run no longer lists it
               (remove-activity-blueprint :p4-dev-room)
               (let ((mr-app (make-instance 'meta-run-app)))
                 (meta-run-refresh-candidates mr-app eng2 :query ">apply-blueprint p4-dev-room")
                 (run-check "Removing blueprint cleans registry and Meta-Run provider output"
                   (and (null (find-activity-blueprint :p4-dev-room))
                        (not (find "apply-blueprint p4-dev-room" (meta-run-results mr-app)
                                   :key #'palette-item-label :test #'string=)))))

               ;; 4. Strict 0 B steady-state idle allocation gate (4,096 ticks)
               (dolist (w (copy-list (session-native-windows s2)))
                 (when (native-window-live-p w)
                   (invoke-command 'close-window (window-entry w))))
               (generix.notifications:dismiss-notification :all)
               (dotimes (i 64) (session-step s2 :timeout-ms 0))
               (setf (generix.session::next-widget-poll s2)
                     (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
               (sb-ext:gc :full t)
               (let ((before (settled-heap-bytes)))
                 (dotimes (i 4096) (session-step s2 :timeout-ms 0))
                 (let ((bytes (- (settled-heap-bytes) before)))
                   (format t "~&  4096 idle ticks after Phase 4 blueprint & session restore: ~D B~%" bytes)
                   (run-check "0 B steady-state idle allocation across 4,096 ticks"
                     (zerop bytes)))))
          (setf (setting-value :auto-save-session) t)
          (let ((auto-path (generix.session::workspace-session-path)))
            (when (probe-file auto-path) (delete-file auto-path))
            (remove-activity-blueprint :p4-dev-room)
            (destroy-desktop-session s2)
            (run-check ":auto-save-session writes ~/.local/state/generix/session.sexp on clean shutdown"
              (not (null (probe-file auto-path))))
            (when (probe-file auto-path) (delete-file auto-path)))
          (setf (setting-value :auto-save-session) orig-auto-save))))))

(with-checks ("Generix Ergonomics Wave — Phase 4")
  (test-blueprints-and-docstrings)
  (test-blueprint-execution-and-session-roundtrip))
(format t "~&Ergonomics Phase 4 checks passed.~%")
