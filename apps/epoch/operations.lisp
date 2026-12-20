(in-package #:generix.epoch)

(declaim (ftype function rebuild system-plan))

(defun feedback (app text &optional problem)
  (setf (message app) text (problem-p app) problem)
  (when problem (append-op-log app text "ERR: ")))

(defun guarded (app fn)
  (handler-case (funcall fn)
    (error (e) (feedback app (princ-to-string e) t) (rebuild app))))

(defun read-in-background (app task name fn)
  ;; Only one in-flight read. A write can invalidate it before completion.
  (let ((seq (incf (read-seq app))) (box (inbox app)))
    (setf (loading app) task)
    (async:submit-async-job
     (lambda ()
       (handler-case (async:channel-post box (list :read seq task (funcall fn)))
         (serious-condition (e)
           (async:channel-post box (list :error seq task (princ-to-string e))))))
     :name name)))

(defun epoch-refresh (app)
  "Refresh the local inventory without accessing remote registries or changing selections."
  (when (auto-load-p app)
    (if (or (loading app) world::*pending-job*)
        (setf (pending-local app) t)
        (let ((backend (provider app)))
          (setf (pending-local app) nil)
          (read-in-background app :local "Epoch inventory" (lambda () (read-local backend)))))))

(defun channel-query (app ch reload &optional (load-config #'herb-registries) (read-index #'read-channel))
  ;; Capture on the UI thread. A failed reload must not leave old keys or
  ;; endpoints available for a subsequent Refresh or Publish.
  (let ((name (or (registry-name app) (retry-registry app)))
        (choices (unless reload (registries app))))
    (when reload (setf (retry-registry app) name (registries app) nil))
    (lambda ()
      (funcall read-index (or choices (registry-order (funcall load-config) name)) ch))))

(defun fetch-index (app &key reload)
  (when (or (member (loading app) '(:registry :config)) world::*pending-job*)
    (error "Wait for the current operation to finish."))
  (let ((ch (safe-channel (field app :channel (channel app)))))
    (when (eq :local (loading app)) (setf (pending-local app) t))
    (setf (channel app) ch (releases app) nil (registry-status app) "Checking signature…"
          (pending-plan app) nil (selection app) nil)
    (read-in-background app :registry "Epoch signed channel" (channel-query app ch reload))))

(defun fetch-packages (app &key reload)
  (when (or (member (loading app) '(:registry :config :packages)) world::*pending-job*)
    (error "Wait for the current operation to finish."))
  (when (eq :local (loading app)) (setf (pending-local app) t))
  (let ((name (or (registry-name app) (retry-registry app)))
        (choices (unless reload (registries app))))
    (setf (packages-status app) "Reading live packages…"
          (pending-plan app) nil)
    (read-in-background
     app :packages "Epoch live packages"
     (lambda ()
       (let ((regs (or choices
                       (ignore-errors (registry-order (herb-registries) name)))))
         (read-packages-snapshot regs))))))

(defun refresh-if-needed (app)
  (when (and (auto-load-p app) (not (loading app)) (not world::*pending-job*))
    (cond ((pending-local app) (epoch-refresh app))
          ((and (eq (epoch-view app) :packages) (not (packages-loaded-p app)))
           (fetch-packages app))
          ((and (member (epoch-view app) '(:herbarium :transfer))
                (null (registries app)) (null (registry-status app)) (null (retry-registry app)))
           ;; Opening Transfer never contacts a registry. Only load the pinned configuration.
           (if (eq (epoch-view app) :herbarium) (fetch-index app)
               (read-in-background app :config "Epoch registry configuration" #'herb-registries)))
          ((and (eq (epoch-view app) :herbarium) (null (registry-status app)))
           (fetch-index app)))))

(defun show-page (app page &optional kind id)
  (unless (eq page :transfer) (setf (include-home-p app) nil))
  (setf (epoch-view app) page (pending-plan app) nil
        (selection app) (when kind (list kind id)))
  (when (and (eq kind :desktop) (desktop app id)) (setf (shown app) id))
  (when (eq page :transfer)
    (unless kind (setf (selection app) (list :transfer-kind (transfer-kind app))))
    (unless (transfer-source app)
      (setf (transfer-source app) (or (shown app) :checkout))))
  (refresh-if-needed app)
  (rebuild app))

(defun select-object (app kind &optional id)
  (unless (and (eq kind :transfer-kind) (eq id :replica))
    (setf (include-home-p app) nil))
  (setf (selection app) (list kind id) (pending-plan app) nil)
  (when (and (eq :desktop kind) (eq :local (epoch-view app))) (setf (shown app) id))
  (rebuild app))

(defun toggle-guide (app)
  (unless (or *active-approval* (pending-plan app))
    (if (eq :help (car (selection app)))
        (setf (selection app) (before-help app) (before-help app) nil)
        (setf (before-help app) (selection app) (selection app) '(:help)))
    (rebuild app)))

(defun preview (app title details label action)
  (when world::*pending-job* (error "Finish the active operation first."))
  (setf (pending-plan app) (make-plan :title title :details details :action action :label label))
  (rebuild app))

(defun accept-plan (app plan)
  (unless (eq plan (pending-plan app)) (error "This plan changed. Review it again."))
  (setf (pending-plan app) nil)
  (funcall (plan-action plan))
  (rebuild app))

(defun start (app title work &optional on-success)
  (when (closed-p app) (error "Epoch has closed."))
  (when world::*pending-job* (error "Another World operation is in progress."))
  (when (loading app)
    (incf (read-seq app))
    (when (member (loading app) '(:config :registry)) (setf (registry-status app) nil))
    (setf (loading app) nil))
  (setf (pending-local app) t)
  (append-op-log app (format nil "Starting: ~A" title) "> ")
  (world::start-operation
   title work
   (lambda (result)
     (when (and on-success (not (closed-p app))) (funcall on-success result))
     (let ((msg (if (stringp result) result (format nil "~A complete." title))))
       (unless (closed-p app)
         (append-op-log app msg "OK: "))
       msg))))

(defun apply-read (app event)
  (destructuring-bind (kind seq task result) event
    (when (= seq (read-seq app))
      (setf (loading app) nil)
      (cond
        ((eq kind :error)
         (case task
           (:local (setf (snapshot app) nil (pending-plan app) nil))
           (:packages (setf (packages-status app) "Packages unavailable" (packages-loaded-p app) t))
           (otherwise (setf (registry-status app) "Unavailable" (releases app) nil)))
         (feedback app result t))
        ((eq task :packages)
         (destructuring-bind (choices local-pkgs remote-pkgs status storage) result
           (when choices (setf (registries app) choices))
           (setf (local-packages app) local-pkgs
                 (remote-packages app) remote-pkgs
                 (packages-status app) status
                 (packages-storage app) storage
                 (packages-loaded-p app) t)
           (feedback app (format nil "~D installed live package~:P, ~D available on Herbarium."
                                 (length local-pkgs) (length remote-pkgs)))))
        ((eq task :config)
         (setf (registries app) result)
         (when (retry-registry app)
           ;; Explicit rediscovery after a failure. Show the first choice before fetching.
           (setf (retry-registry app) nil (registry-status app) "Choose a registry, then Refresh.")
           (feedback app (registry-status app))))
        ((eq task :registry)
         (setf (retry-registry app) nil (registries app) (first result) (releases app) (second result)
               (registry-status app) (format nil "Signed index  ·  ~A" (third result)))
         (feedback app (format nil "~D signed release~:P in ~A." (length (releases app)) (channel app))))
        (t
         (let ((initial (null (snapshot app))))
           (install-inventory app result)
           (when (and initial (not (problem-p app)))
             (feedback app (or (data app :notice) "Selections loaded. Select an object to inspect it.")))
           (when (after-refresh app)
             (let ((id (after-refresh app)))
               (setf (after-refresh app) nil)
               (when (desktop app id) (show-page app :map :desktop id)))))))
      (refresh-if-needed app)
      (rebuild app))))


(defvar *approval-replies* (async:make-async-channel))

(defun poll-epoch (session)
  "Drain worker replies on the compositor thread. No filesystem access or allocation at idle."
  (declare (ignore session))
  (when (symbol-value *approval-replies*)
    (dolist (event (async:channel-drain *approval-replies*))
      (when (eq (first event) world::*pending-job*)
        (setf *active-approval* (second event))
        (dolist (app *apps*) (rebuild app)))))
  (unless world::*pending-job* (setf *active-approval* nil))
  (dolist (app *apps*)
    (unless (closed-p app)
      (when (symbol-value (inbox app))
        (dolist (event (async:channel-drain (inbox app)))
          (case (first event)
            (:progress
             (when (and (second event) (eq (second event) world::*pending-job*))
               (feedback app (third event))
               (append-op-log app (third event) "  ")
               (rebuild app)))
            (otherwise (guarded app (lambda () (apply-read app event)))))))
      (unless (and (= (seen app) world::*world-revision*)
                   (eq (seen-entry app) world::*latest-definition*))
        (when (/= (seen app) world::*world-revision*)
          (feedback app world::*world-message* world::*world-error-p*)
          (unless world::*pending-job*
            (setf (pending-local app) t *active-approval* nil)))
        (setf (seen app) world::*world-revision* (seen-entry app) world::*latest-definition*)
        (refresh-if-needed app)
        (rebuild app))
      (when (and (or (ledger app :trial) (getf (data app :os-state) :trial))
                 (not (pending-plan app))
                 (null (loading app)) (not world::*pending-job*)
                 (>= (get-internal-real-time) (next-update app)))
        (epoch-refresh app)))))

(defun check-selection (before now)
  ;; A running trial can auto-confirm while its review page is open.
  (dolist (k '(:active :trial :running :known-good :os-snapshot))
    (unless (equal (getf before k) (getf now k))
      (error "The current selection changed. Refresh and review the new fallback."))))

(defun choose-desktop (app op id)
  (let ((state (data app :status))
        (verb (ecase op (:trial "Try at next login") (:rollback "Return at next login")
                        (:confirm "Keep running desktop"))))
    (when (and (eq op :trial) (or (ledger app :trial) (find-if (lambda (r) (getf r :trial-p))
                                                            (data app :snapshots))))
      (error "Resolve the pending trial before starting another."))
    (world::check-id id)
    (when (and (eq op :confirm) (not (confirmable-trial-p state id)))
      (error "The host has not reported this trial ready. Refresh and review it."))
    (preview app verb
             (list (format nil "Running   ~A~@[   ·   Host reports ~A~]" (running app)
                           (unless (equal (running app) (ledger app :running)) (ledger app :running)))
                   (format nil "Next login   ~A" id)
                   (format nil "Known good   ~A" (ledger app :known-good))
                   (if (eq op :trial)
                       "The first stable session confirms automatically. Two failed starts normally restore the fallback."
                       "This changes the known-good choice for your account.")
                   "No OS boot, open windows or home files will change.")
             (ecase op (:trial "Schedule trial") (:rollback "Select desktop") (:confirm "Confirm"))
             (lambda ()
               (start app verb
                      (lambda ()
                        (let ((fresh (world-ctl '("status"))))
                          (check-selection state fresh)
                          (when (and (eq op :confirm) (not (confirmable-trial-p fresh id)))
                            (error "The trial is no longer reported ready. Refresh and review it.")))
                        (world-ctl (ecase op (:trial (list "trial" id))
                                             (:confirm '("confirm")) (:rollback (list "rollback" id))) 180)
                        (format nil "~A  ·  ~A" verb id)))))))

(defun fork-desktop (app id)
  (world::check-id id)
  (preview app "Fork World"
           (list (format nil "Create or reopen a private working copy of ~A." id)
                 "The installed desktop stays intact. Reopen editor buffers to use the writable sources.")
           "Open working copy"
           (lambda ()
             (start app "Fork World" (lambda () (world-ctl (list "fork" "--id" id) 300))
                    (lambda (res)
                      (unless (and (equal id (getf res :id)) (getf res :path))
                        (error "The host did not return the requested fork."))
                      (setf (epoch-view app) :map (shown app) id (selection app) (list :fork id)))))))

(defun save-fork (app id)
  (let* ((fork (fork-row app id))
         (root (and fork (world::absolute-directory (getf fork :path)))))
    (unless root (error "Reopen the working copy before saving."))
    (preview app "Save World"
             (list (format nil "Build a new private child of ~A from the frozen working tree." id)
                   (namestring root)
                   "Saved files and recorded definitions are included. Transient evaluations and unsaved buffers stay in memory."
                   "The OS link records the current base. Save leaves the boot and login selections alone.")
             "Build saved desktop"
             (lambda ()
               (when world::*pending-review* (error "Record or discard the open LIVE review first."))
               (world::check-buffers root)
               (start app "Save World" (lambda () (world-ctl (list "save" "--base" id) 1800))
                      (lambda (result)
                        (let ((saved (world::check-id (getf result :id))))
                          (setf world::*saved-id* saved (after-refresh app) saved))))))))

(defun set-aside (app id)
  (let ((path (getf (fork-row app id) :path)))
    (preview app "Set working copy aside"
             (list path "Move this fork to recovery storage and remove the editor link. Saved generations remain intact.")
             "Set aside"
             (lambda ()
               (when world::*pending-review* (error "Resolve the open review first."))
               (world::check-buffers (world::absolute-directory path))
               (start app "Set aside"
                      (lambda ()
                        (let ((record (world-ctl (list "discard" "--id" id "--yes"))))
                          (format nil "Kept working files at ~A" (getf record :path))))
                      (lambda (result) (declare (ignore result)) (setf (selection app) (list :desktop id))))))))

(defun verify-files (app id)
  (start app "Verify files"
         (lambda () (world-ctl (list "verify" id) 300))
         (lambda (check)
           (unless (equal id (getf check :id)) (error "Integrity check returned another desktop."))
           (setf (gethash id (verifications app)) check)
           (unless (eq :intact (getf check :integrity))
             (error "Installed files for ~A are ~A. Keep a trusted fallback." id (getf check :integrity))))))


(defun slot-state (app slot flag)
  (loop for row in (data app :slots)
        when (and (eq slot (getf row :slot)) (getf row flag))
          return (getf row :id)))

(defun slot-action (app row op)
  (let* ((slot (getf row :slot)) (id (getf row :id))
         (name (string-downcase (string slot))) (b (data app :backend))
         (title (format nil "~:(~A~) ~A • ~A" op name id)))
    (when (and (eq op :confirm) (not (getf row :active-p)))
      (error "Select the active trial to confirm it."))
    (when (and (not b) (data app :approval))
      (let* ((active (slot-state app slot :active-p))
             (trial (slot-state app slot :trial-p))
             (good (slot-state app slot :known-good-p))
             (target (if (eq op :rollback) good id))
             (command (ecase op (:activate :slot-activate) (:confirm :slot-confirm) (:rollback :slot-rollback))))
        (unless target (error "This service has no known-good fallback."))
        (return-from slot-action
          (system-plan app command (format nil "~:(~A~) ~A • ~A" op name target)
                       (list :slot slot :id target :active active :known-good good :trial trial)
                       (list (format nil "Current   ~A     Known good   ~A" (or active "—") (or good "—"))
                             "This affects the system supervisor and can restart the service for all users."
                             "The personal desktop choice stays unchanged.")))))
    (preview app title
             (list "This is a system service generation. The service supervisor controls the change."
                   (if (and (eq op :rollback) (getf row :active-p))
                       "Return this slot to its known-good generation." "The desktop login selection stays separate."))
             "Apply to slot"
             (lambda ()
               (start app title
                      (lambda ()
                        (let ((target (unless (getf row :active-p) id)))
                          (if b
                              (multiple-value-bind (ok detail)
                                  (ecase op
                                    (:activate (sm:svc-activate-generation b slot id :trial t))
                                    (:confirm (sm:svc-confirm-generation b slot))
                                    (:rollback (sm:svc-rollback-generation b slot :id target)))
                                (unless ok (error "~A" detail)))
                              (gen-ctl (ecase op
                                         (:activate (list "activate" name id))
                                         (:confirm (list "confirm" name))
                                         (:rollback (append (list "rollback" name) (when target (list target)))))))
                          (format nil "~A complete." title))))))))

(defun require-current-channel (app)
  (unless (equal (channel app) (field app :channel (channel app)))
    (error "The channel field changed. Refresh to verify its signed index first.")))

(defun pull-release (app row)
  (require-current-channel app)
  (let ((reg (registry app)) (ch (channel app)) (id (getf row :id)) (box (inbox app)))
    (unless (and (personal-p app) (not (desktop app id))
                 (eq row (by-id id (releases app))))
      (error "Select an available release on a connected LILAC host."))
    (preview app "Pull for my account"
             (list (format nil "~A  /  ~A  /  ~A" (getf reg :name) ch id)
                   (getf row :sha256)
                   "Verify the signed entry, archive and installed files. No login or boot selection changes.")
             "Verify and install"
             (lambda ()
               (require-current-channel app)
               (start app (format nil "Install ~A" id)
                      (lambda () (herb-pull reg ch row (lambda (s) (async:channel-post box (list :progress world::*pending-job* s)))))
                      (lambda (res) (setf (after-refresh app) (getf res :id))))))))

(defun send-plan (app)
  (let* ((checkout (eq (transfer-source app) :checkout))
         (row (unless checkout (desktop app (transfer-source app))))
         (reg (registry app)) (ch (safe-channel (field app :channel (channel app))))
         (id (world::check-id (if checkout (field app :build-id) (getf row :id))))
         (digest (metadata row :bundle-sha256))
         (paths (when checkout
                  (let ((side (field app :side2)))
                    (list (field app :generix) (field app :lilac-os) (when (plusp (length side)) side))))))
    (unless (eq :herbarium (getf reg :kind)) (error "Choose a configured Herbarium publisher."))
    (when (and checkout (not (every (lambda (s) (or (null s) (uiop:string-prefix-p "/" s))) paths)))
      (error "Use absolute checkout paths."))
    (unless (or checkout (publishable-p row))
      (error "Choose a desktop with the original archive in your account."))
    (preview app "Send desktop"
             (append (list (format nil "~A   →   ~A / ~A" id (getf reg :name) ch))
                     (if checkout (cons "Build and publish these trusted local sources as your user." (remove nil paths))
                         (list "Publish the exact retained archive." digest))
                     (list "Review all source files, recorded code and assets for private material first."
                           "Preserve the existing default. A new channel starts with its first release. The receiver chooses when to install and try it."))
             (if checkout "Build and publish" "Publish archive")
             (lambda ()
               (unless (and (eq reg (registry app)) (equal ch (field app :channel (channel app))))
                 (error "Publication destination changed. Review the registry and channel again."))
               (start app (format nil "Publish ~A" id)
                      (lambda () (send-desktop reg ch id digest paths))
                      (lambda (res)
                        (setf (channel app) ch (releases app) (getf res :rows)
                              (registry-status app) "Signed receipt verified")
                        (show-page app :herbarium :release id)))))))

(defun system-plan (app operation title args description &key prepare)
  (let ((ops (getf (data app :approval) :operations)))
    (when (and ops (not (member operation ops))) (error "Host policy denies this operation.")))
  (unless (getf (data app :approval) :available)
    (error "System approval is unavailable on this host. Refresh or use the administrative CLI."))
  (let ((expected (data app :os-state))
        (session (uiop:getenvp "XDG_SESSION_ID")))
    (unless session (error "An active LILAC desktop session is required."))
    (preview app title
             (append description
                     (list "Machine-wide operation. The desktop will never ask for your administrator password."
                           "Continue, then switch to the LILAC OS approval console with Ctrl+Alt+F12. Check the operation and target there."))
             "Request OS approval"
             (lambda ()
               (start app title
                      (lambda ()
                        (host:request-approval operation (if prepare (funcall prepare) args) expected session
                          (lambda (info) (async:channel-post *approval-replies* (list world::*pending-job* info))))))))))


(defun cancel-approval (app)
  (let ((request (getf *active-approval* :request)) (box (inbox app)) (job world::*pending-job*))
    (when (and request (eq :pending (getf *active-approval* :state)))
      (async:submit-async-job
       (lambda ()
         (handler-case (host:cancel-approval request)
           (error (e) (async:channel-post box (list :progress job (princ-to-string e))))))
       :name "Cancel OS approval"))))

(defun pull-command (name channel id sha)
  ;; Only shell-safe tokens from an authenticated entry. Never paste or run it.
  (unless (checked-digest-p sha) (error "Missing archive digest."))
  (format nil "lilac-ctl world pull --registry ~A --channel ~A --id ~A --sha256 ~A"
          (world::check-id name) (safe-channel channel) (world::check-id id) sha))

(defun copy-reference (app row &key remote)
  (let* ((command
           (if remote
               (progn
                 (require-current-channel app)
                 (unless (eq row (by-id (getf row :id) (releases app)))
                   (error "This channel changed. Review the signed entry again."))
                 (pull-command (registry-name app) (channel app) (getf row :id) (getf row :sha256)))
               (pull-command (metadata row :registry) (metadata row :channel)
                             (getf row :id) (metadata row :bundle-sha256))))
         (s session:*active-session*))
    (unless (generix.hal:copy-clipboard-text (and s (session:session-backend s)) command)
      (error "The clipboard did not accept the pull command."))
    (feedback app "Copied a digest-pinned pull command. No selection will change.")
    (rebuild app)))

(defun host-release-plan (app row host both)
  (require-current-channel app)
  (let* ((reg (registry app)) (channel (channel app)) (id (world::check-id (getf row :id)))
         (host-id (world::check-id (getf host :id))) (sha (getf host :sha256))
         (installed (desktop app id)) (box (inbox app))
         (pin (when both (list :id id :channel channel :sha256 (getf row :sha256)))))
    (unless (and (eq row (by-id id (releases app))) (member host (getf row :hosts))
                 (getf host :compatible) (checked-digest-p sha)
                 (member :host-stage (getf (data app :approval) :operations))
                 (or (not both) (and (getf row :abi-compatible-p)
                                     (or (not installed)
                                         (equal (getf row :sha256) (metadata installed :bundle-sha256))))))
      (error "Refresh Herbarium and review the release again."))
    (system-plan app :host-stage (if both "Update host and desktop" "Update host only") nil
      (append
       (list (format nil "~A  /  ~A  /  ~A" (getf reg :name) (getf host :channel) host-id) sha
             "Replace LILAC tools, splash, stock services, policy and hooks. Keep local overrides."
             (format nil "Reboot once. Sign in on ~A. After 20 seconds of stable login and healthy core services the host is confirmed."
                     (ledger app :active))
             (format nil "If health checks fail, reboot to return to ~A." (ledger app :os-snapshot)))
       (if both
           (list (format nil "Verify ~A for your account before approval. Try it at the next login after host confirmation." id)
                 (getf row :sha256))
           (list "Keep your current desktop.")))
      :prepare
      (lambda ()
        (flet ((progress (s) (async:channel-post box (list :progress world::*pending-job* s))))
          (progress "Verifying host with the system registry…")
          (let* ((delivery (world-ctl (list "fetch-host" host-id "--registry" (getf reg :name)
                                            "--sha256" sha) 1800))
                 (proof (getf delivery :proof)))
            (unless (and (equal sha (getf proof :sha256)) (equal host-id (getf proof :id))
                         (equal (getf host :channel) (getf proof :channel))
                         (equal (getf reg :name) (getf proof :registry)) (eq :host (getf proof :slot)))
              (error "Changed host receipt. Refresh and review again."))
            ;; Cancellation and stock conflicts can leave a sealed download.
            ;; Refresh on this worker even if the UI is still showing the old
            ;; inventory. Hostd always checks the exact digest and seal.
            (when (and both (not (member id (getf (world-ctl '("status")) :ids) :test #'equal)))
              (herb-pull reg channel row #'progress))
            (list :bundle-path (getf delivery :bundle-path) :proof proof :desktop pin)))))))

;;; ---------------------------------------------------------------------------
;;; Tier 2 Live Package Actions (Pull -> Worker Precompile -> UI-Thread Hot-Load)
;;; ---------------------------------------------------------------------------

(defun install-live-package-plan (app row)
  (let* ((reg (registry app))
         (channel (getf row :channel))
         (entry-id (getf row :id))
         (pkg-id (pkg-id-from-channel channel))
         (ver (pkg-version-from-entry pkg-id entry-id))
         (sha (getf row :sha256))
         (arch (getf row :arch))
         (git (first (getf row :git)))
         (tag (and git (getf git :tag)))
         (box (inbox app)))
    (unless (and reg pkg-id ver (checked-digest-p sha))
      (error "Refresh Packages and select a signed package release."))
    (preview app
      (format nil "Install & live-load ~A ~A" pkg-id ver)
      (list (format nil "~A  /  ~A  (~(~A~))" (getf reg :name) channel arch)
            (if tag (format nil "Git tag   ~A" tag) (format nil "Entry   ~A" entry-id))
            (format nil "SHA-256   ~A" sha)
            "1. Pull & verify Ed25519 signature + SHA-256 into a sealed read-only Btrfs subvolume."
            "2. Precompile FASLs & run self-check in an isolated worker (live desktop untouched on failure)."
            "3. Hot-load live in this session without logging out or rebooting.")
      "Install & Load Live"
      (lambda ()
        (start app (format nil "Live update ~A ~A" pkg-id ver)
               (lambda ()
                 (flet ((progress (s) (async:channel-post box (list :progress world::*pending-job* s))))
                   (let* ((sealed (pkg-pull-and-seal reg pkg-id ver channel #'progress))
                          (pkg-path (getf sealed :path)))
                     (progress (format nil "Sealed ~A ~A at ~A" pkg-id ver pkg-path))
                     (progress (format nil "Precompiling ~A ~A in isolated worker…" pkg-id ver))
                     (multiple-value-bind (ok detail)
                         (pkgs:precompile-live-package pkg-path)
                       (when (and (stringp detail) (plusp (length detail)))
                         (progress detail))
                       (unless ok
                         (error "Worker precompile failed (live session untouched): ~A" detail)))
                     (progress (format nil "Activating ~A ~A in per-account ledger…" pkg-id ver))
                     (pkg-ctl (list "activate" pkg-id ver "--known-good") 30)
                     (list :pkg-id pkg-id :version ver :path pkg-path))))
               (lambda (res)
                 ;; Runs on the compositor UI thread after worker precompile succeeded.
                 ;; Do not call fetch-packages synchronously here: world::*pending-job*
                 ;; is cleared immediately after this callback returns, and clearing
                 ;; packages-loaded-p schedules the refresh cleanly via refresh-if-needed.
                 (multiple-value-bind (ok detail)
                     (pkgs:hot-load-live-package (getf res :path) :precompile-p nil :notify-p t)
                   (when (and (stringp detail) (plusp (length detail)))
                     (append-op-log app detail "  "))
                   (unless ok
                     (feedback app (format nil "Hot-load failed for ~A ~A: ~A"
                                           (getf res :pkg-id) (getf res :version) detail) t))
                   (when ok
                     (setf (packages-loaded-p app) nil)
                     (let ((msg (format nil "Loaded ~A ~A live in this session."
                                        (getf res :pkg-id) (getf res :version))))
                       (feedback app msg)
                       (append-op-log app msg "OK: "))))))))))

(defun activate-local-package-plan (app pkg-id ver pkg-path)
  (let ((box (inbox app)))
    (preview app
      (format nil "Activate ~A ~A live" pkg-id ver)
      (list (format nil "Sealed tree   ~A" pkg-path)
            "Precompile FASLs in an isolated worker, hot-load live in this session, and update your package ledger.")
      "Activate Live"
      (lambda ()
        (start app (format nil "Activate ~A ~A" pkg-id ver)
               (lambda ()
                 (flet ((progress (s) (async:channel-post box (list :progress world::*pending-job* s))))
                   (progress (format nil "Precompiling ~A ~A in worker…" pkg-id ver))
                   (multiple-value-bind (ok detail)
                       (pkgs:precompile-live-package pkg-path)
                     (when (and (stringp detail) (plusp (length detail)))
                       (progress detail))
                     (unless ok
                       (error "Worker precompile failed: ~A" detail)))
                   (progress (format nil "Activating ~A ~A in per-account ledger…" pkg-id ver))
                   (pkg-ctl (list "activate" pkg-id ver "--known-good") 30)
                   (list :pkg-id pkg-id :version ver :path pkg-path)))
               (lambda (res)
                 (multiple-value-bind (ok detail)
                     (pkgs:hot-load-live-package (getf res :path) :precompile-p nil :notify-p t)
                   (when (and (stringp detail) (plusp (length detail)))
                     (append-op-log app detail "  "))
                   (if ok
                       (progn
                         (setf (packages-loaded-p app) nil)
                         (let ((msg (format nil "Activated ~A ~A live." pkg-id ver)))
                           (feedback app msg)
                           (append-op-log app msg "OK: ")))
                       (feedback app (format nil "Hot-load failed: ~A" detail) t)))))))))

(defun rollback-package-plan (app pkg-id target-version target-path)
  (let* ((to-base (or (null target-version) (eq target-version :base)))
         (label (if to-base "base generation" target-version))
         (box (inbox app)))
    (preview app
      (format nil "Roll back ~A to ~A" pkg-id label)
      (list (if to-base
                (format nil "Revert ~A to the base desktop generation's bundled implementation live." pkg-id)
                (format nil "Switch ~A back to sealed version ~A live in this session." pkg-id target-version))
            "No logout or reboot required.")
      "Roll Back Live"
      (lambda ()
        (start app (format nil "Roll back ~A" pkg-id)
               (lambda ()
                 (flet ((progress (s) (async:channel-post box (list :progress world::*pending-job* s))))
                   (progress (format nil "Updating ledger for ~A -> ~A…" pkg-id label))
                   (let ((rec (pkg-ctl (if to-base
                                           (list "rollback" pkg-id "base")
                                           (list "rollback" pkg-id target-version))
                                       30)))
                     (unless to-base
                       (progress (format nil "Precompiling ~A ~A in worker…" pkg-id target-version))
                       (multiple-value-bind (ok detail)
                           (pkgs:precompile-live-package target-path)
                         (when (and (stringp detail) (plusp (length detail)))
                           (progress detail))
                         (unless ok (error "Worker precompile failed: ~A" detail))))
                     (list :pkg-id pkg-id :target (if to-base :base target-path) :rec rec))))
               (lambda (res)
                 (multiple-value-bind (ok detail)
                     (pkgs:rollback-live-package (getf res :pkg-id)
                                                 :target-dir (getf res :target)
                                                 :precompile-p nil :notify-p t)
                   (when (and (stringp detail) (plusp (length detail)))
                     (append-op-log app detail "  "))
                   (if ok
                       (progn
                         (setf (packages-loaded-p app) nil)
                         (let ((msg (format nil "Rolled back ~A to ~A live." pkg-id label)))
                           (feedback app msg)
                           (append-op-log app msg "OK: ")))
                       (feedback app (format nil "Rollback failed: ~A" detail) t)))))))))

(defun fork-package-op (app pkg-id &optional version)
  (start app (format nil "Fork package ~A" pkg-id)
         (lambda ()
           (pkg-ctl (append (list "fork" pkg-id) (when version (list version))) 30))
         (lambda (res)
           (feedback app (format nil "Forked ~A to ~A" pkg-id (getf res :path))))))

(defun remove-package-plan (app pkg-id version)
  (preview app
    (format nil "Remove sealed ~A ~A" pkg-id version)
    (list (format nil "Delete inactive sealed subvolume for ~A ~A from your account." pkg-id version)
          "The active version and base generation remain untouched.")
    "Remove Version"
    (lambda ()
      (start app (format nil "Remove ~A ~A" pkg-id version)
             (lambda () (pkg-ctl (list "remove" pkg-id version) 30))
             (lambda (res)
               (declare (ignore res))
               (setf (packages-loaded-p app) nil)
               (feedback app (format nil "Removed ~A ~A." pkg-id version)))))))
