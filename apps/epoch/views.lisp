(in-package #:generix.epoch)

(defun os-selection (app flag)
  (getf (find-if (lambda (r) (getf r flag)) (data app :snapshots)) :id))

(defun pending-login-trial-p (app)
  (let ((trial (ledger app :trial)) (live (running app)))
    (and trial (equal trial (ledger app :active))
         live (not (equal trial live)))))

(defun host-update-note (app)
  ;; Older hosts return one daemon-wide :host-update string. Gate it on an
  ;; active OS trial or this account's pending next-login desktop trial so it
  ;; never leaks across accounts or outlives a completed trial.
  (let ((note (data app :host-update)))
    (when (and (stringp note) (plusp (length note))
               (or (os-selection app :trial-p) (pending-login-trial-p app)))
      note)))

(defun status-row (app)
  (let* ((live (running app)) (login (ledger app :active)) (booted (ledger app :os-snapshot))
         (boot (os-selection app :active-p)) (trial (ledger app :trial))
         (os-trial (os-selection app :trial-p))
         (live-row (and live (desktop app live))))
    (multiple-value-bind (taint-short taint-role)
        (if live-row (row-taint-short live-row t) (values nil :ok))
      (flet ((cell (id title value state kind color &key tag tag-role)
               (tile app id :status nil title (or value "—") color
                     (lambda ()
                       (if (eq kind :desktop)
                           (show-page app :map :desktop value)
                           (show-page app :os :boot value)))
                     :extra state :tag tag :tag-role tag-role)))
        (let ((base-state
                (cond ((not live) (if (world:packaged-p) "Unavailable" "Standalone"))
                      ((not (world:packaged-p)) "Host report")
                      ((and (ledger app :running) (not (equal live (ledger app :running))))
                       (format nil "Host reports ~A" (ledger app :running)))
                      ((equal trial live) "Trial running")
                      ((equal live (ledger app :known-good)) "Known good")
                      (t "Current session"))))
          (make-instance 'tile-grid :row-height 68 :threshold 620
            :children (list
                       (cell :running "RUNNING DESKTOP" live
                             base-state
                             :desktop (cond ((eq taint-role :err) :warn)
                                            (trial :warn)
                                            (t :ok))
                             :tag (or taint-short "PER-USER")
                             :tag-role (if taint-short taint-role :muted))
                       (cell :login "NEXT LOGIN" login
                             (cond (trial "Trial pending") ((not login) "Unavailable")
                                   ((equal live login) "Unchanged") (t "Scheduled"))
                             :desktop (if trial :warn :ok)
                             :tag (if trial "TRIAL" "RE-LOGIN")
                             :tag-role (if trial :warn :muted))
                       (cell :running-os "RUNNING OS" booted
                             (cond ((null booted) "No managed root")
                                   ((equal booted (os-selection app :known-good-p)) "Known good")
                                   (t "Booted"))
                             :os :kw
                             :tag "SYSTEM"
                             :tag-role :muted)
                       (cell :boot-os "NEXT BOOT" boot
                             (cond (os-trial "Boot trial") ((not boot) "Unavailable")
                                   ((equal booted boot) "Unchanged") (t "Scheduled"))
                             :os (if os-trial :warn :kw)
                             :tag (if os-trial "TRIAL" "REBOOT")
                             :tag-role (if os-trial :warn :muted)))))))))

(defun tabs (app)
  (make-instance 'tile-grid :row-height (max 29 (ui-control-height)) :threshold 656
    :children
    (loop for (key . title) in +pages+ for i from 1
          collect (let ((page key))
                    (action app key (format nil "~D  ~A" i title)
                            (lambda () (show-page app page))
                            :selected (eq (epoch-view app) page))))))

(defun map-object (app key kind id glyph title note role &key eyebrow)
  (tile app key :map glyph title note role
        (lambda () (select-object app kind id))
        :eyebrow eyebrow
        :marked (and id (case kind
                         ((:parent :desktop) (equal id (ledger app :known-good)))
                         (:boot (equal id (os-selection app :known-good-p)))))
        :selected (selected-p app kind id)))

(defun os-link-label (status)
  (ecase status
    (:none "No saved OS link") (:missing "Restore point missing")
    (:different "Different restore identity") (:untracked "Untracked OS identity")
    (:matched "Recorded OS base")))

(defun os-link-role (status)
  (case status
    (:matched :ok)
    ((:missing :different) :warn)
    (otherwise :muted)))

(defun map-page (app)
  (let* ((row (desktop app)) (id (getf row :id)) (meta (getf row :metadata))
         (parent (getf meta :parent)) (base (or parent id)) (fork (fork-row app base))
         (link (restore-link app row)) (matched (eq link :matched))
         (os (if matched (getf meta :os-snapshot) (ledger app :os-snapshot)))
         (point (os-row app os)) (restore (metadata point :restore-subvol))
         (active-pkgs (count-if (lambda (p) (stringp (getf p :active))) (local-packages app))))
    (ui-well :padding 10 :gap 7
      (lane-heading "01  DESKTOP LINEAGE"
                    "Per-user · switches at next login"
                    (when (plusp active-pkgs)
                      (ui-btn (format nil "+~D live pkg" active-pkgs)
                              (lambda () (guarded app (lambda () (show-page app :packages))))
                              :id :map-live-pkgs :min-h 20 :font :mono-small
                              :hint "Inspect active Tier 2 live packages"
                              :tooltip "Inspect active Tier 2 live packages"
                              :align :center)))
      (ui-row :gap 4 :padding 0 :weight 1
        (if parent
            (map-object app :map-parent :parent parent :desktop parent "Parent" :kw
                        :eyebrow "PARENT BUILD")
            (map-object app :map-origin :origin nil :herbarium "Herbarium"
                        (or (getf meta :channel) "Browse releases") :ok
                        :eyebrow "SIGNED ORIGIN"))
        (arrow (cond (parent "parent") ((getf meta :registry) "pull") (t "")))
        (map-object app :map-desktop :desktop id (if parent :child :desktop)
                    (or id "Checkout") (if id (row-state row (session-generation)) "Development") :def
                    :eyebrow (if parent "SAVED CHILD" "ACTIVE BUILD"))
        (arrow (cond ((and parent fork) "save") (parent "base") (t "fork")) (and parent fork))
        (map-object app :map-fork :fork base (if fork :fork :make)
                    (if fork "Working copy" (if id "Fork World" "Build"))
                    (cond (fork base) (id "Make editable") (t "From sources")) :warn
                    :eyebrow (if fork "EDITABLE FORK" "LIVE WORKSPACE")))
      (make-instance 'link-bridge :id :os-link
                     :label (os-link-label link)
                     :status-role (os-link-role link)
                     :sublabel (if matched
                                   (format nil "Matched to ~A · Inspect →" (or os "—"))
                                   "Desktop runs independently · Inspect →")
                     :latched (selected-p app :link id)
                     :tooltip "Inspect how this desktop's saved OS identity relates to the current root"
                     :on-click (lambda () (guarded app (lambda () (select-object app :link id)))))
      (lane-heading (if matched "02  RECORDED OS BASE" "02  OPERATING SYSTEM")
                    "Machine-wide · switches on reboot")
      (ui-row :gap 4 :padding 0 :weight 1
        (map-object app :map-home :home nil :home "Home"
                    (if (find "/home" (data app :volumes) :key (lambda (r) (getf r :mount)) :test #'equal)
                        "Kept separate" "Check boundaries") :muted
                    :eyebrow "USER DATA")
        (make-instance 'ui-node :min-w 64)
        (map-object app :map-point :point os :point "Restore point"
                    (case (getf point :restore-mode)
                      (:read-only "Read-only") (:writable "Writable!") (:missing "Missing")
                      (otherwise (if restore "Recorded" "Unavailable"))) :warn
                    :eyebrow "SEALED SNAPSHOT")
        (arrow (if restore "clone" ""))
        (map-object app :map-boot :boot os :os (or os "OS root")
                    (cond ((null point) "Unmanaged")
                          ((equal os (ledger app :os-snapshot))
                           (if (eq :writable (getf point :boot-mode)) "Running · writable" "Running"))
                          (t "Boot clone")) :kw
                    :eyebrow "BOOTABLE ROOT"))
      (paragraph (cond ((null row) (or (data app :notice) "Waiting for desktop inventory."))
                       (matched "Save World records the root's base. Later system changes require a fresh capture.")
                       (t "Desktop trials change your next login. OS trials affect everyone after a reboot."))
                 :muted :mono-small))))

(defun local-page (app)
  (ui-well :padding 8 :gap 4
    :children
    (append
     (when (service-context app)
       (list (paragraph (format nil "From Service Manager   ·   ~A" (service-context app)) :kw)))
     (list (lane-heading "INSTALLED DESKTOPS" "Check mark indicates known-good rollback target"))
     (or (loop with session-id = (session-generation)
               for row in (data app :desktops) for id = (getf row :id)
               for is-live = (or (and session-id (equal session-id id)) (getf row :running-p))
               for state = (row-state row session-id)
               for (taint-short taint-role) = (multiple-value-list (row-taint-short row is-live))
               for badge = (if taint-short (format nil "~A | ~A" state taint-short) state)
               collect (entry app :desktop id (if (metadata row :parent) :child :desktop) id
                              (format nil "~:(~A~)  ·  ~A" (getf row :scope)
                                      (or (getf row :description) "Desktop"))
                              badge (cond ((getf row :unhealthy-p) :err)
                                          ((eq taint-role :err) :warn)
                                          ((getf row :trial-p) :warn)
                                          (t :ok))
                              nil (getf row :known-good-p)))
         (list (paragraph (or (data app :notice) "No personal desktop provider available.") :muted)))
     (list (lane-heading "WORKING COPIES" "Private writable source trees for live editing"))
     (or (loop for fork in (data app :forks) for id = (getf fork :id)
               collect (entry app :fork id :fork (format nil "~A  ·  working copy" id)
                              (getf fork :path) "Editable" :warn))
         (list (paragraph "Select a source-complete desktop to create a private fork." :muted)))
     (when (data app :slots)
       (cons (lane-heading "SUPERVISOR SLOTS" "Managed system services")
             (loop for row in (data app :slots) for id = (getf row :id) for slot = (getf row :slot)
                   collect (entry app :slot (list slot id) :os (format nil "~(~A~)   /   ~A" slot id)
                                  (or (getf row :description) "") (row-state row) :kw
                                  nil (getf row :known-good-p))))))))


(defun registry-controls (app)
  (ui-col :padding 0
    (ui-row :padding 0
      (action app :herb-registry (or (registry-name app) "Find registries")
              (lambda ()
                (when (or world::*pending-job* (loading app)) (error "Wait for the current lookup."))
                (if (registries app)
                    (setf (registries app) (append (rest (registries app)) (list (registry app)))
                          (releases app) nil (registry-status app) nil (selection app) nil
                          (pending-plan app) nil)
                    (read-in-background app :config "Epoch pinned registries" #'herb-registries))
                (when (and (eq (epoch-view app) :herbarium) (registries app)) (fetch-index app))
                (rebuild app))
              :hint "Cycle enabled registries with pinned signing keys" :weight 1)
      (action app :herb-refresh "Refresh" (lambda () (fetch-index app) (rebuild app))
              :hint "Read and verify the signed index for the chosen channel"))
    (input-row app :channel "Channel" (channel app))))

(defun release-badge (app row)
  ;; Compare the local desktop's archive digest against the signed release so an
  ;; ID collision with different bytes is flagged as a conflict. An existing OS
  ;; clone matches by name only and does not prove the bytes installed in it.
  (let* ((id (getf row :id))
         (sha (getf row :sha256))
         (existing (desktop app id))
         (matched (and existing (checked-digest-p sha)
                       (equal sha (metadata existing :bundle-sha256))))
         (conflict (and existing (not matched)))
         (live (and matched (equal id (running app))))
         (host (first (getf row :hosts)))
         (host-os-id (and host (format nil "os-~A" (getf host :id))))
         (host-os (and host-os-id (os-row app host-os-id)))
         (host-running (and host-os (equal host-os-id (ledger app :os-snapshot))))
         (desktop-ok (eq t (getf row :abi-compatible-p)))
         (host-ok (and host (eq t (getf host :compatible)))))
    (cond
      (conflict (values "Digest conflict" :warn))
      (host
       (cond
         ((and live host-running)    (values "Running · OS ID" :ok))
         ((and live host-os)         (values "Running · OS clone" :ok))
         (live                       (values "Running · +host" (if host-ok :ok :warn)))
         ((and matched host-running) (values "Installed · OS ID" :ok))
         ((and matched host-os)      (values "Installed · OS clone" :ok))
         (matched                    (values "Installed · +host" (if host-ok :ok :warn)))
         (host-running               (values "Desktop · OS ID" (if desktop-ok :ok :warn)))
         (host-os                    (values "Desktop · OS clone" (if desktop-ok :ok :warn)))
         (t                          (values "Host + desktop" (if (and desktop-ok host-ok) :ok :warn)))))
      (live (values "Running" :ok))
      (matched (values "Installed" :ok))
      ((getf row :latest-p) (values "Default" (if desktop-ok :ok :warn)))
      (desktop-ok (values "Available" :ok))
      (t (values "Check ABI" :warn)))))

(defun registry-page (app)
  (ui-well :padding 8 :gap 4 :children
    (append (list (registry-controls app)
                  (heading (or (registry-status app) "READING SIGNED CHANNEL")))
            (or (loop for row in (releases app) for id = (getf row :id)
                      collect (multiple-value-bind (badge role) (release-badge app row)
                                (entry app :release id :herbarium id
                                       (or (getf row :description) "") badge role)))
                (list (paragraph (if (loading app) "Fetching release metadata…"
                                     "No verified entries. Check the channel, signing keys or connection.") :muted))))))

(defun local-pkg-row (app id)
  (find id (local-packages app) :key (lambda (p) (getf p :id)) :test #'equal))

(defun remote-pkg-row (app entry-id)
  (find entry-id (remote-packages app) :key (lambda (r) (getf r :id)) :test #'equal))

(defun pkg-local-badge (rec)
  (let* ((id (getf rec :id))
         (active (getf rec :active))
         (session-st (pkgs:find-live-package id)))
    (cond
      ((and session-st (eq (pkgs:live-package-status session-st) :failed))
       (values "Failed · base" :err))
      ((and (stringp active) session-st (eq (pkgs:live-package-status session-st) :loaded)
            (equal active (pkgs:live-package-version session-st)))
       (values (format nil "Live · ~A" active) :ok))
      ((stringp active)
       (values (format nil "Active · ~A" active) :kw))
      (t (values "Base" :muted)))))

(defun pkg-remote-badge (app row)
  (let* ((pkg-id (pkg-id-from-channel (getf row :channel)))
         (ver (pkg-version-from-entry pkg-id (getf row :id)))
         (local (and pkg-id (local-pkg-row app pkg-id)))
         (active (and local (getf local :active)))
         (installed-p (and local (find ver (getf local :installed)
                                       :key (lambda (v) (getf v :version)) :test #'equal))))
    (cond
      ((and (stringp active) (equal active ver)) (values "Active" :ok))
      (installed-p (values "Sealed" :kw))
      ((getf row :latest-p) (values (format nil "Latest · ~(~A~)" (getf row :arch)) :accent))
      (t (values (format nil "~(~A~)" (getf row :arch)) :muted)))))

(defun packages-page (app)
  (let ((local (local-packages app))
        (remote (remote-packages app)))
    (ui-well :padding 8 :gap 4 :children
      (append
       (list (ui-row :padding 0 :gap 6
               (ui-lbl (or (packages-status app) "LIVE PACKAGES")
                       :font :mono-small :color-role :muted :shrink-p t :weight 1)
               (when (packages-storage app)
                 (ui-lbl (if (eq (packages-storage app) :btrfs) "Btrfs sealed" "Dir sealed")
                         :font :mono-small :color-role :ok)))
             (paragraph "Hot-load individual app updates directly into your running desktop without logging out or rebooting."
                        :muted :mono-small)
             (lane-heading "01  INSTALLED LIVE PACKAGES" "Per-account overlays"))
       (if local
           (loop for rec in local
                 for id = (getf rec :id)
                 for count = (length (getf rec :installed))
                 for active = (getf rec :active)
                 collect (multiple-value-bind (badge role) (pkg-local-badge rec)
                           (entry app :pkg-local id :package id
                                  (format nil "~D sealed version~:P   ·   known-good ~A"
                                          count (or (getf rec :known-good) "base"))
                                  badge role nil (and (stringp active) (equal active (getf rec :known-good))))))
           (list (paragraph (if (loading app) "Reading per-account live packages…"
                                "No overlay packages installed yet. Base desktop apps run from your active generation.")
                            :muted)))
       (list (lane-heading "02  HERBARIUM PACKAGES" "Signed Tier 2 releases"))
       (if remote
           (loop for row in remote
                 for eid = (getf row :id)
                 for ch = (getf row :channel)
                 collect (multiple-value-bind (badge role) (pkg-remote-badge app row)
                           (entry app :pkg-remote eid :package-remote eid
                                  (format nil "~A   ·   ~A" ch (or (getf row :description) ""))
                                  badge role)))
           (list (paragraph (if (loading app) "Checking signed Herbarium packages…"
                                "No signed pkg/* channels available. Configure Herbarium and press Refresh.")
                            :muted)))))))

(defun volume-icon-kind (mount)
  (cond ((equal mount "/home") :home)
        ((and (stringp mount) (uiop:string-prefix-p "/boot" mount)) :volume-boot)
        (t :volume-store)))

(defun os-page (app)
  (let ((rows (data app :snapshots)))
    (ui-well :padding 8 :gap 4 :children
      (append
       (list (lane-heading "MANAGED OS ROOTS" "Boot clones paired with read-only restore points"))
       (if rows
           (loop for row in rows for id = (getf row :id) for point = (metadata row :restore-subvol)
                 append (list (entry app :boot id :os (getf row :subvol)
                                     (format nil "~A   ·   ~A" id (or (getf row :description) "Writable boot clone"))
                                     (if (equal id (ledger app :os-snapshot)) "Running" (row-state row)) :kw
                                     nil (getf row :known-good-p)))
                 when point collect (entry app :point id :point point
                                           (format nil "Restore point for ~A   ·   ~A" id (stamp (getf row :created-at)))
                                           (case (getf row :restore-mode)
                                             (:read-only "Read-only") (:writable "Writable!")
                                             (:missing "Missing") (otherwise "Recorded")) :warn))
           (list (paragraph "No managed Btrfs restore points on this host. Directory-backed desktops can still be saved." :muted)))
       (list (lane-heading "SEPARATE VOLUMES" "Never overwritten by OS rollback"))
       (loop for vol in (data app :volumes)
             for mount = (getf vol :mount)
             collect (entry app :volume mount (volume-icon-kind mount)
                            mount (or (getf vol :subvol) "Separate filesystem")
                            (string (getf vol :type)) :muted))
       (unless (data app :volumes)
         (list (paragraph "This host does not report mount boundaries." :muted)))))))

(defun replica-files (app)
  (let* ((options (data app :replication)) (path (getf options :directory)))
    (when path
      (ui-col :gap 5 :padding 0 :children
        (append
         (list (heading "PRIVATE EXCHANGE")
               (paragraph path :muted :mono-small)
               (paragraph (if (member (first (selection app)) '(:stored :incoming))
                              "Copy the complete .epoch file to this machine’s inbox and refresh. Received copies stay sealed."
                              "Move the encrypted file from outbox to the other machine’s inbox, then refresh Epoch there.")))
         (loop for file in (getf options :outbox)
               collect (paragraph (format nil "outbox / ~A" file) :ok :mono-small))
         (loop for file in (getf options :inbox)
               collect (entry app :incoming file :point file "Encrypted file" "Receive…" :warn))
         (loop for record in (getf options :stored)
               collect (entry app :stored (getf record :id) :os
                              (format nil "~A  /  ~A" (getf record :peer) (getf record :desktop))
                              (getf record :id) "Sealed" :kw)))))))

(defun transfer-page (app)
  (let* ((full (eq (transfer-kind app) :replica)) (source (eq (transfer-kind app) :source))
         (row (desktop app (transfer-source app)))
         (reference (and (member (metadata row :origin) '(:verified :user-verified))
                         (metadata row :registry) (metadata row :channel)))
         (name (if (eq :checkout (transfer-source app)) "Development checkout" (transfer-source app))))
    ;; Keep the receiver's inspector next to the actual inbox and receipts.
    ;; The outgoing desktop and capture choices are unrelated to their contents.
    (when (and full (member (first (selection app)) '(:incoming :stored)))
      (return-from transfer-page
        (ui-well :padding 8 :gap 6
          (heading "RECEIVE A SYSTEM")
          (paragraph "Receive a private file into sealed storage. Preparing a local boot clone is a separate action.")
          (datum "Next boot" "Unchanged" :ok)
          (datum "Next login" "Unchanged" :ok)
          (datum "Local home" "Keep mounted" :ok)
          (replica-files app))))
    (ui-well :padding 8 :gap 6
      (lane-heading "WHAT DO YOU WANT TO SEND?" "Choose transfer scope")
      (entry app :transfer-kind :desktop :transfer-desktop "Send desktop"
             "The same saved build on another compatible computer" "Herbarium" :ok
             (lambda () (setf (transfer-kind app) :desktop) (select-object app :transfer-kind :desktop)))
      (entry app :transfer-kind :replica :transfer-replica "Replicate system"
             "Pair a specific desktop with selected filesystem snapshots" "Private" :warn
             (lambda ()
               (setf (transfer-kind app) :replica)
               (when (eq :checkout (transfer-source app)) (setf (transfer-source app) (shown app)))
               (select-object app :transfer-kind :replica)))
      (entry app :transfer-kind :source :transfer-source "Source changes"
             "Compare a working copy with its base before sharing edits" "Review only" :kw
             (lambda () (setf (transfer-kind app) :source)
               (when (eq :checkout (transfer-source app)) (setf (transfer-source app) (shown app)))
               (select-object app :transfer-kind :source)))
      (lane-heading (if source "LOCAL COMPARISON" "WHAT TRAVELS")
                    (if full "Encrypted peer-to-peer" (if source "Read-only diff" "Signed archive only")))
      (ui-well :padding 6 :gap 1
        (datum "Source" (if (and (or full source) (null (transfer-source app))) "None selected" name))
        (datum "Lisp code" (if source "Reviewed changes" "Saved executable") :ok)
        (datum "Build files" (if source "Use target toolchain" "Sources, SBCL, shims & assets") :ok)
        (datum "OS root" (if full (if (eq (capture app) :current) "Fresh snapshot" (capture app)) "Keep target OS")
               (if full :warn :muted))
        (datum "Home" (if (and full (include-home-p app)) "Separate snapshot" "Keep target home")
               (if (and full (include-home-p app)) :warn :muted))
        (datum "Session" "Fresh start" :muted))
      (unless (or full source)
        (if reference
            (paragraph "This release is already signed. Copy the reference for the other machine." :muted)
            (registry-controls app)))
      (when full (replica-files app)))))

(defun history-page (app)
  (ui-well :padding 8 :gap 3 :children
    (cons (lane-heading "THIS SESSION" "Most recent first")
          (or (loop for (time title status) in world::*history* for i from 0
                    for glyph = (case status (:error :event-err) (:started :event-warn) (t :event-ok))
                    collect (entry app :event i glyph title (stamp time) (string-capitalize status)
                                   (case status (:error :err) (:started :warn) (t :ok))))
              (list (paragraph "Actions and outcomes will appear here. Source text and credentials are excluded."))))))


(defun origin-name (row)
  (case (metadata row :origin)
    (:verified "System-trusted signature") (:user-verified "User-trusted signature")
    (:replica (format nil "Private peer  ~A" (metadata row :peer)))
    (:image "Installer") (:unsigned "Unsigned") (:local "Local build")
    (otherwise "Untracked")))

(defun proofs (app row)
  (let ((id (getf row :id)))
    (preview app "Provenance"
             (remove nil
                     (list id (origin-name row)
                           (when (metadata row :registry)
                             (format nil "~A / ~A" (metadata row :registry) (metadata row :channel)))
                           (format nil "Built  ~A" (stamp (getf row :created-at)))
                           (format nil "Parent  ~A" (or (metadata row :parent) "None recorded"))
                           (metadata row :parent-sha256)
                           "Archive SHA-256" (or (metadata row :bundle-sha256) "Untracked")
                           "Installed tree SHA-256" (or (metadata row :tree-sha256) "Untracked")
                           "A signed archive describes its origin. Verify files to check for local changes."))
             "Verify files" (lambda () (verify-files app id)))))

(defun compare-with-parent (app row parent)
  (let ((a (getf parent :path)) (b (getf row :path)))
    (unless (and a b) (error "Both generations must be installed."))
    (start app "Compare desktops"
           (lambda ()
             (multiple-value-bind (out err code truncated)
                 (async:run-bounded-command
                  (list "diff" "--brief" "--recursive" "--no-dereference" "--exclude=generation.sexp" "--" a b)
                  :timeout 60 :output-limit 32768)
               (unless (member code '(0 1)) (error "Comparison failed. ~A" err))
               (list (if (zerop code) "File contents match." out) truncated)))
           (lambda (result)
             (setf (field app :diff) (format nil "~A → ~A~%~A~@[~%More changes omitted.~]"
                                               (getf parent :id) (getf row :id)
                                               (first result) (second result))
                   (selection app) '(:diff nil))))))

(defun start-transfer (app source)
  (setf (transfer-kind app) :desktop (transfer-source app) source)
  (show-page app :transfer :transfer-kind :desktop))

(defun desktop-info (app row)
  (if (null row)
      (panel "Generix Epoch"
             (paragraph (or (data app :notice) "No installed desktop selected."))
             (action app :browse "Browse Herbarium" (lambda () (show-page app :herbarium)) :primary t)
             (action app :build-checkout "Build from checkout…" (lambda () (start-transfer app :checkout))))
      (let* ((id (getf row :id)) (trial (ledger app :trial)) (live (equal id (running app)))
             (pending (equal id trial)) (good (ledger app :known-good))
             (parent (metadata row :parent)) (check (gethash id (verifications app)))
             (integrity (and (equal (getf check :expected) (metadata row :tree-sha256)) (getf check :integrity)))
             (bad (eq integrity :modified)) (fork (fork-row app id)))
        (panel (object-heading (if parent :child :desktop)
                               (case (getf row :scope)
                                 ((:user :personal) "PERSONAL DESKTOP") (:system "SYSTEM DESKTOP")
                                 (otherwise "DESKTOP GENERATION"))
                               id
                               :badge (row-state row (session-generation))
                               :badge-role (cond (bad :err) (pending :warn)
                                                 ((getf row :unhealthy-p) :err)
                                                 (live :ok) (t :kw)))
          (paragraph (or (getf row :description) "Desktop generation"))
          (multiple-value-bind (taint-status taint-label taint-role)
              (row-taint-info row live)
            (ui-well :gap 0
              (datum "Origin" (origin-name row) (if (member (metadata row :origin) '(:verified :user-verified)) :ok :kw))
              (datum "Overlay" taint-label taint-role)
              (datum "Files" (case integrity (:intact "Intact") (:modified "Modified") (:untracked "Untracked")
                                     (t (if (metadata row :tree-sha256) "Check available" "Untracked")))
                     (cond (bad :err) ((eq integrity :intact) :ok) (t :muted)))
              (datum "Storage" (case (metadata row :storage)
                                 (:btrfs "Btrfs subvolume") (:directory "Directory") (otherwise "Unreported")))
              (datum "SBCL" (metadata row :sbcl-version))
              (when parent (datum "Parent" parent))
              (datum "OS base" (or (metadata row :os-snapshot) "None recorded"))
              (when (and (eq taint-status :overlaid) (getf row :overlay-packages))
                (action app :open-overlays "Inspect active packages…"
                        (lambda () (show-page app :packages))))))
          (cond (bad (paragraph "These files differ from the installed record. Preserve a verified recovery target." :err))
                (pending (paragraph (format nil "Fallback  ~A   ·   ~D failed starts" good (or (ledger app :trial-failures) 0)) :warn))
                ((getf row :unhealthy-p) (paragraph "This generation failed a prior trial. Retry only through a new trial." :warn))
                ((eq :map (epoch-view app))
                 (paragraph
                  (cond ((and live fork (world:packaged-p)) "Edit the working copy and reload it with Super+Shift+R. Save World builds a child and keeps the original.")
                        ((and live (null parent)) "Fork to edit this desktop. Save World can record the OS restore point separately.")
                        ((eq (restore-link app row) :matched) "The recorded OS base is available here. Desktop trials leave it alone.")
                        (t "Choose a desktop for your next login. The operating system and home stay in place.")))))
          (when (confirmable-trial-p (data app :status) id)
            (action app :world-confirm (if live "Confirm running trial…" "Confirm trial on host…")
                    (lambda () (choose-desktop app :confirm id)) :primary t))
          (when (and pending good)
            (action app :world-cancel (format nil "Return to ~A…" good) (lambda () (choose-desktop app :rollback good))))
          ;; A different desktop can have been selected for the next login
          ;; while this one stays open. Returning to it is a valid choice.
          (when (and (not bad) (not trial) (not (equal id (ledger app :active))))
            (if (or (equal id good) (equal id (ledger app :previous-good)))
                (action app :world-rollback "Return at next login…" (lambda () (choose-desktop app :rollback id)) :primary t)
                (action app :world-trial "Try at next login…" (lambda () (choose-desktop app :trial id)) :primary t)))
          (when (and (not bad) (not pending))
            (action app :world-fork (if fork "Open working copy" "Fork World…")
                    (lambda () (if fork (select-object app :fork id) (fork-desktop app id))) :primary live))
          (ui-row :padding 0
            (action app :world-verify "Verify files" (lambda () (verify-files app id)) :weight 1)
            (action app :proof "Provenance" (lambda () (proofs app row)) :weight 1))
          (when (and parent (desktop app parent))
            (action app :compare "Compare with parent" (lambda () (compare-with-parent app row (desktop app parent)))))
          (when (and (not bad) (metadata row :bundle-sha256))
            (action app :send "What can I send?" (lambda () (start-transfer app id))))
          (when (eq :local (epoch-view app))
            (action app :locate "View on map" (lambda () (show-page app :map :desktop id))))))))

(defun live-review (app)
  (let* ((review world::*pending-review*) (entry (and review (world::review-entry review))))
    (panel "Review LIVE definition"
      (paragraph (if (and review (world::review-replacement-p review))
                     "This replaces an earlier journal entry. The last definition wins."
                     "Only the reviewed definition and its package will be recorded. Check the complete source for private data.")
                 :warn)
      (if entry
          (ui-scroll (ui-well :padding 5 :gap 0
                       :children (loop for line in (uiop:split-string (world::record-text entry) :separator '(#\Newline))
                                       collect (ui-lbl line :font :mono-small)))
                     :shrink-p t :min-h 165 :id :world-preview)
          (paragraph (if world::*latest-definition* "A LIVE definition is available."
                         "Evaluate one DEFUN or DEFMACRO in Workbench's LIVE target first.")))
      (if entry
          (ui-row :padding 0
            (action app :world-discard "Keep transient"
                    (lambda () (setf world::*pending-review* nil)
                      (world::announce "Review discarded" "Journal unchanged.")
                      (select-object app :fork (running app))) :weight 1)
            (action app :world-record "Record"
                    (lambda ()
                      (unless (eq review world::*pending-review*) (error "Review changed."))
                      (world:record-world-definition nil)
                      (unless world::*pending-review* (select-object app :fork (running app))))
                    :primary t :weight 1))
          (action app :world-review "Review definition" (lambda () (world:review-world-definition nil))
                  :enabled (not (null world::*latest-definition*))))
      (action app :back-fork "Back to working copy" (lambda () (select-object app :fork (running app)))))))


(defun fork-info (app id)
  (let ((fork (fork-row app id)) (live (and id (equal id (session-generation)))))
    (cond ((null id) (desktop-info app nil))
          ((null fork)
           (panel "Fork World"
             (paragraph (format nil "Start a private writable copy of ~A. Its signed parent remains available." id))
             (action app :world-fork "Create working copy…" (lambda () (fork-desktop app id)) :primary t
                     :enabled (and (personal-p app) (not (null (desktop app id)))))))
          (t
           (panel (object-heading :fork "WORKING COPY" id)
             (paragraph (getf fork :path) :muted :mono-small)
             (paragraph (if live "Edit in Workbench. Save your files before reloading or building."
                            "This fork belongs to a different base. LIVE reload and recording use the running desktop only."))
             (action app :world-save "Save World…" (lambda () (save-fork app id)) :primary t)
             (ui-row :padding 0
               (action app :world-source "Source list"
                       (lambda ()
                         (let ((editor (world::world-app nil))
                               (root (truename (world::absolute-directory (getf fork :path)))))
                           (when editor
                             (generix.workbench:open-file-at-line editor (world::regular-source root "generix.asd")))))
                       :weight 1)
               (when live
                 (action app :world-reload "Reload" (lambda () (invoke-command 'session:reload-generix nil))
                         :hint "Super+Shift+R • reload saved source edits" :weight 1)))
             (when live
               (ui-well :gap 4
                 (heading "LIVE DEFINITIONS")
                 (paragraph (if world::*latest-definition*
                                (format nil "~S" (world::definition-name world::*latest-definition*))
                                "Evaluate a DEFUN or DEFMACRO in Workbench to review it here.") nil :mono-small)
                 (action app :world-review "Review LIVE definition…"
                         (lambda () (if world::*pending-review* (select-object app :review)
                                        (world:review-world-definition nil))))
                 (action app :world-journal "Open journal" (lambda () (world:open-world-journal nil)))))
             (action app :set-aside "Set aside…" (lambda () (set-aside app id))))))))

(defun slot-info (app key)
  (let ((row (find-if (lambda (r) (and (equal (getf r :slot) (first key))
                                      (equal (getf r :id) (second key)))) (data app :slots))))
    (when row
      (panel (getf row :id)
        (paragraph (or (getf row :description) "Service generation"))
        (ui-well (datum "Slot" (getf row :slot)) (datum "State" (row-state row)))
        (if (getf row :active-p)
            (when (getf row :trial-p)
              (action app :slot-confirm "Confirm healthy…" (lambda () (slot-action app row :confirm))))
            (action app :slot-activate "Activate trial…" (lambda () (slot-action app row :activate)) :primary t))
        (when (or (data app :backend) (not (data app :approval))
                  (and (getf row :active-p) (not (getf row :known-good-p))
                       (slot-state app (getf row :slot) :known-good-p)))
          (action app :slot-rollback "Roll back…" (lambda () (slot-action app row :rollback))))))))

(defun host-release-actions (app row existing)
  (let* ((host (first (getf row :hosts))) (id (getf host :id))
         (approval (data app :approval)) (os (data app :os-state)))
    (ui-well :gap 4
      (heading "RECOMMENDED PAIR")
      (datum "Host" id)
      (datum "Desktop" (getf row :id))
      (cond
        ((os-row app (format nil "os-~A" id))
         (paragraph
          (if (equal (format nil "os-~A" id) (ledger app :os-snapshot))
              (format nil "OS clone os-~A is currently running (matched by ID). Review it in OS & Btrfs." id)
              (format nil "OS clone os-~A already exists (matched by ID). Review it in OS & Btrfs." id))
          :muted))
        ((not (getf host :compatible)) (paragraph "Host ABI is incompatible." :warn))
        ((not (and (getf approval :available) (member :host-stage (getf approval :operations))))
         (paragraph (or (getf approval :reason) "Host updates require a bootstrapped LILAC host and local approval.") :warn))
        ((or (getf os :trial) (ledger app :trial))
         (paragraph "Finish the current trial before updating the host." :warn))
        (t
         (ui-col :padding 0 :gap 3
           (when (and (getf row :abi-compatible-p) (not (equal (getf row :id) (ledger app :active)))
                      (or (not existing) (equal (getf row :sha256) (metadata existing :bundle-sha256))))
             (action app :update-pair "Update host and desktop…"
                     (lambda () (host-release-plan app row host t)) :primary t))
           (action app :update-host "Update host only…" (lambda () (host-release-plan app row host nil)))))))))

(defun release-info (app row)
  (if (null row)
      (panel "Herbarium" (paragraph "Choose a signed channel and select an entry to check its origin, digest and compatibility.")
             (action app :open-registry "Browse releases" (lambda () (show-page app :herbarium))))
      (let* ((id (getf row :id)) (existing (desktop app id)) (sha (getf row :sha256)))
        (panel (object-heading :herbarium "SIGNED RELEASE" id
                               :badge (if (getf row :abi-compatible-p) "Compatible" "Check ABI")
                               :badge-role (if (getf row :abi-compatible-p) :ok :warn))
          (paragraph (or (getf row :description) "Remote generation"))
          (ui-well :gap 1
            (datum "Registry" (registry-name app))
            (datum "Channel" (channel app))
            (datum "Size" (sm:format-bytes-compact (getf row :size-bytes)))
            (datum "Published" (stamp (getf row :created-at)))
            (datum "Default" (if (getf row :latest-p) "Yes" "No"))
            (when (getf row :world) (datum "Parent" (getf (getf row :world) :parent)))
            (paragraph (herb-abi row) (if (getf row :abi-compatible-p) :ok :warn))
            (paragraph-lines (list sha)))
          (when (getf row :hosts) (host-release-actions app row existing))
          (cond
            (existing
             (ui-col :padding 0
               (unless (equal sha (metadata existing :bundle-sha256))
                 (paragraph "The installed ID has a different or unknown digest. Use a fresh ID." :warn))
               (action app :open-local "View installed ID" (lambda () (show-page app :local :desktop id)))))
            ((not (personal-p app)) (paragraph "Connect to a LILAC host to install this release."))
            ((getf row :abi-compatible-p)
             (action app :pull (if (getf row :hosts) "Pull desktop only…" "Pull for me…")
                     (lambda () (pull-release app row)) :primary (null (getf row :hosts)))))
          (when (checked-digest-p sha)
            (action app :copy-release "Copy pull command" (lambda () (copy-reference app row :remote t))))
          (paragraph "Older releases may lack the readiness signal for automatic trial confirmation." :muted)))))


(defun linked-os (app row)
  (let ((link (restore-link app row)) (id (metadata row :os-snapshot)))
    (panel (os-link-label link)
      (ui-well (datum "Desktop" (getf row :id))
               (datum "Running OS" (ledger app :os-snapshot))
               (datum "Recorded" id)
               (datum "Restore ID" (shortened (metadata row :os-restore-id))))
      (paragraph
       (case link
         (:matched "The restore identity matches. Changes to the writable boot clone since capture are outside that point.")
         (:none "This desktop carries no saved OS identity. It can still run on a compatible host.")
         (:missing "The referenced restore point is no longer available on this host.")
         (:different "The OS name matches, but its identity differs. Recovery from this link is blocked.")
         (t "No comparable restore identity. Select a verified local recovery point independently.")))
      (if (eq link :matched)
          (action app :inspect-os "Inspect recorded point" (lambda () (show-page app :os :point id)))
          (action app :all-os "Browse local OS roots" (lambda () (show-page app :os)))))))

(defun os-info (app kind id)
  (let* ((row (os-row app id)) (point (eq kind :point))
         (path (if point (metadata row :restore-subvol) (getf row :subvol)))
         (mode (getf row (if point :restore-mode :boot-mode)))
         (running (equal id (ledger app :os-snapshot)))
         (trial (getf row :trial-p))
         (available (getf (data app :approval) :available)))
    (if (not (and row path))
        (panel "OS & Btrfs"
          (paragraph "No matching OS point is recorded here. Desktop generations can be stored separately.")
          (action app :os-list "Browse snapshots" (lambda () (show-page app :os))))
        (panel (object-heading kind (if point "RESTORE POINT" "OS BOOT CLONE") id
                               :badge (cond (point (case mode (:read-only "Read-only") (:writable "Writable!") (t "Sealed")))
                                            (trial "Trial")
                                            (running "Running")
                                            (t (row-state row)))
                               :badge-role (cond (trial :warn) (point :warn) (running :ok) (t :kw)))
          (paragraph path :kw :mono-small)
          (when (and trial (host-update-note app)) (paragraph (host-update-note app) :ok))
          (ui-well
            (datum "Mode" (case mode (:writable "Writable") (:read-only "Read-only")
                                (:missing "Missing") (t "Unverified")))
            (datum "Boot" (cond (point "Never directly") (running "Running") (t (row-state row))))
            (datum "Identity" (shortened (metadata row :restore-id)))
            (datum "Captured" (stamp (getf row :created-at)))
            (when (getf row :protection) (datum "Protected" (getf row :protection))))
          (paragraph (if point "Recovery creates a separate writable clone. This point stays sealed."
                         "Boot choices affect every user. Desktop selection and home stay separate."))
          (when (or (not point) (getf row :subvol))
            (action app :paired (if point "Inspect boot clone" "Inspect restore point")
                    (lambda () (select-object app (if point :boot :point) id))
                    :enabled (or point (not (null (metadata row :restore-subvol))))))
          (cond
            ((not available)
             (paragraph (or (getf (data app :approval) :reason)
                            "Single-action OS approval is unavailable here. Use the administrative CLI.") :warn))
            ((and point (not (eq mode :read-only))) (paragraph "Verify a sealed restore point before copying." :err))
            ((or point running)
             (ui-col :padding 0
               (input-row app :new-os "New ID" "")
               (action app :os-create (if point "Create recovery clone…" "Snapshot running root…")
                       (lambda ()
                         (let ((new (world::check-id (field app :new-os))))
                           (system-plan app :os-create "Create OS snapshot"
                                        (list :id new :from (if point id :running)
                                              :identity (metadata row :restore-id))
                                        (list (format nil "Source   ~A" path)
                                              (format nil "Create a sealed point and a writable boot clone for ~A." new)
                                              "Boot selection will stay unchanged.")))) :primary t))))
          (when (and available (not point))
            (cond
              ((and trial running)
               (action app :os-confirm "Keep this OS…"
                       (lambda () (system-plan app :os-confirm "Confirm operating system" (list :id id)
                                   (list (format nil "Promote ~A to known good for future boots." id)))) :primary t))
              (trial
               (action app :os-cancel "Cancel boot trial…"
                       (lambda () (system-plan app :os-rollback "Cancel OS trial" (list :id (os-selection app :known-good-p))
                                   (list "Return to the previous known-good boot selection.")))))
              ((and (not running) (eq mode :writable))
               (action app :os-trial "Try on next boot…"
                       (lambda ()
                         (when (or (ledger app :trial)
                                   (not (equal (or (ledger app :running) (session-generation))
                                               (ledger app :active))))
                           (error "Finish the desktop switch before starting an OS trial."))
                         (system-plan app :os-activate "Trial on next boot"
                                      (list :id id :identity (metadata row :restore-id))
                                      (list (format nil "Boot ~A once. Keep it after checking the desktop." id)
                                            (format nil "Fallback   ~A" (os-selection app :known-good-p)))))
                       :primary t))))
          (when (and available (member :os-delete (getf (data app :approval) :operations))
                     (not (getf row :protection t)) (not running)
                     (eq (getf row :restore-mode) :read-only) (eq (getf row :boot-mode) :writable))
            (action app :os-delete "Remove unused pair…"
                    (lambda ()
                      (system-plan app :os-delete "Delete this OS pair"
                                   (list :id id :identity (metadata row :restore-id))
                                   (list (format nil "Permanently delete ~A and its recovery point." id)
                                         (getf row :subvol) (metadata row :restore-subvol)
                                         "All later edits on this boot clone will be lost. This cannot be undone.")))))))))

(defun volume-info (app id)
  (let ((vol (find id (data app :volumes) :key (lambda (r) (getf r :mount)) :test #'equal)))
    (panel (or id "/home")
      (when vol (ui-well (datum "Filesystem" (getf vol :type)) (datum "Subvolume" (getf vol :subvol))))
      (paragraph "A desktop save includes its own build files. OS snapshots omit separately mounted subvolumes. Replication must select additional volumes explicitly.")
      (action app :what-travels "What travels?" (lambda () (show-page app :transfer))))))

(defun slot-picker (app)
  (let ((choices (append (when (eq :desktop (transfer-kind app)) (list :checkout))
                         (mapcar (lambda (r) (getf r :id)) (data app :desktops)))))
    (action app :transfer-source
            (let ((id (transfer-source app)))
              (case id
                (:checkout "Development checkout")
                ((nil) "No installed desktops")
                (otherwise (format nil "Desktop   ~A" id))))
            (lambda ()
              (let ((now (member (transfer-source app) choices :test #'equal)))
                (setf (transfer-source app) (or (second now) (first choices)))
                (rebuild app)))
            :hint "Cycle available desktop sources" :enabled (not (null (cdr choices))))))

(defun checkout-root (name)
  (namestring (merge-pathnames (format nil "Repos/lilac/~A/" name) (user-homedir-pathname))))

(declaim (ftype function replica-info source-info))

(defun transfer-info (app)
  (let* ((source (transfer-source app)) (row (desktop app source))
         (signed (and (member (metadata row :origin) '(:verified :user-verified))
                      (metadata row :registry) (metadata row :channel))))
    (case (transfer-kind app)
      (:replica (replica-info app row))
      (:source (source-info app row))
      (otherwise
       (panel "Send desktop"
         (slot-picker app)
         (cond
           ((eq source :checkout)
            (ui-col :gap 5 :padding 0
              (paragraph "Build on this machine. The recipient can pull the exact signed desktop by digest.")
              (input-row app :build-id "New ID" "")
              (input-row app :generix "Generix" (checkout-root "generix"))
              (input-row app :lilac-os "LILAC OS" (checkout-root "lilac-os"))
              (input-row app :side2 "Side2 bin" "")
              (paragraph "Leave Side2 blank to use the builder default." :muted)))
           (signed
            (ui-col :padding 0
              (paragraph "Share this reference. The recipient verifies it with their own trusted keys. No re-upload is needed.")
              (ui-well
                (datum "Registry" (metadata row :registry))
                (datum "Channel" (metadata row :channel))
                (datum "Desktop" source)
                (paragraph-lines (list (metadata row :bundle-sha256))))))
           ((and row (not (publishable-p row)))
            (paragraph "No original archive in your account. Choose another desktop, save a child or build from a checkout." :warn))
           (row
            (ui-col :padding 0
              (paragraph "Publish the exact retained archive. The recipient's operating system and home stay in place.")
              (ui-well (datum "Parent" (metadata row :parent))
                       (paragraph-lines (list (metadata row :bundle-sha256))))))
           (t (paragraph "Select a desktop or local checkout.")))
         (unless signed
           (action app :publish "Review publication…" (lambda () (send-plan app))
                   :primary t :enabled (and (registry app) (or (publishable-p row) (eq source :checkout)))))
         (when signed
           (action app :copy-reference "Copy pull command"
                   (lambda () (copy-reference app row)) :primary t))
         (paragraph "Only signed desktop archives go to Herbarium. OS roots require a separate private transfer." :muted))))))


(defun source-info (app row)
  (let* ((id (getf row :id)) (fork (fork-row app id)))
    (panel "Source changes"
      (slot-picker app)
      (paragraph "Inspect a working copy against its original desktop. Share reviewed changes when the other machine needs its own build.")
      (cond (fork
             (ui-col :padding 0
               (datum "Parent" id)
               (datum "SHA-256" (shortened (metadata row :bundle-sha256)))
               (action app :review-source "Compare working copy"
                       (lambda () (compare-with-parent app fork row)) :primary t)
               (action app :edit-source "Inspect working copy"
                       (lambda () (show-page app :local :fork id)))))
            (row (action app :fork-to-edit "Inspect base" (lambda () (show-page app :local :desktop id))))
            (t (paragraph "Choose a local desktop and fork its sources." :muted)))
      (paragraph "This view compares files locally. It never uploads your working directory." :muted))))

(defun cycle (item items &key (test #'equal))
  (or (second (member item items :test test)) (first items)))

(defun peer-picker (app peer peers)
  (when peer
    (if (rest peers)
        (action app :recipient (format nil "Private peer   ~A" peer)
                (lambda ()
                  (setf (replica-peer app) (cycle peer peers) (include-home-p app) nil)
                  (rebuild app)))
        (datum "Private peer" peer :accent))))

(defun receive-info (app file peer peers)
  (panel "Receive privately"
    (paragraph file :kw :mono-small)
    (peer-picker app peer peers)
    (paragraph "Choose the expected sender. Require its pinned signature, then verify the archive and all selected streams before importing.")
    (paragraph "Only receive systems from a trusted administrator. An incoming root can contain passwords and machine keys." :warn)
    (action app :import "Review receive…"
            (lambda ()
              (system-plan app :replica-import "Verify and receive replica"
                           (list :file file :peer peer)
                           (list file (format nil "Expected sender   ~A" peer)
                                 "Hold the received contents in sealed storage. No boot, home or login selection changes.")))
            :enabled (and peer (member file (getf (data app :replication) :inbox) :test #'equal)) :primary t)
    (action app :back-outbox "Back to export" (lambda () (select-object app :transfer-kind :replica)))))

(defun stored-info (app replica)
  (let ((peer (getf replica :peer)) (desktop (getf replica :desktop))
        (sha (getf replica :digest)) (ref (getf replica :id)))
    (if (null replica)
        (panel "Stored replica unavailable"
               (paragraph "Refresh the exchange to choose another copy.")
               (action app :back-outbox "Back to export" (lambda () (select-object app :transfer-kind :replica))))
        (panel "Sealed replica"
          (ui-well
            (datum "Sender" peer)
            (datum "Desktop" desktop)
            (datum "Kernel" (getf replica :kernel))
            (datum "Machine" (getf replica :arch))
            (datum "Root" (if (eq (getf replica :source) :current) "Live capture" (getf replica :source)))
            (when (getf replica :base-created)
              (datum "Point from" (stamp (getf replica :base-created))))
            (datum "Captured" (stamp (getf replica :captured)))
            (datum "Home" (if (getf replica :home) "Sealed separately" "Excluded"))
            (when (getf replica :home-captured)
              (datum "Home from" (stamp (getf replica :home-captured)))))
          (when (getf replica :restore-id)
            (paragraph-lines (list "Source restore identity" (getf replica :restore-id)) :mono-small))
          (paragraph-lines (list "Desktop SHA-256" sha))
          (input-row app :replica-os "New OS ID" "")
          (paragraph "Make a separate boot clone with this computer’s users, keys, mounts and network settings. Keep the received copy sealed and the current home mounted.")
          (action app :prepare "Review preparation…"
            (lambda ()
              (let ((id (world::check-id (field app :replica-os))))
                (system-plan app :replica-prepare "Prepare recovery clone"
                  (list :id id :peer peer :desktop desktop :replica ref :digest sha)
                  (list (format nil "Derive ~A from ~A / ~A." id peer ref)
                        (format nil "Check the kernel and ABI, then verify or install ~A." desktop) sha
                        "Keep local identity, accounts, SSH keys, boot settings, network and mounts."
                        "No selection changes. Try the OS first and check it before trying the desktop."))))
            :primary t)
          (action app :back-outbox "Back to export" (lambda () (select-object app :transfer-kind :replica)))))))

(defun replica-info (app row)
  (let* ((options (data app :replication)) (peers (getf options :peers))
         (peer (or (and (member (replica-peer app) peers :test #'equal) (replica-peer app)) (first peers)))
         (points (loop for r in (data app :snapshots)
                       when (and (eq :read-only (getf r :restore-mode)) (metadata r :restore-id))
                       collect (getf r :id)))
         (from (capture app)) (point (os-row app from))
         (current (eq from :current)) (home (include-home-p app))
         (id (getf row :id)) (sha (metadata row :bundle-sha256))
         (allowed (and (getf (data app :approval) :available) (getf options :available)))
         (retained (and id (checked-digest-p sha) (getf row :replica-archive-p t)))
         (ready (and allowed peer retained (or current (member from points :test #'equal)))))
    (case (first (selection app))
      (:incoming (return-from replica-info (receive-info app (second (selection app)) peer peers)))
      (:stored (return-from replica-info (stored-info app (by-id (second (selection app)) (getf options :stored))))))
    (panel "Replicate system"
      (slot-picker app)
      (action app :capture (if current "Capture current root" (format nil "Use point   ~A" from))
              (lambda () (setf (capture app) (cycle from (cons :current points))) (rebuild app))
              :hint "Cycle between the running root and sealed restore points" :enabled (not (null points)))
      (paragraph (if current "Take a fresh read-only snapshot of the running OS root."
                     (format nil "Use the point from ~A. Later changes to the boot clone are excluded."
                             (stamp (getf point :created-at)))) :muted)
      (action app :home-choice (if home "Include /home   •   all users" "Leave /home on each machine")
              (lambda () (setf (include-home-p app) (not home)) (rebuild app))
              :selected home :enabled (getf options :home))
      (paragraph "Root can contain credentials and machine keys. Transfer only to a trusted machine. Other mounts, EFI, logs on separate volumes and running processes stay behind." :warn)
      (when home (paragraph "The whole home volume is captured separately, at a different instant. Pause writers first." :err))
      (peer-picker app peer peers)
      (if allowed
          (ui-col :padding 0
            (unless retained
              (paragraph "This desktop has no retained archive in the standard bundles folder or private store. Choose another desktop." :warn))
            (action app :export "Review private export…"
                    (lambda ()
                      (system-plan app :replica-export "Export private replica"
                        (list :desktop id :digest sha :peer peer :from from :home home
                              :identity (metadata point :restore-id))
                        (list (format nil "~A  →  ~A" id peer) sha
                              (if current "Capture the running OS." (format nil "Use sealed point ~A." from))
                              (if home "Include all home directories." "Exclude the home volume.")
                              "Create an encrypted private file. No Herbarium upload or boot change.")))
                    :enabled ready :primary t))
          (paragraph (or (getf options :reason)
                         "Private replication requires a configured LILAC host with Btrfs and trusted peer keys.") :muted)))))

(defun plan-info (app plan)
  (panel (plan-title plan)
    (heading "REVIEW BEFORE CONTINUING")
    (paragraph-lines (plan-details plan))
    (action app :apply (plan-label plan) (lambda () (accept-plan app plan)) :primary t)
    (action app :cancel "Cancel" (lambda () (setf (pending-plan app) nil) (rebuild app)))))

(defun approval-info (app)
  (if (eq (getf *active-approval* :state) :running)
      (panel "Running on host" (paragraph "Approval accepted. You can close Epoch while the operation finishes."))
      (panel "OS approval pending"
        (paragraph "Press Ctrl+Alt+F12 to switch to the LILAC approval console. Verify the target and request code before authenticating.")
        (datum "Request" (getf *active-approval* :code))
        (paragraph "Do not type your login password in a desktop window." :warn)
        (action app :cancel-approval "Cancel request" (lambda () (cancel-approval app))))))

(defun pkg-local-info (app id)
  (let ((rec (local-pkg-row app id)))
    (if (null rec)
        (panel "Live Packages"
          (paragraph "Tier 2 packages update individual Generix apps and plugins live in your running session without logging out or rebuilding the desktop core.")
          (paragraph "Every release is built from an annotated Git tag, signed by Herbarium, sealed read-only on Btrfs, and precompiled in an isolated worker before hot-loading." :muted)
          (action app :pkg-refresh "Refresh Packages" (lambda () (fetch-packages app :reload t)) :primary t))
        (let* ((active (getf rec :active))
               (kg (getf rec :known-good))
               (prev (getf rec :previous))
               (installed (getf rec :installed))
               (session-st (pkgs:find-live-package id))
               (active-entry (and (stringp active)
                                  (find active installed :key (lambda (v) (getf v :version)) :test #'equal)))
               (prev-entry (and (stringp prev) (not (equal prev active))
                                (find prev installed :key (lambda (v) (getf v :version)) :test #'equal)))
               (git (and active-entry (getf active-entry :git)))
               (inactive (remove active installed :key (lambda (v) (getf v :version)) :test #'equal)))
          (panel (object-heading :package "LIVE PACKAGE" id
                                 :badge (if (stringp active) (format nil "v~A" active) "Base")
                                 :badge-role (if (stringp active) :ok :muted))
            (paragraph (or (and active-entry (getf active-entry :description))
                           "Per-account live overlay package."))
            (ui-well :gap 0
              (datum "Active" (if (stringp active) active "Base generation")
                     (if (stringp active) :ok :muted))
              (datum "Session" (if session-st
                                   (format nil "~(~A~)~@[ (~A)~]"
                                           (pkgs:live-package-status session-st)
                                           (pkgs:live-package-version session-st))
                                   "Not loaded in session")
                     (if (and session-st (eq (pkgs:live-package-status session-st) :failed)) :err :kw))
              (datum "Known good" (or kg "Base"))
              (when (and active-entry (getf active-entry :arch))
                (datum "Arch" (string-downcase (symbol-name (getf active-entry :arch)))))
              (when (and active-entry (getf active-entry :reload-mode))
                (datum "Reload" (string-downcase (symbol-name (getf active-entry :reload-mode)))))
              (when (and git (getf git :tag))
                (datum "Git tag" (getf git :tag)))
              (when (and active-entry (getf active-entry :tree-sha256))
                (datum "Tree" (shortened (getf active-entry :tree-sha256)))))
            (when (and session-st (pkgs:live-package-error session-st))
              (paragraph (pkgs:live-package-error session-st) :err :mono-small))
            (when prev-entry
              (action app :pkg-rollback-prev
                      (format nil "Roll back to ~A live…" (getf prev-entry :version))
                      (lambda () (rollback-package-plan app id (getf prev-entry :version)
                                                        (getf prev-entry :path)))
                      :primary t))
            (when (stringp active)
              (action app :pkg-rollback-base "Revert to base live…"
                      (lambda () (rollback-package-plan app id :base nil))))
            (when active-entry
              (action app :pkg-fork "Fork package for editing…"
                      (lambda () (fork-package-op app id active))))
            (when inactive
              (ui-col :padding 0 :gap 3
                :children
                (cons (heading "OTHER SEALED VERSIONS")
                      (loop for v in inactive
                            for ver = (getf v :version)
                            for vpath = (getf v :path)
                            collect (ui-row :padding 0 :gap 4
                                      (action app (intern (format nil "PKG-ACT-~A-~A" id ver) :keyword)
                                              (format nil "Activate ~A live…" ver)
                                              (lambda () (activate-local-package-plan app id ver vpath))
                                              :weight 1)
                                      (action app (intern (format nil "PKG-RM-~A-~A" id ver) :keyword)
                                              "Remove"
                                              (lambda () (remove-package-plan app id ver)))))))))))))

(defun pkg-remote-info (app entry-id)
  (let ((row (remote-pkg-row app entry-id)))
    (if (null row)
        (pkg-local-info app nil)
        (let* ((ch (getf row :channel))
               (pkg-id (pkg-id-from-channel ch))
               (ver (pkg-version-from-entry pkg-id entry-id))
               (local (and pkg-id (local-pkg-row app pkg-id)))
               (active (and local (getf local :active)))
               (is-active (and (stringp active) (equal active ver)))
               (git (first (getf row :git)))
               (tag (and git (getf git :tag)))
               (sha (getf row :sha256)))
          (panel (object-heading :package-remote "SIGNED PACKAGE" entry-id
                                 :badge (if is-active "Active" (or ver "Release"))
                                 :badge-role (if is-active :ok :accent))
            (paragraph (or (getf row :description) "Signed Herbarium package release."))
            (ui-well :gap 0
              (datum "Package" (or pkg-id entry-id))
              (datum "Version" (or ver "—") :ok)
              (datum "Channel" ch)
              (datum "Arch" (if (eq (getf row :arch) :any) "any (x86_64 + ARM64)"
                                (string-downcase (symbol-name (getf row :arch)))) :ok)
              (datum "Size" (format nil "~D KB" (max 1 (round (or (getf row :size-bytes) 0) 1024))))
              (when tag (datum "Git tag" tag))
              (datum "SHA-256" (shortened sha)))
            (if is-active
                (paragraph "This exact version is already active in your account." :ok)
                (action app :pkg-install-live
                        (if (stringp active)
                            (format nil "Update ~A to ~A live…" pkg-id ver)
                            (format nil "Install ~A ~A live…" pkg-id ver))
                        (lambda () (install-live-package-plan app row))
                        :primary t))
            (when (and local (stringp active))
              (action app :pkg-inspect-local "View installed package"
                      (lambda () (select-object app :pkg-local pkg-id)))))))))

(defun operation-log-section (app &key (limit 24))
  "Compact live log of step progress, worker output, and errors for the Details/Activity view."
  (let ((entries (reverse (subseq (op-log app) 0 (min limit (length (op-log app)))))))
    (when (or entries world::*pending-job*)
      (ui-col :padding 0 :gap 3
        (ui-row :padding 0 :gap 4
          (ui-lbl (if world::*pending-job* "OPERATION LOG (RUNNING)" "OPERATION LOG")
                  :font :mono-small :color-role (if world::*pending-job* :accent :muted)
                  :shrink-p t :weight 1)
          (when (and entries (not world::*pending-job*))
            (action app :clear-op-log "Clear" (lambda () (clear-op-log app) (rebuild app)))))
        (ui-well :padding 5 :gap 0
          (paragraph-lines (or entries (list "Waiting for output…")) :mono-small))))))

(defun inspector (app)
  (let* ((kind (first (selection app))) (id (second (selection app)))
         (page (epoch-view app)) (row (desktop app))
         (body
           (cond
             (*active-approval* (approval-info app))
             ((pending-plan app) (plan-info app (pending-plan app)))
             ((eq kind :help)
              (panel "Using Epoch"
                (ui-well (datum "1 - 7" "Switch views") (datum "R" "Refresh")
                         (datum "Esc" "Cancel review or leave input") (datum "?" "Toggle this guide"))
                (heading "Edit and save")
                (paragraph "Fork the running desktop, save edits, then press Super+Shift+R. Record LIVE definitions from Workbench before saving a child.")
                (heading "Live packages")
                (paragraph "Packages update individual Generix apps live in-session: verified from Herbarium, sealed on Btrfs, precompiled in an isolated worker, and reversible to the base generation.")
                (heading "Share or recover")
                (paragraph "Send desktop shares saved code through Herbarium. Replicate system sends an encrypted copy of selected filesystems to a paired administrator.")
                (paragraph "A check mark identifies a known-good generation. Desktop trials affect the next login. OS trials affect the next boot for everyone.")
                (action app :close-help "Back" (lambda () (toggle-guide app)))))
             ((eq kind :diff)
              (panel "Changes"
                 (paragraph-lines (uiop:split-string (field app :diff) :separator '(#\Newline)) :mono-small)
                 (action app :close-diff "Back" (lambda () (select-object app :desktop (shown app))))))
             ((eq page :packages)
              (cond
                ((eq kind :pkg-remote) (pkg-remote-info app id))
                ((eq kind :pkg-local) (pkg-local-info app id))
                ((local-packages app) (pkg-local-info app (getf (first (local-packages app)) :id)))
                ((remote-packages app) (pkg-remote-info app (getf (first (remote-packages app)) :id)))
                (t (pkg-local-info app nil))))
             ((eq page :transfer) (transfer-info app))
             ((eq page :herbarium) (release-info app (if (eq :release kind) (by-id id (releases app)) (first (releases app)))))
             ((eq page :activity)
              (destructuring-bind (&optional time title status) (nth (if (eq kind :event) id 0) world::*history*)
                (panel (or title "Activity")
                  (when title (ui-well (datum "Time" (stamp time)) (datum "Status" status)))
                  (heading "LATEST UPDATE")
                  (paragraph (message app) (when (problem-p app) :err))
                  (operation-log-section app :limit 60)
                  (paragraph "This session keeps up to 100 events and 80 operation log lines. Closing Epoch leaves jobs and trials running." :muted))))
             ((eq kind :review) (live-review app))
             ((eq kind :slot) (or (slot-info app id) (panel "Slot unavailable" (paragraph "Refresh to see current slots."))))
             ((eq kind :fork) (fork-info app id))
             ((eq kind :link) (linked-os app row))
             ((eq kind :origin)
              (if (metadata row :registry)
                  (panel (object-heading :herbarium "DESKTOP ORIGIN" (metadata row :registry))
                    (ui-well (datum "Channel" (metadata row :channel))
                             (datum "Desktop" (getf row :id))
                             (datum "Trust" (origin-name row) :ok)
                             (paragraph-lines (list (metadata row :bundle-sha256))))
                    (action app :open-registry "Browse releases" (lambda () (show-page app :herbarium)) :primary t)
                    (when (checked-digest-p (metadata row :bundle-sha256))
                      (action app :copy-reference "Copy pull command" (lambda () (copy-reference app row)))))
                  (release-info app nil)))
             ((eq kind :home) (volume-info app "/home"))
             ((eq kind :volume) (volume-info app id))
             ((member kind '(:point :boot)) (os-info app kind id))
             ((eq page :os) (os-info app :boot (or (ledger app :os-snapshot) (os-selection app :active-p))))
             ((and (eq kind :parent) (null (desktop app id)))
              (panel id (paragraph "This parent is recorded in the lineage and unavailable locally.")))
             (t (desktop-info app (if (member kind '(:desktop :parent)) (desktop app id) row))))))
    (if (and (not (eq page :activity)) (or world::*pending-job* (op-log app)))
        (ui-col :padding 0 :gap 6
          body
          (operation-log-section app :limit 14))
        body)))
