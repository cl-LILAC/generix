;;;; Offline inventory. No host or registry access.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/epoch")
(load "tests/test-helpers.lisp")
(in-package #:generix.epoch)

(defun fixture-inventory ()
  (let ((sha "98e34ff18c71100d20caeb2d01d52fea568b27c778bde71e346eb8e492f436a1"))
    (list :provider :world
          :status '(:running "gen-007" :active "gen-007" :known-good "gen-007" :os-snapshot "os-world-007")
          :desktops
          (list
           (list :id "gen-007" :publish-archive-p t :replica-archive-p t :running-p t :scope :user :known-good-p t :active-p t
                 :description "Generix desktop with Save World"
                 :metadata (list :storage :btrfs :origin :user-verified :bundle-sha256 sha :tree-sha256 sha
                                 :sbcl-version "2.6.11" :registry "herbarium" :channel "desktop/x86_64"))
           (list :id "local-008" :publish-archive-p t :replica-archive-p t :scope :user :description "Workbench command palette"
                 :metadata (list :storage :btrfs :origin :local :bundle-sha256 sha :tree-sha256 sha
                                 :parent "gen-007" :parent-sha256 sha :sbcl-version "2.6.11"
                                 :os-snapshot "os-world-007" :os-restore-id "0154209d41b3431c")))
          :forks '((:id "gen-007" :path "/var/lib/lilac/worlds/1000/gen-007"))
          :snapshots '((:id "os-world-007" :subvol "@snapshots/os-world-007" :active-p t
                        :known-good-p t :protection "Running" :boot-mode :writable :restore-mode :read-only :created-at 4006475400
                        :metadata (:restore-id "0154209d41b3431c" :restore-subvol "@restore-points/os-world-007"))
                       (:id "os-001" :subvol "@root" :boot-mode :writable :restore-mode :read-only
                        :metadata (:restore-id "c415896acde8449b" :restore-subvol "@restore-points/os-001")))
          :volumes '((:mount "/home" :subvol "@home" :type "btrfs")
                     (:mount "/var/lib/lilac" :subvol "@lilac-generations" :type "btrfs")
                     (:mount "/boot" :type "vfat"))
           :approval '(:available t :operations (:host-stage :os-create :os-activate :os-confirm :os-delete :replica-export))
          :replication
          (list :available t :peers '("z13") :home t
                :directory "/var/lib/lilac/replicas/exchange/1000"
                :stored (list (list :id "rep-example" :desktop "local-008" :peer "z13"
                                    :digest sha :kernel "6.18" :arch :x86_64
                                    :source "@restore-points/os-world-007" :restore-id "0154209d41b3431c"
                                    :base-created 4006475400 :captured 4006476200 :home nil))))))

(defun epoch-capture (app name &optional (w 1152) (h 716) (scale-fp +canvas-scale-fp-one+))
  (let* ((root (ui-app-root app))
         (canvas (make-rgba-canvas w h :scale-fp scale-fp))
         (pw (canvas-pixel-width canvas))
         (ph (canvas-pixel-height canvas)))
    (unwind-protect
         (progn
           (generix.ui::ensure-layout root w h)
           (canvas-fill-rect canvas 0 0 w h (theme-chrome-base (active-theme)))
           (ui-render root canvas (active-theme) root)
           (let ((bytes (make-array (* pw ph 4) :element-type '(unsigned-byte 8)))
                 (src (canvas-sap canvas)))
             (loop for i from 0 below (length bytes) by 4
                   do (setf (aref bytes i) (sb-sys:sap-ref-8 src (+ i 2))
                            (aref bytes (+ i 1)) (sb-sys:sap-ref-8 src (+ i 1))
                            (aref bytes (+ i 2)) (sb-sys:sap-ref-8 src i)
                            (aref bytes (+ i 3)) 255))
             (generix.test-helpers:write-rgba-png (format nil "build/epoch-~A.png" name) bytes pw ph))
           (dotimes (i 3) (ui-render root canvas (active-theme) root))
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 185) (ui-render root canvas (active-theme) root))
             (let ((n (- (sb-ext:get-bytes-consed) before)))
               (format t "~&~A render bytes ~D~%" name n)
               (assert (zerop n)))))
      (destroy-rgba-canvas canvas))))

(defun exercise-epoch ()
  (ensure-fonts-loaded)
  (set-active-theme :motif-crimson)
  (let ((missing (generix.workbench:audit-exported-docstrings '(:generix.epoch))))
    (assert (null missing) () "Missing Epoch docstrings ~S" missing))
  (let ((check (epoch-package-self-check)))
    (assert (and (getf check :ok)
                 (eq :epoch (getf check :app))
                 (equal (epoch-package-version) (getf check :version)))
            () "Epoch package self-check failed: ~S" check))
  (dolist (sample (list "Example" "café" "tree 🌸 λ" (coerce "base" 'simple-base-string)
                        (make-array 4 :element-type 'character :displaced-to "0123456789" :displaced-index-offset 4)))
    (loop for end from 0 to (length sample)
          do (assert (= (measure-text sample :end end :font :ui)
                        (generix.canvas::%ft-measure (generix.canvas::%resolve-font 1 :ui) (subseq sample 0 end))))))
  (let* ((app (make-instance 'epoch-app :snapshot (fixture-inventory) :auto-load nil))
         (root (ui-app-root app))
         (world::*history* '((4006475400 "Verify gen-007" :ok) (4006475395 "Verify gen-007" :started))))
    (setf (registries app) '((:name "herbarium" :kind :herbarium))
          (registry-status app) "Signed index  ·  Online"
          (releases app) (list (list :id "gen-008" :description "Generix desktop" :latest-p t
                               :created-at 4006475400 :abi-compatible-p t :size-bytes 144000000
                               :sha256 (metadata (desktop app) :bundle-sha256)))
          (packages-status app) "Signed packages  ·  herbarium (2)"
          (packages-storage app) :btrfs
          (packages-loaded-p app) t
          (local-packages app)
          (list (list :id "calendar" :active "0.1.0" :known-good "0.1.0" :previous nil
                      :installed (list (list :version "0.1.0"
                                             :path "/var/lib/lilac/generations/pkg/~users/1000/calendar/0.1.0"
                                             :arch :any :reload-mode :hot
                                             :tree-sha256 (metadata (desktop app) :bundle-sha256)
                                             :description "Calendar, Clock & Agenda baseline"
                                             :git '(:repo "generix" :tag "pkg/calendar/v0.1.0" :sha "b9aee1f")))))
          (remote-packages app)
          (list (list :id "calendar-0.1.1" :channel "pkg/calendar" :slot :pkg :arch :any
                      :latest-p t :size-bytes 28672 :sha256 (metadata (desktop app) :bundle-sha256)
                      :description "Calendar with ISO week numbers in header"
                      :git '((:repo "generix" :tag "pkg/calendar/v0.1.1" :sha "d4c5e6f")))
                (list :id "calendar-0.1.0" :channel "pkg/calendar" :slot :pkg :arch :any
                      :latest-p nil :size-bytes 27648 :sha256 (metadata (desktop app) :bundle-sha256)
                      :description "Calendar, Clock & Agenda baseline"
                      :git '((:repo "generix" :tag "pkg/calendar/v0.1.0" :sha "b9aee1f")))))
    (unwind-protect
         (labels ((node (key) (or (ui-find-node root key) (error "Missing ~A" key)))
                  (click (key) (funcall (generix.ui::button-on-click (node key)))
                         (when (problem-p app) (error "~A" (message app)))))
           (epoch-capture app "map")
           (epoch-capture app "map-hidpi2x" 1152 716 (* 2 +canvas-scale-fp-one+))
           (assert (eq :none (restore-link app (desktop app))))
           (let ((child (desktop app "local-008")))
             (assert (eq :matched (restore-link app child)))
             (dolist (test '((:untracked "os-001" nil) (:different "os-001" "other")
                             (:missing "os-absent" "other")))
               (assert (eq (car test) (restore-link app (list :metadata
                         (list :os-snapshot (second test) :os-restore-id (third test))))))))
           (let ((original (selection app)))
             (win:app-handle-key app nil nil 0 #x3f 0 1)
             (assert (node :close-help))
             (win:app-handle-key app nil nil 0 #xff1b 0 1)
             (assert (equal original (selection app))))
           (epoch-capture app "compact" 612 604)
           (show-page app :map :desktop "local-008")
           (epoch-capture app "child" 1320 740)
           (show-page app :map :desktop "gen-007")
           (dolist (theme '(:motif-parchment :litho-stone :motif-obsidian :genera-beos :amiga-wb3))
             (set-active-theme theme)
             (rebuild app)
             (epoch-capture app (string-downcase theme) 1240 712))
           (set-active-theme :motif-crimson)
           (rebuild app)
           (dolist (page (rest +pages+))
             (when (eq (car page) :activity) (feedback app "Verified gen-007. Installed files are intact."))
             (click (car page))
             (assert (eq (epoch-view app) (car page)))
             (epoch-capture app (string-downcase (car page))))
           ;; Exercise Tier 2 Packages inspector & live-update review plan
           (show-page app :packages :pkg-local "calendar")
           (assert (and (node :pkg-rollback-base) (node :pkg-fork)))
           (show-page app :packages :pkg-remote "calendar-0.1.1")
           (assert (node :pkg-install-live))
           (epoch-capture app "packages-remote")
           (click :pkg-install-live)
           (assert (and (pending-plan app) (node :apply) (node :cancel)))
           (click :cancel)
           (assert (null (pending-plan app)))
           (let ((row (first (releases app))))
             (setf (getf row :hosts)
                   (list (list :id "host-008" :channel "host/x86_64" :compatible t
                               :sha256 (getf row :sha256)))
                   (first (releases app)) row)
             (show-page app :herbarium :release "gen-008")
             (assert (and (node :update-pair) (node :update-host) (node :pull)))
             (epoch-capture app "paired")
             (setf (getf (first (getf row :hosts)) :compatible) nil)
             (rebuild app)
             (assert (and (not (ui-find-node root :update-pair)) (node :pull))))
           (show-page app :os :boot "os-world-007")
           (assert (not (ui-find-node root :os-delete)))
           (show-page app :transfer)
           (assert (node :copy-reference))
           (let ((initial (channel app)))
             (setf (field app :channel) "other/channel")
             (assert (handler-case (progn (require-current-channel app) nil) (error () t)))
             (setf (field app :channel) initial))
           (start-transfer app "local-008")
           (let ((row (desktop app "local-008")))
             (setf (getf row :publish-archive-p) nil)
             (rebuild app)
             (assert (not (ui-enabled-p (node :publish))))
             (setf (getf row :publish-archive-p) t))
           (setf (field app :generix) "/home/lilac/src/generix"
                 (field app :lilac-os) "/home/lilac/src/lilac-os"
                 (field app :build-id) "dev-apricot")
           (start-transfer app :checkout)
           (assert (and (node :build-id) (node :publish)))
           (epoch-capture app "checkout")
           (start-transfer app "gen-007")
           (setf (transfer-kind app) :replica)
           (select-object app :transfer-kind :replica)
           (epoch-capture app "replica")
           (assert (not (include-home-p app)))
           (click :home-choice)
           (assert (include-home-p app))
           (let ((peers (data app :replication)) (row (desktop app "gen-007")))
             (setf (getf row :replica-archive-p) nil
                   (getf peers :peers) '("z13" "test"))
             (rebuild app)
             (assert (not (ui-enabled-p (node :export))))
             (click :recipient)
             (assert (not (include-home-p app)))
             (setf (getf row :replica-archive-p) t (getf peers :peers) '("z13"))
             (rebuild app)
             (assert (ui-enabled-p (node :export))))
           (click :capture)
           (assert (equal "os-world-007" (capture app)))
           (let ((*active-approval* '(:request "fixture" :state :pending :code "45D6D2E0")))
             (rebuild app)
             (assert (node :cancel-approval))
             (epoch-capture app "approval"))
           (rebuild app)
           (click :home-choice)
           (assert (include-home-p app))
           (select-object app :stored "rep-example")
           (assert (not (include-home-p app)))
           (assert (and (node :prepare) (not (ui-find-node root :export))))
           (epoch-capture app "stored" 1240 828)
           (show-page app :local :desktop "local-008")
           (click :world-trial)
           (epoch-capture app "trial")
           (click :cancel)
           (assert (null (pending-plan app)))
           (poll-epoch nil)
           (let ((before (message app)))
             (async:channel-post (inbox app) (list :progress (list "cancelled") "Old progress"))
             (poll-epoch nil)
             (assert (equal before (message app))))
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 100000) (poll-epoch nil))
             (let ((n (- (sb-ext:get-bytes-consed) before)))
               (format t "~&Idle poller allocated ~D bytes.~%" n)
               (assert (zerop n)))))
      (win:app-window-closing app nil))))

(defun two-login-test ()
  ;; A locked login can be the first one the host finds for this UID.
  ;; Use the build loaded here for LIVE actions, regardless of list order.
  (let* ((key "LILAC_DESKTOP_GENERATION") (old (uiop:getenv key))
         (world::*build-root* (truename ".")) (world::*history* nil)
         (world::*pending-review* nil)
         (fixture (fixture-inventory)) (app nil))
    (push (list :id "local-008" :path "/example/local-008/") (getf fixture :forks))
    (setf (getf fixture :status) (list :running "gen-007" :active "local-008"
                                       :trial "local-008" :ready-p t :known-good "gen-007"))
    (unwind-protect
         (progn
           (sb-posix:setenv key "local-008" 1)
           (setf app (make-instance 'epoch-app :snapshot fixture :auto-load nil))
           (flet ((node (id) (ui-find-node (ui-app-root app) id)))
             (assert (equal "local-008" (detail (node :running))))
             (assert (equal "Host reports gen-007" (extra (node :running))))
             (assert (equal "Host report" (row-state (desktop app "gen-007") (running app))))
             (assert (equal "local-008" (shown app)))
             ;; The host's readiness flag belongs to gen-007. It is not
             ;; evidence that the trial in this window is ready to confirm.
             (assert (null (node :world-confirm)))
             (show-page app :map :desktop "gen-007")
             (select-object app :review)
             (generix.ui::activate (node :back-fork))
             (assert (equal '(:fork "local-008") (selection app)))
             (assert (node :world-reload))
             (setf world::*pending-review*
                   (world::make-review :entry (world::make-definition
                                               :package "CL-USER" :text "(defun lamp () 7)")))
             (select-object app :review)
             (generix.ui::activate (node :world-discard))
             (assert (null world::*pending-review*))
             (assert (equal '(:fork "local-008") (selection app)))
             (generix.ui::activate (node :world-save))
             (assert (search "local-008" (first (plan-details (pending-plan app)))))
             (setf (getf (getf fixture :status) :running) "local-008")
             (show-page app :map :desktop "local-008")
             (assert (node :world-confirm))
             (setf (getf (getf fixture :status) :ready-p) nil)
             (assert (handler-case (progn (choose-desktop app :confirm "local-008") nil)
                       (error (e) (search "not reported" (princ-to-string e)))))
             (setf (getf fixture :status) '(:running "gen-007" :active "gen-007"
                                            :known-good "gen-007" :previous-good "local-008"))
             (show-page app :local :desktop "local-008")
             (assert (node :world-rollback))))
      (when app (win:app-window-closing app nil))
      (if old (sb-posix:setenv key old 1) (sb-posix:unsetenv key)))))

(defun registry-config-test ()
  ;; Fake paths, including a space. No file access or user environment.
  (let* ((custom #p"/chosen folder/registry.sexp")
         (xdg #p"/xdg/lilac/registries.sexp")
         (home #p"/home/example/.config/lilac/registries.sexp")
         (system #p"/etc/lilac/registries.sexp")
         (available (list custom xdg home system))
         (probes nil))
    (flet ((choose (explicit)
             (registry-config-file explicit "/xdg" #p"/home/example/"
               (lambda (file)
                 (push file probes)
                 (find file available :test #'equal)))))
      (assert (equal custom (choose (namestring custom))))
      (assert (equal (list custom) probes))
      (assert (handler-case (progn (choose "/missing") nil)
                (error (e) (search "LILAC_REGISTRIES_CONFIG" (princ-to-string e)))))
      (assert (= 2 (length probes)))
      (assert (equal xdg (choose nil)))
      (pop available)
      (pop available)
      (assert (equal home (choose nil)))
      (pop available)
      (assert (equal system (choose nil)))
      (let* ((row '(:name "demo" :kind :http :trusted-keys ("pin")))
             (reg (first (enabled-registries (list row) (choose (namestring system))))))
        (assert (equal (registry-options reg)
                       '("--registry" "demo" "--registries-config" "/etc/lilac/registries.sexp")))
        (assert (equal (registry-options (first (enabled-registries (list row) custom)) "--push")
                       '("--push" "demo" "--registries-config" "/chosen folder/registry.sexp")))))))

(defun registry-choice-test ()
  ;; Run the channel-query closure synchronously with private config and
  ;; transport. Use the real reply path, with all automatic reads disabled.
  (let* ((app (make-instance 'epoch-app :auto-load nil :snapshot (fixture-inventory)))
         (a '(:name "a" :kind :herbarium :trusted-keys ("A")))
         (b '(:name "b" :kind :herbarium :url "old" :trusted-keys ("B")))
         (new '(:name "b" :kind :herbarium :url "new" :trusted-keys ("B2")))
         (c '(:name "c" :kind :herbarium :trusted-keys ("C")))
         (rows (list a b)) (reads 0) (calls nil))
    (unwind-protect
         (labels ((config () (incf reads) (enabled-registries rows #p"/example/config"))
                  (fetch (choices ch)
                    (assert (equal ch "desktop/example"))
                    (push (getf (first choices) :url) calls)
                    (list choices nil "Fixture"))
                  (refresh (reload)
                    (let* ((seq (incf (read-seq app)))
                           (run (channel-query app "desktop/example" reload #'config #'fetch))
                           (reply (handler-case (list :read seq :registry (funcall run))
                                    (error (e) (list :error seq :registry (princ-to-string e))))))
                      (apply-read app reply))))
           (show-page app :herbarium)
           (refresh nil)
           (assert (equal "a" (registry-name app)))
           ;; The registry button has cycled B to the front.
           (setf (registries app) (reverse (registries app)) rows (list c new a))
           (refresh nil)
           (assert (and (= reads 1) (equal "old" (first calls))))
           (refresh t)
           (assert (and (equal (registries app) (enabled-registries (list new a c) #p"/example/config"))
                        (equal "new" (first calls))))
           (dolist (bad (list (list a c) (list a (list* :enabled nil new))
                              (list b new) (list (list* :name "B" new))))
             (setf rows bad)
             (refresh t)
             (assert (and (problem-p app) (search "b" (message app))
                          (null (registry app)) (null (releases app))))
             (refresh nil)
             (assert (and (problem-p app) (equal "b" (retry-registry app))
                          (equal calls '("new" "old" nil)))))
           (setf rows (list a new))
           (refresh t)
           (assert (and (equal "b" (registry-name app)) (null (retry-registry app))))
           ;; Find registries can explicitly replace a lost choice without a fetch.
           (setf rows (list a))
           (refresh t)
           (apply-read app (list :read (incf (read-seq app)) :config (config)))
           (assert (and (equal "a" (registry-name app)) (null (retry-registry app))
                        (not (problem-p app)) (registry-status app)
                        (equal calls '("new" "new" "old" nil))))
           ;; The browser's destination controls remain visible beside a plan.
           (setf rows (list a b) (registries app) (config))
           (start-transfer app "local-008")
           (let ((root (ui-app-root app)))
             (funcall (generix.ui::button-on-click (ui-find-node root :publish)))
             (assert (pending-plan app))
             (funcall (generix.ui::button-on-click (ui-find-node root :herb-registry)))
             (assert (and (null (pending-plan app)) (equal "b" (registry-name app))))
             (funcall (generix.ui::button-on-click (ui-find-node root :publish)))
             (assert (pending-plan app))
             (setf (ui-value (ui-find-node root :channel)) "other/channel")
             ;; Even if validation regresses, START cannot launch real work.
             (let ((world::*pending-job* '("Fixture")))
               (assert (handler-case (progn (accept-plan app (pending-plan app)) nil)
                         (error (e) (search "Publication destination changed" (princ-to-string e))))))))
      (win:app-window-closing app nil))))

(defun epoch-session-test ()
  ;; Use a mock provider so a developer's actual installation is never read.
  (let ((s (session:make-workspace-session :library "build/libhal_mock.so" :nested-p nil
                                            :headless-p t :width 1280 :height 800
                                            :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (let* ((win (open-epoch :backend (make-instance 'sm:mock-service-backend)))
                (app (win:native-window-app win))
                (root (ui-app-root app)))
           (assert (generix.desktop-menu:find-desktop-menu-item :epoch))
           (assert (find "Generix Epoch" (generix.front-panel::%subpanel-items :tools nil)
                         :key #'first :test #'equal))
           (loop repeat 100 while (loading app)
                 do (session:session-step s :timeout-ms 0) (sleep 0.01))
           (assert (not (loading app)))
           (install-inventory app (fixture-inventory))
           (show-page app :map :desktop "gen-007")
           (copy-reference app (desktop app))
           (let* ((backend (generix.tier1:engine-backend (session:session-engine s)))
                  (cmd (generix.hal:backend-clipboard-get backend)))
             (assert (equal cmd (pull-command "herbarium" "desktop/x86_64" "gen-007"
                                               (metadata (desktop app) :bundle-sha256))))
             (dolist (evil '("--flag" "x;touch" "../../bad" "/dev/null"))
               (assert (handler-case (progn (pull-command "r" evil "gen-007"
                                                 (metadata (desktop app) :bundle-sha256)) nil)
                         (error () t)))))
           (generix.notifications:dismiss-notification :all)
           (sb-ext:gc :full t)
           (dotimes (i 80) (session:session-step s :timeout-ms 0))
           (let ((paints (ui-paint-count root)) (before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session:session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (format t "~&4,096 idle session steps, ~D bytes, ~D paints~%" bytes (- (ui-paint-count root) paints))
               (assert (and (= paints (ui-paint-count root)) (zerop bytes))))))
      (session:destroy-desktop-session s))))

(defun host-banner-and-badges-test ()
  ;; Verify overview banner gating (active OS trial, pending next-login trial,
  ;; older hosts omitting :host-update, completed trial, second account) and
  ;; Herbarium release badges (digest conflict, running vs installed, OS clone ID).
  (let* ((sha "98e34ff18c71100d20caeb2d01d52fea568b27c778bde71e346eb8e492f436a1")
         (other-sha (make-string 64 :initial-element #\c))
         (fixture (fixture-inventory))
         (app (make-instance 'epoch-app :snapshot fixture :auto-load nil)))
    (unwind-protect
         (flet ((node (id) (ui-find-node (ui-app-root app) id))
                (badge (row) (multiple-value-list (release-badge app row))))
           ;; 1. Active OS trial waiting to reboot + daemon note visible on overview (:map).
           (setf (getf fixture :snapshots)
                 (cons '(:id "os-host-008" :subvol "@snapshots/os-host-008" :active-p t :trial-p t
                         :boot-mode :writable :restore-mode :read-only :created-at 4006476000
                         :metadata (:restore-id "aa11bb22cc33dd44" :restore-subvol "@restore-points/os-host-008"))
                       (getf fixture :snapshots))
                 (getf fixture :host-update) "Reboot to try os-host-008. Sign in to confirm health.")
           (install-inventory app fixture)
           (show-page app :map)
           (assert (and (node :os-banner)
                        (search "Reboot to try" (ui-label-text (node :os-banner)))
                        (node :host-update-banner)
                        (equal "Reboot to try os-host-008. Sign in to confirm health."
                               (ui-label-text (node :host-update-banner)))))
           (epoch-capture app "host-banner")

           ;; 2. Active OS trial running (health check in progress) omits "Reboot to try".
           (setf (getf (getf fixture :status) :os-snapshot) "os-host-008"
                 (getf fixture :host-update) "Waiting for core services and 20 seconds of stable login.")
           (install-inventory app fixture)
           (rebuild app)
           (assert (and (node :os-banner)
                        (not (search "Reboot to try" (ui-label-text (node :os-banner))))
                        (node :host-update-banner)))

           ;; 3. Host confirmed, desktop trial scheduled for this account's next login.
           (setf (getf fixture :snapshots)
                 (list '(:id "os-host-008" :subvol "@snapshots/os-host-008" :active-p t :known-good-p t
                         :boot-mode :writable :restore-mode :read-only :created-at 4006476000
                         :metadata (:restore-id "aa11bb22cc33dd44" :restore-subvol "@restore-points/os-host-008"))
                       '(:id "os-world-007" :subvol "@snapshots/os-world-007"
                         :boot-mode :writable :restore-mode :read-only :created-at 4006475400
                         :metadata (:restore-id "0154209d41b3431c" :restore-subvol "@restore-points/os-world-007")))
                 (getf fixture :status) '(:running "gen-007" :active "local-008" :trial "local-008"
                                          :known-good "gen-007" :os-snapshot "os-host-008")
                 (getf fixture :host-update) "Host confirmed. Sign out and back in for the desktop trial.")
           (install-inventory app fixture)
           (rebuild app)
           (assert (and (null (node :os-banner))
                        (node :trial-banner)
                        (search "Sign out and back in" (ui-label-text (node :trial-banner)))
                        (node :host-update-banner)))

           ;; 4. Compatibility when host omits :host-update completely: structured prompt still shows.
           (remf fixture :host-update)
           (install-inventory app fixture)
           (rebuild app)
           (assert (and (node :trial-banner)
                        (search "Sign out and back in" (ui-label-text (node :trial-banner)))
                        (null (node :host-update-banner))))

           ;; 5. Already running the desktop trial: no sign-out prompt and no stale host banner.
           (setf (getf (getf fixture :status) :running) "local-008"
                 (getf fixture :host-update) "Host confirmed. Sign out and back in for the desktop trial.")
           (install-inventory app fixture)
           (rebuild app)
           (assert (and (node :trial-banner)
                        (not (search "Sign out and back in" (ui-label-text (node :trial-banner))))
                        (null (node :host-update-banner))))

           ;; 6. Completed trial: stale daemon-wide :host-update does not linger.
           (setf (getf fixture :status) '(:running "local-008" :active "local-008"
                                          :known-good "local-008" :os-snapshot "os-host-008")
                 (getf fixture :host-update) "Host confirmed. Sign out and back in for the desktop trial.")
           (install-inventory app fixture)
           (rebuild app)
           (assert (and (null (node :trial-banner)) (null (node :os-banner))
                        (null (node :host-update-banner))))

           ;; 7. Second account on the same machine: never sees account A's sign-out prompt.
           (setf (getf fixture :status) '(:running "gen-007" :active "gen-007"
                                          :known-good "gen-007" :os-snapshot "os-host-008")
                 (getf fixture :host-update) "Host confirmed. Sign out and back in for the desktop trial.")
           (install-inventory app fixture)
           (show-page app :os :boot "os-host-008")
           (assert (and (null (node :trial-banner)) (null (node :os-banner))
                        (null (node :host-update-banner))))

           ;; 8. Herbarium release badges: digest match vs conflict, running vs installed, OS clone ID.
           (let ((h-booted (list (list :id "host-008" :channel "host/x86_64" :compatible t :sha256 sha)))
                 (h-clone  (list (list :id "world-007" :channel "host/x86_64" :compatible t :sha256 sha)))
                 (h-new    (list (list :id "host-009" :channel "host/x86_64" :compatible t :sha256 sha)))
                 (h-bad    (list (list :id "host-009" :channel "host/x86_64" :compatible nil :sha256 sha))))
             ;; Running desktop (gen-007, matching sha)
             (assert (equal '("Running" :ok)
                            (badge (list :id "gen-007" :sha256 sha :abi-compatible-p t))))
             (assert (equal '("Running · OS ID" :ok)
                            (badge (list :id "gen-007" :sha256 sha :abi-compatible-p t :hosts h-booted))))
             (assert (equal '("Running · OS clone" :ok)
                            (badge (list :id "gen-007" :sha256 sha :abi-compatible-p t :hosts h-clone))))
             (assert (equal '("Running · +host" :ok)
                            (badge (list :id "gen-007" :sha256 sha :abi-compatible-p t :hosts h-new))))
             (assert (equal '("Running · +host" :warn)
                            (badge (list :id "gen-007" :sha256 sha :abi-compatible-p t :hosts h-bad))))
             ;; Installed non-running desktop (local-008, matching sha)
             (assert (equal '("Installed" :ok)
                            (badge (list :id "local-008" :sha256 sha :abi-compatible-p t))))
             (assert (equal '("Installed · OS ID" :ok)
                            (badge (list :id "local-008" :sha256 sha :abi-compatible-p t :hosts h-booted))))
             (assert (equal '("Installed · OS clone" :ok)
                            (badge (list :id "local-008" :sha256 sha :abi-compatible-p t :hosts h-clone))))
             (assert (equal '("Installed · +host" :ok)
                            (badge (list :id "local-008" :sha256 sha :abi-compatible-p t :hosts h-new))))
             ;; ID match with a different desktop digest is always flagged as a conflict
             (assert (equal '("Digest conflict" :warn)
                            (badge (list :id "gen-007" :sha256 other-sha :abi-compatible-p t))))
             (assert (equal '("Digest conflict" :warn)
                            (badge (list :id "gen-007" :sha256 other-sha :abi-compatible-p t :hosts h-booted))))
             ;; Uninstalled desktop with various host states
             (assert (equal '("Desktop · OS ID" :ok)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t :hosts h-booted))))
             (assert (equal '("Desktop · OS clone" :ok)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t :hosts h-clone))))
             (assert (equal '("Host + desktop" :ok)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t :hosts h-new))))
             (assert (equal '("Host + desktop" :warn)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t :hosts h-bad))))
             (assert (equal '("Default" :ok)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t :latest-p t))))
             (assert (equal '("Available" :ok)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p t))))
             (assert (equal '("Check ABI" :warn)
                            (badge (list :id "gen-009" :sha256 sha :abi-compatible-p nil))))
             ;; Render Herbarium list with mixed badges and verify 0 B idle render
             (setf (registries app) '((:name "herbarium" :kind :herbarium))
                   (registry-status app) "Signed index  ·  Online"
                   (releases app)
                   (list (list :id "gen-007" :description "Running pair" :created-at 4006475400
                               :abi-compatible-p t :size-bytes 144000000 :sha256 sha :hosts h-booted)
                         (list :id "local-008" :description "Installed + new host" :created-at 4006475500
                               :abi-compatible-p t :size-bytes 144000000 :sha256 sha :hosts h-new)
                         (list :id "gen-009" :description "Fresh pair" :created-at 4006475600
                               :abi-compatible-p t :size-bytes 144000000 :sha256 sha :hosts h-new)))
             (show-page app :herbarium :release "gen-007")
             (epoch-capture app "herbarium-badges")))
      (win:app-window-closing app nil))))

(defun taint-and-op-log-test ()
  ;; Verify overlay/taint badges and live operation log in Details/Activity views.
  (let* ((fixture (fixture-inventory))
         (app (make-instance 'epoch-app :snapshot fixture :auto-load nil)))
    (unwind-protect
         (progn
           (multiple-value-bind (st label role)
               (row-taint-info '(:taint-status :overlaid
                                 :taint-reasons ((:pkg "calendar@0.1.1"))
                                 :overlay-packages ((:id "calendar" :version "0.1.1")))
                               nil)
             (assert (and (eq :overlaid st)
                          (equal "Overlaid (+pkg(calendar@0.1.1))" label)
                          (eq :kw role))))
           (multiple-value-bind (short role)
               (row-taint-short '(:taint-status :overlaid
                                  :taint-reasons ((:pkg "calendar@0.1.1"))
                                  :overlay-packages ((:id "calendar" :version "0.1.1")))
                                nil)
             (assert (and (equal "+1 pkg" short) (eq :kw role))))
           (let ((world::*live-definition-count* 1))
             (multiple-value-bind (st label role)
                 (row-taint-info '(:taint-status :clean :taint-reasons nil) t)
               (assert (and (eq :tainted st)
                            (search "+live" label)
                            (eq :err role)))))
           ;; Operation log bounds at 80 lines and renders cleanly in Inspector & Activity
           (dotimes (i 95)
             (append-op-log app (format nil "Step ~D output" i) "  "))
           (assert (= 80 (length (op-log app))))
           (show-page app :activity)
           (assert (ui-find-node (ui-app-root app) :clear-op-log))
           (clear-op-log app)
           (assert (null (op-log app))))
      (win:app-window-closing app nil))))

(exercise-epoch)
(host-banner-and-badges-test)
(taint-and-op-log-test)
(two-login-test)
(registry-config-test)
(registry-choice-test)
(epoch-session-test)
