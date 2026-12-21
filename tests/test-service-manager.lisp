;;;; Native Common Lisp Pluggable Service & System Manager (generix/service-manager) test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-service-manager.lisp
;;;;   GENERIX_SERVICE_MANAGER_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-service-manager.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.service-manager-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:sm #:generix.service-manager) (#:ep #:generix.epoch)
                    (#:ag #:generix.agentic)
                    (#:async #:generix.async)
                    (#:icons #:generix.icons)
                    (#:dm #:generix.desktop-menu)
                    (#:wb #:generix.workbench)))
(in-package #:generix.service-manager-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; 1. In-Process Loopback AF_UNIX cl-init v0 Mock Server
;;; ---------------------------------------------------------------------------

(defun start-loopback-cl-init-server (socket-path)
  "Spawn a real AF_UNIX loopback server speaking the exact cl-init v0 s-expression protocol."
  (when (probe-file socket-path)
    (ignore-errors (delete-file socket-path)))
  (let* ((listener (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (stop-flag nil)
         (services (list
                    (list :name :dbus-broker :state :running :pid 412 :autostart t
                          :dependencies nil :description "D-Bus message broker"
                          :cgroup-stats (list :memory-current 8388608))
                    (list :name :lisp-de :state :running :pid 508 :autostart t
                          :dependencies '(:dbus-broker) :description "Generix Lisp DE"
                          :cgroup-stats (list :memory-current 134217728))
                    (list :name :syncthing :state :failed :pid nil :autostart t
                          :dependencies '(:iwd) :description "Peer file sync")))
         (faults (list
                  (list :id 7 :service :syncthing :reason :exit-nonzero
                        :message "syncthing exited with code 2"
                        :timestamp 3981234567
                        :restarts '(:retry-service :disable-service :mark-failed))))
         (generations (list
                       (list :slot :lisp-de :id "gen-02" :description "Trial world"
                             :command '("/bin/generix") :status :trial
                             :active-p t :known-good-p nil :trial-p t :unhealthy-p nil
                             :created-at "2026-12-16 01:00:00")
                       (list :slot :lisp-de :id "gen-01" :description "Known-good world"
                             :command '("/bin/generix") :status :known-good
                             :active-p nil :known-good-p t :trial-p nil :unhealthy-p nil
                             :created-at "2026-12-14 01:00:00")))
         (logs (list
                (list :timestamp 3981234500 :level :info :subsystem :lisp-de
                      :message "Generix started cleanly")
                (list :timestamp 3981234567 :level :error :subsystem :syncthing
                      :message "syncthing exited with code 2")))
         (power-log nil)
         (poison-next nil))
    (sb-bsd-sockets:socket-bind listener socket-path)
    (sb-bsd-sockets:socket-listen listener 8)
    (labels ((find-svc (kw) (find kw services :key (lambda (p) (getf p :name))))
             (handle-req (req)
               (let ((id (getf req :id))
                     (op (getf req :op))
                     (args (getf req :args)))
                 (case op
                   (:ping
                    (list :id id :ok t
                          :result (list :pong t :protocol-version 0 :pid 1 :pid1-p t
                                        :service-count (length services)
                                        :pending-faults (length faults))))
                   (:list-services
                    (list :id id :ok t :result services))
                   (:start-service
                    (let ((s (find-svc (getf args :name))))
                      (if s
                          (progn
                            (setf (getf s :state) :running (getf s :pid) 777)
                            (list :id id :ok t :result s))
                          (list :id id :ok nil :error (list :type :service-not-found :message "Not found")))))
                   (:stop-service
                    (let ((s (find-svc (getf args :name))))
                      (if s
                          (progn
                            (setf (getf s :state) :stopped (getf s :pid) nil)
                            (list :id id :ok t :result s))
                          (list :id id :ok nil :error (list :type :service-not-found :message "Not found")))))
                   (:restart-service
                    (let ((s (find-svc (getf args :name))))
                      (if s
                          (progn
                            (setf (getf s :state) :running (getf s :pid) 888)
                            (list :id id :ok t :result s))
                          (list :id id :ok nil :error (list :type :service-not-found :message "Not found")))))
                   (:list-faults
                    (list :id id :ok t :result faults))
                   (:invoke-restart
                    (let* ((fid (getf args :fault-id))
                           (rst (getf args :restart))
                           (f (find fid faults :key (lambda (p) (getf p :id)))))
                      (if f
                          (progn
                            (setf faults (remove f faults))
                            (when (eq rst :retry-service)
                              (let ((s (find-svc (getf f :service))))
                                (when s (setf (getf s :state) :running (getf s :pid) 901))))
                            (list :id id :ok t :result (list :fault-id fid :action rst :state :running)))
                          (list :id id :ok nil :error (list :type :fault-not-found :message "No fault")))))
                   (:recent-logs
                    (list :id id :ok t :result logs))
                   (:list-generations
                    (let ((slot (getf args :slot)))
                      (list :id id :ok t
                            :result (if slot
                                        (remove-if-not (lambda (g) (eq slot (getf g :slot))) generations)
                                        generations))))
                   (:activate-generation
                    (let ((gid (getf args :id)))
                      (dolist (g generations)
                        (setf (getf g :active-p) (string= gid (getf g :id))
                              (getf g :trial-p) (and (string= gid (getf g :id)) (getf args :trial))))
                      (list :id id :ok t :result (list :slot (getf args :slot) :id gid))))
                   (:confirm-generation-healthy
                    (dolist (g generations)
                      (let ((act (getf g :active-p)))
                        (setf (getf g :known-good-p) act
                              (getf g :trial-p) nil
                              (getf g :status) (if act :known-good :available))))
                    (list :id id :ok t :result (list :confirmed t)))
                   (:rollback-generation
                    (let* ((want-id (getf args :id))
                           (target (if want-id
                                       (find want-id generations :key (lambda (g) (getf g :id)) :test #'string=)
                                       (find-if (lambda (g) (getf g :known-good-p)) generations))))
                      (dolist (g generations)
                        (setf (getf g :active-p) (eq g target)
                              (getf g :trial-p) nil))
                      (list :id id :ok t :result (list :rolled-back (getf target :id)))))
                   (:system-power
                    (push (getf args :action) power-log)
                    (list :id id :ok t :result (list :accepted t :action (getf args :action))))
                   (otherwise
                    (list :id id :ok nil :error (list :type :unknown-op :message "Unknown op")))))))
      (let ((thread
              (sb-thread:make-thread
               (lambda ()
                 (loop until stop-flag do
                   (handler-case
                       (let ((client (sb-bsd-sockets:socket-accept listener)))
                         (when client
                           (unwind-protect
                                (let ((io (sb-bsd-sockets:socket-make-stream
                                           client :input t :output t
                                           :element-type 'character :external-format :utf-8)))
                                  (let ((line (read-line io nil nil)))
                                    (when line
                                      (if poison-next
                                          (progn
                                            (setf poison-next nil)
                                            (write-line "(:id 999 :ok t :result #.(error \"read-eval-exploit\"))" io)
                                            (finish-output io))
                                          (let* ((*read-eval* nil)
                                                 (req (read-from-string line))
                                                 (resp (handle-req req)))
                                            (let ((*print-pretty* nil) (*print-circle* nil)
                                                  (*package* (find-package :keyword)))
                                              (write resp :stream io)
                                              (write-char #\Newline io)
                                              (finish-output io)))))))
                             (ignore-errors (sb-bsd-sockets:socket-close client)))))
                     (error () (when stop-flag (return))))))
               :name "test-cl-init-loopback")))
        (list :stop (lambda ()
                      (setf stop-flag t)
                      (ignore-errors (sb-bsd-sockets:socket-close listener))
                      (ignore-errors (sb-thread:join-thread thread :timeout 1))
                      (when (probe-file socket-path)
                        (ignore-errors (delete-file socket-path))))
              :power-log (lambda () power-log)
              :poison-next (lambda () (setf poison-next t)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Unit & Backend Tests
;;; ---------------------------------------------------------------------------

(defun check-lilac-cli-fallback ()
  "Simulate losing the reply after a socket request, without running a command."
  (let* ((path "/fixture/user supervisor;literal.sock")
         (b (make-instance 'sm:lilac-init-backend :socket-path path :cli-path "/fixture/ctl"))
         (calls nil) (requests nil) (out "NIL") (err "") (code 0) (truncated nil)
         (reply nil))
    (labels ((socket-rpc (sock id op args timeout max-bytes)
               (declare (ignore id timeout max-bytes))
               (push (list sock op args) requests)
               (or reply (error "Lost reply")))
             (run-command (argv &key timeout output-limit)
               (push (list argv timeout output-limit) calls)
               (values out err code truncated))
             (rpc (op &optional args)
               (sm::%lilac-init-rpc b op args #'socket-rpc #'run-command))
             (listing (op args command rows)
               (setf calls nil requests nil out (prin1-to-string rows))
               (and (equal (list t rows nil) (multiple-value-list (rpc op args)))
                    (equal requests (list (list path op args)))
                    (equal calls (list (list (append (list "/fixture/ctl" "--init-sock" path "--sexp")
                                                     command)
                                             2 524288)))))
             (failure (op args message)
               (multiple-value-bind (ok result why) (rpc op args)
                 (and (null ok) (null result) (search message why)))))
      (check "Default CLI fallback passes literal socket argv and accepts bare lists including NIL"
        (and (sm:lilac-init-use-cli-fallback-p b)
             (listing :list-services nil '("services") '((:name :paper :state :failed)))
             (listing :list-faults nil '("faults") '((:id 7 :service :paper)))
             (listing :list-faults nil '("faults") nil)
             (listing :list-generations '(:slot nil) '("gen" "list") nil)
             (listing :list-generations '(:slot :lisp-de) '("gen" "list" "lisp-de")
                      '((:id "g1" :slot :lisp-de)))))
      (setf calls nil requests nil)
      (check "No replay after lost mutation replies, no aggregate ping, other log source or lost filters"
        (let ((cases '((:start-service :name :paper) (:stop-service :name :paper)
                       (:restart-service :name :paper) (:system-power :action :reboot)
                       (:invoke-restart :fault-id 7 :restart :retry-service)
                       (:activate-generation :slot :lisp-de :id "g1")
                       (:ping) (:recent-logs :limit 80 :subsystem nil)
                       (:list-generations :slot :--sexp) (:list-services :scope :user))))
          (and (every (lambda (case) (failure (car case) (cdr case) "not retried")) cases)
               (= (length cases) (length requests)) (null calls))))
      (setf reply '(:id 1 :ok nil :error (:message "Denied")))
      (check "An explicit denial and a disabled fallback both suppress the CLI"
        (and (failure :list-services nil "Denied")
             (progn (setf reply nil (sm:lilac-init-use-cli-fallback-p b) nil)
                    (failure :list-services nil "Lost reply"))
             (null calls)))
      (setf (sm:lilac-init-use-cli-fallback-p b) t)
      (check "Reject blank, malformed, truncated, wrong-slot and nonzero-exit CLI results"
        (and (every (lambda (text)
                      (setf out text)
                      (failure :list-services nil "lilac-ctl fallback"))
                    '("" "(:ok t :result nil)" "NIL NIL" "((:id 3))" "#.nil"))
             (progn (setf out "((:slot :other :id \"g1\"))")
                    (failure :list-generations '(:slot :lisp-de) "Invalid"))
             (progn (setf out "NIL" truncated t)
                    (failure :list-faults nil "Truncated"))
             (progn (setf truncated nil code 1 err "Supervisor unavailable")
                    (failure :list-faults nil "Supervisor unavailable")))))))

(defun service-manager-unit-tests ()
  (check-lilac-cli-fallback)
  ;; 1. Exported docstrings audit (zero missing!)
  (let ((missing (wb:audit-exported-docstrings '(:generix.service-manager))))
    (check "All exported symbols in GENERIX.SERVICE-MANAGER carry docstrings"
      (null missing)))

  ;; 2. Unit-name validation & power-action allowlist
  (check "safe-service-name-p accepts valid systemd/lilac-init names and rejects injection payloads"
    (and (sm:safe-service-name-p "pipewire.service")
         (sm:safe-service-name-p "syncthing@swatson.service")
         (sm:safe-service-name-p "dbus-broker")
         (sm:safe-service-name-p "foo:bar_1.2")
         (not (sm:safe-service-name-p ""))
         (not (sm:safe-service-name-p "-root"))
         (not (sm:safe-service-name-p "--force"))
         (not (sm:safe-service-name-p "foo;rm -rf /"))
         (not (sm:safe-service-name-p "foo$(id)"))
         (not (sm:safe-service-name-p "../etc/passwd"))
         (not (sm:safe-service-name-p "a b"))))

  (check "validate-power-action allowlists only :suspend :hibernate :reboot :poweroff :lock"
    (and (every (lambda (a) (eq a (sm:validate-power-action a)))
                '(:suspend :hibernate :reboot :poweroff :lock))
         (handler-case (progn (sm:validate-power-action :rm-rf) nil)
           (error () t))))

  ;; 3. systemd output parsers
  (let* ((uf-text (format nil "pipewire.service          enabled         enabled~%syncthing.service         disabled        disabled~%sshd.service              enabled-runtime disabled~%"))
         (uf-map (sm:parse-systemctl-list-unit-files uf-text))
         (units-text (format nil "pipewire.service      loaded active   running PipeWire Multimedia Service~%● syncthing.service   loaded failed   failed  Syncthing File Sync~%sshd.service          loaded inactive dead    OpenSSH Server~%"))
         (svcs (sm:parse-systemctl-list-units units-text :backend-kind :systemd-user :unit-file-states uf-map))
         (pw (find "pipewire.service" svcs :key #'sm:service-name :test #'string=))
         (st (find "syncthing.service" svcs :key #'sm:service-name :test #'string=))
         (sh (find "sshd.service" svcs :key #'sm:service-name :test #'string=)))
    (check "parse-systemctl-list-units & list-unit-files parse states, enabled flags, core-p, and descriptions"
      (and (= 3 (length svcs))
           pw (eq :running (sm:service-state pw)) (sm:service-enabled-p pw) (sm:service-core-p pw)
           (string= "pipewire" (sm:service-display-name pw))
           st (eq :failed (sm:service-state st)) (not (sm:service-enabled-p st)) (sm:service-core-p st)
           sh (eq :stopped (sm:service-state sh)) (sm:service-enabled-p sh) (not (sm:service-core-p sh)))))

  (let* ((jtext (format nil "-- Boot abc123 --~%2026-12-16T01:40:01+0000 host pipewire[612]: Quantum set to 256~%2026-12-16T01:40:02+0000 host syncthing[901]: ERROR: database lock failed~%2026-12-16T01:40:03+0000 host syncthing[901]: WARN retrying lock~%"))
         (lines (sm:parse-journalctl-lines jtext)))
    (check "parse-journalctl-lines parses short-iso timestamps, subsystems, messages, and severity levels"
      (and (= 3 (length lines))
           (string= "pipewire" (sm:log-line-subsystem (first lines)))
           (eq :info (sm:log-line-level (first lines)))
           (eq :error (sm:log-line-level (second lines)))
           (eq :warn (sm:log-line-level (third lines)))
           (search "database lock failed" (sm:log-line-message (second lines))))))

  ;; 4. systemd-backend command-runner integration (zero real host effects!)
  (let* ((calls nil)
         (sb (make-instance 'sm:systemd-backend
               :scope :user
               :command-runner (lambda (argv &key timeout)
                                 (declare (ignore timeout))
                                 (push argv calls)
                                 (cond
                                   ((member "is-system-running" argv :test #'string=)
                                    (values (format nil "degraded~%") "" 1))
                                   ((member "list-unit-files" argv :test #'string=)
                                    (values (format nil "syncthing.service enabled enabled~%") "" 0))
                                   ((member "list-units" argv :test #'string=)
                                    (values (format nil "syncthing.service loaded failed failed Syncthing Sync~%") "" 0))
                                   (t (values "" "" 0)))))))
    (let* ((ping (sm:svc-ping sb))
           (faults (sm:svc-list-faults sb)))
      (multiple-value-bind (ok _msg) (sm:svc-invoke-restart sb "syncthing.service" :retry-service)
        (declare (ignore _msg))
        (multiple-value-bind (pok _pmsg) (sm:svc-system-power sb :suspend)
          (declare (ignore _pmsg))
          (check "systemd-backend builds strict arg vectors, maps failed units to faults, and dispatches restart/loginctl"
            (and (getf ping :online-p)
                 (= 1 (length faults))
                 (eq :systemd-unit-failed (sm:fault-condition-type (first faults)))
                 ok pok
                 (find '("systemctl" "--user" "restart" "syncthing.service") calls :test #'equal)
                 (find '("loginctl" "suspend") calls :test #'equal)))))))

  ;; 5. Real AF_UNIX loopback socket test for lilac-init-backend (cl-init v0 protocol!)
  (let* ((sock-path (format nil "/tmp/generix-cl-init-test-~D.sock" (sb-posix:getpid)))
         (srv (start-loopback-cl-init-server sock-path)))
    (unwind-protect
         (let* ((detected (sm:detect-service-backend :socket-path sock-path))
                (b (make-instance 'sm:lilac-init-backend :socket-path sock-path :use-cli-fallback-p nil))
                (ping (sm:svc-ping b))
                (svcs (sm:svc-list-services b))
                (faults-before (sm:svc-list-faults b))
                (gens-before (sm:svc-list-generations b))
                (logs (sm:svc-read-logs b "syncthing" :limit 20)))
           (check "detect-service-backend auto-selects lilac-init-backend when Unix control socket is live"
             (and (typep detected 'sm:lilac-init-backend)
                  (eq :lilac-init (sm:svc-backend-kind detected))))
           (check "lilac-init-backend speaks real AF_UNIX cl-init v0 :ping, :list-services, :list-faults, :list-generations, :recent-logs"
             (and (getf ping :online-p)
                  (eql 1 (getf ping :pid))
                  (eql 0 (getf ping :version))
                  (= 3 (length svcs))
                  (let ((ld (find "lisp-de" svcs :key #'sm:service-name :test #'string=)))
                    (and ld (eq :running (sm:service-state ld)) (= 508 (sm:service-pid ld))
                         (= 134217728 (sm:service-memory-bytes ld))))
                  (= 1 (length faults-before))
                  (= 7 (sm:fault-id (first faults-before)))
                  (= 2 (length gens-before))
                  (plusp (length logs))))
           (let ((*session-power-backend-fn* nil) (seen nil))
             (check "lilac-init sleep fails closed without a bridge"
               (and (not (sm:svc-system-power b :suspend)) (not (sm:svc-system-power b :hibernate))))
             (setf *session-power-backend-fn* (lambda (action) (push action seen) t))
             (check "Service Manager sends both sleep actions only to the session bridge"
               (and (sm:svc-system-power b :suspend) (sm:svc-system-power b :hibernate)
                    (equal seen '(:hibernate :suspend)) (null (funcall (getf srv :power-log))))))
           ;; Start/Stop/Restart + Invoke-Restart + Rollback/Confirm + System-Power
           (let ((ok-start (sm:svc-start b "syncthing"))
                 (ok-rst (sm:svc-invoke-restart b 7 :retry-service))
                 (ok-rb (sm:svc-rollback-generation b :lisp-de))
                 (ok-cf (sm:svc-confirm-generation b :lisp-de))
                 (ok-pw (sm:svc-system-power b :reboot)))
             (check "lilac-init-backend mutating v0 RPCs (:start-service, :invoke-restart, :rollback, :confirm, :system-power) succeed over AF_UNIX"
               (and ok-start ok-rst ok-rb ok-cf ok-pw
                    (null (sm:svc-list-faults b))
                    (equal '(:reboot) (funcall (getf srv :power-log))))))
           ;; Reader hardening: #.(...) payload must be rejected cleanly without executing!
           (funcall (getf srv :poison-next))
           (multiple-value-bind (ok-poison _res err-poison) (sm:lilac-init-rpc b :ping nil)
             (declare (ignore _res))
             (check "lilac-init-backend rejects '#' reader dispatch payloads safely with *read-eval* NIL"
               (and (not ok-poison) (stringp err-poison)))))
      (funcall (getf srv :stop))))

  ;; 6. Mock backend (:lilac-init & :systemd), Presentations, Agent serialization, Icon & Menu
  (let* ((ml (make-instance 'sm:mock-service-backend :mode :lilac-init))
         (ms (make-instance 'sm:mock-service-backend :mode :systemd))
         (svc (first (sm:svc-list-services ml)))
         (flt (first (sm:svc-list-faults ml)))
         (gen (first (sm:svc-list-generations ml)))
         (logl (first (sm:svc-read-logs ml "lisp-de")))
         (p-svc (ag:serialize-for-agent svc))
         (p-flt (ag:serialize-for-agent flt))
         (p-gen (ag:serialize-for-agent gen)))
    (check "mock-service-backend supports both :lilac-init and :systemd modes cleanly"
      (and (>= (length (sm:svc-list-services ml)) 10)
           (= 1 (length (sm:svc-list-faults ml)))
           (= 3 (length (sm:svc-list-generations ml)))
           (null (sm:svc-list-generations ms))
           (string= "Mock (systemd)" (sm:svc-backend-label ms))))
    (check "Presentations (managed-service, service-fault-record, system-generation, service-log-line) & serialize-for-agent work"
      (and (find-presentation-type 'sm:managed-service)
           (find-presentation-type 'sm:service-fault-record)
           (find-presentation-type 'sm:system-generation)
           (find-presentation-type 'sm:service-log-line)
           (eq 'sm:managed-service (present-object svc))
           (eq 'sm:service-fault-record (present-object flt))
           (eq 'sm:system-generation (present-object gen))
           (eq 'sm:service-log-line (present-object logl))
           (typep p-svc 'ag:agent-context-packet)
           (typep p-flt 'ag:agent-context-packet)
           (typep p-gen 'ag:agent-context-packet)
           (search "dbus-broker" (ag:packet-markdown p-svc))
           (search "syncthing" (ag:packet-markdown p-flt))
           (search "gen-2026-12-16-03" (ag:packet-markdown p-gen)))))

  (let ((ic1 (icons:find-icon :service-manager))
        (ic2 (icons:find-icon :services))
        (menu-item (dm:find-desktop-menu-item :service-manager)))
    (check "Chroma Lithograph :service-manager / :services icon loads at 32x32 and Desktop Menu registers OPEN-SERVICE-MANAGER"
      (and ic1 ic2
           (= 32 (icons:icon-width ic1) (icons:icon-height ic1))
           (= 32 (icons:icon-width ic2) (icons:icon-height ic2))
           menu-item
           (string-equal "OPEN-SERVICE-MANAGER" (dm:desktop-menu-item-command menu-item))))))

;;; ---------------------------------------------------------------------------
;;; 3. Headless wlroots Compositor UI, Keybinds, Power Guard, Screenshot & 0 B Gate
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun check-epoch-links (s win app mock)
  ;; The selected fault and the service behind it on the other tab differ.
  (let* ((root (ui-app-root app))
         (local (ui-find-node root :svc-epoch))
         (os (ui-find-node root :svc-epoch-os))
         (fault (sm:svc-app-selected-fault app))
         (service (sm:svc-app-selected-service app)))
    (check "Only services and faults are local pages. Both Epoch links explain console approval"
      (and (= 2 (length (ui-children (ui-find-node root :svc-deck))))
           (every (lambda (btn) (search "Ctrl+Alt+F12" (getf (ui-tooltip btn) :body)))
                  (list local os))))
    (ui-handle-key local 0 #xff0d 0 1)
    (let* ((window ep::*epoch-window*) (epoch (native-window-app window)))
      (loop repeat 200 do (pump s 2) until (not (ep::loading epoch)))
      (check "Generations opens the fault's service on the same provider without authorizing a change"
        (and (eq :local (ep:epoch-view epoch)) (eq mock (ep::provider epoch))
             (string= "syncthing" (ep::service-context epoch))
             (not (string= (sm:service-name service) (ep::service-context epoch)))
             (null (ep::loading epoch)) (null (ep::pending-plan epoch))))
      (ui-handle-key os 0 #xff0d 0 1)
      (check "OS & Btrfs reuses Epoch without a service selection or unavailable snapshot actions"
        (and (eq window ep::*epoch-window*) (eq :os (ep:epoch-view epoch))
             (null (ep::service-context epoch)) (null (ep::selection epoch))
             (null (ui-find-node (ui-app-root epoch) :os-create))
             (eq :faults (sm:svc-app-tab app)) (eq fault (sm:svc-app-selected-fault app))
             (eq service (sm:svc-app-selected-service app))))
      (sm:svc-app-select-tab app :services)
      (let ((desktop (find "lisp-de" (sm:svc-app-services app) :key #'sm:service-name :test #'string=)))
        (sm:svc-app-select-service app desktop)
        (check "The legacy :generations selector still opens the matching Local slot"
          (and (eq window (sm:svc-app-select-tab app :generations))
               (eq :services (sm:svc-app-tab app)) (eq :local (ep:epoch-view epoch))
               (equal '(:slot (:lisp-de "gen-2026-12-16-03")) (ep::selection epoch))))
        (app-handle-key app win (session-engine s) 0 #x34 0 1)
        (check "Key 4 opens OS recovery and leaves the selected service and its logs in place"
          (and (eq :os (ep:epoch-view epoch)) (eq window ep::*epoch-window*)
               (null (ep::service-context epoch)) (null (ep::pending-plan epoch))
               (eq :services (sm:svc-app-tab app)) (eq desktop (sm:svc-app-selected-service app))
               (sm:svc-app-logs app) (null (sm:mock-power-history mock)))))
      (invoke-command 'close-window (window-entry window))
      (pump s 3))
    (sm:svc-app-select-tab app :faults)))

(defun check-backend-denial (s app mock)
  ;; Exercise the actual async completion path with a process-free systemd runner.
  (let* ((denial "Interactive authentication required.")
         (calls nil)
         (backend (make-instance 'sm:systemd-backend :scope :system
                    :command-runner
                    (lambda (argv &key timeout)
                      (declare (ignore timeout))
                      (cond ((member "list-units" argv :test #'equal)
                             (values "pipewire.service loaded active running PipeWire" "" 0))
                            ((member "is-system-running" argv :test #'equal) (values "running" "" 0))
                            ((or (member "list-unit-files" argv :test #'equal)
                                 (equal "journalctl" (first argv))) (values "" "" 0))
                            (t (push argv calls) (values "" denial 1))))))
         (status (ui-find-node (ui-app-root app) :svc-footer-status)))
    (sm:svc-app-arm-power-action app :reboot)
    (sm:svc-app-switch-backend app :systemd-system :backend backend)
    (check "Changing provider clears pending power, service, logs and fault context before refresh"
      (and (null (sm:svc-app-pending-power-action app)) (null (sm:svc-app-selected-service app))
           (null (sm:svc-app-logs app)) (null (sm:svc-app-selected-fault app))
           (not (sm:svc-app-service-action app :restart))))
    (loop repeat 200 do (pump s 2) until (sm:svc-app-selected-service app))
    (sm:svc-app-service-action app :restart)
    (loop repeat 200 do (pump s 2) until (ui-tooltip status))
    (check "A denied restart reports the backend explanation without a privileged retry"
      (and (equal calls '(("systemctl" "restart" "pipewire.service")))
           (eq :err (label-color-role status)) (equal denial (ui-label-text status))
           (equal denial (ui-tooltip status))))
    (sm:svc-app-arm-power-action app :suspend)
    (check "Confirming power expresses intent only. A denied request stays disarmed"
      (and (not (sm:svc-app-confirm-power-action app))
           (not (sm:svc-app-confirm-power-action app))
           (null (sm:svc-app-pending-power-action app)) (equal denial (ui-tooltip status))
           (equal calls '(("loginctl" "suspend") ("systemctl" "restart" "pipewire.service")))))
    (sm:svc-app-switch-backend app :mock :backend mock)
    (let ((fresh (ui-label-text status)))
      (async:channel-post (sm::%svc-inbox app) (list :action-done backend nil denial))
      (pump s 2)
      (check "The previous provider's denial clears and a late reply cannot restore it"
        (and (null (ui-tooltip status)) (eq :well (label-color-role status))
             (equal fresh (ui-label-text status)))))))

(defun compositor-tests (s)
  (let* ((eng (session-engine s))
         (mock (make-instance 'sm:mock-service-backend :mode :lilac-init))
         (win (sm:open-service-manager :backend mock :backend-choice :mock))
         (app (and win (native-window-app win))))
    (pump s 6)
    (check "Service Manager window opens live with Core Desktop services, failed syncthing, logs, fault and Epoch handoff"
      (and win (native-window-live-p win)
           (typep app 'sm:service-manager-app)
           (eq :services (sm:svc-app-tab app))
           (eq :core (sm:svc-app-filter app))
           (every #'sm:service-core-p (sm:svc-app-filtered-services app))
           (find "syncthing" (sm:svc-app-filtered-services app) :key #'sm:service-name :test #'string=)
           (not (find "sshd" (sm:svc-app-filtered-services app) :key #'sm:service-name :test #'string=))
           (= 1 (length (sm:svc-app-faults app)))
           (ui-find-node (ui-app-root app) :svc-epoch)))

    ;; Select lisp-de (or syncthing) for rich demo screenshot with logs
    (let ((st (find "syncthing" (sm:svc-app-filtered-services app) :key #'sm:service-name :test #'string=)))
      (when st (sm:svc-app-select-service app st)))
    (pump s 4)
    (when (uiop:getenvp "GENERIX_SERVICE_MANAGER_CAPTURE")
      (capture s "build/service-manager-demo.png"))

    ;; Filter chips: All includes sshd, Failed shows only syncthing
    (sm:svc-app-select-filter app :all)
    (pump s 2)
    (let ((has-sshd (not (null (find "sshd" (sm:svc-app-filtered-services app) :key #'sm:service-name :test #'string=)))))
      (sm:svc-app-select-filter app :failed)
      (pump s 2)
      (check "Filter chips (:all / :failed / :core) filter services accurately"
        (and has-sshd
             (= 1 (length (sm:svc-app-filtered-services app)))
             (string= "syncthing" (sm:service-name (first (sm:svc-app-filtered-services app)))))))

    ;; Live '/' search & Escape
    (sm:svc-app-select-filter app :all)
    (app-handle-key app win eng 0 #x2f 0 1) ; '/'
    (pump s 2)
    (check "Pressing '/' focuses search input"
      (eq (sm::%w-search-input app) (ui-focused-node (ui-app-root app))))
    (app-handle-key app win eng 0 #x33 0 1)
    (app-handle-key app win eng 0 #x34 0 1)
    (check "Typing 3 and 4 in search never launches Epoch"
      (and (string= "34" (ui-value (sm::%w-search-input app))) (null ep::*epoch-window*)))
    (setf (ui-value (sm::%w-search-input app)) "tailscaled")
    (app-handle-key app win eng 0 #xff1b 0 1) ; Escape
    (pump s 2)
    (check "Live search narrows to matching services and Escape returns focus to service list"
      (and (= 1 (length (sm:svc-app-filtered-services app)))
           (string= "tailscaled" (sm:service-name (first (sm:svc-app-filtered-services app))))
           (eq (sm::%w-svc-list app) (ui-focused-node (ui-app-root app)))))
    (setf (ui-value (sm::%w-search-input app)) "")
    (sm:svc-app-select-filter app :core)

    ;; Service Start / Stop / Restart / Disable / Enable on pipewire
    (let ((pw (find "pipewire" (sm:svc-app-filtered-services app) :key #'sm:service-name :test #'string=)))
      (sm:svc-app-select-service app pw)
      (sm:svc-app-service-action app :stop)
      (let ((stopped-p (eq :stopped (sm:service-state (sm:svc-app-selected-service app)))))
        (sm:svc-app-service-action app :start)
        (let ((started-p (eq :running (sm:service-state (sm:svc-app-selected-service app)))))
          (sm:svc-app-service-action app :restart)
          (sm:svc-app-service-action app :toggle-enable)
          (let ((disabled-p (not (sm:service-enabled-p (sm:svc-app-selected-service app)))))
            (sm:svc-app-service-action app :toggle-enable)
            (check "Service Stop, Start, Restart, Disable, and Enable update live state cleanly"
              (and stopped-p started-p disabled-p
                   (sm:service-enabled-p (sm:svc-app-selected-service app))))))))

    ;; Tab 2: Faults & Restarts -> invoke :retry-service clears fault and starts syncthing
    (app-handle-key app win eng 0 #x32 0 1) ; '2'
    (pump s 2)
    (check "Key '2' switches to Faults & Restarts tab with pending syncthing fault"
      (and (eq :faults (sm:svc-app-tab app))
           (= 1 (length (sm:svc-app-faults app)))))
    (check-epoch-links s win app mock)
    ;; Compare two resolutions of the same mock fault, keeping the original for Retry.
    (sm:svc-app-switch-backend app :mock :backend (make-instance 'sm:mock-service-backend :mode :lilac-init))
    (sm:svc-app-invoke-fault-restart app :mark-failed)
    (pump s 2)
    (check "Mark Failed empties the pending queue while the service remains failed"
      (and (null (sm:svc-app-faults app))
           (string= "No pending faults reported" (ui-label-text (sm::%w-fault-summary app)))
           (eq :failed (sm:service-state
                        (find "syncthing" (sm:svc-app-services app) :key #'sm:service-name :test #'string=)))
           (search "1 FAIL" (ui-badge-caption (sm::%w-status-pill app)))))
    (sm:svc-app-switch-backend app :mock :backend mock)
    (sm:svc-app-invoke-fault-restart app :retry-service)
    (pump s 2)
    (let ((st-now (find "syncthing" (sm:svc-app-services app) :key #'sm:service-name :test #'string=)))
      (check "Invoking :retry-service resolves pending fault and transitions syncthing to :running"
        (and (null (sm:svc-app-faults app))
             st-now (eq :running (sm:service-state st-now)))))

    ;; The old shortcut is a one-way handoff. The diagnostic context stays put.
    (let ((tab (sm:svc-app-tab app)))
      (app-handle-key app win eng 0 #x33 0 1)
      (let* ((ew ep::*epoch-window*) (ep (native-window-app ew)))
        (labels ((rows () (ep::data ep :slots))
                 (settle ()
                   (loop repeat 200 do (pump s 2)
                         until (not (or generix.world::*pending-job* (ep::loading ep) (ep::pending-local ep)))
                         finally (assert (null (ep::loading ep))))
                   (when (ep::problem-p ep) (error "~A" (ep::message ep))))
                 (action (op row)
                   (ep::slot-action ep row op)
                   (ep::accept-plan ep (ep::pending-plan ep))
                   (settle))
                 (third-gen () (ep::by-id "gen-2026-12-16-03" (rows))))
          (settle)
          (check "Key 3 opens the independent Epoch Local view with all three service generations"
            (and (eq tab (sm:svc-app-tab app)) (eq :local (ep:epoch-view ep)) (= 3 (length (rows)))
                 (null (ep::service-context ep))))
          (action :rollback (find-if (lambda (row) (getf row :active-p)) (rows)))
          (action :activate (third-gen))
          (check "Generation trial updates the selected supervisor slot" (getf (third-gen) :trial-p))
          (action :confirm (third-gen))
          (check "Confirm Healthy marks the trial as known good"
            (and (getf (third-gen) :active-p) (getf (third-gen) :known-good-p)
                 (not (getf (third-gen) :trial-p))))
          (invoke-command 'close-window (window-entry ew))
          (generix.notifications:dismiss-notification :all)
          (pump s 3))))

    ;; 2-Step Safe Power Confirmation Guard (NEVER invokes real reboot!)
    (sm:svc-app-arm-power-action app :reboot)
    (pump s 2)
    (let ((armed-p (and (eq :reboot (sm:svc-app-pending-power-action app))
                        (ui-visible-p (sm::%w-power-banner app))
                        (null (sm:mock-power-history mock)))))
      ;; Cancel via Escape does NOT execute reboot
      (app-handle-key app win eng 0 #xff1b 0 1)
      (pump s 2)
      (let ((cancelled-p (and (null (sm:svc-app-pending-power-action app))
                              (not (ui-visible-p (sm::%w-power-banner app)))
                              (null (sm:mock-power-history mock)))))
        ;; Arm again & Confirm executes on mock backend only
        (sm:svc-app-arm-power-action app :reboot)
        (sm:svc-app-confirm-power-action app)
        (pump s 2)
        (check "2-step Power Confirmation arms banner without executing, Cancel/Esc aborts, Confirm dispatches safely"
          (and armed-p cancelled-p
               (null (sm:svc-app-pending-power-action app))
               (not (ui-visible-p (sm::%w-power-banner app)))
               (equal '(:reboot) (sm:mock-power-history mock))))))

    ;; Tab 1 + Inspect ('i') + Send to Agent ('a') + Async mailbox drain
    (app-handle-key app win eng 0 #x31 0 1) ; '1'
    (pump s 2)
    (let ((history-before (length (ag:list-dispatch-history))))
      (app-handle-key app win eng 0 #x61 0 1) ; 'a'
      (pump s 2)
      (check "Key 'a' dispatches MANAGED-SERVICE via present-to-agent"
        (> (length (ag:list-dispatch-history)) history-before)))

    (app-handle-key app win eng 0 #x69 0 1) ; 'i'
    (pump s 4)
    (let* ((iw (session-inspector-win s))
           (iapp (and iw (native-window-live-p iw) (native-window-app iw))))
      (check "Key 'i' opens Object Inspector on selected MANAGED-SERVICE"
        (and iapp (typep (generix.apps:inspector-app-target iapp) 'sm:managed-service)))
      (when (and iw (native-window-live-p iw))
        (invoke-command 'close-window (window-entry iw))
        (pump s 4)))

    ;; Async mailbox drain test via poll-service-manager
    (let ((seq (incf (sm::%svc-refresh-seq app)))
          (ping (list :online-p t :kind :mock :pid 1 :version 0 :status-text "ASYNC OK"))
          (svcs (list (sm:make-managed-service :name "async-svc" :state :running :pid 4242 :core-p t
                                               :description "Delivered via async mailbox"))))
      (async:channel-post (sm::%svc-inbox app) (list :snapshot seq ping svcs nil))
      (pump s 2)
      (check "Session poller poll-service-manager drains async worker mailbox on compositor thread"
        (and (= 1 (length (sm:svc-app-services app)))
             (string= "async-svc" (sm:service-name (first (sm:svc-app-services app)))))))

    (check-backend-denial s app mock)

    ;; Restore full mock services before 0 B idle allocation gate
    (sm:svc-app-refresh app)
    (pump s 4)

    ;; Strict 0 B idle allocation gate across 4,096 idle session-step calls
    (generix.notifications:dismiss-notification :all)
    (sb-ext:gc :full t)
    (pump s 12)
    (dotimes (i 60) (session-step s :timeout-ms 0))
    (let* ((root (ui-app-root app))
           (paints-before (ui-paint-count root))
           (bytes-before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (check "4096 idle session-step calls allocate 0 B with 0 repaints"
          (and (zerop bytes) (= paints-before (ui-paint-count root))))))))

(ensure-directories-exist "build/")
(with-checks ("Pluggable Service & System Manager (generix/service-manager)")
  (service-manager-unit-tests)
  (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
    (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect (compositor-tests s) (destroy-desktop-session s))))
(format t "~&Service Manager checks passed.~%")
