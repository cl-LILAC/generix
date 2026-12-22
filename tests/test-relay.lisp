(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/relay)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(defpackage #:generix.relay-tests
  (:use #:cl #:generix.test-helpers #:generix.ui #:generix.theme #:generix.windows
        #:generix.protocol #:generix.session #:generix.tier1 #:generix.relay.policy)
  (:local-nicknames (#:r #:generix.relay) (#:agent #:generix.agentic)))
(in-package #:generix.relay-tests)
(defun pump (s &optional (n 6)) (dotimes (i n) (session-step s :timeout-ms 0)))
(defun node (app key) (or (ui-find-node (ui-app-root app) key) (error "Missing ~S" key)))
(defun press (s app key)
  (let ((button (node app key)))
    (assert (ui-enabled-p button)) (generix.ui::activate button))
  (pump s))
(defun idle (s name)
  (generix.notifications:dismiss-notification :all)
  (pump s 256)
  (sb-ext:gc :full t)
  ;; Warm dispatch and any post-GC work before the strict idle sample.
  (pump s 4096)
  (let* ((eng (session-engine s)) (frame (engine-frame-count eng)) (before (settled-heap-bytes)))
    (pump s 4096)
    (let ((bytes (- (settled-heap-bytes) before)) (frames (- (engine-frame-count eng) frame)))
      (run-check (format nil "~A idle 4096 steps, ~D bytes and ~D frames" name bytes frames)
        (and (zerop bytes) (zerop frames))))))
(defun render-idle (app)
  (let* ((root (ui-app-root app)) (theme (active-theme))
         (canvas (generix.canvas:make-rgba-canvas (ui-w root) (ui-h root))))
    (unwind-protect
         (progn
           (dotimes (i 8) (ui-render root canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 48) (ui-render root canvas theme root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (run-check (format nil "48 steady renders, ~D bytes" bytes) (zerop bytes)))))
      (generix.canvas:destroy-rgba-canvas canvas))))

(defun test-desk ()
  ;; Keep unrelated asynchronous hardware probes out of the process-wide counter.
  (let* ((generix.front-panel:*front-panel-async-probes-p* nil)
         (s (make-workspace-session :headless-p t :nested-p nil :width 1160 :height 780
                                    :launch-inspector-p nil :launch-listener-p nil))
         (eng (session-engine s)))
    (unwind-protect
         (let* ((win (invoke-command 'r:open-relay nil)) (app (native-window-app win)))
           (switch-theme :litho-stone)
           (engine-set-floating eng (surface-entry-id (window-entry win)) t
                                :x 95 :y 50 :width 970 :height 630)
           (pump s)
           (capture-session-png s "build/relay-offline.png")
           (run-check "Offline start does not start discovery" (null (r::connection app)))
           (setf (ui-value (node app :address)) "forget")
           (press s app :connect)
           (run-check "Address input cannot perform offline revocation" (null (r::connection app)))
           (idle s "Offline")
           (press s app :demo)
           (run-check "All four demo items arrive, with no worker"
             (and (r::demo-p app) (= 4 (length (r::inbox app)))
                  (typep (r::selected app) 'r:phone-transfer)))
           (capture-session-png s "build/relay-stone.png")
           (idle s "Demo")
           (render-idle app)
           (dolist (item (cons (r::device app) (r::inbox app)))
             (let ((text (agent:render-packet (agent:serialize-for-agent item :detail-level :full))))
               (run-check (format nil "Opaque ~A" item)
                 (and (null (sb-mop:class-slots (class-of item)))
                      (not (some (lambda (secret) (search secret text))
                                 '("Maya" "trails.example" "Alpine" "coffee" "rain shell")))))))
           (press s app :save)
           (run-check "Demo save removes one item" (= 3 (length (r::inbox app))))
           (press s app (first (r::inbox app)))
           (press s app :act-0)
           (run-check "Notification action button sends action"
             (search "Mark as read" (r::status app)))
           (setf (ui-value (node app :reply-text)) "See you there")
           (press s app :reply)
           (run-check "Quick reply is consumed" (not (ui-find-node (ui-app-root app) :reply)))
           (press s app :mute)
           (press s app :permissions)
           (switch-theme :motif-broica) (pump s)
           (capture-session-png s "build/relay-motif.png")
           (press s app :clips)
           (run-check "Mute and revocation clear private items" (= (length (r::inbox app)) 1))
           (press s app :forward)
           (generix.notifications:push-notification :app-name "Relay" :summary "Loop" :body "Skip")
           (generix.notifications:push-notification :app-name "Passwords" :summary "Vault" :body "Skip")
           (generix.notifications:push-notification :app-name "side2" :summary "Agent asks" :body "Ready")
           (pump s)
           (run-check "Desktop forwarding sends SIDE2 alerts and skips Relay/Passwords"
             (and (some (lambda (h) (search "Agent asks" h)) (r::history app))
                  (notany (lambda (h) (or (search "Loop" h) (search "Vault" h))) (r::history app))))
           (generix.notifications:dismiss-notification :all)
           (press s app :resume)
           (r:send-to-phone nil)
           (setf (ui-value (node app :outgoing)) "https://example.org/share")
           (press s app :review)
           (run-check "Review is required" (and (r::pending app) (= 2 (length (r::history app)))))
           (press s app :confirm)
           (run-check "Confirmed send is counted once" (= 3 (length (r::history app))))
           (let ((old (r::connection app)))
             (invoke-command 'lock-session nil) (pump s)
             (run-check "Lock revokes capabilities and purges private state"
               (and (r::closed-p old) (null (r::connection app)) (null (r::draft app))
                    (null (r::history app)) (zerop (hash-table-count (r::payloads app)))))
             (idle s "Locked")))
      (destroy-desktop-session s))))

(defun test-background-and-rich-toasts ()
  (let* ((generix.front-panel:*front-panel-async-probes-p* nil)
         (s (make-workspace-session :headless-p t :nested-p nil :width 1160 :height 780
                                    :launch-inspector-p nil :launch-listener-p nil)))
    (unwind-protect
         (let* ((win (invoke-command 'r:open-relay nil))
                (app (native-window-app win))
                (b (make-instance 'r:kde-connect-backend)))
           (setf (r::connection app) b (r::state app) :connected
                 (r::session-ref app) s (r::grants app) '(:shares :alerts)
                 (r::battery-level app) 76 (r::charge app) "76%"
                 r::*active-app* app)
           (r::redraw app)
           ;; Default generic toast when :rich-toasts is off
           (generix.notifications:dismiss-notification :all)
           (r::event b "notification" "token" 10 "app" "Signal" "title" "Sam" "text" "On my way"
                     "silent" :false "reply" :false "dismiss" t "actions" #())
           (pump s)
           (let ((n (first (generix.notifications:list-notifications))))
             (run-check "Default phone notification uses generic toast"
               (and n (equal "Relay" (generix.notifications:notification-app-name n))
                    (equal "New phone item" (generix.notifications:notification-summary n)))))
           ;; Rich toast when :rich-toasts is enabled
           (generix.notifications:dismiss-notification :all)
           (push :rich-toasts (r::grants app))
           (r::event b "notification" "token" 11 "app" "Signal" "title" "Sam" "text" "At the door"
                     "silent" :false "reply" :false "dismiss" t "actions" #())
           (pump s)
           (let ((n (first (generix.notifications:list-notifications))))
             (run-check "Opt-in rich toast shows phone app and title"
               (and n (equal "Signal" (generix.notifications:notification-app-name n))
                    (equal "Sam" (generix.notifications:notification-summary n))
                    (equal "At the door" (generix.notifications:notification-body n)))))
           ;; Closing the window keeps the real connection parked in the bar
           (generix.windows:app-window-closing app win)
           (setf (session-native-windows s) (remove win (session-native-windows s)))
           (run-check "Closing window preserves live connection in bar widget"
             (and (eq app r::*active-app*) (null r::*window*) (not (r::closed-p b))
                  (equal "Phone 76% (2)" r::*bar-text*)))
           ;; Reopening reattaches to the exact live relay-app
           (let* ((win2 (invoke-command 'r:open-relay nil))
                  (app2 (native-window-app win2)))
             (run-check "Reopening Relay reattaches to parked live connection"
               (and (eq app app2) (= 2 (length (r::inbox app2)))))
             ;; Park again and verify screen lock still tears down background connection
             (generix.windows:app-window-closing app2 win2)
             (setf (session-native-windows s) (remove win2 (session-native-windows s)))
             (invoke-command 'lock-session nil)
             (pump s)
             (run-check "Lock tears down parked background connection and clears bar"
               (and (r::closed-p b) (null r::*active-app*) (equal "Relay" r::*bar-text*)
                    (null (r::inbox app2))))))
      (setf r::*active-app* nil r::*window* nil)
      (destroy-desktop-session s))))

(run-check "Only private IPv4 literals"
  (and (every #'private-address-p '("127.0.0.2" "100.72.3.4" "10.2.2.1" "172.16.0.31" "192.168.1.1"))
       (notany #'private-address-p '("example.org" "8.8.8.8" "10.2.2.255" "100.128.1.1" "172.32.1.2" "10.1..1"))))
(run-check "Drop ambiguous or private sources"
  (and (notany #'safe-name-p '(".env" "../x" "bad\\x" "bad*" "/tmp/foo"))
       (notany #'safe-url-p '("file:///etc" "https://user:pass@example.org" "javascript:alert(1)"))
       (null (r::share-source "clipboard"))))
(run-check "Browser presentations strip query, fragment and omit tab metadata"
  (let* ((url "https://example.org/trail?session=private#location")
         (tab (make-instance 'generix.firefox-bridge:firefox-tab :url url))
         (buffer (make-instance 'generix.nyxt-bridge:nyxt-buffer)))
    (setf (generix.nyxt-bridge:nyxt-url buffer) url)
    (every (lambda (o) (equal "https://example.org/trail" (r::field (r::share-source o) "text")))
           (list tab buffer))))
(run-check "File presentations carry an identity for the worker to recheck"
  (let ((source (r::share-source (generix.file-browser:intern-fs-entry "apps/relay/alpine.png"))))
    (and (integerp (r::field source "inode")) (equal "alpine.png" (r::field source "name")))))
(run-check "Desktop menu and bar catalog"
  (and (generix.desktop-menu:find-desktop-menu-item :relay) (generix.bar-widgets:find-bar-widget :relay)))
(let ((missing (generix.workbench:audit-exported-docstrings '(:generix.relay :generix.relay.policy))))
  (run-check (format nil "Public documentation ~S" missing) (null missing)))
(run-check "Tier 2 package self-check passes"
  (let ((res (r:relay-package-self-check)))
    (and (getf res :ok) (equal (r:relay-package-version) (getf res :version)))))
(let* ((r::*relay-shim-path* "/nonexistent/libgenerix_relay.so")
       (b (make-instance 'r:kde-connect-backend)))
  (r::run-worker b "127.0.0.2")
  (let* ((evs (generix.async:channel-drain (r::events b)))
         (notice (find "notice" evs :key (lambda (e) (r::field e "event")) :test #'equal))
         (exit (find "exit" evs :key (lambda (e) (r::field e "event")) :test #'equal)))
    (run-check "Missing Relay shim reports worker build error before exit"
      (and notice exit
           (search "Worker unavailable" (r::field notice "message"))))))
(test-desk)
(test-background-and-rich-toasts)
(finish-checks "Generix Relay")
