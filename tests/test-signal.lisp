;;;; Offline fixtures. No station, radio or Python installation required.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.signal-tests
  (:use #:cl #:generix.ui #:generix.test-helpers)
  (:local-nicknames (#:g #:generix.signal) (#:s #:generix.session)
                    (#:w #:generix.windows) (#:theme #:generix.theme)))
(in-package #:generix.signal-tests)

(defun model-checks ()
  (run-check "Public API documentation"
    (null (generix.workbench:audit-exported-docstrings '(:generix.signal))))
  (run-check "Package logic is independent of station availability"
    (getf (g:signal-package-self-check) :ok))
  (run-check "Decode RNode state, RF health metrics and detect a cached path past its expiry"
    (multiple-value-bind (s err rf-alist)
        (g::decode-snapshot
         "{\"interfaces\":[{\"name\":\"radio\",\"type\":\"RNodeInterface\",\"status\":false,
           \"rxb\":0,\"txb\":23,\"sf\":9,\"bandwidth\":125000,\"txpower\":20,
           \"noise_floor\":-112,\"interference\":-71,\"airtime_short\":1.2,
           \"channel_load_short\":2.5,\"signal_quality\":98.0,\"cpu_temp\":55,\"battery_percent\":100}],
           \"paths\":[{\"interface\":\"radio\",\"hops\":1,
           \"hash\":\"0123456789abcdef0123456789abcdef\",\"expires\":1234}]}")
      (let* ((r (car (g::sample-routes s)))
             (p (g::route-port s r))
             (rf (cdr (assoc "radio" rf-alist :test #'equal))))
        (and (null err) (g::expired-p s r) (not (g::port-online p)) (= 9 (g::port-sf p))
             (= 23 (g::port-tx p)) (g::radio-p p)
             rf (= -112 (g::rf-metrics-noise-floor rf))
             (= -71 (g::rf-metrics-interference rf))
             (search "Noise -112 dBm" (g::rf-health-details rf))
             (equal "INTERF -71 dBm" (g::rf-interference-badge-text rf))))))
  (dolist (bad '("{}" "{\"interfaces\":[{}],\"paths\":[]}"
                 "{\"interfaces\":[],\"paths\":[],\"paths\":[]}"
                 "{\"interfaces\":[],\"paths\":[{\"hash\":\"bad\"}]}"))
    (run-check "Malformed readings cannot masquerade as quiet interfaces"
      (handler-case (progn (g::decode-snapshot bad) nil) (error () t))))
  (run-check "No shared instance has actionable recovery"
    (search "rnsd" (nth-value 1 (g::decode-snapshot "{\"error\":\"offline\"}"))))
  (let* ((now (get-universal-time)) (a (g::example-sample :radio 1 now))
         (b (g::example-sample :radio 2 now)) (r (second (g::sample-routes b))))
    (run-check "A reset breaks the series"
      (zerop (length (g::traffic-series "rf" (list a b)))))
    (run-check "Direction and order of a comparison"
      (equalp #(88) (g::traffic-series "rf" (list b a))))
    (run-check "Reused names cannot override different interface IDs"
      (setf (g::route-interface-id r) "replaced")
      (null (g::route-port b r))))
  (with-temp-dir (dir "signal-peers-" :in "build/")
    (let* ((path (merge-pathnames "peers.sexp" dir))
           (p1 (g::make-peer-bookmark :name "Home Shell"
                                      :hash "a772b7c74fc215b654cbb5e49906c1a6"
                                      :kind :rnsh
                                      :probe-hash "2e1d5aa1b7274d74d6111c7f6080dba3"))
           (p2 (g::make-peer-bookmark :name "Home Bridge"
                                      :hash "62f74f857d5c44f0abf99156322c867e"
                                      :kind :lxmf))
           (peers (g::upsert-signal-peer (g::upsert-signal-peer nil p1) p2)))
      (g::save-signal-peers peers path)
      (let ((loaded (g::load-signal-peers path)))
        (run-check "Saved peer bookmarks round-trip cleanly via pure-data s-exp"
          (and (= 2 (length loaded))
               (equal "Home Shell" (g::peer-display-name loaded "a772b7c74fc215b654cbb5e49906c1a6"))
               (equal "2e1d5aa1b7274d74d6111c7f6080dba3"
                      (g::peer-probe-target (g::find-peer loaded "a772b7c74fc215b654cbb5e49906c1a6") nil)))))))
  (run-check "CLI parsers decode rnpath, rnprobe, rnsh identity and cl-init status"
    (let ((rp (g::parse-rnpath-output "a772b7c74fc215b654cbb5e49906c1a6"
                "Path found, destination <a772b7c74fc215b654cbb5e49906c1a6> is 1 hop away on RNodeInterface[Heltec 7C64]" "" 0))
          (pr (g::parse-rnprobe-output "2e1d5aa1b7274d74d6111c7f6080dba3"
                "Valid reply from <2e1d5aa1b7274d74d6111c7f6080dba3>\nRound-trip time is 1.60s over 1 hop [RSSI -22 dBm] [SNR 11.5 dB]" "" 0))
          (id (g::extract-first-hash "Identity     : <c90a53376affbb781c382f51eb2401d0>"))
          (st (g::parse-rnsd-service-state "Service: rnsd\n  State:          running\n")))
      (and (g::action-report-ok rp) (search "1 hop" (g::action-report-detail rp))
           (g::action-report-ok pr) (search "1.60s" (g::action-report-detail pr))
           (equal id "c90a53376affbb781c382f51eb2401d0")
           (eq st :running))))
  (run-check "build-rnsh-argv targets bundled rnsh 1.6+ flags cleanly"
    (let ((argv (g::build-rnsh-argv "a772b7c74fc215b654cbb5e49906c1a6")))
      (and (member "--rnsconfig" argv :test #'equal)
           (member "--identity" argv :test #'equal)
           (equal "a772b7c74fc215b654cbb5e49906c1a6" (car (last argv)))))))

(defun package-check ()
  (with-temp-dir (dir "signal-pkg-" :in "build/")
    (let* ((src (truename "apps/signal/"))
           (pkg (merge-pathnames "package/" dir))
           (generix.packages:*package-worker-preload-system* "generix/base")
           (generix.packages:*package-fasl-cache-root* (merge-pathnames "cache/" dir)))
      (ensure-directories-exist pkg)
      (dolist (path (uiop:directory-files src))
        (uiop:copy-file path (merge-pathnames (file-namestring path) pkg)))
      (with-open-file (out (merge-pathnames "package.sexp" pkg) :direction :output)
        (write (list :format 1 :slot :pkg :id "signal" :version (g:signal-package-version)
                     :arch :any :generix-api 1 :systems '("generix-pkg-signal")
                     :entry-asd "generix-pkg-signal.asd" :reload-mode :hot
                     :check-fn "generix.signal:signal-package-self-check" :files nil)
               :stream out))
      (multiple-value-bind (ok state) (generix.packages:hot-load-live-package pkg :notify-p nil)
        (record-check "Signal precompiles and hot-loads through the Epoch worker" ok state)
        (when ok
          (run-check "Rollback restores bundled Signal"
            (generix.packages:rollback-live-package "signal" :target-dir :base :notify-p nil)))))))

(defun pump (session n &optional (ms 0))
  (dotimes (i n) (s:session-step session :timeout-ms ms)))

(defun await-result (session app)
  (loop repeat 120 while (or (g::pending app) (g::action-pending app)) do (pump session 1 10))
  (pump session 4)
  (assert (and (null (g::pending app)) (null (g::action-pending app)))))

(defun save-screen (session name)
  (s:session-sync-workspace session :force t)
  (pump session 6 8)
  (capture-session-png session (format nil "build/signal-~(~A~).png" name)))

(defun idle-check (session win)
  (let ((root (ui-app-root (w:native-window-app win))) (canvas (w:native-window-canvas win))
        (theme (theme:active-theme)) (saved (s::next-widget-poll session)))
    (unwind-protect
         (progn
           (setf (s::next-widget-poll session) most-positive-fixnum)
           (generix.notifications:dismiss-notification :all)
           (pump session 48)
           (sb-ext:gc :full t)
           (sb-impl::run-pending-finalizers)
           (dotimes (i 16) (ui-render root canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 60) (ui-render root canvas theme root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (record-check (format nil "60 warmed paints, ~D B" bytes) (zerop bytes))))
           (pump session 80)
           (let ((paints (ui-paint-count root)) (uploads (ui-upload-count root))
                 (before (settled-heap-bytes)))
             (pump session 4096)
             (let ((bytes (- (settled-heap-bytes) before)))
               (record-check (format nil "4096 idle steps, ~D B, no paints or uploads" bytes)
                             (and (zerop bytes) (= paints (ui-paint-count root))
                                  (= uploads (ui-upload-count root)))))))
      (setf (s::next-widget-poll session) saved))))

(defun screen-check (width)
  (let* ((generix.settings:*auto-save-config-p* nil)
         (launched-shell nil)
         (probed-hash nil)
         (requested-hash nil)
         (started-svc nil)
         (g::*service-available-p* (lambda () t))
         (g::*service-controller*
           (lambda (act)
             (setf started-svc act)
             (g::make-action-report :kind :service :target (string-downcase (symbol-name act))
                                    :ok t :summary "Started user rnsd radio service.")))
         (g::*route-requester*
           (lambda (h)
             (setf requested-hash h)
             (g::make-action-report :kind :find-route :target h :ok t
                                    :summary "Route found" :detail "1 hop via Heltec 7C64")))
         (g::*probe-runner*
           (lambda (h)
             (setf probed-hash h)
             (g::make-action-report :kind :probe :target h :ok t
                                    :summary "Probe reply received"
                                    :detail "Round-trip time is 1.60s over 1 hop [RSSI -22 dBm] [SNR 11.5 dB]")))
         (g::*identity-reader*
           (lambda ()
             (g::make-action-report :kind :identity :target "c90a53376affbb781c382f51eb2401d0" :ok t
                                    :summary "Local rnsh ID: c90a53376affbb781c382f51eb2401d0")))
         (g::*shell-launcher*
           (lambda (hash label argv)
             (setf launched-shell (list hash label argv))))
         (g::*station-reader* (lambda () (g::decode-snapshot "{\"error\":\"offline\"}")))
         (session (s:make-workspace-session :library "build/libhal_wlroots.so"
                    :headless-p t :nested-p nil :width width :height 800
                    :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* session))
    (unwind-protect
         (let* ((win (generix.protocol:invoke-command 'g:open-signal nil)) (app (w:native-window-app win)))
           (flet ((node (id) (g::node app id))
                  (click (id) (ui-handle-key (g::node app id) 0 #xff0d 0 1)))
             (theme:switch-theme :litho-stone)
             (await-result session app)
             (run-check "Offline starts without simulated readings and offers Start Radio"
               (and (g::problem app) (not (g::latest app))
                    (not (ui-visible-p (node :panes)))
                    (node :offline-start-radio)))
             (when (> width 900) (save-screen session :offline))
             (click :toggle)
             (pump session 4)
             (run-check "Explicit simulation starts with a radio path and disables active RF buttons"
               (and (eq :radio (g::scenario app)) (equal "rf" (g::selected app))
                    (= 1 (g::route-hops (ui-value (node :paths))))
                    (not (ui-enabled-p (node :find-route)))
                    (not (ui-enabled-p (node :open-shell)))))
             (if (< width 900)
                 (save-screen session :narrow)
                 (progn
                   (dolist (theme (theme:list-themes))
                     (theme:switch-theme (theme:theme-name theme))
                     (save-screen session (theme:theme-name theme)))
                   (theme:switch-theme :litho-stone)
                   (pump session 6)
                   (idle-check session win)))
             (g::change-source app :lan)
             (click :mark)
             (click :refresh)
             (run-check "LAN traffic stays separate after a baseline"
               (equal '("+0" "+187") (mapcar #'fifth (ui-rows (node :ports)))))
             (click :show-port)
             (run-check "Path opens the named LAN interface" (equal "lan" (g::selected app)))
             (click :watch)
             (setf (ui-value (node :search)) "9ED")
             (run-check "Filtering leaves the watch intact"
               (and (g::watch app) (= 1 (length (ui-rows (node :paths))))))
             (g::change-source app :quiet)
             (run-check "Quiet fixture does not retain a radio route or previous watch"
               (and (not (g::watch app)) (= 1 (length (g::sample-routes (g::latest app))))))
             ;; Switch to live local station and exercise easymode bookmarks, Find Route, Probe, Open Shell, My ID, and Radio Service
             (let ((g::*station-reader*
                     (lambda () (values (g::example-sample :radio 1 (get-universal-time))
                                        nil
                                        (g::example-rf-metrics :radio)))))
               (click :toggle) (await-result session app)
               (let ((shell-hash "a772b7c74fc215b654cbb5e49906c1a6")
                     (probe-hash "2e1d5aa1b7274d74d6111c7f6080dba3"))
                 ;; Type a raw 32-hex hash and save it as a named bookmark with a linked probe hash
                 (setf (ui-value (node :search)) shell-hash)
                 (g::update-paths app)
                 (click :edit-peer)
                 (setf (ui-value (node :peer-name)) "Home Bridge Shell"
                       (ui-value (node :peer-probe)) probe-hash)
                 (click :save-peer)
                 (run-check "Saving a peer bookmark displays it cleanly in Destinations"
                   (and (g::find-peer (g::peers app) shell-hash)
                        (equal "Home Bridge Shell" (g::peer-display-name (g::peers app) shell-hash))))
                 ;; Active Find Route
                 (click :find-route) (await-result session app)
                 (run-check "Find Route invokes rnpath for the selected hash and reports OK"
                   (and (equal requested-hash shell-hash)
                        (g::last-action app) (g::action-report-ok (g::last-action app))))
                 ;; Active Probe uses the peer's linked probe hash automatically
                 (click :probe-target) (await-result session app)
                 (run-check "Probe targets the bookmark's linked probe hash and reports RTT"
                   (and (equal probed-hash probe-hash)
                        (search "1.60s" (g::action-report-detail (g::last-action app)))))
                 ;; One-click Open Shell launches native terminal with exact rnsh argv
                 (click :open-shell)
                 (run-check "Open Shell invokes native terminal launcher with rnsh argv"
                   (and launched-shell
                        (equal (first launched-shell) shell-hash)
                        (equal (second launched-shell) "Home Bridge Shell")
                        (member "--rnsconfig" (third launched-shell) :test #'equal)))
                 ;; Local rnsh identity readout
                 (click :my-id) (await-result session app)
                 (run-check "My ID displays local rnsh identity hash"
                   (search "c90a53376affbb781c382f51eb2401d0"
                           (g::action-report-summary (g::last-action app))))
                 ;; Stop/Start radio service control
                 (click :radio-svc) (await-result session app)
                 (run-check "Radio service toggle invokes user cl-init rnsd control"
                   (eq started-svc :stop))
                 (when (> width 900)
                   (setf (ui-value (node :search)) "")
                   (g::update-paths app)
                   (save-screen session :easymode))
                 ;; Clean up test peer
                 (g::delete-peer-bookmark app shell-hash)))
             (let ((old (g::latest app)))
               (click :refresh) (await-result session app)
               (run-check "A failed refresh marks the previous sample stale"
                 (and (g::problem app) (eq old (g::latest app)) (not (ui-enabled-p (node :mark))))))
             (let ((old-mailbox (generix.async:make-async-channel)))
               (setf (g::pending app) old-mailbox)
               (click :toggle)
               (generix.async:channel-post old-mailbox '(:ok nil "late error"))
               (g::poll-signal session)
               (run-check "Late local result cannot overwrite simulated data"
                 (and (g::scenario app) (not (g::problem app)))))))
      (s:destroy-desktop-session session))))

(with-checks ("Signal")
  (model-checks)
  (package-check)
  (screen-check 1200)
  (screen-check 470))
