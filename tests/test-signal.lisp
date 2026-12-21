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
  (run-check "Decode RNode state and detect a cached path past its expiry"
    (let* ((s (g::decode-snapshot
               "{\"interfaces\":[{\"name\":\"radio\",\"type\":\"RNodeInterface\",\"status\":false,
                 \"rxb\":0,\"txb\":23,\"sf\":8}],\"paths\":[{\"interface\":\"radio\",\"hops\":1,
                 \"hash\":\"0123456789abcdef0123456789abcdef\",\"expires\":1234}]}"))
           (r (car (g::sample-routes s))) (p (g::route-port s r)))
      (and (g::expired-p s r) (not (g::port-online p)) (= 8 (g::port-sf p))
           (= 23 (g::port-tx p)) (g::radio-p p))))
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
      (null (g::route-port b r)))))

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
  (loop repeat 100 while (g::pending app) do (pump session 1 10))
  (pump session 4)
  (assert (null (g::pending app))))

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
             (run-check "Offline starts without simulated readings"
               (and (g::problem app) (not (g::latest app)) (not (ui-visible-p (node :panes)))))
             (when (> width 900) (save-screen session :offline))
             (click :toggle)
             (pump session 4)
             (run-check "Explicit simulation starts with a radio path"
               (and (eq :radio (g::scenario app)) (equal "rf" (g::selected app))
                    (= 1 (g::route-hops (ui-value (node :paths))))))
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
             (let ((g::*station-reader* (lambda () (g::example-sample :radio 1 (get-universal-time)))))
               (click :toggle) (await-result session app))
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
