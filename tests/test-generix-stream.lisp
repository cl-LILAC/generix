;;;; tests/test-generix-stream.lisp — Milestone 1 End-to-End Verification for
;;;; generix-stream (GXBR v2 over QUIC + LZ4 + KMS Multi-Peer + Native Shadow-Realm)

(require :asdf)
(let ((root (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))
  (asdf:load-asd (merge-pathnames "generix.asd" root)))

(asdf:load-system "generix/core")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-stream
  (:use #:cl
        #:generix.hal
        #:generix.tier1
        #:generix.windows
        #:generix.session
        #:generix.stream
        #:generix.test-helpers))

(in-package #:generix.test-stream)

(defparameter *repo-root*
  (truename (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))

(defun run-shell-output (cmd)
  (let* ((proc (sb-ext:run-program "/bin/sh" (list "-c" cmd)
                                   :output :stream :error :output :wait nil))
         (out (with-output-to-string (s)
                (loop for line = (read-line (sb-ext:process-output proc) nil nil)
                      while line do (write-line line s)))))
    (sb-ext:process-wait proc)
    (values out (sb-ext:process-exit-code proc))))

(defun sample-session-rgb (session x y)
  (let* ((be (session-backend session))
         (eng (session-engine session)))
    (multiple-value-bind (rgba w h) (backend-capture-rgba be (engine-output-id eng))
      (when (and rgba (>= x 0) (< x w) (>= y 0) (< y h))
        (let ((off (* 4 (+ (* y w) x))))
          (values (aref rgba off) (aref rgba (+ off 1)) (aref rgba (+ off 2))))))))

(defun find-foreign-by-title-sub (eng sub)
  (let ((n (engine-surface-count eng)))
    (dotimes (i n nil)
      (let ((e (engine-surface-at eng i)))
        (when (and e
                   (surface-entry-active-p e)
                   (eq (surface-entry-kind e) :foreign)
                   (search sub (or (surface-entry-title e) "")))
          (return e))))))

(defun parse-gxquic-line (stream)
  (let ((line (read-line stream nil nil)))
    (when (and line (eql 0 (search "GXQUIC " line)))
      (let* ((rest1 (subseq line 7))
             (sp (position #\Space rest1)))
        (when sp
          (values (parse-integer rest1 :end sp)
                  (string-trim '(#\Space #\Return #\Newline) (subseq rest1 (1+ sp)))))))))

(defun stop-proc (proc &optional (sig 15))
  (when proc
    (ignore-errors
      (when (sb-ext:process-alive-p proc)
        (sb-ext:process-kill proc sig))
      (sb-ext:process-wait proc nil)
      (sb-ext:process-close proc))))

(defun run-all ()
  (with-checks ("Generix Stream Milestone 1 (KMS Multi-Peer + QUIC + LZ4 + Native Shadow-Realm)")
    (macrolet ((check (form fmt &rest args)
                 `(run-check (format nil ,fmt ,@args) ,form)))

      ;; 1. Zero Wayland / wlroots linkage in KMS + QUIC + GXBR client shims
      (dolist (so '("build/libhal_kms.so"
                    "build/libgenerix_quic.so"
                    "build/libgenerix_gxbr_client.so"))
        (multiple-value-bind (ldd-out rc)
            (run-shell-output (format nil "ldd ~A" (namestring (merge-pathnames so *repo-root*))))
          (check (and (zerop rc)
                      (not (search "libwayland" ldd-out))
                      (not (search "libwlroots" ldd-out)))
                 "~A links ZERO libwayland / libwlroots libraries" so)))

      ;; 2. Docstrings + QUIC ABI availability
      (dolist (sym '(generix-quic-available-p
                     start-native-window-stream
                     stop-native-window-stream
                     active-native-streams))
        (check (and (documentation sym 'function)
                    (plusp (length (documentation sym 'function))))
               "Exported symbol ~A carries a non-empty docstring" sym))
      (check (generix-quic-available-p)
             "build/libgenerix_quic.so loads cleanly and matches ABI v1")

      ;; 3. Foreign Wayland app (wl-bridge-client) over QUIC + --lz4 -> KMS multi-peer GXBR
      (let* ((stream-bin (namestring (merge-pathnames "build/generix-stream" *repo-root*)))
             (client-bin (namestring (merge-pathnames "build/wl-bridge-client" *repo-root*)))
             (session (make-workspace-session :backend :kms
                                              :nested-p nil :headless-p t
                                              :width 1280 :height 800
                                              :launch-listener-p nil
                                              :launch-inspector-p nil))
             (backend (session-backend session))
             (eng (session-engine session))
             (srv-proc nil)
             (cli-proc nil)
             (nat-srv nil)
             (nat-cli nil)
             (att-srv nil)
             (att-cli nil))
        (unwind-protect
             (let ((sock (backend-bridge-socket backend)))
               (check (plusp (length sock))
                      "Receiver KMS backend exposes multi-peer GXBR socket (~A)" sock)

               ;; Start local generix-wl-bridge as Peer #0 simultaneously!
               (start-wl-bridge :session session :xwayland-p nil)
               (dotimes (_ 15) (session-step session :timeout-ms 10))
               (check (wl-bridge-running-p session)
                      "Local generix-wl-bridge connected as Peer #0 alongside remote streams")

               ;; Start remote generix-stream server (--lz4) hosting wl-bridge-client
               (setf srv-proc
                     (sb-ext:run-program stream-bin
                                         (list "--serve" "--bind" "127.0.0.1" "--lz4" "--no-xwayland"
                                               "--" client-bin "Phase C Bridged Wayland Client")
                                         :output :stream :error nil :wait nil))
               (multiple-value-bind (qport qpin)
                   (parse-gxquic-line (sb-ext:process-output srv-proc))
                 (check (and qport (plusp qport) (= (length qpin) 64))
                        "generix-stream --serve emitted GXQUIC bootstrap (port=~S, pin-len=~D)"
                        qport (length (or qpin "")))

                 (setf cli-proc
                       (sb-ext:run-program stream-bin
                                           (list "--connect" (format nil "127.0.0.1:~D" qport)
                                                 "--pin" qpin
                                                 "--host-label" "z13-mock"
                                                 "--sink" "kms"
                                                 "--kms-socket" sock)
                                           :output nil :error nil :wait nil))

                 (let ((remote-entry nil))
                   (dotimes (_ 120)
                     (session-step session :timeout-ms 16)
                     (setf remote-entry (find-foreign-by-title-sub eng "Phase C Bridged"))
                     (when (and remote-entry (plusp (surface-entry-width remote-entry)))
                       (return)))
                   (check (not (null remote-entry))
                          "Remote Wayland app mapped over QUIC+--lz4 into Receiver KMS BSP")
                   (when remote-entry
                     (check (search "[z13-mock]" (surface-entry-title remote-entry))
                            "Remote window carries [z13-mock] host badge prefix (got ~S)"
                            (surface-entry-title remote-entry))

                     (let ((gold-seen nil) (cx 0) (cy 0))
                       (dotimes (_ 80)
                         (session-step session :timeout-ms 16)
                         (setf cx (round (+ (surface-entry-x remote-entry)
                                            (/ (surface-entry-width remote-entry) 2.0)))
                               cy (round (+ (surface-entry-y remote-entry)
                                            (/ (surface-entry-height remote-entry) 2.0))))
                         (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                           (when (and r (> r 190) (> g 140) (< b 120))
                             (setf gold-seen (list r g b))
                             (return))))
                       (check (not (null gold-seen))
                              "Streamed QUIC+--lz4 window rendered warm gold badge RGB=~S" gold-seen)
                       (capture-session-png session
                                            (namestring (merge-pathnames "build/generix-stream-kms-e2e.png"
                                                                         *repo-root*)))

                       ;; Click inside streamed window -> QUIC input -> remote repaints live emerald!
                       (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
                       (session-step session :timeout-ms 16)
                       (hal-inject-pointer-button backend 272 1 0)
                       (session-step session :timeout-ms 16)
                       (hal-inject-pointer-button backend 272 0 0)
                       (let ((emerald-seen nil))
                         (dotimes (_ 100)
                           (session-step session :timeout-ms 16)
                           (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                             (when (and r (< r 120) (> g 190) (> b 110))
                               (setf emerald-seen (list r g b))
                               (return))))
                         (check (not (null emerald-seen))
                                "Click forwarded over QUIC caused live emerald repaint RGB=~S"
                                emerald-seen)))

                     ;; Multi-peer fault isolation: SIGKILL remote client leaves local wl-bridge alive!
                     (stop-proc cli-proc 9)
                     (setf cli-proc nil)
                     (dotimes (_ 40)
                       (session-step session :timeout-ms 16)
                       (unless (find-foreign-by-title-sub eng "Phase C Bridged")
                         (return)))
                     (check (null (find-foreign-by-title-sub eng "Phase C Bridged"))
                            "SIGKILL on remote generix-stream cleanly unmapped remote surface")
                     (check (wl-bridge-running-p session)
                            "Local sibling generix-wl-bridge peer survived remote peer SIGKILL untouched"))))
               (stop-proc srv-proc 15)
               (setf srv-proc nil)

               ;; 4. Native Generix Shadow-Realm Streaming (Launch mode -> QUIC + --lz4 -> KMS GXBR)
               (setf nat-srv
                     (sb-ext:run-program stream-bin
                                         (list "--serve" "--bind" "127.0.0.1" "--lz4" "--generix")
                                         :output :stream :error nil :wait nil))
               (multiple-value-bind (qport qpin)
                   (parse-gxquic-line (sb-ext:process-output nat-srv))
                 (check (and qport (plusp qport) (= (length qpin) 64))
                        "Native Generix stream server emitted GXQUIC bootstrap (port=~S)" qport)
                 (let* ((rt (or (sb-ext:posix-getenv "XDG_RUNTIME_DIR") "/tmp"))
                        (srv-sock (format nil "~A/gx-stream-srv-~D.sock"
                                          rt (sb-ext:process-pid nat-srv))))
                   (setf nat-cli
                         (sb-ext:run-program stream-bin
                                             (list "--connect" (format nil "127.0.0.1:~D" qport)
                                                   "--pin" qpin
                                                   "--host-label" "z13-native"
                                                   "--sink" "kms"
                                                   "--kms-socket" sock)
                                             :output nil :error nil :wait nil))
                   (dotimes (_ 40)
                     (when (probe-file srv-sock) (return))
                     (sleep 0.02))
                   (let ((sid (start-native-window-stream "listener" srv-sock
                                                          :attach-p nil
                                                          :session session
                                                          :host-label "z13-native")))
                     (check (and (integerp sid) (plusp sid))
                            "start-native-window-stream launched Listener into Shadow Realm (id=~S)" sid)
                     (let* ((st (first (active-native-streams)))
                            (tx-win (generix.stream::native-window-stream-win st))
                            (tx-entry (window-entry tx-win)))
                       (check (null (surface-entry-activity tx-entry))
                              "Streamed native window is parked in Sender Shadow Realm (activity=~S)"
                              (surface-entry-activity tx-entry)))

                     (let ((rx-entry nil))
                       (dotimes (_ 120)
                         (session-step session :timeout-ms 16)
                         (setf rx-entry (find-foreign-by-title-sub eng "[z13-native]"))
                         (when (and rx-entry (plusp (surface-entry-width rx-entry)))
                           (return)))
                       (check (not (null rx-entry))
                              "Native Generix Listener streamed over QUIC+--lz4 into Receiver KMS!")
                       (when rx-entry
                         (dotimes (_ 20) (session-step session :timeout-ms 16))
                         (capture-session-png
                          session
                          (namestring (merge-pathnames "build/generix-stream-native-e2e.png"
                                                       *repo-root*)))

                         ;; Strict 0 B steady-state idle gate across 4,096 steps WITH live native stream!
                         (generix.motion:motion-clear-all)
                         (generix.notifications:dismiss-notification :all)
                         (setf (generix.session::next-widget-poll session) most-positive-fixnum)
                         (loop repeat 80
                               while (engine-window-springs-active-p eng)
                               do (session-step session :timeout-ms 8))
                         (dotimes (_ 16) (session-step session :timeout-ms 0))
                         (sb-ext:gc :full t)
                         (let ((fp (session-front-panel session)))
                           (when fp
                             (setf (generix.front-panel::lambda-pulse-until fp) 0)
                             (generix.front-panel::update-lambda-led fp)))
                         (dotimes (_ 2) (session-step session :timeout-ms 0))
                         (let* ((b0 (sb-ext:get-bytes-consed))
                                (c0 (backend-commit-count backend)))
                           (dotimes (_ 4096)
                             (session-step session :timeout-ms 0))
                           (let ((consed (- (sb-ext:get-bytes-consed) b0))
                                 (commits (- (backend-commit-count backend) c0)))
                             (check (zerop consed)
                                    "Strict 0 B idle gate across 4,096 steps WITH live native stream (consed=~D B)"
                                    consed)
                             (check (zerop commits)
                                    "Zero redundant frame commits while idle with live native stream (commits=~D)"
                                    commits)))

                         ;; Explicit close on Receiver cleanly tears down launched native window!
                         (backend-close-surface backend (surface-entry-id rx-entry))
                         (dotimes (_ 60)
                           (session-step session :timeout-ms 16)
                           (when (null (active-native-streams)) (return)))
                         (check (null (active-native-streams))
                                "Receiver SURFACE_CLOSE cleanly closed owned native window")))))
               (stop-proc nat-cli 15)
               (stop-proc nat-srv 15)
               (setf nat-cli nil nat-srv nil)

               ;; 5. Attach mode: attaches existing native window, parks it, and restores on close!
               (let* ((existing-win (launch-application 'generix.apps:presentation-listener eng))
                      (existing-entry (window-entry existing-win))
                      (orig-act (surface-entry-activity existing-entry)))
                 (dotimes (_ 10) (session-step session :timeout-ms 10))
                 (setf att-srv
                       (sb-ext:run-program stream-bin
                                           (list "--serve" "--bind" "127.0.0.1" "--lz4" "--generix")
                                           :output :stream :error nil :wait nil))
                 (multiple-value-bind (qport qpin)
                     (parse-gxquic-line (sb-ext:process-output att-srv))
                   (let* ((rt (or (sb-ext:posix-getenv "XDG_RUNTIME_DIR") "/tmp"))
                          (srv-sock (format nil "~A/gx-stream-srv-~D.sock"
                                            rt (sb-ext:process-pid att-srv))))
                     (setf att-cli
                           (sb-ext:run-program stream-bin
                                               (list "--connect" (format nil "127.0.0.1:~D" qport)
                                                     "--pin" qpin
                                                     "--host-label" "z13-attach"
                                                     "--sink" "kms"
                                                     "--kms-socket" sock)
                                               :output nil :error nil :wait nil))
                     (dotimes (_ 40)
                       (when (probe-file srv-sock) (return))
                       (sleep 0.02))
                     (start-native-window-stream "Listener" srv-sock
                                                 :attach-p t
                                                 :session session
                                                 :host-label "z13-attach")
                     (check (null (surface-entry-activity existing-entry))
                            "Attach mode parked existing window in Shadow Realm while streaming")
                     (let ((rx-entry nil))
                       (dotimes (_ 100)
                         (session-step session :timeout-ms 16)
                         (setf rx-entry (find-foreign-by-title-sub eng "[z13-attach]"))
                         (when (and rx-entry (plusp (surface-entry-width rx-entry)))
                           (return)))
                       (check (not (null rx-entry))
                              "Attached native window streamed cleanly over QUIC+--lz4")
                       (when rx-entry
                         (backend-close-surface backend (surface-entry-id rx-entry))
                         (dotimes (_ 60)
                           (session-step session :timeout-ms 16)
                           (when (null (active-native-streams)) (return)))
                         (check (and (native-window-live-p existing-win)
                                     (eql (surface-entry-activity existing-entry) orig-act))
                                "Closing attached stream restored existing window out of Shadow Realm (act=~S)"
                                (surface-entry-activity existing-entry))))))))
          (stop-proc att-cli 15)
          (stop-proc att-srv 15)
          (stop-proc nat-cli 15)
          (stop-proc nat-srv 15)
          (stop-proc cli-proc 15)
          (stop-proc srv-proc 15)
          (ignore-errors (stop-native-window-stream :all))
          (ignore-errors (stop-wl-bridge session))
          (ignore-errors (destroy-desktop-session session))))))))

(run-all)
