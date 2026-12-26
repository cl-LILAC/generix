;;;; tests/test-generix-stream-m3.lisp — Milestone 3 End-to-End Verification
;;;; (--auto adaptive LZ4 <-> H.264 codec, remote-stream-surface-p host badge
;;;;  parsing, live Meta-Run handoff send-window-to-host / pull-window-from-host /
;;;;  stream-remote-app / list-active-streams / stop-all-streams, 0 B idle gate)

(require :asdf)
(let ((root (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))
  (asdf:load-asd (merge-pathnames "generix.asd" root)))

(asdf:load-system "generix/core")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-stream-m3
  (:use #:cl
        #:generix.hal
        #:generix.tier1
        #:generix.windows
        #:generix.session
        #:generix.stream
        #:generix.test-helpers))

(in-package #:generix.test-stream-m3)

(defparameter *repo-root*
  (truename (make-pathname :name nil :type nil
                           :defaults (merge-pathnames "../" *load-truename*))))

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
  (with-checks ("Generix Stream Milestone 3 (--auto Adaptive Codec + Live Window Handoff)")
    (macrolet ((check (form fmt &rest args)
                 `(run-check (format nil ,fmt ,@args) ,form)))

      ;; 1. Docstring coverage for all exported Milestone 3 symbols
      (dolist (sym '(generix-quic-available-p
                     remote-stream-surface-p
                     start-native-window-stream
                     stop-native-window-stream
                     active-native-streams
                     send-window-to-host
                     pull-window-from-host
                     stream-remote-app
                     list-active-streams
                     stop-all-streams))
        (check (and (documentation sym 'function)
                    (plusp (length (documentation sym 'function))))
               "Exported function ~A carries a non-empty docstring" sym))
      (check (and (documentation '*stream-remote-launcher* 'variable)
                  (plusp (length (documentation '*stream-remote-launcher* 'variable))))
             "Exported variable *STREAM-REMOTE-LAUNCHER* carries a non-empty docstring")

      (let* ((stream-bin (namestring (merge-pathnames "build/generix-stream" *repo-root*)))
             (client-bin (namestring (merge-pathnames "build/wl-bridge-client" *repo-root*)))
             (session (make-workspace-session :backend :kms
                                              :nested-p nil :headless-p t
                                              :width 1280 :height 800
                                              :launch-listener-p nil
                                              :launch-inspector-p nil))
             (backend (session-backend session))
             (eng (session-engine session))
             (sock (backend-bridge-socket backend))
             (srv-proc nil)
             (cli-proc nil)
             (handoff-cli nil))
        (unwind-protect
             (progn
               ;; 2. Adaptive --auto codec end-to-end over QUIC + KMS multi-peer GXBR
               (setf srv-proc
                     (sb-ext:run-program stream-bin
                                         (list "--serve" "--bind" "127.0.0.1" "--auto"
                                               "--no-xwayland" "--" client-bin "M3 Auto Stream")
                                         :output :stream :error nil :wait nil))
               (multiple-value-bind (qport qpin)
                   (parse-gxquic-line (sb-ext:process-output srv-proc))
                 (check (and qport (plusp qport) (= (length qpin) 64))
                        "--auto server emitted GXQUIC bootstrap (port=~S)" qport)
                 (setf cli-proc
                       (sb-ext:run-program stream-bin
                                           (list "--connect" (format nil "127.0.0.1:~D" qport)
                                                 "--pin" qpin
                                                 "--host-label" "workstation"
                                                 "--sink" "kms"
                                                 "--kms-socket" sock)
                                           :output nil :error nil :wait nil))
                 (let ((fe nil))
                   (dotimes (_ 120)
                     (session-step session :timeout-ms 16)
                     (setf fe (find-foreign-by-title-sub eng "M3 Auto Stream"))
                     (when (and fe (plusp (surface-entry-width fe))) (return)))
                   (check (not (null fe)) "--auto remote window mapped into KMS BSP")
                   (when fe
                     (multiple-value-bind (hlabel base-title) (remote-stream-surface-p fe)
                       (check (and (string= hlabel "workstation")
                                   (string= base-title "M3 Auto Stream"))
                              "remote-stream-surface-p extracted host=~S title=~S"
                              hlabel base-title))
                     (let ((gold-seen nil) (cx 0) (cy 0))
                       (dotimes (_ 80)
                         (session-step session :timeout-ms 16)
                         (setf cx (round (+ (surface-entry-x fe) (/ (surface-entry-width fe) 2.0)))
                               cy (round (+ (surface-entry-y fe) (/ (surface-entry-height fe) 2.0))))
                         (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                           (when (and r (> r 185) (> g 135) (< b 125))
                             (setf gold-seen (list r g b))
                             (return))))
                       (check (not (null gold-seen))
                              "--auto rendered warm gold badge RGB=~S" gold-seen)
                       (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
                       (session-step session :timeout-ms 16)
                       (hal-inject-pointer-button backend 272 1 0)
                       (session-step session :timeout-ms 16)
                       (hal-inject-pointer-button backend 272 0 0)
                       (let ((emerald-seen nil))
                         (dotimes (_ 100)
                           (session-step session :timeout-ms 16)
                           (multiple-value-bind (r g b) (sample-session-rgb session cx cy)
                             (when (and r (< r 125) (> g 185) (> b 110))
                               (setf emerald-seen (list r g b))
                               (return))))
                         (check (not (null emerald-seen))
                                "--auto click round-trip rendered live emerald RGB=~S"
                                emerald-seen))))))
               (stop-proc cli-proc 15)
               (stop-proc srv-proc 15)
               (setf cli-proc nil srv-proc nil)
               (dotimes (_ 20) (session-step session :timeout-ms 10))

               ;; 3. Live Window Handoff: send-window-to-host -> loopback QUIC -> list-active-streams -> stop-all-streams!
               (let* ((win (launch-application 'generix.apps:presentation-listener eng))
                      (entry (window-entry win))
                      (orig-act (surface-entry-activity entry))
                      (captured-pull nil)
                      (captured-run nil))
                 (dotimes (_ 10) (session-step session :timeout-ms 10))
                 (let ((*stream-remote-launcher*
                         (lambda (kind info)
                           (ecase kind
                             (:send
                              (setf handoff-cli
                                    ;; Exercise zero-flag KMS auto-discovery (--sink auto, NO --kms-socket,
                                    ;; and GENERIX_KMS_BRIDGE_SOCK explicitly unset) just like running from
                                    ;; a SIDE2 terminal or SSH shell on a KMS-only session!
                                    (sb-ext:run-program
                                     "/usr/bin/env"
                                     (list "-u" "GENERIX_KMS_BRIDGE_SOCK"
                                           "-u" "WAYLAND_DISPLAY"
                                           stream-bin
                                           "--connect" (format nil "127.0.0.1:~D" (getf info :port))
                                           "--pin" (getf info :pin)
                                           "--host-label" "handoff-peer")
                                     :output nil :error nil :wait nil)))
                             (:pull (setf captured-pull info))
                             (:run  (setf captured-run info))))))
                   ;; Verify %sync-process-display-env exports GENERIX_KMS_BRIDGE_SOCK cleanly
                   (generix.session::%sync-process-display-env "kms-headless" "" sock)
                   (check (string= sock (or (sb-ext:posix-getenv "GENERIX_KMS_BRIDGE_SOCK") ""))
                          "%sync-process-display-env exported GENERIX_KMS_BRIDGE_SOCK")
                   (let ((res (send-window-to-host "laptop.example" :codec :auto :session session)))
                     (check (and (string= (getf res :host) "laptop.example")
                                 (plusp (getf res :port))
                                 (= (length (getf res :pin)) 64))
                            "send-window-to-host started QUIC handoff server (port=~S)"
                            (getf res :port))
                     (check (null (surface-entry-activity entry))
                            "send-window-to-host parked handed-off window in Shadow Realm")

                     (let ((rx-fe nil))
                       (dotimes (_ 100)
                         (session-step session :timeout-ms 16)
                         (setf rx-fe (find-foreign-by-title-sub eng "[handoff-peer]"))
                         (when (and rx-fe (plusp (surface-entry-width rx-fe))) (return)))
                       (check (not (null rx-fe))
                              "Handed-off window auto-discovered KMS bridge socket with zero --sink/--kms-socket flags")
                       (let ((summary (list-active-streams :session session)))
                         (check (and (= 1 (length (getf summary :outbound)))
                                     (= 1 (length (getf summary :inbound))))
                                "list-active-streams reported 1 outbound + 1 inbound stream (got ~S)"
                                summary)))

                     ;; Strict 0 B idle gate with live handoff active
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
                       (check (zerop (- (sb-ext:get-bytes-consed) b0))
                              "Strict 0 B idle gate during live handoff (consed=~D B)"
                              (- (sb-ext:get-bytes-consed) b0))
                       (check (zerop (- (backend-commit-count backend) c0))
                              "Zero redundant commits during live handoff (commits=~D)"
                              (- (backend-commit-count backend) c0)))

                     ;; Test pull-window-from-host and stream-remote-app CLI argument assembly
                     (pull-window-from-host "workstation.example" "defmech"
                                            :codec :hardware :audio-p t :session session)
                     (check (and captured-pull
                                 (member "--hardware" (getf captured-pull :args) :test #'string=)
                                 (member "--generix" (getf captured-pull :args) :test #'string=)
                                 (member "--attach" (getf captured-pull :args) :test #'string=)
                                 (member "--audio" (getf captured-pull :args) :test #'string=)
                                 (member "kms" (getf captured-pull :args) :test #'string=))
                            "pull-window-from-host assembled KMS + --hardware + --generix + --attach + --audio args")

                     (stream-remote-app "workstation.example" "firefox"
                                        :codec :auto :audio-p t :gamepad-p t :session session)
                     (check (and captured-run
                                 (member "--auto" (getf captured-run :args) :test #'string=)
                                 (member "--audio" (getf captured-run :args) :test #'string=)
                                 (member "--gamepad" (getf captured-run :args) :test #'string=)
                                 (not (member "--generix" (getf captured-run :args) :test #'string=)))
                            "stream-remote-app assembled foreign --auto + --audio + --gamepad args")

                     ;; stop-all-streams tears down handoff and restores local window!
                     (stop-all-streams)
                     (stop-proc handoff-cli 15)
                     (setf handoff-cli nil)
                     (dotimes (_ 20) (session-step session :timeout-ms 10))
                     (check (and (null (active-native-streams))
                                 (native-window-live-p win)
                                 (eql (surface-entry-activity entry) orig-act))
                            "stop-all-streams tore down handoff and restored window to ~S"
                            (surface-entry-activity entry))))))
          (stop-proc handoff-cli 15)
          (stop-proc cli-proc 15)
          (stop-proc srv-proc 15)
          (ignore-errors (stop-all-streams))
          (ignore-errors (destroy-desktop-session session)))))))

(run-all)
