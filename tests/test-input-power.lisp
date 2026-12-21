;;;; Input Devices (libinput + XKB) & Session Power Verification Suite
;;;; Standalone: sbcl --noinform --non-interactive --load tests/test-input-power.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)

(defpackage #:generix.test-input-power
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.windows #:generix.ui #:generix.settings #:generix.session
        #:generix.test-helpers))

(in-package #:generix.test-input-power)

(defparameter *script* *load-truename*)
(defparameter *root* (asdf:system-source-directory :generix))

(defun approx= (a b &optional (eps 1.0d-4))
  (<= (abs (- a b)) eps))

;;; ---------------------------------------------------------------------------
;;; 1. HAL Contract Tests (run against both libhal_mock.so and libhal_wlroots.so)
;;; ---------------------------------------------------------------------------

(defun hal-input-contract-tests (library label)
  (load-hal-library (merge-pathnames library *root*))
  (let ((backend (make-c-hal-backend :headless-p t :width 128 :height 128)))
    (unwind-protect
         (progn
           (run-check (format nil "~A: defaults match expected bare-metal policy" label)
             (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
               (and (= 1 (backend-get-touchpad-tap backend))
                    (= 0 (backend-get-touchpad-natural-scroll backend))
                    (= 1 (backend-get-touchpad-dwt backend))
                    (approx= 0.0d0 (backend-get-pointer-accel-speed backend))
                    (= 0 (backend-get-pointer-accel-profile backend))
                    (= 0 (backend-get-pointer-left-handed backend))
                    (= 35 rate)
                    (= 250 delay))))
           ;; Pre-start configuration
           (run-check (format nil "~A: pre-start pointer & repeat setters succeed" label)
             (and (zerop (backend-set-touchpad-natural-scroll backend t))
                  (zerop (backend-set-touchpad-dwt backend nil))
                  (zerop (backend-set-pointer-accel-speed backend 0.45d0))
                  (zerop (backend-set-pointer-accel-profile backend :flat))
                  (zerop (backend-set-pointer-left-handed backend t))
                  (zerop (backend-set-keyboard-repeat backend 50 200))
                  (zerop (backend-set-xkb-config backend "us" "colemak" "ctrl:nocaps"))))
           (backend-start backend)
           (unwind-protect
                (progn
                  (run-check (format nil "~A: running backend preserves pre-start policy" label)
                    (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
                      (and (= 1 (backend-get-touchpad-natural-scroll backend))
                           (= 0 (backend-get-touchpad-dwt backend))
                           (approx= 0.45d0 (backend-get-pointer-accel-speed backend))
                           (= 1 (backend-get-pointer-accel-profile backend))
                           (= 1 (backend-get-pointer-left-handed backend))
                           (= 50 rate)
                           (= 200 delay))))
                  (run-check (format nil "~A: pointer accel speed clamps to [-1.0, 1.0]" label)
                    (and (zerop (backend-set-pointer-accel-speed backend -5.0d0))
                         (approx= -1.0d0 (backend-get-pointer-accel-speed backend))
                         (zerop (backend-set-pointer-accel-speed backend 9.5d0))
                         (approx= 1.0d0 (backend-get-pointer-accel-speed backend))
                         (zerop (backend-set-pointer-accel-speed backend -0.25d0))
                         (approx= -0.25d0 (backend-get-pointer-accel-speed backend))))
                  (run-check (format nil "~A: keyboard repeat clamps rate [5..120] and delay [100..1500]" label)
                    (and (zerop (backend-set-keyboard-repeat backend 1 10))
                         (multiple-value-bind (r d) (backend-get-keyboard-repeat backend)
                           (and (= 5 r) (= 100 d)))
                         (zerop (backend-set-keyboard-repeat backend 999 9999))
                         (multiple-value-bind (r d) (backend-get-keyboard-repeat backend)
                           (and (= 120 r) (= 1500 d)))
                         (zerop (backend-set-keyboard-repeat backend 40 300))
                         (multiple-value-bind (r d) (backend-get-keyboard-repeat backend)
                           (and (= 40 r) (= 300 d)))))
                  (run-check (format nil "~A: live toggles & profiles round-trip cleanly" label)
                    (and (zerop (backend-set-touchpad-natural-scroll backend 0))
                         (= 0 (backend-get-touchpad-natural-scroll backend))
                         (zerop (backend-set-touchpad-dwt backend 1))
                         (= 1 (backend-get-touchpad-dwt backend))
                         (zerop (backend-set-pointer-accel-profile backend :adaptive))
                         (= 0 (backend-get-pointer-accel-profile backend))
                         (zerop (backend-set-pointer-left-handed backend nil))
                         (= 0 (backend-get-pointer-left-handed backend))))
                  (run-check (format nil "~A: XKB config accepts valid and invalid layouts safely" label)
                    (and (zerop (backend-set-xkb-config backend "us" "" "caps:swapescape"))
                         (zerop (backend-set-xkb-config backend "nonexistent_layout_xyz" "bad_var" "ctrl:nocaps"))
                         (zerop (backend-set-xkb-options backend ""))
                         (zerop (backend-set-xkb-config backend "" "" "")))))
             (backend-stop backend)))
      (destroy-c-hal-backend backend))))

;;; ---------------------------------------------------------------------------
;;; 2. Mock lilac-init Unix Socket Server Test (no real power action!)
;;; ---------------------------------------------------------------------------

(defun test-lilac-init-power-socket (dir)
  (let* ((sock-path (namestring (merge-pathnames "cl-init-test.sock" dir)))
         (received nil)
         (server (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (ready nil))
    (ignore-errors (delete-file sock-path))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind server sock-path)
           (sb-bsd-sockets:socket-listen server 2)
           (let ((srv-thread
                   (sb-thread:make-thread
                    (lambda ()
                      (setf ready t)
                      (let ((client (sb-bsd-sockets:socket-accept server)))
                        (unwind-protect
                             (let ((io (sb-bsd-sockets:socket-make-stream
                                        client :input t :output t
                                        :element-type 'character :external-format :utf-8)))
                               (setf received (read-line io nil ""))
                               (format io "(:id 1 :ok t :result (:accepted t))~%")
                               (finish-output io))
                          (ignore-errors (sb-bsd-sockets:socket-close client)))))
                    :name "mock-lilac-init-power")))
             (loop repeat 100 until ready do (sleep 0.005))
             (let ((old-env (uiop:getenv "LILAC_INIT_SOCKET"))
                   (*session-power-backend-fn* nil))
               (unwind-protect
                    (progn
                      (setf (uiop:getenv "LILAC_INIT_SOCKET") sock-path)
                      (run-check "Sleep without the bridge never contacts lilac-init"
                        (and (not (trigger-session-power :suspend))
                             (not (trigger-session-power :hibernate))
                             (not (generix.session::%lilac-init-system-power :suspend))
                             (not (generix.session::%lilac-init-system-power :hibernate))))
                      (multiple-value-bind (ok msg) (trigger-session-power :reboot)
                        (sb-thread:join-thread srv-thread)
                        (run-check "trigger-session-power dispatches :system-power over lilac-init socket"
                          (and ok
                               (search "lilac-init" msg)
                               (string= received "(:id 1 :op :system-power :args (:action :reboot))")))))
                 (if old-env
                     (setf (uiop:getenv "LILAC_INIT_SOCKET") old-env)
                     (sb-posix:unsetenv "LILAC_INIT_SOCKET"))))))
      (ignore-errors (sb-bsd-sockets:socket-close server))
      (ignore-errors (delete-file sock-path)))))

;;; ---------------------------------------------------------------------------
;;; 3. Full Session, Persistence, Settings Studio UI & 0 B Idle Gate Tests
;;; ---------------------------------------------------------------------------

(defun widget (predicate root)
  (or (and (funcall predicate root) root)
      (when (typep root 'ui-container)
        (loop for child in (ui-active-children root) thereis (widget predicate child)))))

(defun named-widget (id root)
  (or (widget (lambda (n) (equal id (ui-id n))) root)
      (error "Missing active widget ~S" id)))

(defun pump (session &optional (count 3) (timeout-ms 16))
  (dotimes (i count) (session-step session :timeout-ms timeout-ms)))

(defun click-widget (session win root node &key (x 8) (y 9))
  (let* ((scroll (loop for p = (ui-parent node) then (ui-parent p) while p
                       when (typep p 'ui-scroll-view) return p)))
    (when scroll
      (when (or (< (ui-y node) (ui-y scroll))
                (> (+ (ui-y node) (ui-h node)) (+ (ui-y scroll) (ui-h scroll))))
        (incf (ui-scroll-y scroll) (- (ui-y node) (ui-y scroll) 24))
        (pump session)))
    (let ((entry (window-entry win))
          (backend (session-backend session)))
      (hal-inject-pointer-motion backend
        (float (+ x (ui-draw-x node root) (surface-entry-x entry)) 1f0)
        (float (+ y (ui-draw-y node root) (surface-entry-y entry)) 1f0))
      (pump session)
      (assert (eq node (ui-hit-test root (+ x (ui-x node)) (+ y (ui-y node)))) ()
              "Obscured click target ~S" node)
      (hal-inject-pointer-button backend 272 1 0)
      (pump session)
      (hal-inject-pointer-button backend 272 0 0)
      (pump session))))

(defun direct-keysym-tests ()
  (run-check "Direct printable keysyms accept Latin-1 and Unicode scalar values"
    (and (equal '(#\a #\é #\λ #\🌗)
                (mapcar #'keysym-character '(#x61 #xe9 #x010003bb #x0101f317)))
         (notany #'keysym-character '(0 8 31 127 159 #xffe1 #x0100d800 #x0100dfff #x01110000))))
  (let ((input (make-instance 'ui-text-input))
        (masked (make-instance 'ui-secret-input)))
    (dolist (widget (list input masked))
      (dolist (key '(#xe9 #x010003bb #x0100d800))
        (ui-handle-key widget 0 key 0 +hal-key-pressed+)))
    (run-check "Plain and masked text fields agree on input while keeping public values separate"
      (and (string= "éλ" (ui-value input))
           (string= "••" (ui-value masked))
           (ui-repeatable-key-p input #xe9 0)
           (not (ui-repeatable-key-p input #xe9 #x04))
           (string= "éλ" (ui-take-secret masked))))
    (setf (ui-value masked) (make-string 128 :initial-element #\a))
    (ui-handle-key masked 0 #x010003bb 0 +hal-key-pressed+)
    (run-check "A full masked field consumes the next direct character without overflowing"
      (= 128 (ui-secret-length masked)))
    (ui-clear-secret masked)))

(defun session-and-ui-tests (dir)
  (direct-keysym-tests)
  (run-check "display-backend protocol is 100% compliant on c-hal-backend and framebuffer backend"
    (and (protocol-compliance-report 'display-backend 'c-hal-backend)
         (protocol-compliance-report 'display-backend 'generix.fb-backend:lisp-framebuffer-backend)))

  (run-check "All newly exported HAL, session, and settings symbols carry docstrings"
    (every (lambda (pair)
             (destructuring-bind (sym kind) pair
               (let ((doc (documentation sym kind)))
                 (and (stringp doc) (plusp (length doc))))))
           '((backend-set-touchpad-natural-scroll function)
             (backend-get-touchpad-natural-scroll function)
             (backend-set-touchpad-dwt function)
             (backend-get-touchpad-dwt function)
             (backend-set-pointer-accel-speed function)
             (backend-get-pointer-accel-speed function)
             (backend-set-pointer-accel-profile function)
             (backend-get-pointer-accel-profile function)
             (backend-set-pointer-left-handed function)
             (backend-get-pointer-left-handed function)
             (backend-set-xkb-config function)
             (backend-set-keyboard-repeat function)
             (backend-get-keyboard-repeat function)
             (apply-input-settings function)
             (*session-power-backend-fn* variable)
             (trigger-session-power function)
             (settings-pending-power-action function))))

  ;; Allowlist & pluggable power controller checks
  (let* ((recorded '())
         (*session-power-backend-fn* (lambda (action)
                                       (push action recorded)
                                       (values t (format nil "recorded ~S" action)))))
    (dolist (act '(:lock :suspend :hibernate :reboot :poweroff :logout))
      (trigger-session-power act))
    (run-check "trigger-session-power dispatches all 6 allowlisted actions to *session-power-backend-fn*"
      (equal (nreverse recorded) '(:lock :suspend :hibernate :reboot :poweroff :logout)))
    (run-check "trigger-session-power rejects non-allowlisted actions"
      (and (handler-case (progn (trigger-session-power :format-disk) nil)
             (error () t))
           (handler-case (progn (trigger-session-power "reboot") nil)
             (error () t)))))

  (test-lilac-init-power-socket dir)

  ;; Headless wlroots session + live settings + export/load + Settings Studio UI + 0 B idle
  (let* ((*auto-save-config-p* nil)
         (session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :launch-listener-p nil :launch-inspector-p nil))
         (backend (session-backend session))
         (eng (session-engine session)))
    (unwind-protect
         (progn
           (pump session 3)
           ;; Verify defaults applied on startup
           (run-check "Session startup applies default input settings to HAL"
             (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
               (and (eq nil (setting-value :touchpad-natural-scroll))
                    (= 0 (backend-get-touchpad-natural-scroll backend))
                    (eq t (setting-value :touchpad-dwt))
                    (= 1 (backend-get-touchpad-dwt backend))
                    (= 0 (setting-value :pointer-accel-speed))
                    (approx= 0.0d0 (backend-get-pointer-accel-speed backend))
                    (eq :adaptive (setting-value :pointer-accel-profile))
                    (= 0 (backend-get-pointer-accel-profile backend))
                    (eq nil (setting-value :pointer-left-handed))
                    (= 0 (backend-get-pointer-left-handed backend))
                    (equal "" (setting-value :xkb-layout))
                    (equal "" (setting-value :xkb-variant))
                    (= 35 (setting-value :keyboard-repeat-rate) rate)
                    (= 250 (setting-value :keyboard-repeat-delay) delay))))

           ;; Live setting changes + export/load round-trip
           (setf (setting-value :touchpad-natural-scroll) t
                 (setting-value :touchpad-dwt) nil
                 (setting-value :pointer-accel-speed) 45
                 (setting-value :pointer-accel-profile) :flat
                 (setting-value :pointer-left-handed) t
                 (setting-value :xkb-layout) "gb"
                 (setting-value :xkb-variant) "dvorak"
                 (setting-value :xkb-options) "caps:swapescape"
                 (setting-value :keyboard-repeat-rate) 55
                 (setting-value :keyboard-repeat-delay) 180)
           (run-check "Live setting handlers immediately push all input settings to HAL"
             (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
               (and (= 1 (backend-get-touchpad-natural-scroll backend))
                    (= 0 (backend-get-touchpad-dwt backend))
                    (approx= 0.45d0 (backend-get-pointer-accel-speed backend))
                    (= 1 (backend-get-pointer-accel-profile backend))
                    (= 1 (backend-get-pointer-left-handed backend))
                    (= 55 rate)
                    (= 180 delay))))

           (let ((cfg-path (merge-pathnames "input-power-config.lisp" dir)))
             (export-user-config cfg-path)
             ;; Reset everything to defaults
             (setf (setting-value :touchpad-natural-scroll) nil
                   (setting-value :touchpad-dwt) t
                   (setting-value :pointer-accel-speed) 0
                   (setting-value :pointer-accel-profile) :adaptive
                   (setting-value :pointer-left-handed) nil
                   (setting-value :xkb-layout) ""
                   (setting-value :xkb-variant) ""
                   (setting-value :xkb-options) ""
                   (setting-value :keyboard-repeat-rate) 35
                   (setting-value :keyboard-repeat-delay) 250)
             (load-user-config cfg-path)
             (apply-input-settings session)
             (run-check "export-user-config + load-user-config round-trips all input settings"
               (multiple-value-bind (rate delay) (backend-get-keyboard-repeat backend)
                 (and (eq t (setting-value :touchpad-natural-scroll))
                      (= 1 (backend-get-touchpad-natural-scroll backend))
                      (eq nil (setting-value :touchpad-dwt))
                      (= 0 (backend-get-touchpad-dwt backend))
                      (= 45 (setting-value :pointer-accel-speed))
                      (approx= 0.45d0 (backend-get-pointer-accel-speed backend))
                      (eq :flat (setting-value :pointer-accel-profile))
                      (= 1 (backend-get-pointer-accel-profile backend))
                      (eq t (setting-value :pointer-left-handed))
                      (= 1 (backend-get-pointer-left-handed backend))
                      (string= "gb" (setting-value :xkb-layout))
                      (string= "dvorak" (setting-value :xkb-variant))
                      (string= "caps:swapescape" (setting-value :xkb-options))
                      (= 55 (setting-value :keyboard-repeat-rate) rate)
                      (= 180 (setting-value :keyboard-repeat-delay) delay)))))

           ;; Reset to clean defaults before UI click tests
           (setf (setting-value :touchpad-tap-to-click) t
                 (setting-value :touchpad-natural-scroll) nil
                 (setting-value :touchpad-dwt) t
                 (setting-value :pointer-accel-speed) 0
                 (setting-value :pointer-accel-profile) :adaptive
                 (setting-value :pointer-left-handed) nil
                 (setting-value :xkb-layout) ""
                 (setting-value :xkb-variant) ""
                 (setting-value :xkb-options) ""
                 (setting-value :keyboard-repeat-rate) 35
                 (setting-value :keyboard-repeat-delay) 250)

           ;; Built-in :lock engages lock-session cleanly
           (let ((*session-power-backend-fn* nil))
             (trigger-session-power :lock)
             (run-check "Built-in :lock action engages session lock screen"
               (engine-locked-p eng))
             ;; CTRL_INJECT_KEY is asynchronous. A frame can wake session-step
             ;; before Tier 0 reaches the key behind the XKB configuration.
             ;; Inject once, then await each visible transition with a bound.
             (flet ((key (sym &optional (mods 0) ready)
                      (hal-inject-key backend 0 sym mods +hal-key-pressed+)
                      (hal-inject-key backend 0 sym mods +hal-key-released+)
                      (pump session 2)
                      (when ready
                        (loop repeat 30 until (funcall ready) do (pump session 1))))
                    (locked () (engine-locked-p eng))
                    (unlocked () (not (engine-locked-p eng))))
               (key #xff0d 0 #'unlocked)
               (run-check "Return closes the stock lock prompt" (not (engine-locked-p eng)))
               (unwind-protect
                    (progn
                      (setf (setting-value :lock-passphrase) "éλ")
                      (key #x6c #x44 #'locked)
                      (run-check "Super+Ctrl+l engages the lock" (engine-locked-p eng))
                      (key #xe9)
                      (key #xff0d 0 (lambda () (plusp (length (generix.session::%session-lock-status session)))))
                      (run-check "An incomplete passphrase is rejected and cleared"
                        (and (engine-locked-p eng)
                             (plusp (length (generix.session::%session-lock-status session)))
                             (zerop (length (generix.session::%session-lock-input session)))))
                      (key #xe9)
                      (key #x010003bb)
                      (key #xff8d 0 #'unlocked)
                      (run-check "The lock accepts direct Latin-1 and Unicode followed by keypad Enter"
                        (not (engine-locked-p eng)))
                      (setf (setting-value :lock-passphrase) "")
                      (key #x4c #x41 #'locked)
                      (run-check "Super+Shift+L also engages the lock" (engine-locked-p eng))
                      (key #xff0d 0 #'unlocked))
                 (setf (setting-value :lock-passphrase) "")
                 (when (engine-locked-p eng) (invoke-command 'unlock-session nil)))))

           ;; Open Settings Studio via Super+,
           (hal-inject-key backend 0 #x2c #x40 +hal-key-pressed+)
           (hal-inject-key backend 0 #x2c #x40 +hal-key-released+)
           (pump session 3)
           (let* ((win (session-settings-win session))
                  (app (native-window-app win))
                  (root (ui-app-root app)))
             ;; Switch to Settings / Input & Power view
             (setf (settings-app-tab app) :settings)
             (pump session 3)

             ;; Click Touchpad, Pointer, Keyboard UI controls
             (click-widget session win root (named-widget :ip-touchpad-natural-scroll root))
             (click-widget session win root (named-widget :ip-touchpad-dwt root))
             (click-widget session win root (named-widget :ip-accel-flat root))
             (click-widget session win root (named-widget :ip-pointer-left-handed root))
             (click-widget session win root (named-widget :ip-layout-us root))
             (click-widget session win root (named-widget :ip-variant-colemak root))
             (click-widget session win root (named-widget :ip-caps-swapesc root))
             (run-check "Settings Studio Input controls update live settings & HAL"
               (and (eq t (setting-value :touchpad-natural-scroll))
                    (= 1 (backend-get-touchpad-natural-scroll backend))
                    (eq nil (setting-value :touchpad-dwt))
                    (= 0 (backend-get-touchpad-dwt backend))
                    (eq :flat (setting-value :pointer-accel-profile))
                    (= 1 (backend-get-pointer-accel-profile backend))
                    (eq t (setting-value :pointer-left-handed))
                    (= 1 (backend-get-pointer-left-handed backend))
                    (string= "us" (setting-value :xkb-layout))
                    (string= "colemak" (setting-value :xkb-variant))
                    (string= "caps:swapescape" (setting-value :xkb-options))))

             ;; Test 2-step Power Confirmation Gate!
             (let* ((power-log '())
                    (*session-power-backend-fn*
                      (lambda (action)
                        (push action power-log)
                        (values t (format nil "Simulated ~S" action)))))
               (click-widget session win root (named-widget :ip-power-suspend root))
               (run-check "Clicking Suspend arms confirmation bar without executing power action"
                 (and (null power-log)
                      (eq :suspend (settings-pending-power-action app))
                      (ui-visible-p (named-widget :ip-power-confirm-bar root))))
               (click-widget session win root (named-widget :ip-power-cancel root))
               (run-check "Clicking Cancel disarms confirmation bar with zero power calls"
                 (and (null power-log)
                      (null (settings-pending-power-action app))
                      (not (ui-visible-p (named-widget :ip-power-confirm-bar root)))))
               (click-widget session win root (named-widget :ip-power-reboot root))
               (run-check "Clicking Reboot arms Reboot confirmation before execution"
                 (and (null power-log)
                      (eq :reboot (settings-pending-power-action app))
                      (ui-visible-p (named-widget :ip-power-confirm-bar root))))
               (click-widget session win root (named-widget :ip-power-confirm root))
               (run-check "Clicking Confirm invokes *session-power-backend-fn* with :REBOOT and disarms"
                 (and (equal power-log '(:reboot))
                      (null (settings-pending-power-action app))
                      (not (ui-visible-p (named-widget :ip-power-confirm-bar root)))))
               (run-check "The Lock button does not promise an unrelated shortcut"
                 (string= "Lock Screen" (ui-label-text (named-widget :ip-power-lock root))))
               (click-widget session win root (named-widget :ip-power-lock root))
               (run-check "Clicking Lock Screen executes :LOCK immediately without 2-step wait"
                 (equal power-log '(:lock :reboot))))

             ;; Strict 0 B steady-state idle allocation gate across 4,096 idle steps!
             (generix.notifications:dismiss-notification :all)
             (pump session 80 0)
             (engine-tick eng)
             (let ((paints (ui-paint-count root))
                   (uploads (ui-upload-count root))
                   (layouts (ui-layout-count root)))
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (pump session 4096 0)
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (record-check
                    (format nil "4096 idle session steps with Input & Power panel open allocated ~D B" bytes)
                    (and (zerop bytes)
                         (= layouts (ui-layout-count root))
                         (= paints (ui-paint-count root))
                         (= uploads (ui-upload-count root)))
                    bytes))))))
      (destroy-desktop-session session))))

(cond
  ((member :input-power-mock *features*)
   (with-checks ("Input & Power (libhal_mock)")
     (hal-input-contract-tests "build/libhal_mock.so" "mock")))
  (t
   (with-checks ("Input & Power")
     (with-temp-dir (dir "generix-input-power-")
       ;; Isolate mock DSO in a clean SBCL image before loading wlroots DSO in this image.
       (run-check "Mock HAL input contract (isolated image)"
         (uiop:run-program
          (list "sbcl" "--noinform" "--non-interactive"
                "--eval" "(pushnew :input-power-mock *features*)"
                "--load" (namestring *script*))
          :output *standard-output* :error-output *error-output*)
         t)
       (hal-input-contract-tests "build/libhal_wlroots.so" "wlroots")
       (let ((old-home (uiop:getenv "HOME")))
         (unwind-protect
              (progn
                (setf (uiop:getenv "HOME") (namestring dir))
                (session-and-ui-tests dir))
           (when old-home (setf (uiop:getenv "HOME") old-home))))))))
