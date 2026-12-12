(require :asdf)
(require :sb-bsd-sockets)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.hardening-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas
        #:generix.overlay #:generix.ui #:generix.windows #:generix.apps #:generix.session))

(in-package #:generix.hardening-test)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *main-thread* sb-thread:*current-thread*)
(defvar *rebound-hit* nil)
(defvar *custom-inspector-ran* nil)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (progn
             (incf *passed*)
             (format t "  [PASS] ~A~%" ,label))
           (progn
             (incf *failed*)
             (format t "  [FAIL] ~A (returned NIL)~%" ,label)))
     (error (c)
       (incf *failed*)
       (format t "  [FAIL] ~A (error: ~A)~%" ,label c))))

;;; Test command & symbol-backed hook for live (DEFUN ...) redefinition checks
(define-command hardening-ping ((arg presentation-object))
    (:keybinding nil)
  "Test command for live DEFUN redefinition and keymap rebinding."
  (setf *rebound-hit* (or arg :v1))
  :v1)

(defun hardening-hook-fn (a b)
  (declare (ignore a b))
  :hook-v1)

;;; Custom third-party CLOS class proving open PRESENT-OBJECT & INSPECT-OBJECT extensibility
(defclass custom-sensor ()
  ((name    :initarg :name :reader sensor-name)
   (reading :initarg :reading :reader sensor-reading)))

(defmethod present-object ((s custom-sensor))
  (values 'presentation-object
          (format nil "#<SENSOR ~A=~D>" (sensor-name s) (sensor-reading s))))

(defmethod inspect-object ((s custom-sensor) pane)
  (call-next-method)
  (setf *custom-inspector-ran* (sensor-name s))
  (pane-text-line pane (format nil "CUSTOM SENSOR: ~A (~DC)" (sensor-name s) (sensor-reading s))
                  :color #x9ECE6AFF)
  (pane-pill pane "[CALIBRATE SENSOR]" s 'presentation-object :border-rgba #x7DCFFFFF
             :action-fn (lambda (hit eng)
                          (declare (ignore hit eng))
                          (setf (slot-value s 'reading) 55))))

(defclass retained-sensor (custom-sensor) ())

(defmethod inspect-object ((sensor retained-sensor) (body ui-vstack))
  (ui-attach body
    (make-instance 'ui-button :label "Calibrate sensor"
                   :action (lambda (button)
                             (declare (ignore button))
                             (setf *custom-inspector-ran* :calibrated)))))

(defun named-widget (node label)
  (if (equal label (ui-label-text node)) node
      (loop for child in (ui-active-children node) thereis (named-widget child label))))

(defun await-input (session predicate)
  (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
    (loop do (session-step session :timeout-ms 10)
          until (funcall predicate)
          when (> (get-internal-real-time) deadline) do (error "Timed out waiting for compositor input"))))

(defun click-control (session win widget)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win))
         (x (+ 4 (surface-entry-x entry) (ui-draw-x widget root)))
         (y (+ 4 (surface-entry-y entry) (ui-draw-y widget root)))
         (be (session-backend session)) (engine (session-engine session)))
    (assert (eq widget (generix.ui::window-node-at win x y)))
    (hal-inject-pointer-motion be (float x 1f0) (float y 1f0))
    (await-input session (lambda () (and (= x (engine-pointer-x engine)) (= y (engine-pointer-y engine)))))
    (hal-inject-pointer-button be 272 1 0)
    (await-input session (lambda () (eq widget (generix.session::capture-target session))))
    (hal-inject-pointer-button be 272 0 0)
    (await-input session (lambda () (null (generix.session::capture-target session))))))

(defun repl-eval-over-tcp (port expr-str)
  (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect sock #(127 0 0 1) port)
           (let ((s (sb-bsd-sockets:socket-make-stream sock :input t :output t :buffering :line)))
             (read-line s nil)
             (write-line expr-str s)
             (finish-output s)
             (let ((line (read-line s nil "")))
               (let ((pos (search "GENERIX> " line :from-end t)))
                 (if pos (subseq line (+ pos 9)) line)))))
      (ignore-errors (sb-bsd-sockets:socket-close sock)))))

(defun run-hardening-tests ()
  (format t "~%=== Hardening & Refactor Verification Suite ===~%")

  ;; 1) Protocol compliance (including new window-handle-scroll / app-handle-scroll)
  (check "display-backend 100% compliant (incl. commit-count & fbuf-off-ops)"
         (protocol-compliance-report 'display-backend 'c-hal-backend))
  (check "window-protocol 100% compliant on native-lisp-window (incl. scroll)"
         (protocol-compliance-report 'window-protocol 'native-lisp-window))
  (check "window-protocol 100% compliant on foreign-wayland-window (incl. scroll)"
         (protocol-compliance-report 'window-protocol 'foreign-wayland-window))
  (check "application-protocol 100% compliant on all 3 native apps (incl. scroll)"
         (and (protocol-compliance-report 'application-protocol 'presentation-listener-app)
              (protocol-compliance-report 'application-protocol 'object-inspector-app)
              (protocol-compliance-report 'application-protocol 'document-examiner-app)))

  ;; 2) Symbol-backed live (DEFUN ...) redefinition for commands & guarded hooks
  (check "define-command initial call returns :V1"
         (eq (invoke-command 'hardening-ping nil) :v1))
  (eval '(defun hardening-ping (arg)
           (setf *rebound-hit* (or arg :v2))
           :v2))
  (check "live (DEFUN ...) redefined command immediately via invoke-command"
         (eq (invoke-command 'hardening-ping nil) :v2))

  (let ((hk (make-guarded-hook :test-live 'hardening-hook-fn)))
    (check "symbol-backed guarded hook initial call returns :HOOK-V1"
           (eq (invoke-guarded-hook-2 hk 1 2) :hook-v1))
    (eval '(defun hardening-hook-fn (a b) (declare (ignore a b)) :hook-v2))
    (check "live (DEFUN ...) redefined symbol-backed guarded hook immediately"
           (eq (invoke-guarded-hook-2 hk 1 2) :hook-v2))
    ;; Verify 0 GC consing on symbol-backed guarded hook
    (invoke-guarded-hook-2 hk 1 2)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 100) (invoke-guarded-hook-2 hk 1 2))
      (check "symbol-backed guarded hook allocates 0 GC bytes over 100 calls"
             (= (- (sb-ext:get-bytes-consed) b0) 0))))

  ;; 3) Live wlroots headless session checks
  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack))
         (backend (session-backend session))
         (engine (session-engine session))
         (lwin (session-listener-win session))
         (iwin (session-inspector-win session)))
    (unwind-protect
         (progn
           ;; CLOS classes for live slot evolution
           (check "desktop-session and worker-eval-result are CLOS standard-objects"
                  (and (typep session 'standard-object)
                       (typep (make-worker-eval-result) 'standard-object)))

           ;; 4) Idle 0-commit behavior + 0 GC bytes on idle tick
           (session-step session :timeout-ms 5)
           (session-step session :timeout-ms 5)
           (let ((commits-before (backend-commit-count backend)))
             (dotimes (i 15)
               (session-step session :timeout-ms 5))
             (let ((commits-after (backend-commit-count backend)))
               (format t "  [INFO] 15 idle session-steps: commits before=~D after=~D (delta=~D)~%"
                       commits-before commits-after (- commits-after commits-before))
               (check "idle session-step commits ZERO redundant frames to Tier 0"
                      (= commits-after commits-before))))
           ;; Warmup 1 tick then confirm 0 GC bytes on idle engine-tick
           (engine-tick engine :force-commit nil)
           (let ((gc-idle 0))
             (dotimes (i 60) (incf gc-idle (engine-tick engine :force-commit nil)))
             (check "60 idle engine-tick cycles allocate ZERO GC bytes"
                    (= gc-idle 0)))
           ;; Marking dirty commits exactly 1 frame
           (let ((c0 (backend-commit-count backend)))
             (engine-mark-dirty engine)
             (session-step session :timeout-ms 5)
             (check "marking scene dirty commits exactly 1 frame"
                    (= (backend-commit-count backend) (1+ c0))))

           ;; 5) 300-window create/close lifecycle (> 256 slot limit -> verifies slot reclamation!)
           (let ((base-active (length (engine-list-all-active-surfaces engine)))
                 (all-ok t))
             (dotimes (i 300)
               (let ((w (make-native-lisp-window engine (make-instance 'object-inspector-app)
                                                 :title (format nil "Ephemeral-~D" i))))
                 (unless (surface-entry-active-p (window-entry w))
                   (setf all-ok nil))
                 (destroy-native-lisp-window w engine)))
             (check "300 sequential window create/destroy cycles succeeded via slot reclamation"
                    (and all-ok
                         (<= (engine-surface-count engine) 256)
                         (= (length (engine-list-all-active-surfaces engine)) base-active))))

           ;; 6) 200-texture BGRA8888_PREMUL create/upload/destroy stress (> MAX_TEXTURES=64!)
           (let ((tex-ok t)
                 (scratch (make-rgba-canvas 64 64)))
             (unwind-protect
                  (progn
                    (canvas-clear scratch #x7DCFFFFF)
                    (dotimes (i 200)
                      (let ((tid (backend-create-texture backend 64 64)))
                        (if (= tid +hal-handle-null+)
                            (setf tex-ok nil)
                            (progn
                              (backend-upload-texture backend tid 0 0 64 64 (canvas-sap scratch) (* 64 4))
                              (backend-destroy-texture backend tid)))
                        (when (zerop (mod i 16))
                          (engine-tick engine :force-commit t)))))
               (destroy-rgba-canvas scratch))
             (check "200 GPU texture create/upload/destroy cycles succeeded (zero slot/wlr_buf leak)"
                    tex-ok))

           ;; 7) Open CLOS present-object & inspect-object on custom third-party class
           (let ((sensor (make-instance 'custom-sensor :name "cpu-die" :reading 54)))
             (session-eval-listener-input session "(make-instance 'generix.hardening-test::custom-sensor :name \"gpu0\" :reading 61)")
             (let* ((lapp (native-window-app lwin))
                    (hist (first (listener-app-history lapp))))
               (check "Listener produced clickable presentation pill for custom CLOS class via PRESENT-OBJECT"
                      (and hist
                           (= (length (listener-entry-objects hist)) 1)
                           (search "SENSOR gpu0=61" (third (first (listener-entry-objects hist)))))))
             (setf *custom-inspector-ran* nil)
             (invoke-command 'inspect-anything sensor)
             (native-window-sync iwin engine :force t)
             (check "Object Inspector dispatched open INSPECT-OBJECT method for custom class"
                    (and (equal *custom-inspector-ran* "cpu-die")
                         (find "[CALIBRATE SENSOR]" (native-window-hit-boxes iwin)
                               :key #'presentation-box-label :test #'string=)))
             (let* ((root (ui-app-root (native-window-app iwin))) (chip (named-widget root "[CALIBRATE SENSOR]")))
               (click-control session iwin chip)
               (check "Existing extension actions work through a retained presentation chip"
                      (and (typep chip 'ui-presentation-chip) (= 55 (sensor-reading sensor))))
               (invoke-command 'inspect-anything (make-instance 'retained-sensor :name "nic" :reading 30))
               (native-window-sync iwin engine :force t)
               (let ((button (named-widget root "Calibrate sensor")))
                 (native-window-sync iwin engine :force t)
                 (click-control session iwin button)
                 (check "A retained INSPECT-OBJECT extension keeps its controls across paints"
                        (and (eq button (named-widget root "Calibrate sensor"))
                             (eq :calibrated *custom-inspector-ran*))))))

           ;; 8) Live introspectable *global-keymap* rebinding
           (check ":global-wm keymap is registered and inspectable"
                  (not (null (find-keymap :global-wm))))
           (bind-key *global-keymap* #x40 #x7A 'hardening-ping :live-rebound)
           (setf *rebound-hit* nil)
           (hal-inject-key backend 0 #x7A #x40 +hal-key-pressed+)
           (hal-inject-key backend 0 #x7A #x40 +hal-key-released+)
           (dotimes (i 5)
             (session-step session :timeout-ms 15)
             (sleep 0.01))
           (check "live BIND-KEY on *global-keymap* immediately dispatched Super+z"
                  (eq *rebound-hit* :live-rebound))

           ;; 9) Scroll protocol delivery to native Lisp window
           (let* ((listener (native-window-app lwin)) (root (ui-app-root listener)))
             (listener-app-push-history listener "present sensors" "sensors"
               :objects (loop for i below 36 collect (list i 'presentation-object (format nil "Sensor ~D" i))))
             (native-window-sync lwin engine :force t)
             (let* ((row (named-widget root "Sensor 0")) (view (ui-parent (ui-parent row)))
                    (entry (window-entry lwin)))
               (hal-inject-pointer-motion backend
                 (float (+ (surface-entry-x entry) (ui-draw-x row root) 8) 1f0)
                 (float (+ (surface-entry-y entry) (ui-draw-y row root) 8) 1f0))
               (await-input session (lambda () (eq row (ui-hovered-node root))))
               (check "Window scroll moves the retained Listener viewport and marks it dirty"
                      (and (window-handle-scroll lwin engine 0f0 15f0 3)
                           (plusp (ui-scroll-y view)) (native-window-dirty-p lwin)))))

           ;; 10) Thread-safe main-loop REPL eval mailbox proof
           (let ((rk (session-start-repl-server session :port 4096)))
             (check "TCP REPL server started for mailbox concurrency test" (eq rk :tcp-repl))
             (let* ((reply nil)
                    (done nil)
                    (client-th
                      (sb-thread:make-thread
                       (lambda ()
                         (setf reply (repl-eval-over-tcp
                                      4096
                                      "(eq sb-thread:*current-thread* generix.hardening-test::*main-thread*)")
                               done t)))))
               (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                 (loop while (and (not done) (< (get-internal-real-time) deadline)) do
                   (session-step session :timeout-ms 10)))
               (ignore-errors (sb-thread:join-thread client-th))
               (format t "  [INFO] TCP REPL ran on main thread? -> ~S~%" reply)
               (check "TCP REPL form executed race-free on the desktop main thread"
                      (and reply (string= (string-trim '(#\Space #\Tab #\Return) reply) "T"))))))
      (destroy-desktop-session session)))

  (format t "~%=== Hardening Suite Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-hardening-tests)
