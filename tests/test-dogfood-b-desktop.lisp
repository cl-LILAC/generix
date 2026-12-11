;;;; Tier B Part 2: Desktop Notifications, Motif Session Lock & Sysfs Gauges Verification Suite

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.dogfood-b2-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.overlay #:generix.front-panel #:generix.notifications #:generix.session))

(in-package #:generix.dogfood-b2-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (label cond)
  (if cond
      (progn (incf *passed*) (format t "  [PASS] ~A~%" label))
      (progn (incf *failed*) (format t "  [FAIL] ~A (returned ~S)~%" label cond))))

(defun pump (session n &optional (dt 0.015))
  (dotimes (i n)
    (session-step session :timeout-ms 10)
    (sleep dt)))

(defun save-rgba-as-png (rgba width height png-path)
  (let ((raw-path (concatenate 'string png-path ".rgba")))
    (with-open-file (out raw-path :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (write-sequence rgba out))
    (let ((proc (sb-ext:run-program
                 "/usr/bin/python3"
                 (list "-c"
                       (format nil "import sys, struct, zlib
w, h = ~D, ~D
raw = open(sys.argv[1], 'rb').read()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
rows = b''.join(b'\\x00' + raw[y*w*4:(y+1)*w*4] for y in range(h))
png = b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 6, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(rows, 6)) + chunk(b'IEND', b'')
open(sys.argv[2], 'wb').write(png)" width height)
                       raw-path png-path)
                 :wait t)))
      (ignore-errors (delete-file raw-path))
      (zerop (sb-ext:process-exit-code proc)))))

(defun capture-png (session path)
  (session-sync-workspace session :force t)
  (dotimes (i 3) (engine-tick (session-engine session)) (sleep 0.015))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defun run-dogfood-b2-tests ()
  (format t "~%=== Tier B Part 2: Notifications, Session Lock & Sysfs Gauges Suite ===~%")

  ;; 1) Pure-sysfs gauges registered & readable
  (check ":network-badge and :battery-gauge instruments registered on Front Panel"
         (and (find-panel-instrument :network-badge)
              (find-panel-instrument :battery-gauge)))
  (multiple-value-bind (nlbl nup) (network-get-state :force t)
    (multiple-value-bind (bpct bst) (battery-get-state :force t)
      (format t "  [INFO] Sysfs telemetry: net=~A (up=~S)  pwr=~S (~A)~%" nlbl nup bpct bst)
      (check "pure-sysfs network & power readers returned valid descriptors"
             (and (stringp nlbl) (stringp bst)))))

  ;; 2) Live headless wlroots session
  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (eng (session-engine session))
         (backend (session-backend session)))
    (unwind-protect
         (progn
           (pump session 4 0.015)

           ;; 2a) Push clickable Motif notification toast & capture screenshot
           (let ((clicked-p nil))
             (push-notification :app-name "lilac-mail"
                                :summary "Build Green on cl-LILAC/generix"
                                :body "All 15 daily-driver suites passing!"
                                :urgency :normal
                                :timeout-ms 15000
                                :action-fn (lambda () (setf clicked-p t)))
             (pump session 3 0.015)
             (check "push-notification activated top-right Motif toast texture"
                    (/= (engine-toast-texture eng) +hal-handle-null+))
             (check "Capture build/dogfood-1-toast-and-gauges.png"
                    (capture-png session "build/dogfood-1-toast-and-gauges.png"))

             ;; Click toast body to trigger action-fn & auto-dismiss
             (let* ((r (engine-toast-rect eng))
                    (cx (+ (truncate (aref r 0)) 80))
                    (cy (+ (truncate (aref r 1)) 32)))
               (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 1 0)
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 0 0)
               (pump session 3 0.015)
               (check "clicking notification toast invoked action-fn and dismissed toast"
                      (and clicked-p
                           (null (list-notifications))
                           (= (engine-toast-texture eng) +hal-handle-null+)))))

           ;; 2b) Session Lock via Super+Shift+l with passphrase check
           (setf (setting-value :lock-passphrase) "lilac")
           (hal-inject-key backend 0 #x6C #x41 +hal-key-pressed+)
           (hal-inject-key backend 0 #x6C #x41 +hal-key-released+)
           (pump session 3 0.015)
           (check "Super+Shift+l engaged Motif session lock screen"
                  (and (engine-locked-p eng)
                       (/= (engine-lock-texture eng) +hal-handle-null+)))
           (check "Capture build/dogfood-2-lock-screen.png"
                  (capture-png session "build/dogfood-2-lock-screen.png"))

           ;; Steady-state 0 B GC while locked
           (dotimes (i 2) (engine-tick eng :force-commit t))
           (let ((tot-gc 0))
             (dotimes (i 30) (incf tot-gc (engine-tick eng :force-commit t)))
             (check "30 steady-state locked frames allocate 0 GC bytes" (zerop tot-gc)))

           ;; Wrong passphrase stays locked
           (dolist (ch (coerce "bad" 'list))
             (hal-inject-key backend 0 (char-code ch) 0 +hal-key-pressed+)
             (hal-inject-key backend 0 (char-code ch) 0 +hal-key-released+))
           (hal-inject-key backend 0 #xFF0D 0 +hal-key-pressed+)
           (hal-inject-key backend 0 #xFF0D 0 +hal-key-released+)
           (pump session 3 0.015)
           (check "wrong passphrase rejected; session remains locked" (engine-locked-p eng))

           ;; Correct passphrase unlocks cleanly
           (dolist (ch (coerce "lilac" 'list))
             (hal-inject-key backend 0 (char-code ch) 0 +hal-key-pressed+)
             (hal-inject-key backend 0 (char-code ch) 0 +hal-key-released+))
           (hal-inject-key backend 0 #xFF0D 0 +hal-key-pressed+)
           (hal-inject-key backend 0 #xFF0D 0 +hal-key-released+)
           (pump session 3 0.015)
           (check "correct passphrase unlocked session cleanly" (not (engine-locked-p eng)))
           (setf (setting-value :lock-passphrase) "")

           ;; 2c) 60 steady-state frames with all 7 Front Panel gauges = 0 B GC
           (dotimes (i 3) (engine-tick eng :force-commit t))
           (let ((tot-gc 0))
             (dotimes (i 60) (incf tot-gc (engine-tick eng :force-commit t)))
             (check "60 steady-state frames with all 7 Front Panel gauges = 0 B GC"
                    (zerop tot-gc))))
      (destroy-desktop-session session)))

  (format t "~%=== Tier B Part 2 Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-dogfood-b2-tests)
