;;;; Regression tests for Generix HAL event-ring drain safety, native app
;;;; input/render fault isolation, rate-limiting, and 0 B steady-state idle.
;;;; Run from repo root:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;     sbcl --noinform --non-interactive --load tests/test-input-fault-guard.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.input-fault-guard-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.overlay #:generix.windows #:generix.ui #:generix.session #:generix.test-helpers))
(in-package #:generix.input-fault-guard-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; Test Widgets & Apps (Healthy + Deliberately Broken)
;;; ---------------------------------------------------------------------------

(defclass probe-widget (ui-node)
  ((motions :initform 0 :accessor probe-motions)
   (presses :initform 0 :accessor probe-presses)
   (releases :initform 0 :accessor probe-releases)
   (keys :initform 0 :accessor probe-keys)
   (renders :initform 0 :accessor probe-renders)
   (fail-motion-p :initarg :fail-motion-p :initform nil :accessor probe-fail-motion-p)
   (fail-press-p :initarg :fail-press-p :initform nil :accessor probe-fail-press-p)
   (fail-release-p :initarg :fail-release-p :initform nil :accessor probe-fail-release-p)
   (fail-cancel-p :initarg :fail-cancel-p :initform nil :accessor probe-fail-cancel-p)
   (fail-key-p :initarg :fail-key-p :initform nil :accessor probe-fail-key-p)
   (fail-render-p :initarg :fail-render-p :initform nil :accessor probe-fail-render-p)
   (fail-layout-p :initarg :fail-layout-p :initform nil :accessor probe-fail-layout-p)
   (capture-on-press-p :initarg :capture-on-press-p :initform nil :accessor probe-capture-on-press-p)))

(defmethod ui-measure ((w probe-widget) width height)
  (when (probe-fail-layout-p w)
    (funcall 'nonexistent-layout-fault-fn))
  (values (max 64 width) (max 64 height)))

(defmethod ui-render ((w probe-widget) canvas theme root)
  (declare (ignore canvas theme root))
  (when (probe-fail-render-p w)
    (funcall 'nonexistent-render-fault-fn))
  (incf (probe-renders w))
  nil)

(defmethod ui-handle-pointer ((w probe-widget) phase x y button mods)
  (declare (ignore x y button mods))
  (case phase
    (:motion
     (when (probe-fail-motion-p w)
       (funcall 'nonexistent-pointer-motion-fault-fn))
     (incf (probe-motions w))
     t)
    (:press
     (when (probe-fail-press-p w)
       (funcall 'nonexistent-pointer-press-fault-fn))
     (incf (probe-presses w))
     (if (probe-capture-on-press-p w)
         (values t w)
         t))
    (:release
     (when (probe-fail-release-p w)
       (funcall 'nonexistent-pointer-release-fault-fn))
     (incf (probe-releases w))
     t)
    (:cancel
     (when (probe-fail-cancel-p w)
       (funcall 'nonexistent-pointer-cancel-fault-fn))
     t)))

(defmethod ui-handle-key ((w probe-widget) kc ks mods state)
  (declare (ignore kc ks mods))
  (when (= state +hal-key-pressed+)
    (when (probe-fail-key-p w)
      (funcall 'nonexistent-key-fault-fn))
    (incf (probe-keys w))
    t))

(defclass probe-app (ui-window-app)
  ((widget :initarg :widget :reader probe-app-widget)))

(defun make-probe-window (session title &rest widget-initargs)
  (let* ((widget (apply #'make-instance 'probe-widget :focusable-p t widget-initargs))
         (app (make-instance 'probe-app :title title :widget widget)))
    (ui-attach (ui-app-root app) widget)
    (let ((win (make-native-lisp-window (session-engine session) app :title title :app-id "probe")))
      (push win (session-native-windows session))
      (engine-reconfigure-surfaces (session-engine session))
      (values win widget app))))

(defun window-center (win)
  (let ((e (window-entry win)))
    (values (+ (surface-entry-x e) (floor (surface-entry-width e) 2))
            (+ (surface-entry-y e) (floor (surface-entry-height e) 2)))))

(defun pump-guarded (session &optional (n 4))
  (dotimes (i n)
    (session-step-guarded session :timeout-ms 0)))

;;; ---------------------------------------------------------------------------
;;; Test Suite
;;; ---------------------------------------------------------------------------

(defun test-hal-ring-advance-on-unwind ()
  (load-hal-library "build/libhal_mock.so")
  (let ((be (make-c-hal-backend :headless-p t :width 800 :height 600 :refresh-hz 60)))
    (unwind-protect
         (progn
           (backend-start be)
           ;; Drain initial output-added / frame ticks
           (backend-drain-events be (lambda (ev str) (declare (ignore ev str)) nil))
           ;; Inject 3 distinct key events into the ring
           (hal-inject-key be 30 #x61 0 +hal-key-pressed+)
           (hal-inject-key be 31 #x62 0 +hal-key-pressed+)
           (hal-inject-key be 32 #x63 0 +hal-key-pressed+)
           (let ((seen nil)
                 (threw-p nil))
             (handler-case
                 (backend-drain-events
                  be
                  (lambda (ev str)
                    (declare (ignore str))
                    (when (= (event-kind ev) +hal-ev-key+)
                      (let ((ks (event-key-keysym ev)))
                        (push ks seen)
                        (when (= ks #x61)
                          (error "Simulated event #1 unwind"))))))
               (error () (setf threw-p t)))
             ;; Now drain again: #x61 MUST NOT replay; #x62 and #x63 MUST drain cleanly.
             (backend-drain-events
              be
              (lambda (ev str)
                (declare (ignore str))
                (when (= (event-kind ev) +hal-ev-key+)
                  (push (event-key-keysym ev) seen))))
             (let ((ordered (nreverse seen)))
               (check "HAL backend-drain-events advances off-read past failing event on unwind (no replay)"
                 (and threw-p
                      (equal ordered '(#x61 #x62 #x63)))))))
      (destroy-c-hal-backend be))))

(defun test-session-input-and-render-isolation ()
  (let ((s (make-workspace-session :library "build/libhal_mock.so"
                                   :nested-p nil :headless-p t
                                   :width 1280 :height 720
                                   :launch-listener-p nil
                                   :launch-inspector-p nil)))
    (unwind-protect
         (let ((be (session-backend s))
               (eng (session-engine s)))
           ;; 1. Exported symbol docstrings
           (check "New exported fault-guard symbols pass audit-exported-docstrings"
             (and (null (remove-if-not
                         (lambda (row)
                           (member (second row)
                                   '(native-window-fault-count
                                     native-window-render-faulted-p
                                     native-window-last-fault-message
                                     reset-native-window-faults
                                     session-fault-suppressed-count)))
                         (generix.workbench:audit-exported-docstrings
                          '(:generix.windows :generix.session))))))

           ;; 2. Create broken-input window + healthy sibling window
           (multiple-value-bind (broken-win broken-w)
               (make-probe-window s "Broken Input App"
                                  :fail-motion-p t
                                  :fail-press-p t
                                  :fail-key-p t)
             (multiple-value-bind (healthy-win healthy-w)
                 (make-probe-window s "Healthy Sibling App")
               (pump-guarded s 4)
               (multiple-value-bind (bx by) (window-center broken-win)
                 (multiple-value-bind (hx hy) (window-center healthy-win)
                   ;; Repro of live incident: burst of 20 pointer motions over broken app
                   ;; followed in the SAME batch by motion + click over healthy sibling!
                   (let ((faults-before (session-fault-count s))
                         (h-presses-before (probe-presses healthy-w))
                         (h-motions-before (probe-motions healthy-w)))
                     (dotimes (i 20)
                       (hal-inject-pointer-motion be (+ bx (mod i 5)) (+ by (mod i 3))))
                     (hal-inject-pointer-motion be hx hy)
                     (hal-inject-pointer-button be 272 1 0)
                     (hal-inject-pointer-button be 272 0 0)
                     (pump-guarded s 3)
                     (let ((faults-after (session-fault-count s))
                           (inc (first (session-incidents s))))
                       (check "Pointer-motion burst over broken ui-handle-pointer does not spin or wedge HAL ring"
                         (and (= faults-after (1+ faults-before))
                              (= (native-window-fault-count broken-win) 1)
                              inc
                              (equal (getf inc :condition) "UNDEFINED-FUNCTION")
                              (consp (getf inc :frames))))
                       (check "Healthy sibling still receives motion and click queued behind broken app events"
                         (and (> (probe-motions healthy-w) h-motions-before)
                              (= (probe-presses healthy-w) (1+ h-presses-before))))
                       ;; Subsequent idle steps MUST NOT replay the broken event or grow fault count
                       (pump-guarded s 10)
                       (check "No fault replay across subsequent session-step-guarded cycles"
                         (= (session-fault-count s) faults-after))))

                   ;; 3. Broken click + capture + broken :cancel must not leak capture or wedge input
                   (let ((faults-before (session-fault-count s)))
                     (setf (probe-fail-press-p broken-w) nil
                           (probe-capture-on-press-p broken-w) t
                           (probe-fail-motion-p broken-w) t
                           (probe-fail-cancel-p broken-w) t)
                     (reset-native-window-faults broken-win)
                     (hal-inject-pointer-motion be bx by)
                     (pump-guarded s 1)
                     ;; Reset cooldown so capture motion definitely invokes ui-handle-pointer
                     (reset-native-window-faults broken-win)
                     (hal-inject-pointer-button be 272 1 0)
                     (hal-inject-pointer-motion be (+ bx 4) (+ by 4))
                     (hal-inject-pointer-button be 272 0 0)
                     (pump-guarded s 3)
                     (check "Fault during captured motion + broken :cancel releases capture cleanly"
                       (and (null (generix.session::capture-window s))
                            (null (generix.session::capture-target s))
                            (> (session-fault-count s) faults-before))))

                   ;; 4. Broken ui-handle-key must not block global chords or sibling typing
                   (let ((faults-before (session-fault-count s))
                         (h-keys-before (probe-keys healthy-w)))
                     (setf (engine-focused-surface-id eng) (surface-entry-id (window-entry broken-win)))
                     (generix.session::%sync-focus-to-backend s)
                     (hal-inject-key be 30 #x61 0 +hal-key-pressed+)
                     (hal-inject-key be 30 #x61 0 +hal-key-released+)
                     ;; Global Super+j switches focus to healthy sibling
                     (hal-inject-key be 36 #x6A #x40 +hal-key-pressed+)
                     (hal-inject-key be 36 #x6A #x40 +hal-key-released+)
                     (hal-inject-key be 30 #x61 0 +hal-key-pressed+)
                     (hal-inject-key be 30 #x61 0 +hal-key-released+)
                     (pump-guarded s 4)
                     (check "Broken app-handle-key is isolated while global chords and sibling keys still work"
                       (and (> (session-fault-count s) faults-before)
                            (= (engine-focused-surface-id eng)
                               (surface-entry-id (window-entry healthy-win)))
                            (= (probe-keys healthy-w) (1+ h-keys-before)))))

                   ;; 5. Broken ui-measure/ui-layout still permits closing window via titlebar [CLOSE] box
                   (setf (probe-fail-layout-p broken-w) t)
                   (ui-invalidate (ui-app-root (native-window-app broken-win)) :layout t)
                   (let ((close-box (find "[CLOSE]" (native-window-hit-boxes broken-win)
                                          :key #'presentation-box-label :test #'string=)))
                     (check "Titlebar [CLOSE] hit-box is present on broken window" (not (null close-box)))
                     (when close-box
                       (let ((cx (+ (presentation-box-x close-box) 4))
                             (cy (+ (presentation-box-y close-box) 4)))
                         (hal-inject-pointer-motion be cx cy)
                         (hal-inject-pointer-button be 272 1 0)
                         (hal-inject-pointer-button be 272 0 0)
                         (pump-guarded s 3)))
                     (check "Clicking titlebar [CLOSE] closes a window even when ui-measure/ui-layout throws"
                       (not (native-window-live-p broken-win))))

                   ;; 6. Render fault quarantine, fallback frame, sibling rendering, and recovery
                   (multiple-value-bind (rwin rw)
                       (make-probe-window s "Broken Render App" :fail-render-p t)
                     (let ((faults-before (session-fault-count s))
                           (h-renders-before (probe-renders healthy-w)))
                       (setf (native-window-dirty-p healthy-win) t)
                       (pump-guarded s 6)
                       (let ((faults-after (session-fault-count s)))
                         (check "Render fault quarantines broken window after 1 fault and keeps sibling rendering"
                           (and (= faults-after (1+ faults-before))
                                (native-window-render-faulted-p rwin)
                                (not (native-window-dirty-p rwin))
                                (find "[CLOSE]" (native-window-hit-boxes rwin)
                                      :key #'presentation-box-label :test #'string=)
                                (> (probe-renders healthy-w) h-renders-before)))
                         ;; Further frames must NOT re-fault
                         (pump-guarded s 10)
                         (check "Quarantined render-faulted window does not loop on subsequent frames"
                           (= (session-fault-count s) faults-after))
                         ;; Quarantined render-faulted window must still allocate 0 B across idle steps
                         (generix.notifications:dismiss-notification :all)
                         (generix.motion:motion-clear-all)
                         (generix.tier1:engine-step-window-springs eng (+ (generix.motion::now-ms) 5000))
                         (pump-guarded s 20)
                         (let ((q-frames (engine-frame-count eng))
                               (q-bytes (settled-heap-bytes)))
                           (dotimes (i 512)
                             (session-step-guarded s :timeout-ms 0))
                           (let ((q-delta (- (settled-heap-bytes) q-bytes)))
                             (check (format nil "512 idle cycles with quarantined render-faulted window allocate ~D B"
                                            q-delta)
                               (and (zerop q-delta)
                                    (= (engine-frame-count eng) q-frames)
                                    (= (session-fault-count s) faults-after)))))
                         ;; Fixing the bug and resetting window faults restores rendering cleanly
                         (setf (probe-fail-render-p rw) nil)
                         (reset-native-window-faults rwin)
                         (setf (native-window-dirty-p rwin) t)
                         (pump-guarded s 3)
                         (check "Resetting faults after fixing render bug restores normal painting"
                           (and (not (native-window-render-faulted-p rwin))
                                (plusp (probe-renders rw))))))
                     (window-close-request rwin eng)
                     (setf (session-native-windows s) (remove rwin (session-native-windows s))))

                   ;; 7. Fault log/toast rate-limiting under rapid burst
                   (let ((faults-before (session-fault-count s))
                         (sup-before (session-fault-suppressed-count s)))
                     (dotimes (i 12)
                       (session-step-guarded s :step-fn (lambda (sess)
                                                          (declare (ignore sess))
                                                          (error "burst fault"))))
                     (check "Rapid fault burst increments fault count while rate-limiting logs/toasts"
                       (and (= (session-fault-count s) (+ faults-before 12))
                            (> (session-fault-suppressed-count s) sup-before))))

                   ;; 8. Strict 0 B steady-state idle allocation gate (4,096 session-step-guarded cycles)
                   (generix.notifications:dismiss-notification :all)
                   (generix.motion:motion-clear-all)
                   (generix.tier1:engine-step-window-springs eng (+ (generix.motion::now-ms) 5000))
                   (pump-guarded s 80)
                   (let ((frames-before (engine-frame-count eng))
                         (bytes-before (settled-heap-bytes)))
                     (dotimes (i 4096)
                       (session-step-guarded s :timeout-ms 0))
                     (let ((delta (- (settled-heap-bytes) bytes-before)))
                       (check (format nil "4096 idle session-step-guarded cycles allocate ~D B (frames +~D)"
                                      delta (- (engine-frame-count eng) frames-before))
                         (and (zerop delta)
                              (= (engine-frame-count eng) frames-before))))))))))
      (destroy-desktop-session s))))

(with-checks ("Input & Render Fault Guard")
  (test-hal-ring-advance-on-unwind)
  (test-session-input-and-render-isolation))
