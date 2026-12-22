;;;; Opt-in only, loaded by side2-integration.lisp after the private socket check.
;;;; SIDE2D=/path/to/side2d python3 tests/side2-integration.py --bench mock
;;;; Use --bench wlroots --ptys 46 --inject for a larger workspace with display input.
(defpackage #:generix.side2-switch-bench
  (:use #:cl #:generix.ui #:generix.session #:generix.windows #:generix.side2)
  (:local-nicknames (#:hal #:generix.hal) (#:mc #:generix.side2-ui)
                    (#:wb #:generix.workbench) (#:s #:generix.side2)))
(in-package #:generix.side2-switch-bench)

(defvar *texture* nil)
(defvar *uploads* 0)
(defvar *pixels* 0)
(defvar *inject* (uiop:getenvp "SIDE2_BENCH_INJECT"))

(defmethod hal:backend-upload-texture :after ((backend hal:c-hal-backend) id x y w h sap stride)
  (declare (ignore x y sap stride))
  (when (eql id *texture*)
    (incf *uploads*)
    (incf *pixels* (* w h))))

(defun now-us ()
  (multiple-value-bind (sec ns) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* sec 1000000) (floor ns 1000))))

(defun fixture ()
  ;; Keep an ordinary canonical-mode PTY alive for the one-character echo test.
  (let ((space (s::ask side2-create-space s::*ep* "Bench" :cwd s::*dir*)))
    (prog1
        (loop for i below (parse-integer (uiop:getenv "SIDE2_BENCH_PTYS"))
              for command = (format nil "printf 'session ~D\\n'; printf '%075d\\n' {1..29}; read -t 90 line" i)
              for tab = (s::ask side2-create-tab space :title (format nil "Tab ~D" i)
                                :argv (list "/bin/bash" "-c" command))
              collect (side2-pane-terminal (side2-tab-active-pane tab)))
      (s::pump))))

(defun press-row (session app term)
  (let* ((tree (mc::widget app :tree))
         (row (find (side2-terminal-pane term) (ui-children tree) :key #'ui-object))
         (root (ui-root-of row))
         (x (+ (ui-x row) 16)) (y (+ (ui-y row) 5)))
    (assert (eq row (ui-hit-test root x y)))
    (if *inject*
        (let ((entry (window-entry (generix.ui::root-window root)))
              (backend (session-backend session)))
          (hal:hal-inject-pointer-motion
           backend (float (+ (generix.tier1:surface-entry-x entry) (ui-draw-x row root) 16))
           (float (+ (generix.tier1:surface-entry-y entry) (ui-draw-y row root) 5)))
          (hal:hal-inject-pointer-button backend 272 1 0)
          (hal:hal-inject-pointer-button backend 272 0 0))
        (progn
          (ui-handle-pointer row :press x y 272 0)
          (ui-handle-pointer row :release x y 272 0)))))

(defun sample (session app term echo-p)
  (let* ((node (mc::widget app :terminal-view))
         (frames (side2-terminal-frames term))
         (paints (mc::term-full-paints node))
         (*uploads* 0) (*pixels* 0)
         (first nil) (ready nil)
         (bytes (sb-ext:get-bytes-consed))
         (start (now-us)))
    (if echo-p
        (assert (side2-send-terminal-text term "x"))
        (press-row session app term))
    (loop for step from 0
          until ready do
            (session-step session :timeout-ms (if (zerop step) 0 12))
            (when (> (- (now-us) start) 3000000)
              (error "Timed out waiting for ~D (picked ~S, frames ~D->~D, paints ~D->~D, uploads ~D, size ~S)"
                     (side2-object-id term) (eq term (mc::term-terminal node)) frames (side2-terminal-frames term)
                     paints (mc::term-full-paints node) *uploads* (mc::term-claimed-size app)))
            ;; Require a paint of this grid and a Workbench upload in addition
            ;; to the daemon's reply. A status-bar upload alone does not count.
            (when (and (eq term (mc::term-terminal node))
                       (> (side2-terminal-frames term) frames)
                       (> (mc::term-full-paints node) paints) (plusp *uploads*))
              (let ((key (mc::term-key node)) (size (mc::term-claimed-size app)))
                (when (= 2 (aref key mc::+tk-state+))
                  (unless first (setf first (- (now-us) start)))
                  (when (and size (= (first size) (aref key mc::+tk-cols+))
                             (= (second size) (aref key mc::+tk-rows+)))
                    (setf ready (- (now-us) start)))))))
    ;; Count follow-up paints without including them in the latency sample.
    (dotimes (i 6) (session-step session :timeout-ms 0))
    (list first ready *uploads* *pixels* (- (sb-ext:get-bytes-consed) bytes))))

(defun report (name samples)
  (format t "~&~A (~D samples, median/p95)~%" name (length samples))
  (loop for label in (if (eq name :echo)
                         '("echo painted (ms)" nil "uploads" "pixels" "bytes consed")
                         '("first live (ms)" "size confirmed (ms)" "uploads" "pixels" "bytes consed"))
        for index from 0
        for sorted = (sort (mapcar (lambda (row) (nth index row)) samples) #'<)
        for n = (length sorted) for divisor = (if (< index 2) 1000 1)
        when label do (format t "  ~A  ~,3F / ~,3F~%" label
                   (/ (+ (nth (floor (1- n) 2) sorted) (nth (floor n 2) sorted)) (* 2 divisor))
                   (/ (nth (1- (ceiling (* n 95) 100)) sorted) divisor))))

(let* ((generix.sound:*sound-player-command* nil)
       (generix.switchyard-app::*next-poll* most-positive-fixnum)
       (mc:*side2-names-persist-p* nil)
       (terms (fixture))
       (backend (uiop:getenv "SIDE2_BENCH"))
       (wlroots (string= backend "wlroots"))
       (session (make-workspace-session :library (if wlroots "build/libhal_wlroots.so"
                                                  "build/libhal_mock.so")
                                        :headless-p t :nested-p nil :width 1935 :height 2172
                                        :launch-listener-p nil :launch-inspector-p nil)))
  (unwind-protect
       (flet ((pump () (dotimes (i 12) (session-step session :timeout-ms 2))))
         (format t "~&Switch input through ~A~%" (if *inject* "display backend" "row handler"))
         (setf (generix.session::next-widget-poll session) most-positive-fixnum)
         (generix.theme:set-active-theme :motif-obsidian)
         (setf (generix.protocol:setting-value :side2-sidebar-width) 290)
         (pump)
         (let* ((hal (session-backend session)) (heads (copy-tree (hal:backend-probe-outputs hal))))
           (setf (getf (first heads) :scale) 1.25f0)
           (hal:backend-apply-output-config hal heads))
         (pump)
         (let* ((win (generix.protocol:invoke-command 'generix.protocol:open-workbench nil))
                (wb (native-window-app win)))
           (wb:select-mode wb :side2)
           (setf (wb:drawer-open-p wb) nil)
           (pump)
           (let ((app (mc::%workbench-side2-mc wb)))
             (setf (mc::auto-claim-p app) t)
             (mc:set-side2-active-view app :terminal)
             (generix.notifications:dismiss-notification :all)
             (dolist (mode '(:full :compact :echo))
               (mc:set-side2-compact-chrome app (eq mode :compact))
               (pump)
               (let ((node (mc::widget app :terminal-view))
                     (*texture* (generix.tier1:surface-entry-texture-id (window-entry win))))
                 (format t "~&~A ~A ~Dx~D widget at ~,2Fx, ~D PTYs~%" backend mode (ui-w node) (ui-h node)
                         (/ (generix.canvas:canvas-scale-fp (native-window-canvas win)) 65536)
                         (length terms))
                 (report mode
                         (loop for i below 44
                               for term = (if (eq mode :echo) (mc::term-terminal node)
                                              (if (oddp i) (second terms) (third terms)))
                               for sample = (sample session app term (eq mode :echo))
                               when (>= i 4) collect sample)))))))
    (destroy-desktop-session session)))
