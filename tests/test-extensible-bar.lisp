;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-extensible-bar.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.bar-test
  (:use #:cl #:generix.ui #:generix.protocol #:generix.hal #:generix.windows
        #:generix.tier1 #:generix.front-panel #:generix.session #:generix.test-helpers))
(in-package #:generix.bar-test)

(defmacro check (name form) `(run-check ,name ,form))

(defvar *samples* 0)
(defvar *builds* 0)
(defclass trace-sparkline (ui-sparkline) ())
(defmethod ui-mouse-doc ((node trace-sparkline))
  (values "Frame samples" "Read history" "Splice samples" "Inspect samples"))

(defun build-sampler ()
  (incf *builds*)
  (make-instance 'ui-hstack :padding 2 :gap 4
                 :children
                 (list (make-instance 'ui-button :label "Sample" :id :sample
                                      :action (lambda (button) (declare (ignore button)) (incf *samples*)))
                       (make-instance 'ui-presentation-chip :label "NIL" :id :chip :object nil)
                       (make-instance 'trace-sparkline :weight 1 :id :trace :max 32
                                      :samples #(7 14 10 18 25 14 9 12 22 16 9 24 27 19 13 20)))))

(defun mount (fp name surface)
  (find-if (lambda (m) (and (eq surface (generix.front-panel::mount-surface m))
                            (eq name (instrument-name (generix.front-panel::mounted-item m)))
                            (generix.front-panel::active-mount-p m)))
           (generix.front-panel::panel-mounts fp)))

(defun find-node (root id)
  (if (equal id (ui-id root)) root
      (loop for child in (ui-active-children root) thereis (find-node child id))))

(defun pump (s)
  (dotimes (i 4) (session-step s :timeout-ms 10)))

(defun point-at (s x y)
  (hal-inject-pointer-motion (session-backend s) x y)
  (pump s))

(defun button (s which state &optional (mods 0))
  (hal-inject-pointer-button (session-backend s) which state mods)
  (pump s))

(defun click (s x y &optional (which 272) (mods 0))
  (point-at s x y) (button s which 1 mods) (button s which 0 mods))

(defun node-center (root id ox oy)
  (let ((node (or (find-node root id) (error "Missing control ~S" id))))
    (values (+ ox (ui-x node) (floor (ui-w node) 2))
            (+ oy (ui-y node) (floor (ui-h node) 2)))))

(defun bar-point (m id)
  (node-center (generix.front-panel::mount-root m) id
               (generix.front-panel::mount-x m) (generix.front-panel::mount-y m)))

(defun customizer-click (s win id)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win)))
    (multiple-value-bind (x y)
        (node-center root id (+ (surface-entry-x entry) (generix.ui::root-origin-x root))
                     (+ (surface-entry-y entry) (generix.ui::root-origin-y root)))
      (click s x y))))

(defun gc-gate (description count engine expected-commits fn)
  (dotimes (i 24) (funcall fn))
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)) (frames (engine-frame-count engine)))
    (dotimes (i count) (funcall fn))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "~A, ~D calls, ~D B, ~D commits" description count bytes (- (engine-frame-count engine) frames))
             (and (zerop bytes) (= expected-commits (- (engine-frame-count engine) frames)))))))

(defun capture (s)
  (multiple-value-bind (bytes w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (check "Read the composited 1360 x 800 wlroots output" (and bytes (= w 1360) (= h 800)))
    (assert (> (distinct-octet-count bytes) 64))
    (write-rgba-png "build/extensible-bar-demo.png" bytes w h)))

(defun legacy-plugin-test (s)
  (let* ((clicks 0)
         (item (define-panel-instrument :late-instrument :width 42 :after :gc-scope
                 :render-fn (lambda (inst canvas x y w h engine state theme)
                              (declare (ignore inst engine state theme))
                              (generix.canvas:canvas-fill-rect canvas x y w h #x448a64ff))
                 :click-fn (lambda (inst engine state) (declare (ignore inst engine state)) (incf clicks)))))
    (pump s)
    (let ((box (find item (front-panel-hit-boxes (session-front-panel s))
                     :key #'generix.canvas:presentation-box-object)))
      (check "A late legacy instrument retains its insertion point and receives a real click"
             (and (eq item (second (member (find-panel-instrument :gc-scope) (list-panel-instruments))))
                  box (progn (click s (+ 4 (generix.canvas:presentation-box-x box))
                                    (+ 4 (generix.canvas:presentation-box-y box)))
                             (= clicks 1)))))))

(defun exercise (s)
  (let* ((fp (session-front-panel s)) (eng (session-engine s))
         (item (define-bar-widget :frame-sampler :builder 'build-sampler :width 216
                                 :doc "Capture frame samples"
                                 :drawer-fn (lambda ()
                                              (make-instance 'ui-vstack :children
                                                (list (make-instance 'ui-toggle :id :live :label "Record samples")
                                                      (make-instance 'ui-presentation-chip :label "Sample history"
                                                                     :object #(7 14 10 18 25 14 9 12)))))))
         (top (define-bar-widget :build-state :bar :top-strip :width 105
                                :builder (lambda () (make-instance 'ui-toggle :id :build :label "Recording")))))
    (setf (setting-value :chrome-mode) :front-panel+top-strip)
    (pump s)
    (let* ((m (mount fp :frame-sampler :front-panel)) (tm (mount fp :build-state :top-strip))
           (root (generix.front-panel::mount-root m)) (chip (find-node root :chip)))
      (check "Custom subtree and legacy instruments share the live bar registry"
             (and (= 1 *builds*) (member item (list-bar-items)) (member top (list-bar-items))
                  (every #'find-panel-instrument '(:gc-scope :worker-leds :side2-agents :hook-breaker
                                                  :clock-display :audio-gauge :network-badge :battery-gauge))))
      (setf (ui-samples (find-node root :trace)) #(7 14 10 18 25 14 9 12 22 16 9 24 27 19 13 20))
      (check "External toolkit invalidation schedules a Front Panel repaint" (front-panel-dirty-p fp))
      (pump s)
      (multiple-value-bind (x y) (bar-point m :sample)
        (click s x y)
        (check "Button activates on release" (= 1 *samples*))
        (button s 272 1) (point-at s 12 300) (button s 272 0)
        (check "Captured release outside cancels activation" (= 1 *samples*)))
      (multiple-value-call #'point-at s (bar-point m :trace))
      (check "Hover uses the custom subclass's mouse documentation"
             (and (eq (find-node root :trace) (ui-hovered-node root))
                  (equal "Read history" (front-panel-mouse-doc-left fp))))
      (multiple-value-bind (x y) (bar-point m :chip)
        (let ((box (front-panel-hit-test fp x y)))
          (check "A NIL presentation still owns its hit box"
                 (and box (null (generix.canvas:presentation-box-object box)) (ui-object-bound-p chip))))
        (setf (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))) :before)
        (click s x y 273 #x40)
        (check "Super+right click inspected the actual NIL object"
               (null (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))
        (click s x y 274)
        (check "Middle click spliced the presentation into the Listener"
               (search "(%obj " (generix.apps:listener-app-input-buffer (native-window-app (session-listener-win s))))))
      (let* ((entry (window-entry (session-inspector-win s))) (before *samples*))
        (unwind-protect
             (progn
               (engine-set-fullscreen eng (surface-entry-id entry) t)
               (pump s)
               (multiple-value-bind (x y) (bar-point m :sample)
                 (check "Fullscreen covers both retained and legacy panel targets"
                        (and (fullscreen-at-point eng x y)
                             (null (generix.session::%overlay-at-point s x y))))
                 (click s x y))
               (check "Covered button receives no click" (= before *samples*)))
          (engine-set-fullscreen eng (surface-entry-id entry) nil)
          (pump s)))
      (multiple-value-call #'click s (bar-point tm :build))
      (check "Top strip routes to its own retained control"
             (ui-value (find-node (generix.front-panel::mount-root tm) :build)))
      (click s (+ (generix.front-panel::mount-x m) 12) (- (generix.front-panel::mount-y m) 7))
      (let* ((drawer (mount fp :frame-sampler :drawer)) (root (generix.front-panel::mount-root drawer)))
        (multiple-value-call #'click s (bar-point drawer :live))
        (check "Retained drawer toggles and stays open" (and (ui-value (find-node root :live))
                                                            (eq item (front-panel-open-drawer fp)))))
      (front-panel-close-drawers fp)
      (let ((win (invoke-command 'open-bar-customizer nil)))
        (engine-set-floating eng (surface-entry-id (window-entry win)) t :x 390 :y 90 :width 540 :height 445)
        (pump s)
        (customizer-click s win '(:frame-sampler :inspect))
        (check "Customizer inspects the registered item"
               (eq item (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))
        (invoke-command 'focus-window (window-entry win)) (pump s)
        (customizer-click s win '(:frame-sampler :enabled))
        (check "Customizer hides the live item" (not (mount fp :frame-sampler :front-panel)))
        (customizer-click s win '(:frame-sampler :enabled))
        (check "Customizer remounts the item" (mount fp :frame-sampler :front-panel))
        (let ((old (generix.front-panel::mount-x (mount fp :frame-sampler :front-panel))))
          (customizer-click s win '(:frame-sampler :right))
          (check "Customizer moves the item right on screen"
                 (< old (generix.front-panel::mount-x (mount fp :frame-sampler :front-panel))))
          (customizer-click s win '(:frame-sampler :left))
          (check "Moving left restores the previous screen position"
                 (= old (generix.front-panel::mount-x (mount fp :frame-sampler :front-panel)))))
        (uiop:with-temporary-file (:pathname path :type "sexp" :stream temp)
          (close temp)
          (let ((saved (export-bar-layout path)))
            (set-bar-item-enabled :gc-scope nil)
            (apply-bar-layout path)
            (check "Readable layout file round-trips order and visibility" (equal saved (export-bar-layout)))
            (check "Invalid layout is rejected without partial mutations"
                   (and (handler-case (progn (apply-bar-layout '(:bar-layout 1 ((:gc-scope :bad :left 0 t)))) nil)
                          (error () t))
                        (equal saved (export-bar-layout))))
            (with-open-file (out path :direction :output :if-exists :supersede)
              (write-line "#.(error \"reader evaluation\")" out))
            (check "Layout reader rejects dispatch syntax"
                   (handler-case (progn (apply-bar-layout path) nil)
                     (error (e) (search "Invalid layout syntax" (princ-to-string e)))))
            (delete-file path)))
        (uiop:with-temporary-file (:pathname config :type "lisp" :stream out)
          (close out)
          (generix.settings:export-user-config config)
          (set-bar-item-enabled :worker-leds nil)
          (generix.settings:load-user-config config)
          (check "Loading a Settings Studio config restores the bar preferences"
                 (bar-item-enabled-p (find-panel-instrument :worker-leds))))
        (let* ((mounted (mount fp :frame-sampler :front-panel)) (n *builds*))
          ;; Exercise actual source redefinition while roots and an input callback are live.
          (load (asdf:system-relative-pathname :generix "lisp/front-panel.lisp") :verbose nil)
          (check "Live system reload completed" (invoke-command 'reload-generix nil))
          (sb-ext:gc :full t)
          (pump s)
          (check "Reload preserved the mounted tree, preferences and builder count"
                 (and (eq mounted (mount fp :frame-sampler :front-panel)) (= n *builds*))))
        ;; Let the timed hot-reload notification expire before measuring the idle desktop.
        (loop repeat 500 while (generix.notifications:list-notifications)
              do (session-step s :timeout-ms 20)
              finally (assert (null (generix.notifications:list-notifications))))
        (multiple-value-call #'point-at s (bar-point (mount fp :frame-sampler :front-panel) :trace))
        (let ((m (mount fp :frame-sampler :front-panel)))
          (click s (+ (generix.front-panel::mount-x m) 12) (- (generix.front-panel::mount-y m) 7))
          (multiple-value-call #'point-at s (bar-point m :trace)))
        (check "Screenshot includes the retained drawer and both desktop bars"
               (and (mount fp :frame-sampler :drawer) (mount fp :build-state :top-strip)))
        (capture s)
        (gc-gate "Committed frames with the retained Front Panel" 60 eng 60 (lambda () (engine-tick eng :force-commit t)))
        (gc-gate "Idle workspace with the customizer and widgets mounted" 4096 eng 0
                 (lambda () (session-step s :timeout-ms 0)))
        (let ((old (mount fp :frame-sampler :front-panel)))
          (multiple-value-call #'point-at s (bar-point old :sample))
          (button s 272 1)
          (define-bar-widget :frame-sampler :builder (lambda () (make-instance 'ui-label :label "Reloaded")))
          (button s 272 0)
          (check "Replacing a captured definition cancels the press and installs a fresh subtree"
                 (and (= *samples* 1) (not (eq old (mount fp :frame-sampler :front-panel)))
                      (null (generix.front-panel::captured-mount fp)))))
        (remove-bar-widget :frame-sampler)
        (pump s)
        (check "Unregister removes the live tree and keeps the legacy registry"
               (and (not (mount fp :frame-sampler :front-panel)) (find-panel-instrument :gc-scope)))))))

(defun host-widget-contrast-test ()
  (let* ((w (make-instance 'generix.bar-widgets::host-widget :id :host-test :width 244 :zones :both))
         (canvas (generix.canvas:make-rgba-canvas 244 64)))
    (unwind-protect
         (progn
           (setf (generix.bar-widgets::snapshot w)
                 '(:cpu 42 :gpu 18 :ram 63 :disk 51
                   :processes (("sbcl" 42 18) ("chrome" 12 31) ("side2d" 3 4))))
           (generix.bar-widgets::format-host w)
           (dolist (name '(:motif-broica :motif-indigo :motif-crimson :motif-obsidian :motif-parchment))
             (let* ((th (generix.theme:find-theme name))
                    (bg (generix.theme:theme-well-base th))
                    (bg-l (+ (* 299 (ldb (byte 8 24) bg))
                             (* 587 (ldb (byte 8 16) bg))
                             (* 114 (ldb (byte 8 8) bg))))
                    (sap (generix.canvas:canvas-sap canvas))
                    (max-diff 0))
               (generix.canvas:canvas-clear canvas 0)
               (generix.bar-widgets:bar-widget-render w canvas 0 0 244 64 th nil)
               ;; Sample both the percentage values column (x 28..54) and process list (x 88..230).
               (loop for py from 4 below 60 do
                 (loop for px in (append (loop for x from 28 below 54 collect x)
                                         (loop for x from 88 below 220 collect x))
                       for off = (* 4 (+ px (* py 244)))
                       for b = (sb-sys:sap-ref-8 sap off)
                       for g = (sb-sys:sap-ref-8 sap (+ off 1))
                       for r = (sb-sys:sap-ref-8 sap (+ off 2))
                       for l = (+ (* 299 r) (* 587 g) (* 114 b))
                       do (setf max-diff (max max-diff (abs (- l bg-l))))))
               (check (format nil "Host activity text has high luminance contrast on ~A (delta=~D)" name max-diff)
                 (> max-diff 90000)))))
      (generix.canvas:destroy-rgba-canvas canvas))))

(with-checks ("Extensible bar")
  (let ((session (make-workspace-session :headless-p t :nested-p nil :width 1360 :height 800)))
    (unwind-protect (progn (host-widget-contrast-test) (exercise session) (legacy-plugin-test session))
      (destroy-desktop-session session))))
