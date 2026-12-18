;;;; Activity Monitor v2 + promoted generix.ui telemetry/table widget tests.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-activity-monitor.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.activity-monitor-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:am #:generix.process-inspector)))
(in-package #:generix.activity-monitor-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun toolkit-widget-tests ()
  (let* ((sorted-by nil)
         (tbl (make-instance 'ui-table
                :headers '("A" "B" "C")
                :column-weights '(1 1 2)
                :sort-keys '(:a :b :c)
                :sort-key :a
                :sort-ascending t
                :on-sort (lambda (k) (setf sorted-by k))
                :rows '((:r1 "1" "2" "three"))))
         (meter (make-instance 'ui-bar-meter :text "CPU" :value 64 :max 100 :readout "64%"))
         (spark (make-instance 'ui-sparkline :title "SCOPE" :readout "42%"
                               :samples #(10 20 42) :secondary-samples #(3 8 12) :max 100)))
    (ui-layout tbl 0 0 400 100)
    (ui-handle-pointer tbl :press 150 8 272 0)
    (check "Weighted ui-table header click resolves middle column sort key"
      (eq sorted-by :b))
    (ui-handle-pointer tbl :press 320 8 272 0)
    (check "Weighted ui-table header click resolves wide trailing column"
      (eq sorted-by :c))
    (multiple-value-bind (mw mh) (ui-measure meter 300 40)
      (check "ui-bar-meter reports valid positive geometry"
        (and (>= mw 120) (>= mh 20))))
    (check "Enhanced ui-sparkline stores secondary trace and overlay text"
      (and (string= "SCOPE" (spark-title spark))
           (string= "42%" (spark-readout spark))
           (= 3 (length (ui-secondary-samples spark)))))
    (let ((nav-tbl (make-instance 'ui-table :rows '((:one "1") (:two "2") (:three "3")))))
      (table-move-selection nav-tbl 1)
      (table-move-selection nav-tbl 1)
      (check "table-move-selection steps cleanly across rows and clamps"
        (and (eq :two (ui-value nav-tbl))
             (progn (table-move-selection nav-tbl 1) (eq :three (ui-value nav-tbl)))
             (progn (table-move-selection nav-tbl -1) (eq :two (ui-value nav-tbl))))))))

(defun cpu-interval-tests ()
  ;; Supply the same rows as parse-proc-stat without touching procfs or sleeping.
  (let ((tel (am:make-host-telemetry)))
    (flet ((sample (total idle &optional ticks (start 1))
             (let ((rows (when total
                           (cons (list "cpu" total idle 0)
                                 (loop for i below 4
                                       collect (list (format nil "cpu~D" i)
                                                     (floor total 4) (floor idle 4) 0)))))
                   (proc (when ticks
                           (make-instance 'am:os-process :pid 41 :start start
                                          :total-ticks ticks :delta-cpu 999d0))))
               (am::sample-cpu-telemetry tel rows (when proc (list proc)))
               (when proc (am:process-delta-cpu proc)))))
      (check "First process survey has no delta"
        (null (sample 1000 500 10)))
      (let ((baseline (am::telemetry-prev-proc-ticks tel)))
        (sample 1200 600)
        (sample 1300 680)
        (check "Host-only samples update CPU without replacing the process table"
          (and (eq baseline (am::telemetry-prev-proc-ticks tel))
               (= 20 (am:telemetry-cpu-pct tel)))))
      ;; 4 cores x 50 ticks / 400 total = 50%. Using the last 100 gives 200%.
      (check "Returning to Processes uses the entire survey interval"
        (and (= 50d0 (sample 1400 720 60))
             (= 60 (am:telemetry-cpu-pct tel))))
      (check "Next survey advances the pair and allows multithreaded CPU"
        (= 200d0 (sample 1500 760 110)))
      (check "PID reuse starts a new baseline"
        (and (null (sample 1600 800 120 2))
             (= 40d0 (sample 1700 840 130 2))))
      (sample 20 4)
      (check "A host-only counter reset invalidates the old interval even after catch-up"
        (and (null (sample 1800 900 140 2))
             (= 80d0 (sample 1900 950 160 2))))
      (check "Missing aggregate and zero elapsed ticks suppress stale percentages"
        (and (null (sample nil nil 170 2))
             (null (sample 2000 1000 180 2))
             (null (sample 2000 1000 180 2))
             (= 40d0 (sample 2100 1050 190 2)))))))

(defun telemetry-and-filter-tests ()
  (let* ((self-pid (sb-posix:getpid))
         (self (am:read-process self-pid)))
    (check "read-process captures ppid, threads, nice, vsize, and total-ticks"
      (and self
           (integerp (am:process-ppid self))
           (>= (am:process-threads self) 1)
           (integerp (am:process-nice self))
           (plusp (am:process-vsize self))
           (>= (am:process-total-ticks self) 0)))
    (let ((detail (am:read-process-detail self)))
      (check "read-process-detail inspects self FDs, memory maps, tasks, and cmdline"
        (and (= self-pid (am::process-detail-pid detail))
             (plusp (length (am::process-detail-fds detail)))
             (plusp (length (am::process-detail-maps detail)))
             (plusp (length (am::process-detail-tasks detail)))
             (typep (first (am::process-detail-fds detail)) 'am:process-fd)
             (typep (first (am::process-detail-maps detail)) 'am:process-map)
             (typep (first (am::process-detail-tasks detail)) 'am:process-thread))))
    (check "Safe Lisp predicate filter evaluates numeric and boolean queries"
      (and (am:process-matches-filter-p self (format nil "(= pid ~D)" self-pid))
           (not (am:process-matches-filter-p self "(= pid 0)"))
           (am:process-matches-filter-p self "(and (> rss 0) (>= threads 1))")
           (am:process-matches-filter-p self (format nil "(search ~S name)" (subseq (am:process-name self) 0 (min 2 (length (am:process-name self))))))))
    (check "Lisp predicate filter rejects reader dispatch macros safely"
      (multiple-value-bind (pred note) (am:compile-process-filter "(#.(error \"boom\"))")
        (and (functionp pred) (stringp note) (funcall pred self))))
    (let ((tel (am:make-host-telemetry)))
      (am:sample-host-telemetry tel (list self))
      (sleep 0.06)
      (am:sample-host-telemetry tel (list self))
      (check "Host telemetry samples CPU cores, RAM, and SBCL runtime"
        (and (plusp (length (am:telemetry-core-pcts tel)))
             (plusp (am:telemetry-mem-total-kib tel))
             (plusp (am:telemetry-sbcl-used-bytes tel))
             (plusp (length (am:telemetry-sbcl-threads tel)))
             (typep (first (am:telemetry-sbcl-threads tel)) 'am:lisp-thread-entry))))
    (let* ((groups (am:scan-device-tree))
           (all-devs (loop for (nil . ds) in groups append ds)))
      (check "Linux /sys device tree enumerates typed hw-device presentations"
        (and (= 5 (length groups))
             (plusp (length all-devs))
             (typep (first all-devs) 'am:hw-device)
             (eq 'am:hw-device (present-object (first all-devs))))))))

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun compositor-tests (s)
  (let* ((win (invoke-command 'am:open-process-inspector nil))
         (app (native-window-app win))
         (tabs (first (ui-children (ui-app-root app))))
         (pt (am::process-table app)))
    ;; Select current SBCL process so drill-down has rich live FDs, maps, and threads
    (let ((self-row (find (sb-posix:getpid) (ui-children pt)
                          :key (lambda (n) (am:process-pid (ui-object n))))))
      (when self-row (generix.ui::activate self-row)))
    (am:sort-processes app :rss)
    (let ((self-obj (find (sb-posix:getpid) (am::processes app) :key #'am:process-pid)))
      (when self-obj (am::jump-to-process app self-obj)))
    (pump s 6)
    (check "Processes tab populates table and drill-down overview/FDs/Maps/Threads"
      (and (plusp (length (ui-rows pt)))
           (plusp (length (ui-rows (am::detail-overview-table app))))
           (plusp (length (ui-rows (am::detail-fds-table app))))
           (plusp (length (ui-rows (am::detail-maps-table app))))
           (plusp (length (ui-rows (am::detail-threads-table app))))))
    (capture s "build/activity-v2-processes.png")
    ;; Exercise Tree View toggle
    (am::toggle-tree-mode app)
    (pump s 4)
    (check "Tree View toggle switches visibility to ancestry ui-tree"
      (and (am::tree-mode-p app)
           (ui-visible-p (am::process-tree-scroller app))
           (not (ui-visible-p (am::process-table-scroller app)))
           (plusp (length (ui-rows (am::process-tree-widget app))))))
    (am::toggle-tree-mode app)
    ;; Tab 2: Hardware Telemetry (sample a few ticks so scopes have live curves)
    (setf (ui-selected-index tabs) 2)
    (dotimes (i 4)
      (sleep 0.04)
      (am:sample-host-telemetry (am::app-telemetry app))
      (am::update-telemetry-widgets app))
    (pump s 6)
    (check "Hardware tab builds per-core LED matrix and telemetry scopes"
      (plusp (length (am::hw-core-meters app))))
    (capture s "build/activity-v2-hardware.png")
    ;; Tab 3: Device Tree
    (setf (ui-selected-index tabs) 3)
    (pump s 6)
    (let ((first-dev (loop for (nil . ds) in (am::app-device-groups app) when ds return (first ds))))
      (when first-dev
        (setf (ui-value (am::device-tree-widget app)) first-dev)
        (am::update-device-detail app)))
    (pump s 6)
    (check "Devices tab populates sysfs tree and selected device attributes"
      (and (plusp (length (ui-rows (am::device-tree-widget app))))
           (plusp (length (ui-rows (am::device-detail-table app))))))
    (capture s "build/activity-v2-devices.png")
    ;; Tab 4: Lisp VM
    (setf (ui-selected-index tabs) 4)
    (am::run-vm-gc app)
    (pump s 6)
    (check "Lisp VM tab lists live SBCL threads and runs Full GC cleanly"
      (and (plusp (length (ui-rows (am::vm-threads-table app))))
           (search "Full GC complete" (ui-label-text (am::vm-status-label app)))))
    (capture s "build/activity-v2-lisp-vm.png")
    ;; Keyboard-first shortcuts: '1' -> Processes, '/' -> focus filter, Esc -> unfocus, 't' -> tree, '3' -> Hardware
    (let ((eng (session-engine s)))
      (app-handle-key app win eng 0 #x31 0 1) ;; '1'
      (check "Key '1' jumps to Processes tab" (= 0 (ui-selected-index tabs)))
      (app-handle-key app win eng 0 #x2f 0 1) ;; '/'
      (check "Key '/' focuses the process filter input"
        (eq (am::process-filter-input app) (ui-focused-node (ui-app-root app))))
      (app-handle-key app win eng 0 #xff1b 0 1) ;; Escape
      (check "Escape unfocuses empty filter back to process table"
        (not (eq (am::process-filter-input app) (ui-focused-node (ui-app-root app)))))
      (app-handle-key app win eng 0 #x74 0 1) ;; 't'
      (check "Key 't' toggles Tree View" (am::tree-mode-p app))
      (app-handle-key app win eng 0 #x74 0 1) ;; 't' back to flat
      (app-handle-key app win eng 0 #x33 0 1) ;; '3'
      (check "Key '3' jumps to Hardware tab" (= 2 (ui-selected-index tabs)))
      (app-handle-key app win eng 0 #x31 0 1) ;; back to Processes
      (pump s 4))
    ;; Strict 0 B idle allocation gate
    (generix.notifications:dismiss-notification :all)
    (sb-ext:gc :full t)
    (pump s 12)
    (dotimes (i 60) (session-step s :timeout-ms 0))
    (let* ((root (ui-app-root app))
           (paints-before (ui-paint-count root))
           (bytes-before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (check "4096 idle session steps allocate 0 B with 0 repaints"
          (and (zerop bytes) (= paints-before (ui-paint-count root))))))))

(ensure-directories-exist "build/")
(with-checks ("Activity Monitor v2")
  (toolkit-widget-tests)
  (cpu-interval-tests)
  (telemetry-and-filter-tests)
  (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
    (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect (compositor-tests s) (destroy-desktop-session s))))
(format t "~&Activity Monitor v2 checks passed.~%")
