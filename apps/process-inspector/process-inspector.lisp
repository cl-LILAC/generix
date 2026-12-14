;;;; Generix Activity Monitor v2 ("Process, Hardware, Device Tree & Lisp VM Monitor").
;;;; Pure Common Lisp over /proc, /sys, pidfd, lilac-init v0, and SBCL internals.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :generix.process-inspector)
    (let ((dir (or *load-truename* *compile-file-truename*)))
      (when dir
        (load (merge-pathnames "telemetry.lisp" dir))
        (load (merge-pathnames "device-tree.lisp" dir))))))

(in-package #:generix.process-inspector)

;;; ---------------------------------------------------------------------------
;;; Custom Input Subclass
;;; ---------------------------------------------------------------------------

(defclass process-filter (ui-text-input)
  ((app :initarg :app :reader filter-app)))

;;; ---------------------------------------------------------------------------
;;; Activity Monitor Application Class
;;; ---------------------------------------------------------------------------

(defvar *active-monitors* nil
  "Live PROCESS-INSPECTOR-APP instances participating in periodic polling.")
(defvar *poll-interval-ms* 1500
  "Refresh interval in milliseconds when live polling is enabled.")

(defclass process-inspector-app (ui-window-app)
  (;; Process table state (slot names preserved for compatibility)
   (processes :initform nil :accessor processes)
   (sort-key :initform :pid :accessor sort-key)
   (ascending :initform t :accessor ascending-p)
   (tree-mode-p :initform nil :accessor tree-mode-p)
   (live-p :initform t :accessor live-p)
   (next-poll-tick :initform 0 :accessor next-poll-tick)
   (table :reader process-table)
   (proc-tree :reader process-tree-widget)
   (table-scroller :reader process-table-scroller)
   (tree-scroller :reader process-tree-scroller)
   (tree-toggle-btn :reader tree-toggle-button)
   (live-toggle-btn :reader live-toggle-button)
   (live-led :initform (make-instance 'ui-status-led :id :live-led :state :ok :size 8)
             :reader live-led)
   (filter :reader process-filter-input)
   (status :initform (make-instance 'ui-label :id :status :font :mono-small :weight 1 :shrink-p t)
           :reader status-label)
   (terminate :reader terminate-button)
   (kill-btn :reader kill-button)
   (freeze-btn :reader freeze-button)
   (parent-btn :reader parent-button)
   (armed :initform nil :accessor armed)
   (armed-signal :initform nil :accessor armed-signal)
   ;; Process drill-down widgets
   (detail-cache :initform nil :accessor detail-cache)
   (detail-state-badge :initform (make-instance 'ui-badge :id :detail-state-badge :surface :pill
                                                :caption "IDLE" :color-role :muted
                                                :hint "Linux process state")
                       :reader detail-state-badge)
   (detail-header :initform (make-instance 'ui-label :id :detail-header :font :ui-bold :weight 1 :shrink-p t
                                           :text "Select a process to inspect")
                  :reader detail-header-label)
   (detail-sub :initform (make-instance 'ui-label :id :detail-sub :font :mono-small :shrink-p t :text "")
               :reader detail-sub-label)
   (detail-overview :reader detail-overview-table)
   (detail-children :reader detail-children-table)
   (detail-fds :reader detail-fds-table)
   (detail-maps :reader detail-maps-table)
   (detail-threads :reader detail-threads-table)
   ;; Services tab (index 1 — lilac-init v0)
   (services :initform (make-instance 'ui-table :id :services :fit-viewport-p t :min-w 260
                                      :headers '("Service" "State" "PID" "Restarts")
                                      :column-weights '(2 1 1 1))
             :reader service-table)
   (service-status :initform (make-instance 'ui-label :id :service-status :font :mono-small :weight 1 :shrink-p t)
                   :reader service-status)
   (service-reader :initarg :service-reader :initform #'read-init-services :reader service-reader)
   ;; Telemetry & Hardware tab (index 2)
   (telemetry :initform (make-host-telemetry) :reader app-telemetry)
   (mini-cpu-spark :reader mini-cpu-spark)
   (mini-mem-meter :reader mini-mem-meter)
   (mini-gpu-meter :reader mini-gpu-meter)
   (mini-sbcl-meter :reader mini-sbcl-meter)
   (hw-load-label :initform (make-instance 'ui-label :font :mono-small :color-role :muted :text "")
                  :reader hw-load-label)
   (hw-cpu-spark :reader hw-cpu-spark)
   (hw-mem-spark :reader hw-mem-spark)
   (hw-disk-spark :reader hw-disk-spark)
   (hw-net-spark :reader hw-net-spark)
   (hw-ram-meter :reader hw-ram-meter)
   (hw-swap-meter :reader hw-swap-meter)
   (hw-mem-detail :initform (make-instance 'ui-label :font :mono-small :color-role :muted :text "")
                  :reader hw-mem-detail)
   (hw-psi-cpu-meter :reader hw-psi-cpu-meter)
   (hw-psi-mem-meter :reader hw-psi-mem-meter)
   (hw-psi-io-meter :reader hw-psi-io-meter)
   (hw-cores-box :reader hw-cores-box)
   (hw-core-meters :initform nil :accessor hw-core-meters)
   (hw-gpu-meter :reader hw-gpu-meter)
   (hw-vram-meter :reader hw-vram-meter)
   (hw-gpu-spark :reader hw-gpu-spark)
   (hw-gpu-note :initform (make-instance 'ui-label :font :mono-small :color-role :muted :text "")
                :reader hw-gpu-note)
   (hw-thermals-box :reader hw-thermals-box)
   (hw-thermal-names :initform :uninitialized :accessor hw-thermal-names)
   (hw-thermal-meters :initform nil :accessor hw-thermal-meters)
   ;; Device Tree tab (index 3)
   (device-groups :initform nil :accessor app-device-groups)
   (device-tree :reader device-tree-widget)
   (device-status :initform (make-instance 'ui-label :font :mono-small :weight 1 :shrink-p t :text "")
                  :reader device-status-label)
   (device-detail-title :initform (make-instance 'ui-label :font :ui-bold :color-role :accent
                                                 :shrink-p t :text "Select a device")
                        :reader device-detail-title)
   (device-detail-table :reader device-detail-table)
   ;; Lisp VM tab (index 4)
   (vm-heap-spark :reader vm-heap-spark)
   (vm-heap-meter :reader vm-heap-meter)
   (vm-guard-led :initform (make-instance 'ui-status-led :id :vm-guard-led :state :ok :size 8)
                 :reader vm-guard-led)
   (vm-guard-badge :initform (make-instance 'ui-badge :id :vm-guard-badge :surface :pill
                                            :caption "ARMED" :color-role :ok
                                            :hint "Compositor layout isolation guard")
                   :reader vm-guard-badge)
   (vm-stats-label :initform (make-instance 'ui-label :font :mono-small :color-role :num :shrink-p t :text "")
                   :reader vm-stats-label)
   (vm-hooks-label :initform (make-instance 'ui-label :font :mono-small :color-role :ok :shrink-p t :text "")
                   :reader vm-hooks-label)
   (vm-runtime-label :initform (make-instance 'ui-label :font :mono-small :shrink-p t :text "")
                     :reader vm-runtime-label)
   (vm-status-label :initform (make-instance 'ui-label :font :mono-small :weight 1 :shrink-p t :text "")
                    :reader vm-status-label)
   (vm-threads-table :reader vm-threads-table))
  (:default-initargs :title "Activity Monitor"))

;;; ---------------------------------------------------------------------------
;;; Helpers & Cross-App Integration (Inspector, Splice, Agentic, Sound)
;;; ---------------------------------------------------------------------------

(defun selected-process (app)
  (if (tree-mode-p app)
      (let ((obj (ui-value (process-tree-widget app))))
        (when (typep obj 'os-process) obj))
      (let ((obj (ui-value (process-table app))))
        (when (typep obj 'os-process) obj))))

(defun inspect-object-now (obj)
  (when obj
    (invoke-command 'open-inspector nil)
    (invoke-command 'inspect-anything obj)))

(defun splice-object-now (obj)
  (when obj
    (let ((s generix.session:*active-session*))
      (when s
        (let ((win (invoke-command 'open-listener nil)))
          (when win
            (multiple-value-bind (ptype label) (present-object obj)
              (declare (ignore ptype))
              (generix.apps:listener-app-splice-object
               (generix.windows:native-window-app win) obj (or label (princ-to-string obj)))
              (ui-play-sound :eval))))))))

(defun present-to-agent-now (obj status-lbl)
  (when obj
    (let* ((pkg (find-package :generix.agentic))
           (fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
      (if (and fn (fboundp fn))
          (handler-case
              (progn (funcall fn obj)
                     (ui-play-sound :eval)
                     (when status-lbl
                       (setf (ui-label-text status-lbl)
                             (format nil "Sent ~A to Agent Desk" (nth-value 1 (present-object obj))))))
            (error (e)
              (when status-lbl (setf (ui-label-text status-lbl) (format nil "Agent send failed: ~A" e)))))
          (when status-lbl
            (setf (ui-label-text status-lbl) "Agentic subsystem not loaded"))))))

;;; ---------------------------------------------------------------------------
;;; Armed Signal Controls (SIGTERM / SIGKILL / Freeze / Thaw)
;;; ---------------------------------------------------------------------------

(defun disarm (app)
  (let* ((p (selected-process app))
         (eligible (signal-eligible-p p))
         (stopped (and p (string= (process-state p) "T"))))
    (setf (armed app) nil
          (armed-signal app) nil
          (ui-label-text (terminate-button app)) "SIGTERM"
          (ui-enabled-p (terminate-button app)) eligible
          (ui-label-text (kill-button app)) "SIGKILL"
          (ui-enabled-p (kill-button app)) eligible
          (ui-label-text (freeze-button app)) (if stopped "Thaw" "Freeze")
          (ui-enabled-p (freeze-button app)) eligible)))

(defun request-signal (app sig sig-name button)
  (let ((p (selected-process app)))
    (cond
      ((not (signal-eligible-p p)) (disarm app))
      ((and (same-process-p p (armed app)) (eql sig (armed-signal app)))
       (disarm app)
       (handler-case
           (progn
             (send-signal-to-process p sig sig-name)
             (ui-play-sound :rocker)
             (setf (ui-label-text (status-label app))
                   (format nil "Sent ~A to ~A [~D]" sig-name (process-name p) (process-pid p))))
         (error (e)
           (setf (ui-label-text (status-label app)) (princ-to-string e)))))
      (t
       (disarm app)
       (setf (armed app) p
             (armed-signal app) sig
             (ui-label-text button) (format nil "Confirm ~A ~D" sig-name (process-pid p)))
       (ui-play-sound :click)))))

(defun request-sigterm (app)
  (request-signal app sb-posix:sigterm "SIGTERM" (terminate-button app)))

(defun request-sigkill (app)
  (request-signal app sb-posix:sigkill "SIGKILL" (kill-button app)))

(defun toggle-freeze-process (app)
  (let ((p (selected-process app)))
    (when (signal-eligible-p p)
      (let* ((stopped (string= (process-state p) "T"))
             (sig (if stopped sb-posix:sigcont sb-posix:sigstop))
             (label (if stopped "SIGCONT" "SIGSTOP")))
        (handler-case
            (progn
              (send-signal-to-process p sig label)
              (ui-play-sound :rocker)
              (setf (ui-label-text (status-label app))
                    (format nil "Sent ~A to ~A [~D]" label (process-name p) (process-pid p)))
              (refresh-processes app))
          (error (e)
            (setf (ui-label-text (status-label app)) (princ-to-string e))))))))

;;; ---------------------------------------------------------------------------
;;; Process Tree Builder & Drill-Down Updater
;;; ---------------------------------------------------------------------------

(defun build-process-tree-rows (procs)
  (let ((by-pid (make-hash-table :test #'eql))
        (children-map (make-hash-table :test #'eql))
        (roots nil))
    (dolist (p procs) (setf (gethash (process-pid p) by-pid) p))
    (dolist (p procs)
      (let ((parent (gethash (process-ppid p) by-pid)))
        (if (and parent (/= (process-pid p) (process-ppid p)))
            (push p (gethash (process-ppid p) children-map))
            (push p roots))))
    (labels ((make-node (p)
               (let ((kids (sort (copy-list (gethash (process-pid p) children-map)) #'< :key #'process-pid)))
                 (list* p
                        (format nil "~A [~D]  ~A  ~,1F MiB~@[  ~,1F%~]"
                                (process-name p) (process-pid p) (process-state p)
                                (/ (process-rss p) 1048576d0) (process-delta-cpu p))
                        (mapcar #'make-node kids)))))
      (mapcar #'make-node (sort roots #'< :key #'process-pid)))))

(defun state-color-role (state)
  (cond ((string= state "R") :ok)
        ((string= state "D") :warn)
        ((string= state "T") :kw)
        ((string= state "Z") :err)
        (t nil)))

(defun update-process-detail (app &optional force-p)
  (let ((p (selected-process app))
        (badge (detail-state-badge app)))
    (unless p
      (setf (detail-cache app) nil
            (ui-badge-caption badge) "NONE"
            (ui-badge-color-role badge) :muted
            (ui-label-text (detail-header-label app)) "Select a process to drill down"
            (label-color-role (detail-header-label app)) nil
            (ui-label-text (detail-sub-label app)) "Click any row · Super+Right-Click for Object Inspector · Middle-Click to Splice"
            (ui-rows (detail-overview-table app)) nil
            (ui-rows (detail-children-table app)) nil
            (ui-rows (detail-fds-table app)) nil
            (ui-rows (detail-maps-table app)) nil
            (ui-rows (detail-threads-table app)) nil
            (ui-enabled-p (parent-button app)) nil)
      (return-from update-process-detail nil))
    (let* ((cached (detail-cache app))
           (detail (if (and (not force-p) cached (= (process-detail-pid cached) (process-pid p)))
                       cached
                       (setf (detail-cache app) (read-process-detail p))))
           (parent (find (process-ppid p) (processes app) :key #'process-pid))
           (kids (sort (remove-if-not (lambda (x) (= (process-ppid x) (process-pid p))) (processes app))
                       #'< :key #'process-pid))
           (role (state-color-role (process-state p))))
      (setf (ui-badge-caption badge) (process-state p)
            (ui-badge-color-role badge) (or role :muted)
            (ui-label-text (detail-header-label app))
            (format nil "~A [PID ~D]  ·  ~D thr  ·  Nice ~D"
                    (process-name p) (process-pid p) (process-threads p) (process-nice p))
            (label-color-role (detail-header-label app)) role
            (ui-label-text (detail-sub-label app))
            (format nil "RSS ~A   Live CPU ~:[—~;~:*~,1F%~]   Lifetime ~:[—~;~:*~,2F%~]   FDs ~D   Maps ~D"
                    (format-bytes-short (process-rss p))
                    (process-delta-cpu p) (process-cpu p)
                    (length (process-detail-fds detail))
                    (length (process-detail-maps detail)))
            (ui-enabled-p (parent-button app)) (not (null parent))
            (ui-label-text (parent-button app))
            (if parent (format nil "Parent ~D" (process-pid parent)) "No Parent"))
      (setf (ui-rows (detail-overview-table app))
            (list
             (list p "Command" (if (plusp (length (process-detail-cmdline detail)))
                                   (process-detail-cmdline detail)
                                   (format nil "[~A]" (process-name p))))
             (list p "Executable" (or (process-detail-exe detail) "—"))
             (list p "Working Dir" (or (process-detail-cwd detail) "—"))
             (list p "Cgroup" (if (plusp (length (process-detail-cgroup detail)))
                                  (process-detail-cgroup detail) "—"))
             (list p "Memory" (format nil "RSS ~A (Anon ~A / File ~A) · Swap ~A · VSize ~A"
                                      (format-bytes-short (* 1024 (process-detail-vm-rss-kib detail)))
                                      (format-bytes-short (* 1024 (process-detail-rss-anon-kib detail)))
                                      (format-bytes-short (* 1024 (process-detail-rss-file-kib detail)))
                                      (format-bytes-short (* 1024 (process-detail-vm-swap-kib detail)))
                                      (format-bytes-short (process-vsize p))))
             (list p "Disk I/O" (if (or (process-detail-io-read-bytes detail) (process-detail-io-write-bytes detail))
                                    (format nil "Read ~A   Write ~A"
                                            (format-bytes-short (process-detail-io-read-bytes detail))
                                            (format-bytes-short (process-detail-io-write-bytes detail)))
                                    "unavailable (permission)"))
             (list p "Ctx Switches" (format nil "Voluntary ~:D   Non-voluntary ~:D"
                                            (process-detail-vol-ctxt detail)
                                            (process-detail-nonvol-ctxt detail)))
             (list p "Identity" (format nil "UID ~D   PPID ~D   Start tick ~:D"
                                        (process-uid p) (process-ppid p) (process-start p)))))
      (setf (ui-rows (detail-children-table app))
            (loop for c in kids
                  collect (list c (process-pid c) (process-state c)
                                (format nil "~,1F MiB" (/ (process-rss c) 1048576d0))
                                (process-name c))))
      (setf (ui-rows (detail-fds-table app))
            (loop for fd in (process-detail-fds detail)
                  collect (list fd (fd-number fd) (string-downcase (symbol-name (fd-kind fd))) (fd-target fd))))
      (setf (ui-rows (detail-maps-table app))
            (loop for m in (process-detail-maps detail)
                  collect (list m (map-perms m) (format-bytes-short (map-size m)) (map-pathname m))))
      (setf (ui-rows (detail-threads-table app))
            (loop for th in (process-detail-tasks detail)
                  collect (list th (thread-tid th) (thread-state th) (thread-ticks th) (thread-name th)))))))

(defun jump-to-process (app target)
  (when target
    (setf (ui-value (process-table app)) target
          (ui-value (process-tree-widget app)) target)
    (disarm app)
    (update-process-detail app t)
    (ui-play-sound :click)))

;;; ---------------------------------------------------------------------------
;;; Process List Filtering, Sorting & Telemetry Sync
;;; ---------------------------------------------------------------------------

(defun update-telemetry-widgets (app &key (tab :all))
  "Update Activity Monitor telemetry widgets. When TAB is 0, 2, or 4, only refresh
that tab's widgets (plus the Processes mini-strip on tab 0) instead of hidden tabs."
  (let* ((tel (app-telemetry app))
         (cpu (telemetry-cpu-pct tel))
         (sys (telemetry-cpu-sys-pct tel))
         (mem-pct (telemetry-mem-pct tel))
         (used-gib (/ (telemetry-mem-used-kib tel) 1048576d0))
         (tot-gib (/ (telemetry-mem-total-kib tel) 1048576d0))
         (sbcl-used (telemetry-sbcl-used-bytes tel))
         (sbcl-lim (telemetry-sbcl-limit-bytes tel))
         (sbcl-pct (max 0 (min 100 (round (* 100 sbcl-used) sbcl-lim)))))
    ;; Compact header strip on Processes tab (tab 0)
    (when (or (eq tab :all) (eql tab 0))
      (setf (ui-samples (mini-cpu-spark app)) (telemetry-cpu-history tel)
            (ui-secondary-samples (mini-cpu-spark app)) (telemetry-cpu-sys-history tel)
            (spark-readout (mini-cpu-spark app)) (format nil "~D% (sys ~D%)" cpu sys)
            (ui-value (mini-mem-meter app)) mem-pct
            (meter-readout (mini-mem-meter app)) (format nil "~,1F/~DG" used-gib (round tot-gib))
            (ui-value (mini-sbcl-meter app)) sbcl-pct
            (meter-readout (mini-sbcl-meter app)) (format-bytes-short sbcl-used))
      (if (telemetry-gpu-pct tel)
          (setf (ui-label-text (mini-gpu-meter app)) "GPU"
                (ui-value (mini-gpu-meter app)) (telemetry-gpu-pct tel)
                (meter-readout (mini-gpu-meter app)) (format nil "~D%" (telemetry-gpu-pct tel)))
          (let ((psi-val (round (* 10 (or (car (telemetry-psi-mem tel)) 0)))))
            (setf (ui-label-text (mini-gpu-meter app)) "PSI"
                  (ui-value (mini-gpu-meter app)) (min 100 psi-val)
                  (meter-readout (mini-gpu-meter app)) (format nil "~,1F%" (or (car (telemetry-psi-mem tel)) 0f0))))))
    ;; Hardware tab scopes & gauges (tab 2)
    (when (or (eq tab :all) (eql tab 2))
      (setf (ui-label-text (hw-load-label app))
            (format nil "Load: ~A   ·   Cores: ~D" (telemetry-loadavg tel) (length (telemetry-core-pcts tel)))
            (ui-samples (hw-cpu-spark app)) (telemetry-cpu-history tel)
            (ui-secondary-samples (hw-cpu-spark app)) (telemetry-cpu-sys-history tel)
            (spark-readout (hw-cpu-spark app)) (format nil "~D%  sys ~D%" cpu sys)
            (ui-samples (hw-mem-spark app)) (telemetry-mem-history tel)
            (spark-readout (hw-mem-spark app)) (format nil "~D%" mem-pct)
            (ui-samples (hw-disk-spark app)) (telemetry-disk-history tel)
            (spark-maximum (hw-disk-spark app))
            (max 10 (round (loop for v across (telemetry-disk-history tel) maximize v)))
            (spark-readout (hw-disk-spark app))
            (format nil "R ~A  W ~A" (format-rate-short (telemetry-disk-read-bps tel))
                    (format-rate-short (telemetry-disk-write-bps tel)))
            (ui-samples (hw-net-spark app)) (telemetry-net-history tel)
            (spark-maximum (hw-net-spark app))
            (max 64 (round (loop for v across (telemetry-net-history tel) maximize v)))
            (spark-readout (hw-net-spark app))
            (format nil "RX ~A  TX ~A" (format-rate-short (telemetry-net-rx-bps tel))
                    (format-rate-short (telemetry-net-tx-bps tel)))
            (ui-value (hw-ram-meter app)) mem-pct
            (meter-readout (hw-ram-meter app)) (format nil "~,1F / ~,1F GiB (~D%)" used-gib tot-gib mem-pct)
            (ui-value (hw-swap-meter app)) (telemetry-swap-pct tel)
            (meter-readout (hw-swap-meter app))
            (if (plusp (telemetry-swap-total-kib tel))
                (format nil "~,1F / ~,1F GiB"
                        (/ (telemetry-swap-used-kib tel) 1048576d0)
                        (/ (telemetry-swap-total-kib tel) 1048576d0))
                "No swap")
            (ui-label-text (hw-mem-detail app))
            (format nil "Available ~,1F GiB   ·   Cache+Buffers ~,1F GiB"
                    (/ (telemetry-mem-avail-kib tel) 1048576d0)
                    (/ (telemetry-mem-cached-kib tel) 1048576d0)))
      ;; PSI bars
      (flet ((set-psi (meter pair)
               (let ((s (or (car pair) 0f0)) (f (or (cdr pair) 0f0)))
                 (setf (ui-value meter) (min 100 (round (* 10 s)))
                       (meter-readout meter) (format nil "s:~,1F% f:~,1F%" s f)))))
        (set-psi (hw-psi-cpu-meter app) (telemetry-psi-cpu tel))
        (set-psi (hw-psi-mem-meter app) (telemetry-psi-mem tel))
        (set-psi (hw-psi-io-meter app) (telemetry-psi-io tel)))
      ;; Per-core CPU LED matrix (build once, update in place)
      (let* ((cores (telemetry-core-pcts tel))
             (ncores (length cores)))
        (when (and (plusp ncores) (/= ncores (length (hw-core-meters app))))
          (let ((meters (loop for i below ncores
                              collect (make-instance 'ui-bar-meter
                                        :text (format nil "C~2,'0D" i) :value 0 :max 100
                                        :label-width 36 :readout-width 42 :segments 12 :weight 1)))
                (rows nil))
            (loop for i from 0 below ncores by 2 do
              (let ((pair (if (< (1+ i) ncores) (list (nth i meters) (nth (1+ i) meters)) (list (nth i meters)))))
                (push (make-instance 'ui-hstack :gap 8 :padding 1 :children pair) rows)))
            (setf (hw-core-meters app) meters)
            (ui-rebuild-children (hw-cores-box app) (nreverse rows))))
        (loop for m in (hw-core-meters app) for i from 0 below ncores
              for p = (aref cores i) do
                (setf (ui-value m) p (meter-readout m) (format nil "~3D%" p))))
      ;; GPU & Thermals
      (if (telemetry-gpu-name tel)
          (let* ((busy (or (telemetry-gpu-pct tel) 0))
                 (vu (or (telemetry-gpu-vram-used tel) 0))
                 (vt (max 1 (or (telemetry-gpu-vram-total tel) 1)))
                 (vpct (if (telemetry-gpu-vram-total tel) (round (* 100 vu) vt) 0)))
            (setf (ui-value (hw-gpu-meter app)) busy
                  (meter-readout (hw-gpu-meter app)) (format nil "~D%" busy)
                  (ui-value (hw-vram-meter app)) vpct
                  (meter-readout (hw-vram-meter app))
                  (if (telemetry-gpu-vram-total tel)
                      (format nil "~A / ~A" (format-bytes-short vu) (format-bytes-short vt))
                      "—")
                  (ui-samples (hw-gpu-spark app)) (telemetry-gpu-history tel)
                  (spark-readout (hw-gpu-spark app)) (format nil "~D%" busy)
                  (ui-label-text (hw-gpu-note app))
                  (format nil "DRM ~A~@[  ·  Temp ~D C~]" (telemetry-gpu-name tel) (telemetry-gpu-temp-c tel))))
          (setf (ui-value (hw-gpu-meter app)) 0 (meter-readout (hw-gpu-meter app)) "n/a"
                (ui-value (hw-vram-meter app)) 0 (meter-readout (hw-vram-meter app)) "n/a"
                (ui-samples (hw-gpu-spark app)) (telemetry-gpu-history tel)
                (spark-readout (hw-gpu-spark app)) "n/a"
                (ui-label-text (hw-gpu-note app)) "No DRM GPU telemetry sysfs on this host"))
      ;; Thermal sensors: build widgets once per sensor-name list, update in place on subsequent ticks.
      (let* ((thermals (telemetry-thermals tel))
             (names (mapcar #'car thermals)))
        (if (equal names (hw-thermal-names app))
            (loop for m in (hw-thermal-meters app)
                  for (nil . deg) in thermals
                  do (setf (ui-value m) (max 0 (min 110 deg))
                           (meter-readout m) (format nil "~D C" deg)))
            (let ((meters (when thermals
                            (loop for (lbl . deg) in thermals
                                  collect (make-instance 'ui-bar-meter
                                            :text (if (> (length lbl) 16) (subseq lbl 0 16) lbl)
                                            :value (max 0 (min 110 deg)) :max 110
                                            :warn-at 68 :crit-at 82
                                            :label-width 116 :readout-width 48 :segments 14
                                            :readout (format nil "~D C" deg))))))
              (setf (hw-thermal-names app) names
                    (hw-thermal-meters app) meters)
              (ui-rebuild-children
               (hw-thermals-box app)
               (or meters
                   (list (ui-lbl "No thermal sensors exposed" :font :mono-small :color-role :muted))))))))
    ;; Lisp VM Tab (tab 4)
    (when (or (eq tab :all) (eql tab 4))
      (let* ((used-mib (/ sbcl-used 1048576d0))
             (max-hist (max 64 (ceiling (loop for v across (telemetry-sbcl-history tel) maximize v))))
             (s generix.session:*active-session*)
             (eng (and s (generix.session:session-engine s)))
             (hook (and eng (generix.tier1:engine-layout-hook eng)))
             (tripped (and hook (generix.isolation:guarded-hook-tripped-p hook)))
             (faults (if hook (generix.isolation:guarded-hook-fault-count hook) 0))
             (guard-role (cond (tripped :err) (hook :ok) (t :muted))))
        (setf (led-state (vm-guard-led app)) guard-role
              (ui-badge-caption (vm-guard-badge app)) (cond (tripped "TRIPPED") (hook "ARMED OK") (t "STANDALONE"))
              (ui-badge-color-role (vm-guard-badge app)) guard-role
              (ui-samples (vm-heap-spark app)) (telemetry-sbcl-history tel)
              (spark-maximum (vm-heap-spark app)) max-hist
              (spark-readout (vm-heap-spark app)) (format nil "~,1F MiB" used-mib)
              (ui-value (vm-heap-meter app)) sbcl-pct
              (meter-readout (vm-heap-meter app)) (format nil "~A / ~A" (format-bytes-short sbcl-used) (format-bytes-short sbcl-lim))
              (ui-label-text (vm-stats-label app))
              (format nil "Cons rate ~A   ·   Total GC ~:D ms   ·   Threads ~D"
                      (format-rate-short (telemetry-sbcl-cons-bps tel))
                      (telemetry-sbcl-gc-ms tel)
                      (length (telemetry-sbcl-threads tel)))
              (ui-label-text (vm-hooks-label app))
              (if hook
                  (format nil "Layout Guard: ~A (faults: ~D)   ·   Active Pollers: ~D"
                          (if tripped "TRIPPED" "ARMED OK") faults
                          (length generix.session:*session-step-pollers*))
                  (format nil "Standalone image   ·   Active Pollers: ~D"
                          (length generix.session:*session-step-pollers*)))
              (label-color-role (vm-hooks-label app)) (if tripped :err :ok)
              (ui-label-text (vm-runtime-label app))
              (format nil "SBCL ~A (~A)   ·   Apps: ~D   ·   Commands: ~D"
                      (lisp-implementation-version) (machine-type)
                      (length (list-applications)) (length (list-commands)))
              (ui-rows (vm-threads-table app))
              (loop for th in (telemetry-sbcl-threads tel)
                    collect (list th (lisp-thread-name th)
                                  (if (lisp-thread-alive-p th) "ALIVE" "DEAD"))))))))

(defun display-processes (app)
  (let* ((query (ui-value (process-filter-input app)))
         (selected (selected-process app))
         (key (ecase (sort-key app)
                (:name #'process-name)
                (:pid #'process-pid)
                (:cpu (lambda (p) (or (process-cpu p) -1)))
                (:rss #'process-rss)))
         (less (if (eq :name (sort-key app)) #'string-lessp #'<)))
    (multiple-value-bind (pred filter-note) (compile-process-filter query)
      (let* ((filtered (loop for p in (processes app) when (funcall pred p) collect p))
             (ordered (stable-sort filtered (if (ascending-p app) less (lambda (a b) (funcall less b a))) :key key))
             (tbl (process-table app))
             (new-sel (find selected ordered :test #'same-process-p)))
        (setf (table-sort-key tbl) (sort-key app)
              (table-sort-ascending tbl) (ascending-p app)
              (ui-rows tbl)
              (loop for p in ordered
                    collect (list p (process-pid p)
                                  (format nil "~:[—~;~:*~,2F~]" (process-cpu p))
                                  (format nil "~,1F" (/ (process-rss p) 1048576d0))
                                  (process-name p)))
              (ui-value tbl) new-sel
              (ui-label-text (status-label app))
              (format nil "~D processes   ·   ~A ~A~@[   ·   ~A~]   ·   [/ filter  j/k nav  t tree  r refresh  1-5 tabs]"
                      (length ordered) (sort-key app)
                      (if (ascending-p app) "ascending" "descending")
                      filter-note))
        (when (tree-mode-p app)
          (setf (ui-rows (process-tree-widget app)) (build-process-tree-rows ordered)
                (ui-value (process-tree-widget app)) new-sel))
        (disarm app)
        (update-process-detail app)))))

(defun refresh-processes (app &key (tab 0))
  (let ((procs (list-processes)))
    (setf (processes app) procs)
    (sample-host-telemetry (app-telemetry app) procs)
    (update-telemetry-widgets app :tab tab)
    (display-processes app)))

(defun sort-processes (app key)
  (setf (ascending-p app) (if (eq key (sort-key app)) (not (ascending-p app)) (member key '(:pid :name)))
        (sort-key app) key)
  (display-processes app))

(defun set-tree-mode (app on)
  "Switch the Processes tab between flat table (ON = NIL) and ancestry tree (ON = T)."
  (let ((flag (and on t)))
    (unless (eq flag (tree-mode-p app))
      (setf (tree-mode-p app) flag
            (ui-visible-p (process-table-scroller app)) (not flag)
            (ui-visible-p (process-tree-scroller app)) flag)
      (let ((want (if flag :tree :flat)))
        (unless (eq want (ui-value (tree-toggle-button app)))
          (setf (ui-value (tree-toggle-button app)) want)))
      (when flag (display-processes app))
      (ui-play-sound :rocker)
      (ui-invalidate (ui-app-root app) :layout t))
    flag))

(defun toggle-tree-mode (app)
  "Toggle between flat process table and ancestry tree view."
  (set-tree-mode app (not (tree-mode-p app))))

(defun toggle-live-mode (app)
  (let ((on (not (live-p app))))
    (setf (live-p app) on
          (ui-label-text (live-toggle-button app)) (if on "Live" "Paused")
          (led-state (live-led app)) (if on :ok :warn))
    (ui-play-sound :rocker)
    (when on (refresh-processes app))))

(defmethod (setf ui-value) :after (text (input process-filter))
  (declare (ignore text))
  (when (slot-boundp (filter-app input) 'filter)
    (display-processes (filter-app input))))

;;; ---------------------------------------------------------------------------
;;; Services & Device Tree Refreshers
;;; ---------------------------------------------------------------------------

(defun refresh-services (app)
  (multiple-value-bind (services status) (funcall (service-reader app))
    (setf (ui-rows (service-table app))
          (loop for s in services for props = (service-properties s)
                collect (list s (service-name s) (service-state s)
                              (or (getf props :pid) "—") (getf props :restart-count 0)))
          (ui-value (service-table app)) nil
          (ui-label-text (service-status app)) status)))

(defun update-device-detail (app)
  (let ((obj (ui-value (device-tree-widget app))))
    (if (typep obj 'hw-device)
        (setf (ui-label-text (device-detail-title app)) (format nil "~A  [~A]" (hw-device-name obj) (hw-device-id obj))
              (ui-rows (device-detail-table app))
              (loop for (k . v) in (hw-device-attributes obj)
                    collect (list obj k v)))
        (setf (ui-label-text (device-detail-title app))
              (if (keywordp obj) (format nil "Bus: ~A" (string-upcase (symbol-name obj))) "Select a hardware device")
              (ui-rows (device-detail-table app)) nil))))

(defun refresh-devices (app &key expand-defaults)
  (let* ((groups (scan-device-tree))
         (total (loop for (nil . devs) in groups sum (length devs)))
         (tree (device-tree-widget app)))
    (setf (app-device-groups app) groups)
    (when expand-defaults
      (setf (tree-expanded tree) '(:drm :block :net)))
    (setf (ui-rows tree) (device-tree-groups groups)
          (ui-label-text (device-status-label app))
          (format nil "~D devices across ~D buses (/sys)" total (length groups)))
    (update-device-detail app)))

(defun run-vm-gc (app)
  (let ((before (sb-kernel:dynamic-usage)))
    (sb-ext:gc :full t)
    (let* ((after (sb-kernel:dynamic-usage))
           (freed (max 0 (- before after))))
      (sample-host-telemetry (app-telemetry app))
      (update-telemetry-widgets app)
      (ui-play-sound :eval)
      (setf (ui-label-text (vm-status-label app))
            (format nil "Full GC complete · reclaimed ~A (~A -> ~A)"
                    (format-bytes-short freed)
                    (format-bytes-short before)
                    (format-bytes-short after))))))

(defun reset-layout-hook-action (app)
  (let* ((s generix.session:*active-session*)
         (eng (and s (generix.session:session-engine s)))
         (hook (and eng (generix.tier1:engine-layout-hook eng))))
    (if hook
        (progn
          (generix.isolation:reset-guarded-hook hook)
          (ui-play-sound :rocker)
          (update-telemetry-widgets app)
          (setf (ui-label-text (vm-status-label app)) "Layout guarded hook reset to armed state"))
        (setf (ui-label-text (vm-status-label app)) "No active compositor engine in this context"))))

(defun on-monitor-tab-changed (app value)
  "Refresh the newly selected Activity Monitor tab and disarm any pending signal."
  (disarm app)
  (case value
    (0 (refresh-processes app :tab 0))
    (1 (refresh-services app))
    (2 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 2))
    (3 (if (app-device-groups app) (update-device-detail app) (refresh-devices app :expand-defaults t)))
    (4 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 4))))

;;; ---------------------------------------------------------------------------
;;; Zero-Cons Live Session Poller
;;; ---------------------------------------------------------------------------

(defun poll-activity-monitors (session)
  "Periodically refresh live Activity Monitor windows in interactive sessions.
Allocates 0 B on non-tick frames and stays completely idle in headless tests."
  (when (and *active-monitors* generix.settings:*auto-save-config-p*)
    (let ((now (get-internal-real-time))
          (step-ticks (truncate (* *poll-interval-ms* internal-time-units-per-second) 1000))
          (wins (generix.session:session-native-windows session))
          (stale-p nil))
      (dolist (app *active-monitors*)
        (let ((live-win nil))
          (dolist (w wins)
            (when (eq app (generix.windows:native-window-app w))
              (setf live-win w)
              (return)))
          (cond
            ((and live-win (generix.windows:native-window-live-p live-win))
             (when (live-p app)
               (let ((due (next-poll-tick app)))
                 (cond
                   ((zerop due) (setf (next-poll-tick app) (+ now step-ticks)))
                   ((>= now due)
                    (setf (next-poll-tick app) (+ now step-ticks))
                    (let ((tab (ui-selected-index (first (ui-children (ui-app-root app))))))
                      (case tab
                        (0 (refresh-processes app :tab 0))
                        (2 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 2))
                        (4 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 4))))
                    (setf (generix.windows:native-window-dirty-p live-win) t))))))
            ((or (and live-win (not (generix.windows:native-window-live-p live-win)))
                 (plusp (next-poll-tick app)))
             (setf stale-p t)))))
      (when stale-p
        (setf *active-monitors*
              (delete-if (lambda (app)
                           (let ((win (find app wins :key #'generix.windows:native-window-app)))
                             (or (and win (not (generix.windows:native-window-live-p win)))
                                 (and (null win) (plusp (next-poll-tick app))))))
                         *active-monitors*))
        (unless *active-monitors*
          (generix.session:unregister-session-poller :activity-monitor))))))

;;; ---------------------------------------------------------------------------
;;; UI Construction
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app process-inspector-app) &key)
  (let* (;; --- Tab 0: Processes + Telemetry Strip + Drill-Down ---
         (mini-cpu (make-instance 'ui-sparkline :title "CPU" :readout "0%" :max 100
                                  :color-role :ok :secondary-role :warn :min-h 32 :weight 1))
         (mini-mem (make-instance 'ui-bar-meter :text "MEM" :value 0 :max 100
                                  :label-width 36 :readout-width 68 :segments 14 :weight 1))
         (mini-gpu (make-instance 'ui-bar-meter :text "GPU" :value 0 :max 100
                                  :label-width 36 :readout-width 48 :segments 12 :weight 1))
         (mini-sbcl (make-instance 'ui-bar-meter :text "LISP" :value 0 :max 100 :color-role :kw
                                   :label-width 40 :readout-width 64 :segments 12 :weight 1))
         (mini-strip (ui-row :raised-p t :gap 10 :padding 4
                       mini-cpu mini-mem mini-gpu mini-sbcl))
         (table (make-instance 'ui-table :id :processes :fit-viewport-p t :min-w 320
                               :headers '("PID" "CPU %" "RSS (MiB)" "Name")
                               :column-weights '(1 1 1 2)
                               :sort-keys '(:pid :cpu :rss :name)
                               :sort-key :pid :sort-ascending t
                               :on-sort (lambda (k) (sort-processes app k))))
         (ptree (make-instance 'ui-tree :id :process-tree))
         (tbl-scroll (ui-scroll table :weight 1 :min-h 80))
         (tree-scroll (ui-scroll ptree :weight 1 :min-h 80))
         (field (make-instance 'process-filter :app app :id :filter :weight 1))
         (tree-bar (make-instance 'ui-segmented-bar :id :view-mode
                                  :options '((:flat . "Flat") (:tree . "Tree"))
                                  :value :flat
                                  :hint "Switch Flat Table / Process Tree (t)"
                                  :on-change (lambda (bar val)
                                               (declare (ignore bar))
                                               (set-tree-mode app (eq val :tree)))))
         (live-btn (ui-btn "Live" (lambda () (toggle-live-mode app))
                           :hint "Toggle live polling (Space)"
                           :active-fn (lambda () (live-p app))))
         (kill-term (ui-btn "SIGTERM" (lambda () (request-sigterm app)) :hint "Arm/confirm SIGTERM"))
         (kill-hard (ui-btn "SIGKILL" (lambda () (request-sigkill app)) :hint "Arm/confirm SIGKILL"))
         (freeze-btn (ui-btn "Freeze" (lambda () (toggle-freeze-process app)) :hint "Send SIGSTOP/SIGCONT"))
         (parent-btn (ui-btn "Parent"
                       (lambda ()
                         (let* ((p (selected-process app))
                                (par (and p (find (process-ppid p) (processes app) :key #'process-pid))))
                           (when par (jump-to-process app par))))
                       :hint "Jump to parent process"))
         (tools (ui-toolbar :gap 4 :padding 2
                  (ui-lbl "Filter") field tree-bar live-btn
                  (ui-btn "Refresh" (lambda () (refresh-processes app)) :hint "Refresh process list (r)")
                  (ui-btn "Inspect" (lambda () (inspect-object-now (selected-process app))) :hint "Inspect process (i)")
                  (ui-btn "Splice" (lambda () (splice-object-now (selected-process app))) :hint "Splice into Listener (s)")
                  (ui-btn "Agent" (lambda () (present-to-agent-now (selected-process app) (status-label app)))
                          :hint "Present process to Agent Desk")
                  kill-term))
         (proc-status-bar (ui-status-bar :id :proc-status-strip (live-led app) (status-label app)))
         (left-pane (ui-col :gap 0 :padding 0 :min-w 340 tbl-scroll tree-scroll))
         ;; Drill-down right pane
         (ov-table (make-instance 'ui-table :id :detail-overview :fit-viewport-p t :min-w 200
                                  :headers '("Property" "Value") :column-weights '(1 3)))
         (ch-table (make-instance 'ui-table :id :detail-children :fit-viewport-p t :min-w 200
                                  :headers '("PID" "St" "RSS" "Child Process") :column-weights '(1 1 1 3)))
         (fd-table (make-instance 'ui-table :id :detail-fds :fit-viewport-p t :min-w 200
                                  :headers '("FD" "Kind" "Target") :column-weights '(1 1 5)))
         (mp-table (make-instance 'ui-table :id :detail-maps :fit-viewport-p t :min-w 200
                                  :headers '("Perms" "Size" "Mapping") :column-weights '(1 1 4)))
         (th-table (make-instance 'ui-table :id :detail-threads :fit-viewport-p t :min-w 200
                                  :headers '("TID" "St" "Ticks" "Thread") :column-weights '(1 1 1 3)))
         (detail-actions (ui-toolbar :gap 4 :padding 2
                           parent-btn freeze-btn kill-hard
                           (ui-btn "Detail Refresh" (lambda () (update-process-detail app t))
                                   :hint "Re-read /proc detail for selected PID")))
         (ov-pane (ui-col :gap 4 :padding 2
                    (ui-scroll ov-table :weight 2 :min-h 120)
                    (ui-lbl "Child Processes (click to jump)" :font :ui-bold :color-role :accent)
                    (ui-scroll ch-table :weight 1 :min-h 60)))
         (detail-tabs (make-instance 'ui-tab-view :id :detail-tabs :weight 1
                                     :titles '("Overview" "FDs" "Maps" "Threads")
                                     :children (list ov-pane (ui-scroll fd-table :min-h 80)
                                                     (ui-scroll mp-table :min-h 80)
                                                     (ui-scroll th-table :min-h 80))))
         (right-pane (ui-col :gap 4 :padding 4 :min-w 280
                       (ui-col :raised-p t :gap 4 :padding 4
                         (ui-well :gap 2 :padding 4
                           (ui-row :padding 0 :gap 6 (detail-state-badge app) (detail-header-label app))
                           (detail-sub-label app))
                         detail-actions)
                       detail-tabs))
         (proc-split (make-instance 'ui-split-pane :orientation :horizontal :weight 1
                                    :children (list left-pane right-pane)))
         (process-view (ui-col :gap 4 :padding 4 mini-strip tools proc-status-bar proc-split))
         ;; --- Tab 1: Services (lilac-init v0) ---
         (service-tools (ui-toolbar :gap 4 :padding 2
                          (ui-btn "Refresh" (lambda () (refresh-services app)) :hint "Refresh lilac-init services")
                          (ui-btn "Inspect" (lambda () (inspect-object-now (ui-value (service-table app))))
                                  :hint "Inspect selected service")
                          (ui-btn "Splice" (lambda () (splice-object-now (ui-value (service-table app))))
                                  :hint "Splice selected service into Listener")))
         (service-view (ui-col :gap 4 :padding 4
                         service-tools
                         (ui-status-bar (service-status app))
                         (ui-scroll (service-table app) :min-h 80)))
         ;; --- Tab 2: Hardware Telemetry (btop x SGI) ---
         (hw-cpu (make-instance 'ui-sparkline :title "CPU TOTAL / SYS" :readout "0%" :max 100
                                :color-role :ok :secondary-role :warn :min-h 84 :weight 2))
         (hw-mem (make-instance 'ui-sparkline :title "MEMORY %" :readout "0%" :max 100
                                :color-role :num :min-h 84 :weight 1))
         (hw-dsk (make-instance 'ui-sparkline :title "DISK I/O (MB/s)" :readout "0 B/s" :max 10
                                :color-role :warn :min-h 84 :weight 1))
         (hw-net (make-instance 'ui-sparkline :title "NET I/O (KB/s)" :readout "0 B/s" :max 64
                                :color-role :kw :min-h 84 :weight 1))
         (hw-ram (make-instance 'ui-bar-meter :text "RAM" :value 0 :max 100
                                :label-width 48 :readout-width 156 :segments 20))
         (hw-swp (make-instance 'ui-bar-meter :text "SWAP" :value 0 :max 100 :color-role :kw
                                :label-width 48 :readout-width 156 :segments 20))
         (psi-c (make-instance 'ui-bar-meter :text "CPU PSI" :value 0 :max 100
                               :label-width 64 :readout-width 120 :segments 14))
         (psi-m (make-instance 'ui-bar-meter :text "MEM PSI" :value 0 :max 100
                               :label-width 64 :readout-width 120 :segments 14))
         (psi-i (make-instance 'ui-bar-meter :text "I/O PSI" :value 0 :max 100
                               :label-width 64 :readout-width 120 :segments 14))
         (cores-box (ui-col :gap 2 :padding 0))
         (cores-card (make-instance 'ui-section-card :title "Per-Core CPU Load"
                                    :children (list cores-box)))
         (gpu-m (make-instance 'ui-bar-meter :text "GPU" :value 0 :max 100 :color-role :kw
                               :label-width 48 :readout-width 64 :segments 16))
         (vram-m (make-instance 'ui-bar-meter :text "VRAM" :value 0 :max 100 :color-role :num
                                :label-width 48 :readout-width 156 :segments 16))
         (gpu-sp (make-instance 'ui-sparkline :title "GPU BUSY %" :readout "n/a" :max 100
                                :color-role :kw :min-h 46))
         (therm-box (ui-col :gap 2 :padding 0))
         (therm-card (make-instance 'ui-section-card :title "Thermal Sensors (hwmon)" :weight 1
                                    :children (list therm-box)))
         (hw-deck (ui-col :gap 8 :padding 6
                    (ui-row :gap 8 :padding 0 hw-cpu hw-mem hw-dsk hw-net)
                    (ui-row :gap 8 :padding 0
                      (make-instance 'ui-section-card :title "Memory & Swap" :weight 1
                        :children (list hw-ram hw-swp (hw-mem-detail app)))
                      (make-instance 'ui-section-card :title "Linux Pressure Stall (PSI avg10)" :weight 1
                        :children (list psi-c psi-m psi-i)))
                    cores-card
                    (ui-row :gap 8 :padding 0
                      (make-instance 'ui-section-card :title "GPU / DRM Telemetry" :weight 1
                        :children (list gpu-m vram-m gpu-sp (hw-gpu-note app)))
                      therm-card)))
         (hw-tools (ui-toolbar :gap 6 :padding 2
                     (ui-btn "Sample Now"
                             (lambda ()
                               (sample-host-telemetry (app-telemetry app))
                               (update-telemetry-widgets app))
                             :hint "Sample host hardware counters now")
                     (hw-load-label app)))
         (hw-view (ui-col :gap 4 :padding 4 hw-tools (ui-scroll hw-deck :min-h 80)))
         ;; --- Tab 3: Device Tree (/sys) ---
         (dev-tree (make-instance 'ui-tree :id :device-tree))
         (dev-detail (make-instance 'ui-table :id :device-detail :fit-viewport-p t :min-w 200
                                    :headers '("Attribute" "Value") :column-weights '(1 2)))
         (dev-tools (ui-toolbar :gap 4 :padding 2
                      (ui-btn "Rescan /sys" (lambda () (refresh-devices app)) :hint "Rescan Linux /sys buses")
                      (ui-btn "Expand All"
                              (lambda ()
                                (setf (tree-expanded dev-tree) '(:drm :block :net :pci :usb)
                                      (ui-rows dev-tree) (device-tree-groups (app-device-groups app))))
                              :hint "Expand all device buses")
                      (ui-btn "Collapse All"
                              (lambda ()
                                (setf (tree-expanded dev-tree) nil
                                      (ui-rows dev-tree) (device-tree-groups (app-device-groups app))))
                              :hint "Collapse all device buses")
                      (ui-btn "Inspect"
                              (lambda () (when (typep (ui-value dev-tree) 'hw-device)
                                           (inspect-object-now (ui-value dev-tree))))
                              :hint "Inspect selected hardware device")
                      (ui-btn "Splice"
                              (lambda () (when (typep (ui-value dev-tree) 'hw-device)
                                           (splice-object-now (ui-value dev-tree))))
                              :hint "Splice selected device into Listener")
                      (ui-btn "Agent"
                              (lambda () (when (typep (ui-value dev-tree) 'hw-device)
                                           (present-to-agent-now (ui-value dev-tree)
                                                                 (device-status-label app))))
                              :hint "Present selected device to Agent Desk")))
         (dev-split (make-instance 'ui-split-pane :orientation :horizontal :weight 1
                                   :children (list (ui-scroll dev-tree :min-h 80)
                                                   (ui-col :gap 4 :padding 4
                                                     (device-detail-title app)
                                                     (ui-scroll dev-detail :min-h 80)))))
         (dev-view (ui-col :gap 4 :padding 4
                     dev-tools
                     (ui-status-bar (device-status-label app))
                     dev-split))
         ;; --- Tab 4: Lisp VM (SBCL + Generix Runtime) ---
         (vm-sp (make-instance 'ui-sparkline :title "SBCL DYNAMIC SPACE (MiB)" :readout "0 MiB" :max 128
                               :color-role :kw :min-h 84 :weight 2))
         (vm-m (make-instance 'ui-bar-meter :text "HEAP" :value 0 :max 100 :color-role :kw
                              :label-width 48 :readout-width 144 :segments 18))
         (vm-tbl (make-instance 'ui-table :id :vm-threads :fit-viewport-p t :min-w 260
                                :headers '("SBCL Thread" "Status") :column-weights '(3 1)))
         (vm-tools (ui-toolbar :gap 4 :padding 2
                     (ui-btn "Sample VM"
                             (lambda ()
                               (sample-host-telemetry (app-telemetry app))
                               (update-telemetry-widgets app))
                             :hint "Sample SBCL dynamic space & threads")
                     (ui-btn "Run Full GC" (lambda () (run-vm-gc app)) :primary t :hint "Trigger full SBCL GC (g)")
                     (ui-btn "Inspect Thread"
                             (lambda () (inspect-object-now (ui-value vm-tbl)))
                             :hint "Inspect selected SBCL thread")
                     (ui-btn "Splice Thread"
                             (lambda () (splice-object-now (ui-value vm-tbl)))
                             :hint "Splice selected thread into Listener")
                     (ui-btn "Reset Layout Guard"
                             (lambda () (reset-layout-hook-action app))
                             :hint "Reset compositor guarded layout hook")))
         (vm-top (ui-row :gap 8 :padding 0
                   vm-sp
                   (make-instance 'ui-section-card :title "SBCL & Generix Runtime" :weight 1
                     :header-actions (list (vm-guard-led app) (vm-guard-badge app))
                     :children (list vm-m
                                     (ui-well :gap 0 :padding 4
                                       (vm-stats-label app)
                                       (vm-hooks-label app)
                                       (vm-runtime-label app))))))
         (vm-view (ui-col :gap 4 :padding 4
                    vm-tools
                    (ui-status-bar (vm-status-label app))
                    vm-top
                    (ui-lbl "Live SBCL Threads (click to inspect / splice)" :font :ui-bold :color-role :accent)
                    (ui-scroll vm-tbl :min-h 80))))
    ;; Wire slots
    (setf (slot-value app 'table) table
          (slot-value app 'proc-tree) ptree
          (slot-value app 'table-scroller) tbl-scroll
          (slot-value app 'tree-scroller) tree-scroll
          (slot-value app 'tree-toggle-btn) tree-bar
          (slot-value app 'live-toggle-btn) live-btn
          (slot-value app 'filter) field
          (slot-value app 'terminate) kill-term
          (slot-value app 'kill-btn) kill-hard
          (slot-value app 'freeze-btn) freeze-btn
          (slot-value app 'parent-btn) parent-btn
          (slot-value app 'detail-overview) ov-table
          (slot-value app 'detail-children) ch-table
          (slot-value app 'detail-fds) fd-table
          (slot-value app 'detail-maps) mp-table
          (slot-value app 'detail-threads) th-table
          (slot-value app 'mini-cpu-spark) mini-cpu
          (slot-value app 'mini-mem-meter) mini-mem
          (slot-value app 'mini-gpu-meter) mini-gpu
          (slot-value app 'mini-sbcl-meter) mini-sbcl
          (slot-value app 'hw-cpu-spark) hw-cpu
          (slot-value app 'hw-mem-spark) hw-mem
          (slot-value app 'hw-disk-spark) hw-dsk
          (slot-value app 'hw-net-spark) hw-net
          (slot-value app 'hw-ram-meter) hw-ram
          (slot-value app 'hw-swap-meter) hw-swp
          (slot-value app 'hw-psi-cpu-meter) psi-c
          (slot-value app 'hw-psi-mem-meter) psi-m
          (slot-value app 'hw-psi-io-meter) psi-i
          (slot-value app 'hw-cores-box) cores-box
          (slot-value app 'hw-gpu-meter) gpu-m
          (slot-value app 'hw-vram-meter) vram-m
          (slot-value app 'hw-gpu-spark) gpu-sp
          (slot-value app 'hw-thermals-box) therm-box
          (slot-value app 'device-tree) dev-tree
          (slot-value app 'device-detail-table) dev-detail
          (slot-value app 'vm-heap-spark) vm-sp
          (slot-value app 'vm-heap-meter) vm-m
          (slot-value app 'vm-threads-table) vm-tbl
          ;; Initial visibility: Flat table visible, Tree hidden
          (ui-visible-p tree-scroll) nil
          ;; Wire callbacks
          (ui-action table) (lambda (n) (declare (ignore n)) (disarm app) (update-process-detail app))
          (ui-action ptree) (lambda (n) (declare (ignore n)) (disarm app) (update-process-detail app))
          (ui-action ch-table) (lambda (n)
                                 (let ((c (ui-value n)))
                                   (when (typep c 'os-process) (jump-to-process app c))))
          (ui-action dev-tree) (lambda (n) (declare (ignore n)) (update-device-detail app)))
    (ui-attach (ui-app-root app)
               (make-instance 'ui-tab-view :id :tabs
                              :titles '("Processes" "Services" "Hardware" "Devices" "Lisp VM")
                              :on-change (lambda (tabs old value)
                                           (declare (ignore tabs old))
                                           (on-monitor-tab-changed app value))
                              :children (list process-view service-view hw-view dev-view vm-view)))
    (pushnew app *active-monitors*)
    (generix.session:register-session-poller :activity-monitor 'poll-activity-monitors)
    (refresh-processes app)))

(defmethod generix.windows:app-window-closing :after ((app process-inspector-app) window)
  (declare (ignore window))
  (setf *active-monitors* (delete app *active-monitors*))
  (unless *active-monitors*
    (generix.session:unregister-session-poller :activity-monitor)))

(defun active-primary-table (app)
  (let ((tab (ui-selected-index (first (ui-children (ui-app-root app))))))
    (case tab
      (0 (if (tree-mode-p app) (process-tree-widget app) (process-table app)))
      (1 (service-table app))
      (3 (device-tree-widget app))
      (4 (vm-threads-table app))
      (t nil))))

(defun active-selected-object (app)
  (let ((tbl (active-primary-table app)))
    (when tbl (ui-value tbl))))

(defun refresh-active-tab (app)
  (let ((tab (ui-selected-index (first (ui-children (ui-app-root app))))))
    (case tab
      (0 (refresh-processes app :tab 0))
      (1 (refresh-services app))
      (2 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 2))
      (3 (refresh-devices app))
      (4 (sample-host-telemetry (app-telemetry app)) (update-telemetry-widgets app :tab 4)))))

(defmethod generix.windows:app-handle-key ((app process-inspector-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root))
         (tabs (first (ui-children root)))
         (in-filter-p (eq focused (process-filter-input app))))
    ;; Filter box escape / enter handoff
    (when (and (= state 1) in-filter-p (zerop (logand mods #x4c)))
      (cond
        ((= ks #xff1b) ;; Escape: clear filter first, then unfocus to table
         (if (plusp (length (ui-value focused)))
             (setf (ui-value focused) "")
             (let* ((tbl (active-primary-table app))
                    (row (and tbl (or (find (ui-value tbl) (ui-children tbl) :key #'ui-object :test #'eql)
                                      (first (ui-children tbl))))))
               (ui-focus root row)))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((= ks #xff0d) ;; Return: keep filter, move focus to first/selected row
         (let* ((tbl (active-primary-table app))
                (row (and tbl (or (find (ui-value tbl) (ui-children tbl) :key #'ui-object :test #'eql)
                                  (first (ui-children tbl))))))
           (when row
             (setf (ui-value tbl) (ui-object row))
             (ui-focus root row)
             (update-process-detail app)))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))))
    ;; When typing in a text input, let the text input consume keys normally.
    (when (typep focused 'ui-text-input)
      (return-from generix.windows:app-handle-key (call-next-method)))
    ;; Hacker single-key shortcuts when not typing in an input
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (cond
        ((= ks #x2f) ;; '/' -> focus filter on Processes tab
         (unless (= 0 (ui-selected-index tabs)) (setf (ui-selected-index tabs) 0))
         (ui-focus root (process-filter-input app))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((= ks #x72) ;; 'r' -> refresh active tab
         (refresh-active-tab app)
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((and (= ks #x74) (= 0 (ui-selected-index tabs))) ;; 't' -> toggle flat/tree
         (toggle-tree-mode app)
         (return-from generix.windows:app-handle-key t))
        ((= ks #x20) ;; Space -> toggle Live / Paused
         (unless (typep focused 'ui-button)
           (toggle-live-mode app)
           (return-from generix.windows:app-handle-key t)))
        ((and (<= #x31 ks #x35)) ;; '1'..'5' -> switch tabs
         (setf (ui-selected-index tabs) (- ks #x31))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((or (= ks #x6a) (= ks #xff54)) ;; 'j' / Down -> next row in active table
         (let ((tbl (active-primary-table app)))
           (when tbl (table-move-selection tbl 1) (return-from generix.windows:app-handle-key t))))
        ((or (= ks #x6b) (= ks #xff52)) ;; 'k' / Up -> prev row in active table
         (let ((tbl (active-primary-table app)))
           (when tbl (table-move-selection tbl -1) (return-from generix.windows:app-handle-key t))))
        ((= ks #x69) ;; 'i' -> inspect selected presentation
         (let ((obj (active-selected-object app)))
           (when obj (inspect-object-now obj) (return-from generix.windows:app-handle-key t))))
        ((= ks #x73) ;; 's' -> splice selected presentation
         (let ((obj (active-selected-object app)))
           (when obj (splice-object-now obj) (return-from generix.windows:app-handle-key t))))
        ((and (= ks #x67) (= 4 (ui-selected-index tabs))) ;; 'g' on Lisp VM -> Run Full GC
         (run-vm-gc app)
         (return-from generix.windows:app-handle-key t))))
    (call-next-method)))

(define-application process-inspector (:title "Activity Monitor" :default-activity :dev)
  "Inspect Linux processes, hardware telemetry, sysfs device tree, lilac-init services, and the live SBCL VM."
  (make-instance 'process-inspector-app))

(define-command open-process-inspector ((object presentation-object)) ()
  "Open a live Activity Monitor in the current Activity."
  (declare (ignore object))
  (let ((s generix.session:*active-session*))
    (when s
      (let ((win (generix.windows:launch-application 'process-inspector (generix.session:session-engine s))))
        (push win (generix.session:session-native-windows s))
        win))))
