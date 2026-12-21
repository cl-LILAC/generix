(in-package #:generix.front-panel)

;;; Cache NUL-terminated filenames rather than descriptors. Some sysfs drivers
;;; refresh only on open. Read at most two tiny attributes per scheduled poll.
;; Inline both calls so SBCL passes the pinned addresses without boxing SAPs.
(declaim (inline %open-temperature %read-temperature))
(sb-alien:define-alien-routine ("open" %open-temperature) sb-alien:int
  (path sb-sys:system-area-pointer) (flags sb-alien:int))

(sb-alien:define-alien-routine ("read" %read-temperature) sb-alien:long
  (fd sb-alien:int) (buffer sb-sys:system-area-pointer) (size sb-alien:unsigned-long))

(defstruct thermometer
  (next 0) (discover-at 0) pending
  cpu gpu other
  (scratch (make-array 16 :element-type '(unsigned-byte 8)))
  primary secondary (label "TEMP") (text "--") (gpu-text "--"))

(defvar *thermometer* (make-thermometer))
(defvar *sensor-root* #p"/sys/class/")

(defun temperature-input (path scratch)
  "Read integer millidegrees from a cached Linux sysfs path, without consing."
  (declare (type (simple-array (unsigned-byte 8) (*)) scratch)
           (optimize (speed 3)))
  (when path
    (sb-sys:with-pinned-objects (path scratch)
      (let ((fd (%open-temperature (sb-sys:vector-sap path)
                                   (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
        (when (>= fd 0)
          (unwind-protect
               (let ((n (%read-temperature fd (sb-sys:vector-sap scratch) (length scratch))))
                 (when (and n (<= 1 n 7))
                   (let ((end (if (= 10 (aref scratch (1- n))) (1- n) n))
                         (raw 0))
                     (declare (type (integer 0 9999999) raw))
                     (dotimes (i end)
                       (let ((digit (- (aref scratch i) 48)))
                         (unless (<= 0 digit 9) (return-from temperature-input nil))
                         (setf raw (+ (* 10 raw) digit))))
                     (when (<= 1 raw 150000) (round raw 1000)))))
            (sb-posix:close fd)))))))

(defun sensor-kind (chip label)
  (cond ((or (search "gpu" chip :test #'char-equal)
             (member chip '("nouveau" "radeon" "i915" "xe") :test #'string-equal))
         (values :gpu (if (string-equal label "edge") 2 1)))
        ((or (search "package" label :test #'char-equal)
             (member label '("Tdie" "Tctl") :test #'string-equal))
         (values :cpu 3))
        ((or (search "cpu" chip :test #'char-equal) (search "pkg" chip :test #'char-equal)
             (member chip '("coretemp" "k10temp" "zenpower") :test #'string-equal))
         (values :cpu 2))
        (t (values :other 1))))

(defun discover-temperatures (root)
  "Prefer a CPU package and GPU edge. Fall back to a thermal zone or board sensor."
  (let ((best nil) (scratch (make-array 16 :element-type '(unsigned-byte 8))))
    (flet ((offer (file chip label)
             (multiple-value-bind (kind rank) (sensor-kind chip label)
               (let ((old (assoc kind best)))
                 (when (or (not old) (> rank (second old)))
                   (let ((path (sb-ext:string-to-octets (sb-ext:native-namestring file)
                                                        :external-format :utf-8 :null-terminate t)))
                     (when (temperature-input path scratch)
                       (push (list kind rank path) best))))))))
      (dotimes (i 32)
        (let* ((dir (merge-pathnames (format nil "hwmon/hwmon~D/" i) root))
               (chip (%read-sysfs-line (merge-pathnames "name" dir))))
          (when chip
            (loop for n from 1 to 8 do
              (offer (merge-pathnames (format nil "temp~D_input" n) dir) chip
                     (or (%read-sysfs-line (merge-pathnames (format nil "temp~D_label" n) dir)) "")))))
        (let* ((dir (merge-pathnames (format nil "thermal/thermal_zone~D/" i) root))
               (type (%read-sysfs-line (merge-pathnames "type" dir))))
          (when type (offer (merge-pathnames "temp" dir) type "")))))
    (values (third (assoc :cpu best)) (third (assoc :gpu best)) (third (assoc :other best)))))

(defun temperature-role (degrees)
  (cond ((null degrees) :muted) ((>= degrees 90) :err) ((>= degrees 75) :warn) (t :ok)))

(defun sample-temperatures (state)
  (let* ((scratch (thermometer-scratch state))
         (cpu (temperature-input (thermometer-cpu state) scratch))
         (gpu (temperature-input (thermometer-gpu state) scratch))
         (primary (or cpu gpu (temperature-input (thermometer-other state) scratch)))
         (secondary (and cpu gpu))
         (label (cond (cpu "CPU") (gpu "GPU") (t "TEMP"))))
    (unless (and (eql primary (thermometer-primary state))
                 (eql secondary (thermometer-secondary state))
                 (equal label (thermometer-label state)))
      (setf (thermometer-primary state) primary (thermometer-secondary state) secondary
            (thermometer-label state) label
            (thermometer-text state) (if primary (format nil "~D°C" primary) "--")
            (thermometer-gpu-text state) (if secondary (format nil "~D°C" secondary) "--"))
      t)))

(defun poll-temperature (now)
  (let ((state *thermometer*))
    (when (>= now (thermometer-next state))
      (setf (thermometer-next state) (+ now 4000))
      (let ((pending (thermometer-pending state)))
        (cond (pending
               (let ((reply (first (generix.async:channel-drain pending))))
                 (when reply
                   (setf (thermometer-pending state) nil)
                   (when (eq (first reply) :ok)
                     ;; A machine with no sensors must idle without periodically
                     ;; allocating another discovery job.
                     (setf (thermometer-discover-at state) nil
                           (thermometer-cpu state) (second reply)
                           (thermometer-gpu state) (third reply)
                           (thermometer-other state) (fourth reply))))))
              ((and (thermometer-discover-at state)
                    (>= now (thermometer-discover-at state))
                    (null (thermometer-primary state)))
               (let ((channel (generix.async:make-async-channel)) (root *sensor-root*))
                 (generix.async:submit-async-job (lambda () (discover-temperatures root))
                   :channel channel :timeout 2 :name "Bar temperature discovery")
                 (setf (thermometer-pending state) channel
                       (thermometer-discover-at state) (+ now 60000))))))
      (let ((had-reading (thermometer-primary state)))
        (prog1 (sample-temperatures state)
          (when (and had-reading (null (thermometer-primary state)))
            (setf (thermometer-discover-at state) (+ now 60000))))))))

(defun paint-temperature (canvas x y w h theme label text degrees)
  (let* ((value-width (measure-text text :font :mono-bold))
         (label-width (+ 5 (measure-text label :font :mono-small)))
         (wide (>= w (+ value-width label-width 6)))
         (left (+ x (max 1 (floor (- w value-width (if wide label-width 0)) 2)))))
    (when wide
      (canvas-draw-text canvas label left (+ y (max 0 (floor (- h 12) 2)))
                        (theme-semantic-fg theme :muted :surface :well) :font :mono-small))
    (canvas-draw-text canvas text (+ left (if wide label-width 0)) (+ y (max 0 (floor (- h 14) 2)))
                      (theme-semantic-fg theme (temperature-role degrees) :surface :well)
                      :font :mono-bold)))

(define-panel-instrument :temp-display
  :width 166 :bar :top-strip
  :documentation "CPU and GPU temperatures (Celsius). Warning at 75, hot at 90."
  :poll-fn 'poll-temperature
  :render-fn
  (lambda (inst canvas x y w h engine fp theme)
    (declare (ignore inst engine fp))
    (let* ((state *thermometer*)
           (gpu (thermometer-secondary state))
           (stack (and gpu (>= h 42)))
           (side (and gpu (not stack) (>= w 150)))
           (cw (if side (floor w 2) w)) (ch (if stack (floor h 2) h)))
      (let ((ramp (theme-chrome-ramp theme)))
        (generix.ui:paint-bevel canvas x y w h (theme-well-base theme)
                                (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                :sunken-p t :bevel 1))
      (paint-temperature canvas x y cw ch theme (thermometer-label state)
                         (thermometer-text state) (thermometer-primary state))
      (when (or side stack)
        (paint-temperature canvas (+ x (if side cw 0)) (+ y (if stack ch 0)) cw ch theme
                           "GPU" (thermometer-gpu-text state) gpu)))))
