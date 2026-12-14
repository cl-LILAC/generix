(in-package #:generix.hardware-rack)

(defun level (n) (max 0 (min 100 (round n))))

;;; In-memory hardware. Each instance owns all of its mutable objects.
(defun demo-state ()
  (make-rack-state
   :devices
   (list (make-instance 'audio-device :id 40 :kind :sink :name "Studio monitors" :volume 72 :default-p t)
         (make-instance 'audio-device :id 41 :kind :sink :name "USB headphones" :volume 45)
         (make-instance 'audio-device :id 42 :kind :source :name "Desk microphone" :volume 55 :default-p t)
         (make-instance 'audio-device :id 43 :kind :source :name "Line input" :volume 35))
   :streams
   (list (make-instance 'audio-stream :id 61 :name "Music Player" :volume 85)
         (make-instance 'audio-stream :id 62 :name "Web Browser" :volume 40)
         (make-instance 'audio-stream :id 63 :name "Voice Chat" :volume 65 :muted-p t))
   :brightness 70
   :supplies (list (make-instance 'power-supply-state :name "BAT0" :status "Discharging"
                                  :charge 78 :watts 12.4 :volts 11.86))
   :profile :balanced
   :links (list (make-instance 'net-interface :name "enp3s0")
                (make-instance 'net-interface :name "wlan0" :wireless-p t :connected-p t))
   :wifi t :bluetooth t
   :networks (loop for (name signal connected) in '(("Studio" 93 t) ("Workshop" 76) ("Guest" 51))
                   collect (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid name
                                          :signal signal :connected-p connected))
   :paired (list (make-instance 'bt-device :name "Studio keys" :address "02:00:00:00:00:01" :connected-p t)
                 (make-instance 'bt-device :name "Headphones" :address "02:00:00:00:00:02"))))

(defclass mock-hardware-backend ()
  ((state :initarg :state :initform (demo-state) :reader mock-state)
   (outputs :initform
            (list (make-instance 'display-output :name "eDP-1" :width 1920 :height 1080
                                  :refresh-mhz 60000 :scale 1.25 :primary-p t)
                  (make-instance 'display-output :name "DP-1" :width 2560 :height 1440
                                  :refresh-mhz 144000 :scale 1.0))
            :reader display-outputs)))

(defmethod read-hardware ((b mock-hardware-backend) tab &key force)
  (declare (ignore tab force))
  (mock-state b))

(defun mock-audio-node-p (b n)
  (let ((s (mock-state b)))
    (or (member n (rack-state-devices s)) (member n (rack-state-streams s)))))

(defmethod set-audio-volume ((b mock-hardware-backend) (n audio-node) percent)
  (when (mock-audio-node-p b n) (setf (audio-volume n) (level percent)) t))

(defmethod set-audio-mute ((b mock-hardware-backend) (n audio-node) muted-p)
  (when (mock-audio-node-p b n) (setf (audio-muted-p n) muted-p) t))

(defmethod select-audio-device ((b mock-hardware-backend) (d audio-device))
  (let ((devices (rack-state-devices (mock-state b))))
    (when (member d devices)
      (dolist (other devices t)
        (when (eq (audio-kind d) (audio-kind other))
          (setf (audio-default-p other) (eq other d)))))))

(defmethod set-brightness ((b mock-hardware-backend) percent)
  (setf (rack-state-brightness (mock-state b)) (level percent)) t)

(defmethod set-power-profile ((b mock-hardware-backend) profile)
  (when (member profile '(:low-power :balanced :performance))
    (setf (rack-state-profile (mock-state b)) profile) t))

(defmethod set-radio-power ((b mock-hardware-backend) radio on-p)
  (let ((s (mock-state b)))
    (ecase radio
      (:wifi
       (setf (rack-state-wifi s) on-p)
       (unless on-p
         (dolist (network (rack-state-networks s)) (setf (connected-p network) nil))
         (dolist (link (rack-state-links s))
           (when (interface-wireless-p link) (setf (connected-p link) nil)))))
      (:bluetooth
       (setf (rack-state-bluetooth s) on-p)
       (unless on-p (dolist (d (rack-state-paired s)) (setf (connected-p d) nil)))))
    t))

(defmethod set-device-connected ((b mock-hardware-backend) (n net-interface) connected)
  (let ((s (mock-state b)))
    (when (and (eq t (rack-state-wifi s)) (member n (rack-state-networks s)))
      (when connected
        (dolist (other (rack-state-networks s))
          (when (equal (interface-name other) (interface-name n))
            (setf (connected-p other) nil))))
      (setf (connected-p n) connected)
      (dolist (link (rack-state-links s))
        (when (equal (interface-name link) (interface-name n))
          (setf (connected-p link)
                (some (lambda (row) (and (equal (interface-name row) (interface-name n))
                                          (connected-p row)))
                      (rack-state-networks s)))))
      t)))

(defmethod set-device-connected ((b mock-hardware-backend) (d bt-device) connected)
  (let ((s (mock-state b)))
    (when (and (eq t (rack-state-bluetooth s)) (member d (rack-state-paired s)))
      (setf (connected-p d) connected) t)))

;;; Linux adapters. No shell interpolation, prompts, indefinite waits or
;;; partial snapshots from a truncated command. Empty stdout is still success.
(defun command-output (argv)
  (ignore-errors
    (multiple-value-bind (out err status truncated)
        (async:run-bounded-command (list* "env" "LC_ALL=C" argv)
          :timeout (if (member "connect" argv :test #'equal) 8 2)
          :output-limit (if (equal (car argv) "pw-dump") (* 8 1024 1024) 65536)
          :error-limit 1024)
      (declare (ignore err))
      (when (and (zerop status) (not truncated)) out))))

(defclass linux-hardware-backend ()
  ((runner :initarg :runner :initform #'command-output :reader runner)
   (sysfs :initarg :sysfs :initform #p"/sys/" :reader sysfs)
   (cache :initform (make-hash-table) :reader snapshots)
   (wifi-driver :initform nil :accessor wifi-driver)
   (wifi-adapter :initform nil :accessor wifi-adapter)
   (profile-driver :initform nil :accessor profile-driver)))

(defun run (b &rest argv)
  (ignore-errors (funcall (runner b) argv)))

(defun trim (text)
  (when text (string-trim '(#\Space #\Tab #\Return #\Newline) text)))

(defun lines (text)
  (when text (uiop:split-string text :separator '(#\Newline))))

(defun sys-line (root file)
  (ignore-errors
    (with-open-file (s (merge-pathnames file root) :if-does-not-exist nil)
      (when s (trim (read-line s nil))))))

(defun sys-int (root file)
  (ignore-errors (parse-integer (sys-line root file))))

(defun class-devices (b pattern)
  (ignore-errors (directory (merge-pathnames pattern (sysfs b)) :resolve-symlinks nil)))

(defun device-name (dir) (car (last (pathname-directory dir))))

;;; PipeWire. Props channelVolumes are linear amplitude. wpctl's displayed
;;; volume (and set-volume percentages) use its cube root.
(defun parse-wpctl-volume (text)
  (let ((text (trim text)))
    (when (and text (uiop:string-prefix-p "Volume:" text))
      (let* ((value (trim (subseq text 7)))
             (end (position-if (lambda (c) (member c '(#\Space #\Tab))) value))
             (number (ignore-errors (parse-json (subseq value 0 end)))))
        (when (and (realp number) (<= 0 number))
          (values (round (* number 100)) (not (null (search "[MUTED]" value)))))))))

(defun default-node-name (objects key)
  (loop for obj across objects
        for entries = (json-field obj "metadata")
        thereis (and (vectorp entries)
                     (loop for entry across entries
                           when (equal (json-field entry "key") key)
                             return (let ((v (json-field entry "value")))
                                      (json-field (if (stringp v) (ignore-errors (parse-json v)) v)
                                                  "name"))))))

(defun pipewire-node (obj sink source)
  (let* ((info (json-field obj "info"))
         (props (json-field info "props"))
         (class (json-field props "media.class"))
         (id (json-field obj "id"))
         (name (json-field props "node.name"))
         (kind (cond ((equal class "Audio/Sink") :sink)
                     ((equal class "Audio/Source") :source)
                     ((member class '("Stream/Output/Audio" "Stream/Input/Audio") :test #'equal)
                      :stream))))
    (when (and kind (integerp id)
               (equal "PipeWire:Interface:Node" (json-field obj "type" "PipeWire:Interface:Node")))
      (let* ((params (json-field (json-field info "params") "Props"))
             (settings (and (vectorp params) (plusp (length params)) (aref params 0)))
             (channels (json-field settings "channelVolumes"))
             (gain (if (and (vectorp channels) (plusp (length channels)))
                       (reduce #'max channels) (json-field settings "volume")))
             (label (or (and (eq kind :stream) (json-field props "application.name"))
                        (json-field props "node.description") (json-field props "media.name")
                        (json-field props "node.nick") name (format nil "Node ~D" id)))
             (n (if (eq kind :stream)
                    (make-instance 'audio-stream :id id :name label)
                    (make-instance 'audio-device :id id :name label :kind kind
                      :default-p (and name (equal name (if (eq :sink kind) sink source)))))))
        (setf (audio-volume n) (when (and (realp gain) (>= gain 0))
                                 (round (* 100 (expt gain (/ 1d0 3)))))
              (audio-muted-p n) (eq t (json-field settings "mute")))
        n))))

(defun parse-pw-dump (text)
  (let* ((dump (ignore-errors (parse-json text)))
         (objects (if (vectorp dump) dump #()))
         (sink (default-node-name objects "default.audio.sink"))
         (source (default-node-name objects "default.audio.source"))
         devices streams)
    (loop for obj across objects for n = (ignore-errors (pipewire-node obj sink source))
          do (typecase n (audio-device (push n devices)) (audio-stream (push n streams))))
    (make-rack-state :devices (nreverse devices) :streams (nreverse streams))))

(defun read-audio (b)
  (let ((s (parse-pw-dump (run b "pw-dump"))))
    (dolist (kind '(:sink :source))
      (let* ((sink-p (eq kind :sink))
             (alias (if sink-p "@DEFAULT_AUDIO_SINK@" "@DEFAULT_AUDIO_SOURCE@"))
             (default (default-audio-device s kind)))
        (multiple-value-bind (pct muted) (parse-wpctl-volume (run b "wpctl" "get-volume" alias))
          (when pct
            ;; Keep the default controls usable without pw-dump or metadata.
            (unless default
              (setf default (make-instance 'audio-device :kind kind :default-p t :id alias
                              :name (if sink-p "Default output" "Default input")))
              (push default (rack-state-devices s)))
            (setf (audio-volume default) pct (audio-muted-p default) muted)))))
    ;; Some clients omit Props. Never fan out into one subprocess per
    ;; stream on a large graph. Stop on the first unavailable volume query.
    (loop with budget = 4 for n in (rack-state-streams s)
          while (plusp budget)
          unless (audio-volume n) do
            (decf budget)
            (multiple-value-bind (pct muted)
                (parse-wpctl-volume (run b "wpctl" "get-volume" (princ-to-string (audio-id n))))
              (unless pct (return))
              (setf (audio-volume n) pct (audio-muted-p n) muted)))
    s))

(defun wpctl-write (b command n &rest arguments)
  (remhash :audio (snapshots b))
  (apply #'run b "wpctl" command (princ-to-string (audio-id n)) arguments))

(defmethod set-audio-volume ((b linux-hardware-backend) (n audio-node) percent)
  (wpctl-write b "set-volume" n (format nil "~D%" (level percent))))

(defmethod set-audio-mute ((b linux-hardware-backend) (n audio-node) muted-p)
  (wpctl-write b "set-mute" n (if muted-p "1" "0")))

(defmethod select-audio-device ((b linux-hardware-backend) (d audio-device))
  (and (integerp (audio-id d)) (wpctl-write b "set-default" d)))

(defmethod display-outputs ((b linux-hardware-backend))
  (ignore-errors (funcall displays:*display-probe-fn*)))

(defmethod set-brightness ((b linux-hardware-backend) percent)
  (remhash :display (snapshots b))
  (ignore-errors (generix.brightness:brightness-set-percent (level percent))))

;;; Power supply class units are microvolts, microamps and microwatts.
(defun read-supply (dir)
  (let ((type (sys-line dir "type")))
    (cond
      ((equal type "Battery")
       (let* ((voltage (sys-int dir "voltage_now"))
              (current (sys-int dir "current_now"))
              (power (sys-int dir "power_now")))
         (make-instance 'power-supply-state :name (device-name dir)
           :charge (sys-int dir "capacity") :status (or (sys-line dir "status") "Unknown")
           :volts (and voltage (/ voltage 1d6))
           :watts (cond (power (/ (abs power) 1d6))
                        ((and voltage current) (/ (abs (* voltage current)) 1d12))))))
      ((eql 1 (sys-int dir "online"))
       (make-instance 'power-supply-state :name (device-name dir) :status "Online")))))

(defparameter *profiles*
  '((:low-power "power-saver" "low-power" "quiet" "cool")
    (:balanced "balanced" "balanced-performance")
    (:performance "performance")))

(defun read-power (b)
  (let* ((ppd (trim (run b "powerprofilesctl" "get")))
         (acpi (unless ppd (sys-line (sysfs b) "firmware/acpi/platform_profile")))
         (profile (find-if (lambda (p) (member (or ppd acpi) (cdr p) :test #'equal)) *profiles*)))
    (setf (profile-driver b) (cond (ppd :ppd) (acpi :acpi)))
    (make-rack-state :profile (car profile)
      :supplies (remove nil (mapcar #'read-supply (class-devices b "class/power_supply/*/"))))))

(defmethod set-power-profile ((b linux-hardware-backend) profile)
  (unless (profile-driver b) (read-hardware b :power))
  (remhash :power (snapshots b))
  (let ((names (cdr (assoc profile *profiles*))))
    (when names
      (case (profile-driver b)
        (:ppd (run b "powerprofilesctl" "set" (first names)))
        (:acpi
         (let* ((choices (sys-line (sysfs b) "firmware/acpi/platform_profile_choices"))
                (available (and choices (uiop:split-string choices)))
                (name (if available
                          (find-if (lambda (n) (member n available :test #'equal)) names)
                          (if (eq :low-power profile) "low-power" (first names)))))
           (when name
             (ignore-errors
               (with-open-file (out (merge-pathnames "firmware/acpi/platform_profile" (sysfs b))
                                    :direction :output :if-exists :overwrite :if-does-not-exist nil)
                 (when out (write-line name out) t))))))))))

;;; Link status is independent of the wireless daemon. Retain class names
;;; through symlinks, including when the adapter has no carrier.
(defun read-links (b)
  (loop for dir in (class-devices b "class/net/*/")
        for name = (device-name dir)
        unless (equal name "lo")
          collect (make-instance 'net-interface :name name
                    :connected-p (equal (sys-line dir "operstate") "up")
                    :wireless-p (or (uiop:string-prefix-p "wl" name)
                                    (not (null (ignore-errors
                                                 (probe-file (merge-pathnames "wireless/" dir)))))))))

(defun nm-fields (line)
  ;; nmcli -t backslash-escapes colons and backslashes inside SSIDs.
  (let ((field (make-string-output-stream)) escaped fields)
    (loop for c across line do
      (cond (escaped (write-char c field) (setf escaped nil))
            ((char= c #\\) (setf escaped t))
            ((char= c #\:) (push (get-output-stream-string field) fields))
            (t (write-char c field))))
    (nreverse (cons (get-output-stream-string field) fields))))

(defun parse-nmcli (text)
  (let (rows)
    (loop for line in (lines text)
          for (active ssid signal adapter) = (nm-fields line)
          when (and (plusp (length ssid)) (plusp (length adapter))
                    (not (find-if (lambda (n) (and (equal ssid (interface-ssid n))
                                                   (equal adapter (interface-name n)))) rows)))
            do (push (make-instance 'net-interface :name adapter :ssid ssid :wireless-p t
                       :signal (parse-integer signal :junk-allowed t) :connected-p (equal active "*"))
                     rows))
    (nreverse rows)))

(defun parse-iwctl (text adapter)
  ;; iwd prints a fixed-width table. The security column marks the end of
  ;; the SSID, so embedded spaces in a network name are significant.
  (let (column rows)
    (dolist (line (lines text) (nreverse rows))
      (cond ((and (search "Network name" line) (search "Security" line))
             (setf column (search "Security" line)))
            ((and column (> (length line) column)
                  (not (find #\Escape line)))
             (let* ((field (trim (subseq line 0 column)))
                    (connected (uiop:string-prefix-p ">" field))
                    (ssid (if connected (trim (subseq field 1)) field))
                    (stars (count #\* line :start column)))
               (when (and (plusp (length ssid)) (plusp stars))
                 (push (make-instance 'net-interface :name adapter :ssid ssid :wireless-p t
                         :signal (min 100 (* 25 stars)) :connected-p connected) rows))))))))

(defun property-value (text key)
  (loop for line in (lines text) for field = (trim line)
        when (uiop:string-prefix-p key field)
          return (trim (subseq field (length key)))))

(defun radio-state (value)
  (cond ((member value '("enabled" "yes" "on") :test #'equal) t)
        ((member value '("disabled" "no" "off") :test #'equal) nil)
        (t :unavailable)))

(defun parse-bluetoothctl (paired connected)
  (let (rows)
    (dolist (line (lines paired) (nreverse rows))
      (when (and (uiop:string-prefix-p "Device " line) (> (length line) 25)
                 (char= #\Space (char line 24)))
        (let ((address (subseq line 7 24)))
          (push (make-instance 'bt-device :name (subseq line 25) :address address
                  :connected-p (not (null (and connected (search address connected :test #'char-equal)))))
                rows))))))

(defun read-network (b)
  (let* ((links (read-links b))
         (wifi (find-if #'interface-wireless-p links))
         (adapter (and wifi (interface-name wifi)))
         (nm (trim (run b "nmcli" "radio" "wifi")))
         (iw (when (and adapter (not nm))
               (run b "iwctl" "device" adapter "show")))
         (wireless (radio-state (or nm (property-value iw "Powered"))))
         (bt (radio-state (property-value (run b "bluetoothctl" "show") "Powered:"))))
    (setf (wifi-driver b) (cond (nm :nmcli) (iw :iwctl)) (wifi-adapter b) adapter)
    (make-rack-state
     :links links :wifi wireless :bluetooth bt
     :networks (when (eq t wireless)
                 (if nm
                     (parse-nmcli (run b "nmcli" "-t" "-f" "IN-USE,SSID,SIGNAL,DEVICE"
                                       "device" "wifi" "list" "--rescan" "no"))
                     (parse-iwctl (run b "iwctl" "station" adapter "get-networks") adapter)))
     :paired (when (eq t bt)
               (parse-bluetoothctl (or (run b "bluetoothctl" "devices" "Paired")
                                       (run b "bluetoothctl" "paired-devices"))
                                   (run b "bluetoothctl" "devices" "Connected"))))))

(defmethod set-radio-power ((b linux-hardware-backend) radio on-p)
  (when (and (eq radio :wifi) (not (wifi-driver b))) (read-hardware b :network))
  (remhash :network (snapshots b))
  (let ((word (if on-p "on" "off")))
    (ecase radio
      (:wifi (case (wifi-driver b)
               (:nmcli (run b "nmcli" "radio" "wifi" word))
               (:iwctl (run b "iwctl" "device" (wifi-adapter b) "set-property" "Powered" word))))
      (:bluetooth (run b "bluetoothctl" "power" word)))))

(defmethod set-device-connected :before ((b linux-hardware-backend) device connected)
  (declare (ignore device connected))
  (remhash :network (snapshots b)))

(defmethod set-device-connected ((b linux-hardware-backend) (n net-interface) connected)
  (let ((ssid (interface-ssid n)) (adapter (interface-name n)))
    (when ssid
      (case (wifi-driver b)
        (:nmcli (if connected
                    (run b "nmcli" "-w" "7" "device" "wifi" "connect" ssid "ifname" adapter)
                    (run b "nmcli" "device" "disconnect" adapter)))
        (:iwctl (if connected
                    (run b "iwctl" "station" adapter "connect" ssid)
                    (run b "iwctl" "station" adapter "disconnect")))))))

(defmethod set-device-connected ((b linux-hardware-backend) (d bt-device) connected)
  (run b "bluetoothctl" (if connected "connect" "disconnect") (bt-address d)))

(defmethod read-hardware ((b linux-hardware-backend) tab &key force)
  (let ((entry (gethash tab (snapshots b))))
    (if (and entry (not force) (< (get-internal-real-time) (car entry)))
        (cdr entry)
        (let ((s (ecase tab
                   (:audio (read-audio b))
                   (:display (make-rack-state
                              :brightness (ignore-errors (generix.brightness:brightness-get-percent))))
                   (:power (read-power b))
                   (:network (read-network b)))))
          (setf (gethash tab (snapshots b))
                (cons (+ (get-internal-real-time) (* 2 internal-time-units-per-second)) s))
          s))))
