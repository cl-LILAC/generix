(in-package #:generix.hardware-rack)

(defun level (n) (max 0 (min 100 (round n))))

;;; Publish snapshots by replacing one reference. Never mutate a device or
;;; list shared with the live reader. Only explicit user actions write commands.
(defclass bt-controller ()
  ((lock :initform (sb-thread:make-mutex :name "Hardware Rack Bluetooth") :reader bt-lock)
   (scan :initform (make-bt-scan-state) :accessor published-scan)))

(defmethod bt-read-scan-state ((b bt-controller))
  (sb-thread:with-mutex ((bt-lock b)) (published-scan b)))

(defun find-bt (address devices)
  (find address devices :key #'bt-address :test #'string-equal))

(defun without-bt (address devices)
  (remove address devices :key #'bt-address :test #'string-equal))

(defun update-bt (d &key (name (bt-name d)) (rssi (bt-rssi d)) (icon (bt-icon-kind d))
                         (paired (bt-paired-p d)) (trusted (bt-trusted-p d)) (connected (connected-p d)))
  (make-instance 'bt-device :name name :address (bt-address d) :rssi rssi :icon-kind icon
                 :paired-p paired :trusted-p trusted :connected-p connected))

(defun set-prompt (s kind &optional code text)
  (setf (bt-scan-prompt-kind s) kind (bt-scan-prompt-code s) code (bt-scan-prompt-text s) text))

(defun finish-pairing (s status)
  (set-prompt s :none)
  (setf (bt-scan-target s) nil (bt-scan-status s) status))

(defun pairing-answer (s decision pin)
  ;; Never insert unrestricted user input into the interactive command stream.
  (let ((yes (member decision '(t :yes :accept :confirm))))
    (when (and (bt-scan-target s) (or yes (member decision '(nil :no :reject))))
      (case (bt-scan-prompt-kind s)
        (:confirm-passkey (if yes "yes" "no"))
        (:display-passkey (unless yes (format nil "cancel-pairing ~A" (bt-address (bt-scan-target s)))))
        (:enter-pin (cond ((not yes) "")
                          ((and (stringp pin) (<= 1 (length pin) 16)
                                (every (lambda (c) (char<= #\0 c #\9)) pin))
                           pin)))))))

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

(defclass mock-hardware-backend (bt-controller)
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
       (unless on-p (bt-stop-scan b))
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

(defclass linux-hardware-backend (bt-controller)
  ((helper :initform nil :accessor bt-helper)
   (bluetoothctl :initarg :bluetoothctl :initform "bluetoothctl" :reader bluetoothctl-program)
   (runner :initarg :runner :initform #'command-output :reader runner)
   (sysfs :initarg :sysfs :initform #p"/sys/" :reader sysfs)
   (cache :initform (make-hash-table :synchronized t) :reader snapshots)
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

(defun bt-address-p (text)
  (and (stringp text) (= 17 (length text))
       (loop for c across text for i from 0
             always (if (= (mod i 3) 2) (char= c #\:) (digit-char-p c 16)))))

(defun bt-list-record (line)
  (when (and (uiop:string-prefix-p "Device " line) (> (length line) 25)
             (char= #\Space (char line 24)))
    (let ((mac (subseq line 7 24)))
      (when (bt-address-p mac) (values mac (subseq line 25))))))

(defun parse-bluetoothctl (paired connected &optional trusted)
  (let ((links (mapcar #'bt-list-record (lines connected)))
        (trusted-addresses (mapcar #'bt-list-record (lines trusted)))
        (rows nil))
    (dolist (line (lines paired) (nreverse rows))
      (multiple-value-bind (mac name) (bt-list-record line)
        (when mac
          (push (make-instance 'bt-device :name name :address mac
                  :connected-p (not (null (member mac links :test #'equalp)))
                  :trusted-p (not (null (member mac trusted-addresses :test #'equalp))))
                rows))))))

(defun read-network (b)
  (let* ((links (read-links b))
         (wifi (find-if #'interface-wireless-p links))
         (adapter (and wifi (interface-name wifi)))
         (nm (trim (run b "nmcli" "radio" "wifi")))
         (iw (when (and adapter (not nm))
               (run b "iwctl" "device" adapter "show")))
         (wireless (radio-state (or nm (property-value iw "Powered"))))
         (scan (bt-read-scan-state b))
         (bt (or (bt-scan-scanning-p scan)
                 (radio-state (property-value (run b "bluetoothctl" "show") "Powered:")))))
    (setf (wifi-driver b) (cond (nm :nmcli) (iw :iwctl)) (wifi-adapter b) adapter)
    (make-rack-state
     :links links :wifi wireless :bluetooth bt
     :networks (when (eq t wireless)
                 (if nm
                     (parse-nmcli (run b "nmcli" "-t" "-f" "IN-USE,SSID,SIGNAL,DEVICE"
                                       "device" "wifi" "list" "--rescan" "no"))
                     (parse-iwctl (run b "iwctl" "station" adapter "get-networks") adapter)))
     :paired (cond ((bt-scan-scanning-p scan) (bt-scan-paired scan))
                   ((eq t bt)
                    (parse-bluetoothctl (or (run b "bluetoothctl" "devices" "Paired")
                                            (run b "bluetoothctl" "paired-devices"))
                                        (run b "bluetoothctl" "devices" "Connected")
                                        (run b "bluetoothctl" "devices" "Trusted")))))))

(defmethod set-radio-power ((b linux-hardware-backend) radio on-p)
  (when (and (eq radio :bluetooth) (not on-p)) (bt-stop-scan b))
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

;;; Mock pairing shares the same power and paired-device state as Bay 4.
(defun nearby-devices ()
  (loop for (name address signal kind) in
          '(("Keychron K3" "02:00:00:00:10:01" -43 :keyboard)
            ("Sony WH-1000XM5" "02:00:00:00:10:02" -58 :audio)
            ("8BitDo Pro 2" "02:00:00:00:10:03" -71 :gamepad))
        collect (make-instance 'bt-device :name name :address address :rssi signal
                               :icon-kind kind :paired-p nil)))

(defmethod bt-start-scan ((b mock-hardware-backend))
  (when (eq t (rack-state-bluetooth (mock-state b)))
    (unless (bt-scan-scanning-p (published-scan b))
      (let ((paired (rack-state-paired (mock-state b))))
        (setf (published-scan b)
              (make-bt-scan-state :scanning-p t :status "Select a device to pair" :paired paired
                :devices (remove-if (lambda (d) (find-bt (bt-address d) paired)) (nearby-devices))))))
    t))

(defmethod bt-stop-scan ((b mock-hardware-backend))
  (setf (published-scan b) (make-bt-scan-state)) t)

(defun publish-mock-pairing (b s)
  (setf (rack-state-paired (mock-state b)) (bt-scan-paired s)
        (published-scan b) s)
  t)

(defun complete-mock-pairing (b s)
  (let ((d (bt-scan-target s)))
    (push (update-bt d :paired t :trusted t :connected t) (bt-scan-paired s))
    (setf (bt-scan-devices s) (without-bt (bt-address d) (bt-scan-devices s)))
    (finish-pairing s (format nil "Paired and connected to ~A" (bt-name d)))
    (publish-mock-pairing b s)))

(defmethod bt-pair-device ((b mock-hardware-backend) (device bt-device))
  (let* ((s (copy-bt-scan-state (published-scan b)))
         (d (find-bt (bt-address device) (bt-scan-devices s))))
    (when (and (bt-scan-scanning-p s) d (not (bt-scan-target s)))
      (setf (bt-scan-target s) d)
      (if (eq :keyboard (bt-icon-kind d))
          (progn
            (set-prompt s :confirm-passkey "482910" "Compare the codes on both devices.")
            (setf (bt-scan-status s) "Waiting for confirmation" (published-scan b) s) t)
          (complete-mock-pairing b s)))))

(defmethod bt-respond-pairing ((b mock-hardware-backend) decision &optional pin)
  (let* ((s (copy-bt-scan-state (published-scan b))) (answer (pairing-answer s decision pin)))
    (when answer
      (if (member decision '(nil :no :reject))
          (progn (finish-pairing s "Pairing rejected") (setf (published-scan b) s) t)
          (complete-mock-pairing b s)))))

(defmethod bt-trust-device ((b mock-hardware-backend) (device bt-device))
  (let* ((s (copy-bt-scan-state (published-scan b)))
         (paired (rack-state-paired (mock-state b)))
         (d (find-bt (bt-address device) paired)))
    (when d
      (setf (bt-scan-paired s) (substitute (update-bt d :trusted t) d paired))
      (publish-mock-pairing b s))))

(defmethod bt-unpair-device ((b mock-hardware-backend) (device bt-device))
  (let* ((s (copy-bt-scan-state (published-scan b)))
         (paired (rack-state-paired (mock-state b)))
         (d (find-bt (bt-address device) paired)))
    (when d
      (setf (bt-scan-paired s) (remove d paired))
      (when (bt-scan-scanning-p s)
        (push (update-bt d :paired nil :trusted nil :connected nil) (bt-scan-devices s)))
      (setf (bt-scan-status s) (format nil "Forgot ~A" (bt-name d)))
      (publish-mock-pairing b s))))

;;; bluetoothctl emits readline redraws, colored labels and prompts with no
;;; trailing newline. Match records at the start, never inside a device name.
(defun bt-clean-line (line)
  (let* ((clean (trim (with-output-to-string (out)
                        (loop with escape for c across line do
                          (cond ((char= c #\Escape) (setf escape :start))
                                ((eq escape :start) (setf escape (and (char= c #\[) :csi)))
                                (escape (when (char<= #\@ c #\~) (setf escape nil)))
                                ((graphic-char-p c) (write-char c out)))))))
         (prefix (and (uiop:string-prefix-p "[" clean) (search "]# " clean))))
    (when (and prefix (eql prefix (position #\] clean)))
      (setf clean (trim (subseq clean (+ prefix 3)))))
    (if (uiop:string-prefix-p "[agent]" clean) (trim (subseq clean 7)) clean)))

(defun bt-code (text)
  (when (and (>= (length text) 6)
             (loop for i below 6 always (digit-char-p (char text i)))
             (or (= (length text) 6) (not (digit-char-p (char text 6)))))
    (subseq text 0 6)))

(defun parse-bt-line (line)
  "Return event, then address and value or the six-digit code as a string."
  (let ((text (bt-clean-line line)))
    (flet ((starts (prefix) (uiop:string-prefix-p prefix text)))
      (cond
        ;; Only "devices Paired" prints bare Device records in this session.
        ((starts "Device ")
         (multiple-value-bind (mac name) (bt-list-record text)
           (when mac
             (if (equal name "not available") :failed (values :paired mac name)))))
        ((or (starts "[NEW] Device ") (starts "[CHG] Device ") (starts "[DEL] Device "))
         (when (>= (length text) 30)
           (let ((mac (subseq text 13 30)) (field (trim (subseq text 30))))
             (when (bt-address-p mac)
               (cond ((starts "[DEL]") (values :deleted mac))
                     ((starts "[NEW]") (values :new mac (if (plusp (length field)) field mac)))
                     ((uiop:string-prefix-p "RSSI:" field)
                      ;; Recent BlueZ includes a hex value before the signed dBm.
                      (let ((n (parse-integer field :start (1+ (or (position #\( field) 4))
                                              :junk-allowed t)))
                        (when (and n (<= -127 n 20)) (values :rssi mac n))))
                     ((uiop:string-prefix-p "Name: " field) (values :name mac (subseq field 6)))
                     ((uiop:string-prefix-p "Alias: " field) (values :name mac (subseq field 7)))
                     ((uiop:string-prefix-p "Icon: " field)
                      (values :icon mac
                              (cond ((search "keyboard" field) :keyboard)
                                    ((search "gaming" field) :gamepad)
                                    ((search "audio" field) :audio)
                                    (t :unknown))))
                     ((uiop:string-prefix-p "Connected: " field)
                      (values :connected mac (equal field "Connected: yes")))
                     ((uiop:string-prefix-p "Trusted: " field)
                      (values :trusted mac (equal field "Trusted: yes"))))))))
        ((and (starts "Confirm passkey ") (search "(yes/no):" text))
         (let ((code (bt-code (subseq text 16)))) (when code (values :confirm-passkey code))))
        ((starts "Passkey:")
         (let ((code (bt-code (trim (subseq text 8))))) (when code (values :display-passkey code))))
        ((or (starts "Enter PIN code:") (starts "Enter passkey (number in 0-999999):")) :enter-pin)
        ((equal text "Pairing successful") :success)
        ((or (starts "Failed to pair") (starts "Request canceled") (starts "Authentication failed"))
         :failed)
        ((or (starts "Failed to start discovery") (starts "No default controller")
             (starts "Failed to register agent")) :unavailable)))))

(defun bt-device-event (s event mac value)
  (let* ((paired (find-bt mac (bt-scan-paired s)))
         (existing (find-bt mac (bt-scan-devices s)))
         (device (or paired existing)))
    (cond
      ((eq event :paired)
       (unless (or paired (>= (length (bt-scan-paired s)) 256))
         (setf (bt-scan-devices s) (without-bt mac (bt-scan-devices s)))
         (push (if existing (update-bt existing :paired t :name value)
                   (make-instance 'bt-device :address mac :name value))
               (bt-scan-paired s))
         t))
      ((eq event :deleted)
       (when (or existing paired)
         (setf (bt-scan-paired s) (without-bt mac (bt-scan-paired s)))
         (setf (bt-scan-devices s) (without-bt mac (bt-scan-devices s)))
         (when (and (bt-scan-target s) (string-equal mac (bt-address (bt-scan-target s))))
           (finish-pairing s "Device disappeared"))
         t))
      ((and paired (not (member event '(:connected :trusted)))) nil)
      ((and (not device) (member event '(:new :name :rssi))
            (< (length (bt-scan-devices s)) 64))
       (setf (bt-scan-devices s)
             (append (bt-scan-devices s)
                     (list (make-instance 'bt-device :address mac :paired-p nil
                             :name (if (eq event :rssi) mac value)
                             :rssi (when (eq event :rssi) value))))) t)
      (device
       (let ((next (case event
                     ((:new :name) (unless (equal value (bt-name device)) (update-bt device :name value)))
                     (:rssi (unless (eql value (bt-rssi device)) (update-bt device :rssi value)))
                     (:icon (update-bt device :icon value))
                     (:connected (update-bt device :connected value))
                     (:trusted (update-bt device :trusted value)))))
         (when next
           (if paired
               (setf (bt-scan-paired s) (substitute next device (bt-scan-paired s)))
               (setf (bt-scan-devices s) (substitute next device (bt-scan-devices s))))
           t))))))

(defun consume-bt-line (old line)
  "Pure transition for the reader. Return a snapshot and optional agent commands."
  (multiple-value-bind (event arg value) (parse-bt-line line)
    (unless event (return-from consume-bt-line old))
    (let ((s (copy-bt-scan-state old)) (target (bt-scan-target old)))
      (case event
        ((:new :name :icon :rssi :connected :trusted :deleted :paired)
         (if (bt-device-event s event arg value) s old))
        (:unavailable
         (finish-pairing s "Discovery unavailable. Check Bluetooth power and BlueZ.")
         (setf (bt-scan-scanning-p s) nil) s)
        (otherwise
         ;; Never trust an unsolicited connection or accept a foreign prompt.
         (unless target (return-from consume-bt-line old))
         (case event
           (:failed (finish-pairing s "Pairing failed or was canceled") s)
           (:success
            ;; Some controllers report Connected before Pairing successful.
            (let* ((mac (bt-address target))
                   (latest (or (find-bt mac (bt-scan-devices s)) target)))
              (setf (bt-scan-devices s) (without-bt mac (bt-scan-devices s)))
              (unless (find-bt mac (bt-scan-paired s))
                (push (update-bt latest :paired t) (bt-scan-paired s)))
              (finish-pairing s (format nil "Paired with ~A" (bt-name target)))
              (values s (list (format nil "trust ~A" mac) (format nil "connect ~A" mac)
                              "devices Paired"))))
           (otherwise
            (set-prompt s event arg
              (ecase event
                (:confirm-passkey "Confirm only if both devices show the same code.")
                (:display-passkey "Type this code on the other device, then press Enter.")
                (:enter-pin "Enter the numeric PIN for this device.")))
            s)))))))

;;; One reader owns the pipe in both directions. The compositor can replace
;;; or inspect a snapshot without ever waiting on a read or writing to a pipe.
(defstruct bt-session process thread stopping commands)

(defun send-bt-commands (process commands)
  (when commands
    (sb-ext:with-timeout 0.2
      (let ((stream (sb-ext:process-input process)))
        (dolist (command commands) (write-line command stream))
        (finish-output stream)))))

(defun queue-bt (helper command)
  ;; Called with BT-LOCK. User actions cannot create an unbounded backlog.
  (when (and helper (not (bt-session-stopping helper))
             (< (length (bt-session-commands helper)) 16))
    (push command (bt-session-commands helper)) t))

(defun publish-bt-line (b helper line)
  (sb-thread:with-mutex ((bt-lock b))
    (unless (bt-session-stopping helper)
      (multiple-value-bind (s commands) (consume-bt-line (published-scan b) line)
        (unless (eq (bt-scan-paired s) (bt-scan-paired (published-scan b)))
          (remhash :network (snapshots b)))
        (setf (published-scan b) s)
        (dolist (command commands) (queue-bt helper command))))))

(defun read-bt-session (b helper)
  (let* ((process (bt-session-process helper))
         (fd (sb-sys:fd-stream-fd (sb-ext:process-output process)))
         (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
         (record (make-array 1024 :element-type '(unsigned-byte 8)))
         (used 0) (overflow nil)
         (deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
    (labels ((flush-record (partial)
               (when (and (plusp used) (not overflow))
                 (let ((line (sb-ext:octets-to-string record :end used
                               :external-format '(:utf-8 :replacement #\Replacement_Character))))
                   ;; Readline waits for input without printing a newline.
                   (when (or (not partial)
                             (member (parse-bt-line line) '(:confirm-passkey :display-passkey :enter-pin)))
                     (publish-bt-line b helper line)
                     (setf used 0))))
               (unless partial (setf used 0 overflow nil))))
      (send-bt-commands process '("agent DisplayYesNo" "default-agent" "scan on" "devices Paired"))
      (loop
        (let ((commands
                (sb-thread:with-mutex ((bt-lock b))
                  (when (or (bt-session-stopping helper) (not (bt-scan-scanning-p (published-scan b))))
                    (return (bt-scan-status (published-scan b))))
                  (nreverse (shiftf (bt-session-commands helper) nil)))))
          (send-bt-commands process commands))
        (when (>= (get-internal-real-time) deadline) (return "Scan timed out. Reopen to scan again."))
        (unless (sb-ext:process-alive-p process) (return "Bluetooth service unavailable"))
        (if (sb-unix:unix-simple-poll fd :input 0)
            (multiple-value-bind (count errno)
                (sb-sys:with-pinned-objects (chunk)
                  (sb-unix:unix-read fd (sb-sys:vector-sap chunk) (length chunk)))
              (cond
                ((null count) (unless (= errno sb-unix:eintr) (return "Bluetooth read failed")))
                ((zerop count) (return "Bluetooth session ended"))
                (t
                 (dotimes (i count)
                   (let ((byte (aref chunk i)))
                     (cond ((or (= byte 10) (= byte 13)) (flush-record nil))
                           ((= used (length record)) (setf overflow t))
                           (t (setf (aref record used) byte) (incf used)))))
                 (flush-record t))))
            (sleep 0.02))))))

(defun reap-bt-process (process prompt)
  (when (sb-ext:process-alive-p process)
    (handler-case
        (send-bt-commands process
          (case prompt
            (:confirm-passkey '("no" "scan off" "quit"))
            (:enter-pin '("" "scan off" "quit"))
            (t '("scan off" "quit"))))
      (serious-condition () nil))
    (loop repeat 20 while (sb-ext:process-alive-p process) do (sleep 0.005))
    (when (sb-ext:process-alive-p process) (ignore-errors (sb-ext:process-kill process 9))))
  (ignore-errors (sb-ext:process-wait process))
  (ignore-errors (sb-ext:process-close process)))

(defun run-bt-session (b helper)
  (let ((status "Bluetooth session failed"))
    (unwind-protect
         (handler-case (setf status (read-bt-session b helper))
           (serious-condition () nil))
      (reap-bt-process (bt-session-process helper) (bt-scan-prompt-kind (bt-read-scan-state b)))
      (sb-thread:with-mutex ((bt-lock b))
        (when (eq helper (bt-helper b))
          (setf (bt-helper b) nil
                (published-scan b) (make-bt-scan-state :status (if (bt-session-stopping helper)
                                                                   "Discovery stopped" status))))))))

(defmethod bt-start-scan ((b linux-hardware-backend))
  (sb-thread:with-mutex ((bt-lock b))
    (when (bt-helper b)
      (return-from bt-start-scan (not (bt-session-stopping (bt-helper b)))))
    (let* ((cached (cdr (gethash :network (snapshots b))))
           ;; BlueZ can auto-register before reading its first command.
           (argv (list "LC_ALL=C" (bluetoothctl-program b) "--agent" "DisplayYesNo"))
           (process (ignore-errors
                      (sb-ext:run-program "env" argv :search t :wait nil
                        :input :stream :output :stream :error :output :external-format :utf-8)))
           (helper (and process (make-bt-session :process process))))
      (when helper
        (setf (bt-helper b) helper
              (published-scan b) (make-bt-scan-state :scanning-p t :status "Select a device to pair"
                                    :paired (when cached (rack-state-paired cached))))
        (setf (bt-session-thread helper)
              (ignore-errors (sb-thread:make-thread (lambda () (run-bt-session b helper))
                                                    :name "Hardware Rack Bluetooth reader")))
        (when (bt-session-thread helper) (return-from bt-start-scan t))
        (reap-bt-process process :none))
      (setf (bt-helper b) nil (published-scan b) (make-bt-scan-state :status "Cannot start bluetoothctl"))
      nil)))

(defmethod bt-stop-scan ((b linux-hardware-backend))
  (let ((helper (sb-thread:with-mutex ((bt-lock b))
                  (when (bt-helper b) (setf (bt-session-stopping (bt-helper b)) t) (bt-helper b)))))
    ;; The reader owns normal cleanup. A wedged process cannot hold the UI.
    (when helper
      (let ((thread (bt-session-thread helper)))
        (sb-thread:join-thread thread :timeout 0.4 :default nil)
        (when (sb-thread:thread-alive-p thread)
          (ignore-errors (sb-ext:process-kill (bt-session-process helper) 9))
          (sb-thread:join-thread thread :timeout 0.3 :default nil))))
    (remhash :network (snapshots b))
    t))

(defmethod bt-pair-device ((b linux-hardware-backend) (device bt-device))
  (sb-thread:with-mutex ((bt-lock b))
    (let* ((s (copy-bt-scan-state (published-scan b)))
           (mac (bt-address device))
           (d (find-bt mac (bt-scan-devices s))))
      (when (and (bt-scan-scanning-p s) d (not (bt-scan-target s)) (bt-address-p mac)
                 (queue-bt (bt-helper b) (format nil "pair ~A" mac)))
        (setf (bt-scan-target s) d (bt-scan-status s) "Waiting for device..."
              (published-scan b) s) t))))

(defmethod bt-respond-pairing ((b linux-hardware-backend) decision &optional pin)
  (sb-thread:with-mutex ((bt-lock b))
    (let* ((s (copy-bt-scan-state (published-scan b)))
           (answer (pairing-answer s decision pin)))
      (when (and answer (queue-bt (bt-helper b) answer))
        (if (member decision '(nil :no :reject))
            (finish-pairing s "Pairing rejected")
            (progn (set-prompt s :none) (setf (bt-scan-status s) "Waiting for device...")))
        (setf (published-scan b) s) t))))

(defun paired-command (b device command)
  (let ((mac (bt-address device)))
    (when (and (bt-paired-p device) (bt-address-p mac))
      (remhash :network (snapshots b))
      (if (bt-helper b)
          (sb-thread:with-mutex ((bt-lock b))
            (and (not (bt-scan-target (published-scan b)))
                 (queue-bt (bt-helper b) (format nil "~A ~A" command mac))))
          (run b "bluetoothctl" command mac)))))

(defmethod bt-unpair-device ((b linux-hardware-backend) (d bt-device))
  (paired-command b d "remove"))

(defmethod bt-trust-device ((b linux-hardware-backend) (d bt-device))
  (paired-command b d "trust"))

(defmethod set-device-connected ((b linux-hardware-backend) (d bt-device) connected)
  (paired-command b d (if connected "connect" "disconnect")))
