(in-package #:generix.hardware-rack)

(defun level (n) (max 0 (min 100 (round n))))

(defun strip-ansi-escapes (text)
  "Remove ANSI CSI, OSC, and simple ESC escape sequences from TEXT."
  (when (stringp text)
    (if (not (find #\Escape text))
        text
        (with-output-to-string (out)
          (loop with state = nil
                with len = (length text)
                for i below len
                for c = (char text i)
                do (cond
                     ((eq state :csi)
                      ;; CSI terminates on a final byte in #x40..#x7e ('@'..'~').
                      (when (char<= #\@ c #\~) (setf state nil)))
                     ((eq state :osc)
                      (cond ((= (char-code c) 7) (setf state nil))
                            ((char= c #\Escape) (setf state :osc-esc))))
                     ((eq state :osc-esc)
                      (setf state nil))
                     ((eq state :esc)
                      (cond ((char= c #\[) (setf state :csi))
                            ((char= c #\]) (setf state :osc))
                            ((member c '(#\( #\) #\* #\+)) (setf state :charset))
                            (t (setf state nil))))
                     ((eq state :charset)
                      (setf state nil))
                     ((char= c #\Escape)
                      (setf state :esc))
                     (t (write-char c out))))))))

(defun safe-single-line-p (text &key (allow-empty nil) (max-length 256))
  (and (stringp text)
       (<= (if allow-empty 0 1) (length text) max-length)
       (notany (lambda (c) (member c '(#\Newline #\Return #\Nul))) text)))

(defun valid-block-device-path-p (path)
  "Return T when PATH is a safe /dev/ block device path suitable for udisksctl."
  (and (stringp path)
       (<= 6 (length path) 64)
       (uiop:string-prefix-p "/dev/" path)
       (not (search ".." path))
       (loop for i from 5 below (length path)
             for c = (char path i)
             always (or (alphanumericp c) (member c '(#\/ #\_ #\- #\.))))))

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
  (let* ((networks
           (list (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Studio"
                                :signal 93 :security "psk" :known-p t :connected-p t
                                :ip-address "192.168.1.42" :frequency "5220 MHz (5 GHz)")
                 (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Workshop"
                                :signal 76 :security "psk" :known-p t :connected-p nil)
                 (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Guest"
                                :signal 51 :security "open" :known-p nil :connected-p nil)
                 (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Cafe Secure"
                                :signal 64 :security "psk" :known-p nil :connected-p nil)))
         (known
           (list (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Studio"
                                :security "psk" :known-p t :connected-p t)
                 (make-instance 'net-interface :name "wlan0" :wireless-p t :ssid "Workshop"
                                :security "psk" :known-p t :connected-p nil))))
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
     :cards
     (list (make-instance 'audio-card
             :id 46 :name "alsa_card.pci-0000_03_00.1"
             :description "GPU HDMI / Analog"
             :active-profile "output:hdmi-stereo"
             :profiles '(("output:hdmi-stereo" . "Digital Stereo (HDMI) Output")
                         ("output:analog-stereo" . "Analog Stereo Output")
                         ("pro-audio" . "Pro Audio")
                         ("off" . "Off")))
           (make-instance 'audio-card
             :id 52 :name "bluez_card.02_00_00_00_00_02"
             :description "Bluetooth Headset"
             :active-profile "a2dp-sink"
             :profiles '(("a2dp-sink" . "High Fidelity Playback (A2DP Sink)")
                         ("headset-head-unit" . "Headset Head Unit (HSP/HFP)")
                         ("off" . "Off"))))
     :brightness 70
     :supplies (list (make-instance 'power-supply-state :name "BAT0" :status "Discharging"
                                    :charge 78 :watts 12.4 :volts 11.86))
     :profile :balanced
     :links (list (make-instance 'net-interface :name "enp3s0")
                  (make-instance 'net-interface :name "wlan0" :wireless-p t :connected-p t
                                 :ip-address "192.168.1.42"))
     :wifi t :bluetooth t
     :networks networks
     :known-networks known
     :station (make-wifi-station-info :adapter "wlan0" :state "connected" :network "Studio"
                                      :ip "192.168.1.42" :frequency "5220 MHz (5 GHz)"
                                      :security "WPA2-Personal" :scanning-p nil)
     :tailscale (list :installed-p t :running-p t :ip "100.64.0.10"
                      :hostname "generix-workstation" :exit-node nil)
     :paired (list (make-instance 'bt-device :name "Studio keys" :address "02:00:00:00:00:01" :connected-p t)
                   (make-instance 'bt-device :name "Headphones" :address "02:00:00:00:00:02"))
     :storage-volumes
     (list (make-instance 'storage-volume
             :name "sdb1" :device-path "/dev/sdb1" :parent-device "/dev/sdb"
             :label "THOR-SD" :fstype "exfat"
             :size-bytes (* 128 1024 1024 1024)
             :used-bytes (* 74 1024 1024 1024)
             :avail-bytes (* 54 1024 1024 1024)
             :mountpoint "/run/media/swatson/THOR-SD"
             :removable-p t :transport "mmc" :model "SDXC Card Reader")
           (make-instance 'storage-volume
             :name "sdc1" :device-path "/dev/sdc1" :parent-device "/dev/sdc"
             :label "FLASHCART" :fstype "vfat"
             :size-bytes (* 32 1024 1024 1024)
             :used-bytes nil :avail-bytes nil
             :mountpoint nil
             :removable-p t :transport "usb" :model "USB Mass Storage")))))

(defclass mock-hardware-backend (bt-controller)
  ((state :initarg :state :initform (demo-state) :reader mock-state)
   (wifi-scans :initform 0 :accessor mock-wifi-scans)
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

(defmethod set-audio-card-profile ((b mock-hardware-backend) (c audio-card) profile-name)
  (let ((cards (rack-state-cards (mock-state b))))
    (when (and (member c cards)
               (stringp profile-name)
               (assoc profile-name (audio-card-profiles c) :test #'equal))
      (setf (audio-card-active-profile c) profile-name)
      t)))

(defmethod set-brightness ((b mock-hardware-backend) percent)
  (setf (rack-state-brightness (mock-state b)) (level percent)) t)

(defmethod set-power-profile ((b mock-hardware-backend) profile)
  (when (member profile '(:low-power :balanced :performance))
    (setf (rack-state-profile (mock-state b)) profile) t))

(defun mock-sync-wifi-station (s)
  (let* ((active (find-if #'connected-p (rack-state-networks s)))
         (st (rack-state-station s))
         (adapter (if st (wifi-station-adapter st) "wlan0")))
    (dolist (link (rack-state-links s))
      (when (interface-wireless-p link)
        (setf (connected-p link) (not (null active))
              (interface-ip link) (when active "192.168.1.42"))))
    (setf (rack-state-station s)
          (if (not (eq t (rack-state-wifi s)))
              (make-wifi-station-info :adapter adapter :state "powered off")
              (make-wifi-station-info
               :adapter adapter
               :state (if active "connected" "disconnected")
               :network (when active (interface-ssid active))
               :ip (when active "192.168.1.42")
               :frequency (when active (or (interface-frequency active) "5220 MHz (5 GHz)"))
               :security (when active (or (interface-security active) "psk")))))))

(defmethod set-radio-power ((b mock-hardware-backend) radio on-p)
  (let ((s (mock-state b)))
    (ecase radio
      (:wifi
       (setf (rack-state-wifi s) on-p)
       (unless on-p
         (dolist (network (rack-state-networks s)) (setf (connected-p network) nil))
         (dolist (link (rack-state-links s))
           (when (interface-wireless-p link) (setf (connected-p link) nil))))
       (mock-sync-wifi-station s))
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
      (when connected
        (setf (interface-known-p n) t)
        (unless (find (interface-ssid n) (rack-state-known-networks s)
                      :key #'interface-ssid :test #'equal)
          (push (make-instance 'net-interface :name (interface-name n) :wireless-p t
                               :ssid (interface-ssid n) :security (interface-security n)
                               :known-p t :connected-p t)
                (rack-state-known-networks s))))
      (mock-sync-wifi-station s)
      t)))

(defmethod wifi-scan ((b mock-hardware-backend))
  (let ((s (mock-state b)))
    (when (eq t (rack-state-wifi s))
      (incf (mock-wifi-scans b))
      t)))

(defmethod wifi-connect ((b mock-hardware-backend) ssid &key passphrase hidden-p)
  (let ((s (mock-state b)))
    (when (and (eq t (rack-state-wifi s))
               (safe-single-line-p ssid)
               (or (null passphrase) (safe-single-line-p passphrase :allow-empty t)))
      (let* ((existing (find ssid (rack-state-networks s) :key #'interface-ssid :test #'equal))
             (sec (if existing (interface-security existing)
                      (if (and passphrase (plusp (length passphrase))) "psk" "open")))
             (needs-pass (and (not (and existing (interface-known-p existing)))
                              (member sec '("psk" "8021x") :test #'equalp))))
        ;; Reject unknown secured networks without a non-empty passphrase.
        ;; Never store or inspect the passphrase value beyond this length check.
        (when (and needs-pass (not (and (stringp passphrase) (plusp (length passphrase)))))
          (return-from wifi-connect nil))
        (let ((target (or existing
                          (let ((new (make-instance 'net-interface :name "wlan0" :wireless-p t
                                                    :ssid ssid :signal (if hidden-p 78 72)
                                                    :security sec :known-p t :connected-p nil)))
                            (setf (rack-state-networks s)
                                  (append (rack-state-networks s) (list new)))
                            new))))
          (set-device-connected b target t))))))

(defmethod wifi-disconnect ((b mock-hardware-backend))
  (let ((s (mock-state b)))
    (when (eq t (rack-state-wifi s))
      (dolist (n (rack-state-networks s))
        (setf (connected-p n) nil))
      (mock-sync-wifi-station s)
      t)))

(defmethod wifi-forget ((b mock-hardware-backend) ssid)
  (let ((s (mock-state b)))
    (when (safe-single-line-p ssid)
      (let ((known (find ssid (rack-state-known-networks s) :key #'interface-ssid :test #'equal))
            (vis (find ssid (rack-state-networks s) :key #'interface-ssid :test #'equal)))
        (when (or known vis)
          (setf (rack-state-known-networks s)
                (remove ssid (rack-state-known-networks s) :key #'interface-ssid :test #'equal))
          (when vis
            (setf (interface-known-p vis) nil)
            (when (connected-p vis)
              (setf (connected-p vis) nil)
              (mock-sync-wifi-station s)))
          t)))))

(defmethod read-tailscale-status ((b mock-hardware-backend))
  (copy-list (rack-state-tailscale (mock-state b))))

(defmethod mount-volume ((b mock-hardware-backend) (v storage-volume))
  (let ((s (mock-state b)))
    (when (and (member v (rack-state-storage-volumes s))
               (valid-block-device-path-p (storage-device-path v))
               (null (storage-mountpoint v)))
      (setf (storage-mountpoint v)
            (format nil "/run/media/swatson/~A" (or (storage-label v) (storage-name v))))
      t)))

(defmethod unmount-volume ((b mock-hardware-backend) (v storage-volume))
  (let ((s (mock-state b)))
    (when (and (member v (rack-state-storage-volumes s))
               (valid-block-device-path-p (storage-device-path v))
               (storage-mountpoint v))
      (setf (storage-mountpoint v) nil)
      t)))

(defmethod eject-volume ((b mock-hardware-backend) (v storage-volume))
  (let ((s (mock-state b)))
    (when (and (member v (rack-state-storage-volumes s))
               (valid-block-device-path-p (storage-device-path v)))
      (let ((parent (or (storage-parent-device v) (storage-device-path v))))
        (setf (storage-mountpoint v) nil
              (rack-state-storage-volumes s)
              (remove-if (lambda (other)
                           (or (eq other v)
                               (and (storage-parent-device other)
                                    (equal parent (storage-parent-device other)))))
                         (rack-state-storage-volumes s))))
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
          :timeout (cond ((or (member "connect" argv :test #'equal)
                              (member "connect-hidden" argv :test #'equal)) 10)
                         ((or (member "scan" argv :test #'equal)
                              (member "power-off" argv :test #'equal)
                              (member "mount" argv :test #'equal)
                              (member "unmount" argv :test #'equal)) 6)
                         (t 2))
          :output-limit (if (member (car argv) '("pw-dump" "pactl" "lsblk") :test #'equal)
                            (* 8 1024 1024)
                            65536)
          :error-limit 1024)
      (declare (ignore err))
      (when (and (zerop status) (not truncated)) out))))

(defclass linux-hardware-backend (bt-controller)
  ((helper :initform nil :accessor bt-helper)
   (bluetoothctl :initarg :bluetoothctl :initform "bluetoothctl" :reader bluetoothctl-program)
   (runner :initarg :runner :initform #'command-output :reader runner)
   (sysfs :initarg :sysfs :initform #p"/sys/" :reader sysfs)
   (hostd-socket :initarg :hostd-socket :initform :auto :accessor hostd-socket)
   (cache :initform (make-hash-table :synchronized t) :reader snapshots)
   (wifi-driver :initform nil :accessor wifi-driver)
   (wifi-adapter :initform nil :accessor wifi-adapter)
   (profile-driver :initform nil :accessor profile-driver)))

(defun backend-hostd-socket (b)
  "Resolve lilac-hostd socket path for B, or NIL when disabled/unavailable.
In :AUTO mode, only probes lilac-hostd when B targets real /sys/ so fixture
backends using a temporary :SYSFS directory remain hermetic on Lilac hosts."
  (let ((cfg (hostd-socket b)))
    (cond
      ((or (null cfg) (eq cfg :disabled) (equal cfg "")) nil)
      ((stringp cfg) (generix.hostd:hostd-available-p cfg))
      ((eq cfg :auto)
       (when (equal (sysfs b) #p"/sys/")
         (generix.hostd:hostd-available-p)))
      (t nil))))

(defun %brightness-hostd-override (b)
  "Return the *HOSTD-SOCKET-PATH* dynamic binding for B's brightness calls."
  (let ((cfg (hostd-socket b)))
    (cond
      ((or (null cfg) (eq cfg :disabled) (equal cfg "")) :disabled)
      ((stringp cfg) cfg)
      ((and (eq cfg :auto) (not (equal (sysfs b) #p"/sys/"))) :disabled)
      (t generix.hostd:*hostd-socket-path*))))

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

(defun parse-pactl-cards (text)
  "Parse JSON from `pactl -f json list cards` into a list of AUDIO-CARD objects."
  (let ((parsed (and (stringp text) (plusp (length (trim text)))
                     (ignore-errors (parse-json text)))))
    (when (vectorp parsed)
      (loop for obj across parsed
            when (hash-table-p obj)
              collect
              (let* ((id (json-field obj "index"))
                     (name (json-field obj "name"))
                     (props (json-field obj "properties"))
                     (desc (or (json-field props "device.description")
                               (json-field props "alsa.card_name")
                               name))
                     (active (json-field obj "active_profile"))
                     (profiles-ht (json-field obj "profiles"))
                     (entries nil))
                (when (hash-table-p profiles-ht)
                  (maphash (lambda (pname info)
                             (let ((avail (if (hash-table-p info) (json-field info "available" t) t))
                                   (pdesc (or (and (hash-table-p info) (json-field info "description")) pname))
                                   (prio (or (and (hash-table-p info) (json-field info "priority")) 0)))
                               (when (or (not (eq avail :false)) (equal pname active))
                                 (push (list pname pdesc (if (integerp prio) prio 0)) entries))))
                           profiles-ht))
                (setf entries
                      (sort entries
                            (lambda (a b)
                              (cond ((equal (first a) "off") nil)
                                    ((equal (first b) "off") t)
                                    ((/= (third a) (third b)) (> (third a) (third b)))
                                    (t (string< (first a) (first b)))))))
                (make-instance 'audio-card
                  :id id :name name :description desc
                  :active-profile active
                  :profiles (mapcar (lambda (e) (cons (first e) (second e))) entries)))))))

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
    (setf (rack-state-cards s) (parse-pactl-cards (run b "pactl" "-f" "json" "list" "cards")))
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

(defmethod set-audio-card-profile ((b linux-hardware-backend) (c audio-card) profile-name)
  (let ((cname (audio-card-name c)))
    (when (and (safe-single-line-p cname) (safe-single-line-p profile-name))
      (remhash :audio (snapshots b))
      (not (null (run b "pactl" "set-card-profile" cname profile-name))))))

(defmethod display-outputs ((b linux-hardware-backend))
  (ignore-errors (funcall displays:*display-probe-fn*)))

(defmethod set-brightness ((b linux-hardware-backend) percent)
  (remhash :display (snapshots b))
  (let ((generix.hostd:*hostd-socket-path* (%brightness-hostd-override b)))
    (multiple-value-bind (res err)
        (handler-case (generix.brightness:brightness-set-percent (level percent))
          (error (e) (values nil (format nil "Backlight error: ~A" e))))
      (if res
          (values res nil)
          (values nil (or err "Backlight write failed — start lilac-hostd or see packaging/README.md"))))))

;;; Power supply class units are microvolts, microamps and microwatts.
(defun read-supply (dir)
  (when (or (equal "Device" (sys-line dir "scope")) (eql 0 (sys-int dir "present")))
    (return-from read-supply nil))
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

(defun %hostd-profile->rack (kw)
  (case kw
    ((:power-saver :low-power :quiet :cool) :low-power)
    ((:balanced :balanced-performance) :balanced)
    (:performance :performance)
    (t nil)))

(defun %supplies-from-hostd (status)
  (let ((out '()))
    (when (eq t (getf status :ac-online-p))
      (push (make-instance 'power-supply-state :name "AC" :status "Online") out))
    (dolist (bat (getf status :batteries))
      (when (listp bat)
        (let ((power-uw (getf bat :power-uw)) (voltage (getf bat :voltage-uv)))
          (push (make-instance 'power-supply-state
                  :name (or (getf bat :name) "BAT")
                  :charge (getf bat :capacity)
                  :volts (and (integerp voltage) (/ voltage 1d6))
                  :status (let ((st (getf bat :status)))
                            (if (symbolp st) (string-capitalize (symbol-name st)) (or st "Unknown")))
                  :watts (and (integerp power-uw) (/ (abs power-uw) 1d6)))
                out))))
    (nreverse out)))

(defun read-power (b)
  (let* ((sock (backend-hostd-socket b))
         (hostd-status nil)
         (hostd-profile nil))
    (when sock
      (multiple-value-bind (status ok) (generix.hostd:hostd-power-status :socket-path sock)
        (when (and ok (listp status))
          (setf hostd-status status
                hostd-profile (%hostd-profile->rack (getf status :profile))))))
    (let* ((ppd (unless hostd-profile (trim (run b "powerprofilesctl" "get"))))
           (acpi (unless (or hostd-profile ppd)
                   (sys-line (sysfs b) "firmware/acpi/platform_profile")))
           (fallback (when (or ppd acpi)
                       (car (find-if (lambda (p) (member (or ppd acpi) (cdr p) :test #'equal))
                                     *profiles*))))
           (profile (or hostd-profile fallback))
           (supplies (if hostd-status
                         (%supplies-from-hostd hostd-status)
                         (remove nil (mapcar #'read-supply (class-devices b "class/power_supply/*/"))))))
      (setf (profile-driver b)
            (cond (hostd-profile :hostd)
                  (ppd :ppd)
                  (acpi :acpi)))
      (make-rack-state :profile profile :supplies supplies))))

(defmethod set-power-profile ((b linux-hardware-backend) profile)
  (unless (profile-driver b) (read-hardware b :power))
  (remhash :power (snapshots b))
  (let ((names (cdr (assoc profile *profiles*))))
    (when names
      (case (profile-driver b)
        (:hostd
         (multiple-value-bind (res ok err)
             (generix.hostd:hostd-set-power-profile profile :socket-path (backend-hostd-socket b))
           (declare (ignore res))
           (if ok
               (values t nil)
               (values nil (or err "lilac-hostd failed to set power profile")))))
        (:ppd
         (if (run b "powerprofilesctl" "set" (first names))
             (values t nil)
             (values nil "powerprofilesctl failed — check power-profiles-daemon status")))
        (:acpi
         (let* ((choices (sys-line (sysfs b) "firmware/acpi/platform_profile_choices"))
                (available (and choices (uiop:split-string choices)))
                (name (if available
                          (find-if (lambda (n) (member n available :test #'equal)) names)
                          (if (eq :low-power profile) "low-power" (first names)))))
           (when name
             (handler-case
                 (with-open-file (out (merge-pathnames "firmware/acpi/platform_profile" (sysfs b))
                                      :direction :output :if-exists :overwrite :if-does-not-exist nil)
                   (if out
                       (progn (write-line name out) (values t nil))
                       (values nil "ACPI platform_profile unavailable")))
               (error ()
                 (values nil "Permission denied on platform_profile — start lilac-hostd or see packaging/README.md"))))))))))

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

(defun normalize-wifi-security (raw)
  (let ((s (trim raw)))
    (cond ((or (null s) (zerop (length s)) (equal s "--") (equalp s "none") (equalp s "open")) "open")
          ((or (search "802" s) (search "eap" (string-downcase s))) "8021x")
          ((or (search "wpa" (string-downcase s)) (search "psk" (string-downcase s))
               (search "sae" (string-downcase s)) (search "wep" (string-downcase s))) "psk")
          (t (string-downcase s)))))

(defun parse-nmcli (text)
  (let (rows)
    (loop for line in (lines text)
          for fields = (nm-fields line)
          for (active ssid signal adapter security) = fields
          when (and (plusp (length ssid)) (plusp (length adapter))
                    (not (find-if (lambda (n) (and (equal ssid (interface-ssid n))
                                                   (equal adapter (interface-name n)))) rows)))
            do (push (make-instance 'net-interface :name adapter :ssid ssid :wireless-p t
                       :signal (parse-integer signal :junk-allowed t)
                       :security (when (>= (length fields) 5) (normalize-wifi-security security))
                       :connected-p (equal active "*"))
                     rows))
    (nreverse rows)))

(defun whitespace-char-p (c)
  (member c '(#\Space #\Tab #\Return #\Newline)))

(defun first-token (text)
  (let* ((s (trim text))
         (end (and s (position-if #'whitespace-char-p s))))
    (when (and s (plusp (length s)))
      (subseq s 0 end))))

(defun separator-line-p (line)
  (let ((s (trim line)))
    (or (zerop (length s))
        (every (lambda (c) (or (char= c #\-) (char= c #\=) (char= c #\Space))) s))))

(defun parse-iwctl-signal (text)
  "Parse an iwctl signal cell containing '*' bars or signed dBm into 0..100."
  (let ((s (trim text)))
    (when (and s (plusp (length s)))
      (let ((stars (count #\* s)))
        (if (plusp stars)
            (min 100 (* 25 stars))
            (let ((n (parse-integer s :junk-allowed t)))
              (when (and n (minusp n))
                ;; iwd may report dBm (-55) or hundredths of dBm (-5500).
                (let ((dbm (if (< n -150) (round n 100) n)))
                  (when (<= -127 dbm 0)
                    (level (* 2 (+ 95 dbm))))))))))))

(defun parse-iwctl (text adapter)
  "Parse `iwctl station <dev> get-networks` output, stripping ANSI CSI escapes
so active '>' rows, embedded spaces in SSIDs, security modes, and signal bars/dBm are preserved."
  (let (sec-col sig-col rows)
    (dolist (raw-line (lines text) (nreverse rows))
      (let ((line (strip-ansi-escapes raw-line)))
        (cond
          ((and (search "Network name" line) (search "Security" line))
           (setf sec-col (search "Security" line)
                 sig-col (search "Signal" line)))
          ((and sec-col (not (separator-line-p line)) (> (length line) sec-col))
           (let* ((split sec-col))
             ;; If a leading '>' shifted the security column slightly left, step back to whitespace.
             (when (and (plusp split) (< split (length line))
                        (not (whitespace-char-p (char line (1- split))))
                        (not (whitespace-char-p (char line split))))
               (let ((ws (position-if #'whitespace-char-p line :end split :from-end t)))
                 (when ws (setf split (1+ ws)))))
             (let* ((field (trim (subseq line 0 split)))
                    (connected (uiop:string-prefix-p ">" field))
                    (ssid (if connected (trim (subseq field 1)) field))
                    (rest (trim (subseq line split)))
                    (security (if (and sig-col (> (length line) sig-col) (>= sig-col split))
                                  (first-token (subseq line split sig-col))
                                  (first-token rest)))
                    (sig-cell (if (and sig-col (> (length line) sig-col) (>= sig-col split))
                                  (trim (subseq line sig-col))
                                  (let ((sp (and rest (position-if #'whitespace-char-p rest))))
                                    (when sp (trim (subseq rest sp))))))
                    (signal (parse-iwctl-signal sig-cell)))
               (when (and (plusp (length ssid)) signal)
                 (push (make-instance 'net-interface :name adapter :ssid ssid :wireless-p t
                         :security (when (and security (plusp (length security)))
                                     (normalize-wifi-security security))
                         :signal signal :connected-p connected)
                       rows))))))))))

(defun parse-iwctl-known-networks (text &optional adapter)
  "Parse `iwctl known-networks list` output into a list of known NET-INTERFACE objects."
  (let (sec-col hid-col rows)
    (dolist (raw-line (lines text) (nreverse rows))
      (let ((line (strip-ansi-escapes raw-line)))
        (cond
          ((and (search "Name" line) (search "Security" line))
           (setf sec-col (search "Security" line)
                 hid-col (search "Hidden" line)))
          ((and sec-col (not (separator-line-p line))
                (not (search "No known networks" line))
                (> (length line) sec-col))
           (let* ((ssid (trim (subseq line 0 sec-col)))
                  (sec-end (if (and hid-col (<= hid-col (length line)) (> hid-col sec-col))
                               hid-col (length line)))
                  (security (first-token (subseq line sec-col sec-end))))
             (when (plusp (length ssid))
               (push (make-instance 'net-interface :name (or adapter "wlan0")
                       :ssid ssid :wireless-p t :known-p t
                       :security (when (and security (plusp (length security)))
                                   (normalize-wifi-security security)))
                     rows)))))))))

(defun format-wifi-frequency (raw)
  (let* ((s (trim raw))
         (mhz (and s (parse-integer s :junk-allowed t))))
    (cond ((not (and s (plusp (length s)))) nil)
          ((null mhz) s)
          ((<= 2400 mhz 2500) (format nil "~D MHz (2.4 GHz)" mhz))
          ((<= 4900 mhz 5900) (format nil "~D MHz (5 GHz)" mhz))
          ((<= 5925 mhz 7125) (format nil "~D MHz (6 GHz)" mhz))
          (t (format nil "~D MHz" mhz)))))

(defun parse-iwctl-station-show (text &optional adapter)
  "Parse `iwctl station <dev> show` output into a WIFI-STATION-INFO snapshot."
  (let ((found nil) (dev adapter) (val-col nil)
        state network ip freq security scanning)
    (dolist (raw-line (lines text))
      (let* ((line (strip-ansi-escapes raw-line))
             (trimmed (trim line)))
        (cond
          ((and (not dev) (search "Station:" trimmed))
           (let ((pos (search "Station:" trimmed)))
             (setf dev (trim (subseq trimmed (+ pos 8))))))
          ((and (search "Property" line) (search "Value" line))
           (setf val-col (search "Value" line)))
          ((not (separator-line-p line))
           (let* ((clean-key-val (if (uiop:string-prefix-p "*" trimmed)
                                     (trim (subseq trimmed 1))
                                     trimmed))
                  (val (when (and val-col (> (length line) val-col))
                         (trim (subseq line val-col)))))
             (flet ((extract (prefix)
                      (when (uiop:string-prefix-p prefix clean-key-val)
                        (let ((v (or (and val (plusp (length val)) val)
                                     (trim (subseq clean-key-val (length prefix))))))
                          (when (plusp (length v)) v)))))
               (let ((v nil))
                 (cond
                   ((setf v (extract "Scanning"))
                    (setf found t scanning (equalp v "yes")))
                   ((setf v (extract "State"))
                    (setf found t state v))
                   ((setf v (extract "Connected network"))
                    (setf found t network v))
                   ((setf v (extract "IPv4 address"))
                    (setf found t ip v))
                   ((setf v (extract "Frequency"))
                    (setf found t freq (format-wifi-frequency v)))
                   ((setf v (extract "Security"))
                    (setf found t security v))))))))))
    (when found
      (make-wifi-station-info :adapter dev :state state :network network
                              :ip ip :frequency freq :security security
                              :scanning-p scanning))))

(defun parse-ip-addr-ipv4 (text)
  "Extract the first IPv4 address from `ip -4 -o addr show dev <dev>` output."
  (when (stringp text)
    (let ((pos (search "inet " text)))
      (when pos
        (let* ((start (+ pos 5))
               (end (position-if (lambda (c) (or (char= c #\/) (whitespace-char-p c)))
                                 text :start start))
               (ip (subseq text start end)))
          (when (and (plusp (length ip)) (find #\. ip))
            ip))))))

(defun parse-tailscale-status (text)
  "Parse `tailscale status --json` into a read-only plist summary."
  (let ((obj (and (stringp text) (plusp (length (trim text)))
                  (ignore-errors (parse-json text)))))
    (if (not (hash-table-p obj))
        (list :installed-p nil :running-p nil :ip nil :hostname nil :exit-node nil)
        (let* ((state (json-field obj "BackendState"))
               (running (equal state "Running"))
               (self (json-field obj "Self"))
               (ips (and (hash-table-p self) (json-field self "TailscaleIPs")))
               (ip (when (and (vectorp ips) (plusp (length ips)) (stringp (aref ips 0)))
                     (aref ips 0)))
               (hostname (and (hash-table-p self) (json-field self "HostName")))
               (exit-obj (json-field obj "ExitNodeStatus"))
               (exit-node (when (hash-table-p exit-obj)
                            (or (json-field exit-obj "ID")
                                (and (eq t (json-field exit-obj "Online")) "active")))))
          (list :installed-p t :running-p running :ip ip :hostname hostname :exit-node exit-node)))))

(defun property-value (text key)
  (loop for raw in (lines text)
        for cleaned = (trim (strip-ansi-escapes raw))
        ;; `iwctl device <dev> show` prefixes settable properties with a leading `*` column.
        for field = (if (and cleaned (uiop:string-prefix-p "*" cleaned))
                        (trim (subseq cleaned 1))
                        cleaned)
        when (and field (uiop:string-prefix-p key field)
                  (or (= (length field) (length key))
                      (char= #\: (char key (1- (length key))))
                      (whitespace-char-p (char field (length key)))))
          return (trim (subseq field (length key)))))

(defun radio-state (value)
  (cond ((member value '("enabled" "yes" "on") :test #'equalp) t)
        ((member value '("disabled" "no" "off") :test #'equalp) nil)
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

(defun parse-nmcli-known (text &optional adapter)
  (let (rows)
    (dolist (line (lines text) (nreverse rows))
      (let* ((fields (nm-fields line))
             (name (first fields))
             (type (second fields)))
        (when (and (plusp (length name))
                   (member type '("802-11-wireless" "wifi") :test #'equalp))
          (push (make-instance 'net-interface :name (or adapter "wlan0")
                  :ssid name :wireless-p t :known-p t)
                rows))))))

(defun populate-link-ipv4 (b links)
  "Populate IPv4 addresses for all connected LINKS using iproute2."
  (dolist (link links links)
    (when (and (connected-p link) (null (interface-ip link)))
      (let ((ip (parse-ip-addr-ipv4 (run b "ip" "-4" "-o" "addr" "show" "dev" (interface-name link)))))
        (when ip
          (setf (interface-ip link) ip))))))

(defun wifi-link-priority (link)
  "Rank wireless links so an active IPv4 carrier beats an up link, which beats a down link."
  (cond ((and (connected-p link) (interface-ip link)) 3)
        ((connected-p link) 2)
        (t 1)))

(defun prioritize-wifi-links (links)
  "Return wireless links from LINKS ordered with active/connected adapters first."
  (stable-sort (copy-list (remove-if-not #'interface-wireless-p links))
               #'> :key #'wifi-link-priority))

(defun select-wifi-adapter (b links nm)
  "Choose the active wireless adapter from LINKS.
When multiple wireless adapters exist (e.g. internal wlan0 powered off and a
hotplugged USB wlan2 connected), prefer an adapter that is up/has IPv4 and is
powered on instead of blindly taking the first wireless interface."
  (let ((wifi-links (prioritize-wifi-links links)))
    (cond
      (nm
       (let ((wifi (first wifi-links)))
         (values wifi (and wifi (interface-name wifi)) nil (radio-state nm))))
      ((null wifi-links)
       (values nil nil nil :unavailable))
      (t
       (let (fallback-wifi fallback-iw fallback-state)
         (dolist (cand wifi-links)
           (let* ((name (interface-name cand))
                  (iw (run b "iwctl" "device" name "show"))
                  (st (radio-state (property-value iw "Powered"))))
             (when (and iw (null fallback-iw))
               (setf fallback-wifi cand
                     fallback-iw iw
                     fallback-state st))
             (when (eq t st)
               (return-from select-wifi-adapter (values cand name iw t)))))
         (let ((chosen (or fallback-wifi (first wifi-links))))
           (values chosen
                   (and chosen (interface-name chosen))
                   fallback-iw
                   (if fallback-iw fallback-state :unavailable))))))))

(defun read-network (b)
  (let* ((links (populate-link-ipv4 b (read-links b)))
         (nm (trim (run b "nmcli" "radio" "wifi")))
         (scan (bt-read-scan-state b))
         (bt (or (bt-scan-scanning-p scan)
                 (radio-state (property-value (run b "bluetoothctl" "show") "Powered:"))))
         (networks nil)
         (known nil)
         (station nil))
    (multiple-value-bind (wifi adapter iw wireless)
        (select-wifi-adapter b links nm)
      (setf (wifi-driver b) (cond (nm :nmcli) (iw :iwctl)) (wifi-adapter b) adapter)
      (when (eq t wireless)
        (cond
          (nm
           (setf networks (parse-nmcli (run b "nmcli" "-t" "-f" "IN-USE,SSID,SIGNAL,DEVICE,SECURITY"
                                            "device" "wifi" "list" "--rescan" "no")))
           (let ((active (find-if #'connected-p networks)))
             (when (and active (interface-name active)
                        (not (equal adapter (interface-name active))))
               (setf adapter (interface-name active)
                     (wifi-adapter b) adapter
                     wifi (or (find adapter links :key #'interface-name :test #'equal) wifi)))
             (setf known (parse-nmcli-known (run b "nmcli" "-t" "-f" "NAME,TYPE" "connection" "show") adapter))
             (when adapter
               (setf station (make-wifi-station-info
                              :adapter adapter
                              :state (if active "connected" "disconnected")
                              :network (when active (interface-ssid active))
                              :security (when active (interface-security active)))))))
          (adapter
           (let ((dbm-raw (run b "iwctl" "station" adapter "get-networks" "rssi-dbms")))
             (setf networks (or (and dbm-raw (parse-iwctl dbm-raw adapter))
                                (parse-iwctl (run b "iwctl" "station" adapter "get-networks") adapter))
                   known (parse-iwctl-known-networks (run b "iwctl" "known-networks" "list") adapter)
                   station (parse-iwctl-station-show (run b "iwctl" "station" adapter "show") adapter)))))
        (dolist (n networks)
          (when (find (interface-ssid n) known :key #'interface-ssid :test #'equal)
            (setf (interface-known-p n) t))))
      ;; Populate IPv4 for all connected links (wired and wireless), even when iwctl/nmcli is absent.
      (when (and wifi station (wifi-station-ip station))
        (setf (interface-ip wifi) (wifi-station-ip station)))
      (when (and (eq t wireless) adapter (or (null station) (null (wifi-station-ip station))))
        (let ((ip (or (and wifi (interface-ip wifi))
                      (parse-ip-addr-ipv4 (run b "ip" "-4" "-o" "addr" "show" "dev" adapter)))))
          (when ip
            (if station
                (setf (wifi-station-ip station) ip)
                (setf station (make-wifi-station-info :adapter adapter :state "connected" :ip ip)))
            (when wifi (setf (interface-ip wifi) ip)))))
      (make-rack-state
       :links links :wifi wireless :bluetooth bt
       :networks networks
       :known-networks known
       :station station
       :tailscale (read-tailscale-status b)
       :paired (cond ((bt-scan-scanning-p scan) (bt-scan-paired scan))
                     ((eq t bt)
                      (parse-bluetoothctl (or (run b "bluetoothctl" "devices" "Paired")
                                              (run b "bluetoothctl" "paired-devices"))
                                          (run b "bluetoothctl" "devices" "Connected")
                                          (run b "bluetoothctl" "devices" "Trusted"))))))))

(defmethod read-tailscale-status ((b linux-hardware-backend))
  (parse-tailscale-status (run b "tailscale" "status" "--json")))

(defun ensure-wifi-driver (b)
  (unless (and (wifi-driver b) (wifi-adapter b))
    (read-hardware b :network))
  (values (wifi-driver b) (wifi-adapter b)))

(defmethod wifi-scan ((b linux-hardware-backend))
  (multiple-value-bind (driver adapter) (ensure-wifi-driver b)
    (remhash :network (snapshots b))
    (case driver
      (:iwctl (and adapter (not (null (run b "iwctl" "station" adapter "scan")))))
      (:nmcli (not (null (run b "nmcli" "device" "wifi" "rescan")))))))

(defmethod wifi-connect ((b linux-hardware-backend) ssid &key passphrase hidden-p)
  ;; Security note: non-interactive `iwctl` without a PTY rejects stdin prompts
  ;; ("No passphrase is provided as '--passphrase' command-line option.").
  ;; We therefore pass `--dont-ask` and `--passphrase` only on the direct execve
  ;; argv (no shell) and NEVER log, store, or present the passphrase anywhere in Lisp.
  (when (and (safe-single-line-p ssid)
             (or (null passphrase) (safe-single-line-p passphrase :allow-empty t)))
    (multiple-value-bind (driver adapter) (ensure-wifi-driver b)
      (remhash :network (snapshots b))
      (let ((has-pass (and (stringp passphrase) (plusp (length passphrase)))))
        (case driver
          (:iwctl
           (when adapter
             (let ((cmd (if hidden-p "connect-hidden" "connect")))
               (not (null
                     (if has-pass
                         (run b "iwctl" "--dont-ask" "--passphrase" passphrase
                              "station" adapter cmd ssid)
                         (run b "iwctl" "--dont-ask"
                              "station" adapter cmd ssid)))))))
          (:nmcli
           (let ((args (list "nmcli" "-w" "10" "device" "wifi" "connect" ssid)))
             (when adapter (setf args (append args (list "ifname" adapter))))
             (when hidden-p (setf args (append args (list "hidden" "yes"))))
             (when has-pass (setf args (append args (list "password" passphrase))))
             (not (null (apply #'run b args))))))))))

(defmethod wifi-disconnect ((b linux-hardware-backend))
  (multiple-value-bind (driver adapter) (ensure-wifi-driver b)
    (remhash :network (snapshots b))
    (when adapter
      (case driver
        (:iwctl (not (null (run b "iwctl" "station" adapter "disconnect"))))
        (:nmcli (not (null (run b "nmcli" "device" "disconnect" adapter))))))))

(defmethod wifi-forget ((b linux-hardware-backend) ssid)
  (when (safe-single-line-p ssid)
    (multiple-value-bind (driver adapter) (ensure-wifi-driver b)
      (declare (ignore adapter))
      (remhash :network (snapshots b))
      (case driver
        (:iwctl (not (null (run b "iwctl" "known-networks" ssid "forget"))))
        (:nmcli (not (null (run b "nmcli" "connection" "delete" "id" ssid))))))))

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
                    (run b "iwctl" "--dont-ask" "station" adapter "connect" ssid)
                    (run b "iwctl" "--dont-ask" "station" adapter "disconnect")))))))

;;; Removable storage via lsblk -J and udisksctl.
(defun json-bool-p (v)
  (or (eq v t) (eql v 1) (equal v "1") (equalp v "true")))

(defun json-byte-count (v)
  (cond ((and (integerp v) (>= v 0)) v)
        ((stringp v) (let ((n (parse-integer v :junk-allowed t)))
                       (when (and n (>= n 0)) n)))))

(defun parse-lsblk (text)
  "Parse `lsblk -J -b -o NAME,KNAME,PKNAME,LABEL,FSTYPE,SIZE,FSUSED,FSAVAIL,MOUNTPOINT,RM,HOTPLUG,MODEL,TRAN,TYPE`
into removable/hotplug/USB/MMC STORAGE-VOLUME objects."
  (let ((parsed (and (stringp text) (plusp (length (trim text)))
                     (ignore-errors (parse-json text))))
        (volumes nil))
    (labels ((walk (nodes p-rm p-hot p-tran p-model p-dev)
               (when (vectorp nodes)
                 (loop for obj across nodes
                       when (hash-table-p obj) do
                         (let* ((name (json-field obj "name"))
                                (kname (or (json-field obj "kname") name))
                                (pkname (json-field obj "pkname"))
                                (label (json-field obj "label"))
                                (fstype (json-field obj "fstype"))
                                (size (json-byte-count (json-field obj "size")))
                                (used (json-byte-count (json-field obj "fsused")))
                                (avail (json-byte-count (json-field obj "fsavail")))
                                (mp (json-field obj "mountpoint"))
                                (rm (or (json-bool-p (json-field obj "rm")) p-rm))
                                (hot (or (json-bool-p (json-field obj "hotplug")) p-hot))
                                (tran (or (json-field obj "tran") p-tran))
                                (model (or (trim (json-field obj "model")) p-model))
                                (type (json-field obj "type"))
                                (children (json-field obj "children"))
                                (has-children (and (vectorp children) (plusp (length children))))
                                (dev-path (when (and (stringp kname) (plusp (length kname)))
                                            (format nil "/dev/~A" kname)))
                                (parent-dev (cond ((and (stringp pkname) (plusp (length pkname)))
                                                   (format nil "/dev/~A" pkname))
                                                  (p-dev p-dev)
                                                  (t dev-path)))
                                (external-p (or rm hot
                                                (member tran '("usb" "mmc") :test #'equalp))))
                           (when (and external-p dev-path
                                      (valid-block-device-path-p dev-path)
                                      (and size (plusp size))
                                      (not (equalp fstype "swap"))
                                      (or (equal type "part")
                                          (and (equal type "disk") (not has-children)
                                               (stringp fstype) (plusp (length fstype)))))
                             (push (make-instance 'storage-volume
                                     :name (or name kname)
                                     :device-path dev-path
                                     :parent-device parent-dev
                                     :label (when (and (stringp label) (plusp (length label))) label)
                                     :fstype (when (and (stringp fstype) (plusp (length fstype))) fstype)
                                     :size-bytes size :used-bytes used :avail-bytes avail
                                     :mountpoint (when (and (stringp mp) (plusp (length mp))
                                                            (not (equal mp "[SWAP]")))
                                                   mp)
                                     :removable-p (not (null (or rm hot)))
                                     :transport (when (and (stringp tran) (plusp (length tran)))
                                                  (string-downcase tran))
                                     :model (when (and (stringp model) (plusp (length model))) model))
                                   volumes))
                           (when has-children
                             (walk children rm hot tran model dev-path)))))))
      (when (hash-table-p parsed)
        (walk (json-field parsed "blockdevices") nil nil nil nil nil)))
    (nreverse volumes)))

(defun read-storage (b)
  (make-rack-state
   :storage-volumes
   (parse-lsblk
    (run b "lsblk" "-J" "-b" "-o"
         "NAME,KNAME,PKNAME,LABEL,FSTYPE,SIZE,FSUSED,FSAVAIL,MOUNTPOINT,RM,HOTPLUG,MODEL,TRAN,TYPE"))))

(defmethod mount-volume ((b linux-hardware-backend) (v storage-volume))
  (let ((path (storage-device-path v)))
    (when (valid-block-device-path-p path)
      (remhash :storage (snapshots b))
      (not (null (run b "udisksctl" "mount" "-b" path))))))

(defmethod unmount-volume ((b linux-hardware-backend) (v storage-volume))
  (let ((path (storage-device-path v)))
    (when (valid-block-device-path-p path)
      (remhash :storage (snapshots b))
      (not (null (run b "udisksctl" "unmount" "-b" path))))))

(defmethod eject-volume ((b linux-hardware-backend) (v storage-volume))
  (let ((path (storage-device-path v))
        (parent (or (storage-parent-device v) (storage-device-path v))))
    (when (and (valid-block-device-path-p path)
               (valid-block-device-path-p parent))
      (remhash :storage (snapshots b))
      (when (storage-mountpoint v)
        (unless (run b "udisksctl" "unmount" "-b" path)
          (return-from eject-volume nil)))
      (not (null (run b "udisksctl" "power-off" "-b" parent))))))

(defmethod read-hardware ((b linux-hardware-backend) tab &key force)
  (let ((entry (gethash tab (snapshots b))))
    (if (and entry (not force) (< (get-internal-real-time) (car entry)))
        (cdr entry)
        (let ((s (ecase tab
                   (:audio (read-audio b))
                   (:display
                    (let ((generix.hostd:*hostd-socket-path* (%brightness-hostd-override b)))
                      (make-rack-state
                       :brightness (ignore-errors (generix.brightness:brightness-get-percent)))))
                   (:power (read-power b))
                   (:network (read-network b))
                   (:storage (read-storage b)))))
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
                        (loop for c across (strip-ansi-escapes line)
                              when (graphic-char-p c) do (write-char c out)))))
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
