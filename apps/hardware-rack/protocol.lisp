;;;; Hardware Rack. All levels are integer percentages. A missing sensor is NIL,
;;;; distinct from a zero reading. The rack never polls from a paint method.
(defpackage #:generix.hardware-rack
  (:use #:cl #:generix.protocol #:generix.ui)
  (:local-nicknames (#:agent #:generix.agentic) (#:session #:generix.session)
                    (#:win #:generix.windows) (#:fp #:generix.front-panel)
                    (#:async #:generix.async) (#:displays #:generix.displays))
  (:import-from #:generix.displays #:display-output #:output-name #:output-width
                #:output-height #:output-refresh-mhz #:output-scale)
  (:import-from #:generix.json #:parse-json #:json-field)
  (:export
   #:hardware-rack-package-version #:hardware-rack-package-self-check
   #:hardware-control-protocol #:linux-hardware-backend #:mock-hardware-backend
   #:read-hardware #:display-outputs #:set-audio-volume #:set-audio-mute
   #:select-audio-device #:set-audio-card-profile #:set-brightness #:set-power-profile
   #:set-radio-power #:set-device-connected #:default-audio-device
   #:wifi-scan #:wifi-connect #:wifi-disconnect #:wifi-forget #:read-tailscale-status
   #:mount-volume #:unmount-volume #:eject-volume
   #:strip-ansi-escapes #:format-bytes
   #:rack-state #:rack-state-devices #:rack-state-streams #:rack-state-cards
   #:rack-state-brightness #:rack-state-supplies #:rack-state-profile
   #:rack-state-links #:rack-state-networks #:rack-state-known-networks
   #:rack-state-station #:rack-state-tailscale
   #:rack-state-wifi #:rack-state-bluetooth #:rack-state-paired
   #:rack-state-storage-volumes
   #:audio-device #:audio-stream #:audio-id #:audio-name #:audio-volume
   #:audio-muted-p #:audio-kind #:audio-default-p
   #:audio-card #:audio-card-id #:audio-card-name #:audio-card-description
   #:audio-card-active-profile #:audio-card-profiles
   #:display-output #:output-name #:output-width #:output-height #:output-refresh-mhz #:output-scale
   #:power-supply-state #:supply-name #:supply-charge #:supply-status #:supply-watts #:supply-volts
   #:net-interface #:interface-name #:interface-ssid #:interface-signal #:interface-wireless-p
   #:interface-security #:interface-known-p #:interface-ip #:interface-frequency
   #:wifi-station-info #:make-wifi-station-info #:wifi-station-adapter #:wifi-station-state
   #:wifi-station-network #:wifi-station-ip #:wifi-station-frequency #:wifi-station-security
   #:wifi-station-scanning-p
   #:storage-volume #:storage-name #:storage-device-path #:storage-parent-device
   #:storage-label #:storage-fstype #:storage-size-bytes #:storage-used-bytes
   #:storage-avail-bytes #:storage-mountpoint #:storage-removable-p
   #:storage-transport #:storage-model
   #:bt-device #:bt-name #:bt-address #:connected-p #:bt-paired-p #:bt-trusted-p #:bt-rssi #:bt-icon-kind
   #:bt-scan-state #:bt-scan-scanning-p #:bt-scan-devices #:bt-scan-paired #:bt-scan-target
   #:bt-scan-prompt-kind #:bt-scan-prompt-code #:bt-scan-prompt-text #:bt-scan-status
   #:bt-start-scan #:bt-stop-scan #:bt-read-scan-state #:bt-pair-device
   #:bt-respond-pairing #:bt-unpair-device #:bt-trust-device #:wizard-open-p
   #:wifi-wizard-open-p
   #:hardware-rack #:hardware-rack-app #:rack-tab #:rack-backend #:refresh-hardware-rack
   #:open-hardware-rack #:*hardware-backend*))

(in-package #:generix.hardware-rack)

(define-protocol hardware-control-protocol
  "Read a bay snapshot or request a change. Writes return true on success.
   Linux probes run on workers. DISPLAY-OUTPUTS queries the session's HAL on
   the compositor thread. Interactive Bluetooth writes acknowledge queuing,
   with progress reported through BT-READ-SCAN-STATE."
  (:generic read-hardware (backend tab &key force)
   "Return a RACK-STATE for :audio, :display, :power, :network or :storage.")
  (:generic display-outputs (backend))
  (:generic set-audio-volume (backend node percent))
  (:generic set-audio-mute (backend node muted-p))
  (:generic select-audio-device (backend device))
  (:generic set-audio-card-profile (backend card profile-name)
   "Switch an AUDIO-CARD to one of its available PipeWire/PulseAudio profiles.")
  (:generic set-brightness (backend percent))
  (:generic set-power-profile (backend profile) "Select :low-power, :balanced or :performance.")
  (:generic set-radio-power (backend radio on-p) "RADIO is :wifi or :bluetooth.")
  (:generic set-device-connected (backend device connected-p) "Connect an SSID or paired device.")
  (:generic wifi-scan (backend)
   "Trigger a Wi-Fi scan on the active wireless station and invalidate the network cache.")
  (:generic wifi-connect (backend ssid &key passphrase hidden-p)
   "Connect the active Wi-Fi station to SSID. Never retain or log PASSPHRASE.")
  (:generic wifi-disconnect (backend)
   "Disconnect the active Wi-Fi station.")
  (:generic wifi-forget (backend ssid)
   "Remove SSID from saved/known Wi-Fi networks.")
  (:generic read-tailscale-status (backend)
   "Return a read-only Tailscale status plist (:installed-p :running-p :ip :hostname :exit-node).")
  (:generic mount-volume (backend volume)
   "Mount a removable STORAGE-VOLUME via udisksctl.")
  (:generic unmount-volume (backend volume)
   "Unmount a mounted removable STORAGE-VOLUME via udisksctl.")
  (:generic eject-volume (backend volume)
   "Unmount if needed and power off the parent block device of STORAGE-VOLUME.")
  (:generic bt-start-scan (backend) "Open one discovery session, idempotently.")
  (:generic bt-stop-scan (backend) "Cancel pending pairing, stop discovery and release the agent.")
  (:generic bt-read-scan-state (backend) "Current published snapshot. Treat as read-only.")
  (:generic bt-pair-device (backend device) "Begin pairing one discovered BT-DEVICE.")
  (:generic bt-respond-pairing (backend decision &optional pin)
   "Use :confirm or :reject. A PIN is only accepted for an entry prompt.")
  (:generic bt-unpair-device (backend device) "Remove the saved pairing.")
  (:generic bt-trust-device (backend device) "Trust a paired Bluetooth device."))

(defclass audio-node ()
  ((id :initarg :id :reader audio-id)
   (name :initarg :name :reader audio-name)
   (volume :initarg :volume :initform nil :accessor audio-volume)
   (muted :initarg :muted-p :initform nil :accessor audio-muted-p)))

(defclass audio-device (audio-node)
  ((kind :initarg :kind :reader audio-kind)
   (default :initarg :default-p :initform nil :accessor audio-default-p)))

(defclass audio-stream (audio-node) ())

(defclass audio-card ()
  ((id :initarg :id :initform nil :reader audio-card-id
       :documentation "PipeWire or PulseAudio numeric card index.")
   (name :initarg :name :reader audio-card-name
         :documentation "Internal card identifier passed to pactl set-card-profile.")
   (description :initarg :description :initform nil :reader audio-card-description
                :documentation "Human-readable sound card label.")
   (active-profile :initarg :active-profile :initform nil :accessor audio-card-active-profile
                   :documentation "Currently active profile identifier on this card.")
   (profiles :initarg :profiles :initform nil :reader audio-card-profiles
             :documentation "Alist of (profile-name . description) pairs available on this card."))
  (:documentation "A PipeWire/PulseAudio sound card and its selectable profiles."))

(defclass power-supply-state ()
  ((name :initarg :name :reader supply-name)
   (charge :initarg :charge :initform nil :reader supply-charge)
   (status :initarg :status :reader supply-status)
   (watts :initarg :watts :initform nil :reader supply-watts)
   (volts :initarg :volts :initform nil :reader supply-volts)))

(defclass net-interface ()
  ((name :initarg :name :reader interface-name)
   (wireless :initarg :wireless-p :initform nil :reader interface-wireless-p)
   ;; An observed network refers to its adapter, including when disconnected.
   (ssid :initarg :ssid :initform nil :reader interface-ssid)
   (signal :initarg :signal :initform nil :reader interface-signal)
   (connected :initarg :connected-p :initform nil :accessor connected-p)
   (security :initarg :security :initform nil :reader interface-security
             :documentation "Security mode such as \"psk\", \"open\", or \"8021x\".")
   (known :initarg :known-p :initform nil :accessor interface-known-p
          :documentation "True when this Wi-Fi SSID is stored in known networks.")
   (ip-address :initarg :ip-address :initform nil :accessor interface-ip
               :documentation "IPv4 address string assigned to this interface, if any.")
   (frequency :initarg :frequency :initform nil :accessor interface-frequency
              :documentation "Operating frequency/band label, if reported.")))

(defstruct (wifi-station-info (:conc-name wifi-station-))
  "Read-only snapshot of the active Wi-Fi station adapter."
  adapter state network ip frequency security scanning-p)

(defclass storage-volume ()
  ((name :initarg :name :reader storage-name
         :documentation "Kernel block device name, e.g. \"sdb1\".")
   (device-path :initarg :device-path :reader storage-device-path
                :documentation "Absolute /dev/ block device path, e.g. \"/dev/sdb1\".")
   (parent-device :initarg :parent-device :initform nil :reader storage-parent-device
                  :documentation "Parent disk path for eject/power-off, e.g. \"/dev/sdb\".")
   (label :initarg :label :initform nil :reader storage-label
          :documentation "Filesystem volume label, if present.")
   (fstype :initarg :fstype :initform nil :reader storage-fstype
           :documentation "Filesystem type such as \"exfat\", \"vfat\", or \"ext4\".")
   (size-bytes :initarg :size-bytes :initform nil :reader storage-size-bytes
               :documentation "Total capacity in bytes.")
   (used-bytes :initarg :used-bytes :initform nil :reader storage-used-bytes
               :documentation "Used filesystem space in bytes, when mounted.")
   (avail-bytes :initarg :avail-bytes :initform nil :reader storage-avail-bytes
                :documentation "Available filesystem space in bytes, when mounted.")
   (mountpoint :initarg :mountpoint :initform nil :accessor storage-mountpoint
               :documentation "Current mount path or NIL if unmounted.")
   (removable-p :initarg :removable-p :initform t :reader storage-removable-p
                :documentation "True when reported as removable or hotplug.")
   (transport :initarg :transport :initform nil :reader storage-transport
              :documentation "Bus transport string such as \"usb\", \"mmc\", or \"nvme\".")
   (model :initarg :model :initform nil :reader storage-model
          :documentation "Hardware disk/card-reader model string, if reported."))
  (:documentation "A removable or external block storage volume managed through udisks2."))

(defclass bt-device ()
  ((name :initarg :name :reader bt-name)
   (address :initarg :address :reader bt-address)
   (paired :initarg :paired-p :initform t :reader bt-paired-p)
   (trusted :initarg :trusted-p :initform nil :reader bt-trusted-p)
   (rssi :initarg :rssi :initform nil :reader bt-rssi)
   (icon-kind :initarg :icon-kind :initform :unknown :reader bt-icon-kind)
   (connected :initarg :connected-p :initform nil :accessor connected-p)))

(defstruct (bt-scan-state (:conc-name bt-scan-))
  scanning-p devices paired target (prompt-kind :none) prompt-code prompt-text
  (status "Discovery stopped"))

(defstruct rack-state
  devices streams cards brightness supplies profile links networks known-networks
  station tailscale paired storage-volumes
  (wifi :unavailable) (bluetooth :unavailable))

(defun default-audio-device (state kind)
  (find-if (lambda (d) (and (eq kind (audio-kind d)) (audio-default-p d)))
           (rack-state-devices state)))

(defun percent-text (n)
  (if n (format nil "~D%" n) "--"))

(defun format-bytes (bytes)
  "Format integer BYTES into a compact human-readable size string."
  (cond ((not (and (integerp bytes) (>= bytes 0))) "--")
        ((>= bytes (* 1024 1024 1024 1024))
         (format nil "~,1F TB" (/ bytes (* 1024.0d0 1024 1024 1024))))
        ((>= bytes (* 1024 1024 1024))
         (format nil "~,1F GB" (/ bytes (* 1024.0d0 1024 1024))))
        ((>= bytes (* 1024 1024))
         (format nil "~,1F MB" (/ bytes (* 1024.0d0 1024))))
        ((>= bytes 1024)
         (format nil "~,1F KB" (/ bytes 1024.0d0)))
        (t (format nil "~D B" bytes))))

(defun connection-label (device)
  (if (connected-p device) "Connected" "Disconnected"))

(define-presentation-type audio-device (presentation-object) "PipeWire output sink or input source.")
(define-presentation-type audio-stream (presentation-object) "An application's PipeWire stream.")
(define-presentation-type audio-card (presentation-object) "PipeWire/PulseAudio sound card and profile selection.")
(define-presentation-type power-supply-state (presentation-object) "Battery or external power reading.")
(define-presentation-type net-interface (presentation-object) "A link or visible network on an adapter.")
(define-presentation-type wifi-station-info (presentation-object) "Active Wi-Fi station telemetry.")
(define-presentation-type storage-volume (presentation-object) "Removable USB, SD, or external storage volume.")
(define-presentation-type bt-device (presentation-object) "Discovered or paired Bluetooth device.")
(define-presentation-type bt-scan-state (presentation-object) "Bluetooth discovery and agent status.")

(defmethod present-object ((n audio-node))
  (values (type-of n)
          (format nil "~A  ~A~:[~;  MUTED~]" (audio-name n) (percent-text (audio-volume n))
                  (audio-muted-p n))))
(defmethod present-object ((c audio-card))
  (values 'audio-card
          (format nil "~A  [~A]" (or (audio-card-description c) (audio-card-name c))
                  (or (audio-card-active-profile c) "off"))))
(defmethod present-object ((s power-supply-state))
  (values 'power-supply-state
          (format nil "~A  ~A  ~A" (supply-name s) (supply-status s) (percent-text (supply-charge s)))))
(defmethod present-object ((n net-interface))
  (values 'net-interface
          (format nil "~A  ~A" (or (interface-ssid n) (interface-name n)) (connection-label n))))
(defmethod present-object ((st wifi-station-info))
  (values 'wifi-station-info
          (format nil "~A  ~A~@[  ~A~]" (or (wifi-station-adapter st) "wlan")
                  (or (wifi-station-state st) "unknown") (wifi-station-network st))))
(defmethod present-object ((v storage-volume))
  (values 'storage-volume
          (format nil "~A  (~A)  ~A"
                  (or (storage-label v) (storage-name v))
                  (or (storage-fstype v) "raw")
                  (or (storage-mountpoint v) "Unmounted"))))
(defmethod present-object ((d bt-device))
  (values 'bt-device (format nil "~A  ~A  ~A" (bt-name d) (bt-address d)
                             (if (bt-paired-p d) (connection-label d) "Discovered"))))
(defmethod present-object ((s bt-scan-state))
  (values 'bt-scan-state (bt-scan-status s)))

(defmethod inspect-object ((v storage-volume) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Volume: ~A" (or (storage-label v) (storage-name v)))
          (format nil "Device: ~A" (storage-device-path v))
          (format nil "Parent: ~A" (or (storage-parent-device v) "--"))
          (format nil "Filesystem: ~A" (or (storage-fstype v) "unknown"))
          (format nil "Transport: ~A" (or (storage-transport v) "unknown"))
          (format nil "Model: ~A" (or (storage-model v) "--"))
          (format nil "Capacity: ~A" (format-bytes (storage-size-bytes v)))
          (format nil "Used / Avail: ~A / ~A"
                  (format-bytes (storage-used-bytes v))
                  (format-bytes (storage-avail-bytes v)))
          (format nil "Mountpoint: ~A" (or (storage-mountpoint v) "Not mounted"))
          (format nil "Removable: ~A" (if (storage-removable-p v) "yes" "no")))))

(defmethod inspect-object ((c audio-card) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list* (format nil "Card: ~A" (or (audio-card-description c) (audio-card-name c)))
           (format nil "Name: ~A" (audio-card-name c))
           (format nil "Index: ~A" (or (audio-card-id c) "--"))
           (format nil "Active Profile: ~A" (or (audio-card-active-profile c) "off"))
           (mapcar (lambda (pair)
                     (format nil "  ~A ~A (~A)"
                             (if (equal (car pair) (audio-card-active-profile c)) "*" " ")
                             (cdr pair) (car pair)))
                   (audio-card-profiles c)))))

(defmethod agent:serialize-for-agent ((n audio-node) &key (detail-level :standard))
  (declare (ignore detail-level))
  (let ((device (typep n 'audio-device)))
    (agent:make-context-packet (if device :audio-device :audio-stream) (audio-name n)
      :fields (agent:context-fields "PipeWire ID" (audio-id n) "Kind" (if device (audio-kind n) :stream)
                                    "Level" (percent-text (audio-volume n))
                                    "Muted" (if (audio-muted-p n) "yes" "no")
                                    "Default" (when device (if (audio-default-p n) "yes" "no"))))))

(defmethod agent:serialize-for-agent ((c audio-card) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :audio-card (or (audio-card-description c) (audio-card-name c))
    :fields (agent:context-fields "Card ID" (audio-card-id c)
                                  "Name" (audio-card-name c)
                                  "Active Profile" (audio-card-active-profile c)
                                  "Profiles" (length (audio-card-profiles c)))))

;; Use the Display Arranger's real display-output presentation and inspector.
(defmethod agent:serialize-for-agent ((d display-output) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :display-output (displays:output-label d)
    :fields (agent:context-fields "Width" (output-width d) "Height" (output-height d)
                                  "Refresh (mHz)" (output-refresh-mhz d) "Scale" (output-scale d))))

(defmethod agent:serialize-for-agent ((s power-supply-state) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :power-supply-state (supply-name s)
    :fields (agent:context-fields "Charge" (percent-text (supply-charge s)) "Status" (supply-status s)
                                  "Watts" (supply-watts s) "Volts" (supply-volts s))))

(defmethod agent:serialize-for-agent ((n net-interface) &key (detail-level :standard))
  (declare (ignore detail-level))
  ;; Never include Wi-Fi credentials in agent context packets.
  (agent:make-context-packet :net-interface (interface-name n)
    :fields (agent:context-fields "Link" (connection-label n) "SSID" (interface-ssid n)
                                  "Security" (interface-security n)
                                  "Known" (when (interface-known-p n) "yes")
                                  "IP" (interface-ip n)
                                  "Frequency" (interface-frequency n)
                                  "Signal (%)" (interface-signal n)
                                  "Type" (if (interface-wireless-p n) "Wi-Fi" "Wired"))))

(defmethod agent:serialize-for-agent ((st wifi-station-info) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :wifi-station-info (or (wifi-station-adapter st) "wlan")
    :fields (agent:context-fields "State" (wifi-station-state st)
                                  "Network" (wifi-station-network st)
                                  "IPv4" (wifi-station-ip st)
                                  "Frequency" (wifi-station-frequency st)
                                  "Security" (wifi-station-security st))))

(defmethod agent:serialize-for-agent ((v storage-volume) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :storage-volume (or (storage-label v) (storage-name v))
    :fields (agent:context-fields "Device" (storage-device-path v)
                                  "Parent" (storage-parent-device v)
                                  "Filesystem" (storage-fstype v)
                                  "Transport" (storage-transport v)
                                  "Model" (storage-model v)
                                  "Size" (format-bytes (storage-size-bytes v))
                                  "Used" (format-bytes (storage-used-bytes v))
                                  "Available" (format-bytes (storage-avail-bytes v))
                                  "Mountpoint" (or (storage-mountpoint v) "Unmounted")
                                  "Removable" (if (storage-removable-p v) "yes" "no"))))

(defmethod agent:serialize-for-agent ((d bt-device) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :bt-device (bt-name d)
    :fields (agent:context-fields "Address" (bt-address d) "Link" (connection-label d)
                                  "Paired" (if (bt-paired-p d) "yes" "no")
                                  "Trusted" (when (bt-trusted-p d) "yes")
                                  "Signal (dBm)" (bt-rssi d) "Kind" (bt-icon-kind d))))

(defmethod agent:serialize-for-agent ((s bt-scan-state) &key (detail-level :standard))
  (declare (ignore detail-level))
  ;; Keep passkeys and PINs local to the interactive display.
  (agent:make-context-packet :bt-scan-state (bt-scan-status s)
    :fields (agent:context-fields "Scanning" (if (bt-scan-scanning-p s) "yes" "no")
                                  "Devices" (length (bt-scan-devices s))
                                  "Pairing" (when (bt-scan-target s) (bt-name (bt-scan-target s)))
                                  "Prompt" (bt-scan-prompt-kind s))))
