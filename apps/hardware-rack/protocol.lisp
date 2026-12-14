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
   #:hardware-control-protocol #:linux-hardware-backend #:mock-hardware-backend
   #:read-hardware #:display-outputs #:set-audio-volume #:set-audio-mute
   #:select-audio-device #:set-brightness #:set-power-profile #:set-radio-power
   #:set-device-connected #:default-audio-device
   #:rack-state #:rack-state-devices #:rack-state-streams #:rack-state-brightness
   #:rack-state-supplies #:rack-state-profile #:rack-state-links #:rack-state-networks
   #:rack-state-wifi #:rack-state-bluetooth #:rack-state-paired
   #:audio-device #:audio-stream #:audio-id #:audio-name #:audio-volume
   #:audio-muted-p #:audio-kind #:audio-default-p
   #:display-output #:output-name #:output-width #:output-height #:output-refresh-mhz #:output-scale
   #:power-supply-state #:supply-name #:supply-charge #:supply-status #:supply-watts #:supply-volts
   #:net-interface #:interface-name #:interface-ssid #:interface-signal #:interface-wireless-p
   #:bt-device #:bt-name #:bt-address #:connected-p #:bt-paired-p #:bt-trusted-p #:bt-rssi #:bt-icon-kind
   #:bt-scan-state #:bt-scan-scanning-p #:bt-scan-devices #:bt-scan-paired #:bt-scan-target
   #:bt-scan-prompt-kind #:bt-scan-prompt-code #:bt-scan-prompt-text #:bt-scan-status
   #:bt-start-scan #:bt-stop-scan #:bt-read-scan-state #:bt-pair-device
   #:bt-respond-pairing #:bt-unpair-device #:bt-trust-device #:wizard-open-p
   #:hardware-rack #:hardware-rack-app #:rack-tab #:rack-backend #:refresh-hardware-rack
   #:open-hardware-rack #:*hardware-backend*))

(in-package #:generix.hardware-rack)

(define-protocol hardware-control-protocol
  "Read a bay snapshot or request a change. Writes return true on success.
   Linux probes run on workers. DISPLAY-OUTPUTS queries the session's HAL on
   the compositor thread. Interactive Bluetooth writes acknowledge queuing,
   with progress reported through BT-READ-SCAN-STATE."
  (:generic read-hardware (backend tab &key force)
   "Return a RACK-STATE for :audio, :display, :power or :network.")
  (:generic display-outputs (backend))
  (:generic set-audio-volume (backend node percent))
  (:generic set-audio-mute (backend node muted-p))
  (:generic select-audio-device (backend device))
  (:generic set-brightness (backend percent))
  (:generic set-power-profile (backend profile) "Select :low-power, :balanced or :performance.")
  (:generic set-radio-power (backend radio on-p) "RADIO is :wifi or :bluetooth.")
  (:generic set-device-connected (backend device connected-p) "Connect an SSID or paired device.")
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
   (connected :initarg :connected-p :initform nil :accessor connected-p)))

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
  devices streams brightness supplies profile links networks paired
  (wifi :unavailable) (bluetooth :unavailable))

(defun default-audio-device (state kind)
  (find-if (lambda (d) (and (eq kind (audio-kind d)) (audio-default-p d)))
           (rack-state-devices state)))

(defun percent-text (n)
  (if n (format nil "~D%" n) "--"))

(defun connection-label (device)
  (if (connected-p device) "Connected" "Disconnected"))

(define-presentation-type audio-device (presentation-object) "PipeWire output sink or input source.")
(define-presentation-type audio-stream (presentation-object) "An application's PipeWire stream.")
(define-presentation-type power-supply-state (presentation-object) "Battery or external power reading.")
(define-presentation-type net-interface (presentation-object) "A link or visible network on an adapter.")
(define-presentation-type bt-device (presentation-object) "Discovered or paired Bluetooth device.")
(define-presentation-type bt-scan-state (presentation-object) "Bluetooth discovery and agent status.")

(defmethod present-object ((n audio-node))
  (values (type-of n)
          (format nil "~A  ~A~:[~;  MUTED~]" (audio-name n) (percent-text (audio-volume n))
                  (audio-muted-p n))))
(defmethod present-object ((s power-supply-state))
  (values 'power-supply-state
          (format nil "~A  ~A  ~A" (supply-name s) (supply-status s) (percent-text (supply-charge s)))))
(defmethod present-object ((n net-interface))
  (values 'net-interface
          (format nil "~A  ~A" (or (interface-ssid n) (interface-name n)) (connection-label n))))
(defmethod present-object ((d bt-device))
  (values 'bt-device (format nil "~A  ~A  ~A" (bt-name d) (bt-address d)
                             (if (bt-paired-p d) (connection-label d) "Discovered"))))
(defmethod present-object ((s bt-scan-state))
  (values 'bt-scan-state (bt-scan-status s)))

(defmethod agent:serialize-for-agent ((n audio-node) &key (detail-level :standard))
  (declare (ignore detail-level))
  (let ((device (typep n 'audio-device)))
    (agent:make-context-packet (if device :audio-device :audio-stream) (audio-name n)
      :fields (agent:context-fields "PipeWire ID" (audio-id n) "Kind" (if device (audio-kind n) :stream)
                                    "Level" (percent-text (audio-volume n))
                                    "Muted" (if (audio-muted-p n) "yes" "no")
                                    "Default" (when device (if (audio-default-p n) "yes" "no"))))))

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
  (agent:make-context-packet :net-interface (interface-name n)
    :fields (agent:context-fields "Link" (connection-label n) "SSID" (interface-ssid n)
                                  "Signal (%)" (interface-signal n)
                                  "Type" (if (interface-wireless-p n) "Wi-Fi" "Wired"))))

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
