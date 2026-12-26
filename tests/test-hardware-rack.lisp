;;;; Run with make test-hardware-rack, or set GENERIX_RACK_UNIT_ONLY=1
;;;; for parser, protocol and retained widget tests without native libraries.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system "generix/hardware-rack")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.hardware-rack-tests
  (:use #:cl #:generix.protocol #:generix.ui #:generix.session #:generix.windows
        #:generix.hal #:generix.tier1 #:generix.test-helpers #:generix.hardware-rack)
  (:local-nicknames (#:rack #:generix.hardware-rack) (#:agent #:generix.agentic)
                    (#:fp #:generix.front-panel) (#:bar #:generix.bar-widgets)))
(in-package #:generix.hardware-rack-tests)

(defun put (dir file value)
  (let ((path (merge-pathnames file dir)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-line value out))))

(defparameter *dump*
  "[{\"metadata\":[{\"key\":\"default.audio.sink\",\"value\":{\"name\":\"alsa.headset\"}}]},
    {\"id\":21,\"info\":{\"props\":{\"node.name\":\"alsa.headset\",\"media.class\":\"Audio/Sink\",
      \"node.description\":\"USB Headset\"},\"params\":{\"Props\":[{\"channelVolumes\":[0.125,0.125]}]}}},
    {\"id\":22,\"info\":{\"props\":{\"media.class\":\"Audio/Source\",\"node.name\":\"Mic\"}}},
    {\"id\":23,\"info\":{\"props\":{\"media.class\":\"Stream/Output/Audio\",\"application.name\":\"Music\"},
      \"params\":{\"Props\":[{\"mute\":true,\"channelVolumes\":[0.512,0.512]}]}}},
    {\"id\":24,\"info\":{\"props\":{\"media.class\":\"Video/Source\"}}}]")

(defun parser-tests (dir)
  (let* ((seen nil)
         (field (make-instance 'ui-secret-input :value "abcd"
                                :on-change (lambda (n val) (declare (ignore n)) (push val seen)))))
    (ui-text-set-caret field 1)
    (ui-text-set-caret field 3 t)
    (ui-text-insert field "XY")
    (run-check "Secret input masks even its initial value, replaces a selection and scrubs on take"
      (and (string= "••••" (ui-value field))
           (string= "aXYd" (ui-take-secret field))
           (zerop (ui-secret-length field))
           (every (lambda (s) (every (lambda (ch) (char= ch #\Bullet)) s)) seen)))
    (setf (ui-value field) "new")
    (ui-handle-key field 0 #x75 4 1)
    (run-check "Ctrl+U clears the entire secret" (equal "" (ui-take-secret field))))
  (let* ((s (rack::parse-pw-dump *dump*))
         (sink (default-audio-device s :sink))
         (stream (first (rack-state-streams s))))
    (run-check "pw-dump resolves the default, classifies nodes and converts linear channel gains"
      (and (= 2 (length (rack-state-devices s))) (= 1 (length (rack-state-streams s)))
           (= 21 (audio-id sink)) (equal "USB Headset" (audio-name sink)) (= 50 (audio-volume sink))
           (audio-muted-p stream) (equal "Music" (audio-name stream)) (= 80 (audio-volume stream))))
    (run-check "wpctl parses mute, silence and amplification, rejects malformed input"
      (and (equal '(65 t) (multiple-value-list (rack::parse-wpctl-volume "Volume: 0.65 [MUTED]")))
           (eql 0 (rack::parse-wpctl-volume "Volume: 0.00"))
           (eql 120 (rack::parse-wpctl-volume "Volume: 1.20"))
           (not (rack::parse-wpctl-volume "Volume: invalid"))
           (null (rack-state-devices (rack::parse-pw-dump "[bad"))))))
  (let* ((b (make-instance 'linux-hardware-backend
              :runner (lambda (args)
                        (when (equal args '("wpctl" "get-volume" "@DEFAULT_AUDIO_SINK@"))
                          "Volume: 0.45"))))
         (s (read-hardware b :audio)))
    (run-check "Without pw-dump, wpctl still provides the default output"
      (and (= 45 (audio-volume (default-audio-device s :sink)))
           (null (default-audio-device s :source)) (null (rack-state-streams s)))))
  (let ((rows (rack::parse-bluetoothctl
               "Device 02:00:00:00:00:01 Studio Keys
Device 02:00:00:00:00:02 Desk Speakers"
               "Device 02:00:00:00:00:02 Desk Speakers"
               "Device 02:00:00:00:00:01 Studio Keys")))
    (run-check "bluetoothctl joins paired, trusted and connected devices by address"
      (and (not (connected-p (first rows))) (connected-p (second rows))
           (bt-trusted-p (first rows)) (not (bt-trusted-p (second rows)))
           (equal "Desk Speakers" (bt-name (second rows))))))
  (let ((rows (rack::parse-nmcli "*:Cafe\\: Annex:91:wlan0
:Workshop:32:wlan0
:Workshop:21:wlan0")))
    (run-check "nmcli preserves escaped SSID delimiters and groups repeat APs"
      (and (= 2 (length rows)) (equal "Cafe: Annex" (interface-ssid (first rows)))
           (connected-p (first rows)) (= 32 (interface-signal (second rows))))))
  (let ((row (first (rack::parse-iwctl "  Network name         Security    Signal
> Coffee Shop          psk         ****" "wlan0"))))
    (run-check "iwctl retains spaces in a connected network name"
      (and (connected-p row) (equal "Coffee Shop" (interface-ssid row)))))
  (loop for (file value) in '(("class/power_supply/BAT0/type" "Battery")
                               ("class/power_supply/BAT0/capacity" "71")
                               ("class/power_supply/BAT0/status" "Discharging")
                               ("class/power_supply/BAT0/voltage_now" "12000000")
                               ("class/power_supply/BAT0/current_now" "-1500000")
                               ("firmware/acpi/platform_profile" "balanced")
                               ("firmware/acpi/platform_profile_choices" "quiet balanced performance")
                               ("class/net/lo/operstate" "up") ("class/net/wlan0/operstate" "up"))
        do (put dir file value))
  (let* ((b (make-instance 'linux-hardware-backend :sysfs dir :runner
                           (lambda (argv) (declare (ignore argv)) (error "No services"))))
         (s (read-hardware b :power)) (battery (first (rack-state-supplies s)))
         (net (read-hardware b :network)) (links (rack-state-links net)))
    (run-check "sysfs micro-units, signed current and fallback profile"
      (and (= 71 (supply-charge battery)) (= 12 (supply-volts battery)) (= 18 (supply-watts battery))
           (eq :balanced (rack-state-profile s))
           (set-power-profile b :performance)
           (eq :performance (rack-state-profile (read-hardware b :power)))))
    (put dir "class/power_supply/BAT0/power_now" "12500000")
    (run-check "A direct wattage reading takes precedence over current times voltage"
      (= 12.5 (supply-watts (first (rack-state-supplies (read-hardware b :power :force t))))))
    (run-check "No daemons leaves sysfs links usable and radio switches unavailable"
      (and (eq :unavailable (rack-state-wifi net)) (eq :unavailable (rack-state-bluetooth net))
           (= 1 (length links)) (connected-p (first links)) (interface-wireless-p (first links))
           (null (rack-state-devices (read-hardware b :audio))))))
  (let* (calls
         (b (make-instance 'linux-hardware-backend :sysfs dir
              :runner (lambda (args)
                        (push args calls)
                        (cond ((equal args '("pw-dump")) *dump*)
                              ((equal args '("wpctl" "get-volume" "@DEFAULT_AUDIO_SINK@"))
                               "Volume: 0.63 [MUTED]")
                              ((equal args '("nmcli" "radio" "wifi")) "enabled")
                              ((equal (car args) "nmcli") "*:Desk LAN:76:wlan0")
                              (t "")))))
         (s (read-hardware b :audio)) (sink (default-audio-device s :sink)))
    (run-check "Snapshot cache avoids re-running probes and wpctl overrides the master reading"
      (and (eq s (read-hardware b :audio)) (= 4 (length calls))
           (= 63 (audio-volume sink)) (audio-muted-p sink)))
    (set-audio-volume b sink 120)
    (run-check "Linux levels clamp, emit literal argv and invalidate the read cache"
      (and (equal (first calls) '("wpctl" "set-volume" "21" "100%"))
           (not (eq s (read-hardware b :audio)))))
    (let ((network (first (rack-state-networks (read-hardware b :network)))))
      (set-device-connected b network t)
      (run-check "Connect passes the entire SSID as a single argument"
        (equal (first calls) '("nmcli" "-w" "7" "device" "wifi" "connect" "Desk LAN" "ifname" "wlan0"))))))

(defun pairing-parser-tests ()
  (let* ((s (rack::make-bt-scan-state :scanning-p t))
         (added (rack::consume-bt-line s
                  (format nil "[bluetooth]# [~C[0;92mNEW~C[0m] Device 02:11:22:33:44:55 Desk Keys"
                          #\Escape #\Escape)))
         (changed (rack::consume-bt-line added "[CHG] Device 02:11:22:33:44:55 RSSI: -45"))
         (device (first (bt-scan-devices changed))))
    (run-check "Discovery strips ANSI and updates RSSI without mutating previous snapshots"
      (and (null (bt-scan-devices s)) (null (bt-rssi (first (bt-scan-devices added))))
           (not (bt-paired-p device)) (equal (bt-name device) "Desk Keys")
           (equal "02:11:22:33:44:55" (bt-address device)) (eql -45 (bt-rssi device))
           (eql -60 (nth-value 2 (rack::parse-bt-line "[CHG] Device 02:11:22:33:44:55 RSSI: 0xffffffc4 (-60)")))
           (null (bt-scan-devices (rack::consume-bt-line changed "[DEL] Device 02:11:22:33:44:55")))))
    (run-check "Malformed addresses, prompt text in aliases and unsolicited success cannot pair"
      (and (null (rack::parse-bt-line "[NEW] Device ZZ:11:22:33:44:55 Invalid"))
           (eq :new (rack::parse-bt-line "[NEW] Device 02:11:22:33:44:55 Confirm passkey 123456 (yes/no):"))
           (eq changed (rack::consume-bt-line changed "Enter PIN code:"))
           (equal (list changed) (multiple-value-list (rack::consume-bt-line changed "Pairing successful")))))
    (let ((target (rack::copy-bt-scan-state changed)))
      (setf (bt-scan-target target) device)
      (let* ((compare (rack::consume-bt-line target "[agent] Confirm passkey 001234 (yes/no): "))
             (display (rack::consume-bt-line target "[agent] Passkey: 654321"))
             (entry (rack::consume-bt-line target "Enter PIN code:")))
        (run-check "Comparison preserves leading zeroes, display needs no answer and PIN input is bounded"
          (and (eq :confirm-passkey (bt-scan-prompt-kind compare))
               (equal "001234" (bt-scan-prompt-code compare))
               (equal "no" (rack::pairing-answer compare :reject nil))
               (eq :display-passkey (bt-scan-prompt-kind display))
               (equal "654321" (bt-scan-prompt-code display))
               (null (rack::pairing-answer display :confirm nil))
               (eq :enter-pin (bt-scan-prompt-kind entry))
               (equal "0001" (rack::pairing-answer entry :confirm "0001"))
               (null (rack::pairing-answer entry :confirm "12345678901234567"))
               (null (rack::pairing-answer entry :confirm (format nil "123~%quit")))))
        (run-check "Pairing success clears the target and queues trust, connection and paired list refresh"
          (multiple-value-bind (done commands) (rack::consume-bt-line compare "Pairing successful")
            (and (null (bt-scan-target done)) (null (bt-scan-devices done))
                 (eq :none (bt-scan-prompt-kind done)) (null (bt-scan-prompt-code done))
                 (bt-paired-p (first (bt-scan-paired done)))
                 (equal commands '("trust 02:11:22:33:44:55" "connect 02:11:22:33:44:55" "devices Paired")))))))))

(defun mock-pairing-tests ()
  (let* ((b (make-instance 'mock-hardware-backend))
         (hardware (read-hardware b :network)))
    (flet ((scan () (bt-read-scan-state b))
           (saved (d) (rack::find-bt (bt-address d) (rack-state-paired hardware))))
      (bt-start-scan b)
      (destructuring-bind (keys audio pad) (bt-scan-devices (scan))
        (run-check "Scanning is idempotent and exposes three typed nearby devices"
          (and (bt-start-scan b) (bt-scan-scanning-p (scan))
               (equal '(:keyboard :audio :gamepad) (mapcar #'bt-icon-kind (bt-scan-devices (scan))))
               (equal '(-43 -58 -71) (mapcar #'bt-rssi (bt-scan-devices (scan))))
               (every (lambda (d) (eq 'bt-device (present-object d))) (bt-scan-devices (scan)))))
        (dolist (d (list audio pad))
          (run-check (format nil "Just Works pairs, trusts and connects ~A" (bt-name d))
            (and (bt-pair-device b d) (bt-paired-p (saved d)) (bt-trusted-p (saved d))
                 (connected-p (saved d)) (eq :none (bt-scan-prompt-kind (scan)))
                 (not (bt-pair-device b d)))))
        (run-check "Rejecting the numeric comparison leaves the keyboard available"
          (and (bt-pair-device b keys) (eq keys (bt-scan-target (scan)))
               (equal "482910" (bt-scan-prompt-code (scan)))
               (not (search "482910" (prin1-to-string (agent:packet-fields (agent:serialize-for-agent (scan))))))
               (bt-respond-pairing b :reject) (null (saved keys))
               (not (bt-respond-pairing b :confirm)) (equal (list keys) (bt-scan-devices (scan)))))
        (run-check "Confirmation, trust and forget update the paired rows and discovery together"
          (and (bt-pair-device b keys) (bt-respond-pairing b :confirm)
               (null (bt-scan-devices (scan))) (connected-p (saved keys))
               (bt-trust-device b (saved keys)) (bt-trusted-p (saved keys))
               (bt-unpair-device b (saved keys)) (null (saved keys))
               (not (bt-paired-p (first (bt-scan-devices (scan)))))))
        (run-check "Radio power off cancels a pending prompt and prevents new discovery"
          (and (bt-pair-device b keys) (set-radio-power b :bluetooth nil)
               (not (bt-scan-scanning-p (scan))) (not (bt-scan-target (scan)))
               (not (bt-start-scan b)) (bt-stop-scan b)))))))

(defun wait-for-scan (b predicate)
  (loop repeat 200 thereis (funcall predicate (bt-read-scan-state b)) do (sleep 0.01)))

(defun pipe-tests (dir)
  ;; Drive the real reader and process cleanup, without a system bus or radios.
  (put dir "bluetoothctl" "#!/bin/sh
while IFS= read -r command; do
  echo \"$command\" >> \"$0.log\"
  case \"$command\" in
    'scan on') echo '[NEW] Device 02:11:22:33:44:55 Fixture' ;;
    'pair '*) printf '[agent] Confirm passkey 00'; sleep 0.04; printf '1234 (yes/no): ' ;;
    yes) echo 'Pairing successful' ;;
    'trust '*) echo '[CHG] Device 02:11:22:33:44:55 Trusted: yes' ;;
    'connect '*) echo '[CHG] Device 02:11:22:33:44:55 Connected: yes' ;;
    quit) exit 0 ;;
  esac
done")
  (let* ((program (namestring (merge-pathnames "bluetoothctl" dir)))
         (b (make-instance 'linux-hardware-backend :bluetoothctl program))
         (helper nil))
    (sb-posix:chmod program #o700)
    (unwind-protect
         (progn
           (run-check "One helper session reads split prompts without a newline"
             (and (bt-start-scan b) (setf helper (rack::bt-helper b))
                  (bt-start-scan b) (eq helper (rack::bt-helper b))
                  (wait-for-scan b #'bt-scan-devices)
                  (bt-pair-device b (first (bt-scan-devices (bt-read-scan-state b))))
                  (wait-for-scan b (lambda (s) (equal "001234" (bt-scan-prompt-code s))))))
           (run-check "Responding drives the same agent through trust and connect"
             (and (bt-respond-pairing b :confirm)
                  (wait-for-scan b (lambda (s)
                                     (let ((d (first (bt-scan-paired s))))
                                       (and d (bt-trusted-p d) (connected-p d))))))))
      (bt-stop-scan b))
    (run-check "Stop sends scan off and quit, waits for the reader and reaps the child"
      (and helper (null (rack::bt-helper b)) (not (bt-scan-scanning-p (bt-read-scan-state b)))
           (not (sb-thread:thread-alive-p (rack::bt-session-thread helper)))
           (not (sb-ext:process-alive-p (rack::bt-session-process helper)))
           (equal (uiop:read-file-lines (merge-pathnames "bluetoothctl.log" dir))
                  '("agent DisplayYesNo" "default-agent" "scan on" "devices Paired"
                    "pair 02:11:22:33:44:55" "yes" "trust 02:11:22:33:44:55"
                    "connect 02:11:22:33:44:55" "devices Paired" "scan off" "quit"))))
    (unwind-protect
         (run-check "The helper can be reopened after a clean close"
           (and (bt-start-scan b) (wait-for-scan b #'bt-scan-devices)
                (bt-pair-device b (first (bt-scan-devices (bt-read-scan-state b))))
                (wait-for-scan b #'bt-scan-prompt-code)))
      (bt-stop-scan b))
    (run-check "Closing during comparison rejects the prompt before quitting"
      (and (null (rack::bt-helper b)) (null (bt-scan-target (bt-read-scan-state b)))
           (equal (last (uiop:read-file-lines (merge-pathnames "bluetoothctl.log" dir)) 3)
                  '("no" "scan off" "quit"))))))

(defun protocol-tests ()
  (dolist (class '(linux-hardware-backend mock-hardware-backend))
    (run-check (format nil "~A implements the full hardware protocol" class)
      (protocol-compliance-report 'hardware-control-protocol class)))
  (let* ((b (make-instance 'mock-hardware-backend)) (s (read-hardware b :audio))
         (sink (default-audio-device s :sink)) (source (default-audio-device s :source))
         (stream (first (rack-state-streams s))) (device (first (rack-state-paired s)))
         (network (second (rack-state-networks s))))
    (dolist (object (list sink stream (first (rack-state-cards s))
                          (first (display-outputs b)) (first (rack-state-supplies s))
                          network (rack-state-station s)
                          (first (rack-state-storage-volumes s))
                          device (bt-read-scan-state b)))
      (run-check (format nil "~A is a typed presentation with agent context" (type-of object))
        (multiple-value-bind (type label) (present-object object)
          (let ((packet (agent:serialize-for-agent object :detail-level :standard)))
            (and (eq type (type-of object)) (find-presentation-type type) (plusp (length label))
                 (typep packet 'agent:agent-context-packet)
                 (string= (symbol-name type) (symbol-name (agent:packet-kind packet)))
                 (agent:packet-fields packet))))))
    (run-check "Mute and levels are independent per node and per backend"
      (and (set-audio-volume b sink -20) (zerop (audio-volume sink))
           (set-audio-mute b stream t) (audio-muted-p stream) (not (audio-muted-p sink))
           (= 72 (audio-volume (default-audio-device
                                (read-hardware (make-instance 'mock-hardware-backend) :audio) :sink)))))
    (run-check "Switching output preserves input and leaves only one default per direction"
      (and (select-audio-device b (second (rack-state-devices s)))
           (not (audio-default-p sink)) (eq source (default-audio-device s :source))
           (= 2 (count-if #'audio-default-p (rack-state-devices s)))))
    (run-check "Backlight, profiles, both radios and connections are hardware independent"
      (and (set-brightness b 112) (= 100 (rack-state-brightness s))
           (every (lambda (p) (and (set-power-profile b p) (eq p (rack-state-profile s))))
                  '(:performance :low-power :balanced))
           (set-radio-power b :wifi nil) (not (set-device-connected b network t))
           (set-radio-power b :wifi t) (set-device-connected b network t) (connected-p network)
           (not (connected-p (first (rack-state-networks s))))
           (set-radio-power b :bluetooth nil) (not (connected-p device))
           (set-radio-power b :bluetooth t) (set-device-connected b device t) (connected-p device)))))

(defun control (app id)
  (or (rack::find-control (ui-app-root app) id) (error "Missing control ~S" id)))

(defun activate (app id)
  (let ((node (control app id)))
    (assert (and (ui-enabled-p node) (ui-focus (ui-app-root app) node)))
    (ui-handle-key node 0 #xff0d 0 1)))

(defun drag-fader (app id)
  (let ((node (control app id)))
    (assert (typep node 'ui-slider))
    (multiple-value-bind (handled owner)
        (ui-handle-pointer node :press (+ 4 (ui-x node)) (ui-y node) 272 0)
      (assert (and handled (eq owner node)))
      (let ((generix.ui::*captured-target* owner)
            (x (+ (ui-x node) (ui-w node) -4)))
        (ui-handle-pointer node :motion x (ui-y node) 0 0)
        (ui-handle-pointer node :release x (ui-y node) 272 0)))))

(defun pump (s &optional (n 4))
  (when s (dotimes (i n) (session-step s :timeout-ms 8))))

(defun exercise-controls (app &optional session win)
  (let* ((s (read-hardware (rack-backend app) :audio))
         (sink (default-audio-device s :sink)) (mic (default-audio-device s :source))
         (stream (first (rack-state-streams s))))
    (flet ((key (c)
             (app-handle-key app win (and session (session-engine session)) 0 (char-code c) 0 1)
             (pump session)))
      (key #\1)
      (key #\m)
      (key #\])
      (run-check "Audio shortcuts update the sink and visible meter"
        (and (eq :audio (rack-tab app)) (audio-muted-p sink) (= 77 (audio-volume sink))
             (= 77 (ui-value (control app '(:sink :level))))))
      (activate app '(:sink :mute))
      (activate app '(:source :up))
      (activate app '(:source :mute))
      (activate app '(61 :down))
      (activate app '(61 :mute))
      (run-check "Output, input and stream controls target separate PipeWire nodes"
        (and (not (audio-muted-p sink)) (audio-muted-p mic) (= 60 (audio-volume mic))
             (= 80 (audio-volume stream)) (audio-muted-p stream)))
      (activate app '(:select 41))
      (activate app '(:select 43))
      (key #\r)
      (run-check "Device selectors survive refresh"
        (and (= 41 (audio-id (default-audio-device s :sink)))
             (= 43 (audio-id (default-audio-device s :source)))))
      (unless session (ui-layout (ui-app-root app) 0 0 900 720))
      (drag-fader app '(:sink :slider))
      (run-check "Master fader writes on release" (= 100 (audio-volume (default-audio-device s :sink))))
      (key #\2)
      (dolist (preset '(25 50 75 100))
        (activate app (list :preset preset))
        (run-check (format nil "Display preset ~D%" preset)
          (and (eq :display (rack-tab app)) (= preset (rack-state-brightness s)))))
      (key #\[)
      (run-check "Display brackets change only the backlight"
        (and (= 95 (rack-state-brightness s)) (= 100 (audio-volume (default-audio-device s :sink)))))
      (unless session (ui-layout (ui-app-root app) 0 0 900 720))
      (drag-fader app :brightness-slider)
      (run-check "Backlight fader reaches full scale" (= 100 (rack-state-brightness s)))
      (key #\3)
      (activate app :performance)
      (run-check "Power switch and history are live"
        (and (eq :power (rack-tab app)) (eq :performance (rack-state-profile s))
             (> (length (ui-samples (control app :wattage))) 1)))
      (key #\4)
      (activate app :wifi)
      (activate app :bluetooth)
      (run-check "Radio switches clear wireless connections"
        (and (eq :network (rack-tab app)) (null (rack-state-wifi s)) (null (rack-state-bluetooth s))
             (notany #'connected-p (rack-state-networks s)) (notany #'connected-p (rack-state-paired s))))
      (activate app :wifi)
      (activate app :bluetooth)
      (activate app '(:connection "Workshop"))
      (activate app '(:connection "02:00:00:00:00:02"))
      (run-check "Wi-Fi and Bluetooth connect buttons"
        (and (connected-p (second (rack-state-networks s))) (connected-p (second (rack-state-paired s)))))
      (activate app '(:connection "Workshop"))
      (activate app '(:connection "02:00:00:00:00:02"))
      (run-check "Both disconnect actions"
        (and (not (connected-p (second (rack-state-networks s))))
             (not (connected-p (second (rack-state-paired s))))))
      (activate app '(:connection "Studio"))
      (activate app '(:connection "02:00:00:00:00:01"))
      (pump session))))

(defun panel-click (s name code)
  (let* ((fp (session-front-panel s))
         (widget (bar:find-bar-widget name))
         (box (find widget (fp:front-panel-hit-boxes fp) :key #'generix.canvas:presentation-box-object)))
    (assert box)
    (hal-inject-pointer-motion (session-backend s)
      (+ (generix.canvas:presentation-box-x box) (floor (generix.canvas:presentation-box-w box) 2))
      (+ (generix.canvas:presentation-box-y box) (floor (generix.canvas:presentation-box-h box) 2)))
    (pump s)
    (dolist (state '(1 0))
      (hal-inject-pointer-button (session-backend s) code state 0)
      (pump s))))

(defun panel-tests (s app)
  (let ((fp (session-front-panel s)) (calls nil))
    (let ((fp::*wpctl-runner* (lambda (&rest args) (push args calls) "Volume: 0.50")))
      (panel-click s :volume-meter 272)
      (fp::route-bar-input fp :pointer-axis 0 -1 0 0 0)
      (run-check "Front Panel left mute and wheel volume survive registration"
        (and (member '("set-mute" "@DEFAULT_AUDIO_SINK@" "toggle") calls :test #'equal)
             (member '("set-volume" "-l" "1.0" "@DEFAULT_AUDIO_SINK@" "5%+") calls :test #'equal))))
    (panel-click s :brightness 272)
    (run-check "Front Panel brightness left step" (= 55 (generix.brightness:brightness-get-percent)))
    (panel-click s :brightness 273)
    (fp::route-bar-input fp :pointer-axis 0 1 0 0 0)
    (run-check "Brightness right step and wheel still work" (= 45 (generix.brightness:brightness-get-percent)))
    (loop for (name button tab) in '((:volume-meter 273 :audio) (:brightness 274 :display)
                                      (:battery-gauge 273 :power) (:network-badge 273 :network))
          do (panel-click s name button)
             (run-check (format nil "~S jumps to ~S in the existing window" name tab)
               (and (eq tab (rack-tab app))
                    (= 1 (count-if (lambda (win) (typep (native-window-app win) 'hardware-rack-app))
                                   (session-native-windows s))))))
    (run-check "Super+right remains available for inspection"
      (not (fp::route-bar-input fp :pointer-button (engine-pointer-x (session-engine s))
                                (engine-pointer-y (session-engine s)) 273 1 #x40)))
    (panel-click s :apps-drawer 272)
    (run-check "Hardware Rack appears in the Apps drawer and desktop menu"
      (and (find "Hardware Rack" (fp:front-panel-subpanel-hit-boxes fp)
                 :key #'generix.canvas:presentation-box-label :test #'equal)
           (generix.desktop-menu:find-desktop-menu-item :hardware-rack)))
    (fp:front-panel-close-drawers fp)
    (pump s)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (pump s 8)
  (multiple-value-bind (file width height) (capture-session-png s path)
    (run-check (format nil "Captured ~A" file)
      (and (= 1440 width) (= 900 height) (probe-file file)))))

(defun idle-gate (s a b)
  (generix.notifications:dismiss-notification :all)
  (pump s 16)
  (sb-ext:gc :full t)
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (let ((pa (ui-paint-count a)) (pb (ui-paint-count b)) (before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (run-check (format nil "4,096 idle session-step calls, ~D B and no repaints" bytes)
        (and (zerop bytes) (= pa (ui-paint-count a)) (= pb (ui-paint-count b)))))))

(defun exercise-wizard (app &optional session win)
  (let* ((b (rack-backend app)) (root (ui-app-root app))
         (mac "02:00:00:00:10:01") (pair (list :pair mac)) (forget (list :forget mac)))
    (flet ((scan () (bt-read-scan-state b))
           (keyboard () (rack::find-bt mac (rack-state-paired (read-hardware b :network)))))
      (activate app :pair-device)
      (activate app pair)
      (if session (pump session) (ui-layout root 0 0 900 720))
      (run-check "The drawer keeps all three discovered devices visible during numeric comparison"
        (and (wizard-open-p app) (bt-scan-scanning-p (scan)) (= 3 (length (bt-scan-devices (scan))))
             (equal "482910" (ui-label-text (control app :passkey)))
             (plusp (ui-h (control app :passkey)))
             (ui-enabled-p (control app :pair-confirm))
             (every (lambda (d)
                      (let ((button (control app (list :pair (bt-address d)))))
                        (and (plusp (ui-w button)) (not (ui-enabled-p button)))))
                    (bt-scan-devices (scan)))))
      (when session
        (capture session "build/hardware-rack-bt-wizard.png")
        (idle-gate session root root))
      (activate app :pair-reject)
      (run-check "Reject restores the Pair button without saving the keyboard"
        (and (not (keyboard)) (ui-enabled-p (control app pair))
             (not (rack::find-control root :passkey))))
      (activate app pair)
      (activate app :pair-confirm)
      (run-check "Confirm adds a connected row, leaving discovery open"
        (and (connected-p (keyboard)) (bt-trusted-p (keyboard)) (wizard-open-p app)
             (not (rack::find-control root pair)) (control app forget)))
      (activate app :stop-scan)
      (run-check "Stop & Close ends discovery and removes the inline drawer"
        (and (not (wizard-open-p app)) (not (bt-scan-scanning-p (scan)))
             (not (rack::find-control root :stop-scan))))
      (activate app forget)
      (activate app :cancel-forget)
      (run-check "Cancel retains the paired row" (keyboard))
      (activate app forget)
      (activate app :confirm-forget)
      (run-check "Explicitly confirming Forget removes the paired row"
        (and (not (keyboard)) (not (rack::find-control root forget))))
      (activate app :pair-device)
      (activate app pair)
      ;; Exercise PIN editing, including digits otherwise bound to bay shortcuts.
      (let ((prompt (rack::consume-bt-line (scan) "Enter PIN code:")))
        (setf (rack::published-scan b) prompt)
        (rack::redraw-network app)
        (ui-focus root (control app :pair-pin))
        (loop for c across "1234" do
          (app-handle-key app win (and session (session-engine session)) 0 (char-code c) 0 1))
        (let ((bar (control app (list :signal mac)))
              (changed (rack::consume-bt-line prompt "[CHG] Device 02:00:00:00:10:01 RSSI: -74")))
          (setf (rack::published-scan b) changed)
          (rack::update-scan app changed)
          (run-check "A live RSSI change updates the existing meter in place"
            (and (eq bar (control app (list :signal mac))) (equal "-74 dBm" (meter-readout bar)))))
        (rack::redraw-network app)
        (run-check "PIN digits remain editable across device updates and never switch bays"
          (and (eq :network (rack-tab app)) (equal "1234" (ui-value (control app :pair-pin)))
               (eq (control app :pair-pin) (ui-focused-node root)))))
      (setf (rack-tab app) :display)
      (run-check "Leaving Bay 4 cancels pairing and clears the PIN"
        (and (not (wizard-open-p app)) (not (bt-scan-scanning-p (scan)))
             (null (bt-scan-target (scan))) (null (rack::pin-input app))))
      (setf (rack-tab app) :network)
      (pump session)
      (unless session
        (activate app :pair-device)
        (app-window-closing app nil)
        (run-check "Window close stops the wizard" (not (bt-scan-scanning-p (scan))))))))

(defun baremetal-parser-tests (dir)
  ;; 1. ANSI stripping & iwctl table/known/station parsing
  (let* ((esc (string #\Escape))
         (colored-scan
           (format nil
                   "                                Available networks~%--------------------------------------------------------------------------------~%  Network name                      Security            Signal~%--------------------------------------------------------------------------------~%~A[1;90m>~A[0m   My Home WiFi                      psk                 ~A[1;32m****~A[0m~%    Coffee Shop 5G                    open                ***~%    Corp Lab Net                      8021x               -60 dBm~%"
                   esc esc esc esc))
         (rows (rack::parse-iwctl colored-scan "wlan0")))
    (run-check "strip-ansi-escapes removes CSI color codes cleanly"
      (and (equal ">   My Home WiFi"
                  (strip-ansi-escapes (format nil "~A[1;90m>~A[0m   My Home WiFi" esc esc)))
           (equal "plain text" (strip-ansi-escapes "plain text"))))
    (run-check "parse-iwctl preserves ANSI-colored '>' connected row, spaces, security and bars/dBm"
      (and (= 3 (length rows))
           (connected-p (first rows))
           (equal "My Home WiFi" (interface-ssid (first rows)))
           (equal "psk" (interface-security (first rows)))
           (= 100 (interface-signal (first rows)))
           (not (connected-p (second rows)))
           (equal "Coffee Shop 5G" (interface-ssid (second rows)))
           (equal "open" (interface-security (second rows)))
           (= 75 (interface-signal (second rows)))
           (equal "Corp Lab Net" (interface-ssid (third rows)))
           (equal "8021x" (interface-security (third rows)))
           (= 70 (interface-signal (third rows))))))
  (let* ((esc (string #\Escape))
         (known-text
           (format nil
                   "                                 Known Networks~%--------------------------------------------------------------------------------~%  Name                              Security     Hidden     Last connected~%--------------------------------------------------------------------------------~%  ~A[0;36mMy Home WiFi~A[0m                      psk          no         Dec 15,  8:14 PM~%  Office 8021X                      8021x        yes        Dec 10,  2:00 PM~%"
                   esc esc))
         (known (rack::parse-iwctl-known-networks known-text "wlan0")))
    (run-check "parse-iwctl-known-networks parses saved SSIDs and security modes"
      (and (= 2 (length known))
           (equal "My Home WiFi" (interface-ssid (first known)))
           (equal "psk" (interface-security (first known)))
           (interface-known-p (first known))
           (equal "Office 8021X" (interface-ssid (second known)))
           (equal "8021x" (interface-security (second known))))))
  (let* ((esc (string #\Escape))
         (station-text
           (format nil
                   "                                Station: wlan0~%--------------------------------------------------------------------------------~%  Settable  Property              Value~%--------------------------------------------------------------------------------~%            Scanning              no~%            State                 ~A[1;32mconnected~A[0m~%            Connected network     My Home WiFi~%            IPv4 address          192.168.1.32~%            Frequency             5220~%            Security              WPA2-Personal~%"
                   esc esc))
         (st (rack::parse-iwctl-station-show station-text)))
    (run-check "parse-iwctl-station-show extracts state, SSID, IPv4, band and security"
      (and st (equal "wlan0" (wifi-station-adapter st))
           (equal "connected" (wifi-station-state st))
           (equal "My Home WiFi" (wifi-station-network st))
           (equal "192.168.1.32" (wifi-station-ip st))
           (equal "5220 MHz (5 GHz)" (wifi-station-frequency st))
           (equal "WPA2-Personal" (wifi-station-security st))
           (not (wifi-station-scanning-p st))))
    (run-check "parse-ip-addr-ipv4 extracts IPv4 fallback and parse-tailscale-status handles JSON and absence"
      (and (equal "192.168.1.99"
                  (rack::parse-ip-addr-ipv4
                   "4: wlan0    inet 192.168.1.99/24 brd 192.168.1.255 scope global wlan0"))
           (let ((ts (rack::parse-tailscale-status
                      "{\"BackendState\":\"Running\",\"Self\":{\"HostName\":\"generix\",\"TailscaleIPs\":[\"100.96.43.31\"]}}"))
                 (missing (rack::parse-tailscale-status nil)))
             (and (getf ts :installed-p) (getf ts :running-p)
                  (equal "100.96.43.31" (getf ts :ip))
                  (equal "generix" (getf ts :hostname))
                  (not (getf missing :installed-p)))))))
  ;; 2. Linux iwctl backend integration (real Settable '*' column, rssi-dbms, --dont-ask & wired/wireless IPv4)
  (let* (calls
         (esc (string #\Escape))
         (b (make-instance 'linux-hardware-backend :sysfs dir
              :runner (lambda (args)
                        (push args calls)
                        (cond
                          ((equal args '("nmcli" "radio" "wifi")) nil)
                          ((equal args '("iwctl" "device" "wlan0" "show"))
                           (format nil "                                 Device: wlan0~%--------------------------------------------------------------------------------~%  Settable  Property              Value~%--------------------------------------------------------------------------------~%            Name                  wlan0~%            Address               aa:bb:cc:dd:ee:ff~%  ~A[1m*~A[0m         Powered               on~%            Adapter               phy0~%            Mode                  station~%"
                                   esc esc))
                          ((equal args '("iwctl" "station" "wlan0" "get-networks" "rssi-dbms"))
                           (format nil "  Network name         Security    Signal~%~A[1;90m>~A[0m My Home WiFi         psk         -4500~%  Distant Cafe         open        -7200~%" esc esc))
                          ((equal args '("iwctl" "known-networks" "list"))
                           (format nil "  Name                 Security     Hidden~%  My Home WiFi         psk          no~%"))
                          ((equal args '("iwctl" "station" "wlan0" "show"))
                           (format nil "  Property             Value~%  State                connected~%  Connected network    My Home WiFi~%"))
                          ((equal args '("ip" "-4" "-o" "addr" "show" "dev" "wlan0"))
                           "4: wlan0    inet 10.0.0.55/24 scope global wlan0")
                          ((equal args '("ip" "-4" "-o" "addr" "show" "dev" "eth0"))
                           "2: eth0     inet 192.168.1.146/24 scope global eth0")
                          ((equal (car args) "iwctl") "")
                          (t nil)))))
         (net (read-hardware b :network))
         (wired (find "eth0" (rack-state-links net) :key #'interface-name :test #'equal))
         (n1 (first (rack-state-networks net)))
         (n2 (second (rack-state-networks net))))
    (run-check "Linux iwctl parses Settable '*' Powered row, rssi-dbms signals, known flag, and wired+wireless IPv4"
      (and (eq t (rack-state-wifi net))
           (= 2 (length (rack-state-networks net)))
           (interface-known-p n1)
           (= 100 (interface-signal n1))
           (= 46 (interface-signal n2))
           (equal "10.0.0.55" (wifi-station-ip (rack-state-station net)))
           (or (null wired) (not (connected-p wired))
               (equal "192.168.1.146" (interface-ip wired)))
           (not (getf (rack-state-tailscale net) :installed-p))))
    (run-check "Linux iwctl set-device-connected, scan, connect (hidden), disconnect and forget emit clean argv"
      (and (progn (set-device-connected b n2 t)
                  (equal (first calls) '("iwctl" "--dont-ask" "station" "wlan0" "connect" "Distant Cafe")))
           (progn (set-device-connected b n1 nil)
                  (equal (first calls) '("iwctl" "--dont-ask" "station" "wlan0" "disconnect")))
           (wifi-scan b)
           (equal (first calls) '("iwctl" "station" "wlan0" "scan"))
           (wifi-connect b "Secret Lab" :passphrase "s3cretPass" :hidden-p t)
           (equal (first calls) '("iwctl" "--dont-ask" "--passphrase" "s3cretPass"
                                  "station" "wlan0" "connect-hidden" "Secret Lab"))
           (wifi-disconnect b)
           (equal (first calls) '("iwctl" "station" "wlan0" "disconnect"))
           (wifi-forget b "My Home WiFi")
           (equal (first calls) '("iwctl" "known-networks" "My Home WiFi" "forget")))))
  ;; 2b. Multi-adapter Wi-Fi selection (e.g. internal wlan0 off + USB wlan2 active)
  (let* ((multi-dir (merge-pathnames "multi-wifi/" dir))
         (esc (string #\Escape)))
    (put multi-dir "class/net/end0/operstate" "down")
    (put multi-dir "class/net/wlan0/operstate" "down")
    (put multi-dir "class/net/wlan2/operstate" "up")
    (let* (calls
           (b (make-instance 'linux-hardware-backend :sysfs multi-dir
                :runner (lambda (args)
                          (push args calls)
                          (cond
                            ((equal args '("nmcli" "radio" "wifi")) nil)
                            ((equal args '("iwctl" "device" "wlan0" "show"))
                             (format nil "  Settable  Property  Value~%  *         Powered   off~%"))
                            ((equal args '("iwctl" "device" "wlan2" "show"))
                             (format nil "  Settable  Property  Value~%  ~A[1m*~A[0m         Powered   on~%" esc esc))
                            ((equal args '("iwctl" "station" "wlan2" "get-networks" "rssi-dbms"))
                             (format nil "  Network name         Security    Signal~%~A[1;90m>~A[0m Home_5G2             psk         -4500~%  Home_2G              psk         -6000~%" esc esc))
                            ((equal args '("iwctl" "known-networks" "list"))
                             (format nil "  Name                 Security     Hidden~%  Home_5G2             psk          no~%"))
                            ((equal args '("iwctl" "station" "wlan2" "show"))
                             (format nil "  Property             Value~%  State                connected~%  Connected network    Home_5G2~%  IPv4 address         192.168.1.76~%  Frequency            5745~%  Security             WPA2-Personal~%"))
                            ((equal args '("ip" "-4" "-o" "addr" "show" "dev" "wlan2"))
                             "9: wlan2    inet 192.168.1.76/24 brd 192.168.1.255 scope global wlan2")
                            ((equal (car args) "iwctl") "")
                            (t nil)))))
           (net (read-hardware b :network))
           (st (rack-state-station net))
           (l0 (find "wlan0" (rack-state-links net) :key #'interface-name :test #'equal))
           (l2 (find "wlan2" (rack-state-links net) :key #'interface-name :test #'equal)))
      (run-check "Multi-adapter iwctl selects active USB wlan2 when wlan0 is down/off"
        (and (eq t (rack-state-wifi net))
             st
             (equal "wlan2" (wifi-station-adapter st))
             (equal "connected" (wifi-station-state st))
             (equal "Home_5G2" (wifi-station-network st))
             (equal "192.168.1.76" (wifi-station-ip st))
             (equal "5745 MHz (5 GHz)" (wifi-station-frequency st))
             (= 2 (length (rack-state-networks net)))
             (equal "wlan2" (interface-name (first (rack-state-networks net))))
             (not (connected-p l0)) (null (interface-ip l0))
             (connected-p l2) (equal "192.168.1.76" (interface-ip l2))))
      (run-check "Multi-adapter Wi-Fi actions target the active wlan2 adapter"
        (and (wifi-scan b)
             (equal (first calls) '("iwctl" "station" "wlan2" "scan"))
             (wifi-disconnect b)
             (equal (first calls) '("iwctl" "station" "wlan2" "disconnect"))
             (progn (set-radio-power b :wifi nil)
                    (equal (first calls) '("iwctl" "device" "wlan2" "set-property" "Powered" "off")))))))
  ;; 2c. Multi-adapter Wi-Fi when both links are down: picks the powered-on adapter
  (let* ((down-dir (merge-pathnames "multi-wifi-down/" dir)))
    (put down-dir "class/net/wlan0/operstate" "down")
    (put down-dir "class/net/wlan2/operstate" "down")
    (let* ((b (make-instance 'linux-hardware-backend :sysfs down-dir
                :runner (lambda (args)
                          (cond
                            ((equal args '("nmcli" "radio" "wifi")) nil)
                            ((equal args '("iwctl" "device" "wlan0" "show"))
                             (format nil "  * Powered off~%"))
                            ((equal args '("iwctl" "device" "wlan2" "show"))
                             (format nil "  * Powered on~%"))
                            ((equal args '("iwctl" "station" "wlan2" "show"))
                             (format nil "  Property             Value~%  State                disconnected~%"))
                            ((equal (car args) "iwctl") "")
                            (t nil)))))
           (net (read-hardware b :network))
           (st (rack-state-station net)))
      (run-check "Multi-adapter iwctl falls through powered-off wlan0 to powered-on disconnected wlan2"
        (and (eq t (rack-state-wifi net))
             st (equal "wlan2" (wifi-station-adapter st))
             (equal "disconnected" (wifi-station-state st))))))
  ;; 2d. Multi-adapter Wi-Fi when both links are up: prefers the adapter with IPv4
  (let* ((both-up-dir (merge-pathnames "multi-wifi-both-up/" dir)))
    (put both-up-dir "class/net/wlan0/operstate" "up")
    (put both-up-dir "class/net/wlan2/operstate" "up")
    (let* ((b (make-instance 'linux-hardware-backend :sysfs both-up-dir
                :runner (lambda (args)
                          (cond
                            ((equal args '("nmcli" "radio" "wifi")) nil)
                            ((equal args '("ip" "-4" "-o" "addr" "show" "dev" "wlan0")) "")
                            ((equal args '("ip" "-4" "-o" "addr" "show" "dev" "wlan2"))
                             "9: wlan2    inet 192.168.1.76/24 scope global wlan2")
                            ((equal args '("iwctl" "device" "wlan0" "show"))
                             (format nil "  * Powered on~%"))
                            ((equal args '("iwctl" "device" "wlan2" "show"))
                             (format nil "  * Powered on~%"))
                            ((equal args '("iwctl" "station" "wlan2" "show"))
                             (format nil "  Property             Value~%  State                connected~%  Connected network    Home_5G2~%"))
                            ((equal (car args) "iwctl") "")
                            (t nil)))))
           (net (read-hardware b :network))
           (st (rack-state-station net)))
      (run-check "Multi-adapter iwctl prefers the IPv4-carrying adapter when both links are up"
        (and (eq t (rack-state-wifi net))
             st (equal "wlan2" (wifi-station-adapter st))
             (equal "192.168.1.76" (wifi-station-ip st))))))
  ;; 3. lsblk -J JSON parsing & udisksctl device path validation
  (let* ((lsblk-json
           "{\"blockdevices\":[
              {\"name\":\"nvme0n1\",\"kname\":\"nvme0n1\",\"pkname\":null,\"label\":null,\"fstype\":null,\"size\":512110190592,\"fsused\":null,\"fsavail\":null,\"mountpoint\":null,\"rm\":false,\"hotplug\":false,\"model\":\"NVMe OS\",\"tran\":\"nvme\",\"type\":\"disk\",
               \"children\":[{\"name\":\"nvme0n1p1\",\"kname\":\"nvme0n1p1\",\"pkname\":\"nvme0n1\",\"label\":\"ROOT\",\"fstype\":\"ext4\",\"size\":500000000000,\"fsused\":100000000000,\"fsavail\":400000000000,\"mountpoint\":\"/\",\"rm\":false,\"hotplug\":false,\"model\":null,\"tran\":null,\"type\":\"part\"}]},
              {\"name\":\"sda\",\"kname\":\"sda\",\"pkname\":null,\"label\":null,\"fstype\":null,\"size\":0,\"fsused\":null,\"fsavail\":null,\"mountpoint\":null,\"rm\":true,\"hotplug\":true,\"model\":\"Empty Reader\",\"tran\":\"usb\",\"type\":\"disk\"},
              {\"name\":\"sdb\",\"kname\":\"sdb\",\"pkname\":null,\"label\":null,\"fstype\":null,\"size\":137438953472,\"fsused\":null,\"fsavail\":null,\"mountpoint\":null,\"rm\":true,\"hotplug\":true,\"model\":\"SDXC Reader\",\"tran\":\"mmc\",\"type\":\"disk\",
               \"children\":[{\"name\":\"sdb1\",\"kname\":\"sdb1\",\"pkname\":\"sdb\",\"label\":\"THOR-SD\",\"fstype\":\"exfat\",\"size\":137438953472,\"fsused\":79456894976,\"fsavail\":57982058496,\"mountpoint\":\"/run/media/swatson/THOR-SD\",\"rm\":true,\"hotplug\":true,\"model\":null,\"tran\":null,\"type\":\"part\"}]},
              {\"name\":\"sdc\",\"kname\":\"sdc\",\"pkname\":null,\"label\":\"FLASHCART\",\"fstype\":\"vfat\",\"size\":34359738368,\"fsused\":null,\"fsavail\":null,\"mountpoint\":null,\"rm\":true,\"hotplug\":true,\"model\":\"USB Stick\",\"tran\":\"usb\",\"type\":\"disk\"}
            ]}")
         (vols (rack::parse-lsblk lsblk-json))
         (v1 (first vols))
         (v2 (second vols)))
    (run-check "lsblk -J filters to removable/external partitions & whole-disk FS, inheriting transport/model"
      (and (= 2 (length vols))
           (equal "/dev/sdb1" (storage-device-path v1))
           (equal "/dev/sdb" (storage-parent-device v1))
           (equal "THOR-SD" (storage-label v1))
           (equal "exfat" (storage-fstype v1))
           (equal "mmc" (storage-transport v1))
           (equal "SDXC Reader" (storage-model v1))
           (equal "/run/media/swatson/THOR-SD" (storage-mountpoint v1))
           (equal "/dev/sdc" (storage-device-path v2))
           (equal "FLASHCART" (storage-label v2))
           (equal "usb" (storage-transport v2))
           (null (storage-mountpoint v2))))
    (let* (ucalls
           (ub (make-instance 'linux-hardware-backend :sysfs dir
                 :runner (lambda (args) (push args ucalls) "")))
           (bad (make-instance 'storage-volume :name "bad" :device-path "/dev/../etc/passwd"
                               :parent-device "/dev/sda")))
      (run-check "udisksctl mount/unmount/eject validate /dev/ paths and unmount before power-off"
        (and (not (mount-volume ub bad))
             (null ucalls)
             (mount-volume ub v2)
             (equal (first ucalls) '("udisksctl" "mount" "-b" "/dev/sdc"))
             (eject-volume ub v1)
             (equal (first ucalls) '("udisksctl" "power-off" "-b" "/dev/sdb"))
             (equal (second ucalls) '("udisksctl" "unmount" "-b" "/dev/sdb1"))))))
  ;; 4. pactl -f json list cards parsing & profile switch
  (let* ((pactl-json
           "[{\"index\":46,\"name\":\"alsa_card.pci-0000_03_00.1\",
              \"properties\":{\"device.description\":\"Navi 31 HDMI/DP Audio\"},
              \"active_profile\":\"output:hdmi-stereo\",
              \"profiles\":{
                \"off\":{\"description\":\"Off\",\"priority\":0,\"available\":true},
                \"output:hdmi-stereo\":{\"description\":\"Digital Stereo (HDMI)\",\"priority\":5900,\"available\":true},
                \"output:hdmi-extra\":{\"description\":\"HDMI 2\",\"priority\":5700,\"available\":false},
                \"pro-audio\":{\"description\":\"Pro Audio\",\"priority\":1,\"available\":true}}}]")
         (cards (rack::parse-pactl-cards pactl-json))
         (c (first cards)))
    (run-check "pactl JSON parses cards, filters unavailable profiles and degrades gracefully on empty input"
      (and (= 1 (length cards))
           (= 46 (audio-card-id c))
           (equal "Navi 31 HDMI/DP Audio" (audio-card-description c))
           (equal "output:hdmi-stereo" (audio-card-active-profile c))
           (= 3 (length (audio-card-profiles c)))
           (not (assoc "output:hdmi-extra" (audio-card-profiles c) :test #'equal))
           (null (rack::parse-pactl-cards nil))
           (null (rack::parse-pactl-cards "not-json"))))
    (let* (pcalls
           (pb (make-instance 'linux-hardware-backend :sysfs dir
                 :runner (lambda (args) (push args pcalls) ""))))
      (run-check "Linux set-audio-card-profile emits pactl set-card-profile argv"
        (and (set-audio-card-profile pb c "pro-audio")
             (equal (first pcalls) '("pactl" "set-card-profile" "alsa_card.pci-0000_03_00.1" "pro-audio")))))))

(defun exercise-baremetal-ui (app &optional session win)
  (let* ((b (rack-backend app)) (root (ui-app-root app))
         (secret "UltraSecretWifiPass99!"))
    (flet ((type-str (str)
             (loop for c across str do
               (app-handle-key app win (and session (session-engine session)) 0 (char-code c) 0 1))))
      ;; 1. Audio Card Profiles UI
      (setf (rack-tab app) :audio)
      (let* ((s (read-hardware b :audio))
             (bt-card (second (rack-state-cards s))))
        (activate app (list :card-profile (audio-card-name bt-card) "headset-head-unit"))
        (run-check "Audio card profile selector updates active profile"
          (equal "headset-head-unit" (audio-card-active-profile bt-card)))
        (activate app (list :card-profile-cycle (audio-card-name bt-card)))
        (run-check "Audio card cycle button advances to next profile"
          (equal "off" (audio-card-active-profile bt-card)))
        (activate app (list :card-profile (audio-card-name bt-card) "a2dp-sink")))
      ;; 2. Inline Wi-Fi Setup Wizard UI & zero passphrase retention
      (setf (rack-tab app) :network)
      (pump session)
      (let ((scans-before (rack::mock-wifi-scans b)))
        (activate app :wifi-scan)
        (run-check "Wi-Fi Scan button triggers backend scan"
          (= (1+ scans-before) (rack::mock-wifi-scans b))))
      ;; Click Connect on unknown secured network "Cafe Secure" -> opens inline banner
      (activate app '(:connection "Cafe Secure"))
      (let ((pass-input (control app :wifi-passphrase-input)))
        (ui-focus root pass-input)
        (type-str secret)
        (run-check "Wi-Fi passphrase input masks visible UI-VALUE with bullets"
          (and (wifi-wizard-open-p app)
               (= (length secret) (length (ui-value pass-input)))
               (every (lambda (c) (char= c #\Bullet)) (ui-value pass-input))
               (not (search secret (ui-value pass-input)))))
        (when session
          (capture session "build/hardware-rack-wifi-wizard.png"))
        (activate app :wifi-connect-submit)
        (pump session)
        (let* ((net (read-hardware b :network))
               (cafe (find "Cafe Secure" (rack-state-networks net) :key #'interface-ssid :test #'equal))
               (dumped (with-output-to-string (out)
                         (dolist (n (append (rack-state-networks net) (rack-state-known-networks net)
                                            (rack-state-links net)))
                           (multiple-value-bind (_ lbl) (present-object n)
                             (declare (ignore _))
                             (write-string lbl out))
                           (prin1 (agent:packet-fields (agent:serialize-for-agent n)) out))
                         (when (rack-state-station net)
                           (prin1 (agent:packet-fields (agent:serialize-for-agent (rack-state-station net))) out))
                         (write-string (ui-label-text (rack::rack-status app)) out))))
          (run-check "Submitting Wi-Fi passphrase connects, closes banner, and retains ZERO secret anywhere"
            (and (not (wifi-wizard-open-p app))
                 (null (rack::wifi-pass-input app))
                 (zerop (length (ui-value pass-input)))
                 (zerop (generix.ui:ui-secret-length pass-input))
                 cafe (connected-p cafe) (interface-known-p cafe)
                 (equal "Cafe Secure" (wifi-station-network (rack-state-station net)))
                 (not (search secret dumped))))))
      ;; Join Hidden SSID
      (activate app :wifi-hidden)
      (let ((ssid-in (control app :wifi-ssid-input))
            (pass-in (control app :wifi-passphrase-input)))
        (ui-focus root ssid-in)
        (type-str "Hidden Studio")
        (ui-focus root pass-in)
        (type-str "HiddenPass42!")
        (activate app :wifi-connect-submit)
        (pump session)
        (let* ((net (read-hardware b :network))
               (hidden (find "Hidden Studio" (rack-state-networks net) :key #'interface-ssid :test #'equal)))
          (run-check "Hidden Network banner joins hidden SSID and clears passphrase"
            (and hidden (connected-p hidden) (not (wifi-wizard-open-p app))
                 (zerop (generix.ui:ui-secret-length pass-in))))))
      ;; Cancel & tab-leave scrub passphrase
      (activate app :wifi-hidden)
      (let ((cancel-in (control app :wifi-passphrase-input)))
        (ui-focus root cancel-in)
        (type-str "DoNotKeepMe!")
        (activate app :wifi-connect-cancel)
        (run-check "Cancel scrubs passphrase buffer and closes Wi-Fi banner"
          (and (not (wifi-wizard-open-p app))
               (zerop (length (ui-value cancel-in)))
               (zerop (generix.ui:ui-secret-length cancel-in)))))
      ;; Disconnect button
      (activate app :wifi-disconnect)
      (run-check "Wi-Fi Disconnect button disconnects active station"
        (and (notany #'connected-p (rack-state-networks (read-hardware b :network)))
             (equal "disconnected" (wifi-station-state (rack-state-station (read-hardware b :network))))))
      ;; Known Network 2-click Forget + Cancel
      (activate app '(:wifi-forget "Workshop"))
      (activate app :cancel-wifi-forget)
      (run-check "Cancel Forget retains known Wi-Fi network"
        (find "Workshop" (rack-state-known-networks (read-hardware b :network))
              :key #'interface-ssid :test #'equal))
      (activate app '(:wifi-forget "Workshop"))
      (activate app :confirm-wifi-forget)
      (run-check "Confirm Forget removes saved Wi-Fi network"
        (null (find "Workshop" (rack-state-known-networks (read-hardware b :network))
                    :key #'interface-ssid :test #'equal)))
      ;; 3. Removable Storage tab UI
      (app-handle-key app win (and session (session-engine session)) 0 (char-code #\5) 0 1)
      (pump session)
      (let* ((st (read-hardware b :storage))
             (sd (first (rack-state-storage-volumes st)))
             (usb (second (rack-state-storage-volumes st))))
        (run-check "Key 5 opens Storage tab showing THOR-SD and FLASHCART volumes"
          (and (eq :storage (rack-tab app))
               (= 2 (length (rack-state-storage-volumes st)))
               (control app (list :storage-mount (storage-device-path sd)))
               (control app (list :storage-mount (storage-device-path usb)))
               (ui-enabled-p (control app (list :storage-open (storage-device-path sd))))
               (not (ui-enabled-p (control app (list :storage-open (storage-device-path usb)))))))
        (when session
          (capture session "build/hardware-rack-storage.png")
          (idle-gate session root root))
        (activate app (list :storage-mount (storage-device-path usb)))
        (run-check "Mount button mounts FLASHCART and enables Open in Files"
          (and (equal "/run/media/swatson/FLASHCART" (storage-mountpoint usb))
               (ui-enabled-p (control app (list :storage-open (storage-device-path usb))))))
        (activate app (list :storage-mount (storage-device-path usb)))
        (run-check "Unmount button unmounts FLASHCART"
          (null (storage-mountpoint usb)))
        (activate app (list :storage-eject (storage-device-path sd)))
        (run-check "Eject button unmounts and removes THOR-SD from volume list"
          (and (null (storage-mountpoint sd))
               (= 1 (length (rack-state-storage-volumes (read-hardware b :storage))))))))))

(defun headless-tests (dir)
  (put dir "panel/max_brightness" "100")
  (put dir "panel/brightness" "50")
  (let* ((generix.brightness:*brightness-sysfs-root* dir)
         (generix.brightness:*brightness-command* nil)
         (fp::*wpctl-runner* (lambda (&rest args) (declare (ignore args)) "Volume: 0.50"))
         (*hardware-backend* (make-instance 'mock-hardware-backend))
         (s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                    :width 1440 :height 900 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (let* ((win (open-hardware-rack :tab :audio)) (app (native-window-app win)))
           (generix.theme:set-active-theme :motif-crimson)
           (pump s 6)
           (capture s "build/hardware-rack-audio.png")
           (exercise-controls app s win)
           (panel-tests s app)
           (exercise-wizard app s win)
           (exercise-baremetal-ui app s win)
           (setf (rack-tab app) :network)
           (pump s)
           (let* ((power (open-hardware-rack :tab :power)) (other (native-window-app power)))
             (run-check "Power and network windows have independent tab selections"
               (and (eq :network (rack-tab app)) (eq :power (rack-tab other))))
             (capture s "build/hardware-rack-power-net.png")
             (idle-gate s (ui-app-root app) (ui-app-root other)))
           (activate app :pair-device)
           (activate app '(:pair "02:00:00:00:10:01")))
      (destroy-desktop-session s))
    (run-check "Session teardown closes a pending agent prompt"
      (let ((scan (bt-read-scan-state *hardware-backend*)))
        (and (not (bt-scan-scanning-p scan)) (not (bt-scan-target scan)))))))

(defun hostd-timeout-tests (dir)
  ;; Queue connections without accepting them. This mimics a busy hostd
  ;; without racing the client against a sleeping mock server thread.
  (let* ((path (format nil "/tmp/gx-hostd-busy-~D-~D.sock"
                       (sb-posix:getpid) (random 1000000)))
         (server (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (generix.hostd:*hostd-socket-path* path)
         (generix.hostd:*hostd-timeout* 0.05)
         (generix.brightness:*brightness-sysfs-root* (merge-pathnames "empty/" dir)))
    (sb-bsd-sockets:socket-bind server path)
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-listen server 4)
           (run-check "A stalled power RPC returns a transport error"
             (multiple-value-bind (result ok message kind) (generix.hostd:hostd-power-status)
               (and (null result) (null ok) (eq kind :transport-error)
                    (search "timed out" message :test #'char-equal))))
           (run-check "The brightness widget can poll while hostd is busy forking a World"
             (null (generix.brightness:brightness-available-p))))
      (sb-bsd-sockets:socket-close server)
      (delete-file path))))

(defun hostd-rpc-tests (dir)
  "Exercise generix.hostd, generix.brightness, and Hardware Rack over a live loopback AF_UNIX socket."
  (let* ((sock-path (format nil "/tmp/gx-hostd-test-~D-~D.sock"
                            (sb-posix:getpid) (random 1000000)))
         (server (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (state-profile :balanced)
         (state-brightness 45)
         (fail-profile nil)
         (saw-package-prefix nil)
         (stop nil)
         (thread nil))
    (ignore-errors (delete-file sock-path))
    (sb-bsd-sockets:socket-bind server sock-path)
    (sb-bsd-sockets:socket-listen server 8)
    (labels ((handle-line (line)
               ;; lilac-hostd rejects package-qualified symbols such as COMMON-LISP:NIL.
               (when (search "COMMON-LISP:" line :test #'char-equal)
                 (setf saw-package-prefix t))
               (let* ((form (let ((*read-eval* nil)) (read-from-string line)))
                      (id (getf form :id))
                      (op (getf form :op))
                      (args (getf form :args)))
                 (case op
                   (:power-status
                    (list :id id :ok t
                          :result (list :ac-online-p t
                                        :batteries (list (list :name "BAT0" :capacity 84
                                                               :status :charging :power-uw 14000000))
                                        :backlights (list (list :name "amdgpu_bl0"
                                                                :brightness state-brightness
                                                                :max-brightness 100
                                                                :percent state-brightness))
                                        :cpu-governor "schedutil"
                                        :profile state-profile)))
                   (:power-set-backlight
                    (let ((pct (getf args :percent))
                          (dev (or (getf args :device) "amdgpu_bl0")))
                      (setf state-brightness pct)
                      (list :id id :ok t
                            :result (list :device dev :brightness pct :max-brightness 100 :percent pct))))
                   (:power-set-profile
                    (if fail-profile
                        (list :id id :ok nil
                              :error (list :type :auth-required :message "Authentication required"))
                        (let ((prof (getf args :profile)))
                          (setf state-profile prof)
                          (list :id id :ok t
                                :result (list :profile prof :mechanism :platform-profile :governor "schedutil")))))
                   (t
                    (list :id id :ok nil
                          :error (list :type :unknown-op :message "Unknown op")))))))
      (setf thread
            (sb-thread:make-thread
             (lambda ()
               (loop until stop do
                 (handler-case
                     (let ((client (sb-bsd-sockets:socket-accept server)))
                       (when client
                         (unwind-protect
                              (let* ((io (sb-bsd-sockets:socket-make-stream
                                          client :input t :output t
                                          :element-type 'character :external-format :utf-8))
                                     (line (read-line io nil nil)))
                                (when line
                                  (let ((reply (handle-line line)))
                                    (with-standard-io-syntax
                                      (let ((*print-pretty* nil) (*print-readably* nil))
                                        (write reply :stream io)
                                        (write-char #\Newline io)
                                        (finish-output io))))))
                           (ignore-errors (sb-bsd-sockets:socket-close client)))))
                   (error () (when stop (return))))))
             :name "test-mock-hostd"))
      (unwind-protect
           (let* ((ro-bl-dir (merge-pathnames "ro-backlight/" dir))
                  (ro-bl-file (merge-pathnames "amdgpu_bl0/brightness" ro-bl-dir))
                  (ro-sys-dir (merge-pathnames "ro-sys/" dir))
                  (ro-pp-file (merge-pathnames "firmware/acpi/platform_profile" ro-sys-dir)))
             (put ro-bl-dir "amdgpu_bl0/max_brightness" "100")
             (put ro-bl-dir "amdgpu_bl0/brightness" "45")
             (sb-posix:chmod (namestring ro-bl-file) #o444)
             (put ro-sys-dir "firmware/acpi/platform_profile" "balanced")
             (sb-posix:chmod (namestring ro-pp-file) #o444)
             (unwind-protect
                  (progn
                    ;; 1. Brightness via lilac-hostd bypasses read-only sysfs cleanly.
                    (let ((generix.brightness:*brightness-sysfs-root* ro-bl-dir)
                          (generix.brightness:*brightness-command* nil)
                          (generix.hostd:*hostd-socket-path* sock-path))
                      (run-check "generix.brightness sets backlight through lilac-hostd even when sysfs is 0444"
                        (and (= 80 (generix.brightness:brightness-set-percent 80))
                             (= 80 state-brightness)
                             (not saw-package-prefix))))
                    ;; 2. Brightness falls back to lilac-hostd for reads when sysfs has no backlight.
                    (let ((generix.brightness:*brightness-sysfs-root* (merge-pathnames "empty-bl/" dir))
                          (generix.brightness:*brightness-command* nil)
                          (generix.hostd:*hostd-socket-path* sock-path))
                      (run-check "generix.brightness reads and steps backlight via lilac-hostd without sysfs"
                        (and (generix.brightness:brightness-available-p)
                             (equal "amdgpu_bl0" (generix.brightness:brightness-device-name))
                             (= 80 (generix.brightness:brightness-get-percent))
                             (= 75 (generix.brightness:brightness-down 5))
                             (= 75 state-brightness))))
                    (let ((generix.hostd:*hostd-socket-path* sock-path))
                      (run-check "Panel uses the host battery snapshot"
                        (equal '(84 "CHG") (multiple-value-list (fp:battery-get-state :force t)))))
                    (let ((unknown '(:ac-online-p :unknown :batteries nil)))
                      (run-check "Missing telemetry never implies AC in the panel or rack"
                        (and (null (rack::%supplies-from-hostd unknown))
                             (equal '(nil "N/A") (multiple-value-list (fp::%battery-from-status unknown)))
                             (equal '(0 "BAT") (multiple-value-list
                                                (fp::%battery-from-status
                                                 '(:batteries ((:capacity 0 :status :discharging)))))))))
                    ;; 3. Hardware Rack reads & writes power profile and backlight through lilac-hostd.
                    (let* ((b (make-instance 'linux-hardware-backend
                                :sysfs ro-sys-dir
                                :hostd-socket sock-path
                                :runner (lambda (argv) (declare (ignore argv)) nil)))
                           (p (read-hardware b :power :force t)))
                      (run-check "Hardware Rack detects lilac-hostd power profile and supply fallback"
                        (and (eq :balanced (rack-state-profile p))
                             (eq :hostd (rack::profile-driver b))
                             (= 2 (length (rack-state-supplies p)))))
                      (run-check "Hardware Rack sets :low-power -> :power-saver and :performance via lilac-hostd"
                        (and (set-power-profile b :low-power)
                             (eq :power-saver state-profile)
                             (eq :low-power (rack-state-profile (read-hardware b :power :force t)))
                             (set-power-profile b :performance)
                             (eq :performance state-profile)
                             (eq :performance (rack-state-profile (read-hardware b :power :force t)))))
                      (let ((generix.brightness:*brightness-sysfs-root* ro-bl-dir)
                            (generix.brightness:*brightness-command* nil))
                        (run-check "Hardware Rack set-brightness routes through lilac-hostd"
                          (and (= 60 (set-brightness b 60))
                               (= 60 state-brightness))))
                      ;; 4. Auth/permission errors surface clear diagnostic messages.
                      (setf fail-profile t)
                      (multiple-value-bind (ok err) (set-power-profile b :balanced)
                        (run-check "Hardware Rack surfaces lilac-hostd :auth-required error clearly"
                          (and (null ok) (stringp err)
                               (search "policy.sexp" err :test #'char-equal))))
                      (setf fail-profile nil))
                    ;; 5. Unwritable sysfs platform_profile reports actionable error instead of silent NIL.
                    ;; Under root (e.g. build containers), chmod 0444 stays writable, so replace with a
                    ;; directory after probing :acpi to force an open-for-write error deterministically.
                    (let* ((b (make-instance 'linux-hardware-backend
                                :sysfs ro-sys-dir
                                :hostd-socket :disabled
                                :runner (lambda (argv) (declare (ignore argv)) nil)))
                           (as-root (zerop (sb-posix:geteuid))))
                      (read-hardware b :power :force t)
                      (when as-root
                        (sb-posix:chmod (namestring ro-pp-file) #o600)
                        (delete-file ro-pp-file)
                        (sb-posix:mkdir (namestring ro-pp-file) #o700))
                      (unwind-protect
                           (multiple-value-bind (ok err) (set-power-profile b :performance)
                             (run-check "Unwritable sysfs platform_profile surfaces permission hint"
                               (and (null ok) (stringp err)
                                    (search "lilac-hostd" err :test #'char-equal))))
                        (when as-root
                          (ignore-errors (sb-posix:rmdir (namestring ro-pp-file)))
                          (put ro-sys-dir "firmware/acpi/platform_profile" "balanced")))))
               (ignore-errors (sb-posix:chmod (namestring ro-bl-file) #o600))
               (ignore-errors (sb-posix:chmod (namestring ro-pp-file) #o600))))
        (setf stop t)
        (ignore-errors (sb-bsd-sockets:socket-close server))
        (when (and thread (sb-thread:thread-alive-p thread))
          (ignore-errors (sb-thread:join-thread thread :timeout 1)))
        (ignore-errors (delete-file sock-path))))))

(with-checks ("Hardware Rack")
  (let ((generix.sound:*sound-player-command* nil))
    (with-temp-dir (dir "rack-" :in "build/")
      (parser-tests dir)
      (baremetal-parser-tests dir)
      (protocol-tests)
      (pairing-parser-tests)
      (mock-pairing-tests)
      (pipe-tests dir)
      (hostd-timeout-tests dir)
      (hostd-rpc-tests dir)
      (let ((app (make-instance 'hardware-rack-app :backend (make-instance 'mock-hardware-backend))))
        (exercise-controls app)
        (exercise-wizard app)
        (exercise-baremetal-ui app))
      (unless (equal (uiop:getenv "GENERIX_RACK_UNIT_ONLY") "1")
        (headless-tests dir)))))
