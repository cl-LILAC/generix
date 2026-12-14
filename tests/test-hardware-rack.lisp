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
      (and (eq s (read-hardware b :audio)) (= 3 (length calls))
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
    (dolist (object (list sink stream (first (display-outputs b)) (first (rack-state-supplies s))
                          network device (bt-read-scan-state b)))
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

(with-checks ("Hardware Rack")
  (let ((generix.sound:*sound-player-command* nil))
    (with-temp-dir (dir "rack-" :in "build/")
      (parser-tests dir)
      (protocol-tests)
      (pairing-parser-tests)
      (mock-pairing-tests)
      (pipe-tests dir)
      (let ((app (make-instance 'hardware-rack-app :backend (make-instance 'mock-hardware-backend))))
        (exercise-controls app)
        (exercise-wizard app))
      (unless (equal (uiop:getenv "GENERIX_RACK_UNIT_ONLY") "1")
        (headless-tests dir)))))
