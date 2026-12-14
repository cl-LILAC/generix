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
               "Device 02:00:00:00:00:02 Desk Speakers")))
    (run-check "bluetoothctl joins paired and connected devices by address"
      (and (not (connected-p (first rows))) (connected-p (second rows))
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

(defun protocol-tests ()
  (dolist (class '(linux-hardware-backend mock-hardware-backend))
    (run-check (format nil "~A implements the full hardware protocol" class)
      (protocol-compliance-report 'hardware-control-protocol class)))
  (let* ((b (make-instance 'mock-hardware-backend)) (s (read-hardware b :audio))
         (sink (default-audio-device s :sink)) (source (default-audio-device s :source))
         (stream (first (rack-state-streams s))) (device (first (rack-state-paired s)))
         (network (second (rack-state-networks s))))
    (dolist (object (list sink stream (first (display-outputs b)) (first (rack-state-supplies s))
                          network device))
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
           (let* ((power (open-hardware-rack :tab :power)) (other (native-window-app power)))
             (run-check "Power and network windows have independent tab selections"
               (and (eq :network (rack-tab app)) (eq :power (rack-tab other))))
             (capture s "build/hardware-rack-power-net.png")
             (idle-gate s (ui-app-root app) (ui-app-root other))))
      (destroy-desktop-session s))))

(with-checks ("Hardware Rack")
  (let ((generix.sound:*sound-player-command* nil))
    (with-temp-dir (dir "rack-" :in "build/")
      (parser-tests dir)
      (protocol-tests)
      (exercise-controls (make-instance 'hardware-rack-app :backend (make-instance 'mock-hardware-backend)))
      (unless (equal (uiop:getenv "GENERIX_RACK_UNIT_ONLY") "1")
        (headless-tests dir)))))
