;;;; Retained Motif controls. Build the selected bay only when data arrives.
(in-package #:generix.hardware-rack)

(defparameter *bays* '(:audio :display :power :network :storage))
(defvar *hardware-backend* nil "Bind to a backend to override the default for new rack windows.")
(defvar *initial-tab* :audio)

;;; Masked passphrase input. Keeps the visible UI-VALUE strictly as bullet
;;; characters so paint, inspectors, and UI dumps never see the secret.
(defclass masked-text-input (ui-text-input)
  ((secret-chars :initform (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)
                 :accessor masked-secret-chars)
   (updating-mask-p :initform nil :accessor masked-updating-p))
  (:documentation "Single-line text input that displays bullet masks and scrubs secrets on consume/cancel."))

(defun sync-masked-display (n)
  (let* ((len (length (masked-secret-chars n)))
         (mask (if (zerop len) "" (make-string len :initial-element #\Bullet))))
    (setf (masked-updating-p n) t)
    (unwind-protect
         (progn
           (setf (ui-value n) mask)
           (ui-text-set-caret n len))
      (setf (masked-updating-p n) nil))))

(defun scrub-string (s)
  (when (and (stringp s) (plusp (length s)))
    (ignore-errors (fill s #\Nul)))
  nil)

(defun scrub-masked-input (n)
  (when n
    (let ((buf (masked-secret-chars n)))
      (dotimes (i (length buf))
        (setf (aref buf i) #\Nul))
      (setf (fill-pointer buf) 0))
    (sync-masked-display n))
  nil)

(defun consume-masked-passphrase (n)
  "Return a fresh mutable copy of N's secret and immediately scrub N."
  (if (not n)
      ""
      (let* ((buf (masked-secret-chars n))
             (len (length buf))
             (copy (make-string len :initial-element #\Nul)))
        (dotimes (i len)
          (setf (char copy i) (aref buf i)))
        (scrub-masked-input n)
        copy)))

(defmethod (setf ui-value) :around (value (n masked-text-input))
  (cond
    ((masked-updating-p n) (call-next-method))
    ((stringp value)
     (let ((buf (masked-secret-chars n)))
       (dotimes (i (length buf)) (setf (aref buf i) #\Nul))
       (setf (fill-pointer buf) 0)
       (loop for c across value
             for count from 0 below 128
             unless (member c '(#\Newline #\Return #\Nul))
               do (vector-push-extend c buf)))
     (sync-masked-display n)
     (ui-value n))
    (t (call-next-method))))

(defmethod ui-handle-key ((n masked-text-input) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let ((buf (masked-secret-chars n)))
      (cond
        ((= ks #xff0d) (call-next-method))
        ((or (= ks #xff08) (= ks #xffff))
         (when (plusp (length buf))
           (setf (aref buf (1- (length buf))) #\Nul)
           (vector-pop buf)
           (sync-masked-display n))
         t)
        ((and (logbitp 2 mods) (= ks #x75))
         (scrub-masked-input n)
         t)
        ((and (zerop (logand mods #x4c)) (<= #x20 ks #x7e))
         (when (< (length buf) 128)
           (vector-push-extend (code-char ks) buf)
           (sync-masked-display n))
         t)
        (t nil)))))

(defclass hardware-rack-app (ui-window-app)
  ((backend :initarg :backend :initform (or *hardware-backend* (make-instance 'linux-hardware-backend))
            :reader rack-backend)
   (tabs :reader rack-tabs)
   (status :initform (make-instance 'ui-label :font :mono-small :weight 1 :shrink-p t)
           :reader rack-status)
   (history :initform (make-hash-table :test 'equal) :reader power-history)
   (channel :initform (async:make-async-channel) :reader rack-channel)
   (network :initform nil :accessor last-network)
   (wizard :initform nil :accessor wizard-open-p)
   (scan :initform nil :accessor shown-scan)
   (scan-deadline :initform 0 :accessor next-scan-update)
   (scan-heading :initform nil :accessor scan-heading)
   (signals :initform (make-hash-table :test 'equal) :reader signal-controls)
   (pin-input :initform nil :accessor pin-input)
   (forgetting :initform nil :accessor forgetting)
   ;; Inline Wi-Fi setup wizard state (never stores any passphrase string).
   (wifi-connect-mode :initform nil :accessor wifi-connect-mode)
   (wifi-connect-ssid :initform nil :accessor wifi-connect-ssid)
   (wifi-connect-security :initform nil :accessor wifi-connect-security)
   (wifi-connect-error :initform nil :accessor wifi-connect-error)
   (wifi-ssid-input :initform nil :accessor wifi-ssid-input)
   (wifi-pass-input :initform nil :accessor wifi-pass-input)
   (forgetting-wifi :initform nil :accessor forgetting-wifi)
   (busy :initform nil :accessor busy-tab)
   (pending :initform nil :accessor pending-actions)
   (refresh :initform nil :accessor refresh-pending-p)
   (deadline :initform 0 :accessor next-refresh))
  (:default-initargs :title "Hardware Rack"))

(defun wifi-wizard-open-p (app)
  "Return T when APP currently displays the inline Wi-Fi connection banner."
  (not (null (wifi-connect-mode app))))

(defun rack-tab (app)
  (nth (ui-selected-index (rack-tabs app)) *bays*))

(defun bay-index (tab)
  (or (position tab *bays*) (error "Unknown hardware bay ~S" tab)))

(defun (setf rack-tab) (tab app)
  (setf (ui-selected-index (rack-tabs app)) (bay-index tab))
  tab)

(defun caption (text &key role (font :ui) (weight 0) (width 0))
  (ui-lbl text :color-role role :font font :weight weight :min-w width))

(defun row (&rest children)
  (apply #'ui-row :padding 0 :gap 6 children))

(defun panel (&rest children)
  (apply #'ui-col :padding 8 :gap 5 :raised-p t children))

(defun lcd (&rest children)
  (apply #'ui-status-bar :padding 4 :gap 4 children))

(defun heading (text &optional detail)
  (if detail
      (lcd (caption text :role :accent :font :mono-bold :weight 1)
           (caption detail :role :muted :font :mono-small))
      (lcd (caption text :role :accent :font :mono-bold))))

(defun button (id label thunk &key selected (enabled t) (weight 0) hint)
  (ui-btn label thunk :id id :weight weight :min-h 27
          :primary selected :latched selected :enabled-p enabled :hint hint))

(defun object-label (object text &key role (weight 1) (width 0))
  (make-instance 'ui-label :object object :ptype (present-object object)
                 :text (generix.canvas:truncate-text text 42)
                 :font :mono-bold :color-role role :weight weight :min-w width))

(defun meter (id value &key role (height 26))
  (make-instance 'ui-bar-meter :id id :value (or value 0) :readout (percent-text value)
                 :color-role role :label-width 0 :segments 36 :min-h height :weight 1))

(defun fader (id meter value commit &optional (minimum 0))
  "Build a UI-SLIDER that previews drags on METER and commits once via :ON-COMMIT."
  (make-instance 'ui-slider :id id :min minimum :value (max minimum (level value))
                 :min-w 108 :weight 1
                 :on-commit (lambda (slider val)
                              (declare (ignore slider))
                              (funcall commit val))
                 :action (lambda (slider)
                           (setf (ui-value meter) (ui-value slider)
                                 (meter-readout meter) (percent-text (ui-value slider))))))

(declaim (ftype function request-update))

(defun change-control (app fn &rest args)
  (request-update app (lambda (backend) (apply fn backend args))))

(defun audio-change (app delta &optional node)
  "Without NODE target the master output. A NIL delta toggles mute."
  (request-update app
    (lambda (b)
      ;; Each queued step uses the most recent snapshot. The preceding step
      ;; may already have changed the volume since this button was drawn.
      (let* ((state (read-hardware b :audio))
             (current (if node
                          (find (audio-id node)
                                (if (typep node 'audio-device)
                                    (rack-state-devices state) (rack-state-streams state))
                                :key #'audio-id :test #'equal)
                          (default-audio-device state :sink))))
        (when current
          (if delta
              (and (audio-volume current)
                   (set-audio-volume b current (+ (audio-volume current) delta)))
              (set-audio-mute b current (not (audio-muted-p current)))))))))

(defun audio-actions (app node id)
  (let ((muted (audio-muted-p node)) (known (not (null (audio-volume node)))))
    (list (button (list id :down) "-5%" (lambda () (audio-change app -5 node))
                  :enabled known :hint "Decrease volume 5%")
          (button (list id :up) "+5%" (lambda () (audio-change app 5 node))
                  :enabled known :hint "Increase volume 5%")
          (button (list id :mute) (if muted "Unmute" "Mute")
                  (lambda () (audio-change app nil node))
                  :selected muted :hint "Toggle mute"))))

(defun mute-lamp (node)
  (if (audio-muted-p node)
      (make-instance 'ui-status-led :state :warn :text "MUTE" :font :mono-bold :min-w 68)
      (make-instance 'ui-status-led :state :ok :text "LIVE" :font :mono-bold :min-w 68)))

(defun selector (app device)
  (let ((selected (audio-default-p device)))
    (button (list :select (audio-id device)) (generix.canvas:truncate-text (audio-name device) 28)
            (lambda () (change-control app #'select-audio-device device))
            :selected selected :enabled (integerp (audio-id device)))))

(defun routes (app devices)
  ;; Avoid a single unbounded horizontal strip on hosts with many outputs.
  (loop for (first second) on devices by #'cddr
        for label = "Route" then ""
        collect (apply #'row (caption label :font :ui-bold :width 58) (selector app first)
                       (when second (list (selector app second))))))

(defun master-panel (app state kind)
  (let* ((n (default-audio-device state kind))
         (devices (remove-if-not (lambda (d) (eq kind (audio-kind d))) (rack-state-devices state)))
         (volume (and n (audio-volume n)))
         (bar (meter (list kind :level) volume :height 30))
         (title (if (eq kind :sink) "OUTPUT  /  Sink" "INPUT   /  Source")))
    (apply #'panel
           (append
            (list (if n
                      (lcd (caption title :role :kw :font :mono-bold :width 165)
                           (object-label n (audio-name n)) (mute-lamp n))
                      (heading title "No default device")))
            (when n
              (list bar
                    (apply #'row
                           (if volume
                               (fader (list kind :slider) bar volume
                                      (lambda (v) (change-control app #'set-audio-volume n v)))
                               (caption "Level unavailable" :weight 1))
                           (audio-actions app n kind))))
            (routes app devices)))))

(defun stream-row (app n)
  (let ((id (audio-id n)))
    (apply #'row
           (lcd (object-label n (audio-name n) :width 138) (mute-lamp n))
           (meter (list id :level) (audio-volume n) :role (when (audio-muted-p n) :muted))
           (audio-actions app n id))))

(defun cycle-card-profile (app card)
  (let* ((profiles (audio-card-profiles card))
         (names (mapcar #'car profiles))
         (pos (position (audio-card-active-profile card) names :test #'equal)))
    (when (plusp (length names))
      (let ((next (nth (mod (if pos (1+ pos) 0) (length names)) names)))
        (change-control app #'set-audio-card-profile card next)))))

(defun card-profile-button (app card pair active)
  (let ((prof-name (car pair))
        (prof-desc (cdr pair)))
    (button (list :card-profile (audio-card-name card) prof-name)
            (generix.canvas:truncate-text prof-desc 30)
            (lambda () (change-control app #'set-audio-card-profile card prof-name))
            :selected (equal prof-name active)
            :hint (format nil "Switch card profile to ~A" prof-desc))))

(defun audio-card-panel (app card)
  (let* ((active (audio-card-active-profile card))
         (profiles (audio-card-profiles card))
         (active-label (or (cdr (assoc active profiles :test #'equal)) active "Off")))
    (apply #'panel
           (row (ui-status-bar :padding 4 :gap 4 :weight 1
                  (object-label card (or (audio-card-description card) (audio-card-name card)))
                  (make-instance 'ui-badge :caption (generix.canvas:truncate-text active-label 32)
                                 :surface :pill :color-role (if (equal active "off") :muted :accent)
                                 :hint "Active card profile"))
                (button (list :card-profile-cycle (audio-card-name card)) "Cycle Profile"
                        (lambda () (cycle-card-profile app card))
                        :enabled (> (length profiles) 1)
                        :hint "Cycle to next audio card profile"))
           (loop for (first second) on profiles by #'cddr
                 for label = "Profile" then ""
                 collect (apply #'row
                                (caption label :font :ui-bold :width 58)
                                (card-profile-button app card first active)
                                (when second
                                  (list (card-profile-button app card second active))))))))

(defun audio-bay (app s)
  (list (master-panel app s :sink) (master-panel app s :source)
        (make-instance 'ui-section-card :title "STREAM MIXER" :subtitle "PipeWire"
          :children (or (mapcar (lambda (n) (stream-row app n)) (rack-state-streams s))
                        (list (caption "No application streams" :role :muted))))
        (make-instance 'ui-section-card :title "CARD PROFILES" :subtitle "PipeWire / PulseAudio"
          :children (or (mapcar (lambda (c) (audio-card-panel app c)) (rack-state-cards s))
                        (list (caption "No sound cards detected" :role :muted))))))

(defun brightness-change (app delta)
  (request-update app
    (lambda (b)
      (let ((value (rack-state-brightness (read-hardware b :display))))
        (when value (set-brightness b (max 5 (+ value delta))))))))

(defun brightness-controls (app value)
  (let ((bar (meter :backlight value :role :num :height 34)))
    (flet ((set-level (v) (change-control app #'set-brightness (max 5 v))))
      (make-instance 'ui-section-card :title "BACKLIGHT" :subtitle "Panel brightness"
        :children
        (list bar
              (row (button :dimmer "-5%" (lambda () (brightness-change app -5)) :hint "Dim 5% ([)")
                   (fader :brightness-slider bar value #'set-level 5)
                   (button :brighter "+5%" (lambda () (brightness-change app 5)) :hint "Brighten 5% (])"))
              (apply #'row
                     (mapcar (lambda (n)
                               (button (list :preset n) (percent-text n) (lambda () (set-level n))
                                       :selected (= value n) :weight 1
                                       :hint (format nil "Set backlight to ~D%" n)))
                             '(25 50 75 100))))))))

(defun display-card (d)
  (let* ((enabled (displays:output-enabled-p d))
         (primary (displays:output-primary-p d))
         (state-text (cond ((not enabled) "OFF") (primary "PRIMARY") (t "ACTIVE")))
         (state-role (cond ((not enabled) :err) (primary :accent) (t :ok))))
    (panel
     (lcd (object-label d (output-name d) :role :accent)
          (make-instance 'ui-badge :caption state-text :surface :pill :color-role state-role
                         :hint "Display output state"))
     (row (caption (format nil "~D x ~D" (output-width d) (output-height d)) :font :ui-bold :weight 1)
          (caption (format nil "~,2F Hz" (/ (output-refresh-mhz d) 1000)) :weight 1)
          (caption (format nil "Scale  ~,2Fx" (output-scale d)) :weight 1)))))

(defun display-bay (app s)
  (let ((value (rack-state-brightness s)))
    (list* (if value (brightness-controls app value)
               (make-instance 'ui-section-card :title "BACKLIGHT"
                 :children (list (caption "No adjustable backlight detected" :role :muted))))
           (caption "Connected displays" :font :ui-bold :role :accent)
           (or (mapcar #'display-card (display-outputs (rack-backend app)))
               (list (caption "No output information available" :role :muted))))))

(defun watt-history (app supply)
  (let* ((key (supply-name supply))
         (old (gethash key (power-history app)))
         (watts (supply-watts supply)))
    (unless old
      (setf old (if (typep (rack-backend app) 'mock-hardware-backend)
                    #(8 8 9 10 10 9 8 8 11 13 14 15 12 11 12 13 12 10 10 12 13 14 14 13)
                    (vector watts))))
    (setf (gethash key (power-history app))
          (concatenate 'vector (subseq old (max 0 (- (length old) 59))) (vector watts)))))

(defun supply-panel (app supply)
  (let* ((watts (supply-watts supply)) (volts (supply-volts supply))
         (charge (supply-charge supply))
         (samples (and watts (watt-history app supply))))
    (apply #'panel
           (lcd (object-label supply (supply-name supply) :role :accent)
                (make-instance 'ui-badge :caption (supply-status supply) :surface :pill
                               :color-role (if (and charge (< charge 20)) :warn :ok)
                               :hint "Power supply state"))
           (append
            (when charge
              (list (row (caption "Charge" :font :ui-bold)
                         (meter :charge charge :role (if (< charge 20) :warn :ok) :height 32))))
            (when (or volts watts)
              (list (lcd (caption (if watts (format nil "~,2F W" watts) "-- W")
                                  :role :num :font :mono-bold :weight 1)
                         (caption (if volts (format nil "~,2F V" volts) "-- V")
                                  :font :mono-bold :weight 1))))
            (when samples
              (list (make-instance 'ui-sparkline :id :wattage :min-h 116 :samples samples
                                   :max (max 5 (* 1.3 (reduce #'max samples)))
                                   :title "POWER  /  Watts" :color-role :ok
                                   :readout (format nil "~,2F W" watts))))))))

(defun power-bay (app s)
  (append
   (or (mapcar (lambda (supply) (supply-panel app supply)) (rack-state-supplies s))
       (list (make-instance 'ui-section-card :title "POWER SUPPLY"
               :children (list (caption "No battery telemetry available" :role :muted)))))
   (list (make-instance 'ui-section-card :title "POWER PROFILE"
           :subtitle (cond ((null (rack-state-profile s)) "Unavailable")
                           ((and (typep (rack-backend app) 'linux-hardware-backend)
                                 (eq (profile-driver (rack-backend app)) :hostd))
                            "lilac-hostd")
                           (t nil))
           :children
           (list (apply #'row
                        (mapcar (lambda (profile label)
                                  (button profile label (lambda () (change-control app #'set-power-profile profile))
                                          :selected (eq profile (rack-state-profile s))
                                          :enabled (not (null (rack-state-profile s))) :weight 1
                                          :hint (format nil "Select ~A power profile" label)))
                                '(:low-power :balanced :performance) '("Low Power" "Balanced" "Performance"))))))))

(defun link-card (n)
  (apply #'lcd
         (object-label n (interface-name n))
         (append
          (when (interface-ip n)
            (list (caption (interface-ip n) :font :mono-small :role :num)))
          (list (make-instance 'ui-badge :caption (if (interface-wireless-p n) "Wi-Fi" "Wired")
                               :surface :chrome :color-role :muted)
                (make-instance 'ui-status-led :state (if (connected-p n) :ok :warn)
                               :text (if (connected-p n) "UP" "DOWN") :font :mono-bold :min-w 68)))))

;;; Inline Bluetooth & Wi-Fi wizards. Draw from the last network snapshot so
;;; opening a banner or an RSSI tick never starts a blocking probe.
(declaim (ftype function show-bay refresh-hardware-rack))

(defun redraw-network (app &optional (ok t))
  (when (and (eq (rack-tab app) :network) (last-network app))
    (show-bay app (last-network app) ok)))

(defun close-wifi-banner (app)
  (scrub-masked-input (wifi-pass-input app))
  (setf (wifi-connect-mode app) nil
        (wifi-connect-ssid app) nil
        (wifi-connect-security app) nil
        (wifi-connect-error app) nil
        (wifi-ssid-input app) nil
        (wifi-pass-input app) nil))

(defun open-wifi-banner (app mode &key ssid security)
  (close-wifi-banner app)
  (setf (forgetting-wifi app) nil
        (wifi-connect-mode app) mode
        (wifi-connect-ssid app) ssid
        (wifi-connect-security app) security
        (wifi-connect-error app) nil)
  (redraw-network app))

(defun submit-wifi-connect (app)
  (let* ((hidden-p (eq (wifi-connect-mode app) :hidden))
         (ssid (if hidden-p
                   (trim (and (wifi-ssid-input app) (ui-value (wifi-ssid-input app))))
                   (wifi-connect-ssid app)))
         (sec (wifi-connect-security app))
         ;; Immediately extract & scrub the widget buffer on the UI thread.
         (secret (consume-masked-passphrase (wifi-pass-input app))))
    (cond
      ((not (and (stringp ssid) (plusp (length ssid))))
       (scrub-string secret)
       (setf (wifi-connect-error app) "Enter a network name (SSID).")
       (redraw-network app))
      ((and (not hidden-p) (member sec '("psk" "8021x") :test #'equalp) (zerop (length secret)))
       (scrub-string secret)
       (setf (wifi-connect-error app) "Enter the network passphrase.")
       (redraw-network app))
      (t
       (close-wifi-banner app)
       (request-update app
         (lambda (b)
           (unwind-protect
                (wifi-connect b ssid
                              :passphrase (when (plusp (length secret)) secret)
                              :hidden-p hidden-p)
             (scrub-string secret))))))))

(defun security-pill-caption (sec)
  (cond ((equalp sec "psk") "PSK")
        ((equalp sec "8021x") "802.1X")
        ((equalp sec "open") "OPEN")
        ((and (stringp sec) (plusp (length sec))) (string-upcase sec))
        (t nil)))

(defun wifi-connect-banner (app)
  (when (wifi-wizard-open-p app)
    (let* ((hidden-p (eq (wifi-connect-mode app) :hidden))
           (submit (lambda () (submit-wifi-connect app)))
           (sec-cap (security-pill-caption (wifi-connect-security app)))
           (pass-widget (or (wifi-pass-input app)
                            (setf (wifi-pass-input app)
                                  (make-instance 'masked-text-input :id :wifi-passphrase-input :weight 1
                                    :action (lambda (n) (declare (ignore n)) (funcall submit)))))))
      (apply #'ui-well :padding 8 :gap 5 :id :wifi-connect-banner
             (append
              (list (apply #'row
                           (caption (if hidden-p
                                        "JOIN HIDDEN WI-FI NETWORK"
                                        (format nil "CONNECT TO ~A" (wifi-connect-ssid app)))
                                    :role :accent :font :mono-bold :weight 1)
                           (when sec-cap
                             (list (make-instance 'ui-badge :caption sec-cap :surface :pill
                                                  :color-role :warn :hint "Wi-Fi security mode")))))
              (when hidden-p
                (list (row (caption "SSID" :font :mono-bold :width 92)
                           (or (wifi-ssid-input app)
                               (setf (wifi-ssid-input app)
                                     (make-instance 'ui-text-input :id :wifi-ssid-input :weight 1
                                       :action (lambda (n)
                                                 (declare (ignore n))
                                                 (ui-focus (ui-app-root app) pass-widget))))))))
              (list (row (caption "PASSPHRASE" :font :mono-bold :width 92)
                         pass-widget))
              (when (wifi-connect-error app)
                (list (caption (wifi-connect-error app) :role :err :font :mono-small)))
              (list (row (caption (if hidden-p
                                      "Leave passphrase blank for an open hidden network."
                                      "Passphrase is masked and cleared immediately after submit.")
                                  :role :muted :weight 1)
                         (button :wifi-connect-submit "Connect" submit :selected t
                                 :hint "Connect to Wi-Fi network")
                         (button :wifi-connect-cancel "Cancel"
                                 (lambda () (close-wifi-banner app) (redraw-network app))
                                 :hint "Cancel Wi-Fi connection"))))))))

(defun wifi-station-bar (s)
  (let* ((st (rack-state-station s))
         (ts (rack-state-tailscale s))
         (ts-installed (getf ts :installed-p))
         (ts-running (getf ts :running-p))
         (ts-ip (getf ts :ip))
         (connected (and st (equalp (wifi-station-state st) "connected"))))
    (when (or st ts-installed)
      (apply #'lcd
             (append
              (if st
                  (list (object-label st (or (wifi-station-adapter st) "wlan0") :role :accent :weight 0 :width 64)
                        (make-instance 'ui-badge
                          :caption (string-upcase (or (wifi-station-state st) "IDLE"))
                          :surface :pill :color-role (if connected :ok :muted)
                          :hint "Wi-Fi station state")
                        (caption (or (wifi-station-network st) "Not connected")
                                 :font :mono-bold :weight 1)
                        (caption (or (wifi-station-ip st) "No IP") :font :mono-small :role :num))
                  (list (caption "Station idle" :role :muted :weight 1)))
              (when (and st (wifi-station-frequency st))
                (list (make-instance 'ui-badge :caption (wifi-station-frequency st)
                                     :surface :chrome :color-role :muted
                                     :hint "Wi-Fi operating band")))
              (when ts-installed
                (list (make-instance 'ui-badge
                        :caption (if (and ts-running ts-ip)
                                     (format nil "TS ~A" ts-ip)
                                     (if ts-running "TS ON" "TS OFF"))
                        :surface :pill :color-role (if ts-running :ok :muted)
                        :hint (format nil "Tailscale~@[ (~A)~]" (getf ts :hostname))))))))))

(defun stop-wizard (app)
  (when (wizard-open-p app)
    (setf (wizard-open-p app) nil (shown-scan app) nil (pin-input app) nil (scan-heading app) nil)
    (clrhash (signal-controls app))
    (bt-stop-scan (rack-backend app))))

(defun toggle-wizard (app)
  (setf (forgetting app) nil)
  (if (wizard-open-p app)
      (progn (stop-wizard app) (redraw-network app) (refresh-hardware-rack app))
      (progn
        (setf (wizard-open-p app) t (next-scan-update app) 0)
        (bt-start-scan (rack-backend app))
        (setf (ui-scroll-y (first (ui-active-children (rack-tabs app)))) 0)
        (redraw-network app))))

(defun pair-nearby (app device)
  (let ((ok (bt-pair-device (rack-backend app) device)))
    (setf (ui-scroll-y (first (ui-active-children (rack-tabs app)))) 0)
    (redraw-network app ok)))

(defun respond-to-pairing (app decision)
  (let* ((b (rack-backend app)) (shown (shown-scan app)) (now (bt-read-scan-state b))
         (pin (when (pin-input app) (ui-value (pin-input app)))))
    (cond ((not (and shown (eq (bt-scan-target shown) (bt-scan-target now))
                     (eq (bt-scan-prompt-kind shown) (bt-scan-prompt-kind now))
                     (equal (bt-scan-prompt-code shown) (bt-scan-prompt-code now))))
           (redraw-network app))
          ((bt-respond-pairing b decision pin)
           (setf (pin-input app) nil)
           (redraw-network app))
          (t (setf (ui-label-text (rack-status app))
                   (if (eq (bt-scan-prompt-kind now) :enter-pin)
                       "Enter a PIN of 1 to 16 digits." "Pairing request expired."))))))

(defun pairing-banner (app scan)
  (let* ((d (bt-scan-target scan)) (kind (bt-scan-prompt-kind scan))
         (display (eq kind :display-passkey)) (entry (eq kind :enter-pin)))
    (unless entry (setf (pin-input app) nil))
    (when (and d (not (eq kind :none)))
      (let ((confirm (lambda () (respond-to-pairing app :confirm))))
        (ui-well :padding 8 :gap 4 :id :pairing-prompt
          (row (object-label d (bt-name d) :role :accent)
               (caption (bt-address d) :font :mono))
          (if entry
              (row (caption "ENTER PIN" :role :num :font :mono-bold)
                   (or (pin-input app)
                       (setf (pin-input app)
                             (make-instance 'ui-text-input :id :pair-pin :weight 1
                               :action (lambda (n) (declare (ignore n)) (funcall confirm))))))
              (row (caption (if display "TYPE PASSKEY:" "CONFIRM PASSKEY:") :font :mono-bold)
                   (make-instance 'ui-label :id :passkey :text (bt-scan-prompt-code scan)
                                  :font '(:mono-bold . 26) :min-h 54 :color-role :num)))
          (apply #'row (caption (bt-scan-prompt-text scan) :weight 1)
                 (append (unless display
                           (list (button :pair-confirm (if entry "Submit PIN" "Confirm & Pair")
                                         confirm :selected t :hint "Confirm Bluetooth pairing")))
                         (list (button :pair-reject "Reject"
                                       (lambda () (respond-to-pairing app :reject))
                                       :hint "Reject Bluetooth pairing")))))))))

(defparameter *signal-readouts*
  (coerce (loop for dbm from -127 to 20 collect (format nil "~D dBm" dbm)) 'vector))

(defun update-signal (bar dbm)
  (setf (ui-value bar) (if dbm (level (* 2 (+ 95 dbm))) 0)
        (meter-readout bar) (if (typep dbm '(integer -127 20))
                                (aref *signal-readouts* (+ 127 dbm)) "-- dBm")
        (meter-color-role bar) (if (and dbm (> dbm -70)) :ok :warn)))

(defun nearby-row (app d target)
  (let* ((mac (bt-address d)) (name (object-label d (bt-name d) :width 142))
         (bar (make-instance 'ui-bar-meter :id (list :signal mac) :weight 1
                                          :segments 14 :readout-width 74 :label-width 0)))
    (update-signal bar (bt-rssi d))
    (setf (gethash mac (signal-controls app)) (cons name bar))
    (row (ui-status-bar :weight 2 :padding 4 :gap 4
           name (caption mac :role :muted :font :mono-small))
         bar
         (button (list :pair mac)
                 (if (and target (equal mac (bt-address target))) "Pairing..." "Pair")
                 (lambda () (pair-nearby app d)) :enabled (not target)
                 :hint "Pair this Bluetooth device"))))

(defun update-scan (app scan)
  ;; RSSI is the frequent case. Reuse the existing rows, readouts and input
  ;; focus. Only a change to the list, prompt or status requires a new layout.
  (let ((old (shown-scan app)) (controls (signal-controls app)))
    (cond
      ((eq old scan))
      ((and old (eq (bt-scan-scanning-p old) (bt-scan-scanning-p scan))
            (eq (bt-scan-status old) (bt-scan-status scan))
            (eq (bt-scan-paired old) (bt-scan-paired scan))
            (eq (bt-scan-target old) (bt-scan-target scan))
            (eq (bt-scan-prompt-kind old) (bt-scan-prompt-kind scan))
            (equal (bt-scan-prompt-code old) (bt-scan-prompt-code scan))
            (= (hash-table-count controls) (length (bt-scan-devices scan)))
            (loop for d in (bt-scan-devices scan) for cell = (gethash (bt-address d) controls)
                  always (and cell (equal (bt-name d) (bt-name (ui-object (car cell)))))))
       (setf (shown-scan app) scan (ui-object (scan-heading app)) scan)
       (dolist (d (bt-scan-devices scan))
         (let ((cell (gethash (bt-address d) controls)))
           (unless (eq d (ui-object (car cell)))
             (setf (ui-object (car cell)) d)
             (update-signal (cdr cell) (bt-rssi d))))))
      (t (redraw-network app)))))

(defun wizard-panel (app scan)
  (let* ((active (bt-scan-scanning-p scan)) (target (bt-scan-target scan))
         (banner (pairing-banner app scan)))
    (clrhash (signal-controls app))
    (setf (scan-heading app)
          (object-label scan (if active "SCANNING  ·  agent DisplayYesNo" "SCAN STOPPED")
                        :role (if active :ok :warn)))
    (apply #'panel
           (row (ui-status-bar :padding 4 :gap 4 :weight 1
                  (make-instance 'ui-status-led :state (if active :ok :warn) :size 8)
                  (scan-heading app))
                (button :stop-scan "Stop & Close" (lambda () (toggle-wizard app))
                        :hint "Stop Bluetooth scan and close wizard"))
           (append (when banner (list banner))
                   (list (row (caption "Bluetooth Pairing Wizard" :font :ui-bold :weight 1)
                              (caption (generix.canvas:truncate-text (bt-scan-status scan) 48) :role :muted)))
                   (mapcar (lambda (d) (nearby-row app d target)) (bt-scan-devices scan))))))

(defun forget-row (app d)
  (row (ui-status-bar :padding 4 :gap 4 :weight 1
         (object-label d (format nil "Forget ~A?" (bt-name d)) :role :warn)
         (caption (bt-address d) :font :mono-small))
       (button :confirm-forget "Forget Device"
               (lambda ()
                 (setf (forgetting app) nil)
                 (stop-wizard app)
                 (redraw-network app)
                 (change-control app #'bt-unpair-device d))
               :selected t :hint "Remove saved Bluetooth pairing")
       (button :cancel-forget "Cancel"
               (lambda () (setf (forgetting app) nil) (redraw-network app))
               :hint "Keep paired Bluetooth device")))

(defun wifi-forget-row (app n)
  (let ((ssid (interface-ssid n)))
    (row (ui-status-bar :padding 4 :gap 4 :weight 1
           (object-label n (format nil "Forget ~A?" ssid) :role :warn))
         (button :confirm-wifi-forget "Forget Network"
                 (lambda ()
                   (setf (forgetting-wifi app) nil)
                   (redraw-network app)
                   (change-control app #'wifi-forget ssid))
                 :selected t :hint "Remove saved Wi-Fi network")
         (button :cancel-wifi-forget "Cancel"
                 (lambda () (setf (forgetting-wifi app) nil) (redraw-network app))
                 :hint "Keep saved Wi-Fi network"))))

(defun wifi-needs-passphrase-p (n)
  (and (not (connected-p n))
       (not (interface-known-p n))
       (member (interface-security n) '("psk" "8021x") :test #'equalp)))

(defun connection-row (app n)
  (let* ((wifi (typep n 'net-interface)) (connected (connected-p n))
         (key (if wifi (interface-ssid n) (bt-address n))))
    (when (and (not wifi) (equal (forgetting app) key))
      (return-from connection-row (forget-row app n)))
    (if wifi
        (let* ((sec-cap (security-pill-caption (interface-security n)))
               (sig (interface-signal n))
               (needs-pass (wifi-needs-passphrase-p n)))
          (row (apply #'ui-status-bar :padding 4 :gap 4 :weight 2
                      (append
                       (list (object-label n key))
                       (when sec-cap
                         (list (make-instance 'ui-badge :caption sec-cap :surface :chrome
                                              :color-role (if (equal sec-cap "OPEN") :muted :warn)
                                              :hint "Network security")))
                       (when (interface-known-p n)
                         (list (make-instance 'ui-badge :caption "KNOWN" :surface :pill
                                              :color-role :accent :hint "Saved known network")))
                       (list (make-instance 'ui-status-led :state (if connected :ok :muted)
                                            :text (if connected "LINK" "IDLE") :font :mono-bold :min-w 64))))
               (make-instance 'ui-bar-meter :id (list :wifi-signal key)
                              :value (or sig 0) :readout (percent-text sig)
                              :color-role (if (and sig (>= sig 60)) :ok :warn)
                              :segments 10 :readout-width 46 :label-width 0 :min-w 96)
               (button (list :connection key) (if connected "Disconnect" "Connect")
                       (lambda ()
                         (cond
                           (connected (change-control app #'set-device-connected n nil))
                           (needs-pass (open-wifi-banner app :passphrase :ssid key
                                                         :security (interface-security n)))
                           (t (change-control app #'set-device-connected n t))))
                       :selected connected
                       :hint (cond (connected "Disconnect Wi-Fi network")
                                   (needs-pass "Enter passphrase to connect")
                                   (t "Connect to Wi-Fi network")))))
        (row (ui-status-bar :padding 4 :gap 4 :weight 1
               (object-label n (bt-name n))
               (caption key :font :mono-small :role :num)
               (make-instance 'ui-status-led :state (if connected :ok :muted)
                              :text (if connected "LINK" "IDLE") :font :mono-bold :min-w 64))
             (button (list :connection key) (if connected "Disconnect" "Connect")
                     (lambda () (change-control app #'set-device-connected n (not connected)))
                     :enabled (not (and (shown-scan app) (bt-scan-target (shown-scan app))))
                     :hint (if connected "Disconnect link" "Connect link"))
             (button (list :forget key) "Forget"
                     (lambda () (setf (forgetting app) key) (redraw-network app))
                     :hint "Prompt to unpair Bluetooth device")))))

(defun known-wifi-row (app n)
  (let ((ssid (interface-ssid n)))
    (if (equal (forgetting-wifi app) ssid)
        (wifi-forget-row app n)
        (let ((sec-cap (security-pill-caption (interface-security n))))
          (row (apply #'ui-status-bar :padding 4 :gap 4 :weight 1
                      (append (list (object-label n ssid))
                              (when sec-cap
                                (list (make-instance 'ui-badge :caption sec-cap :surface :chrome
                                                     :color-role :muted)))))
               (button (list :wifi-forget ssid) "Forget"
                       (lambda () (setf (forgetting-wifi app) ssid) (redraw-network app))
                       :hint "Prompt to forget saved Wi-Fi network"))))))

(defun known-networks-panel (app s)
  (let ((known (rack-state-known-networks s)))
    (make-instance 'ui-section-card :title "KNOWN NETWORKS" :subtitle "Saved Wi-Fi profiles"
      :children (or (mapcar (lambda (n) (known-wifi-row app n)) known)
                    (list (caption "No saved Wi-Fi networks" :role :muted))))))

(defun radio-panel (app radio state devices &optional full-state)
  (let* ((wifi (eq radio :wifi))
         (any-wifi-conn (and wifi (or (some #'connected-p devices)
                                      (and full-state (rack-state-station full-state)
                                           (equalp (wifi-station-state (rack-state-station full-state))
                                                   "connected")))))
         (toggle (button radio (case state (:unavailable "Unavailable") ((t) "Power ON") (t "Power OFF"))
                         (lambda ()
                           (if wifi
                               (progn
                                 (close-wifi-banner app)
                                 (setf (forgetting-wifi app) nil))
                               (progn
                                 (stop-wizard app)
                                 (setf (forgetting app) nil)
                                 (redraw-network app)))
                           (change-control app #'set-radio-power radio (not state)))
                         :selected (eq state t) :enabled (not (eq state :unavailable))
                         :hint (if wifi "Toggle Wi-Fi radio" "Toggle Bluetooth radio"))))
    (make-instance 'ui-section-card
      :title (if wifi "Wi-Fi   /   Visible networks" "Bluetooth   /   Paired devices")
      :header-actions
      (append
       (if wifi
           (list (button :wifi-scan "Scan"
                         (lambda () (change-control app #'wifi-scan))
                         :enabled (eq state t) :hint "Scan for nearby Wi-Fi networks")
                 (button :wifi-hidden "Hidden Network..."
                         (lambda () (open-wifi-banner app :hidden))
                         :enabled (eq state t) :hint "Join a hidden Wi-Fi SSID")
                 (button :wifi-disconnect "Disconnect"
                         (lambda () (change-control app #'wifi-disconnect))
                         :enabled (and (eq state t) any-wifi-conn)
                         :hint "Disconnect active Wi-Fi station"))
           (list (button :pair-device (if (wizard-open-p app) "Close pairing" "+ Pair Device...")
                         (lambda () (toggle-wizard app)) :enabled (eq state t)
                         :hint "Open inline Bluetooth pairing wizard")))
       (list toggle))
      :children
      (when (eq state t)
        (let ((station-bar (and wifi full-state (wifi-station-bar full-state)))
              (banner (and wifi (wifi-connect-banner app)))
              (rows (or (mapcar (lambda (n) (connection-row app n)) devices)
                        (list (caption (if wifi "No visible networks" "No paired devices") :role :muted)))))
          (append (when station-bar (list station-bar))
                  (when banner (list banner))
                  rows))))))

(defun network-bay (app s)
  (let* ((scan (when (wizard-open-p app) (bt-read-scan-state (rack-backend app))))
         (paired (if (and scan (bt-scan-scanning-p scan)) (bt-scan-paired scan) (rack-state-paired s)))
         (links (make-instance 'ui-section-card :title "LINK STATUS"
                  :children (or (mapcar #'link-card (rack-state-links s))
                                (list (caption "No interfaces detected" :role :muted)))))
         (wifi (radio-panel app :wifi (rack-state-wifi s) (rack-state-networks s) s))
         (known (when (eq t (rack-state-wifi s)) (known-networks-panel app s))))
    (setf (last-network app) s (shown-scan app) scan)
    (let ((bluetooth (radio-panel app :bluetooth (rack-state-bluetooth s) paired)))
      (if scan
          (append (list (wizard-panel app scan) bluetooth wifi) (when known (list known)) (list links))
          (append (list links wifi) (when known (list known)) (list bluetooth))))))

;;; Storage bay — removable USB & SD volume management.
(defun transport-badge-text (v)
  (let ((tr (storage-transport v)))
    (cond ((equalp tr "usb") "USB")
          ((equalp tr "mmc") "SD")
          ((equalp tr "nvme") "NVME")
          ((and (stringp tr) (plusp (length tr))) (string-upcase tr))
          (t "DISK"))))

(defun open-volume-in-files (mountpoint)
  "Open MOUNTPOINT in File & Object Browser when GENERIX.FILE-BROWSER is loaded."
  (when (and (stringp mountpoint) (plusp (length mountpoint)))
    (let* ((pkg (find-package "GENERIX.FILE-BROWSER"))
           (open-sym (and pkg (find-symbol "OPEN-FILE-BROWSER" pkg)))
           (nav-sym (and pkg (find-symbol "NAVIGATE-DIRECTORY" pkg))))
      (when (and open-sym (find-command open-sym))
        (let ((win (ignore-errors (invoke-command open-sym nil))))
          (when (and win nav-sym (fboundp nav-sym))
            (ignore-errors (funcall (symbol-function nav-sym) (win:native-window-app win) mountpoint)))
          win)))))

(defun volume-usage-percent (v)
  (let ((size (storage-size-bytes v))
        (used (storage-used-bytes v)))
    (when (and (integerp size) (plusp size) (integerp used) (>= used 0))
      (level (* 100 (/ used (float size 1d0)))))))

(defun volume-card (app v)
  (let* ((path (storage-device-path v))
         (mounted (not (null (storage-mountpoint v))))
         (pct (volume-usage-percent v))
         (size-str (if (and (storage-used-bytes v) (storage-size-bytes v))
                       (format nil "~A / ~A" (format-bytes (storage-used-bytes v))
                               (format-bytes (storage-size-bytes v)))
                       (format-bytes (storage-size-bytes v))))
         (meta (format nil "~A  ·  ~A" path (or (storage-fstype v) "raw"))))
    (panel
     (lcd (make-instance 'ui-badge :caption (transport-badge-text v)
                         :surface :pill :color-role :accent :hint "Bus transport")
          (object-label v (or (storage-label v) (storage-name v)))
          (caption meta :font :mono-small :role :muted)
          (make-instance 'ui-status-led :state (if mounted :ok :muted)
                         :text (if mounted "MOUNTED" "IDLE") :font :mono-bold :min-w 82))
     (row (caption size-str :font :mono-small :role :num :width 156)
          (meter (list :storage-usage path) pct
                 :role (if (and pct (>= pct 90)) :warn :ok) :height 24))
     (row (caption (or (storage-mountpoint v) "Not mounted")
                   :font :mono-small :role (if mounted :fg :muted) :weight 1)
          (button (list :storage-mount path) (if mounted "Unmount" "Mount")
                  (lambda ()
                    (change-control app (if mounted #'unmount-volume #'mount-volume) v))
                  :selected mounted
                  :hint (if mounted "Unmount storage volume" "Mount storage volume"))
          (button (list :storage-eject path) "Eject"
                  (lambda () (change-control app #'eject-volume v))
                  :hint "Safely unmount and power off removable drive")
          (button (list :storage-open path) "Open in Files"
                  (lambda () (open-volume-in-files (storage-mountpoint v)))
                  :enabled mounted
                  :hint "Open mounted volume in File Browser")))))

(defun storage-bay (app s)
  (list (make-instance 'ui-section-card :title "REMOVABLE STORAGE" :subtitle "USB & SD Volumes"
          :header-actions
          (list (button :storage-refresh "Refresh" (lambda () (refresh-hardware-rack app))
                        :hint "Rescan removable block devices"))
          :children (or (mapcar (lambda (v) (volume-card app v)) (rack-state-storage-volumes s))
                        (list (caption "No removable drives detected" :role :muted))))))

;;; Session integration. No background job or timer for the in-memory rack.
(defun find-control (node id)
  "Find the active descendant control of NODE whose UI-ID equals ID."
  (ui-find-node node id :active-only t))

(defun show-bay (app state ok &optional err)
  (let* ((tabs (rack-tabs app))
         (page (first (ui-active-children tabs)))
         (root (ui-app-root app))
         (focused (ui-focused-node root))
         (id (when focused (ui-id focused)))
         (children (ecase (rack-tab app)
                     (:audio (audio-bay app state))
                     (:display (display-bay app state))
                     (:power (power-bay app state))
                     (:network (network-bay app state))
                     (:storage (storage-bay app state)))))
    (ui-rebuild-children page (list (make-instance 'ui-vstack :gap 8 :padding 7 :children children)))
    (when id (ui-focus root (find-control root id)))
    (setf (ui-label-text (rack-status app))
          (cond ((not ok)
                 (if (and (stringp err) (plusp (length err)))
                     err
                     "Change failed. Check device access or service status."))
                ((typep (rack-backend app) 'mock-hardware-backend) "Mock hardware")
                (t "Linux hardware")))))

(defun sample-bay (backend tab action force)
  (multiple-value-bind (ok err)
      (if action (funcall action backend) (values t nil))
    (values (read-hardware backend tab :force (or force (not (null action))))
            ok
            (unless ok err))))

(defun request-update (app &optional action (force t))
  (let ((b (rack-backend app)) (tab (rack-tab app)))
    (cond
      ((typep b 'mock-hardware-backend)
       (multiple-value-bind (state ok err) (sample-bay b tab action force)
         (show-bay app state ok err)))
      ((busy-tab app)
       ;; Serialize writes with reads. Multiple refresh requests collapse to one.
       (if action
           (setf (pending-actions app) (nconc (pending-actions app) (list action)))
           (setf (refresh-pending-p app) t)))
      (t
       (setf (busy-tab app) tab)
       (when action (setf (ui-label-text (rack-status app)) "Applying change..."))
       (async:submit-async-job (lambda () (sample-bay b tab action force))
                               :name "Generix hardware" :channel (rack-channel app)))))
  t)

(defun refresh-hardware-rack (app)
  "Refresh the selected bay, bypassing the Linux read cache."
  (request-update app))

(defun poll-rack (app now)
  ;; Prompt delivery is independent of any in-flight Wi-Fi request.
  (when (and (wizard-open-p app) (>= now (next-scan-update app)))
    (setf (next-scan-update app) (+ now (truncate internal-time-units-per-second 8)))
    (update-scan app (bt-read-scan-state (rack-backend app))))
  (cond
    ((busy-tab app)
     (let ((reply (first (async:channel-drain (rack-channel app)))))
       (when reply
         (let ((tab (busy-tab app)))
           (setf (busy-tab app) nil
                 (next-refresh app) (+ now (* 3 internal-time-units-per-second)))
           (cond ((pending-actions app)
                  (request-update app (pop (pending-actions app))))
                 ((or (refresh-pending-p app) (not (eq tab (rack-tab app))))
                  (setf (refresh-pending-p app) nil)
                  (refresh-hardware-rack app))
                 ((eq :ok (car reply)) (show-bay app (second reply) (third reply) (fourth reply)))
                 (t (setf (ui-label-text (rack-status app)) "Hardware service unavailable")))))))
    ((and (not (wizard-open-p app)) (not (wifi-wizard-open-p app)) (>= now (next-refresh app)))
     (request-update app nil nil))))

(defun poll-hardware-racks (session)
  (let ((engine (session:session-engine session)))
    (dolist (win (session:session-native-windows session))
      (let ((app (win:native-window-app win)))
        (when (and (typep app 'hardware-rack-app) (win:native-window-live-p win))
          (cond
            ((or (generix.tier1:engine-locked-p engine)
                 (generix.tier1:surface-shaded-p (win:window-entry win))
                 (not (eq (win:window-activity win) (generix.tier1:engine-active-activity engine))))
             (when (or (wizard-open-p app) (wifi-wizard-open-p app))
               (stop-wizard app)
               (close-wifi-banner app)
               (redraw-network app)))
            ((and (not (typep (rack-backend app) 'mock-hardware-backend))
                  (not (eq win (session::capture-window session))))
             (poll-rack app (get-internal-real-time)))))))))

(defmethod win:app-window-closing :before ((app hardware-rack-app) win)
  (declare (ignore win))
  (stop-wizard app)
  (close-wifi-banner app))

(defmethod initialize-instance :after ((app hardware-rack-app) &key (tab *initial-tab*))
  (let ((tabs (make-instance 'ui-tab-view :id :bays :weight 1
                :selected-index (bay-index tab)
                :titles '("1   Audio" "2   Display" "3   Power" "4   Network + BT" "5   Storage")
                :before-change (lambda (tv old value)
                                 (declare (ignore tv old))
                                 ;; Clear the retained network page before hiding it. Returning to this bay
                                 ;; must never expose an old PIN, passphrase, or live button for a closed agent.
                                 (when (and (not (eq (nth value *bays*) :network))
                                            (or (wizard-open-p app) (forgetting app)
                                                (wifi-wizard-open-p app) (forgetting-wifi app)))
                                   (setf (forgetting app) nil (forgetting-wifi app) nil)
                                   (stop-wizard app)
                                   (close-wifi-banner app)
                                   (redraw-network app))
                                 t)
                :on-change (lambda (tv old value)
                             (declare (ignore tv old value))
                             (refresh-hardware-rack app))
                :children (loop for bay in *bays*
                                collect (ui-scroll (caption "Reading hardware...")
                                                   :id bay :shrink-p t :min-w 320 :min-h 72)))))
    (setf (slot-value app 'tabs) tabs (ui-label-text (rack-status app)) "Reading hardware...")
    (ui-attach (ui-app-root app)
      (ui-col :padding 6 :gap 6
        (ui-status-bar :padding 4 :gap 6
          (make-instance 'ui-status-led :state :ok :size 8)
          (caption "HARDWARE RACK" :role :accent :font :mono-bold)
          (rack-status app))
        tabs
        (row (ui-lbl "1-5  Bay     M  Mute     [ ]  Level" :font :mono-small :color-role :muted :weight 1 :shrink-p t)
             (button :refresh "Refresh  R" (lambda () (refresh-hardware-rack app))
                     :hint "Refresh selected hardware bay (r)"))))
    (refresh-hardware-rack app)))

(defun step-level (app delta)
  (if (eq (rack-tab app) :display)
      (brightness-change app delta)
      (audio-change app delta)))

(defmethod win:app-handle-key ((app hardware-rack-app) win eng kc ks mods state)
  (cond ((or (/= state 1) (logtest mods #x4c)
             (typep (ui-focused-node (ui-app-root app)) 'ui-text-input))
         (call-next-method))
        ((<= #x31 ks #x35) (setf (rack-tab app) (nth (- ks #x31) *bays*)) t)
        ((= ks #x6d) (audio-change app nil))
        ((= ks #x5b) (step-level app -5))
        ((= ks #x5d) (step-level app 5))
        ((= ks #x72) (refresh-hardware-rack app))
        (t (call-next-method))))

(define-application hardware-rack (:title "Hardware Rack")
  "Route PipeWire audio, set brightness and power profiles, manage Wi-Fi, Bluetooth, and removable storage."
  (make-instance 'hardware-rack-app))

(defun open-hardware-rack (&key (tab :audio) (backend *hardware-backend*))
  "Open a new rack on TAB in the active session. Supply a MOCK-HARDWARE-BACKEND for offline use."
  (let ((*hardware-backend* backend) (*initial-tab* tab))
    (session:open-session-tool 'hardware-rack)))

(defun quick-open (tab)
  "Front Panel shortcuts focus the current activity's rack if one is already open."
  (let ((s session:*active-session*))
    (when s
      (dolist (w (session:session-native-windows s) (open-hardware-rack :tab tab))
        (when (and (win:native-window-live-p w)
                   (typep (win:native-window-app w) 'hardware-rack-app)
                   (eq (win:window-activity w) (generix.tier1:engine-active-activity (session:session-engine s))))
          (setf (rack-tab (win:native-window-app w)) tab)
          (invoke-command 'focus-window (win:window-entry w))
          (return w))))))

;; The desktop command takes a presentation. The public Lisp API takes keywords.
(define-command fp::open-hardware-rack ((object presentation-object)) ()
  "Open Hardware Rack in this activity."
  (declare (ignore object))
  (quick-open :audio))

(setf fp:*hardware-rack-open-fn* #'quick-open)
(session:register-session-poller :hardware-rack 'poll-hardware-racks)
