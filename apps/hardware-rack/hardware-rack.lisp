;;;; Retained Motif controls. Build the selected bay only when data arrives.
(in-package #:generix.hardware-rack)

(defparameter *bays* '(:audio :display :power :network))
(defvar *hardware-backend* nil "Bind to a backend to override the default for new rack windows.")
(defvar *initial-tab* :audio)

(defclass rack-tabs (ui-tab-view)
  ((app :initarg :app :reader tabs-app)))

;; Let the scroller take the available space after the status and key strips.
(defmethod ui-measure ((tabs rack-tabs) w h)
  (declare (ignore w h))
  (values 320 96))

(defclass hardware-rack-app (ui-window-app)
  ((backend :initarg :backend :initform (or *hardware-backend* (make-instance 'linux-hardware-backend))
            :reader rack-backend)
   (tabs :reader rack-tabs)
   (status :initform (make-instance 'ui-label :font :mono-small :color-role :well :weight 1)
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
   (busy :initform nil :accessor busy-tab)
   (pending :initform nil :accessor pending-actions)
   (refresh :initform nil :accessor refresh-pending-p)
   (deadline :initform 0 :accessor next-refresh))
  (:default-initargs :title "Hardware Rack"))

(defun rack-tab (app)
  (nth (ui-selected-index (rack-tabs app)) *bays*))

(defun bay-index (tab)
  (or (position tab *bays*) (error "Unknown hardware bay ~S" tab)))

(defun (setf rack-tab) (tab app)
  (setf (ui-selected-index (rack-tabs app)) (bay-index tab))
  tab)

(defun caption (text &key role (font :ui) (weight 0) (width 0))
  (make-instance 'ui-label :text text :color-role role :font font :weight weight :min-w width))

(defun row (&rest children)
  (make-instance 'ui-hstack :padding 0 :gap 6 :children children))

(defun panel (&rest children)
  (make-instance 'ui-vstack :padding 8 :gap 5 :raised-p t :children children))

(defun lcd (&rest children)
  (make-instance 'ui-hstack :padding 4 :gap 4 :well-p t :children children))

(defun heading (text &optional detail)
  (if detail
      (lcd (caption text :role :kw :font :mono-bold :weight 1)
           (caption detail :role :well :font :mono-small))
      (lcd (caption text :role :kw :font :mono-bold))))

(defun button (id label thunk &key selected (enabled t) (weight 0))
  (make-instance 'ui-button :id id :text label :weight weight :min-h 27
                 :primary selected :latched selected :enabled-p enabled
                 :action (lambda (control) (declare (ignore control)) (funcall thunk))))

(defun object-label (object text &key (role :well) (weight 1) (width 0))
  (make-instance 'ui-label :object object :ptype (present-object object) :text (generix.canvas:truncate-text text 42)
                 :font :mono-bold :color-role role :weight weight :min-w width))

(defun meter (id value &key role (height 26))
  (make-instance 'ui-bar-meter :id id :value (or value 0) :readout (percent-text value)
                 :color-role role :label-width 0 :segments 36 :min-h height :weight 1))

;;; Widgets report slider motion continuously. Preview the drag on its meter
;;; and commit once, on release. A snapshot must not detach a captured thumb.
(defclass rack-slider (ui-slider)
  ((commit :initarg :commit :reader commit-level)
   (start :initform nil :accessor drag-start)))

(defmethod ui-handle-pointer :around ((slider rack-slider) phase x y button mods)
  (when (and (eq phase :press) (= button 272))
    (setf (drag-start slider) (ui-value slider)))
  (multiple-value-prog1 (call-next-method)
    (when (and (drag-start slider) (member phase '(:release :cancel)))
      (let ((old (drag-start slider)))
        (setf (drag-start slider) nil)
        (cond ((eq phase :cancel)
               (setf (ui-value slider) old)
               (funcall (ui-action slider) slider))
              ((/= old (ui-value slider)) (funcall (commit-level slider) (ui-value slider))))))))

(defmethod ui-handle-key :around ((slider rack-slider) kc ks mods state)
  (let ((old (ui-value slider)))
    (multiple-value-prog1 (call-next-method)
      (unless (= old (ui-value slider)) (funcall (commit-level slider) (ui-value slider))))))

(defun fader (id meter value commit &optional (minimum 0))
  (make-instance 'rack-slider :id id :min minimum :value (max minimum (level value))
                 :min-w 108 :weight 1 :commit commit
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
    (list (button (list id :down) "-5%" (lambda () (audio-change app -5 node)) :enabled known)
          (button (list id :up) "+5%" (lambda () (audio-change app 5 node)) :enabled known)
          (button (list id :mute) (if muted "Unmute" "Mute")
                  (lambda () (audio-change app nil node)) :selected muted))))

(defun mute-lamp (node)
  (if (audio-muted-p node)
      (caption "● MUTE" :font :mono-bold :role :warn :width 68)
      (caption "● LIVE" :font :mono-bold :role :ok :width 68)))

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

(defun audio-bay (app s)
  (list (master-panel app s :sink) (master-panel app s :source)
        (apply #'panel (heading "STREAM MIXER" "PipeWire")
               (or (mapcar (lambda (n) (stream-row app n)) (rack-state-streams s))
                   (list (caption "No application streams"))))))

(defun brightness-change (app delta)
  (request-update app
    (lambda (b)
      (let ((value (rack-state-brightness (read-hardware b :display))))
        (when value (set-brightness b (max 5 (+ value delta))))))))

(defun brightness-controls (app value)
  (let ((bar (meter :backlight value :role :num :height 34)))
    (flet ((set-level (v) (change-control app #'set-brightness (max 5 v))))
      (panel (heading "BACKLIGHT" "Panel brightness")
             bar
             (row (button :dimmer "-5%" (lambda () (brightness-change app -5)))
                  (fader :brightness-slider bar value #'set-level 5)
                  (button :brighter "+5%" (lambda () (brightness-change app 5))))
             (apply #'row
                    (mapcar (lambda (n)
                              (button (list :preset n) (percent-text n) (lambda () (set-level n))
                                      :selected (= value n) :weight 1))
                            '(25 50 75 100)))))))

(defun display-card (d)
  (panel
   (lcd (object-label d (output-name d) :role :kw)
        (caption (cond ((not (displays:output-enabled-p d)) "OFF")
                       ((displays:output-primary-p d) "PRIMARY") (t "ACTIVE"))
                 :font :mono-bold :role :ok))
   (row (caption (format nil "~D x ~D" (output-width d) (output-height d)) :font :ui-bold :weight 1)
        (caption (format nil "~,2F Hz" (/ (output-refresh-mhz d) 1000)) :weight 1)
        (caption (format nil "Scale  ~,2Fx" (output-scale d)) :weight 1))))

(defun display-bay (app s)
  (let ((value (rack-state-brightness s)))
    (list* (if value (brightness-controls app value)
               (panel (heading "BACKLIGHT") (caption "No adjustable backlight detected")))
           (caption "Connected displays" :font :ui-bold)
           (or (mapcar #'display-card (display-outputs (rack-backend app)))
               (list (caption "No output information available"))))))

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
           (lcd (object-label supply (supply-name supply) :role :kw)
                (caption (supply-status supply) :font :mono-bold :role :ok))
           (append
            (when charge
              (list (row (caption "Charge" :font :ui-bold)
                         (meter :charge charge :role (if (< charge 20) :warn :ok) :height 32))))
            (when (or volts watts)
              (list (lcd (caption (if watts (format nil "~,2F W" watts) "-- W")
                                  :role :num :font :mono-bold :weight 1)
                         (caption (if volts (format nil "~,2F V" volts) "-- V")
                                  :role :well :font :mono-bold :weight 1))))
            (when samples
              (list (make-instance 'ui-sparkline :id :wattage :min-h 116 :samples samples
                                   :max (max 5 (* 1.3 (reduce #'max samples)))
                                   :title "POWER  /  Watts" :color-role :ok
                                   :readout (format nil "~,2F W" watts))))))))

(defun power-bay (app s)
  (append
   (or (mapcar (lambda (supply) (supply-panel app supply)) (rack-state-supplies s))
       (list (panel (heading "POWER SUPPLY") (caption "No battery telemetry available"))))
   (list (panel
          (heading "POWER PROFILE" (unless (rack-state-profile s) "Unavailable"))
          (apply #'row
                 (mapcar (lambda (profile label)
                           (button profile label (lambda () (change-control app #'set-power-profile profile))
                                   :selected (eq profile (rack-state-profile s))
                                   :enabled (not (null (rack-state-profile s))) :weight 1))
                         '(:low-power :balanced :performance) '("Low Power" "Balanced" "Performance")))))))

(defun link-card (n)
  (lcd (object-label n (interface-name n))
       (caption (if (interface-wireless-p n) "Wi-Fi" "Wired") :font :mono-small :role :muted)
       (caption (if (connected-p n) "● UP" "● DOWN") :font :mono-bold :width 68
                :role (if (connected-p n) :ok :warn))))

;;; The wizard is inline. It owns exactly one scan from open to close. Draw
;;; from the last network snapshot so an RSSI change never starts a probe.
(declaim (ftype function show-bay refresh-hardware-rack))

(defun redraw-network (app &optional (ok t))
  (when (and (eq (rack-tab app) :network) (last-network app))
    (show-bay app (last-network app) ok)))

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
        (make-instance 'ui-vstack :well-p t :padding 8 :gap 4 :id :pairing-prompt
          :children
          (list
           (row (object-label d (bt-name d) :role :kw)
                (caption (bt-address d) :role :well :font :mono))
           (if entry
               (row (caption "ENTER PIN" :role :num :font :mono-bold)
                    (or (pin-input app)
                        (setf (pin-input app)
                              (make-instance 'ui-text-input :id :pair-pin :weight 1
                                :action (lambda (n) (declare (ignore n)) (funcall confirm))))))
               (row (caption (if display "TYPE PASSKEY:" "CONFIRM PASSKEY:") :role :well :font :mono-bold)
                    (make-instance 'ui-label :id :passkey :text (bt-scan-prompt-code scan)
                                   :font '(:mono-bold . 26) :min-h 54 :color-role :num)))
           (apply #'row (caption (bt-scan-prompt-text scan) :role :well :weight 1)
                  (append (unless display
                            (list (button :pair-confirm (if entry "Submit PIN" "Confirm & Pair")
                                          confirm :selected t)))
                          (list (button :pair-reject "Reject"
                                        (lambda () (respond-to-pairing app :reject))))))))))))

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
    (row (make-instance 'ui-hstack :weight 2 :well-p t :padding 4
           :children (list name (caption mac :role :muted :font :mono-small)))
         bar
         (button (list :pair mac)
                 (if (and target (equal mac (bt-address target))) "Pairing..." "Pair")
                 (lambda () (pair-nearby app d)) :enabled (not target)))))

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
           (row (make-instance 'ui-hstack :well-p t :padding 4 :weight 1
                  :children (list (scan-heading app)))
                (button :stop-scan "Stop & Close" (lambda () (toggle-wizard app))))
           (append (when banner (list banner))
                   (list (row (caption "Bluetooth Pairing Wizard" :font :ui-bold :weight 1)
                              (caption (generix.canvas:truncate-text (bt-scan-status scan) 48))))
                   (mapcar (lambda (d) (nearby-row app d target)) (bt-scan-devices scan))))))

(defun forget-row (app d)
  (row (make-instance 'ui-hstack :well-p t :padding 4 :weight 1
         :children (list (object-label d (format nil "Forget ~A?" (bt-name d)) :role :warn)
                         (caption (bt-address d) :font :mono-small :role :well)))
       (button :confirm-forget "Forget Device"
               (lambda ()
                 (setf (forgetting app) nil)
                 (stop-wizard app)
                 (redraw-network app)
                 (change-control app #'bt-unpair-device d)) :selected t)
       (button :cancel-forget "Cancel"
               (lambda () (setf (forgetting app) nil) (redraw-network app)))))

(defun connection-row (app n)
  (let* ((wifi (typep n 'net-interface)) (connected (connected-p n))
         (key (if wifi (interface-ssid n) (bt-address n))))
    (when (and (not wifi) (equal (forgetting app) key))
      (return-from connection-row (forget-row app n)))
    (apply #'row
           (make-instance 'ui-hstack :well-p t :padding 4 :weight 1
             :children (list (object-label n (if wifi key (bt-name n)))
                             (caption (if wifi (percent-text (interface-signal n)) key)
                                      :font :mono-small :role :num)
                             (caption (if connected "● LINK" "  IDLE") :font :mono-bold :width 64
                                      :role (if connected :ok :muted))))
           (button (list :connection key) (if connected "Disconnect" "Connect")
                   (lambda () (change-control app #'set-device-connected n (not connected)))
                   :enabled (or wifi (not (and (shown-scan app) (bt-scan-target (shown-scan app))))))
           (unless wifi
             (list (button (list :forget key) "Forget"
                           (lambda () (setf (forgetting app) key) (redraw-network app))))))))

(defun radio-panel (app radio state devices)
  (let* ((wifi (eq radio :wifi))
         (toggle (button radio (case state (:unavailable "Unavailable") ((t) "Power ON") (t "Power OFF"))
                         (lambda ()
                           (unless wifi
                             (stop-wizard app)
                             (setf (forgetting app) nil)
                             (redraw-network app))
                           (change-control app #'set-radio-power radio (not state)))
                         :selected (eq state t) :enabled (not (eq state :unavailable)))))
    (apply #'panel
           (apply #'row
                  (caption (if wifi "Wi-Fi   /   Visible networks" "Bluetooth   /   Paired devices")
                           :font :ui-bold :weight 1)
                  (append (unless wifi
                            (list (button :pair-device (if (wizard-open-p app) "Close pairing" "+ Pair Device...")
                                          (lambda () (toggle-wizard app)) :enabled (eq state t))))
                          (list toggle)))
           (when (eq state t)
             (or (mapcar (lambda (n) (connection-row app n)) devices)
                 (list (caption (if wifi "No visible networks" "No paired devices"))))))))

(defun network-bay (app s)
  (let* ((scan (when (wizard-open-p app) (bt-read-scan-state (rack-backend app))))
         (paired (if (and scan (bt-scan-scanning-p scan)) (bt-scan-paired scan) (rack-state-paired s)))
         (links (apply #'panel (heading "LINK STATUS")
                       (or (mapcar #'link-card (rack-state-links s)) (list (caption "No interfaces detected")))))
         (wifi (radio-panel app :wifi (rack-state-wifi s) (rack-state-networks s))))
    (setf (last-network app) s (shown-scan app) scan)
    (let ((bluetooth (radio-panel app :bluetooth (rack-state-bluetooth s) paired)))
      (if scan (list (wizard-panel app scan) bluetooth wifi links) (list links wifi bluetooth)))))

;;; Session integration. No background job or timer for the in-memory rack.
(defun find-control (node id)
  (if (equal id (ui-id node)) node
      (loop for child in (ui-active-children node) thereis (find-control child id))))

(defun show-bay (app state ok)
  (let* ((tabs (rack-tabs app))
         (page (first (ui-active-children tabs)))
         (root (ui-app-root app))
         (focused (ui-focused-node root))
         (id (when focused (ui-id focused)))
         (children (ecase (rack-tab app)
                     (:audio (audio-bay app state))
                     (:display (display-bay app state))
                     (:power (power-bay app state))
                     (:network (network-bay app state)))))
    (ui-rebuild-children page (list (make-instance 'ui-vstack :gap 8 :padding 7 :children children)))
    (when id (ui-focus root (find-control root id)))
    (setf (ui-label-text (rack-status app))
          (cond ((not ok) "Change failed. Check device access or service status.")
                ((typep (rack-backend app) 'mock-hardware-backend) "Mock hardware")
                (t "Linux hardware")))))

(defun sample-bay (backend tab action force)
  (let ((ok (or (not action) (funcall action backend))))
    (values (read-hardware backend tab :force (or force (not (null action)))) ok)))

(defun request-update (app &optional action (force t))
  (let ((b (rack-backend app)) (tab (rack-tab app)))
    (cond
      ((typep b 'mock-hardware-backend)
       (multiple-value-bind (state ok) (sample-bay b tab action force)
         (show-bay app state ok)))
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
                 ((eq :ok (car reply)) (show-bay app (second reply) (third reply)))
                 (t (setf (ui-label-text (rack-status app)) "Hardware service unavailable")))))))
    ((and (not (wizard-open-p app)) (>= now (next-refresh app)))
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
             (when (wizard-open-p app)
               (stop-wizard app)
               (redraw-network app)))
            ((and (not (typep (rack-backend app) 'mock-hardware-backend))
                  (not (eq win (session::capture-window session))))
             (poll-rack app (get-internal-real-time)))))))))

(defmethod win:app-window-closing :before ((app hardware-rack-app) win)
  (declare (ignore win))
  (stop-wizard app))

(defmethod (setf ui-selected-index) :before (value (tabs rack-tabs))
  ;; Clear the retained network page before hiding it. Returning to this bay
  ;; must never expose an old PIN or a live button for a closed agent.
  (let ((app (tabs-app tabs)))
    (when (and (not (eq (nth value *bays*) :network))
               (or (wizard-open-p app) (forgetting app)))
      (setf (forgetting app) nil)
      (stop-wizard app)
      (redraw-network app))))

(defmethod (setf ui-selected-index) :after (value (tabs rack-tabs))
  (declare (ignore value))
  (refresh-hardware-rack (tabs-app tabs)))

(defmethod initialize-instance :after ((app hardware-rack-app) &key (tab *initial-tab*))
  (let ((tabs (make-instance 'rack-tabs :app app :id :bays :weight 1
                :selected-index (bay-index tab)
                :titles '("1   Audio" "2   Display" "3   Power" "4   Network + BT")
                :children (loop for bay in *bays*
                                collect (make-instance 'ui-scroll-view :id bay
                                          :children (list (caption "Reading hardware...")))))))
    (setf (slot-value app 'tabs) tabs (ui-label-text (rack-status app)) "Reading hardware...")
    (ui-attach (ui-app-root app)
      (make-instance 'ui-vstack :padding 6 :gap 6
        :children (list (lcd (caption "HARDWARE RACK" :role :kw :font :mono-bold)
                             (rack-status app))
                        tabs
                        (row (caption "1-4  Bay     M  Mute     [ ]  Level" :font :mono-small :weight 1)
                             (button :refresh "Refresh  R" (lambda () (refresh-hardware-rack app)))))))
    (refresh-hardware-rack app)))

(defun step-level (app delta)
  (if (eq (rack-tab app) :display)
      (brightness-change app delta)
      (audio-change app delta)))

(defmethod win:app-handle-key ((app hardware-rack-app) win eng kc ks mods state)
  (cond ((or (/= state 1) (logtest mods #x4c)
             (typep (ui-focused-node (ui-app-root app)) 'ui-text-input))
         (call-next-method))
        ((<= #x31 ks #x34) (setf (rack-tab app) (nth (- ks #x31) *bays*)) t)
        ((= ks #x6d) (audio-change app nil))
        ((= ks #x5b) (step-level app -5))
        ((= ks #x5d) (step-level app 5))
        ((= ks #x72) (refresh-hardware-rack app))
        (t (call-next-method))))

(define-application hardware-rack (:title "Hardware Rack")
  "Route PipeWire audio, set brightness and power profiles, and manage wireless links."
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
