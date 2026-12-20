;;;; Generix Weather — Full native Motif/Litho Weather window, typed presentations,
;;;; Object Inspector drill-down, agentic context packets, and Meta-Run integration.

(in-package #:generix.weather)

;;; ---------------------------------------------------------------------------
;;; 1. Presentations, Object Inspector & Agentic Serialization
;;; ---------------------------------------------------------------------------

(defmethod present-object ((loc weather-location))
  (values 'weather-location
          (if (plusp (length (location-region loc)))
              (format nil "~A (~A)" (location-name loc) (location-region loc))
              (location-name loc))))

(defmethod present-object ((rep weather-report))
  (let* ((loc (report-location rep))
         (cur (report-current rep))
         (name (if loc (location-name loc) "Weather")))
    (values 'weather-report
            (if cur
                (format nil "~A: ~A ~A"
                        name
                        (format-temp (current-temp-c cur))
                        (nth-value 0 (wmo-code-info (current-wmo-code cur)
                                                    :is-day-p (current-is-day-p cur))))
                (format nil "~A: ~A" name (or (report-error-message rep) "No data"))))))

(defmethod present-object ((day weather-forecast-day))
  (values 'weather-forecast-day
          (format nil "~A: ~A / ~A (~A)"
                  (day-label day)
                  (format-temp (day-temp-min-c day) :unit-suffix-p nil)
                  (format-temp (day-temp-max-c day))
                  (nth-value 0 (wmo-code-info (day-wmo-code day))))))

(defmethod present-object ((al weather-alert))
  (values 'weather-alert
          (format nil "[~A] ~A"
                  (string-upcase (symbol-name (alert-severity al)))
                  (alert-event al))))

(defmethod inspect-object ((loc weather-location) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Location: ~A" (location-name loc))
          (format nil "Region: ~A" (if (plusp (length (location-region loc))) (location-region loc) "—"))
          (format nil "Coordinates: ~,4F, ~,4F" (location-latitude loc) (location-longitude loc))
          (format nil "Timezone: ~A" (location-timezone loc))
          (format nil "NWS Coverage: ~S" (location-nws-eligible-p loc)))))

(defmethod inspect-object ((day weather-forecast-day) (body generix.apps::item-list))
  (multiple-value-bind (_short long-lbl _icon) (wmo-code-info (day-wmo-code day))
    (declare (ignore _short _icon))
    (generix.apps::show-rows body
      (list (format nil "Date: ~A (~A)" (day-label day) (day-iso-date day))
            (format nil "Condition: ~A (WMO ~D)" long-lbl (day-wmo-code day))
            (format nil "High / Low: ~A / ~A"
                    (format-temp (day-temp-max-c day)) (format-temp (day-temp-min-c day)))
            (format nil "Precip Probability: ~D%" (day-precip-prob-max day))
            (format nil "Max Wind: ~A" (format-wind (day-wind-max-kph day)))
            (format nil "Peak UV Index: ~,1F" (day-uv-index-max day))
            (format nil "Sunrise / Sunset: ~A / ~A" (day-sunrise day) (day-sunset day))))))

(defmethod inspect-object ((al weather-alert) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Event: ~A" (alert-event al))
          (format nil "Severity: ~A   Urgency: ~A   Certainty: ~A"
                  (alert-severity al) (alert-urgency al) (alert-certainty al))
          (format nil "Headline: ~A" (alert-headline al))
          (format nil "Area: ~A" (alert-area al))
          (format nil "Onset: ~A   Expires: ~A" (alert-onset al) (alert-expires al))
          (format nil "Sender: ~A" (alert-sender al))
          (format nil "Description: ~A" (alert-description al))
          (format nil "Instruction: ~A" (if (plusp (length (alert-instruction al)))
                                            (alert-instruction al) "(none)")))))

(defmethod inspect-object ((rep weather-report) (body generix.apps::item-list))
  (let* ((loc (report-location rep))
         (cur (report-current rep))
         (rows (list
                (if loc
                    (generix.apps::item (format nil "Location: ~A (~,3F, ~,3F)"
                                                (location-name loc)
                                                (location-latitude loc) (location-longitude loc))
                                        loc 'weather-location 'inspect-anything)
                    "Location: (none)")
                (format nil "Backend: ~A" (report-backend-name rep))
                (if cur
                    (format nil "Current: ~A (feels ~A) · ~A · Wind ~A · Hum ~A%"
                            (format-temp (current-temp-c cur))
                            (format-temp (current-feels-like-c cur))
                            (nth-value 1 (wmo-code-info (current-wmo-code cur)
                                                        :is-day-p (current-is-day-p cur)))
                            (format-wind (current-wind-kph cur) :dir-deg (current-wind-dir-deg cur))
                            (or (current-humidity cur) "--"))
                    (format nil "Current: ~A" (or (report-error-message rep) "No observation"))))))
    (dolist (al (report-alerts rep))
      (setf rows (append rows (list (generix.apps::item
                                     (format nil "Alert [~A]: ~A" (alert-severity al) (alert-event al))
                                     al 'weather-alert 'inspect-anything)))))
    (dolist (d (report-daily rep))
      (setf rows (append rows (list (generix.apps::item
                                     (format nil "~A   ~A / ~A   ~D% precip"
                                             (day-label d)
                                             (format-temp (day-temp-min-c d) :unit-suffix-p nil)
                                             (format-temp (day-temp-max-c d))
                                             (day-precip-prob-max d))
                                     d 'weather-forecast-day 'inspect-anything)))))
    (generix.apps::show-rows body rows)))

(defmethod agent:serialize-for-agent ((loc weather-location) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :weather-location
   (location-name loc)
   :fields (agent:context-fields
            "Name" (location-name loc)
            "Region" (and (plusp (length (location-region loc))) (location-region loc))
            "Latitude" (format nil "~,4F" (location-latitude loc))
            "Longitude" (format nil "~,4F" (location-longitude loc))
            "Timezone" (location-timezone loc))))

(defmethod agent:serialize-for-agent ((day weather-forecast-day) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet
   :weather-forecast-day
   (format nil "~A (~A)" (day-label day) (day-iso-date day))
   :fields (agent:context-fields
            "Condition" (nth-value 1 (wmo-code-info (day-wmo-code day)))
            "High" (format-temp (day-temp-max-c day))
            "Low" (format-temp (day-temp-min-c day))
            "Precip Prob" (format nil "~D%" (day-precip-prob-max day))
            "Max Wind" (format-wind (day-wind-max-kph day))
            "UV Max" (format nil "~,1F" (day-uv-index-max day))
            "Sunrise" (day-sunrise day)
            "Sunset" (day-sunset day))))

(defmethod agent:serialize-for-agent ((al weather-alert) &key (detail-level :standard))
  (let ((body (unless (eq detail-level :brief)
                (with-output-to-string (out)
                  (when (plusp (length (alert-description al)))
                    (write-string (alert-description al) out))
                  (when (plusp (length (alert-instruction al)))
                    (format out "~%~%Instruction: ~A" (alert-instruction al)))))))
    (agent:make-context-packet
     :weather-alert
     (alert-event al)
     :fields (agent:context-fields
              "Severity" (string-capitalize (symbol-name (alert-severity al)))
              "Urgency" (alert-urgency al)
              "Headline" (alert-headline al)
              "Area" (alert-area al)
              "Expires" (alert-expires al)
              "Sender" (alert-sender al))
     :body body)))

(defmethod agent:serialize-for-agent ((rep weather-report) &key (detail-level :standard))
  (let* ((loc (report-location rep))
         (cur (report-current rep))
         (today (first (report-daily rep)))
         (alerts (report-alerts rep))
         (body (unless (eq detail-level :brief)
                 (weather-format-daily-note-section rep))))
    (agent:make-context-packet
     :weather-report
     (if loc (location-name loc) "Weather Report")
     :fields (agent:context-fields
              "Location" (if loc (location-name loc) "Unknown")
              "Temperature" (and cur (format-temp (current-temp-c cur)))
              "Feels Like" (and cur (format-temp (current-feels-like-c cur)))
              "Condition" (and cur (nth-value 1 (wmo-code-info (current-wmo-code cur)
                                                               :is-day-p (current-is-day-p cur))))
              "Wind" (and cur (format-wind (current-wind-kph cur) :dir-deg (current-wind-dir-deg cur)))
              "Humidity" (and cur (current-humidity cur) (format nil "~D%" (current-humidity cur)))
              "US AQI" (and cur (current-us-aqi cur) (format nil "~D" (current-us-aqi cur)))
              "Today Hi/Lo" (and today (format nil "~A / ~A"
                                               (format-temp (day-temp-max-c today))
                                               (format-temp (day-temp-min-c today))))
              "Active Alerts" (format nil "~D" (length alerts))
              "Backend" (report-backend-name rep))
     :body body)))

;;; ---------------------------------------------------------------------------
;;; 2. Full Native Weather Application Window (ui-window-app)
;;; ---------------------------------------------------------------------------

(defvar *weather-windows* nil
  "Live WEATHER-APP instances receiving updates when weather state changes.")

(defvar *weather-window* nil
  "Primary singleton Weather native window reference for toggle-weather.")

(defclass weather-app (ui-window-app)
  ((loc-cycle :reader %w-loc-cycle)
   (units-bar :reader %w-units-bar)
   (status-led :reader %w-status-led)
   (status-lbl :reader %w-status-lbl)
   ;; Inline add/geocode location bar
   (add-box :reader %w-add-box)
   (add-input :reader %w-add-input)
   (add-status :reader %w-add-status)
   (add-results-row :reader %w-add-results-row)
   (remove-btn :reader %w-remove-btn)
   ;; Alert top banner
   (alert-banner :reader %w-alert-banner)
   (alert-pill :reader %w-alert-pill)
   (alert-summary :reader %w-alert-summary)
   ;; Hero current card
   (hero-glyph :reader %w-hero-glyph)
   (hero-temp :reader %w-hero-temp)
   (hero-cond :reader %w-hero-cond)
   (hero-loc :reader %w-hero-loc)
   (hero-feels :reader %w-hero-feels)
   (hero-wind :reader %w-hero-wind)
   (hero-hum-press :reader %w-hero-hum-press)
   (aqi-meter :reader %w-aqi-meter)
   ;; 24h Sparkline & milestone strip
   (spark :reader %w-spark)
   (hourly-strip :reader %w-hourly-strip)
   (temp-samples :initform (make-array 24 :element-type 'single-float :initial-element 0.0f0)
                 :reader %w-temp-samples)
   (precip-samples :initform (make-array 24 :element-type 'single-float :initial-element 0.0f0)
                   :reader %w-precip-samples)
   ;; Right tabbed detail
   (tabs :reader %w-tabs)
   (daily-table :reader %w-daily-table)
   (day-detail-title :reader %w-day-detail-title)
   (day-detail-body :reader %w-day-detail-body)
   (alert-table :reader %w-alert-table)
   (alert-detail-head :reader %w-alert-detail-head)
   (alert-detail-body :reader %w-alert-detail-body)
   (geocode-channel :initform (async:make-async-channel) :reader %w-geocode-channel)
   (synced-gen :initform -1 :accessor %w-synced-gen))
  (:default-initargs :title "Generix Weather")
  (:documentation "Full Motif / Chroma Lithograph Weather forecast, telemetry, and NWS alerts window."))

(defun %location-cycle-options ()
  (loop for loc in (weather-saved-locations)
        collect (cons (location-name loc) (location-name loc))))

(defun %update-day-detail (app)
  (let ((day (ui-value (%w-daily-table app)))
        (units (weather-units)))
    (if (typep day 'weather-forecast-day)
        (multiple-value-bind (_short long-lbl _icon) (wmo-code-info (day-wmo-code day))
          (declare (ignore _short _icon))
          (setf (ui-label-text (%w-day-detail-title app))
                (format nil "~A (~A)  —  ~A" (day-label day) (day-iso-date day) long-lbl)
                (ui-label-text (%w-day-detail-body app))
                (format nil "High ~A  /  Low ~A   |   Precip ~D%   |   Max Wind ~A   |   UV ~,1F~%Sunrise ~A   |   Sunset ~A"
                        (format-temp (day-temp-max-c day) :units units)
                        (format-temp (day-temp-min-c day) :units units)
                        (day-precip-prob-max day)
                        (format-wind (day-wind-max-kph day) :units units)
                        (day-uv-index-max day)
                        (day-sunrise day)
                        (day-sunset day))))
        (setf (ui-label-text (%w-day-detail-title app)) "Select a forecast day"
              (ui-label-text (%w-day-detail-body app))
              "Use Up/Down or click any row in the 7-day table; press [i] to inspect."))))

(defun %update-alert-detail (app)
  (let ((al (ui-value (%w-alert-table app))))
    (if (typep al 'weather-alert)
        (setf (ui-label-text (%w-alert-detail-head app))
              (format nil "[~A] ~A  (~A)"
                      (string-upcase (symbol-name (alert-severity al)))
                      (alert-event al)
                      (alert-sender al))
              (ui-label-text (%w-alert-detail-body app))
              (with-output-to-string (out)
                (when (plusp (length (alert-headline al)))
                  (format out "~A~%~%" (alert-headline al)))
                (when (plusp (length (alert-area al)))
                  (format out "Area: ~A~%" (alert-area al)))
                (when (plusp (length (alert-expires al)))
                  (format out "Expires: ~A~%" (alert-expires al)))
                (when (plusp (length (alert-description al)))
                  (format out "~%~A" (alert-description al)))
                (when (plusp (length (alert-instruction al)))
                  (format out "~%~%Action: ~A" (alert-instruction al)))))
        (setf (ui-label-text (%w-alert-detail-head app)) "No active weather alerts"
              (ui-label-text (%w-alert-detail-body app))
              "US locations automatically poll api.weather.gov active CAP alerts when refreshed."))))

(defun %weather-app-sync (app)
  "Synchronize all widgets in APP from cached live weather state."
  (let* ((loc (weather-active-location))
         (rep (weather-current-report))
         (cur (and rep (report-current rep)))
         (hourly (and rep (report-hourly rep)))
         (daily (and rep (report-daily rep)))
         (alerts (and rep (report-alerts rep)))
         (units (weather-units)))
    (setf (%w-synced-gen app) *weather-state-generation*
          (cycle-options (%w-loc-cycle app)) (%location-cycle-options)
          (ui-value (%w-loc-cycle app)) (location-name loc)
          (ui-value (%w-units-bar app)) units
          (ui-enabled-p (%w-remove-btn app)) (> (length (weather-saved-locations)) 1)
          (led-state (%w-status-led app))
          (cond
            ((and rep (report-error-message rep)) :err)
            ((plusp (length alerts)) (alert-severity-role (alert-severity (first alerts))))
            (cur :ok)
            (t :muted))
          (ui-label-text (%w-status-lbl app))
          (cond
            ((and rep (report-error-message rep)) (report-error-message rep))
            (rep (format nil "~A · ~D alert~:P" (report-backend-name rep) (length alerts)))
            (t *weather-status-message*)))
    ;; Alert banner
    (if alerts
        (let* ((top (first alerts))
               (role (alert-severity-role (alert-severity top))))
          (setf (ui-visible-p (%w-alert-banner app)) t
                (ui-badge-caption (%w-alert-pill app))
                (format nil "~A (~D)" (string-upcase (symbol-name (alert-severity top))) (length alerts))
                (ui-badge-color-role (%w-alert-pill app)) role
                (ui-label-text (%w-alert-summary app))
                (if (plusp (length (alert-headline top))) (alert-headline top) (alert-event top))))
        (setf (ui-visible-p (%w-alert-banner app)) nil))
    ;; Hero current conditions
    (setf (glyph-icon-kind (%w-hero-glyph app)) *cached-icon-kind*
          (ui-label-text (%w-hero-temp app)) *cached-temp-str*
          (ui-label-text (%w-hero-loc app))
          (format nil "~A~@[ · ~A~]  (~,2F, ~,2F)"
                  (location-name loc)
                  (and (plusp (length (location-region loc))) (location-region loc))
                  (location-latitude loc) (location-longitude loc)))
    (if cur
        (multiple-value-bind (_short long-lbl _icon)
            (wmo-code-info (current-wmo-code cur) :is-day-p (current-is-day-p cur))
          (declare (ignore _short _icon))
          (multiple-value-bind (aqi-lbl aqi-role) (aqi-category (current-us-aqi cur))
            (setf (ui-label-text (%w-hero-cond app))
                  (format nil "~A   ·   ~A" long-lbl *cached-hilo-str*)
                  (ui-label-text (%w-hero-feels app))
                  (format nil "Feels like ~A   ·   Precip ~,1F mm"
                          (format-temp (current-feels-like-c cur) :units units)
                          (or (current-precip-mm cur) 0.0f0))
                  (ui-label-text (%w-hero-wind app))
                  (format nil "Wind: ~A"
                          (format-wind (current-wind-kph cur) :dir-deg (current-wind-dir-deg cur) :units units))
                  (ui-label-text (%w-hero-hum-press app))
                  (format nil "Humidity: ~A%   ·   Pressure: ~A hPa"
                          (or (current-humidity cur) "--")
                          (if (current-pressure-hpa cur) (round (current-pressure-hpa cur)) "--"))
                  (ui-value (%w-aqi-meter app)) (or (current-us-aqi cur) 0)
                  (meter-readout (%w-aqi-meter app))
                  (if (current-us-aqi cur)
                      (format nil "~D ~A" (current-us-aqi cur) aqi-lbl)
                      "N/A")
                  (meter-color-role (%w-aqi-meter app)) aqi-role)))
        (setf (ui-label-text (%w-hero-cond app)) *weather-status-message*
              (ui-label-text (%w-hero-feels app)) "Press [r] or click Refresh to fetch forecast"
              (ui-label-text (%w-hero-wind app)) "Wind: --"
              (ui-label-text (%w-hero-hum-press app)) "Humidity: --   ·   Pressure: --"
              (ui-value (%w-aqi-meter app)) 0
              (meter-readout (%w-aqi-meter app)) "N/A"
              (meter-color-role (%w-aqi-meter app)) :muted))
    ;; 24-hour temperature + precipitation sparkline
    (let ((spark (%w-spark app))
          (tsamp (%w-temp-samples app))
          (psamp (%w-precip-samples app)))
      (if hourly
          (let ((lo 1000.0f0)
                (hi -1000.0f0)
                (n (min 24 (length hourly))))
            (loop for h in hourly for i from 0 below n
                  for tv = (if (eq units :celsius)
                               (float (hour-temp-c h) 1.0f0)
                               (c-to-f (hour-temp-c h)))
                  do (setf (aref tsamp i) tv
                           (aref psamp i) (float (hour-precip-prob h) 1.0f0)
                           lo (min lo tv)
                           hi (max hi tv)))
            (when (< n 24)
              (let ((last-t (if (plusp n) (aref tsamp (1- n)) 0.0f0)))
                (loop for i from n below 24 do
                  (setf (aref tsamp i) last-t
                        (aref psamp i) 0.0f0))))
            (let ((pad (max 2.0f0 (* 0.15f0 (- hi lo)))))
              (setf (spark-minimum spark) (- lo pad)
                    (spark-maximum spark) (+ hi pad)
                    (spark-secondary-minimum spark) 0
                    (spark-secondary-maximum spark) 100
                    (ui-samples spark) tsamp
                    (ui-secondary-samples spark) psamp
                    (spark-readout spark)
                    (format nil "~D°..~D°~A" (round lo) (round hi) (if (eq units :celsius) "C" "F"))))
            ;; Compact 4-point hourly milestone readout string (fits cleanly without clipping)
            (setf (ui-label-text (%w-hourly-strip app))
                  (with-output-to-string (out)
                    (loop for idx in '(0 6 12 18)
                          when (< idx n)
                          do (let* ((hr (nth idx hourly))
                                    (hh (if (>= (length (hour-label hr)) 2)
                                            (subseq (hour-label hr) 0 2)
                                            (hour-label hr))))
                               (unless (zerop idx) (write-string "  " out))
                               (format out "~Ah ~A/~D%"
                                       hh
                                       (format-temp (hour-temp-c hr) :units units :unit-suffix-p nil)
                                       (hour-precip-prob hr)))))))
          (progn
            (fill tsamp 0.0f0)
            (fill psamp 0.0f0)
            (setf (spark-minimum spark) 0
                  (spark-maximum spark) 100
                  (spark-readout spark) "--"
                  (ui-label-text (%w-hourly-strip app)) "No hourly series"))))
    ;; 7-Day forecast table
    (let* ((dtbl (%w-daily-table app))
           (prev-d (ui-value dtbl)))
      (setf (ui-rows dtbl)
            (mapcar (lambda (d)
                      (list d
                            (day-label d)
                            (nth-value 0 (wmo-code-info (day-wmo-code d)))
                            (format nil "~A / ~A"
                                    (format-temp (day-temp-min-c d) :units units :unit-suffix-p nil)
                                    (format-temp (day-temp-max-c d) :units units :unit-suffix-p nil))
                            (format nil "~D%" (day-precip-prob-max d))
                            (format-wind (day-wind-max-kph d) :units units)
                            (format nil "~,1F" (day-uv-index-max d))))
                    daily)
            (ui-value dtbl)
            (or (and prev-d (find (day-iso-date prev-d) daily :key #'day-iso-date :test #'equal))
                (first daily)))
      (%update-day-detail app))
    ;; Active Alerts table
    (let* ((atbl (%w-alert-table app))
           (prev-a (ui-value atbl)))
      (setf (ui-rows atbl)
            (mapcar (lambda (al)
                      (list al
                            (string-upcase (symbol-name (alert-severity al)))
                            (alert-event al)
                            (if (plusp (length (alert-expires al)))
                                (subseq (alert-expires al) 0 (min 16 (length (alert-expires al))))
                                "—")))
                    alerts)
            (ui-value atbl)
            (or (and prev-a (find (alert-id prev-a) alerts :key #'alert-id :test #'equal))
                (first alerts)))
      (%update-alert-detail app))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun %parse-direct-coords (text)
  "Parse \"Name LAT LON\" (e.g. \"Home 42.36 -71.06\") into a WEATHER-LOCATION, or NIL."
  (let* ((parts (remove "" (uiop:split-string (string-trim '(#\Space #\Tab) text) :separator '(#\Space #\Tab #\,))
                        :test #'string=))
         (n (length parts)))
    (when (>= n 2)
      (let* ((lon-s (nth (1- n) parts))
             (lat-s (nth (- n 2) parts))
             (lat (ignore-errors (read-from-string lat-s)))
             (lon (ignore-errors (read-from-string lon-s))))
        (when (and (realp lat) (realp lon) (<= -90 lat 90) (<= -180 lon 180))
          (let ((name (if (> n 2)
                          (format nil "~{~A~^ ~}" (subseq parts 0 (- n 2)))
                          (format nil "~,2F, ~,2F" lat lon))))
            (make-weather-location name lat lon)))))))

(defun %toggle-add-city-box (app &optional (open (not (ui-visible-p (%w-add-box app)))))
  (let ((box (%w-add-box app)))
    (setf (ui-visible-p box) (not (null open)))
    (when open
      (setf (ui-value (%w-add-input app)) ""
            (ui-label-text (%w-add-status app)) "Enter city name (e.g. Seattle) or \"Name LAT LON\"")
      (ui-rebuild-children (%w-add-results-row app) nil)
      (ui-focus (ui-app-root app) (%w-add-input app)))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun %run-city-search (app)
  (let ((q (string-trim '(#\Space #\Tab) (ui-value (%w-add-input app)))))
    (when (zerop (length q))
      (setf (ui-label-text (%w-add-status app)) "Enter a city name or coordinates.")
      (return-from %run-city-search nil))
    ;; Direct "Name LAT LON" shortcut works offline with zero network calls
    (let ((direct (%parse-direct-coords q)))
      (when direct
        (weather-add-location direct :activate t)
        (%toggle-add-city-box app nil)
        (weather-refresh-async :force t)
        (return-from %run-city-search direct)))
    (setf (ui-label-text (%w-add-status app)) (format nil "Searching \"~A\"..." q))
    (let ((backend *weather-backend*))
      (if (typep backend 'mock-weather-backend)
          (let ((hits (backend-geocode backend q :limit 4)))
            (%show-geocode-results app hits))
          (async:submit-async-job
           (lambda () (backend-geocode backend q :limit 4))
           :name "Weather geocode"
           :channel (%w-geocode-channel app)
           :timeout 10)))))

(defun %show-geocode-results (app hits)
  (let ((row (%w-add-results-row app)))
    (if (null hits)
        (progn
          (setf (ui-label-text (%w-add-status app)) "No matches found (try \"Name LAT LON\").")
          (ui-rebuild-children row nil))
        (progn
          (setf (ui-label-text (%w-add-status app)) (format nil "Found ~D — click to add:" (length hits)))
          (ui-rebuild-children
           row
           (loop for loc in hits
                 collect (let ((candidate loc))
                           (ui-btn (if (plusp (length (location-region candidate)))
                                       (format nil "+ ~A (~A)" (location-name candidate) (location-region candidate))
                                       (format nil "+ ~A" (location-name candidate)))
                                   (lambda ()
                                     (weather-add-location candidate :activate t)
                                     (%toggle-add-city-box app nil)
                                     (if (typep *weather-backend* 'mock-weather-backend)
                                         (weather-refresh :location candidate)
                                         (weather-refresh-async :location candidate :force t))
                                     (ui-play-sound :click))
                                   :hint "Add and switch to this location"))))))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun %inspect-weather-selection (app)
  (let* ((tab-idx (ui-selected-index (%w-tabs app)))
         (target (cond
                   ((and (= tab-idx 1) (ui-value (%w-alert-table app))) (ui-value (%w-alert-table app)))
                   ((and (= tab-idx 0) (ui-value (%w-daily-table app))) (ui-value (%w-daily-table app)))
                   ((weather-current-report))
                   (t (weather-active-location)))))
    (when (and target sess:*active-session*)
      (invoke-command 'open-inspector nil)
      (invoke-command 'inspect-anything target)
      target)))

(defun %send-weather-to-agent (app)
  (let ((target (or (and (= 1 (ui-selected-index (%w-tabs app))) (ui-value (%w-alert-table app)))
                    (weather-current-report)
                    (weather-active-location))))
    (when target
      (ignore-errors (agent:present-to-agent target :notify nil))
      (setf (ui-label-text (%w-status-lbl app)) "Staged weather context for agent")
      (ui-play-sound :click)
      target)))

(defmethod initialize-instance :after ((app weather-app) &key)
  (let* ((loc-cycle (make-instance 'ui-cycle-button
                      :id :weather-loc-cycle
                      :prefix "City: "
                      :value (location-name (weather-active-location))
                      :options (%location-cycle-options)
                      :hint "Cycle saved locations (right-click reverse)"
                      :on-change (lambda (btn next)
                                   (declare (ignore btn))
                                   (weather-set-active-location next :fetch nil)
                                   (unless (weather-current-report)
                                     (if (typep *weather-backend* 'mock-weather-backend)
                                         (weather-refresh)
                                         (weather-refresh-async :force t))))))
         (units-bar (make-instance 'ui-segmented-bar
                      :id :weather-units-bar
                      :value (weather-units)
                      :options '((:fahrenheit . "°F") (:celsius . "°C"))
                      :hint "Switch temperature units [u]"
                      :on-change (lambda (n val)
                                   (declare (ignore n))
                                   (weather-set-units val))))
         (status-led (make-instance 'ui-status-led :id :weather-status-led :state :muted :size 8))
         (status-lbl (ui-lbl *weather-status-message* :id :weather-status-lbl :font :mono-small :color-role :well :weight 1))
         (remove-btn (ui-btn "Remove"
                             (lambda ()
                               (let ((cur (weather-active-location)))
                                 (when (and cur (weather-remove-location (location-name cur)))
                                   (%weather-app-sync app)
                                   (ui-play-sound :click))))
                             :id :weather-remove-loc :hint "Remove current saved location"))
         (toolbar (ui-toolbar :raised-p t :gap 5 :padding 4
                    loc-cycle
                    (ui-btn "+ City" (lambda () (%toggle-add-city-box app)) :id :weather-add-btn :hint "Search or add location [+]")
                    units-bar
                    (ui-btn "Refresh"
                            (lambda ()
                              (if (typep *weather-backend* 'mock-weather-backend)
                                  (weather-refresh)
                                  (weather-refresh-async :force t))
                              (ui-play-sound :click))
                            :id :weather-refresh-btn :primary t :hint "Refresh forecast [r]")
                    (ui-btn "Daily Note"
                            (lambda ()
                              (multiple-value-bind (path ok) (clip-weather-to-daily-note)
                                (declare (ignore ok))
                                (setf (ui-label-text status-lbl)
                                      (format nil "Clipped -> ~A" (file-namestring path)))
                                (ui-play-sound :click)))
                            :id :weather-note-btn :hint "Clip weather to today's SilverBullet Daily Note [n]")
                    (ui-btn "Agent" (lambda () (%send-weather-to-agent app)) :id :weather-agent-btn :hint "Stage weather for AI agent [a]")
                    (ui-btn "Inspect" (lambda () (%inspect-weather-selection app)) :id :weather-inspect-btn :hint "Inspect selected object [i]")
                    (make-instance 'ui-readout-strip :padding 2 :gap 4 :weight 1
                      :children (list status-led status-lbl))))
         ;; Inline Add/Geocode location bar
         (add-input (make-instance 'ui-text-input :id :weather-add-input :weight 1
                      :action (lambda (n) (declare (ignore n)) (%run-city-search app))))
         (add-status (ui-lbl "" :id :weather-add-status :font :mono-small :color-role :muted :weight 1))
         (add-results (ui-row :id :weather-add-results :gap 4 :padding 0))
         (add-box (ui-col :id :weather-add-box :raised-p t :visible-p nil :gap 4 :padding 6
                    (ui-row :gap 6 :padding 0
                      (ui-lbl "Find City:" :font :ui-bold :min-w 68)
                      add-input
                      (ui-btn "Search / Add" (lambda () (%run-city-search app)) :id :weather-search-go :primary t)
                      remove-btn
                      (ui-btn "Close" (lambda () (%toggle-add-city-box app nil)) :id :weather-search-close))
                    (ui-row :gap 6 :padding 0 add-status)
                    add-results))
         ;; Active alert banner
         (alert-pill (make-instance 'ui-badge :id :weather-alert-pill :caption "ALERT" :surface :pill :color-role :err))
         (alert-summary (ui-lbl "" :id :weather-alert-summary :font :ui-bold :weight 1))
         (alert-banner (ui-row :id :weather-alert-banner :raised-p t :visible-p nil :gap 6 :padding 4
                         alert-pill
                         alert-summary
                         (ui-btn "View Alerts"
                                 (lambda ()
                                   (setf (ui-selected-index (%w-tabs app)) 1)
                                   (ui-invalidate (ui-app-root app) :layout t))
                                 :id :weather-view-alerts-btn :hint "Switch to Active Alerts tab")))
         ;; Left pane: Current conditions + 24h Sparkline
         (hero-glyph (make-instance 'weather-glyph-view :id :weather-hero-glyph :glyph-size 44 :min-w 50 :min-h 50))
         (hero-temp (ui-lbl "--" :id :weather-hero-temp :font :mono-bold :color-role :well))
         (hero-cond (ui-lbl "" :id :weather-hero-cond :font :ui-bold :color-role :kw :weight 1))
         (hero-loc (ui-lbl "" :id :weather-hero-loc :font :mono-small :color-role :muted :weight 1))
         (hero-feels (ui-lbl "" :id :weather-hero-feels :font :mono-small :color-role :well :weight 1))
         (hero-wind (ui-lbl "" :id :weather-hero-wind :font :mono-small :color-role :well :weight 1))
         (hero-hum (ui-lbl "" :id :weather-hero-hum :font :mono-small :color-role :muted :weight 1))
         (aqi-meter (make-instance 'ui-bar-meter
                      :id :weather-aqi-meter :label "US AQI" :max 200 :warn-at 25 :crit-at 75
                      :label-width 52 :readout-width 96 :readout "N/A"))
         (current-card (make-instance 'ui-section-card
                         :id :weather-current-card
                         :title "CURRENT CONDITIONS"
                         :well-body-p t
                         :children
                         (list (ui-row :padding 0 :gap 10
                                 hero-glyph
                                 (ui-col :padding 0 :gap 2 :weight 1
                                   hero-temp hero-cond hero-loc))
                               (make-instance 'ui-divider)
                               hero-feels hero-wind hero-hum aqi-meter)))
         (spark (make-instance 'ui-sparkline
                  :id :weather-hourly-spark :min-h 92 :weight 1
                  :title "24H TEMP (GOLD)  /  PRECIP % (ACCENT)"
                  :readout "--"
                  :color-role :warn :secondary-role :accent))
         (hourly-strip (ui-lbl "" :id :weather-hourly-strip :font :mono-small :color-role :well :weight 1))
         (hourly-card (make-instance 'ui-section-card
                        :id :weather-hourly-card
                        :title "HOURLY OUTLOOK"
                        :weight 1
                        :children
                        (list spark
                              (make-instance 'ui-readout-strip :padding 3 :gap 4
                                :children (list hourly-strip)))))
         (left-pane (ui-col :gap 6 :padding 4 :min-w 310 current-card hourly-card))
         ;; Right pane: Tabbed 7-Day Forecast & Active Alerts
         (daily-table (make-instance 'ui-table
                        :id :weather-daily-table
                        :fit-viewport-p t
                        :headers '("Day" "Cond" "Lo / Hi" "Precip" "Wind" "UV")
                        :column-weights '(2 3 3 2 3 1)
                        :action (lambda (n) (declare (ignore n)) (%update-day-detail app))))
         (day-det-title (ui-lbl "" :id :weather-day-det-title :font :ui-bold :color-role :kw))
         (day-det-body (make-instance 'ui-wrapped-label :id :weather-day-det-body :font :mono-small :color-role :well :text ""))
         (forecast-tab (ui-col :gap 6 :padding 4
                         (ui-scroll daily-table :weight 1 :min-h 160)
                         (ui-well :padding 6 :gap 3 :min-h 68 day-det-title day-det-body)))
         (alert-table (make-instance 'ui-table
                        :id :weather-alert-table
                        :fit-viewport-p t
                        :headers '("Severity" "Alert Event" "Expires")
                        :column-weights '(2 5 3)
                        :action (lambda (n) (declare (ignore n)) (%update-alert-detail app))))
         (al-det-head (ui-lbl "" :id :weather-al-det-head :font :ui-bold :color-role :err))
         (al-det-body (make-instance 'ui-wrapped-label :id :weather-al-det-body :font :mono-small :color-role :well :text ""))
         (alerts-tab (ui-col :gap 6 :padding 4
                       (ui-scroll alert-table :weight 1 :min-h 110)
                       (ui-scroll (ui-well :padding 6 :gap 4 al-det-head al-det-body) :weight 2 :min-h 120)))
         (tabs (make-instance 'ui-tab-view
                 :id :weather-tabs :weight 1
                 :titles '("7-Day Forecast" "Active Alerts")
                 :children (list forecast-tab alerts-tab)))
         (right-pane (ui-col :gap 4 :padding 4 :min-w 340 tabs))
         (split (make-instance 'ui-split-pane
                  :id :weather-split :orientation :horizontal :sash-position 370 :weight 1
                  :children (list left-pane right-pane)))
         (root-stack (ui-col :gap 4 :padding 4 toolbar add-box alert-banner split)))
    (setf (slot-value app 'loc-cycle) loc-cycle
          (slot-value app 'units-bar) units-bar
          (slot-value app 'status-led) status-led
          (slot-value app 'status-lbl) status-lbl
          (slot-value app 'add-box) add-box
          (slot-value app 'add-input) add-input
          (slot-value app 'add-status) add-status
          (slot-value app 'add-results-row) add-results
          (slot-value app 'remove-btn) remove-btn
          (slot-value app 'alert-banner) alert-banner
          (slot-value app 'alert-pill) alert-pill
          (slot-value app 'alert-summary) alert-summary
          (slot-value app 'hero-glyph) hero-glyph
          (slot-value app 'hero-temp) hero-temp
          (slot-value app 'hero-cond) hero-cond
          (slot-value app 'hero-loc) hero-loc
          (slot-value app 'hero-feels) hero-feels
          (slot-value app 'hero-wind) hero-wind
          (slot-value app 'hero-hum-press) hero-hum
          (slot-value app 'aqi-meter) aqi-meter
          (slot-value app 'spark) spark
          (slot-value app 'hourly-strip) hourly-strip
          (slot-value app 'tabs) tabs
          (slot-value app 'daily-table) daily-table
          (slot-value app 'day-detail-title) day-det-title
          (slot-value app 'day-detail-body) day-det-body
          (slot-value app 'alert-table) alert-table
          (slot-value app 'alert-detail-head) al-det-head
          (slot-value app 'alert-detail-body) al-det-body)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *weather-windows*)
    (%weather-app-sync app)
    ;; Trigger an initial async fetch in interactive sessions if no data is cached yet
    (when (and (null (weather-current-report))
               (or generix.settings:*auto-save-config-p* *weather-auto-poll-p*))
      (weather-refresh-async))))

(defmethod win:app-render :before ((app weather-app) pane)
  (declare (ignore pane))
  ;; Drain any completed async geocode reply (0 B when empty)
  (let ((replies (async:channel-drain (%w-geocode-channel app))))
    (when replies
      (dolist (reply replies)
        (if (eq (car reply) :ok)
            (%show-geocode-results app (second reply))
            (setf (ui-label-text (%w-add-status app))
                  (format nil "Search error: ~A" (second reply)))))))
  (unless (= (%w-synced-gen app) *weather-state-generation*)
    (%weather-app-sync app)))

(defmethod win:app-window-closing :after ((app weather-app) win)
  (setf *weather-windows* (remove app *weather-windows*))
  (when (eq win *weather-window*)
    (setf *weather-window* nil)))

(defun %sync-live-weather-windows ()
  (dolist (app *weather-windows*)
    (%weather-app-sync app)))

(pushnew '%sync-live-weather-windows *weather-listeners*)

(defmethod win:app-handle-key ((app weather-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    (when (and (= state 1) (= ks #xff1b) (zerop (logand mods #x4c)))
      (when (ui-visible-p (%w-add-box app))
        (%toggle-add-city-box app nil)
        (return-from win:app-handle-key t)))
    (when (typep focused 'ui-text-input)
      (return-from win:app-handle-key (call-next-method)))
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (case ks
        (#x72 ;; r -> refresh
         (if (typep *weather-backend* 'mock-weather-backend)
             (weather-refresh)
             (weather-refresh-async :force t))
         (ui-play-sound :click)
         (return-from win:app-handle-key t))
        (#x75 ;; u -> toggle units
         (weather-set-units (if (eq (weather-units) :fahrenheit) :celsius :fahrenheit))
         (ui-play-sound :click)
         (return-from win:app-handle-key t))
        (#x6e ;; n -> explicit Daily Note clip
         (multiple-value-bind (path ok) (clip-weather-to-daily-note)
           (declare (ignore ok))
           (setf (ui-label-text (%w-status-lbl app))
                 (format nil "Clipped -> ~A" (file-namestring path)))
           (ui-play-sound :click))
         (return-from win:app-handle-key t))
        (#x61 ;; a -> send to agent
         (%send-weather-to-agent app)
         (return-from win:app-handle-key t))
        (#x69 ;; i -> inspect selection
         (%inspect-weather-selection app)
         (return-from win:app-handle-key t))
        ((#x2b #x2f) ;; + or / -> toggle find city bar
         (%toggle-add-city-box app)
         (return-from win:app-handle-key t))
        (#x5b ;; [ -> prev saved city
         (weather-cycle-location -1 :fetch nil)
         (return-from win:app-handle-key t))
        (#x5d ;; ] -> next saved city
         (weather-cycle-location 1 :fetch nil)
         (return-from win:app-handle-key t))))
    (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; 3. Meta-Run Zero-I/O Cache Provider
;;; ---------------------------------------------------------------------------

(defun weather-meta-run-candidates ()
  "Return cached Meta-Run palette candidates for Weather (current readout, saved cities,
and active alerts). Strictly zero network or subprocess I/O."
  (let ((items nil)
        (rep (weather-current-report))
        (active (weather-active-location)))
    (when rep
      (let ((cur (report-current rep)))
        (push (generix.palette::make-palette-item
               :kind :cmd
               :label (if cur
                          (format nil "Weather: ~A ~A (~A)"
                                  (location-name (or (report-location rep) active))
                                  (format-temp (current-temp-c cur))
                                  (nth-value 0 (wmo-code-info (current-wmo-code cur)
                                                              :is-day-p (current-is-day-p cur))))
                          (format nil "Weather: ~A" (location-name (or (report-location rep) active))))
               :detail (format nil "Open Weather (~A)" *cached-hilo-str*)
               :object rep
               :action-fn (lambda () (invoke-command 'open-weather rep)))
              items))
      (dolist (al (report-alerts rep))
        (let ((alert al))
          (push (generix.palette::make-palette-item
                 :kind :cmd
                 :label (format nil "Weather Alert: ~A" (alert-event alert))
                 :detail (format nil "[~A] ~A" (alert-severity alert) (alert-area alert))
                 :object alert
                 :action-fn (lambda () (invoke-command 'open-weather alert)))
                items))))
    (dolist (loc (weather-saved-locations))
      (let ((city loc))
        (push (generix.palette::make-palette-item
               :kind :cmd
               :label (format nil "Weather City: ~A" (location-name city))
               :detail (if (plusp (length (location-region city)))
                           (format nil "Switch weather to ~A (~A)" (location-name city) (location-region city))
                           (format nil "Switch weather to ~A" (location-name city)))
               :object city
               :action-fn (lambda ()
                            (weather-set-active-location city :fetch nil)
                            (invoke-command 'open-weather city)))
              items)))
    (nreverse items)))

;;; ---------------------------------------------------------------------------
;;; 4. Application Registration & Desktop Commands
;;; ---------------------------------------------------------------------------

(define-application weather (:title "Generix Weather" :default-activity :dev)
  "Keyless Open-Meteo + NWS desktop weather forecast, hourly sparkline, alerts, and Daily Note clipper."
  (make-instance 'weather-app))

(define-command open-weather ((object presentation-object)) ()
  "Open or focus the native Weather window, optionally focusing a location, forecast day, or alert."
  (when (typep object 'weather-location)
    (weather-set-active-location object :fetch nil))
  (let ((w (sess:open-session-tool 'weather :existing *weather-window*)))
    (when w
      (setf *weather-window* w)
      (let ((app (win:native-window-app w)))
        (when (typep app 'weather-app)
          (cond
            ((typep object 'weather-alert)
             (setf (ui-selected-index (%w-tabs app)) 1)
             (when (find object (ui-rows (%w-alert-table app)) :key #'first)
               (setf (ui-value (%w-alert-table app)) object))
             (%update-alert-detail app))
            ((typep object 'weather-forecast-day)
             (setf (ui-selected-index (%w-tabs app)) 0)
             (when (find object (ui-rows (%w-daily-table app)) :key #'first)
               (setf (ui-value (%w-daily-table app)) object))
             (%update-day-detail app)))))
      w)))

(define-command toggle-weather ((object presentation-object)) ()
  "Toggle the native Weather window open or closed."
  (declare (ignore object))
  (let ((s sess:*active-session*))
    (when s
      (let ((w *weather-window*))
        (if (and w (win:native-window-live-p w)
                 (member w (sess:session-native-windows s)))
            (progn
              (invoke-command 'close-window (win:window-entry w))
              (setf *weather-window* nil)
              nil)
            (invoke-command 'open-weather nil))))))

(define-command refresh-weather ((object presentation-object)) ()
  "Trigger an immediate weather forecast and alerts refresh."
  (declare (ignore object))
  (if (typep *weather-backend* 'mock-weather-backend)
      (weather-refresh)
      (weather-refresh-async :force t)))

(define-command switch-weather-location ((object presentation-object)) ()
  "Switch active weather location to OBJECT (or cycle to the next saved location when NIL)."
  (if (or (typep object 'weather-location) (stringp object))
      (weather-set-active-location object :fetch nil)
      (weather-cycle-location 1 :fetch nil)))

(define-command clip-weather-to-note ((object presentation-object)) ()
  "Explicitly append or update the ## Weather section in today's SilverBullet Daily Note."
  (clip-weather-to-daily-note :report (if (typep object 'weather-report)
                                          object
                                          (weather-current-report))))
