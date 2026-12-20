;;;; Generix Weather — Keyless Open-Meteo & NWS HTTPS backends + deterministic mock backend.
;;;;
;;;; Explicit non-Lisp exception: invokes `curl` via generix.async:run-bounded-command
;;;; (strict argument vector, zero shell interpolation, HTTPS-only) on worker threads.

(in-package #:generix.weather)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp URL Encoding & Bounded HTTPS JSON Helper
;;; ---------------------------------------------------------------------------

(defun %weather-url-encode (text)
  "Percent-encode UTF-8 TEXT for URL query parameters."
  (let ((bytes (sb-ext:string-to-octets (or text "") :external-format :utf-8)))
    (with-output-to-string (out)
      (loop for b across bytes do
        (if (or (<= #x30 b #x39) (<= #x41 b #x5a) (<= #x61 b #x7a)
                (member b '(#x2d #x2e #x5f #x7e)))
            (write-char (code-char b) out)
            (format out "%~2,'0X" b))))))

(defun %http-get-json (url &key (timeout 10) headers json-reader)
  "Fetch URL over HTTPS via bounded curl (strict argv, no shell) and parse JSON.
When JSON-READER is provided, call (FUNCALL JSON-READER URL) instead of curl."
  (when json-reader
    (return-from %http-get-json (funcall json-reader url)))
  (let* ((tsec (max 2 timeout))
         (argv (append (list "curl" "-fsSL" "--globoff"
                             "--proto" "=https" "--proto-redir" "=https"
                             "--max-time" (format nil "~D" tsec)
                             "-H" (format nil "User-Agent: ~A" *weather-user-agent*))
                       (loop for (k . v) in headers
                             append (list "-H" (format nil "~A: ~A" k v)))
                       (list url))))
    (multiple-value-bind (stdout stderr exit-code)
        (async:run-bounded-command argv
                                   :timeout (+ tsec 2)
                                   :output-limit (* 4 1024 1024)
                                   :error-limit 16384)
      (unless (zerop exit-code)
        (error "Weather HTTP fetch failed (exit ~D): ~A"
               exit-code (subseq stderr 0 (min 180 (length stderr)))))
      (json:parse-json stdout))))

(defun %num-or-nil (v)
  (when (realp v) (float v 1.0f0)))

(defun %int-or-nil (v)
  (when (realp v) (round v)))

(defun %vec-ref (vec idx &optional default)
  (if (and (vectorp vec) (<= 0 idx) (< idx (length vec)))
      (let ((v (aref vec idx)))
        (if (null v) default v))
      default))

(defun %iso-hhmm (iso)
  "Extract \"HH:MM\" from an ISO timestamp like \"2026-12-20T14:00\"."
  (if (and (stringp iso) (>= (length iso) 16))
      (let ((tpos (position #\T iso)))
        (if (and tpos (<= (+ tpos 6) (length iso)))
            (subseq iso (1+ tpos) (+ tpos 6))
            iso))
      (or iso "")))

(defun %iso-day-label (iso-date)
  "Format \"YYYY-MM-DD\" into a compact weekday+day label like \"Sun 20\"."
  (if (and (stringp iso-date) (>= (length iso-date) 10))
      (let ((y (ignore-errors (parse-integer iso-date :start 0 :end 4)))
            (m (ignore-errors (parse-integer iso-date :start 5 :end 7)))
            (d (ignore-errors (parse-integer iso-date :start 8 :end 10))))
        (if (and y m d (<= 1 m 12) (<= 1 d 31))
            (let* ((dow (calendar-day-of-week y m d))
                   (names #("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat")))
              (format nil "~A ~2,'0D" (svref names dow) d))
            iso-date))
      (or iso-date "")))

(defun %normalize-severity (str)
  (let ((s (string-downcase (or str ""))))
    (cond
      ((string= s "extreme")  :extreme)
      ((string= s "severe")   :severe)
      ((string= s "moderate") :moderate)
      ((string= s "minor")    :minor)
      (t :unknown))))

(defun %us-bbox-p (lat lon)
  "Fast conservative check for US + territories (CONUS, AK, HI, PR, VI, GU) to avoid wasted NWS calls."
  (or (and (<= 24.0d0 lat 50.0d0)  (<= -125.5d0 lon -66.5d0))  ; CONUS
      (and (<= 51.0d0 lat 72.0d0)  (<= -179.9d0 lon -129.0d0)) ; Alaska
      (and (<= 18.5d0 lat 23.0d0)  (<= -161.0d0 lon -154.0d0)) ; Hawaii
      (and (<= 17.5d0 lat 18.8d0)  (<= -67.5d0 lon -64.4d0)))) ; PR / USVI

;;; ---------------------------------------------------------------------------
;;; 2. Open-Meteo Global Backend (Keyless Forecast + AQI + Geocoding)
;;; ---------------------------------------------------------------------------

(defclass open-meteo-backend ()
  ((forecast-base :initarg :forecast-base
                  :initform "https://api.open-meteo.com/v1/forecast"
                  :reader %om-forecast-base)
   (aqi-base :initarg :aqi-base
             :initform "https://air-quality-api.open-meteo.com/v1/air-quality"
             :reader %om-aqi-base)
   (geocode-base :initarg :geocode-base
                 :initform "https://geocoding-api.open-meteo.com/v1/search"
                 :reader %om-geocode-base)
   (timeout :initarg :timeout :initform 10 :reader %om-timeout)
   (json-reader :initarg :json-reader :initform nil :reader %om-json-reader))
  (:documentation "Keyless global weather backend using Open-Meteo Forecast, AQI, and Geocoding APIs."))

(defun make-open-meteo-backend (&key json-reader (timeout 10))
  "Construct an OPEN-METEO-BACKEND with optional test JSON-READER override."
  (make-instance 'open-meteo-backend :json-reader json-reader :timeout timeout))

(defmethod backend-name ((b open-meteo-backend))
  (declare (ignore b))
  "Open-Meteo")

(defun %parse-open-meteo-forecast (location fjson aqi-json &key (backend-name "Open-Meteo"))
  (let* ((cur (json:json-field fjson "current"))
         (aqi-cur (and aqi-json (json:json-field aqi-json "current")))
         (observed (or (and cur (json:json-field cur "time")) ""))
         (current
           (make-weather-current
            :temp-c (%num-or-nil (and cur (json:json-field cur "temperature_2m")))
            :feels-like-c (%num-or-nil (and cur (json:json-field cur "apparent_temperature")))
            :humidity (%int-or-nil (and cur (json:json-field cur "relative_humidity_2m")))
            :wind-kph (%num-or-nil (and cur (json:json-field cur "wind_speed_10m")))
            :wind-dir-deg (%int-or-nil (and cur (json:json-field cur "wind_direction_10m")))
            :pressure-hpa (%num-or-nil (and cur (json:json-field cur "surface_pressure")))
            :precip-mm (or (%num-or-nil (and cur (json:json-field cur "precipitation"))) 0.0f0)
            :wmo-code (or (%int-or-nil (and cur (json:json-field cur "weather_code"))) 0)
            :is-day-p (let ((d (and cur (json:json-field cur "is_day"))))
                        (if (null d) t (not (eql d 0))))
            :us-aqi (%int-or-nil (and aqi-cur (json:json-field aqi-cur "us_aqi")))
            :pm25 (%num-or-nil (and aqi-cur (json:json-field aqi-cur "pm2_5")))
            :observed-at observed))
         ;; Hourly (next 24h starting from current observation hour if matched)
         (hobj (json:json-field fjson "hourly"))
         (htimes (and hobj (json:json-field hobj "time")))
         (htemps (and hobj (json:json-field hobj "temperature_2m")))
         (hprobs (and hobj (json:json-field hobj "precipitation_probability")))
         (hprecs (and hobj (json:json-field hobj "precipitation")))
         (hcodes (and hobj (json:json-field hobj "weather_code")))
         (hdays  (and hobj (json:json-field hobj "is_day")))
         (start-idx
           (if (and (vectorp htimes) (stringp observed) (>= (length observed) 13))
               (let ((prefix (subseq observed 0 13)))
                 (or (position-if (lambda (ts) (and (stringp ts) (uiop:string-prefix-p prefix ts)))
                                  htimes)
                     0))
               0))
         (hourly
           (when (vectorp htimes)
             (loop for i from start-idx below (min (length htimes) (+ start-idx 24))
                   for ts = (%vec-ref htimes i "")
                   collect (make-weather-hour
                            :iso-time ts
                            :label (%iso-hhmm ts)
                            :temp-c (or (%num-or-nil (%vec-ref htemps i)) 0.0f0)
                            :precip-prob (or (%int-or-nil (%vec-ref hprobs i)) 0)
                            :precip-mm (or (%num-or-nil (%vec-ref hprecs i)) 0.0f0)
                            :wmo-code (or (%int-or-nil (%vec-ref hcodes i)) 0)
                            :is-day-p (let ((d (%vec-ref hdays i 1))) (not (eql d 0)))))))
         ;; Daily (7-day forecast)
         (dobj (json:json-field fjson "daily"))
         (ddates (and dobj (json:json-field dobj "time")))
         (dcodes (and dobj (json:json-field dobj "weather_code")))
         (dmaxs  (and dobj (json:json-field dobj "temperature_2m_max")))
         (dmins  (and dobj (json:json-field dobj "temperature_2m_min")))
         (dprobs (and dobj (json:json-field dobj "precipitation_probability_max")))
         (dwinds (and dobj (json:json-field dobj "wind_speed_10m_max")))
         (duvs   (and dobj (json:json-field dobj "uv_index_max")))
         (drises (and dobj (json:json-field dobj "sunrise")))
         (dsets  (and dobj (json:json-field dobj "sunset")))
         (daily
           (when (vectorp ddates)
             (loop for i from 0 below (min (length ddates) 7)
                   for dstr = (%vec-ref ddates i "")
                   collect (make-weather-forecast-day
                            :iso-date dstr
                            :label (if (zerop i) "Today" (%iso-day-label dstr))
                            :wmo-code (or (%int-or-nil (%vec-ref dcodes i)) 0)
                            :temp-max-c (or (%num-or-nil (%vec-ref dmaxs i)) 0.0f0)
                            :temp-min-c (or (%num-or-nil (%vec-ref dmins i)) 0.0f0)
                            :precip-prob-max (or (%int-or-nil (%vec-ref dprobs i)) 0)
                            :wind-max-kph (or (%num-or-nil (%vec-ref dwinds i)) 0.0f0)
                            :uv-index-max (or (%num-or-nil (%vec-ref duvs i)) 0.0f0)
                            :sunrise (%iso-hhmm (%vec-ref drises i ""))
                            :sunset (%iso-hhmm (%vec-ref dsets i "")))))))
    (make-weather-report
     :location location
     :current current
     :hourly hourly
     :daily daily
     :alerts nil
     :fetched-at (get-universal-time)
     :backend-name backend-name)))

(defmethod backend-fetch-forecast ((b open-meteo-backend) (loc weather-location))
  (let* ((lat (location-latitude loc))
         (lon (location-longitude loc))
         (tz (%weather-url-encode (or (location-timezone loc) "auto")))
         (furl (format nil "~A?latitude=~,4F&longitude=~,4F&current=temperature_2m,apparent_temperature,relative_humidity_2m,precipitation,weather_code,wind_speed_10m,wind_direction_10m,surface_pressure,is_day&hourly=temperature_2m,precipitation_probability,precipitation,weather_code,is_day&daily=weather_code,temperature_2m_max,temperature_2m_min,precipitation_probability_max,wind_speed_10m_max,uv_index_max,sunrise,sunset&timezone=~A&forecast_days=7"
                       (%om-forecast-base b) lat lon tz))
         (aurl (format nil "~A?latitude=~,4F&longitude=~,4F&current=us_aqi,pm2_5&timezone=~A"
                       (%om-aqi-base b) lat lon tz))
         (fjson (%http-get-json furl :timeout (%om-timeout b) :json-reader (%om-json-reader b)))
         (ajson (ignore-errors
                 (%http-get-json aurl :timeout (min 6 (%om-timeout b)) :json-reader (%om-json-reader b)))))
    (%parse-open-meteo-forecast loc fjson ajson :backend-name (backend-name b))))

(defmethod backend-fetch-alerts ((b open-meteo-backend) (loc weather-location))
  (declare (ignore b loc))
  nil)

(defmethod backend-geocode ((b open-meteo-backend) query &key (limit 5))
  (let ((q (string-trim '(#\Space #\Tab) (or query ""))))
    (when (zerop (length q))
      (return-from backend-geocode nil))
    (let* ((url (format nil "~A?name=~A&count=~D&language=en&format=json"
                        (%om-geocode-base b) (%weather-url-encode q) (max 1 (min 10 limit))))
           (doc (%http-get-json url :timeout (%om-timeout b) :json-reader (%om-json-reader b)))
           (results (and doc (json:json-field doc "results"))))
      (when (vectorp results)
        (loop for item across results
              for name = (json:json-field item "name")
              for lat = (json:json-field item "latitude")
              for lon = (json:json-field item "longitude")
              for admin1 = (json:json-field item "admin1")
              for country = (json:json-field item "country_code")
              for tz = (or (json:json-field item "timezone") "auto")
              when (and (stringp name) (realp lat) (realp lon))
                collect (make-weather-location
                         name lat lon
                         :timezone tz
                         :region (format nil "~{~A~^, ~}" (remove nil (list admin1 country)))))))))

;;; ---------------------------------------------------------------------------
;;; 3. NWS Alerts Backend (US api.weather.gov — Keyless, User-Agent Required)
;;; ---------------------------------------------------------------------------

(defclass nws-backend ()
  ((base-url :initarg :base-url :initform "https://api.weather.gov" :reader %nws-base-url)
   (timeout :initarg :timeout :initform 10 :reader %nws-timeout)
   (json-reader :initarg :json-reader :initform nil :reader %nws-json-reader))
  (:documentation "Keyless US National Weather Service active alerts backend (api.weather.gov)."))

(defun make-nws-backend (&key json-reader (timeout 10))
  "Construct an NWS-BACKEND with optional test JSON-READER override."
  (make-instance 'nws-backend :json-reader json-reader :timeout timeout))

(defmethod backend-name ((b nws-backend))
  (declare (ignore b))
  "NWS")

(defmethod backend-fetch-forecast ((b nws-backend) (loc weather-location))
  (declare (ignore b loc))
  nil)

(defmethod backend-geocode ((b nws-backend) query &key (limit 5))
  (declare (ignore b query limit))
  nil)

(defun %parse-nws-alerts (doc)
  (let ((features (and doc (json:json-field doc "features"))))
    (when (vectorp features)
      (let ((alerts
              (loop for feat across features
                    for props = (json:json-field feat "properties")
                    when props
                      collect (make-weather-alert
                               :id (or (json:json-field props "id")
                                       (json:json-field feat "id") "")
                               :event (or (json:json-field props "event") "Weather Alert")
                               :headline (or (json:json-field props "headline")
                                             (json:json-field props "event") "")
                               :severity (%normalize-severity (json:json-field props "severity"))
                               :urgency (or (json:json-field props "urgency") "Unknown")
                               :certainty (or (json:json-field props "certainty") "Unknown")
                               :area (or (json:json-field props "areaDesc") "")
                               :onset (or (json:json-field props "onset") "")
                               :expires (or (json:json-field props "expires") "")
                               :description (or (json:json-field props "description") "")
                               :instruction (or (json:json-field props "instruction") "")
                               :sender (or (json:json-field props "senderName") "NWS")))))
        (stable-sort alerts #'> :key (lambda (a) (alert-severity-rank (alert-severity a))))))))

(defmethod backend-fetch-alerts ((b nws-backend) (loc weather-location))
  (when (eq (location-nws-eligible-p loc) nil)
    (return-from backend-fetch-alerts nil))
  (let ((lat (location-latitude loc))
        (lon (location-longitude loc)))
    (unless (or (%nws-json-reader b) (%us-bbox-p lat lon))
      (setf (location-nws-eligible-p loc) nil)
      (return-from backend-fetch-alerts nil))
    (let* ((url (format nil "~A/alerts/active?point=~,4F,~,4F" (%nws-base-url b) lat lon))
           (doc (%http-get-json url
                                :timeout (%nws-timeout b)
                                :headers '(("Accept" . "application/geo+json"))
                                :json-reader (%nws-json-reader b))))
      (setf (location-nws-eligible-p loc) t)
      (%parse-nws-alerts doc))))

;;; ---------------------------------------------------------------------------
;;; 4. Composite Production Backend (Open-Meteo Global + NWS US Alerts)
;;; ---------------------------------------------------------------------------

(defclass composite-weather-backend ()
  ((forecast-backend :initarg :forecast-backend :initform (make-open-meteo-backend)
                     :reader %comp-forecast-backend)
   (alerts-backend :initarg :alerts-backend :initform (make-nws-backend)
                   :reader %comp-alerts-backend))
  (:documentation "Default keyless backend combining Open-Meteo forecasts/AQI with NWS US alerts."))

(defun make-composite-weather-backend (&key (forecast-backend (make-open-meteo-backend))
                                            (alerts-backend (make-nws-backend)))
  "Construct a COMPOSITE-WEATHER-BACKEND pairing FORECAST-BACKEND and ALERTS-BACKEND."
  (make-instance 'composite-weather-backend
    :forecast-backend forecast-backend
    :alerts-backend alerts-backend))

(defmethod backend-name ((b composite-weather-backend))
  (format nil "~A + ~A"
          (backend-name (%comp-forecast-backend b))
          (backend-name (%comp-alerts-backend b))))

(defmethod backend-fetch-alerts ((b composite-weather-backend) (loc weather-location))
  (ignore-errors (backend-fetch-alerts (%comp-alerts-backend b) loc)))

(defmethod backend-fetch-forecast ((b composite-weather-backend) (loc weather-location))
  (let* ((report (backend-fetch-forecast (%comp-forecast-backend b) loc))
         (alerts (ignore-errors (backend-fetch-alerts (%comp-alerts-backend b) loc))))
    (make-weather-report
     :location (report-location report)
     :current (report-current report)
     :hourly (report-hourly report)
     :daily (report-daily report)
     :alerts alerts
     :fetched-at (report-fetched-at report)
     :backend-name (if alerts (backend-name b) (backend-name (%comp-forecast-backend b))))))

(defmethod backend-geocode ((b composite-weather-backend) query &key (limit 5))
  (backend-geocode (%comp-forecast-backend b) query :limit limit))

;;; ---------------------------------------------------------------------------
;;; 5. Deterministic Offline Mock Backend (Tests & Headless Captures)
;;; ---------------------------------------------------------------------------

(defclass mock-weather-backend ()
  ((scenario :initarg :scenario :initform :clear :accessor mock-backend-scenario
             :documentation "Active fixture scenario (:CLEAR, :RAIN, :SNOW, :SEVERE-WARNING, :SUBZERO, :ERROR).")
   (fetch-count :initform 0 :accessor %mock-fetch-count))
  (:documentation "Deterministic zero-network weather backend for offline development and tests."))

(defun make-mock-weather-backend (&key (scenario :clear))
  "Construct a deterministic MOCK-WEATHER-BACKEND set to SCENARIO."
  (make-instance 'mock-weather-backend :scenario scenario))

(setf (documentation 'mock-backend-scenario 'function)
      "Return or set the active fixture scenario keyword on a MOCK-WEATHER-BACKEND.")

(defmethod backend-name ((b mock-weather-backend))
  (declare (ignore b))
  "Mock Weather")

(defun %mock-hourly-curve (base-c amp-c precip-peak code)
  (loop for h from 0 below 24
        for phase = (* (/ (float h 1.0f0) 24.0f0) (* 2.0f0 #.(float pi 1.0f0)))
        for temp = (+ base-c (* amp-c (- (cos (- phase 2.2f0)))))
        for pprob = (max 0 (min 100 (round (* precip-peak (max 0.0f0 (sin (* (/ (float h 1.0f0) 24.0f0) #.(float pi 1.0f0))))))))
        collect (make-weather-hour
                 :iso-time (format nil "2026-12-20T~2,'0D:00" h)
                 :label (format nil "~2,'0D:00" h)
                 :temp-c temp
                 :precip-prob pprob
                 :precip-mm (if (>= pprob 50) 1.4f0 0.0f0)
                 :wmo-code (if (>= pprob 60) code 2)
                 :is-day-p (<= 7 h 17))))

(defun %mock-daily-rows (base-c codes)
  (let ((days '(("2026-12-20" "Today") ("2026-12-21" "Mon 21") ("2026-12-22" "Tue 22")
                ("2026-12-23" "Wed 23") ("2026-12-24" "Thu 24") ("2026-12-25" "Fri 25")
                ("2026-12-26" "Sat 26"))))
    (loop for (iso lbl) in days
          for i from 0
          for c = (nth (mod i (length codes)) codes)
          for hi = (+ base-c 3.5f0 (* (- (mod i 3) 1) 2.0f0))
          for lo = (- base-c 5.0f0 (* (mod i 2) 1.5f0))
          collect (make-weather-forecast-day
                   :iso-date iso
                   :label lbl
                   :wmo-code c
                   :temp-max-c hi
                   :temp-min-c lo
                   :precip-prob-max (case c ((61 63 80 95) 80) ((71 73) 70) (2 20) (otherwise 5))
                   :wind-max-kph (+ 14.0f0 (* i 2.5f0))
                   :uv-index-max (max 1.0f0 (- 6.0f0 (* i 0.4f0)))
                   :sunrise "07:11"
                   :sunset "16:15"))))

(defmethod backend-fetch-alerts ((b mock-weather-backend) (loc weather-location))
  (case (mock-backend-scenario b)
    (:severe-warning
     (list
      (make-weather-alert
       :id "urn:oid:mock-nws-severe-001"
       :event "Severe Thunderstorm Warning"
       :headline (format nil "Severe Thunderstorm Warning issued for ~A until 21:00 EST" (location-name loc))
       :severity :severe
       :urgency "Immediate"
       :certainty "Observed"
       :area (format nil "~A Metro; Eastern Suffolk" (location-name loc))
       :onset "2026-12-20T18:00:00-05:00"
       :expires "2026-12-20T21:00:00-05:00"
       :description "60 mph wind gusts and quarter-size hail moving northeast at 35 mph."
       :instruction "Move to an interior room on the lowest floor of a building."
       :sender "NWS Boston/Norton MA")
      (make-weather-alert
       :id "urn:oid:mock-nws-wind-002"
       :event "Wind Advisory"
       :headline (format nil "Wind Advisory in effect for ~A" (location-name loc))
       :severity :moderate
       :urgency "Expected"
       :certainty "Likely"
       :area (location-name loc)
       :onset "2026-12-20T16:00:00-05:00"
       :expires "2026-12-21T02:00:00-05:00"
       :description "Southwest winds 20 to 30 mph with gusts up to 45 mph expected."
       :instruction "Secure outdoor objects."
       :sender "NWS Boston/Norton MA")))
    (:snow
     (list
      (make-weather-alert
       :id "urn:oid:mock-nws-winter-001"
       :event "Winter Weather Advisory"
       :headline (format nil "Winter Weather Advisory for ~A — 3 to 5 inches snow" (location-name loc))
       :severity :moderate
       :urgency "Expected"
       :certainty "Likely"
       :area (location-name loc)
       :onset "2026-12-20T14:00:00-05:00"
       :expires "2026-12-21T06:00:00-05:00"
       :description "Steady snow developing this afternoon with slippery travel."
       :instruction "Slow down and use caution while traveling."
       :sender "NWS Mock Office")))
    (otherwise nil)))

(defmethod backend-fetch-forecast ((b mock-weather-backend) (loc weather-location))
  (incf (%mock-fetch-count b))
  (when (eq (mock-backend-scenario b) :error)
    (error "Mock network failure for ~A" (location-name loc)))
  (let* ((scen (mock-backend-scenario b))
         (loc-shift (* 0.25f0 (mod (round (abs (location-latitude loc))) 12)))
         (base-c (case scen
                   (:rain (+ 11.0f0 loc-shift))
                   (:snow -3.5f0)
                   (:subzero -14.0f0)
                   (:severe-warning (+ 23.0f0 loc-shift))
                   (otherwise (+ 18.0f0 loc-shift))))
         (code (case scen
                 (:rain 63)
                 (:snow 73)
                 (:subzero 0)
                 (:severe-warning 95)
                 (otherwise 2)))
         (aqi (case scen
                (:severe-warning 84)
                (:rain 22)
                (otherwise 34)))
         (precip-peak (case scen
                        (:rain 90)
                        (:severe-warning 85)
                        (:snow 75)
                        (otherwise 15)))
         (cur (make-weather-current
               :temp-c base-c
               :feels-like-c (- base-c (if (member scen '(:snow :subzero)) 4.5f0 0.8f0))
               :humidity (case scen (:rain 88) (:severe-warning 76) (:snow 82) (otherwise 52))
               :wind-kph (case scen (:severe-warning 42.0f0) (:snow 26.0f0) (otherwise 14.5f0))
               :wind-dir-deg (case scen (:severe-warning 225) (:snow 35) (otherwise 290))
               :pressure-hpa (case scen (:severe-warning 998.4f0) (:rain 1006.2f0) (otherwise 1018.6f0))
               :precip-mm (case scen (:rain 3.2f0) (:severe-warning 6.4f0) (:snow 1.8f0) (otherwise 0.0f0))
               :wmo-code code
               :is-day-p (not (eq scen :subzero))
               :us-aqi aqi
               :pm25 (case scen (:severe-warning 24.2f0) (otherwise 6.8f0))
               :observed-at "2026-12-20T12:00"))
         (daily-codes (case scen
                        (:rain '(63 80 3 2 0 2 61))
                        (:snow '(73 71 3 2 0 71 2))
                        (:subzero '(0 2 71 3 0 0 2))
                        (:severe-warning '(95 63 2 0 0 2 3))
                        (otherwise '(2 0 1 2 61 2 0)))))
    (make-weather-report
     :location loc
     :current cur
     :hourly (%mock-hourly-curve base-c 4.5f0 precip-peak code)
     :daily (%mock-daily-rows base-c daily-codes)
     :alerts (backend-fetch-alerts b loc)
     :fetched-at (get-universal-time)
     :backend-name (backend-name b))))

(defmethod backend-geocode ((b mock-weather-backend) query &key (limit 5))
  (declare (ignore b))
  (let ((q (string-downcase (string-trim '(#\Space #\Tab) (or query ""))))
        (catalog (list (make-weather-location "Boston" 42.3601 -71.0589 :timezone "America/New_York" :region "MA, US")
                       (make-weather-location "Seattle" 47.6062 -122.3321 :timezone "America/Los_Angeles" :region "WA, US")
                       (make-weather-location "Tokyo" 35.6762 139.6503 :timezone "Asia/Tokyo" :region "Tokyo, JP")
                       (make-weather-location "Reykjavik" 64.1466 -21.9426 :timezone "Atlantic/Reykjavik" :region "IS")
                       (make-weather-location "Chicago" 41.8781 -87.6298 :timezone "America/Chicago" :region "IL, US"))))
    (let ((matches (remove-if-not (lambda (loc)
                                    (or (zerop (length q))
                                        (search q (string-downcase (location-name loc)))
                                        (search q (string-downcase (location-region loc)))))
                                  catalog)))
      (subseq matches 0 (min limit (length matches))))))

(unless *weather-backend*
  (setf *weather-backend* (make-composite-weather-backend)))
