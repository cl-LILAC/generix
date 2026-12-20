;;;; Generix Weather — Package, domain models, WMO codes, settings, and CLOS backend protocol.
(defpackage #:generix.weather
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme #:generix.ui)
  (:local-nicknames (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:bw #:generix.bar-widgets)
                    (#:fp #:generix.front-panel)
                    (#:notif #:generix.notifications)
                    (#:agent #:generix.agentic)
                    (#:win #:generix.windows)
                    (#:sess #:generix.session))
  (:export
   ;; Protocol & backends
   #:weather-backend-protocol
   #:backend-name
   #:backend-fetch-forecast
   #:backend-fetch-alerts
   #:backend-geocode
   #:open-meteo-backend
   #:nws-backend
   #:composite-weather-backend
   #:mock-weather-backend
   #:make-open-meteo-backend
   #:make-nws-backend
   #:make-composite-weather-backend
   #:make-mock-weather-backend
   #:mock-backend-scenario
   #:*weather-backend*
   #:*weather-user-agent*
   ;; Domain models & constructors
   #:weather-location
   #:make-weather-location
   #:location-name
   #:location-latitude
   #:location-longitude
   #:location-timezone
   #:location-region
   #:location-nws-eligible-p
   #:weather-current
   #:make-weather-current
   #:current-temp-c
   #:current-feels-like-c
   #:current-humidity
   #:current-wind-kph
   #:current-wind-dir-deg
   #:current-pressure-hpa
   #:current-precip-mm
   #:current-wmo-code
   #:current-is-day-p
   #:current-us-aqi
   #:current-pm25
   #:current-observed-at
   #:weather-hour
   #:make-weather-hour
   #:hour-iso-time
   #:hour-label
   #:hour-temp-c
   #:hour-precip-prob
   #:hour-precip-mm
   #:hour-wmo-code
   #:hour-is-day-p
   #:weather-forecast-day
   #:make-weather-forecast-day
   #:day-iso-date
   #:day-label
   #:day-wmo-code
   #:day-temp-max-c
   #:day-temp-min-c
   #:day-precip-prob-max
   #:day-wind-max-kph
   #:day-uv-index-max
   #:day-sunrise
   #:day-sunset
   #:weather-alert
   #:make-weather-alert
   #:alert-id
   #:alert-event
   #:alert-headline
   #:alert-severity
   #:alert-urgency
   #:alert-certainty
   #:alert-area
   #:alert-onset
   #:alert-expires
   #:alert-description
   #:alert-instruction
   #:alert-sender
   #:weather-report
   #:make-weather-report
   #:report-location
   #:report-current
   #:report-hourly
   #:report-daily
   #:report-alerts
   #:report-fetched-at
   #:report-backend-name
   #:report-error-message
   ;; Formatting & WMO helpers
   #:wmo-code-info
   #:c-to-f
   #:kph-to-mph
   #:format-temp
   #:format-wind
   #:wind-compass-label
   #:aqi-category
   #:alert-severity-rank
   #:alert-severity-role
   ;; State, hooks, polling, & Daily Note clipping
   #:*weather-auto-poll-p*
   #:*weather-update-hooks*
   #:*weather-alert-hooks*
   #:*weather-alert-min-severity*
   #:*weather-daily-notes-dir*
   #:*weather-open-note-fn*
   #:weather-saved-locations
   #:weather-active-location
   #:weather-set-active-location
   #:weather-cycle-location
   #:weather-add-location
   #:weather-remove-location
   #:weather-current-report
   #:weather-units
   #:weather-set-units
   #:weather-refresh
   #:weather-refresh-async
   #:weather-poll
   #:weather-format-daily-note-section
   #:clip-weather-to-daily-note
   ;; Bar widget, popover, window, & commands
   #:weather-bar-widget
   #:weather-popover-node
   #:paint-weather-glyph
   #:weather-app
   #:weather-meta-run-candidates
   #:weather
   #:open-weather
   #:toggle-weather
   #:refresh-weather
   #:switch-weather-location
   #:clip-weather-to-note))

(in-package #:generix.weather)

;;; ---------------------------------------------------------------------------
;;; 1. Settings (Self-Evaluating Vectors for Clean config.lisp Round-Tripping)
;;; ---------------------------------------------------------------------------

(define-setting :weather-units (member :fahrenheit :celsius) :fahrenheit
  "Temperature and wind unit system for Generix Weather (:FAHRENHEIT or :CELSIUS).")

(define-setting :weather-locations (or list simple-vector)
  #(#("Boston" 42.3601 -71.0589 "America/New_York"))
  "Saved weather locations as a vector of #(NAME LATITUDE LONGITUDE TIMEZONE) entries.")

(define-setting :weather-active-location (or null string) nil
  "Name of the active saved weather location, or NIL to use the first saved location.")

(define-setting :weather-refresh-minutes (integer 5 180) 15
  "Background polling interval in minutes for the Generix Weather widget.")

(define-setting :weather-alert-toasts-p boolean t
  "When T, emit a desktop notification toast when a new severe NWS weather alert arrives.")

;;; ---------------------------------------------------------------------------
;;; 2. Domain Model CLOS Classes & Typed Presentations
;;; ---------------------------------------------------------------------------

(defclass weather-location ()
  ((name :initarg :name :initform "Unknown" :reader location-name
         :documentation "Human-readable display name of the weather location.")
   (latitude :initarg :latitude :initform 0.0d0 :reader location-latitude
             :documentation "Latitude in decimal degrees north.")
   (longitude :initarg :longitude :initform 0.0d0 :reader location-longitude
              :documentation "Longitude in decimal degrees east.")
   (timezone :initarg :timezone :initform "auto" :reader location-timezone
             :documentation "IANA timezone name or \"auto\".")
   (region :initarg :region :initform "" :reader location-region
           :documentation "Optional state, province, or country descriptor.")
   (nws-eligible-p :initarg :nws-eligible-p :initform :unknown :accessor location-nws-eligible-p
                   :documentation "Cached NWS coverage flag (:UNKNOWN, T, or NIL)."))
  (:documentation "A geographic location tracked by Generix Weather."))

(defun make-weather-location (name latitude longitude &key (timezone "auto") (region "") (nws-eligible-p :unknown))
  "Construct a WEATHER-LOCATION with NAME, LATITUDE, and LONGITUDE."
  (make-instance 'weather-location
    :name (if (and (stringp name) (plusp (length name))) name "Location")
    :latitude (float latitude 1.0d0)
    :longitude (float longitude 1.0d0)
    :timezone (or timezone "auto")
    :region (or region "")
    :nws-eligible-p nws-eligible-p))

(defclass weather-current ()
  ((temp-c :initarg :temp-c :initform nil :reader current-temp-c
           :documentation "Current air temperature in degrees Celsius.")
   (feels-like-c :initarg :feels-like-c :initform nil :reader current-feels-like-c
                 :documentation "Apparent (feels-like) temperature in degrees Celsius.")
   (humidity :initarg :humidity :initform nil :reader current-humidity
             :documentation "Relative humidity percentage (0..100).")
   (wind-kph :initarg :wind-kph :initform nil :reader current-wind-kph
             :documentation "Sustained 10 m wind speed in km/h.")
   (wind-dir-deg :initarg :wind-dir-deg :initform nil :reader current-wind-dir-deg
                 :documentation "Meteorological wind direction in degrees (0..360).")
   (pressure-hpa :initarg :pressure-hpa :initform nil :reader current-pressure-hpa
                 :documentation "Surface barometric pressure in hPa.")
   (precip-mm :initarg :precip-mm :initform 0.0f0 :reader current-precip-mm
              :documentation "Current precipitation rate in mm.")
   (wmo-code :initarg :wmo-code :initform 0 :reader current-wmo-code
             :documentation "WMO weather interpretation code (0..99).")
   (is-day-p :initarg :is-day-p :initform t :reader current-is-day-p
             :documentation "True during local daylight hours.")
   (us-aqi :initarg :us-aqi :initform nil :reader current-us-aqi
           :documentation "US EPA Air Quality Index (0..500), or NIL when unavailable.")
   (pm25 :initarg :pm25 :initform nil :reader current-pm25
         :documentation "Fine particulate matter PM2.5 in ug/m^3, or NIL.")
   (observed-at :initarg :observed-at :initform "" :reader current-observed-at
                :documentation "ISO-8601 observation timestamp string."))
  (:documentation "Current meteorological conditions snapshot for a location."))

(defun make-weather-current (&rest initargs)
  "Construct a WEATHER-CURRENT snapshot from keyword INITARGS."
  (apply #'make-instance 'weather-current initargs))

(defclass weather-hour ()
  ((iso-time :initarg :iso-time :initform "" :reader hour-iso-time
             :documentation "ISO-8601 hourly timestamp.")
   (label :initarg :label :initform "" :reader hour-label
          :documentation "Compact HH:00 display label.")
   (temp-c :initarg :temp-c :initform 0.0f0 :reader hour-temp-c
           :documentation "Hourly temperature in degrees Celsius.")
   (precip-prob :initarg :precip-prob :initform 0 :reader hour-precip-prob
                :documentation "Hourly precipitation probability percentage (0..100).")
   (precip-mm :initarg :precip-mm :initform 0.0f0 :reader hour-precip-mm
              :documentation "Hourly precipitation volume in mm.")
   (wmo-code :initarg :wmo-code :initform 0 :reader hour-wmo-code
             :documentation "Hourly WMO weather interpretation code.")
   (is-day-p :initarg :is-day-p :initform t :reader hour-is-day-p
             :documentation "True when this hour is in daylight."))
  (:documentation "One hourly forecast step."))

(defun make-weather-hour (&rest initargs)
  "Construct a WEATHER-HOUR forecast entry from keyword INITARGS."
  (apply #'make-instance 'weather-hour initargs))

(defclass weather-forecast-day ()
  ((iso-date :initarg :iso-date :initform "" :reader day-iso-date
             :documentation "ISO YYYY-MM-DD date string.")
   (label :initarg :label :initform "" :reader day-label
          :documentation "Short weekday/date display label.")
   (wmo-code :initarg :wmo-code :initform 0 :reader day-wmo-code
             :documentation "Dominant daily WMO weather code.")
   (temp-max-c :initarg :temp-max-c :initform 0.0f0 :reader day-temp-max-c
               :documentation "Forecast daily maximum temperature in degrees Celsius.")
   (temp-min-c :initarg :temp-min-c :initform 0.0f0 :reader day-temp-min-c
               :documentation "Forecast daily minimum temperature in degrees Celsius.")
   (precip-prob-max :initarg :precip-prob-max :initform 0 :reader day-precip-prob-max
                    :documentation "Maximum precipitation probability percentage (0..100).")
   (wind-max-kph :initarg :wind-max-kph :initform 0.0f0 :reader day-wind-max-kph
                 :documentation "Maximum sustained wind speed in km/h.")
   (uv-index-max :initarg :uv-index-max :initform 0.0f0 :reader day-uv-index-max
                 :documentation "Peak daily UV index.")
   (sunrise :initarg :sunrise :initform "" :reader day-sunrise
            :documentation "Sunrise timestamp or HH:MM string.")
   (sunset :initarg :sunset :initform "" :reader day-sunset
           :documentation "Sunset timestamp or HH:MM string."))
  (:documentation "One day in the 7-day forecast."))

(defun make-weather-forecast-day (&rest initargs)
  "Construct a WEATHER-FORECAST-DAY from keyword INITARGS."
  (apply #'make-instance 'weather-forecast-day initargs))

(defclass weather-alert ()
  ((id :initarg :id :initform "" :reader alert-id
       :documentation "Unique alert identifier (e.g. NWS urn:oid).")
   (event :initarg :event :initform "Weather Advisory" :reader alert-event
          :documentation "Alert event category, such as Severe Thunderstorm Warning.")
   (headline :initarg :headline :initform "" :reader alert-headline
             :documentation "Concise alert headline.")
   (severity :initarg :severity :initform :unknown :reader alert-severity
             :documentation "Normalized severity keyword (:EXTREME, :SEVERE, :MODERATE, :MINOR, :UNKNOWN).")
   (urgency :initarg :urgency :initform "Unknown" :reader alert-urgency
            :documentation "CAP urgency string (Immediate, Expected, Future, Unknown).")
   (certainty :initarg :certainty :initform "Unknown" :reader alert-certainty
              :documentation "CAP certainty string (Observed, Likely, Possible, Unknown).")
   (area :initarg :area :initform "" :reader alert-area
         :documentation "Affected geographic area description.")
   (onset :initarg :onset :initform "" :reader alert-onset
          :documentation "Alert onset ISO timestamp.")
   (expires :initarg :expires :initform "" :reader alert-expires
            :documentation "Alert expiration ISO timestamp.")
   (description :initarg :description :initform "" :reader alert-description
                :documentation "Full alert description text.")
   (instruction :initarg :instruction :initform "" :reader alert-instruction
                :documentation "Safety or protective instruction text.")
   (sender :initarg :sender :initform "" :reader alert-sender
           :documentation "Issuing agency or NWS office name."))
  (:documentation "Active weather alert (e.g. NWS CAP GeoJSON alert)."))

(defun make-weather-alert (&rest initargs)
  "Construct a WEATHER-ALERT from keyword INITARGS."
  (apply #'make-instance 'weather-alert initargs))

(defclass weather-report ()
  ((location :initarg :location :initform nil :reader report-location
             :documentation "The WEATHER-LOCATION this report describes.")
   (current :initarg :current :initform nil :reader report-current
            :documentation "The WEATHER-CURRENT observation snapshot.")
   (hourly :initarg :hourly :initform nil :reader report-hourly
           :documentation "List of upcoming WEATHER-HOUR entries (typically 24 hours).")
   (daily :initarg :daily :initform nil :reader report-daily
          :documentation "List of WEATHER-FORECAST-DAY entries (typically 7 days).")
   (alerts :initarg :alerts :initform nil :reader report-alerts
           :documentation "List of active WEATHER-ALERT objects sorted by severity.")
   (fetched-at :initarg :fetched-at :initform (get-universal-time) :reader report-fetched-at
               :documentation "Common Lisp universal-time when this report was fetched.")
   (backend-name :initarg :backend-name :initform "unknown" :reader report-backend-name
                 :documentation "Name of the backend that produced this report.")
   (error-message :initarg :error-message :initform nil :reader report-error-message
                  :documentation "Non-NIL error message when the last fetch failed."))
  (:documentation "Complete weather snapshot combining current conditions, hourly/daily forecast, and alerts."))

(defun make-weather-report (&rest initargs)
  "Construct a WEATHER-REPORT from keyword INITARGS."
  (apply #'make-instance 'weather-report initargs))

;; Attach function docstrings to all exported CLOS slot readers/accessors for audit-exported-docstrings.
(dolist (pair
         '((location-name "Return the display name of a WEATHER-LOCATION.")
           (location-latitude "Return the decimal latitude of a WEATHER-LOCATION.")
           (location-longitude "Return the decimal longitude of a WEATHER-LOCATION.")
           (location-timezone "Return the IANA timezone string of a WEATHER-LOCATION.")
           (location-region "Return the optional region/country label of a WEATHER-LOCATION.")
           (location-nws-eligible-p "Return or set the cached NWS US-coverage flag of a WEATHER-LOCATION.")
           (current-temp-c "Return the current air temperature in degrees Celsius.")
           (current-feels-like-c "Return the apparent temperature in degrees Celsius.")
           (current-humidity "Return the relative humidity percentage (0..100).")
           (current-wind-kph "Return the sustained wind speed in km/h.")
           (current-wind-dir-deg "Return the meteorological wind direction in degrees.")
           (current-pressure-hpa "Return the surface barometric pressure in hPa.")
           (current-precip-mm "Return the current precipitation amount in mm.")
           (current-wmo-code "Return the WMO weather interpretation code for current conditions.")
           (current-is-day-p "Return true when the current observation is in daylight.")
           (current-us-aqi "Return the US EPA Air Quality Index, or NIL.")
           (current-pm25 "Return the PM2.5 concentration in ug/m^3, or NIL.")
           (current-observed-at "Return the ISO-8601 observation timestamp.")
           (hour-iso-time "Return the ISO-8601 timestamp for a WEATHER-HOUR.")
           (hour-label "Return the compact HH:MM display label for a WEATHER-HOUR.")
           (hour-temp-c "Return the hourly temperature in degrees Celsius.")
           (hour-precip-prob "Return the hourly precipitation probability percentage (0..100).")
           (hour-precip-mm "Return the hourly precipitation volume in mm.")
           (hour-wmo-code "Return the hourly WMO weather code.")
           (hour-is-day-p "Return true when the hourly forecast step is in daylight.")
           (day-iso-date "Return the ISO YYYY-MM-DD date string for a WEATHER-FORECAST-DAY.")
           (day-label "Return the short weekday/date display label for a WEATHER-FORECAST-DAY.")
           (day-wmo-code "Return the dominant daily WMO weather code.")
           (day-temp-max-c "Return the daily high temperature in degrees Celsius.")
           (day-temp-min-c "Return the daily low temperature in degrees Celsius.")
           (day-precip-prob-max "Return the maximum daily precipitation probability percentage.")
           (day-wind-max-kph "Return the maximum daily wind speed in km/h.")
           (day-uv-index-max "Return the peak daily UV index.")
           (day-sunrise "Return the daily sunrise HH:MM string.")
           (day-sunset "Return the daily sunset HH:MM string.")
           (alert-id "Return the unique identifier of a WEATHER-ALERT.")
           (alert-event "Return the event category string of a WEATHER-ALERT.")
           (alert-headline "Return the concise headline of a WEATHER-ALERT.")
           (alert-severity "Return the normalized severity keyword of a WEATHER-ALERT.")
           (alert-urgency "Return the CAP urgency string of a WEATHER-ALERT.")
           (alert-certainty "Return the CAP certainty string of a WEATHER-ALERT.")
           (alert-area "Return the affected area description of a WEATHER-ALERT.")
           (alert-onset "Return the onset timestamp string of a WEATHER-ALERT.")
           (alert-expires "Return the expiration timestamp string of a WEATHER-ALERT.")
           (alert-description "Return the full text description of a WEATHER-ALERT.")
           (alert-instruction "Return the protective instruction text of a WEATHER-ALERT.")
           (alert-sender "Return the issuing NWS office or agency name of a WEATHER-ALERT.")
           (report-location "Return the WEATHER-LOCATION described by a WEATHER-REPORT.")
           (report-current "Return the WEATHER-CURRENT snapshot of a WEATHER-REPORT.")
           (report-hourly "Return the list of WEATHER-HOUR entries in a WEATHER-REPORT.")
           (report-daily "Return the list of WEATHER-FORECAST-DAY entries in a WEATHER-REPORT.")
           (report-alerts "Return the severity-sorted list of active WEATHER-ALERT objects.")
           (report-fetched-at "Return the universal-time when a WEATHER-REPORT was fetched.")
           (report-backend-name "Return the backend name string that produced a WEATHER-REPORT.")
           (report-error-message "Return the error message string if a WEATHER-REPORT failed, or NIL.")))
  (setf (documentation (first pair) 'function) (second pair)))

;;; Typed Presentations

(define-presentation-type weather-location (presentation-object)
  "A saved or geocoded geographic weather location.")

(define-presentation-type weather-report (presentation-object)
  "A complete weather report snapshot with current conditions, forecast, and alerts.")

(define-presentation-type weather-forecast-day (presentation-object)
  "A single day entry from a 7-day weather forecast.")

(define-presentation-type weather-alert (presentation-object)
  "An active severe or advisory weather alert.")

;;; ---------------------------------------------------------------------------
;;; 3. Backend Protocol
;;; ---------------------------------------------------------------------------

(define-protocol weather-backend-protocol
  "Pluggable keyless weather, alert, and geocoding provider contract."
  (:generic backend-name (backend)
   "Return a short human-readable string identifying BACKEND.")
  (:generic backend-fetch-forecast (backend location)
   "Fetch and return a WEATHER-REPORT (current + hourly + 7-day + optional AQI) for LOCATION.")
  (:generic backend-fetch-alerts (backend location)
   "Fetch and return a list of active WEATHER-ALERT objects for LOCATION (or NIL).")
  (:generic backend-geocode (backend query &key limit)
   "Resolve city/region QUERY into up to LIMIT candidate WEATHER-LOCATION objects."))

(defvar *weather-user-agent* "Generix-Weather/0.1 (cl-LILAC/generix)"
  "HTTP User-Agent sent to NWS api.weather.gov and Open-Meteo endpoints.")

(defvar *weather-backend* nil
  "Active WEATHER-BACKEND-PROTOCOL implementation used by Generix Weather.")

;;; ---------------------------------------------------------------------------
;;; 4. WMO Codes, Unit Conversion & Severity Helpers
;;; ---------------------------------------------------------------------------

(defun wmo-code-info (code &key (is-day-p t))
  "Decode WMO weather code CODE into (VALUES SHORT-LABEL LONG-LABEL ICON-KIND).
ICON-KIND is one of :CLEAR-DAY, :CLEAR-NIGHT, :PARTLY-CLOUDY, :CLOUDY, :FOG,
:DRIZZLE, :RAIN, :SNOW, or :STORM."
  (let ((c (if (integerp code) code 0)))
    (case c
      (0  (values "Clear"     (if is-day-p "Clear sky" "Clear night")
                  (if is-day-p :clear-day :clear-night)))
      (1  (values "Mstly Clr" "Mainly clear"
                  (if is-day-p :clear-day :clear-night)))
      (2  (values "Ptly Cldy" "Partly cloudy" :partly-cloudy))
      (3  (values "Overcast"  "Overcast"      :cloudy))
      ((45 48)
       (values "Fog" (if (= c 48) "Rime fog" "Fog") :fog))
      ((51 53 55)
       (values "Drizzle"
               (case c (51 "Light drizzle") (53 "Moderate drizzle") (t "Dense drizzle"))
               :drizzle))
      ((56 57)
       (values "Frz Drzl" "Freezing drizzle" :drizzle))
      ((61 63 65)
       (values "Rain"
               (case c (61 "Light rain") (63 "Moderate rain") (t "Heavy rain"))
               :rain))
      ((66 67)
       (values "Frz Rain" "Freezing rain" :rain))
      ((71 73 75 77)
       (values "Snow"
               (case c (71 "Light snow") (73 "Moderate snow") (75 "Heavy snow") (t "Snow grains"))
               :snow))
      ((80 81 82)
       (values "Showers"
               (case c (80 "Light showers") (81 "Rain showers") (t "Heavy showers"))
               :rain))
      ((85 86)
       (values "Snow Shwr" "Snow showers" :snow))
      ((95 96 99)
       (values "T-Storm"
               (if (= c 95) "Thunderstorm" "Severe thunderstorm w/ hail")
               :storm))
      (otherwise
       (values "Cloudy" "Cloudy" :cloudy)))))

(defun c-to-f (celsius)
  "Convert temperature CELSIUS to degrees Fahrenheit (single-float)."
  (+ (* (float celsius 1.0f0) 1.8f0) 32.0f0))

(defun kph-to-mph (kph)
  "Convert speed KPH (km/h) to miles per hour (single-float)."
  (* (float kph 1.0f0) 0.6213712f0))

(defun format-temp (temp-c &key (units (setting-value :weather-units)) (unit-suffix-p t))
  "Format TEMP-C (in Celsius) in UNITS (:FAHRENHEIT or :CELSIUS), returning \"--\" when NIL."
  (if (null temp-c)
      "--"
      (let ((val (round (if (eq units :celsius)
                            (float temp-c 1.0f0)
                            (c-to-f temp-c)))))
        (if unit-suffix-p
            (format nil "~D°~A" val (if (eq units :celsius) "C" "F"))
            (format nil "~D°" val)))))

(defun wind-compass-label (degrees)
  "Convert meteorological wind DEGREES (0..360) into an 8-point compass string."
  (if (null degrees)
      ""
      (let* ((dirs #("N" "NE" "E" "SE" "S" "SW" "W" "NW"))
             (idx (mod (round (float degrees 1.0f0) 45.0f0) 8)))
        (svref dirs idx))))

(defun format-wind (kph &key dir-deg (units (setting-value :weather-units)))
  "Format wind speed KPH and optional direction DIR-DEG according to UNITS."
  (if (null kph)
      "--"
      (let* ((speed (round (if (eq units :celsius)
                               (float kph 1.0f0)
                               (kph-to-mph kph))))
             (u (if (eq units :celsius) "km/h" "mph"))
             (compass (wind-compass-label dir-deg)))
        (if (plusp (length compass))
            (format nil "~D ~A ~A" speed u compass)
            (format nil "~D ~A" speed u)))))

(defun aqi-category (us-aqi)
  "Return (VALUES LABEL COLOR-ROLE) for numeric US-AQI, or (VALUES \"N/A\" :MUTED)."
  (cond
    ((null us-aqi) (values "N/A" :muted))
    ((<= us-aqi 50)  (values "Good" :ok))
    ((<= us-aqi 100) (values "Moderate" :warn))
    ((<= us-aqi 150) (values "USG" :warn))
    ((<= us-aqi 200) (values "Unhealthy" :err))
    ((<= us-aqi 300) (values "Very Unhealthy" :err))
    (t               (values "Hazardous" :err))))

(defun alert-severity-rank (severity)
  "Return numeric sort rank for alert SEVERITY (higher = more severe)."
  (case severity
    (:extreme 4)
    (:severe 3)
    (:moderate 2)
    (:minor 1)
    (otherwise 0)))

(defun alert-severity-role (severity)
  "Return semantic theme color role (:ERR, :WARN, or :ACCENT) for alert SEVERITY."
  (case severity
    ((:extreme :severe) :err)
    ((:moderate :minor) :warn)
    (otherwise :accent)))
