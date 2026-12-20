;;;; Generix Weather — Headless unit, protocol, popover, window, 0 B idle, and visual test suite.
;;;; Run from repo root:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;     sbcl --noinform --non-interactive --load tests/test-weather.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.weather-tests
  (:use #:cl #:generix.ui #:generix.theme #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.front-panel #:generix.test-helpers)
  (:local-nicknames (#:w #:generix.weather)
                    (#:bw #:generix.bar-widgets)
                    (#:ag #:generix.agentic)
                    (#:wb #:generix.workbench)
                    (#:notif #:generix.notifications)
                    (#:json #:generix.json)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.weather-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 10)))

(defun point-at (s x y)
  (hal-inject-pointer-motion (session-backend s) x y)
  (pump s 2))

(defun click (s x y &optional (which 272) (mods 0))
  (point-at s x y)
  (hal-inject-pointer-button (session-backend s) which 1 mods)
  (pump s 2)
  (hal-inject-pointer-button (session-backend s) which 0 mods)
  (pump s 3))

(defun find-node (root id)
  (if (equal id (ui-id root))
      root
      (loop for child in (ui-active-children root)
            thereis (find-node child id))))

(defun run-unit-tests ()
  ;; 1. Exported docstring audit
  (let ((missing (wb:audit-exported-docstrings '(:generix.weather))))
    (check (format nil "All exported :generix.weather symbols carry docstrings (missing: ~S)" missing)
      (null missing)))

  ;; 2. WMO, units, compass, AQI, severity
  (multiple-value-bind (short long icon) (w:wmo-code-info 95 :is-day-p t)
    (check "WMO 95 decodes to Thunderstorm / :storm"
      (and (string= short "T-Storm") (search "Thunderstorm" long) (eq icon :storm))))
  (multiple-value-bind (short long icon) (w:wmo-code-info 0 :is-day-p nil)
    (declare (ignore short long))
    (check "WMO 0 at night decodes to :clear-night" (eq icon :clear-night)))
  (check "Temperature formatting converts °C -> °F and °C accurately"
    (and (string= "32°F" (w:format-temp 0.0f0 :units :fahrenheit))
         (string= "0°C" (w:format-temp 0.0f0 :units :celsius))
         (string= "-14°C" (w:format-temp -14.0f0 :units :celsius))
         (string= "--" (w:format-temp nil :units :fahrenheit))))
  (check "Wind formatting and compass headings work"
    (and (string= "N" (w:wind-compass-label 0))
         (string= "W" (w:wind-compass-label 270))
         (search "mph" (w:format-wind 16.09f0 :dir-deg 270 :units :fahrenheit))
         (search "km/h" (w:format-wind 20.0f0 :dir-deg 90 :units :celsius))))
  (check "AQI categories and alert severity ranks behave properly"
    (and (eq :ok (nth-value 1 (w:aqi-category 30)))
         (eq :warn (nth-value 1 (w:aqi-category 85)))
         (eq :err (nth-value 1 (w:aqi-category 175)))
         (> (w:alert-severity-rank :extreme) (w:alert-severity-rank :severe)
            (w:alert-severity-rank :moderate) (w:alert-severity-rank :minor))))

  ;; 3. Open-Meteo & NWS JSON parsing with injected json-reader (0 network)
  (let* ((forecast-json
           (json:parse-json
            "{\"current\":{\"time\":\"2026-12-20T12:00\",\"temperature_2m\":15.2,\"apparent_temperature\":14.0,\"relative_humidity_2m\":60,\"precipitation\":0.4,\"weather_code\":61,\"wind_speed_10m\":18.5,\"wind_direction_10m\":215,\"surface_pressure\":1012.3,\"is_day\":1},\"hourly\":{\"time\":[\"2026-12-20T11:00\",\"2026-12-20T12:00\",\"2026-12-20T13:00\"],\"temperature_2m\":[14.0,15.2,16.1],\"precipitation_probability\":[20,65,80],\"precipitation\":[0.0,0.4,1.2],\"weather_code\":[3,61,63],\"is_day\":[1,1,1]},\"daily\":{\"time\":[\"2026-12-20\",\"2026-12-21\"],\"weather_code\":[61,0],\"temperature_2m_max\":[17.0,19.0],\"temperature_2m_min\":[9.0,10.5],\"precipitation_probability_max\":[80,5],\"wind_speed_10m_max\":[24.0,12.0],\"uv_index_max\":[3.2,5.5],\"sunrise\":[\"2026-12-20T07:10\",\"2026-12-21T07:11\"],\"sunset\":[\"2026-12-20T16:15\",\"2026-12-21T16:16\"]}}"))
         (aqi-json (json:parse-json "{\"current\":{\"us_aqi\":42,\"pm2_5\":8.4}}"))
         (geo-json (json:parse-json "{\"results\":[{\"name\":\"Portland\",\"latitude\":45.5231,\"longitude\":-122.6765,\"admin1\":\"Oregon\",\"country_code\":\"US\",\"timezone\":\"America/Los_Angeles\"}]}"))
         (nws-json (json:parse-json "{\"features\":[{\"id\":\"a1\",\"properties\":{\"id\":\"urn:oid:test-1\",\"event\":\"Flood Watch\",\"headline\":\"Flood Watch for ${test} County\",\"severity\":\"Severe\",\"urgency\":\"Expected\",\"certainty\":\"Likely\",\"areaDesc\":\"Multnomah\",\"onset\":\"2026-12-20T12:00:00Z\",\"expires\":\"2026-12-21T00:00:00Z\",\"description\":\"Heavy rain expected.\",\"instruction\":\"Turn around, don't drown.\",\"senderName\":\"NWS Portland OR\"}}]}"))
         (om (w:make-open-meteo-backend
              :json-reader (lambda (url)
                             (cond ((search "air-quality" url) aqi-json)
                                   ((search "geocoding" url) geo-json)
                                   (t forecast-json)))))
         (nws (w:make-nws-backend :json-reader (lambda (url) (declare (ignore url)) nws-json)))
         (comp (w:make-composite-weather-backend :forecast-backend om :alerts-backend nws))
         (loc (w:make-weather-location "Portland" 45.5231 -122.6765 :timezone "America/Los_Angeles"))
         (rep (w:backend-fetch-forecast comp loc))
         (geo (w:backend-geocode comp "Portland")))
    (check "Composite Open-Meteo + NWS backend parses current, AQI, hourly, daily, and alerts"
      (and (= (length (w:report-hourly rep)) 2)
           (= (length (w:report-daily rep)) 2)
           (= (length (w:report-alerts rep)) 1)
           (eql 42 (w:current-us-aqi (w:report-current rep)))
           (eq :severe (w:alert-severity (first (w:report-alerts rep))))
           (string= "07:10" (w:day-sunrise (first (w:report-daily rep))))
           (= (length geo) 1)
           (string= "Portland" (w:location-name (first geo)))))

    ;; 4. Explicit-only SilverBullet Daily Note clipping + Lua sanitization
    (uiop:with-temporary-file (:pathname marker :stream s)
      (close s)
      (delete-file marker)
      (let* ((tmp-dir (ensure-directories-exist
                       (merge-pathnames (format nil "weather-notes-~D/" (get-universal-time))
                                        (uiop:pathname-directory-pathname marker))))
             (w:*weather-daily-notes-dir* tmp-dir)
             (w:*weather-open-note-fn* (lambda (p r) (declare (ignore p r)) t))
             (d (make-calendar-date 2026 12 20))
             (expected (merge-pathnames "2026-12-20.md" tmp-dir)))
        (unwind-protect
             (progn
               (check "Refreshing weather does NOT mutate Daily Notes automatically"
                 (not (probe-file expected)))
               ;; Pre-populate a daily note with Agenda and Notes
               (with-open-file (out expected :direction :output :if-exists :supersede :external-format :utf-8)
                 (format out "---~%tags: daily~%---~%# 2026-12-20~%~%## Agenda~%- Standup~%~%## Notes~%- Keep me~%"))
               (multiple-value-bind (path ok) (w:clip-weather-to-daily-note :report rep :date d)
                 (let ((txt (uiop:read-file-string path :external-format :utf-8)))
                   (check "Explicit Daily Note clip appends ## Weather and sanitizes SilverBullet Lua sequence"
                     (and ok
                          (search "## Weather" txt)
                          (search "Portland" txt)
                          (search "Keep me" txt)
                          (not (search (concatenate 'string "$" "{") txt))
                          (search "$ {" txt)))))
               ;; Re-clipping updates ## Weather in place without duplicating it
               (w:clip-weather-to-daily-note :report rep :date d)
               (let* ((txt (uiop:read-file-string expected :external-format :utf-8))
                      (first-pos (search "## Weather" txt))
                      (second-pos (and first-pos (search "## Weather" txt :start2 (+ first-pos 10)))))
                 (check "Re-clipping updates ## Weather idempotently without duplicating sections"
                   (and first-pos (null second-pos) (search "Keep me" txt)))))
          (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t :if-does-not-exist :ignore))))))

  ;; 5. Locations, settings persistence, alert hooks, presentations, agentic serialization, Meta-Run
  (let* ((mock (w:make-mock-weather-backend :scenario :severe-warning))
         (w:*weather-backend* mock)
         (hook-alerts nil)
         (w:*weather-alert-hooks* (list (lambda (al rep) (declare (ignore rep)) (push (w:alert-id al) hook-alerts)))))
    (clrhash w::*weather-seen-alert-ids*)
    (notif:dismiss-notification :all)
    (w:weather-add-location (w:make-weather-location "Seattle" 47.6062 -122.3321 :timezone "America/Los_Angeles" :region "WA, US")
                            :activate t)
    (let ((rep (w:weather-refresh)))
      (check "Mock :severe-warning refresh fires alert hook and notification toast once per alert ID"
        (and (= (length (w:report-alerts rep)) 2)
             (= (length hook-alerts) 1)
             (notif:notifications-present-p)))
      ;; Second refresh must NOT duplicate alert hook
      (w:weather-refresh)
      (check "Duplicate alert IDs are deduplicated across refreshes"
        (= (length hook-alerts) 1))
      (notif:dismiss-notification :all)
      ;; Presentations & agentic serialization
      (let* ((pkt-rep (ag:serialize-for-agent rep))
             (pkt-day (ag:serialize-for-agent (first (w:report-daily rep))))
             (pkt-al (ag:serialize-for-agent (first (w:report-alerts rep))))
             (pkt-loc (ag:serialize-for-agent (w:report-location rep)))
             (meta (w:weather-meta-run-candidates)))
        (check "Presentations, serialize-for-agent, and zero-I/O Meta-Run candidates work"
          (and (eq 'w:weather-report (nth-value 0 (present-object rep)))
               (eq 'w:weather-forecast-day (nth-value 0 (present-object (first (w:report-daily rep)))))
               (eq 'w:weather-alert (nth-value 0 (present-object (first (w:report-alerts rep)))))
               (eq 'w:weather-location (nth-value 0 (present-object (w:report-location rep))))
               pkt-rep pkt-day pkt-al pkt-loc
               (find-if (lambda (item) (search "Weather Alert:" (generix.palette::palette-item-label item))) meta)
               (find-if (lambda (item) (search "Weather City: Seattle" (generix.palette::palette-item-label item))) meta)))))
    ;; Settings round-trip
    (uiop:with-temporary-file (:pathname cfg :type "lisp" :stream out)
      (close out)
      (w:weather-set-units :celsius)
      (generix.settings:export-user-config cfg)
      (w:weather-set-units :fahrenheit)
      (generix.settings:load-user-config cfg)
      (check "Weather settings round-trip cleanly through Settings Studio config export/load"
        (and (eq :celsius (w:weather-units))
             (find "Seattle" (w:weather-saved-locations) :key #'w:location-name :test #'string-equal)))
      (delete-file cfg))
    (w:weather-set-units :fahrenheit)))

(defun run-session-and-visual-tests ()
  (let* ((mock (w:make-mock-weather-backend :scenario :severe-warning))
         (w:*weather-backend* mock)
         (w:*weather-auto-poll-p* nil)
         (saved-chrome (setting-value :chrome-mode))
         (saved-theme (theme-name (active-theme))))
    (clrhash w::*weather-seen-alert-ids*)
    (w:weather-set-active-location "Boston" :fetch nil)
    (w:weather-refresh :fire-hooks nil)
    (notif:dismiss-notification :all)
    (let ((s (make-workspace-session :headless-p t :nested-p nil :width 1360 :height 800)))
      (unwind-protect
           (progn
             (setf (setting-value :chrome-mode) :front-panel+top-strip)
             (switch-theme :litho-stone)
             (pump s 6)
             (let* ((fp (session-front-panel s))
                    (eng (session-engine s))
                    (top-items (bw:list-bar-widgets :top-strip))
                    (w-widget (find :weather top-items :key #'bw:bar-widget-id))
                    (w-box (find w-widget generix.apps:*top-bar-hit-boxes*
                                 :key #'generix.canvas:presentation-box-object)))
               (check ":weather is mounted by default in the Top Strip and appears in Desktop Menu"
                 (and w-widget w-box
                      (dm:find-desktop-menu-item :weather)))
               ;; Click :weather in Top Strip to open the drop-down popover card
               (let ((cx (+ (generix.canvas:presentation-box-x w-box) 24))
                     (cy (+ (generix.canvas:presentation-box-y w-box) 10)))
                 (click s cx cy)
                 (pump s 4)
                 (let ((r (engine-subpanel-rect eng)))
                   (check "Clicking Top Strip :weather opens a drop-down popover below the Top Strip (296x242)"
                     (and (eq w-widget (front-panel-open-drawer fp))
                          (eq :top-strip (front-panel-drawer-anchor-zone fp))
                          (>= (aref r 1) 24.0f0)
                          (< (aref r 1) 40.0f0)
                          (= 296 (round (aref r 2)))
                          (= 242 (round (aref r 3))))))
                 ;; Visual capture 1: Top Strip + Open Popover Card (Chroma Lithograph)
                 (multiple-value-bind (bytes bw bh)
                     (backend-capture-rgba (session-backend s) (engine-output-id eng))
                   (check "Capture Chroma Lithograph Top Strip + Weather Popover PNG"
                     (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 32)))
                   (write-rgba-png "build/weather-popover-litho.png" bytes bw bh))
                 ;; Click [Full Forecast] inside the popover -> closes popover and opens full Weather window
                 (let* ((drawer-mount (find-if (lambda (m) (eq :drawer (generix.front-panel::mount-surface m)))
                                               (generix.front-panel::panel-mounts fp)))
                        (btn (and drawer-mount (find-node (generix.front-panel::mount-root drawer-mount) :pop-open-full))))
                   (check "Popover contains clickable [Full Forecast] button" (not (null btn)))
                   (let ((bx (+ (generix.front-panel::mount-x drawer-mount) (ui-x btn) (floor (ui-w btn) 2)))
                         (by (+ (generix.front-panel::mount-y drawer-mount) (ui-y btn) (floor (ui-h btn) 2))))
                     (click s bx by)
                     (pump s 6)
                     (check "Clicking [Full Forecast] closes popover and opens full Weather window"
                       (and (null (front-panel-open-drawer fp))
                            w::*weather-window*
                            (native-window-live-p w::*weather-window*)))))))
             ;; Visual capture 2: Full Weather Window (Chroma Lithograph, severe warning + 24h sparkline + 7-day)
             (let* ((win w::*weather-window*)
                    (eng (session-engine s))
                    (app (native-window-app win)))
               (engine-set-floating eng (surface-entry-id (window-entry win)) t
                                    :x 120 :y 60 :width 1040 :height 620)
               (pump s 6)
               (multiple-value-bind (bytes bw bh)
                   (backend-capture-rgba (session-backend s) (engine-output-id eng))
                 (check "Capture Chroma Lithograph full Weather Window PNG"
                   (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 64)))
                 (write-rgba-png "build/weather-window-litho.png" bytes bw bh))
               ;; Switch to Motif theme + subzero scenario (tests negative-temperature sparkline + light/Motif contrast)
               (setf (w:mock-backend-scenario mock) :subzero)
               (w:weather-refresh :fire-hooks nil)
               (switch-theme :motif-broica)
               (pump s 6)
               (multiple-value-bind (bytes bw bh)
                   (backend-capture-rgba (session-backend s) (engine-output-id eng))
                 (check "Capture CDE Motif full Weather Window (subzero negative sparkline) PNG"
                   (and bytes (= bw 1360) (= bh 800) (> (distinct-octet-count bytes) 64)))
                 (write-rgba-png "build/weather-window-motif.png" bytes bw bh))
               ;; Inspect object integration
               (w::%inspect-weather-selection app)
               (pump s 3)
               (check "Inspect button populates Object Inspector with WEATHER-FORECAST-DAY"
                 (typep (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))
                        'w:weather-forecast-day))
               ;; Strict 0 B steady-state idle gate (4,096 session steps)
               (notif:dismiss-notification :all)
               (setf (w:mock-backend-scenario mock) :clear)
               (w:weather-refresh :fire-hooks nil)
               (pump s 12)
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed))
                     (frames (engine-frame-count eng)))
                 (dotimes (i 4096)
                   (session-step s :timeout-ms 0))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before))
                       (commits (- (engine-frame-count eng) frames)))
                   (check (format nil "0 B steady-state idle gate (4096 steps: ~D B, ~D commits)" bytes commits)
                     (and (zerop bytes) (zerop commits)))))))
        (setf (setting-value :chrome-mode) saved-chrome)
        (switch-theme saved-theme)
        (ignore-errors (destroy-desktop-session s))))))

(defun main ()
  (run-unit-tests)
  (run-session-and-visual-tests)
  (finish-checks "Generix Weather test suite"))

(main)
