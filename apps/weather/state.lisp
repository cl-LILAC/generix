;;;; Generix Weather — Zero-cons async state engine, location management, alert hooks,
;;;; and explicit-only SilverBullet Daily Notes clipping.

(in-package #:generix.weather)

;;; ---------------------------------------------------------------------------
;;; 1. Global Live Weather State & Hooks
;;; ---------------------------------------------------------------------------

(defvar *weather-auto-poll-p* nil
  "When T, allow background polling even when *AUTO-SAVE-CONFIG-P* is NIL (for tests).")

(defvar *weather-update-hooks* nil
  "List of 1-arg functions (REPORT) invoked when a fresh WEATHER-REPORT is installed.")

(defvar *weather-alert-hooks* nil
  "List of 2-arg functions (ALERT REPORT) invoked when a newly seen alert meets *WEATHER-ALERT-MIN-SEVERITY*.")

(defvar *weather-alert-min-severity* :severe
  "Minimum alert severity (:EXTREME, :SEVERE, :MODERATE, :MINOR) that fires alert hooks/toasts.")

(defvar *weather-channel* (async:make-async-channel)
  "Lock-free FIFO mailbox delivering async weather fetch results to the UI thread.")

(defvar *weather-in-flight* nil)
(defvar *weather-fetch-seq* 0)
(defvar *weather-next-poll-ms* -1)
(defvar *weather-report* nil)
(defvar *weather-reports-by-name* (make-hash-table :test #'equalp))
(defvar *weather-status-message* "Awaiting forecast")
(defvar *weather-seen-alert-ids* (make-hash-table :test #'equal))
(defvar *weather-state-generation* 0)
(defvar *weather-listeners* nil
  "Callbacks (0-arg) notified whenever weather state or cached display strings change.")

;;; Cached zero-allocation display strings for the Bar Widget & Popover
(defvar *cached-temp-str* "--")
(defvar *cached-temp-short* "--")
(defvar *cached-cond-str* "Weather")
(defvar *cached-loc-str* "Boston")
(defvar *cached-hilo-str* "-- / --")
(defvar *cached-alert-str* "")
(defvar *cached-icon-kind* :partly-cloudy)
(defvar *cached-alert-severity* nil)
(defvar *cached-alert-count* 0)
(defvar *cached-severe-blink-p* nil)
(defvar *cached-blink-lit* t)
(defvar *cached-next-blink-ms* 0)

;;; ---------------------------------------------------------------------------
;;; 2. Saved Locations & Units Settings Helpers
;;; ---------------------------------------------------------------------------

(defun %spec-to-location (spec)
  (cond
    ((typep spec 'weather-location) spec)
    ((and (vectorp spec) (>= (length spec) 3))
     (make-weather-location (aref spec 0) (aref spec 1) (aref spec 2)
                            :timezone (if (> (length spec) 3) (aref spec 3) "auto")
                            :region (if (> (length spec) 4) (aref spec 4) "")))
    ((and (consp spec) (>= (length spec) 3))
     (make-weather-location (first spec) (second spec) (third spec)
                            :timezone (or (fourth spec) "auto")
                            :region (or (fifth spec) "")))
    (t nil)))

(defun %location-to-spec (loc)
  (vector (location-name loc)
          (location-latitude loc)
          (location-longitude loc)
          (location-timezone loc)
          (location-region loc)))

(defun weather-saved-locations ()
  "Return the list of configured WEATHER-LOCATION objects."
  (let* ((raw (setting-value :weather-locations))
         (locs (when (or (listp raw) (vectorp raw))
                 (remove nil (map 'list #'%spec-to-location raw)))))
    (or locs (list (make-weather-location "Boston" 42.3601 -71.0589 :timezone "America/New_York" :region "MA, US")))))

(defun weather-active-location ()
  "Return the currently active WEATHER-LOCATION."
  (let* ((locs (weather-saved-locations))
         (wanted (setting-value :weather-active-location)))
    (or (and (stringp wanted)
             (find wanted locs :key #'location-name :test #'string-equal))
        (first locs))))

(defun weather-units ()
  "Return the active unit system keyword (:FAHRENHEIT or :CELSIUS)."
  (or (setting-value :weather-units) :fahrenheit))

(defun weather-current-report ()
  "Return the most recently cached WEATHER-REPORT for the active location, or NIL."
  *weather-report*)

(defun %rebuild-cached-strings ()
  "Pre-format all strings used in bar widget & popover painting (never called during steady render)."
  (let* ((loc (weather-active-location))
         (rep *weather-report*)
         (cur (and rep (report-current rep)))
         (days (and rep (report-daily rep)))
         (today (first days))
         (alerts (and rep (report-alerts rep)))
         (units (weather-units)))
    (setf *cached-loc-str* (if loc (location-name loc) "Weather"))
    (if cur
        (multiple-value-bind (short-lbl long-lbl icon-kind)
            (wmo-code-info (current-wmo-code cur) :is-day-p (current-is-day-p cur))
          (declare (ignore long-lbl))
          (setf *cached-temp-str* (format-temp (current-temp-c cur) :units units :unit-suffix-p t)
                *cached-temp-short* (format-temp (current-temp-c cur) :units units :unit-suffix-p nil)
                *cached-cond-str* short-lbl
                *cached-icon-kind* icon-kind))
        (setf *cached-temp-str* "--"
              *cached-temp-short* "--"
              *cached-cond-str* (if (and rep (report-error-message rep)) "Offline" "No data")
              *cached-icon-kind* :cloudy))
    (setf *cached-hilo-str*
          (if today
              (format nil "H:~A L:~A"
                      (format-temp (day-temp-max-c today) :units units :unit-suffix-p nil)
                      (format-temp (day-temp-min-c today) :units units :unit-suffix-p nil))
              "-- / --"))
    (let* ((n (length alerts))
           (top-sev (when alerts (alert-severity (first alerts)))))
      (setf *cached-alert-count* n
            *cached-alert-severity* top-sev
            *cached-alert-str* (if (plusp n) (format nil "!~D" n) "")
            *cached-severe-blink-p* (and top-sev (>= (alert-severity-rank top-sev)
                                                     (alert-severity-rank :severe)))))
    (incf *weather-state-generation*)))

(defun %notify-weather-listeners ()
  (dolist (fn *weather-listeners*)
    (ignore-errors (funcall fn))))

(defun %install-report (report &key (fire-hooks t))
  (let* ((loc (report-location report))
         (active (weather-active-location)))
    (when loc
      (setf (gethash (location-name loc) *weather-reports-by-name*) report))
    (when (or (null loc) (null active)
              (string-equal (location-name loc) (location-name active)))
      (setf *weather-report* report
            *weather-status-message*
            (if (report-error-message report)
                (format nil "Error: ~A" (report-error-message report))
                (format nil "~A" (report-backend-name report)))))
    (%rebuild-cached-strings)
    (when fire-hooks
      (dolist (fn *weather-update-hooks*)
        (ignore-errors (funcall fn report)))
      (let ((min-rank (alert-severity-rank *weather-alert-min-severity*)))
        (dolist (al (report-alerts report))
          (let ((aid (alert-id al)))
            (when (and (plusp (length aid))
                       (not (gethash aid *weather-seen-alert-ids*))
                       (>= (alert-severity-rank (alert-severity al)) min-rank))
              (setf (gethash aid *weather-seen-alert-ids*) t)
              (dolist (hfn *weather-alert-hooks*)
                (ignore-errors (funcall hfn al report)))
              (when (setting-value :weather-alert-toasts-p)
                (ignore-errors
                 (notif:push-notification
                  :app-name "Weather"
                  :summary (alert-event al)
                  :body (if (plusp (length (alert-headline al)))
                            (alert-headline al)
                            (alert-area al))
                  :urgency (if (eq (alert-severity al) :extreme) :critical :normal)
                  :timeout-ms 10000
                  :action-fn (lambda ()
                               (when (find-command 'open-weather)
                                 (invoke-command 'open-weather al)))))))))))
    (%notify-weather-listeners)
    report))

(defun weather-set-units (units)
  "Set active weather UNITS (:FAHRENHEIT or :CELSIUS) and immediately reformat cached strings."
  (check-type units (member :fahrenheit :celsius))
  (setf (setting-value :weather-units) units)
  (%rebuild-cached-strings)
  (%notify-weather-listeners)
  units)

(defun weather-set-active-location (name-or-loc &key (fetch nil))
  "Switch the active weather location to NAME-OR-LOC (string or WEATHER-LOCATION).
Loads any cached report immediately; when FETCH is true, kicks off an async refresh."
  (let* ((locs (weather-saved-locations))
         (target-name (if (typep name-or-loc 'weather-location)
                          (location-name name-or-loc)
                          (string name-or-loc)))
         (loc (find target-name locs :key #'location-name :test #'string-equal)))
    (when loc
      (setf (setting-value :weather-active-location) (location-name loc)
            *weather-report* (gethash (location-name loc) *weather-reports-by-name*))
      (%rebuild-cached-strings)
      (%notify-weather-listeners)
      (when fetch
        (weather-refresh-async :force t))
      loc)))

(defun weather-cycle-location (&optional (delta 1) &key (fetch t))
  "Cycle through saved weather locations by DELTA (+1 next, -1 previous)."
  (let* ((locs (weather-saved-locations))
         (count (length locs)))
    (when (> count 1)
      (let* ((cur (weather-active-location))
             (idx (or (position (location-name cur) locs :key #'location-name :test #'string-equal) 0))
             (next (nth (mod (+ idx delta) count) locs)))
        (weather-set-active-location next :fetch fetch)))))

(defun weather-add-location (loc &key (activate t))
  "Add WEATHER-LOCATION LOC to :WEATHER-LOCATIONS (deduplicated by name)."
  (check-type loc weather-location)
  (let* ((existing (remove (location-name loc) (weather-saved-locations)
                           :key #'location-name :test #'string-equal))
         (updated (append existing (list loc))))
    (setf (setting-value :weather-locations)
          (map 'simple-vector #'%location-to-spec updated))
    (when activate
      (weather-set-active-location loc :fetch nil))
    loc))

(defun weather-remove-location (name)
  "Remove saved location NAME from :WEATHER-LOCATIONS (keeps at least one location)."
  (let* ((locs (weather-saved-locations))
         (remaining (remove name locs :key #'location-name :test #'string-equal)))
    (when (and remaining (< (length remaining) (length locs)))
      (setf (setting-value :weather-locations)
            (map 'simple-vector #'%location-to-spec remaining))
      (remhash name *weather-reports-by-name*)
      (when (string-equal name (or (setting-value :weather-active-location) ""))
        (weather-set-active-location (first remaining) :fetch nil))
      t)))

;;; ---------------------------------------------------------------------------
;;; 3. Synchronous & Async Refresh + Zero-Alloc Poller
;;; ---------------------------------------------------------------------------

(defun weather-refresh (&key (location (weather-active-location))
                             (backend *weather-backend*)
                             (fire-hooks t))
  "Synchronously fetch and install a WEATHER-REPORT for LOCATION via BACKEND."
  (let ((rep (handler-case
                 (backend-fetch-forecast backend location)
               (error (e)
                 (make-weather-report
                  :location location
                  :backend-name (backend-name backend)
                  :fetched-at (get-universal-time)
                  :error-message (princ-to-string e))))))
    (%install-report rep :fire-hooks fire-hooks)))

(defun weather-refresh-async (&key (location (weather-active-location))
                                   (backend *weather-backend*)
                                   force)
  "Launch a single-flight background fetch for LOCATION, posting its result to *WEATHER-CHANNEL*."
  (when (and *weather-in-flight* (not force))
    (return-from weather-refresh-async nil))
  (let ((seq (incf *weather-fetch-seq*))
        (loc location)
        (b backend))
    (setf *weather-in-flight* seq)
    (async:submit-async-job
     (lambda ()
       (list seq loc
             (handler-case
                 (backend-fetch-forecast b loc)
               (error (e)
                 (make-weather-report
                  :location loc
                  :backend-name (backend-name b)
                  :fetched-at (get-universal-time)
                  :error-message (princ-to-string e))))))
     :name "Generix Weather fetch"
     :channel *weather-channel*
     :timeout 18)
    seq))

(defun weather-poll (now-ms)
  "Zero-allocation steady-state poll called from bar-widget-poll with monotonic NOW-MS.
Returns T only when cached display state changed."
  (declare (type fixnum now-ms))
  (let ((changed nil))
    ;; 1. Drain completed async replies (0 B when channel is empty)
    (let ((msgs (async:channel-drain *weather-channel*)))
      (when msgs
        (dolist (reply msgs)
          (setf *weather-in-flight* nil)
          (when (eq (car reply) :ok)
            (let* ((payload (second reply))
                   (seq (first payload))
                   (rep (third payload)))
              (declare (ignore seq))
              (when (typep rep 'weather-report)
                (%install-report rep :fire-hooks t)
                (setf changed t)))))))
    ;; 2. Schedule periodic refresh only in live sessions (or when *weather-auto-poll-p* is true)
    (when (and (or generix.settings:*auto-save-config-p* *weather-auto-poll-p*)
               (not *weather-in-flight*)
               (>= now-ms *weather-next-poll-ms*))
      (let ((interval-ms (* (max 5 (or (setting-value :weather-refresh-minutes) 15)) 60000)))
        (setf *weather-next-poll-ms* (+ now-ms interval-ms))
        (weather-refresh-async)))
    ;; 3. Optional 1 Hz blink only when a severe/extreme alert is active
    (when (and *cached-severe-blink-p* (>= now-ms *cached-next-blink-ms*))
      (setf *cached-next-blink-ms* (+ now-ms 1000)
            *cached-blink-lit* (not *cached-blink-lit*)
            changed t))
    changed))

;;; ---------------------------------------------------------------------------
;;; 4. Explicit-Only SilverBullet Daily Note Clipping
;;; ---------------------------------------------------------------------------

(defvar *weather-daily-notes-dir* nil
  "Optional override for SilverBullet Daily Notes directory (defaults to ~/Documents/SilverBulletAiMemory/Daily/).")

(defvar *weather-open-note-fn* nil
  "Optional hook (PATH REPORT) called after clipping weather into a Daily Note.")

(defun %sanitize-sb-text (text)
  "Prevent literal SilverBullet live-Lua opening sequences in clipped text."
  (let ((s (or text ""))
        (needle (concatenate 'string "$" "{")))
    (if (not (search needle s))
        s
        (with-output-to-string (out)
          (loop with start = 0
                for hit = (search needle s :start2 start)
                while hit do
                  (write-string s out :start start :end hit)
                  (write-string "$ {" out)
                  (setf start (+ hit 2))
                finally (write-string s out :start start))))))

(defun %resolve-daily-notes-dir ()
  (let* ((cal-pkg (find-package :generix.calendar))
         (cal-fn (and cal-pkg (find-symbol "RESOLVE-DAILY-NOTES-DIRECTORY" cal-pkg))))
    (uiop:ensure-directory-pathname
     (or *weather-daily-notes-dir*
         (and cal-fn (fboundp cal-fn) (ignore-errors (funcall cal-fn)))
         (merge-pathnames "Documents/SilverBulletAiMemory/Daily/" (user-homedir-pathname))))))

(defun weather-format-daily-note-section (report &key (units (weather-units)))
  "Format REPORT as a clean SilverBullet Markdown ## Weather section with Lua-sequence sanitization."
  (let* ((loc (report-location report))
         (cur (report-current report))
         (today (first (report-daily report)))
         (alerts (report-alerts report)))
    (%sanitize-sb-text
     (with-output-to-string (out)
       (format out "## Weather~%")
       (if cur
           (multiple-value-bind (_short long-lbl _icon)
               (wmo-code-info (current-wmo-code cur) :is-day-p (current-is-day-p cur))
             (declare (ignore _short _icon))
             (format out "- **~A:** ~A (~A, feels like ~A)~%"
                     (if loc (location-name loc) "Location")
                     (format-temp (current-temp-c cur) :units units)
                     long-lbl
                     (format-temp (current-feels-like-c cur) :units units))
             (format out "- **Wind & Air:** ~A | Humidity ~A% | AQI ~A~%"
                     (format-wind (current-wind-kph cur) :dir-deg (current-wind-dir-deg cur) :units units)
                     (or (current-humidity cur) "--")
                     (if (current-us-aqi cur)
                         (format nil "~D (~A)" (current-us-aqi cur) (nth-value 0 (aqi-category (current-us-aqi cur))))
                         "N/A"))
             (when today
               (format out "- **Today:** High ~A / Low ~A | Precip ~D% | UV ~,1F~%"
                       (format-temp (day-temp-max-c today) :units units)
                       (format-temp (day-temp-min-c today) :units units)
                       (day-precip-prob-max today)
                       (day-uv-index-max today))))
           (format out "- (No current weather observation available)~%"))
       (when alerts
         (format out "- **Active Alerts (~D):**~%" (length alerts))
         (dolist (al alerts)
           (format out "  - **~A** (~A): ~A~%"
                   (alert-event al) (string-capitalize (symbol-name (alert-severity al)))
                   (if (plusp (length (alert-headline al))) (alert-headline al) (alert-area al)))))))))

(defun %replace-or-append-weather-section (existing section)
  (let ((hdr (concatenate 'string (string #\Newline) "## Weather" (string #\Newline)))
        (start-hdr (concatenate 'string "## Weather" (string #\Newline))))
    (let ((pos (cond
                 ((uiop:string-prefix-p start-hdr existing) 0)
                 (t (let ((hit (search hdr existing)))
                      (when hit (1+ hit)))))))
      (if (null pos)
          (let ((sep (if (or (zerop (length existing))
                             (char= #\Newline (char existing (1- (length existing)))))
                         (string #\Newline)
                         (format nil "~%~%"))))
            (concatenate 'string existing sep section))
          (let* ((after-pos (+ pos (length start-hdr)))
                 (next-sec (search (concatenate 'string (string #\Newline) "## ")
                                   existing :start2 after-pos))
                 (prefix (subseq existing 0 pos))
                 (suffix (if next-sec (subseq existing (1+ next-sec)) "")))
            (if (plusp (length suffix))
                (concatenate 'string prefix section (string #\Newline) suffix)
                (concatenate 'string prefix section)))))))

(defun %write-file-atomic (path content)
  (ensure-directories-exist path)
  (let ((target (sb-ext:native-namestring path)))
    (multiple-value-bind (fd temp) (sb-posix:mkstemp (concatenate 'string target ".XXXXXX"))
      (unwind-protect
           (progn
             (with-open-stream (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8))
               (setf fd nil)
               (write-string content out))
             (sb-posix:rename temp target)
             (setf temp nil))
        (when fd (ignore-errors (sb-posix:close fd)))
        (when temp (ignore-errors (sb-posix:unlink temp)))))))

(defun clip-weather-to-daily-note (&key (report (weather-current-report))
                                        (date (calendar-date-today))
                                        directory
                                        (open-p t))
  "Explicitly append or update a ## Weather section in SilverBullet Daily/YYYY-MM-DD.md.
Never runs automatically; only called when the user explicitly clips weather.
Returns (VALUES PATHNAME UPDATED-P)."
  (let* ((rep (or report (make-weather-report :location (weather-active-location))))
         (dir (uiop:ensure-directory-pathname (or directory (%resolve-daily-notes-dir))))
         (iso (if (typep date 'calendar-date) (calendar-date-iso date) (princ-to-string date)))
         (path (merge-pathnames (format nil "~A.md" iso) dir))
         (section (weather-format-daily-note-section rep))
         (existing (if (probe-file path)
                       (uiop:read-file-string path :external-format :utf-8)
                       (format nil "---~%tags: daily~%date: ~A~%---~%# ~A~%~%" iso iso)))
         (updated (%replace-or-append-weather-section existing section)))
    (%write-file-atomic path updated)
    (when open-p
      (cond
        ((functionp *weather-open-note-fn*)
         (funcall *weather-open-note-fn* path rep))
        ((and (symbolp *weather-open-note-fn*) (fboundp *weather-open-note-fn*))
         (funcall *weather-open-note-fn* path rep))
        (sess:*active-session*
         (ignore-errors (invoke-command 'edit-source path)))))
    (values path t)))

;;; React cleanly if settings change via Settings Studio / REPL
(defun %weather-settings-changed (key value)
  (declare (ignore key value))
  (%rebuild-cached-strings)
  (%notify-weather-listeners))

(dolist (k '(:weather-units :weather-locations :weather-active-location))
  (register-setting-observer k '%weather-settings-changed))

(%rebuild-cached-strings)
