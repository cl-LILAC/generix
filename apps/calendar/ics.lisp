;;;; Pure Common Lisp RFC 5545 iCalendar (.ics) parser, atomic writer,
;;;; recurrence (RRULE) expander, and extensible calendar-backend-protocol.

(uiop:define-package #:generix.calendar
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:export
   ;; Backend protocol & local .ics store
   #:calendar-backend-protocol
   #:calendar-backend
   #:calendar-store
   #:local-ics-backend
   #:make-local-ics-backend
   #:backend-name
   #:backend-read-only-p
   #:backend-directory
   #:backend-load-events
   #:backend-events-in-range
   #:backend-save-event
   #:backend-delete-event
   #:backend-delete-series
   #:backend-sync
   #:*calendar-directory*
   #:*calendar-display-time-zone*
   #:resolve-calendar-directory
   #:resolve-calendar-mirrors-directory
   ;; Date/time & RRULE structures
   #:ics-datetime
   #:make-ics-datetime
   #:ics-datetime-year
   #:ics-datetime-month
   #:ics-datetime-day
   #:ics-datetime-hour
   #:ics-datetime-minute
   #:ics-datetime-second
   #:ics-datetime-all-day-p
   #:ics-datetime-utc-p
   #:ics-datetime-tzid
   #:ics-datetime-to-local
   #:ics-datetime-date
   #:ics-datetime-time-string
   #:parse-ics-datetime
   #:format-ics-datetime
   #:ics-rrule
   #:make-ics-rrule
   #:ics-rrule-freq
   #:ics-rrule-interval
   #:ics-rrule-count
   #:ics-rrule-until
   #:ics-rrule-byday
   #:parse-ics-rrule
   #:format-ics-rrule
   ;; Calendar Event presentation class
   #:calendar-event
   #:make-calendar-event
   #:event-uid
   #:event-summary
   #:event-dtstart
   #:event-dtend
   #:event-description
   #:event-location
   #:event-categories
   #:event-rrule
   #:event-source-file
   #:event-calendar-name
   #:event-color-role
   #:event-read-only-p
   #:event-mirror-recurring-p
   #:event-occurrence-date
   #:event-occurrence-start
   #:event-exdates
   #:event-all-day-p
   #:event-time-range-label
   #:generate-event-uid
   ;; Remote read-only .ics mirror subscriptions
   #:calendar-mirror
   #:make-calendar-mirror
   #:mirror-id
   #:mirror-name
   #:mirror-url
   #:mirror-token-file
   #:mirror-ca-cert
   #:mirror-poll-seconds
   #:*calendar-mirrors*
   #:*calendar-mirror-fetch-fn*
   #:configured-calendar-mirrors
   #:calendar-mirror-cache-path
   #:fetch-calendar-mirror
   #:sync-calendar-mirrors
   #:calendar-mirror-status-summary
   #:calendar-app-sync-mirrors
   ;; RFC 5545 codec & recurrence expansion
   #:ics-unfold-lines
   #:ics-fold-line
   #:ics-escape-text
   #:ics-unescape-text
   #:parse-ics-string
   #:parse-ics-file
   #:format-ics-calendar
   #:write-ics-file-atomic
   #:expand-event-occurrences
   ;; World Clocks, SilverBullet Daily Notes & Calendar App
   #:world-clock-zone
   #:make-world-clock-zone
   #:zone-label
   #:zone-offset-minutes
   #:zone-utc-p
   #:*world-clock-zones*
   #:*daily-notes-directory*
   #:*daily-note-open-fn*
   #:resolve-daily-notes-directory
   #:daily-note-path
   #:ensure-daily-note
   #:open-daily-note
   #:calendar
   #:calendar-app
   #:open-calendar
   #:toggle-calendar
   #:calendar-app-grid
   #:calendar-app-backend
   #:calendar-app-events
   #:calendar-app-selected-date
   #:calendar-app-selected-event
   #:calendar-app-refresh
   #:calendar-app-select-date
   #:calendar-app-open-composer
   #:calendar-app-save-composer-event
   #:calendar-app-delete-selected-event
   #:calendar-app-open-daily-note
   #:calendar-package-version
   #:calendar-package-self-check
   #:calendar-iso-week-number))

(in-package #:generix.calendar)

;;; ---------------------------------------------------------------------------
;;; 1. Configuration & Settings
;;; ---------------------------------------------------------------------------

(defvar *calendar-directory* nil
  "Optional dynamic/test override for the local .ics calendar directory.
When NIL, uses the :CALENDAR-DIRECTORY setting or ~/.local/share/generix/calendars/.")

(defvar *calendar-display-time-zone* nil
  "Optional Common Lisp time-zone (hours west of UTC) for converting UTC timestamps to display time.
When NIL, uses the host local time zone with automatic daylight saving rules.")

(define-setting :calendar-directory (or null string pathname) nil
  "Directory containing local RFC 5545 .ics calendar files (defaults to ~/.local/share/generix/calendars/).")

(defun resolve-calendar-directory ()
  "Return the active local .ics calendar directory as an ensured directory pathname."
  (let ((override (or *calendar-directory* (setting-value :calendar-directory))))
    (uiop:ensure-directory-pathname
     (cond
       (override override)
       ((uiop:getenvp "XDG_DATA_HOME")
        (merge-pathnames "generix/calendars/"
                         (uiop:ensure-directory-pathname (uiop:getenvp "XDG_DATA_HOME"))))
       (t (merge-pathnames ".local/share/generix/calendars/" (user-homedir-pathname)))))))

(defun resolve-calendar-mirrors-directory (&optional (base-dir (resolve-calendar-directory)))
  "Return the read-only mirror cache directory under BASE-DIR (mirrors/)."
  (merge-pathnames "mirrors/" (uiop:ensure-directory-pathname base-dir)))

;;; ---------------------------------------------------------------------------
;;; 2. RFC 5545 Date-Time & RRULE Structures
;;; ---------------------------------------------------------------------------

(defstruct (ics-datetime (:constructor %make-ics-datetime))
  (year 1970 :type fixnum)
  (month 1 :type fixnum)
  (day 1 :type fixnum)
  (hour 0 :type fixnum)
  (minute 0 :type fixnum)
  (second 0 :type fixnum)
  (all-day-p nil :type boolean)
  (utc-p nil :type boolean)
  (tzid nil))

(defun make-ics-datetime (year month day &key (hour 0) (minute 0) (second 0) all-day-p utc-p tzid)
  (%make-ics-datetime :year year :month (max 1 (min 12 month))
                      :day (max 1 (min (calendar-days-in-month year (max 1 (min 12 month))) day))
                      :hour (max 0 (min 23 hour))
                      :minute (max 0 (min 59 minute))
                      :second (max 0 (min 59 second))
                      :all-day-p (not (null all-day-p))
                      :utc-p (and (not all-day-p) (not (null utc-p)))
                      :tzid (and (not all-day-p) tzid)))

(defun ics-datetime-to-local (dt &key (time-zone *calendar-display-time-zone*))
  "Convert a UTC ICS-DATETIME to local time (or TIME-ZONE hours west of UTC).
Non-UTC and all-day values are returned unchanged."
  (if (or (null dt) (ics-datetime-all-day-p dt) (not (ics-datetime-utc-p dt)))
      dt
      (handler-case
          (let ((ut (encode-universal-time (ics-datetime-second dt)
                                           (ics-datetime-minute dt)
                                           (ics-datetime-hour dt)
                                           (ics-datetime-day dt)
                                           (ics-datetime-month dt)
                                           (ics-datetime-year dt)
                                           0)))
            (multiple-value-bind (sec min hr day month year)
                (if time-zone
                    (decode-universal-time ut time-zone)
                    (decode-universal-time ut))
              (make-ics-datetime year month day :hour hr :minute min :second sec
                                 :all-day-p nil :utc-p nil)))
        (error () dt))))

(defun ics-datetime-date (dt)
  "Return the CALENDAR-DATE portion of DT."
  (make-calendar-date (ics-datetime-year dt) (ics-datetime-month dt) (ics-datetime-day dt)))

(defun ics-datetime-time-string (dt)
  "Return HH:MM string in local display time for timed DT, or \"All day\" when ALL-DAY-P."
  (let ((local (ics-datetime-to-local dt)))
    (if (ics-datetime-all-day-p local)
        "All day"
        (format nil "~2,'0D:~2,'0D" (ics-datetime-hour local) (ics-datetime-minute local)))))

(defun %parse-uint-slice (str start end)
  (when (and (<= 0 start) (<= end (length str)) (< start end))
    (loop with acc = 0
          for i from start below end
          for d = (digit-char-p (char str i))
          unless d do (return-from %parse-uint-slice nil)
          do (setf acc (+ (* acc 10) d))
          finally (return acc))))

(defun parse-ics-datetime (value &optional params)
  "Parse an RFC 5545 DATE (YYYYMMDD) or DATE-TIME (YYYYMMDDTHHMMSS[Z]) string."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (or value "")))
         (len (length s))
         (value-param (cdr (assoc "VALUE" params :test #'string-equal)))
         (tzid (cdr (assoc "TZID" params :test #'string-equal))))
    (cond
      ((and (= len 8) (or (null value-param) (string-equal value-param "DATE")))
       (let ((y (%parse-uint-slice s 0 4))
             (m (%parse-uint-slice s 4 6))
             (d (%parse-uint-slice s 6 8)))
         (when (and y m d)
           (make-ics-datetime y m d :all-day-p t))))
      ((and (>= len 15) (char-equal (char s 8) #\T))
       (let ((y (%parse-uint-slice s 0 4))
             (m (%parse-uint-slice s 4 6))
             (d (%parse-uint-slice s 6 8))
             (hr (%parse-uint-slice s 9 11))
             (mn (%parse-uint-slice s 11 13))
             (sc (%parse-uint-slice s 13 15))
             (utc-p (and (>= len 16) (char-equal (char s 15) #\Z))))
         (when (and y m d hr mn sc)
           (make-ics-datetime y m d :hour hr :minute mn :second sc
                              :all-day-p nil :utc-p utc-p :tzid (unless utc-p tzid)))))
      (t nil))))

(defun format-ics-datetime (dt)
  "Return (VALUES PARAM-STRING VALUE-STRING) for RFC 5545 DTSTART/DTEND emission."
  (cond
    ((ics-datetime-all-day-p dt)
     (values ";VALUE=DATE"
             (format nil "~4,'0D~2,'0D~2,'0D"
                     (ics-datetime-year dt) (ics-datetime-month dt) (ics-datetime-day dt))))
    ((ics-datetime-utc-p dt)
     (values ""
             (format nil "~4,'0D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0DZ"
                     (ics-datetime-year dt) (ics-datetime-month dt) (ics-datetime-day dt)
                     (ics-datetime-hour dt) (ics-datetime-minute dt) (ics-datetime-second dt))))
    ((and (ics-datetime-tzid dt) (plusp (length (ics-datetime-tzid dt))))
     (values (format nil ";TZID=~A" (ics-datetime-tzid dt))
             (format nil "~4,'0D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0D"
                     (ics-datetime-year dt) (ics-datetime-month dt) (ics-datetime-day dt)
                     (ics-datetime-hour dt) (ics-datetime-minute dt) (ics-datetime-second dt))))
    (t
     (values ""
             (format nil "~4,'0D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0D"
                     (ics-datetime-year dt) (ics-datetime-month dt) (ics-datetime-day dt)
                     (ics-datetime-hour dt) (ics-datetime-minute dt) (ics-datetime-second dt))))))

(defstruct (ics-rrule (:constructor make-ics-rrule))
  (freq :daily :type keyword)     ; :daily :weekly :monthly :yearly
  (interval 1 :type fixnum)
  (count nil)                     ; nil or positive integer
  (until nil)                     ; nil or ics-datetime
  (byday nil))                    ; nil or list of day-of-week ints (0=SU .. 6=SA)

(defparameter +rrule-day-codes+ #("SU" "MO" "TU" "WE" "TH" "FR" "SA"))

(defun %split-char (str ch)
  (if (zerop (length str))
      nil
      (loop for start = 0 then (1+ pos)
            for pos = (position ch str :start start)
            collect (subseq str start pos)
            while pos)))

(defun parse-ics-rrule (value)
  "Parse an RFC 5545 RRULE property value (FREQ=DAILY|WEEKLY|MONTHLY|YEARLY + INTERVAL/COUNT/UNTIL/BYDAY)."
  (let ((freq nil) (interval 1) (count nil) (until nil) (byday nil))
    (dolist (part (%split-char (string-trim '(#\Space #\Tab) (or value "")) #\;))
      (let ((eq-pos (position #\= part)))
        (when eq-pos
          (let ((k (string-upcase (subseq part 0 eq-pos)))
                (v (string-upcase (subseq part (1+ eq-pos)))))
            (cond
              ((string= k "FREQ")
               (setf freq (cond ((string= v "DAILY") :daily)
                                ((string= v "WEEKLY") :weekly)
                                ((string= v "MONTHLY") :monthly)
                                ((string= v "YEARLY") :yearly)
                                (t nil))))
              ((string= k "INTERVAL")
               (let ((n (parse-integer v :junk-allowed t)))
                 (when (and n (plusp n)) (setf interval n))))
              ((string= k "COUNT")
               (let ((n (parse-integer v :junk-allowed t)))
                 (when (and n (plusp n)) (setf count n))))
              ((string= k "UNTIL")
               (setf until (parse-ics-datetime v)))
              ((string= k "BYDAY")
               (dolist (tok (%split-char v #\,))
                 (let* ((code (if (>= (length tok) 2) (subseq tok (- (length tok) 2)) tok))
                        (idx (position code +rrule-day-codes+ :test #'string=)))
                   (when idx (pushnew idx byday))))))))))
    (when freq
      (make-ics-rrule :freq freq :interval interval :count count :until until
                      :byday (sort byday #'<)))))

(defun format-ics-rrule (rrule)
  "Serialize an ICS-RRULE struct back into RFC 5545 syntax."
  (when rrule
    (with-output-to-string (out)
      (format out "FREQ=~A" (symbol-name (ics-rrule-freq rrule)))
      (when (and (ics-rrule-interval rrule) (> (ics-rrule-interval rrule) 1))
        (format out ";INTERVAL=~D" (ics-rrule-interval rrule)))
      (when (ics-rrule-count rrule)
        (format out ";COUNT=~D" (ics-rrule-count rrule)))
      (when (ics-rrule-until rrule)
        (multiple-value-bind (params val) (format-ics-datetime (ics-rrule-until rrule))
          (declare (ignore params))
          (format out ";UNTIL=~A" val)))
      (when (ics-rrule-byday rrule)
        (format out ";BYDAY=~{~A~^,~}"
                (loop for d in (ics-rrule-byday rrule)
                      when (<= 0 d 6) collect (svref +rrule-day-codes+ d)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Calendar Event Presentation Class
;;; ---------------------------------------------------------------------------

(defvar *uid-counter* 0)

(defun generate-event-uid ()
  "Generate a unique RFC 5545 UID for a newly created local event."
  (incf *uid-counter*)
  (format nil "generix-~D-~D-~D@local"
          (get-universal-time) (get-internal-real-time) *uid-counter*))

(defclass calendar-event ()
  ((uid :initarg :uid :initform (generate-event-uid) :accessor event-uid)
   (summary :initarg :summary :initform "Untitled Event" :accessor event-summary)
   (dtstart :initarg :dtstart :initform nil :accessor event-dtstart)
   (dtend :initarg :dtend :initform nil :accessor event-dtend)
   (description :initarg :description :initform "" :accessor event-description)
   (location :initarg :location :initform "" :accessor event-location)
   (categories :initarg :categories :initform nil :accessor event-categories)
   (rrule :initarg :rrule :initform nil :accessor event-rrule)
   (exdates :initarg :exdates :initform nil :accessor event-exdates
            :documentation "Excluded start dates/times, after applying RRULE limits.")
   ;; A single immutable string shared by every row expanded from the same file.
   (source-text :initarg :source-text :initform nil :accessor %event-source-text)
   (source-file :initarg :source-file :initform nil :accessor event-source-file)
   (calendar-name :initarg :calendar-name :initform "personal" :accessor event-calendar-name)
   (color-role :initarg :color-role :initform nil :accessor event-color-role)
   (read-only-p :initarg :read-only-p :initform nil :accessor event-read-only-p
                :documentation "True when this event came from a read-only mirrored calendar.")
   (mirror-recurring-p :initarg :mirror-recurring-p :initform nil :accessor event-mirror-recurring-p
                       :documentation "True when a flat mirrored occurrence came from a recurring series.")
   (occurrence-start :initarg :occurrence-start :initform nil :reader event-occurrence-start
                     :documentation "First day of this occurrence, including for a row on a later day.")
   (occurrence-date :initarg :occurrence-date :initform nil :accessor event-occurrence-date)))

(setf (documentation 'event-read-only-p 'function)
      "Return true when EVENT originates from a read-only mirrored calendar."
      (documentation 'event-mirror-recurring-p 'function)
      "Return true when a flat mirrored EVENT came from a recurring series.")

(defun %derive-event-color-role (calendar-name categories)
  (let ((joined (string-downcase
                 (format nil "~A ~{~A~^ ~}" (or calendar-name "") (or categories nil)))))
    (cond
      ((or (search "urgent" joined) (search "deadline" joined) (search "alert" joined)) :err)
      ((or (search "work" joined) (search "meeting" joined) (search "standup" joined)) :kw)
      ((or (search "travel" joined) (search "reminder" joined) (search "birthday" joined)) :warn)
      ((or (search "google" joined) (search "mirror" joined)) :num)
      ((or (search "personal" joined) (search "home" joined)) :ok)
      (t :num))))

(defun make-calendar-event (&key uid (summary "Untitled Event") dtstart dtend
                                 (description "") (location "") categories rrule exdates
                                 source-text source-file (calendar-name "personal") color-role
                                 read-only-p mirror-recurring-p occurrence-date)
  (let* ((start (or dtstart
                    (let ((td (calendar-date-today)))
                      (make-ics-datetime (calendar-date-year td) (calendar-date-month td)
                                         (calendar-date-day td) :all-day-p t))))
         (rule (if (stringp rrule) (parse-ics-rrule rrule) rrule))
         (cats (cond ((listp categories) categories)
                     ((stringp categories)
                      (remove-if (lambda (s) (zerop (length s)))
                                 (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                                         (%split-char categories #\,))))
                     (t nil)))
         (role (or color-role (%derive-event-color-role calendar-name cats))))
    (make-instance 'calendar-event
      :uid (if (and (stringp uid) (plusp (length uid))) uid (generate-event-uid))
      :summary (or summary "Untitled Event")
      :dtstart start
      :dtend dtend
      :description (or description "")
      :location (or location "")
      :categories cats
      :rrule rule
      :exdates exdates
      :occurrence-start (ics-datetime-date start)
      :source-text source-text
      :source-file source-file
      :calendar-name (or calendar-name "personal")
      :color-role role
      :read-only-p (not (null read-only-p))
      :mirror-recurring-p (not (null mirror-recurring-p))
      :occurrence-date (or occurrence-date (ics-datetime-date (ics-datetime-to-local start))))))

(defun event-all-day-p (ev)
  (and (event-dtstart ev) (ics-datetime-all-day-p (event-dtstart ev))))

(defun event-time-range-label (ev)
  "Return a compact human-readable time range string for EV."
  (let ((s (event-dtstart ev))
        (e (event-dtend ev)))
    (cond
      ((null s) "")
      ((ics-datetime-all-day-p s) "All day")
      ((and e (not (ics-datetime-all-day-p e)))
       (format nil "~A-~A" (ics-datetime-time-string s) (ics-datetime-time-string e)))
      (t (ics-datetime-time-string s)))))

(define-presentation-type calendar-event (presentation-object)
  "An RFC 5545 VEVENT calendar entry with start/end times, recurrence, and location.")

(defmethod present-object ((ev calendar-event))
  (values 'calendar-event
          (format nil "~A (~A)" (event-summary ev) (event-time-range-label ev))))

;;; ---------------------------------------------------------------------------
;;; 4. RFC 5545 Line Unfolding, Folding, Escaping, Parsing & Atomic Writing
;;; ---------------------------------------------------------------------------

(defun %map-ics-lines (fn text)
  "Pass each logical line and its original half-open range to FN."
  (let ((start 0) (line nil))
    (loop for i = 0 then next while (< i (length text))
          for nl = (position #\Newline text :start i)
          for end = (or nl (length text))
          for next = (if nl (1+ nl) end)
          for part = (subseq text i (if (and (> end i) (char= (char text (1- end)) #\Return))
                                        (1- end) end))
          do (if (and line (plusp (length part)) (member (char part 0) '(#\Space #\Tab)))
                 (setf line (concatenate 'string line (subseq part 1)))
                 (progn
                   (when line (funcall fn line start i))
                   (setf start i line part))))
    (when line (funcall fn line start (length text)))))

(defun ics-unfold-lines (text)
  "Split TEXT into physical lines and unfold RFC 5545 continuation lines (leading space/tab)."
  (let ((lines nil))
    (%map-ics-lines (lambda (line start end) (declare (ignore start end)) (push line lines)) text)
    (nreverse lines)))

(defun ics-fold-line (line &optional (limit 75))
  "Fold an RFC 5545 content line so no segment exceeds LIMIT characters."
  (if (<= (length line) limit)
      line
      (with-output-to-string (out)
        (write-string line out :start 0 :end limit)
        (loop with pos = limit
              with len = (length line)
              while (< pos len)
              for next = (min len (+ pos (1- limit))) do
                (write-char #\Return out)
                (write-char #\Newline out)
                (write-char #\Space out)
                (write-string line out :start pos :end next)
                (setf pos next)))))

(defun ics-escape-text (text)
  "Escape TEXT according to RFC 5545 section 3.3.11."
  (with-output-to-string (out)
    (loop for ch across (or text "") do
      (case ch
        (#\\ (write-string "\\\\" out))
        (#\; (write-string "\\;" out))
        (#\, (write-string "\\," out))
        (#\Newline (write-string "\\n" out))
        (#\Return nil)
        (t (write-char ch out))))))

(defun ics-unescape-text (text)
  "Unescape RFC 5545 TEXT escapes (\\n, \\N, \\,, \\;, \\\\)."
  (let* ((s (or text ""))
         (len (length s)))
    (with-output-to-string (out)
      (loop with i = 0
            while (< i len)
            for ch = (char s i) do
              (if (and (char= ch #\\) (< (1+ i) len))
                  (let ((next (char s (1+ i))))
                    (cond
                      ((or (char= next #\n) (char= next #\N)) (write-char #\Newline out))
                      ((member next '(#\\ #\, #\;)) (write-char next out))
                      (t (write-char next out)))
                    (incf i 2))
                  (progn (write-char ch out) (incf i)))))))

(defun %find-unquoted-char (str ch &optional (start 0))
  (loop with in-quotes = nil
        for i from start below (length str)
        for c = (char str i) do
          (cond ((char= c #\") (setf in-quotes (not in-quotes)))
                ((and (not in-quotes) (char= c ch)) (return i)))))

(defun %parse-content-line (line)
  "Return (VALUES PROP-NAME PARAMS-ALIST VALUE) or NIL if malformed."
  (let ((colon (%find-unquoted-char line #\:)))
    (when (and colon (plusp colon))
      (let* ((lhs (subseq line 0 colon))
             (val (subseq line (1+ colon)))
             (semi (%find-unquoted-char lhs #\;))
             (name (string-upcase (subseq lhs 0 (or semi (length lhs)))))
             (params nil))
        (when semi
          (loop with pos = (1+ semi)
                with len = (length lhs)
                while (< pos len)
                for next = (or (%find-unquoted-char lhs #\; pos) len)
                for seg = (subseq lhs pos next)
                for eqp = (position #\= seg) do
                  (when eqp
                    (let ((pk (string-upcase (subseq seg 0 eqp)))
                          (pv (string-trim '(#\") (subseq seg (1+ eqp)))))
                      (push (cons pk pv) params)))
                  (setf pos (1+ next))))
        (values name (nreverse params) val)))))

(defun %split-unescaped-commas (str)
  "Split RFC 5545 CATEGORIES value on unescaped commas."
  (let ((parts nil) (buf (make-string-output-stream)) (len (length str)) (i 0))
    (loop while (< i len)
          for ch = (char str i) do
            (cond
              ((and (char= ch #\\) (< (1+ i) len))
               (write-char ch buf)
               (write-char (char str (1+ i)) buf)
               (incf i 2))
              ((char= ch #\,)
               (push (ics-unescape-text (string-trim '(#\Space #\Tab) (get-output-stream-string buf))) parts)
               (incf i))
              (t (write-char ch buf) (incf i))))
    (let ((tail (ics-unescape-text (string-trim '(#\Space #\Tab) (get-output-stream-string buf)))))
      (when (plusp (length tail)) (push tail parts)))
    (remove-if (lambda (s) (zerop (length s))) (nreverse parts))))

(defun parse-ics-string (text &key source-file (calendar-name "personal") read-only-p)
  "Parse an RFC 5545 iCalendar string and return a list of CALENDAR-EVENT objects."
  (let ((events nil)
        (stack nil)
        (cur nil)
        (cal-display-name nil))
    (dolist (line (ics-unfold-lines text))
      (when (plusp (length line))
        (multiple-value-bind (name params val) (%parse-content-line line)
          (when name
            (cond
              ((and (equal stack '("VCALENDAR")) (string= name "X-WR-CALNAME"))
               (let ((trimmed (string-trim '(#\Space #\Tab) (ics-unescape-text val))))
                 (when (plusp (length trimmed))
                   (setf cal-display-name trimmed))))
              ((string= name "BEGIN")
               (let ((comp (string-upcase (string-trim '(#\Space #\Tab) val))))
                 (push comp stack)
                 (when (and (string= comp "VEVENT")
                            (not (member "VALARM" (rest stack) :test #'string=)))
                   (setf cur (list :uid nil :summary nil :dtstart nil :dtend nil
                                   :description "" :location "" :categories nil :rrule nil
                                   :mirror-recurring-p nil)))))
              ((string= name "END")
               (let ((comp (string-upcase (string-trim '(#\Space #\Tab) val))))
                 (when (and (string= comp "VEVENT") (string= (first stack) "VEVENT") cur)
                   (when (getf cur :dtstart)
                     (push (make-calendar-event
                            :uid (getf cur :uid)
                            :summary (or (getf cur :summary) "Untitled Event")
                            :dtstart (getf cur :dtstart)
                            :dtend (getf cur :dtend)
                            :description (getf cur :description)
                            :location (getf cur :location)
                            :categories (getf cur :categories)
                            :rrule (getf cur :rrule)
                            :exdates (nreverse (getf cur :exdates))
                            :source-text (and source-file text)
                            :source-file source-file
                            :calendar-name (if (and read-only-p cal-display-name)
                                               cal-display-name
                                               calendar-name)
                            :read-only-p read-only-p
                            :mirror-recurring-p (getf cur :mirror-recurring-p))
                           events))
                   (setf cur nil))
                 (when (and stack (string= (first stack) comp))
                   (pop stack))))
              ((and cur (string= (first stack) "VEVENT"))
               (cond
                 ((string= name "UID") (setf (getf cur :uid) (string-trim '(#\Space #\Tab) val)))
                 ((string= name "SUMMARY") (setf (getf cur :summary) (ics-unescape-text val)))
                 ((string= name "DTSTART") (setf (getf cur :dtstart) (parse-ics-datetime val params)))
                 ((string= name "DTEND") (setf (getf cur :dtend) (parse-ics-datetime val params)))
                 ((string= name "DESCRIPTION") (setf (getf cur :description) (ics-unescape-text val)))
                 ((string= name "LOCATION") (setf (getf cur :location) (ics-unescape-text val)))
                 ((string= name "CATEGORIES")
                  (setf (getf cur :categories) (append (getf cur :categories) (%split-unescaped-commas val))))
                 ((string= name "EXDATE")
                  (dolist (value (%split-char val #\,))
                    (let ((dt (parse-ics-datetime value params)))
                      (when dt (push dt (getf cur :exdates))))))
                 ((string= name "RRULE") (setf (getf cur :rrule) (parse-ics-rrule val)))
                 ((string= name "X-CAL-MIRROR-RECURRING")
                  (setf (getf cur :mirror-recurring-p)
                        (string-equal "TRUE" (string-trim '(#\Space #\Tab) val)))))))))))
    (nreverse events)))

(defun parse-ics-file (pathname &key read-only-p calendar-name)
  "Read and parse an RFC 5545 .ics file into a list of CALENDAR-EVENT objects."
  (let* ((p (pathname pathname))
         (cname (or calendar-name (pathname-name p) "personal")))
    (when (probe-file p)
      (parse-ics-string (uiop:read-file-string p :external-format :utf-8)
                        :source-file p :calendar-name cname :read-only-p read-only-p))))

(defun %write-crlf-line (out line)
  (write-string (ics-fold-line line) out)
  (write-char #\Return out)
  (write-char #\Newline out))

(defun %exdate-line (dt)
  (multiple-value-bind (params val) (format-ics-datetime dt)
    (format nil "EXDATE~A:~A" params val)))

(defun format-ics-calendar (events &key (prodid "-//Generix//Calendar//EN") (calname "Generix Personal"))
  "Serialize EVENTS into a valid RFC 5545 VCALENDAR string with CRLF line endings."
  (with-output-to-string (out)
    (%write-crlf-line out "BEGIN:VCALENDAR")
    (%write-crlf-line out "VERSION:2.0")
    (%write-crlf-line out (format nil "PRODID:~A" prodid))
    (%write-crlf-line out "CALSCALE:GREGORIAN")
    (when (and calname (plusp (length calname)))
      (%write-crlf-line out (format nil "X-WR-CALNAME:~A" (ics-escape-text calname))))
    (dolist (ev events)
      (%write-crlf-line out "BEGIN:VEVENT")
      (%write-crlf-line out (format nil "UID:~A" (event-uid ev)))
      (when (event-dtstart ev)
        (multiple-value-bind (params val) (format-ics-datetime (event-dtstart ev))
          (%write-crlf-line out (format nil "DTSTART~A:~A" params val))))
      (when (event-dtend ev)
        (multiple-value-bind (params val) (format-ics-datetime (event-dtend ev))
          (%write-crlf-line out (format nil "DTEND~A:~A" params val))))
      (%write-crlf-line out (format nil "SUMMARY:~A" (ics-escape-text (event-summary ev))))
      (when (and (event-location ev) (plusp (length (event-location ev))))
        (%write-crlf-line out (format nil "LOCATION:~A" (ics-escape-text (event-location ev)))))
      (when (and (event-description ev) (plusp (length (event-description ev))))
        (%write-crlf-line out (format nil "DESCRIPTION:~A" (ics-escape-text (event-description ev)))))
      (when (event-categories ev)
        (%write-crlf-line out (format nil "CATEGORIES:~{~A~^,~}"
                                      (mapcar #'ics-escape-text (event-categories ev)))))
      (when (event-rrule ev)
        (%write-crlf-line out (format nil "RRULE:~A" (format-ics-rrule (event-rrule ev)))))
      (dolist (dt (event-exdates ev))
        (%write-crlf-line out (%exdate-line dt)))
      (%write-crlf-line out "END:VEVENT"))
    (%write-crlf-line out "END:VCALENDAR")))

(defvar *atomic-write-seq* 0)

(defun write-ics-file-atomic (pathname events &key (prodid "-//Generix//Calendar//EN") calname)
  "Atomically write EVENTS to PATHNAME via same-directory temp file + rename (no temp leftovers)."
  (%write-ics-content-atomic
   pathname (format-ics-calendar events :prodid prodid
                                 :calname (or calname (pathname-name pathname) "Generix"))))

(defun %read-calendar-text (path)
  (when (probe-file path) (uiop:read-file-string path :external-format :utf-8)))

(defun %write-ics-content-atomic (pathname content &key (expected nil check-p))
  (let* ((target (pathname pathname))
         (dir (uiop:pathname-directory-pathname target))
         (seq (incf *atomic-write-seq*))
         (tmp (merge-pathnames (format nil ".ics-tmp-~D-~D.tmp" (get-internal-real-time) seq) dir))
         (renamed nil))
    (ensure-directories-exist target)
    (unwind-protect
         (progn
           (with-open-file (out tmp :direction :output :if-exists :supersede
                                    :external-format :utf-8)
             (write-string content out)
             (finish-output out))
           (when (and check-p (not (equal expected (%read-calendar-text target))))
             (error "Calendar changed on disk. Reload and select the event again."))
           (uiop:rename-file-overwriting-target tmp target)
           (setf renamed t)
           target)
      (when (and (not renamed) (probe-file tmp))
        (ignore-errors (delete-file tmp))))))

;;; ---------------------------------------------------------------------------
;;; 5. Recurrence (RRULE) Expansion
;;; ---------------------------------------------------------------------------

(defun %event-span-days (ev)
  "Return the inclusive number of local calendar days covered by one occurrence of EV."
  (let ((s (ics-datetime-to-local (event-dtstart ev)))
        (e (ics-datetime-to-local (event-dtend ev))))
    (if (or (null s) (null e))
        1
        (let ((diff (calendar-date-diff (ics-datetime-date e) (ics-datetime-date s))))
          (cond
            ((ics-datetime-all-day-p s) (max 1 diff))
            ((and (plusp diff)
                  (zerop (ics-datetime-hour e))
                  (zerop (ics-datetime-minute e))
                  (zerop (ics-datetime-second e)))
             diff)
            (t (max 1 (1+ diff))))))))

(defun %occurrence-datetime (ev date)
  ;; Keep the master's local time, TZID, UTC or DATE semantics.
  (let ((dt (copy-ics-datetime (event-dtstart ev))))
    (setf (ics-datetime-year dt) (calendar-date-year date)
          (ics-datetime-month dt) (calendar-date-month date)
          (ics-datetime-day dt) (calendar-date-day date))
    dt))

(defun %clone-occurrence (ev occ-date occ-start)
  (make-instance 'calendar-event
    :uid (event-uid ev)
    :summary (event-summary ev)
    :dtstart (event-dtstart ev)
    :dtend (event-dtend ev)
    :description (event-description ev)
    :location (event-location ev)
    :categories (event-categories ev)
    :rrule (event-rrule ev)
    :exdates (event-exdates ev)
    :occurrence-start occ-start
    :source-text (%event-source-text ev)
    :source-file (event-source-file ev)
    :calendar-name (event-calendar-name ev)
    :color-role (event-color-role ev)
    :read-only-p (event-read-only-p ev)
    :mirror-recurring-p (event-mirror-recurring-p ev)
    :occurrence-date occ-date))

(defun %collect-span-occurrences (ev occ-start span-days range-start range-end acc)
  ;; RRULE has already consumed this candidate (including COUNT). Excluding
  ;; its start suppresses all days of the occurrence without extending the rule.
  (let ((occ-dt (%occurrence-datetime ev occ-start)))
    (when (and (event-exdates ev)
               (member occ-dt (event-exdates ev) :test #'equalp))
      (return-from %collect-span-occurrences acc))
    (let* ((local-start (ics-datetime-date (ics-datetime-to-local occ-dt)))
           (occ-end (calendar-date-shift local-start (1- span-days)))
           (lo (if (>= (calendar-date-diff local-start range-start) 0) local-start range-start))
           (hi (if (<= (calendar-date-diff occ-end range-end) 0) occ-end range-end)))
      (when (<= (calendar-date-diff lo hi) 0)
        (loop for offset from 0 to (calendar-date-diff hi lo)
              for d = (calendar-date-shift lo offset) do
                (push (%clone-occurrence ev d occ-start) acc)))))
  acc)

(defun expand-event-occurrences (ev range-start range-end)
  "Expand EV (including RRULE and multi-day spans) over inclusive [RANGE-START, RANGE-END].
Returns a list of CALENDAR-EVENT occurrences with EVENT-OCCURRENCE-DATE set."
  (let ((dtstart (event-dtstart ev)))
    (unless dtstart (return-from expand-event-occurrences nil))
    (let* ((base-start (ics-datetime-date dtstart))
           (span (%event-span-days ev))
           (rule (event-rrule ev))
           (acc nil))
      (when (null rule)
        (return-from expand-event-occurrences
          (nreverse (%collect-span-occurrences ev base-start span range-start range-end nil))))
      (let* ((freq (ics-rrule-freq rule))
             (interval (max 1 (or (ics-rrule-interval rule) 1)))
             (max-count (ics-rrule-count rule))
             (until-dt (ics-rrule-until rule))
             (until-date (and until-dt (ics-datetime-date until-dt)))
             (byday (ics-rrule-byday rule))
             (emitted 0)
             (limit-steps 5000))
        (flet ((accept-occ (d)
                 (when (and until-date (> (calendar-date-diff d until-date) 0))
                   (return-from accept-occ :stop))
                 (when (and max-count (>= emitted max-count))
                   (return-from accept-occ :stop))
                 (incf emitted)
                 (when (> (calendar-date-diff d (calendar-date-shift range-end 1)) 0)
                   (return-from accept-occ :stop))
                 (setf acc (%collect-span-occurrences ev d span range-start range-end acc))
                 :continue))
          (ecase freq
            (:daily
             (let ((cur base-start))
               ;; Fast-forward if no COUNT and start is far before range-start
               (when (and (null max-count) (< (calendar-date-diff cur range-start) (- span)))
                 (let* ((gap (- (calendar-date-diff range-start cur) span))
                        (steps (max 0 (floor gap interval))))
                   (setf cur (calendar-date-shift cur (* steps interval)))))
               (dotimes (step limit-steps)
                 (when (eq :stop (accept-occ cur)) (return))
                 (setf cur (calendar-date-shift cur interval)))))
            (:weekly
             (if (null byday)
                 (let ((cur base-start)
                       (stride (* 7 interval)))
                   (when (and (null max-count) (< (calendar-date-diff cur range-start) (- span)))
                     (let* ((gap (- (calendar-date-diff range-start cur) span))
                            (steps (max 0 (floor gap stride))))
                       (setf cur (calendar-date-shift cur (* steps stride)))))
                   (dotimes (step limit-steps)
                     (when (eq :stop (accept-occ cur)) (return))
                     (setf cur (calendar-date-shift cur stride))))
                 ;; Weekly with BYDAY (e.g. MO,WE,FR)
                 (let* ((base-dow (calendar-day-of-week (calendar-date-year base-start)
                                                        (calendar-date-month base-start)
                                                        (calendar-date-day base-start)))
                        (week-sun (calendar-date-shift base-start (- base-dow)))
                        (stopped nil))
                   (dotimes (week limit-steps)
                     (when stopped (return))
                     (let ((ws (calendar-date-shift week-sun (* week 7 interval))))
                       (dolist (dow byday)
                         (let ((cand (calendar-date-shift ws dow)))
                           (when (>= (calendar-date-diff cand base-start) 0)
                             (when (eq :stop (accept-occ cand))
                               (setf stopped t)
                               (return))))))))))
            (:monthly
             (let ((by (calendar-date-year base-start))
                   (bm (calendar-date-month base-start))
                   (bd (calendar-date-day base-start)))
               (dotimes (step limit-steps)
                 (let* ((total (+ (* by 12) (1- bm) (* step interval)))
                        (ny (floor total 12))
                        (nm (1+ (mod total 12)))
                        (nd (min bd (calendar-days-in-month ny nm)))
                        (cand (make-calendar-date ny nm nd)))
                   (when (eq :stop (accept-occ cand)) (return))))))
            (:yearly
             (let ((by (calendar-date-year base-start))
                   (bm (calendar-date-month base-start))
                   (bd (calendar-date-day base-start)))
               (dotimes (step limit-steps)
                 (let* ((ny (+ by (* step interval)))
                        (nd (min bd (calendar-days-in-month ny bm)))
                        (cand (make-calendar-date ny bm nd)))
                   (when (eq :stop (accept-occ cand)) (return))))))))
        (nreverse acc)))))

;;; ---------------------------------------------------------------------------
;;; 6. Extensible Calendar Backend Protocol & Local .ics Store
;;; ---------------------------------------------------------------------------

(define-protocol calendar-backend-protocol
  "Pluggable calendar storage protocol (local RFC 5545 .ics now; CalDAV-ready later)."
  (:generic backend-name (backend) "Return display name of this calendar backend.")
  (:generic backend-read-only-p (backend) "Return T if BACKEND does not allow local writes.")
  (:generic backend-load-events (backend) "Load and return all base CALENDAR-EVENT objects.")
  (:generic backend-events-in-range (backend start-date end-date)
   "Return expanded CALENDAR-EVENT occurrences overlapping [START-DATE, END-DATE].")
  (:generic backend-save-event (backend event)
   "Persist EVENT (insert or update by UID) atomically and return EVENT.")
  (:generic backend-delete-event (backend target)
   "Delete one selected occurrence or a unique nonrecurring UID. Return T on success, NIL and a reason on refusal.")
  (:generic backend-delete-series (backend event)
   "Delete the entire recurring series in EVENT's own calendar only. Return T on success.")
  (:generic backend-sync (backend)
   "Synchronize with external or disk state and return reloaded events."))

(defclass calendar-backend ()
  ((name :initarg :name :initform "Calendar" :reader backend-name)
   (read-only-p :initarg :read-only-p :initform nil :reader backend-read-only-p)))

(defclass local-ics-backend (calendar-backend)
  ((directory :initarg :directory :initform nil :accessor backend-directory)
   (events :initform nil :accessor %backend-cached-events)
   (loaded-p :initform nil :accessor %backend-loaded-p)
   (default-file :initarg :default-file :initform "personal.ics" :reader %backend-default-file))
  (:default-initargs :name "Local .ics Store"))

(defun make-local-ics-backend (&key directory (name "Local .ics Store") (default-file "personal.ics"))
  (make-instance 'local-ics-backend :directory directory :name name :default-file default-file))

(defun %effective-backend-dir (backend)
  (uiop:ensure-directory-pathname (or (backend-directory backend) (resolve-calendar-directory))))

(defun %default-ics-path (backend)
  (merge-pathnames (%backend-default-file backend) (%effective-backend-dir backend)))

(defun %list-ics-files (dir)
  (when (probe-file dir)
    (sort (remove-if-not (lambda (p)
                           (and (equalp (pathname-type p) "ics")
                                (let ((name (pathname-name p)))
                                  (and (stringp name) (plusp (length name))
                                       (char/= (char name 0) #\.)))))
                         (uiop:directory-files dir))
          #'string< :key #'namestring)))

(defmethod backend-load-events ((backend local-ics-backend))
  (let* ((dir (%effective-backend-dir backend))
         (mirrors-dir (resolve-calendar-mirrors-directory dir))
         (all nil))
    (dolist (file (%list-ics-files dir))
      (handler-case
          (setf all (nconc all (parse-ics-file file :read-only-p (backend-read-only-p backend))))
        (error () nil)))
    (dolist (file (%list-ics-files mirrors-dir))
      (handler-case
          (setf all (nconc all (parse-ics-file file :read-only-p t)))
        (error () nil)))
    (setf (%backend-cached-events backend) all
          (%backend-loaded-p backend) t)
    all))

(defun %event-sort-key (ev)
  (let ((dt (ics-datetime-to-local (event-dtstart ev))))
    (if (or (null dt) (ics-datetime-all-day-p dt))
        -1
        (+ (* (ics-datetime-hour dt) 60) (ics-datetime-minute dt)))))

(defmethod backend-events-in-range ((backend local-ics-backend) start-date end-date)
  (let ((base (if (%backend-loaded-p backend)
                  (%backend-cached-events backend)
                  (backend-load-events backend)))
        (out nil))
    (dolist (ev base)
      (setf out (nconc out (expand-event-occurrences ev start-date end-date))))
    (sort out (lambda (a b)
                (let ((ka (calendar-date-key (event-occurrence-date a)))
                      (kb (calendar-date-key (event-occurrence-date b))))
                  (if (/= ka kb)
                      (< ka kb)
                      (let ((ta (%event-sort-key a))
                            (tb (%event-sort-key b)))
                        (if (/= ta tb)
                            (< ta tb)
                            (string-lessp (event-summary a) (event-summary b))))))))))

(defun %editable-rrule-p (value)
  ;; Import is deliberately lenient. A write must not assume an ordinal
  ;; BYDAY, an unknown constraint or a malformed count was understood.
  ;; Compare the fields we can actually represent, independent of order.
  (flet ((parts (s)
           (sort (loop for part in (%split-char (string-upcase s) #\;)
                       unless (equal part "INTERVAL=1")
                         collect (if (uiop:string-prefix-p "BYDAY=" part)
                                     (format nil "BYDAY=~{~A~^,~}"
                                             (sort (%split-char (subseq part 6) #\,) #'string<))
                                     part))
                 #'string<)))
    (let ((rule (parse-ics-rrule value)))
      (and rule (or (null (ics-rrule-byday rule)) (eq :weekly (ics-rrule-freq rule)))
           (not (and (ics-rrule-count rule) (ics-rrule-until rule)))
           (equal (parts value) (parts (format-ics-rrule rule)))))))

;;; The parser intentionally presents a subset of iCalendar. Never serialize
;;; that projection over a user's other events, time zones or alarm components.
;;; Find an unambiguous VEVENT by UID, preserving the original physical lines.
(defun %event-region (text uid)
  "Return BEGIN start, BEGIN end, END end, recurring-p and VCALENDAR insertion point."
  (let (stack start body ids rule unsupported region insert)
    (%map-ics-lines
     (lambda (line from to)
       (multiple-value-bind (name params value) (%parse-content-line line)
         (declare (ignore params))
         (cond
           ((equal name "BEGIN")
            (let ((component (string-upcase (string-trim '(#\Space #\Tab) value))))
              (when (and (null stack) (or insert (not (equal component "VCALENDAR"))))
                (error "Expected one VCALENDAR."))
              (when (equal component "VEVENT")
                (unless (equal stack '("VCALENDAR")) (error "Unexpected nested event."))
                (setf start from body to ids nil rule nil unsupported nil))
              (push component stack)))
           ((equal name "END")
            (unless (and stack (string-equal (first stack) (string-trim '(#\Space #\Tab) value)))
              (error "Mismatched calendar component."))
            (when (and (equal (first stack) "VEVENT") (member uid ids :test #'string=))
              (when (or region (rest ids) unsupported)
                (error "Ambiguous UID or unsupported recurrence. Original calendar kept."))
              (setf region (list start body to rule)))
            (when (equal stack '("VCALENDAR")) (setf insert from))
            (pop stack))
           ((equal (first stack) "VEVENT")
            (cond ((equal name "UID") (push (string-trim '(#\Space #\Tab) value) ids))
                  ((equal name "RRULE")
                   (when (or rule (not (%editable-rrule-p value))) (setf unsupported t))
                   (setf rule t))
                  ((member name '("RDATE" "EXRULE" "RECURRENCE-ID") :test #'equal)
                   (setf unsupported t)))))))
     text)
    (unless (and insert (null stack)) (error "Incomplete calendar. Original file kept."))
    (values (first region) (second region) (third region) (fourth region) insert)))

(defun %splice-ics (text from to replacement)
  (with-output-to-string (stream)
    (write-string text stream :end from)
    (write-string replacement stream)
    (write-string text stream :start to)))

(defun %insert-or-replace (text event calendar)
  (let* ((uid (event-uid event))
         (new (format-ics-calendar (list event) :calname calendar)))
    (if (null text) new
        (multiple-value-bind (start body end rule insert) (%event-region text uid)
          (declare (ignore body rule))
          (multiple-value-bind (a b c) (%event-region new uid)
            (declare (ignore b))
            (%splice-ics text (or start insert) (or end insert) (subseq new a c)))))))

(defmethod backend-save-event ((backend local-ics-backend) (ev calendar-event))
  (when (backend-read-only-p backend) (error "Calendar is read-only."))
  (when (event-read-only-p ev) (error "Mirrored calendar event is read-only."))
  (let* ((target (or (event-source-file ev) (%default-ics-path backend)))
         (cname (or (pathname-name target) "personal"))
         (original (%read-calendar-text target)))
    (when (and (%event-source-text ev) (not (equal original (%event-source-text ev))))
      (error "Calendar changed on disk. Reload before saving."))
    (let ((new (%insert-or-replace original ev cname)))
      (%write-ics-content-atomic target new :expected original)
      (setf (event-source-file ev) target
            (%event-source-text ev) new
            (event-calendar-name ev) cname))
    (backend-load-events backend)
    ev))

(defun %unique-single-event (files uid)
  ;; Compatibility for callers which supplied only a UID. Never guess which
  ;; calendar, or whether the caller meant a whole series.
  (let (match)
    (dolist (file files match)
      (let ((text (%read-calendar-text file)))
        (multiple-value-bind (start body end recurring) (%event-region text uid)
          (declare (ignore body end))
          (when start
            (when (or recurring match) (error "Select a specific event in its calendar."))
            (setf match (or (find uid (parse-ics-string text :source-file file)
                                  :test #'string= :key #'event-uid)
                            (error "Incomplete event.")))))))))

(defun %delete-local-event (backend target series-p)
  (handler-case
      (let* ((files (%list-ics-files (%effective-backend-dir backend)))
             (event (if (stringp target) (%unique-single-event files target) target))
             (path (and event (event-source-file event)))
             (text (and event (%event-source-text event))))
        (when (backend-read-only-p backend) (error "Calendar is read-only."))
        (when (and event (event-read-only-p event)) (error "Mirrored calendar event is read-only."))
        (unless (and text (member path files :test #'equal))
          (error "Event unavailable. Reload and select it again."))
        (multiple-value-bind (start body end recurring) (%event-region text (event-uid event))
          (unless (and start (eq recurring (not (null (event-rrule event)))))
            (error "Cannot identify the selected event."))
          (when (and series-p (not recurring)) (error "Select a recurring event."))
          (let ((new
                  (if (and recurring (not series-p))
                      (let* ((dt (%occurrence-datetime event (event-occurrence-start event)))
                             (crlf (char= #\Return (char text (- body 2))))
                             (eol (subseq text (- body (if crlf 2 1)) body))
                             (line (ics-fold-line (%exdate-line dt))))
                        (%splice-ics text body body (concatenate 'string line eol)))
                      (%splice-ics text start end ""))))
            (%write-ics-content-atomic path new :expected text)))
        (backend-load-events backend)
        t)
    (error (e) (values nil (princ-to-string e)))))

(defmethod backend-delete-event ((backend local-ics-backend) target)
  (%delete-local-event backend target nil))

(defmethod backend-delete-series ((backend local-ics-backend) (event calendar-event))
  (%delete-local-event backend event t))

(defmethod backend-sync ((backend local-ics-backend))
  (backend-load-events backend))
