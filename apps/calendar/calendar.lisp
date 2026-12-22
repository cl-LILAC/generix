;;;; Generix Calendar, Clock & Agenda + SilverBullet Daily Notes integration.
;;;;
;;;; Left pane:  Reusable ui-calendar-grid (with event dots) + Dark LCD World Clocks strip
;;;; Right pane: Selected Day Agenda (typed calendar-event presentations), inline
;;;;             + New Event composer, delete with ui-confirm-banner, event detail well,
;;;;             and [Open Daily Note] opening/creating SilverBullet Daily/YYYY-MM-DD.md.

(in-package #:generix.calendar)

;;; ---------------------------------------------------------------------------
;;; 1. World Clocks Presentation & Zero-Alloc LCD Widget
;;; ---------------------------------------------------------------------------

(defclass world-clock-zone ()
  ((label :initarg :label :initform "UTC" :reader zone-label)
   (offset-minutes :initarg :offset-minutes :initform 0 :reader zone-offset-minutes)
   (utc-p :initarg :utc-p :initform nil :reader zone-utc-p)))

(defun make-world-clock-zone (label offset-minutes &key utc-p)
  (make-instance 'world-clock-zone
    :label label
    :offset-minutes offset-minutes
    :utc-p (not (null utc-p))))

(define-presentation-type world-clock-zone (presentation-object)
  "A named timezone offset displayed in the Calendar World Clocks LCD strip.")

(defun %format-offset-label (offset-minutes)
  (let* ((sign (if (minusp offset-minutes) "-" "+"))
         (abs-m (abs offset-minutes))
         (h (floor abs-m 60))
         (m (mod abs-m 60)))
    (if (zerop m)
        (format nil "UTC~A~D" sign h)
        (format nil "UTC~A~D:~2,'0D" sign h m))))

(defun %format-time-in-offset (ut offset-minutes)
  "Return (VALUES HH:MM-STR YYYY-MM-DD-STR) for universal time UT at OFFSET-MINUTES east of UTC."
  ;; Common Lisp decode-universal-time time-zone is hours WEST of UTC.
  (let ((cl-tz (/ (- offset-minutes) 60)))
    (multiple-value-bind (sec min hr day month year) (decode-universal-time ut cl-tz)
      (declare (ignore sec))
      (values (format nil "~2,'0D:~2,'0D" hr min)
              (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))))

(defmethod present-object ((z world-clock-zone))
  (values 'world-clock-zone
          (format nil "~A (~A)" (zone-label z) (%format-offset-label (zone-offset-minutes z)))))

(defmethod inspect-object ((z world-clock-zone) (body generix.apps::item-list))
  (multiple-value-bind (tstr dstr) (%format-time-in-offset (get-universal-time) (zone-offset-minutes z))
    (generix.apps::show-rows body
      (list (format nil "Zone: ~A" (zone-label z))
            (format nil "Offset: ~A (~D min)" (%format-offset-label (zone-offset-minutes z))
                    (zone-offset-minutes z))
            (format nil "Current Time: ~A  (~A)" tstr dstr)))))

(defparameter *world-clock-zones*
  (list (make-world-clock-zone "UTC" 0 :utc-p t)
        (make-world-clock-zone "London" 0)
        (make-world-clock-zone "Tokyo" 540)
        (make-world-clock-zone "Pacific" -480))
  "Default world clock zones shown alongside local time in the Calendar World Clocks strip.")

(define-setting :calendar-world-clocks (or list simple-vector)
  #(#("UTC" 0 t) #("London" 0 nil) #("Tokyo" 540 nil) #("Pacific" -480 nil))
  "Sequence of (LABEL OFFSET-MINUTES UTC-P) world clock specs shown in Calendar.")

(defun %resolve-world-clock-zones ()
  (let ((cfg (setting-value :calendar-world-clocks)))
    (if (and (or (listp cfg) (vectorp cfg)) (plusp (length cfg)))
        (loop for spec in (coerce cfg 'list)
              collect (cond
                        ((typep spec 'world-clock-zone) spec)
                        ((consp spec)
                         (make-world-clock-zone (first spec) (or (second spec) 0)
                                                :utc-p (third spec)))
                        ((and (vectorp spec) (>= (length spec) 2))
                         (make-world-clock-zone (aref spec 0) (or (aref spec 1) 0)
                                                :utc-p (and (> (length spec) 2) (aref spec 2))))
                        (t (make-world-clock-zone "UTC" 0 :utc-p t))))
        *world-clock-zones*)))

(defparameter +weekday-long-names+
  #("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(defparameter +month-short-names+
  #("" "Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defparameter +month-long-names+
  #("" "January" "February" "March" "April" "May" "June"
    "July" "August" "September" "October" "November" "December"))

(defclass ui-world-clocks (ui-node)
  ((zones :initarg :zones :initform nil :accessor world-clocks-zones)
   (last-minute :initform -1 :accessor %wc-last-minute)
   (local-time-str :initform "00:00" :accessor %wc-local-time)
   (local-meta-str :initform "" :accessor %wc-local-meta)
   (zone-rows :initform #() :accessor %wc-zone-rows))
  (:default-initargs :min-w 268 :min-h 116 :focusable-p nil))

(defun world-clocks-refresh (widget &key force (universal-time (get-universal-time)))
  "Recompute cached clock strings when the minute ticks (or when FORCE is true)."
  (let ((minute-bucket (floor universal-time 60)))
    (when (or force (/= minute-bucket (%wc-last-minute widget)))
      (setf (%wc-last-minute widget) minute-bucket)
      (multiple-value-bind (sec min hr day month year dow dst-p tz-west)
          (decode-universal-time universal-time)
        (declare (ignore sec dow))
        (let* ((local-off-min (round (* (- (- tz-west (if dst-p 1 0))) 60)))
               (cal-dow (calendar-day-of-week year month day))
               (local-date (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))
               (zones (or (world-clocks-zones widget) (%resolve-world-clock-zones)))
               (rows (make-array (length zones))))
          (setf (%wc-local-time widget) (format nil "~2,'0D:~2,'0D" hr min)
                (%wc-local-meta widget)
                (format nil "~A, ~A ~D  (~A)"
                        (subseq (svref +weekday-long-names+ cal-dow) 0 3)
                        (svref +month-short-names+ month) day
                        (%format-offset-label local-off-min)))
          (loop for z in zones for i from 0 do
            (multiple-value-bind (zt zd) (%format-time-in-offset universal-time (zone-offset-minutes z))
              (let ((day-tag (cond ((string> zd local-date) " +1d")
                                   ((string< zd local-date) " -1d")
                                   (t ""))))
                (setf (svref rows i)
                      (list z (zone-label z) (concatenate 'string zt day-tag)
                            (%format-offset-label (zone-offset-minutes z)))))))
          (setf (%wc-zone-rows widget) rows)
          (ui-invalidate widget)
          t)))))

(defmethod initialize-instance :after ((w ui-world-clocks) &key)
  (unless (world-clocks-zones w)
    (setf (world-clocks-zones w) (%resolve-world-clock-zones)))
  (world-clocks-refresh w :force t))

(defmethod ui-measure ((w ui-world-clocks) width height)
  (declare (ignore height))
  (let* ((n (length (%wc-zone-rows w)))
         (grid-rows (max 1 (ceiling n 2))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (+ 54 (* grid-rows 30))))))

(defmethod ui-render ((w ui-world-clocks) c theme root)
  ;; Strictly zero allocations: paints only pre-cached strings inside dark sunken LCD well.
  (let* ((x (ui-draw-x w root)) (y (ui-draw-y w root))
         (ww (ui-w w)) (wh (ui-h w))
         (r (theme-chrome-ramp theme))
         (rows (%wc-zone-rows w))
         (count (length rows)))
    (paint-bevel c x y ww wh (theme-well-base theme) (bevel-ramp-hi r) (bevel-ramp-lo r)
                 :bevel 2 :sunken-p t)
    (with-widget-clip (c (+ x 4) (+ y 4) (max 0 (- ww 8)) (max 0 (- wh 8)))
      ;; Top local clock header strip
      (canvas-draw-text c "LOCAL CLOCK" (+ x 8) (+ y 6) (theme-muted-fg theme) :font :mono-small)
      (canvas-draw-text c (%wc-local-time w) (+ x 8) (+ y 20) (theme-ok-fg theme) :font :mono-bold)
      (let ((mx (+ x 76)))
        (when (< mx (+ x ww -12))
          (canvas-draw-text c (%wc-local-meta w) mx (+ y 22) (theme-well-fg theme) :font :mono-small)))
      ;; Subtle etched divider
      (canvas-fill-rect c (+ x 8) (+ y 42) (max 0 (- ww 16)) 1 (theme-hairline theme))
      ;; 2-column world clock cells inside the dark well
      (when (plusp count)
        (let* ((cols 2)
               (cell-w (max 60 (floor (- ww 16) cols)))
               (base-y (+ y 48)))
          (dotimes (i count)
            (let* ((entry (svref rows i))
                   (lbl (second entry))
                   (tstr (third entry))
                   (ostr (fourth entry))
                   (col (mod i cols))
                   (row (floor i cols))
                   (cx (+ x 8 (* col cell-w)))
                   (cy (+ base-y (* row 30))))
              (when (< (+ cy 24) (+ y wh))
                (canvas-fill-rect c cx cy (max 4 (- cell-w 6)) 26 (theme-gutter-bg theme))
                (canvas-draw-text c lbl (+ cx 5) (+ cy 2) (theme-syn-kw theme) :font :mono-small)
                (canvas-draw-text c ostr (+ cx (max 5 (- cell-w 10 (measure-text ostr :font :mono-small))))
                                  (+ cy 2) (theme-muted-fg theme) :font :mono-small)
                (canvas-draw-text c tstr (+ cx 5) (+ cy 13) (theme-syn-num theme) :font :mono-small)))))))))

;;; ---------------------------------------------------------------------------
;;; 2. SilverBullet Daily Notes Integration
;;; ---------------------------------------------------------------------------

(defvar *daily-notes-directory* nil
  "Optional dynamic/test override for SilverBullet Daily Notes directory.
When NIL, uses :CALENDAR-DAILY-NOTES-DIR or ~/Documents/SilverBulletAiMemory/Daily/.")

(define-setting :calendar-daily-notes-dir (or null string pathname) nil
  "Directory for SilverBullet Daily Notes (YYYY-MM-DD.md). Defaults to ~/Documents/SilverBulletAiMemory/Daily/.")

(defvar *daily-note-open-fn* nil
  "Optional hook (PATH DATE CREATED-P) called when opening a Daily Note.
When NIL, opens PATH via the canonical Generix EDIT-SOURCE command.")

(defun resolve-daily-notes-directory ()
  "Return the ensured directory pathname for SilverBullet Daily Notes."
  (let ((override (or *daily-notes-directory* (setting-value :calendar-daily-notes-dir))))
    (uiop:ensure-directory-pathname
     (or override
         (merge-pathnames "Documents/SilverBulletAiMemory/Daily/" (user-homedir-pathname))))))

(defun daily-note-path (date &key (directory (resolve-daily-notes-directory)))
  "Return the pathname <DIRECTORY>/YYYY-MM-DD.md for CALENDAR-DATE DATE."
  (let ((iso (if (typep date 'calendar-date) (calendar-date-iso date) (princ-to-string date))))
    (merge-pathnames (format nil "~A.md" iso) (uiop:ensure-directory-pathname directory))))

(defun %format-long-date (date)
  (let ((dow (calendar-day-of-week (calendar-date-year date)
                                   (calendar-date-month date)
                                   (calendar-date-day date))))
    (format nil "~A, ~A ~D, ~D"
            (svref +weekday-long-names+ dow)
            (svref +month-long-names+ (calendar-date-month date))
            (calendar-date-day date)
            (calendar-date-year date))))

(defun %render-daily-note-template (date events)
  (let ((iso (calendar-date-iso date)))
    (with-output-to-string (out)
      (format out "---~%")
      (format out "tags: daily~%")
      (format out "date: ~A~%" iso)
      (format out "---~%")
      (format out "# ~A — ~A~%~%" iso (%format-long-date date))
      (format out "## Agenda~%")
      (if events
          (dolist (ev events)
            (format out "- ~A ~A~@[ (~A)~]~%"
                    (event-time-range-label ev)
                    (event-summary ev)
                    (and (plusp (length (event-location ev))) (event-location ev))))
          (format out "- (no scheduled events)~%"))
      (format out "~%## Notes~%~%"))))

(defun %create-daily-note (path content)
  "Publish a complete private file only if PATH is still free."
  (let ((target (sb-ext:native-namestring path)))
    (multiple-value-bind (fd temp) (sb-posix:mkstemp (concatenate 'string target ".XXXXXX"))
      (unwind-protect
           (progn
             (with-open-stream (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8))
               (setf fd nil)
               (write-string content out))
             ;; A synchronizer or a second Calendar may have won while we
             ;; rendered. Unlike rename, link cannot replace the winner.
             (handler-case
                 (progn (sb-posix:link temp target) t)
               (sb-posix:syscall-error (e)
                 (unless (and (= (sb-posix:syscall-errno e) sb-posix:eexist)
                              (probe-file path))
                   (error e))
                 nil)))
        (when fd (ignore-errors (sb-posix:close fd)))
        (sb-posix:unlink temp)))))

(defun ensure-daily-note (date &key (directory (resolve-daily-notes-directory)) events)
  "Create a missing Daily/YYYY-MM-DD.md with SilverBullet frontmatter.
Return (VALUES PATHNAME CREATED-P). Never replace an existing note."
  (let* ((d (if (typep date 'calendar-date) date (calendar-date-today)))
         (path (daily-note-path d :directory (uiop:ensure-directory-pathname directory))))
    (when (probe-file path)
      (return-from ensure-daily-note (values path nil)))
    (ensure-directories-exist path)
    (values path (%create-daily-note path (%render-daily-note-template d events)))))

(defun open-daily-note (date &key (directory (resolve-daily-notes-directory)) events)
  "Create (if missing) and open the SilverBullet Daily Note for DATE in Generix Editor/Workbench.
Returns (VALUES PATHNAME CREATED-P EDITOR-RESULT)."
  (multiple-value-bind (path created-p) (ensure-daily-note date :directory directory :events events)
    (let ((opened
            (cond
              ((functionp *daily-note-open-fn*)
               (funcall *daily-note-open-fn* path date created-p))
              ((and (symbolp *daily-note-open-fn*) (fboundp *daily-note-open-fn*))
               (funcall *daily-note-open-fn* path date created-p))
              (generix.session:*active-session*
               (invoke-command 'edit-source path))
              (t nil))))
      (values path created-p opened))))

;;; ---------------------------------------------------------------------------
;;; 3. Inspection & Agentic Serialization for Calendar Domain Presentations
;;; ---------------------------------------------------------------------------

(defmethod inspect-object ((d calendar-date) (body generix.apps::item-list))
  (let* ((note (daily-note-path d))
         (exists (not (null (probe-file note)))))
    (generix.apps::show-rows body
      (list (format nil "Date: ~A (~A)" (calendar-date-iso d) (%format-long-date d))
            (format nil "Year: ~D   Month: ~D   Day: ~D"
                    (calendar-date-year d) (calendar-date-month d) (calendar-date-day d))
            (format nil "Daily Note: ~A (~A)"
                    (namestring note) (if exists "exists" "not yet created"))))))

(defmethod inspect-object ((ev calendar-event) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Summary: ~A" (event-summary ev))
          (format nil "Date: ~A   Time: ~A"
                  (calendar-date-iso (or (event-occurrence-date ev) (ics-datetime-date (event-dtstart ev))))
                  (event-time-range-label ev))
          (format nil "UID: ~A" (event-uid ev))
          (format nil "Location: ~A" (if (plusp (length (event-location ev))) (event-location ev) "(none)"))
          (format nil "Recurrence: ~A" (if (event-rrule ev) (format-ics-rrule (event-rrule ev)) "(single)"))
          (format nil "Categories: ~A" (if (event-categories ev)
                                           (format nil "~{~A~^, ~}" (event-categories ev))
                                           "(none)"))
          (format nil "Calendar: ~A (~A)~@[ [read-only mirror]~]" (event-calendar-name ev)
                  (or (and (event-source-file ev) (namestring (event-source-file ev))) "(in-memory)")
                  (event-read-only-p ev))
          (format nil "Notes: ~A" (if (plusp (length (event-description ev))) (event-description ev) "(none)")))))

(define-presentation-type calendar-store (presentation-object)
  "A pluggable calendar backend store implementing CALENDAR-BACKEND-PROTOCOL.")

(defmethod present-object ((b local-ics-backend))
  (values 'calendar-store
          (format nil "~A (~D events)" (backend-name b) (length (%backend-cached-events b)))))

(defmethod inspect-object ((b local-ics-backend) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Backend: ~A" (backend-name b))
          (format nil "Directory: ~A" (namestring (%effective-backend-dir b)))
          (format nil "Events loaded: ~D" (length (%backend-cached-events b)))
          (format nil "Read-only: ~A" (if (backend-read-only-p b) "yes" "no")))))

(defmethod generix.agentic:serialize-for-agent ((d calendar-date) &key (detail-level :standard))
  (declare (ignore detail-level))
  (let* ((note (daily-note-path d))
         (exists (not (null (probe-file note)))))
    (generix.agentic:make-context-packet
     :calendar-date
     (calendar-date-iso d)
     :fields (generix.agentic:context-fields
              "Date" (calendar-date-iso d)
              "Formatted" (%format-long-date d)
              "Daily Note" (namestring note)
              "Daily Note Exists" (if exists "yes" "no")))))

(defmethod generix.agentic:serialize-for-agent ((ev calendar-event) &key (detail-level :standard))
  (let ((body (when (and (not (eq detail-level :brief))
                         (plusp (length (event-description ev))))
                (event-description ev))))
    (generix.agentic:make-context-packet
     :calendar-event
     (event-summary ev)
     :fields (generix.agentic:context-fields
              "Date" (calendar-date-iso (or (event-occurrence-date ev) (ics-datetime-date (event-dtstart ev))))
              "Time" (event-time-range-label ev)
              "Location" (and (plusp (length (event-location ev))) (event-location ev))
              "Recurrence" (and (event-rrule ev) (format-ics-rrule (event-rrule ev)))
              "Calendar" (event-calendar-name ev)
              "Read-Only" (and (event-read-only-p ev) "yes (mirror)")
              "Categories" (and (event-categories ev) (format nil "~{~A~^, ~}" (event-categories ev)))
              "UID" (event-uid ev))
     :body body)))

(defmethod generix.agentic:serialize-for-agent ((b local-ics-backend) &key (detail-level :standard))
  (declare (ignore detail-level))
  (generix.agentic:make-context-packet
   :calendar-store
   (backend-name b)
   :fields (generix.agentic:context-fields
            "Directory" (namestring (%effective-backend-dir b))
            "Events" (format nil "~D" (length (%backend-cached-events b)))
            "Read-Only" (if (backend-read-only-p b) "yes" "no"))))

(defmethod generix.agentic:serialize-for-agent ((z world-clock-zone) &key (detail-level :standard))
  (declare (ignore detail-level))
  (multiple-value-bind (tstr dstr) (%format-time-in-offset (get-universal-time) (zone-offset-minutes z))
    (generix.agentic:make-context-packet
     :world-clock-zone
     (zone-label z)
     :fields (generix.agentic:context-fields
              "Zone" (zone-label z)
              "Offset" (%format-offset-label (zone-offset-minutes z))
              "Time" tstr
              "Date" dstr))))

;;; ---------------------------------------------------------------------------
;;; 4. Calendar & Agenda Application (ui-window-app)
;;; ---------------------------------------------------------------------------

(defvar *active-calendars* nil
  "Live CALENDAR-APP instances participating in throttled interactive clock ticks.")

(defvar *calendar-window* nil
  "Singleton primary Calendar window reference for Front Panel toggle.")

(defun %parse-hhmm (text)
  "Parse \"HH:MM\" or \"H:MM\" into (VALUES HOUR MINUTE) or NIL if blank/invalid."
  (let ((s (string-trim '(#\Space #\Tab) (or text ""))))
    (when (plusp (length s))
      (let ((colon (position #\: s)))
        (when colon
          (let ((h (parse-integer (subseq s 0 colon) :junk-allowed t))
                (m (parse-integer (subseq s (1+ colon)) :junk-allowed t)))
            (when (and h m (<= 0 h 23) (<= 0 m 59))
              (values h m))))))))

(defclass calendar-app (ui-window-app)
  ((backend :initarg :backend :initform (make-local-ics-backend) :accessor calendar-app-backend)
   (grid :reader calendar-app-grid)
   (world-clocks :reader %cal-world-clocks)
   (day-title-label :reader %cal-day-title-label)
   (day-meta-label :reader %cal-day-meta-label)
   (agenda-table :reader %cal-agenda-table)
   (day-events :initform nil :accessor calendar-app-events)
   (confirm-banner :reader %cal-confirm-banner)
   ;; Inline + New Event composer widgets
   (composer-box :reader %cal-composer-box)
   (title-input :reader %cal-title-input)
   (start-input :reader %cal-start-input)
   (end-input :reader %cal-end-input)
   (repeat-btn :reader %cal-repeat-btn)
   (repeat-freq :initform nil :accessor %cal-repeat-freq)
   (location-input :reader %cal-location-input)
   (notes-input :reader %cal-notes-input)
   (composer-status :reader %cal-composer-status)
   ;; Event detail well labels
   (detail-summary :reader %cal-detail-summary)
   (detail-time :reader %cal-detail-time)
   (detail-meta :reader %cal-detail-meta)
   (detail-notes :reader %cal-detail-notes)
   ;; Top status banner (inside dark well)
   (status-label :reader %cal-status-label))
  (:default-initargs :title "Calendar & Agenda"))

(defun calendar-app-selected-date (app)
  (ui-value (calendar-app-grid app)))

(defun calendar-app-selected-event (app)
  (ui-value (%cal-agenda-table app)))

(defun %same-occurrence-p (a b)
  (and (typep a 'calendar-event) (typep b 'calendar-event)
       (equal (event-source-file a) (event-source-file b))
       (string= (event-uid a) (event-uid b))
       (calendar-date-equal (event-occurrence-start a) (event-occurrence-start b))))

(defun %update-event-detail (app)
  (let* ((ev (calendar-app-selected-event app))
         (read-only (and (typep ev 'calendar-event) (event-read-only-p ev)))
         (recurring (and (typep ev 'calendar-event) (not read-only) (event-rrule ev)))
         (root (ui-app-root app))
         (del-btn (ui-find-node root :btn-delete-event))
         (series (ui-find-node root :btn-delete-series)))
    (when del-btn
      (setf (ui-visible-p del-btn) (not read-only)
            (ui-label-text del-btn) (if recurring "Skip once [d]" "Delete [d]")))
    (when series
      (setf (ui-visible-p series) (not (null recurring))))
    (if (typep ev 'calendar-event)
        (setf (ui-label-text (%cal-detail-summary app)) (event-summary ev)
              (ui-label-text (%cal-detail-time app))
              (format nil "~A  |  ~A~@[  |  ~A~]"
                      (calendar-date-iso (or (event-occurrence-date ev)
                                             (ics-datetime-date (ics-datetime-to-local (event-dtstart ev)))))
                      (event-time-range-label ev)
                      (cond ((event-rrule ev) (format-ics-rrule (event-rrule ev)))
                            ((event-mirror-recurring-p ev) "Recurring (mirror)")
                            (t nil)))
              (ui-label-text (%cal-detail-meta app))
              (format nil "Loc: ~A  |  Cal: ~A~@[ (mirror)~]~@[  |  Tags: ~{~A~^, ~}~]"
                      (if (plusp (length (event-location ev))) (event-location ev) "-")
                      (event-calendar-name ev)
                      read-only
                      (event-categories ev))
              (ui-label-text (%cal-detail-notes app))
              (if (plusp (length (event-description ev)))
                  (substitute #\Space #\Newline (event-description ev))
                  "(no notes)"))
        (setf (ui-label-text (%cal-detail-summary app)) "No event selected"
              (ui-label-text (%cal-detail-time app)) "Press [c] or [+ New Event] to schedule, [n] or double-click date for Daily Note"
              (ui-label-text (%cal-detail-meta app)) ""
              (ui-label-text (%cal-detail-notes app)) ""))))

(defun %rebuild-month-markers (app)
  (let* ((grid (calendar-app-grid app))
         (y (calendar-year grid))
         (m (calendar-month grid))
         ;; Cover the full 6-week visible grid (leading & trailing adjacent-month days)
         (range-start (calendar-date-shift (make-calendar-date y m 1) -7))
         (range-end (calendar-date-shift (make-calendar-date y m (calendar-days-in-month y m)) 14))
         (occs (backend-events-in-range (calendar-app-backend app) range-start range-end))
         (table (make-hash-table :test #'eql))
         (theme (active-theme)))
    (dolist (ev occs)
      (let* ((d (event-occurrence-date ev))
             (key (calendar-date-key d))
             (col (theme-role-color theme (or (event-color-role ev) :ok))))
        (push col (gethash key table))))
    (maphash (lambda (k v) (setf (gethash k table) (nreverse v))) table)
    (calendar-set-day-markers grid table)))

(defun calendar-iso-week-number (date)
  "Return the ISO-8601 week number (1..53) for CALENDAR-DATE."
  (let* ((y (calendar-date-year date))
         (m (calendar-date-month date))
         (d (calendar-date-day date))
         ;; Shift to Thursday of the same ISO week (Monday=1..Sunday=7)
         (dow0 (calendar-day-of-week y m d))
         (iso-dow (if (zerop dow0) 7 dow0))
         (thu (calendar-date-shift date (- 4 iso-dow)))
         (thu-year (calendar-date-year thu))
         (jan1 (make-calendar-date thu-year 1 1))
         (doy (1+ (calendar-date-diff thu jan1))))
    (1+ (floor (1- doy) 7))))

(defun %format-long-date-with-week (date)
  (format nil "~A   |   W~2,'0D" (%format-long-date date) (calendar-iso-week-number date)))

(defun %refresh-day-agenda (app)
  (let* ((date (calendar-app-selected-date app))
         (evs (backend-events-in-range (calendar-app-backend app) date date))
         (note-path (daily-note-path date))
         (note-exists (not (null (probe-file note-path))))
         (tbl (%cal-agenda-table app))
         (previous (ui-value tbl)))
    (setf (calendar-app-events app) evs
          (ui-label-text (%cal-day-title-label app)) (%format-long-date-with-week date)
          (ui-label-text (%cal-day-meta-label app))
          (format nil "~D event~:P   |   Daily/~A.md (~A)"
                  (length evs) (calendar-date-iso date) (if note-exists "exists" "new"))
          (label-color-role (%cal-day-meta-label app)) (if note-exists :ok :muted)
          (ui-rows tbl)
          (mapcar (lambda (ev)
                    (list ev
                          (event-time-range-label ev)
                          (if (or (event-rrule ev) (event-mirror-recurring-p ev))
                              (concatenate 'string (event-summary ev) " [R]")
                              (event-summary ev))
                          (if (plusp (length (event-location ev))) (event-location ev) "-")
                          (event-calendar-name ev)))
                  evs))
    (setf (ui-value tbl)
          (or (find previous evs :test #'%same-occurrence-p)
              (first evs)))
    (%update-event-detail app)))

(defun calendar-app-refresh (app &key reload)
  "Reload .ics events (when RELOAD is true), recompute month dots, and refresh the selected day agenda."
  (when reload
    (backend-load-events (calendar-app-backend app)))
  (%rebuild-month-markers app)
  (%refresh-day-agenda app)
  (let ((count (length (%backend-cached-events (calendar-app-backend app))))
        (mirror-msg (calendar-mirror-status-summary)))
    (setf (ui-label-text (%cal-status-label app))
          (format nil "Store: ~A  (~D base event~:P)~@[  |  ~A~]"
                  (backend-name (calendar-app-backend app)) count mirror-msg)))
  app)

(defun calendar-app-sync-mirrors (app)
  "Trigger an asynchronous refresh of configured read-only remote .ics mirrors for APP."
  (let* ((backend (calendar-app-backend app))
         (dir (if (typep backend 'local-ics-backend)
                  (%effective-backend-dir backend)
                  (resolve-calendar-directory)))
         (state (sync-calendar-mirrors :async t :directory dir)))
    (when (eq state :started)
      (setf (ui-label-text (%cal-status-label app)) "Syncing calendar mirrors..."))
    state))

(defun calendar-app-select-date (app date)
  "Select DATE in APP's calendar grid and refresh the agenda."
  (calendar-select-date (calendar-app-grid app) date :notify t)
  app)

(defun calendar-app-open-composer (app &key (open t))
  "Show or hide the inline + New Event composer in APP."
  (let ((box (%cal-composer-box app)))
    (setf (ui-visible-p box) (not (null open)))
    (when open
      (setf (ui-value (%cal-title-input app)) ""
            (ui-value (%cal-start-input app)) "09:00"
            (ui-value (%cal-end-input app)) "10:00"
            (ui-value (%cal-location-input app)) ""
            (ui-value (%cal-notes-input app)) ""
            (%cal-repeat-freq app) nil
            (ui-value (%cal-repeat-btn app)) nil
            (ui-label-text (%cal-composer-status app)) "Enter title & optional HH:MM times (blank start = all-day)")
      (let ((root (ui-app-root app)))
        (when root (ui-focus root (%cal-title-input app)))))
    (ui-invalidate (ui-app-root app) :layout t)
    app))

(defun calendar-app-save-composer-event (app)
  "Validate composer inputs, persist a new VEVENT atomically to personal.ics, and refresh APP."
  (let* ((title (string-trim '(#\Space #\Tab) (ui-value (%cal-title-input app))))
         (start-str (string-trim '(#\Space #\Tab) (ui-value (%cal-start-input app))))
         (end-str (string-trim '(#\Space #\Tab) (ui-value (%cal-end-input app))))
         (loc (string-trim '(#\Space #\Tab) (ui-value (%cal-location-input app))))
         (notes (string-trim '(#\Space #\Tab) (ui-value (%cal-notes-input app))))
         (date (calendar-app-selected-date app))
         (y (calendar-date-year date))
         (m (calendar-date-month date))
         (d (calendar-date-day date)))
    (when (zerop (length title))
      (setf (ui-label-text (%cal-composer-status app)) "Title is required.")
      (return-from calendar-app-save-composer-event nil))
    (multiple-value-bind (dtstart dtend)
        (if (zerop (length start-str))
            (let ((next-d (calendar-date-shift date 1)))
              (values (make-ics-datetime y m d :all-day-p t)
                      (make-ics-datetime (calendar-date-year next-d)
                                         (calendar-date-month next-d)
                                         (calendar-date-day next-d)
                                         :all-day-p t)))
            (multiple-value-bind (sh sm) (%parse-hhmm start-str)
              (unless sh
                (setf (ui-label-text (%cal-composer-status app)) "Start must be HH:MM (or blank for all-day).")
                (return-from calendar-app-save-composer-event nil))
              (multiple-value-bind (eh em) (%parse-hhmm end-str)
                (values (make-ics-datetime y m d :hour sh :minute sm)
                        (if eh
                            (make-ics-datetime y m d :hour eh :minute em)
                            (make-ics-datetime y m d :hour (min 23 (1+ sh)) :minute sm))))))
      (let* ((freq (%cal-repeat-freq app))
             (rrule (when freq (make-ics-rrule :freq freq :interval 1)))
             (ev (make-calendar-event :summary title
                                      :dtstart dtstart
                                      :dtend dtend
                                      :location loc
                                      :description notes
                                      :rrule rrule
                                      :calendar-name "personal")))
        (handler-case (backend-save-event (calendar-app-backend app) ev)
          (error (e)
            (setf (ui-label-text (%cal-composer-status app)) (format nil "Save failed. ~A" e))
            (return-from calendar-app-save-composer-event nil)))
        (calendar-app-open-composer app :open nil)
        (calendar-app-refresh app :reload nil)
        (setf (ui-value (%cal-agenda-table app))
              (or (find ev (calendar-app-events app) :test #'%same-occurrence-p)
                  (first (calendar-app-events app))))
        (%update-event-detail app)
        (setf (ui-label-text (%cal-status-label app))
              (format nil "Saved \"~A\" to personal.ics" title))
        (ui-play-sound :click)
        ev))))

(defun calendar-app-delete-selected-event (app &key confirm (scope :occurrence))
  "Delete only the selected occurrence unless SCOPE is explicitly :SERIES.
With CONFIRM, ask first and reject a selection change while the banner is open."
  (check-type scope (member :occurrence :series))
  (let* ((ev (calendar-app-selected-event app))
         (backend (calendar-app-backend app))
         (status (%cal-status-label app))
         (series-p (eq scope :series)))
    (unless (and (typep ev 'calendar-event) (or (not series-p) (event-rrule ev)))
      (setf (ui-label-text status) (if series-p "Select a recurring event." "No event selected."))
      (return-from calendar-app-delete-selected-event nil))
    (when (event-read-only-p ev)
      (setf (ui-label-text status) "Mirrored event is read-only.")
      (return-from calendar-app-delete-selected-event nil))
    (let* ((what (cond (series-p "entire series")
                       ((event-rrule ev) (format nil "occurrence on ~A"
                                                (calendar-date-iso (event-occurrence-start ev))))
                       (t "event")))
           (source (if (event-source-file ev) (file-namestring (event-source-file ev))
                       (event-calendar-name ev))))
      (flet ((do-delete ()
               (unless (and (eq backend (calendar-app-backend app))
                            (eq ev (calendar-app-selected-event app)))
                 (setf (ui-label-text status) "Selection changed. Nothing deleted.")
                 (return-from do-delete nil))
               (multiple-value-bind (deleted why)
                   (handler-case
                       (if series-p (backend-delete-series backend ev)
                           (backend-delete-event backend ev))
                     (error (e) (values nil e)))
                 (unless deleted
                   (setf (ui-label-text status) (format nil "Not deleted. ~A" (or why "Reload the calendar.")))
                   (return-from do-delete nil)))
               (calendar-app-refresh app :reload nil)
               (setf (ui-label-text status) (format nil "Deleted ~A from ~A." what source))
               (ui-play-sound :click)
               t))
        (if confirm
            (let ((banner (%cal-confirm-banner app)))
              (setf (ui-label-text status) (format nil "Calendar ~A" source))
              (banner-open banner (format nil "Delete ~A in ~A?  ~A" what source (event-summary ev))
                           :confirm-label (if series-p "Delete series" "Delete")
                           :on-confirm (lambda (txt) (declare (ignore txt)) (do-delete)))
              (ui-focus (ui-app-root app) (generix.ui::banner-confirm-btn banner))
              t)
            (do-delete))))))

(defun calendar-app-open-daily-note (app)
  "Create/open the SilverBullet Daily Note for APP's selected date and update note status."
  (let ((date (calendar-app-selected-date app)))
    (multiple-value-bind (path created-p win)
        (open-daily-note date :events (calendar-app-events app))
      (%refresh-day-agenda app)
      (setf (ui-label-text (%cal-status-label app))
            (format nil "~A Daily/~A.md"
                    (if created-p "Created & opened" "Opened")
                    (calendar-date-iso date)))
      (ui-play-sound :click)
      (values path created-p win))))

(defun %inspect-calendar-selection (app)
  (let ((target (or (calendar-app-selected-event app) (calendar-app-selected-date app))))
    (when (and target generix.session:*active-session*)
      (invoke-command 'open-inspector nil)
      (invoke-command 'inspect-anything target)
      target)))

(defun %mark-live-calendars-dirty (session &key reload)
  (let ((wins (generix.session:session-native-windows session)))
    (dolist (app *active-calendars*)
      (when reload
        (calendar-app-refresh app :reload t))
      (dolist (w wins)
        (when (and (eq app (generix.windows:native-window-app w))
                   (generix.windows:native-window-live-p w))
          (setf (generix.windows:native-window-dirty-p w) t)
          (return))))))

(defun poll-calendar-clocks (session)
  "Throttled session poller updating Calendar World Clocks and async mirror syncs in interactive sessions.
Allocates 0 B in headless tests and on non-tick frames."
  (when *active-calendars*
    (let ((replies (generix.async:channel-drain *mirror-sync-channel*)))
      (when replies
        (setf *mirror-sync-in-flight-p* nil)
        (dolist (reply replies)
          (if (eq (car reply) :ok)
              (destructuring-bind (ok-count changed-p err-msg) (cdr reply)
                (declare (ignore changed-p))
                (%update-mirror-status-label ok-count err-msg))
              (%update-mirror-status-label 0 "sync error")))
        (%mark-live-calendars-dirty session :reload t)))
    (when generix.settings:*auto-save-config-p*
      (let ((ut (get-universal-time))
            (wins (generix.session:session-native-windows session))
            (minute-ticked nil))
        (let ((minute-bucket (floor ut 60)))
          (dolist (app *active-calendars*)
            (let ((wc (%cal-world-clocks app)))
              (when (and wc (/= minute-bucket (%wc-last-minute wc)))
                (setf minute-ticked t)
                (let ((live-win nil))
                  (dolist (w wins)
                    (when (eq app (generix.windows:native-window-app w))
                      (setf live-win w)
                      (return)))
                  (when (and live-win (generix.windows:native-window-live-p live-win))
                    (world-clocks-refresh wc :universal-time ut)
                    (setf (generix.windows:native-window-dirty-p live-win) t)))))))
        (when (and minute-ticked
                   (not *mirror-sync-in-flight-p*)
                   (or *calendar-mirrors* (setting-value :calendar-mirrors))
                   (%calendar-mirror-poll-due-p ut))
          (sync-calendar-mirrors :async t))))))

(defmethod generix.windows:app-window-closing :after ((app calendar-app) win)
  (setf *active-calendars* (remove app *active-calendars*))
  (when (eq win *calendar-window*)
    (setf *calendar-window* nil))
  (unless *active-calendars*
    (generix.session:unregister-session-poller :calendar-clocks)))

(defmethod initialize-instance :after ((app calendar-app) &key initial-date)
  (let* ((start-date (or initial-date (calendar-date-today)))
         (grid (make-instance 'ui-calendar-grid
                 :id :calendar-grid :weight 1 :min-w 290 :min-h 240
                 :today (calendar-date-today)
                 :value start-date
                 :action (lambda (g)
                           (declare (ignore g))
                           (%rebuild-month-markers app)
                           (%refresh-day-agenda app))
                 :on-activate (lambda (g d)
                                (declare (ignore g d))
                                (calendar-app-open-daily-note app))))
         (wc (make-instance 'ui-world-clocks :id :world-clocks))
         (status-lbl (make-instance 'ui-label :id :status :font :mono-small :color-role :well
                                    :text "Ready" :weight 1))
         (confirm (make-instance 'ui-confirm-banner :id :confirm-banner))
         (day-title (make-instance 'ui-label :id :day-title :font :ui-bold :color-role :kw :text ""))
         (day-meta (make-instance 'ui-label :id :day-meta :font :mono-small :color-role :muted :text ""))
         ;; Inline + New Event composer controls
         (title-in (make-instance 'ui-text-input :id :composer-title :weight 1
                                  :action (lambda (n) (declare (ignore n)) (calendar-app-save-composer-event app))))
         (start-in (make-instance 'ui-text-input :id :composer-start :min-w 68 :value "09:00"))
         (end-in (make-instance 'ui-text-input :id :composer-end :min-w 68 :value "10:00"))
         (rep-btn (make-instance 'ui-cycle-button :id :composer-repeat
                                 :prefix "Repeat: "
                                 :value nil
                                 :options '((nil . "None") (:daily . "Daily") (:weekly . "Weekly")
                                            (:monthly . "Monthly") (:yearly . "Yearly"))
                                 :hint "Cycle event recurrence"
                                 :on-change (lambda (btn next)
                                              (declare (ignore btn))
                                              (setf (%cal-repeat-freq app) next))))
         (loc-in (make-instance 'ui-text-input :id :composer-location :weight 1))
         (notes-in (make-instance 'ui-text-input :id :composer-notes :weight 1
                                  :action (lambda (n) (declare (ignore n)) (calendar-app-save-composer-event app))))
         (comp-status (make-instance 'ui-label :id :composer-status :font :mono-small :text "" :weight 1))
         (composer (make-instance 'ui-vstack :id :composer-box :raised-p t :visible-p nil :gap 4 :padding 6
                     :children
                     (list
                      (make-instance 'ui-hstack :gap 6 :padding 0
                        :children (list (make-instance 'ui-label :text "Title:" :min-w 62 :font :ui-bold)
                                        title-in))
                      (make-instance 'ui-hstack :gap 6 :padding 0
                        :children (list (make-instance 'ui-label :text "Start:" :min-w 62)
                                        start-in
                                        (make-instance 'ui-label :text "End:" :min-w 36)
                                        end-in
                                        rep-btn))
                      (make-instance 'ui-hstack :gap 6 :padding 0
                        :children (list (make-instance 'ui-label :text "Location:" :min-w 62)
                                        loc-in))
                      (make-instance 'ui-hstack :gap 6 :padding 0
                        :children (list (make-instance 'ui-label :text "Notes:" :min-w 62)
                                        notes-in))
                      (make-instance 'ui-hstack :gap 6 :padding 0
                        :children (list (make-instance 'ui-button :id :composer-save :text "Save Event" :primary t
                                                       :hint "Save event to personal.ics"
                                                       :on-click (lambda ()
                                                                   (calendar-app-save-composer-event app)))
                                        (make-instance 'ui-button :id :composer-cancel :text "Cancel"
                                                       :hint "Close event composer"
                                                       :on-click (lambda ()
                                                                   (calendar-app-open-composer app :open nil)))
                                        comp-status)))))
         ;; Agenda table
         (agenda (make-instance 'ui-table :id :agenda-table
                   :headers '("Time" "Event" "Location" "Cal")
                   :column-weights '(2 5 3 2)
                   :action (lambda (n) (declare (ignore n)) (%update-event-detail app))))
         ;; Event detail well labels (colored text sits inside :well-p t)
         (det-sum (make-instance 'ui-label :id :detail-summary :font :ui-bold :color-role :well :text ""))
         (det-time (make-instance 'ui-label :id :detail-time :font :mono-small :color-role :num :text ""))
         (det-meta (make-instance 'ui-label :id :detail-meta :font :mono-small :color-role :kw :text ""))
         (det-notes (make-instance 'ui-label :id :detail-notes :font :mono-small :color-role :muted :text ""))
         ;; Toolbar buttons
         (toolbar (make-instance 'ui-hstack :raised-p t :gap 6 :padding 4
                    :children
                    (list (make-instance 'ui-button :id :btn-new :text "+ New Event" :primary t
                                         :hint "Toggle new event composer [c]"
                                         :on-click (lambda ()
                                                     (calendar-app-open-composer app
                                                                                 :open (not (ui-visible-p composer)))))
                          (make-instance 'ui-button :id :btn-daily :text "Open Daily Note"
                                         :hint "Open SilverBullet Daily Note [n]"
                                         :on-click (lambda ()
                                                     (calendar-app-open-daily-note app)))
                          (make-instance 'ui-button :id :btn-today :text "Today"
                                         :hint "Jump to today [t]"
                                         :on-click (lambda ()
                                                     (calendar-go-today grid)))
                          (make-instance 'ui-button :id :btn-reload :text "Reload .ics"
                                         :hint "Reload local .ics files and sync mirrors [r]"
                                         :on-click (lambda ()
                                                     (calendar-app-refresh app :reload t)
                                                     (calendar-app-sync-mirrors app)))
                          (make-instance 'ui-readout-strip :padding 2 :gap 4 :weight 1
                            :children (list status-lbl)))))
         (left-pane (make-instance 'ui-vstack :gap 6 :padding 6 :min-w 304
                      :children (list grid wc)))
         (right-pane (make-instance 'ui-vstack :gap 6 :padding 6 :min-w 340
                       :children
                       (list
                        (make-instance 'ui-vstack :well-p t :gap 2 :padding 6
                          :children (list day-title day-meta))
                        (make-instance 'ui-hstack :gap 6 :padding 0
                          :children
                          (list (make-instance 'ui-button :id :btn-open-note-pane :text "Note [n]" :primary t
                                               :hint "Open Daily Note for selected date"
                                               :on-click (lambda ()
                                                           (calendar-app-open-daily-note app)))
                                (make-instance 'ui-button :id :btn-delete-event :text "Delete [d]"
                                               :hint "Delete only the selected occurrence [d]"
                                               :on-click (lambda ()
                                                           (calendar-app-delete-selected-event app :confirm t)))
                                (make-instance 'ui-button :id :btn-delete-series :text "Delete series"
                                               :visible-p nil :hint "Delete all occurrences in this calendar"
                                               :on-click (lambda ()
                                                           (calendar-app-delete-selected-event
                                                            app :scope :series :confirm t)))
                                (make-instance 'ui-button :id :btn-inspect :text "Inspect"
                                               :hint "Inspect selected event or date [i]"
                                               :on-click (lambda ()
                                                           (%inspect-calendar-selection app)))))
                        composer
                        (make-instance 'ui-scroll-view :weight 1 :min-h 120 :children (list agenda))
                        (make-instance 'ui-vstack :well-p t :gap 2 :padding 6 :min-h 84
                          :children (list det-sum det-time det-meta det-notes)))))
         (split (make-instance 'ui-split-pane :orientation :horizontal :sash-position 370 :weight 1
                  :children (list left-pane right-pane)))
         (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                       :children (list toolbar confirm split))))
    (setf (slot-value app 'grid) grid
          (slot-value app 'world-clocks) wc
          (slot-value app 'day-title-label) day-title
          (slot-value app 'day-meta-label) day-meta
          (slot-value app 'agenda-table) agenda
          (slot-value app 'confirm-banner) confirm
          (slot-value app 'composer-box) composer
          (slot-value app 'title-input) title-in
          (slot-value app 'start-input) start-in
          (slot-value app 'end-input) end-in
          (slot-value app 'repeat-btn) rep-btn
          (slot-value app 'location-input) loc-in
          (slot-value app 'notes-input) notes-in
          (slot-value app 'composer-status) comp-status
          (slot-value app 'detail-summary) det-sum
          (slot-value app 'detail-time) det-time
          (slot-value app 'detail-meta) det-meta
          (slot-value app 'detail-notes) det-notes
          (slot-value app 'status-label) status-lbl)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *active-calendars*)
    (generix.session:register-session-poller :calendar-clocks 'poll-calendar-clocks)
    (calendar-app-refresh app :reload t)
    (when (and generix.settings:*auto-save-config-p*
               (or *calendar-mirrors* (setting-value :calendar-mirrors))
               (%calendar-mirror-poll-due-p (get-universal-time)))
      (calendar-app-sync-mirrors app))))

(defmethod generix.windows:app-handle-key ((app calendar-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    ;; Escape inside composer closes it cleanly
    (when (and (= state 1) (= ks #xff1b) (zerop (logand mods #x4c)))
      (cond
        ((ui-visible-p (%cal-confirm-banner app))
         (banner-close (%cal-confirm-banner app))
         (return-from generix.windows:app-handle-key t))
        ((ui-visible-p (%cal-composer-box app))
         (calendar-app-open-composer app :open nil)
         (ui-focus root (calendar-app-grid app))
         (return-from generix.windows:app-handle-key t))))
    ;; When typing inside a text input, let the text input consume keys normally
    (when (typep focused 'ui-text-input)
      (return-from generix.windows:app-handle-key (call-next-method)))
    ;; Single-key shortcuts when not typing in an input
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (cond
        ((= ks #x6e) ;; 'n' -> Open Daily Note for selected date
         (calendar-app-open-daily-note app)
         (return-from generix.windows:app-handle-key t))
        ((or (= ks #x63) (= ks #x2b)) ;; 'c' or '+' -> toggle inline + New Event composer
         (calendar-app-open-composer app :open (not (ui-visible-p (%cal-composer-box app))))
         (return-from generix.windows:app-handle-key t))
        ((or (= ks #x64) (= ks #xffff)) ;; 'd' or Delete -> confirm delete selected event
         (calendar-app-delete-selected-event app :confirm t)
         (return-from generix.windows:app-handle-key t))
        ((= ks #x74) ;; 't' -> Jump to today
         (calendar-go-today (calendar-app-grid app))
         (return-from generix.windows:app-handle-key t))
        ((= ks #x72) ;; 'r' -> Reload .ics store (and sync mirrors if configured)
         (calendar-app-refresh app :reload t)
         (calendar-app-sync-mirrors app)
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((= ks #x69) ;; 'i' -> Inspect selected event or date
         (%inspect-calendar-selection app)
         (return-from generix.windows:app-handle-key t))))
    ;; Standard widget tree dispatch first, then fallback to calendar grid for nav keys
    (or (call-next-method)
        (ui-handle-key (calendar-app-grid app) kc ks mods state))))

;;; ---------------------------------------------------------------------------
;;; 5. Application Registration, Commands & Front Panel Clock Hook
;;; ---------------------------------------------------------------------------

(define-application calendar (:title "Calendar & Agenda" :default-activity :dev)
  "Month calendar, world clocks, local RFC 5545 .ics agenda, and SilverBullet Daily Notes."
  (make-instance 'calendar-app))

(define-command open-calendar ((object presentation-object)) ()
  "Open or focus the native Calendar & Agenda window (optionally jumping to a CALENDAR-DATE)."
  (let ((win (generix.session:open-session-tool 'calendar :existing *calendar-window*)))
    (when win
      (setf *calendar-window* win)
      (when (typep object 'calendar-date)
        (calendar-app-select-date (generix.windows:native-window-app win) object))
      win)))

(define-command toggle-calendar ((object presentation-object)) ()
  "Toggle the native Calendar & Agenda window open or closed."
  (declare (ignore object))
  (let ((s generix.session:*active-session*))
    (when s
      (let ((win *calendar-window*))
        (if (and win (generix.windows:native-window-live-p win)
                 (member win (generix.session:session-native-windows s)))
            (progn
              (invoke-command 'close-window (generix.windows:window-entry win))
              (setf *calendar-window* nil)
              nil)
            (invoke-command 'open-calendar nil))))))

(defun %front-panel-clock-click (engine fp)
  (declare (ignore engine fp))
  (invoke-command 'toggle-calendar nil))

(unless generix.front-panel:*clock-click-fn*
  (setf generix.front-panel:*clock-click-fn* '%front-panel-clock-click))

(defun calendar-package-version ()
  "Return the active Calendar package version string."
  "0.2.0")

(defun calendar-package-self-check ()
  "Verify Calendar app instantiation and date/ICS primitives for Tier 2 worker precompile checks."
  (let* ((today (calendar-date-today))
         (app (make-instance 'calendar-app)))
    (list :ok (and (typep today 'calendar-date)
                   (typep app 'calendar-app)
                   (not (null (calendar-app-grid app))))
          :app :calendar
          :version (calendar-package-version))))
