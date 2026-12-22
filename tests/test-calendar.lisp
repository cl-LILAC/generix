;;;; Calendar, Clock & Agenda, reusable ui-calendar-grid, RFC 5545 .ics engine,
;;;; and SilverBullet Daily Notes test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-calendar.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.calendar-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.front-panel #:generix.test-helpers)
  (:local-nicknames (#:cal #:generix.calendar)
                    (#:ag #:generix.agentic)
                    (#:ed #:generix.editor)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.calendar-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun list-dir-names (dir)
  (when (probe-file dir)
    (mapcar #'file-namestring (uiop:directory-files dir))))

;;; ---------------------------------------------------------------------------
;;; 1. Unit Tests: Date Math, ui-calendar-grid, RFC 5545 .ics, RRULE, Daily Notes
;;; ---------------------------------------------------------------------------

(defun deletion-tests (dir)
  (let* ((folder (merge-pathnames "delete/" dir))
         (personal (ensure-directories-exist (merge-pathnames "personal.ics" folder)))
         (shared (merge-pathnames "shared.ics" folder))
         (store (cal:make-local-ics-backend :directory folder))
         (start (make-calendar-date 2028 2 29))
         (next (calendar-date-shift start 1))
         (later (calendar-date-shift start 5))
         (head "BEGIN:VCALENDAR
VERSION:2.0
X-VENDOR-OPTION:keep this
 folded line
BEGIN:VTIMEZONE
TZID:Europe/Berlin
END:VTIMEZONE
")
         (body "BEGIN:VEVENT
UID:m
 eeting
SUMMARY:Repeated
DTSTART;TZID=Europe/Berlin:20280229T094500
RRULE:FREQ=DAILY;COUNT=2
X-OPAQUE:☃
BEGIN:VALARM
ACTION:DISPLAY
TRIGGER:-PT5M
DESCRIPTION:Ring
END:VALARM
END:VEVENT
")
         (tail "BEGIN:VEVENT
UID:other
DTSTART;VALUE=DATE:20280303
X-PRIVATE:leave intact
END:VEVENT
END:VCALENDAR
")
         (original (concatenate 'string head body tail)))
    (labels ((put (text)
               (with-open-file (out personal :direction :output :if-exists :supersede :external-format :utf-8)
                 (write-string text out)))
             (disk (&optional (path personal)) (uiop:read-file-string path :external-format :utf-8))
             (rows (date &optional (end date))
               (remove-if-not (lambda (ev) (equal personal (cal:event-source-file ev)))
                              (cal:backend-events-in-range store date end))))
      (put original)
      (check "A UID alone never authorizes an entire series"
        (and (not (cal:backend-delete-event store "meeting")) (string= original (disk))))
      (cal:write-ics-file-atomic shared (list (cal:make-calendar-event
                                              :uid "meeting" :summary "Copy"
                                              :dtstart (cal:make-ics-datetime 2028 2 29 :hour 9))))
      (cal:backend-sync store)
      (let ((other-copy (disk shared)) (ev (first (rows start))))
        (check "A repeated UID across calendars is ambiguous, the selected event has a source"
          (and (not (cal:backend-delete-event store "meeting"))
               (equal personal (cal:event-source-file ev))
               (string= other-copy (disk shared)) (string= original (disk))))
        (check "Read-only and out-of-store deletes are refused"
          (and (not (cal:backend-delete-event
                     (make-instance 'cal:local-ics-backend :directory folder :read-only-p t) ev))
               (not (cal:backend-delete-event (cal:make-local-ics-backend :directory dir) ev))
               (string= original (disk))))
        (put (concatenate 'string original " "))
        (check "Concurrent edits keep the original selection from authorizing a write"
          (and (not (cal:backend-delete-series store ev))
               (string= (concatenate 'string original " ") (disk))))
        (put original)
        (let* ((line "EXDATE;TZID=Europe/Berlin:20280229T094500
")
               (pos (search "UID:m" original)))
          (check "Skip adds just EXDATE, with the master's time and zone, keeping folded lines and alarms"
            (and (cal:backend-delete-event store ev)
                 (string= (concatenate 'string (subseq original 0 pos) line (subseq original pos)) (disk))
                 (string= (disk shared) other-copy))))
        (check "COUNT still limits the result, even when the first occurrence was skipped"
          (and (null (rows start))
               (equal '("2028-03-01" "2028-03-03")
                      (mapcar (lambda (e) (calendar-date-iso (cal:event-occurrence-date e)))
                              (rows start later)))
               (not (cal:backend-delete-event store ev))))
        (check "Explicit series removal leaves the second calendar and unrelated event intact"
          (and (cal:backend-delete-series store (first (rows next)))
               (string= (concatenate 'string head tail) (disk))
               (string= other-copy (disk shared))))
        (put (concatenate 'string head body body tail))
        (cal:backend-sync store)
        (check "Two VEVENTs for the same UID in one file cannot be safely deleted"
          (and (not (cal:backend-delete-event store (first (rows start))))
               (string= (concatenate 'string head body body tail) (disk))))
        (put (concatenate 'string head "BEGIN:VEVENT
UID:extra
DTSTART;VALUE=DATE:20280229
RDATE;VALUE=DATE:20280304
END:VEVENT
" tail))
        (cal:backend-sync store)
        (check "An unsupported recurrence is never mistaken for a single event"
          (and (not (cal:backend-delete-event store (first (rows start)))) (search "RDATE" (disk))))
        ;; A best-effort import can display the wrong dates for these rules.
        ;; It must not authorize a destructive edit to the original event.
        (dolist (rule '("FREQ=MONTHLY;BYDAY=-1TU" "FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=29"
                        "FREQ=DAILY;COUNT=2junk" "FREQ=DAILY;BYDAY=MO,FR"))
          (let ((text (format nil "~ABEGIN:VEVENT~%UID:subset~%DTSTART;VALUE=DATE:20280229~%RRULE:~A~%END:VEVENT~%~A"
                              head rule tail)))
            (put text)
            (cal:backend-sync store)
            (let ((row (first (rows start))))
              (check (format nil "Unsupported recurrence keeps its original bytes (~A)" rule)
                (and row (not (cal:backend-delete-event store row))
                     (not (cal:backend-delete-series store row)) (equal text (disk)))))))
        (put (concatenate 'string head "BEGIN:VEVENT
UID:weekly
DTSTART;VALUE=DATE:20280229
RRULE:COUNT=5;FREQ=WEEKLY;INTERVAL=1;BYDAY=FR,TU
END:VEVENT
" tail))
        (cal:backend-sync store)
        (check "Field order, weekday order and an explicit unit interval preserve a valid skip"
          (and (cal:backend-delete-event store (first (rows start)))
               (search "EXDATE;VALUE=DATE:20280229" (disk))
               (null (rows start))))
        (put original)
        (cal:backend-save-event store
          (cal:make-calendar-event :uid "added" :dtstart (cal:make-ics-datetime 2028 2 29 :hour 19)))
        (check "Adding a new event preserves the same imported components"
          (and (search head (disk)) (search body (disk)) (search "X-PRIVATE:leave intact" (disk)))))
      (let* ((span (cal:make-calendar-event
                    :uid "trip" :dtstart (cal:make-ics-datetime 2028 2 29 :all-day-p t)
                    :dtend (cal:make-ics-datetime 2028 3 2 :all-day-p t)
                    :rrule "FREQ=DAILY;INTERVAL=3;COUNT=2")))
        (cal:write-ics-file-atomic personal (list span))
        (cal:backend-sync store)
        (check "Selecting day two of an all-day span skips that start and keeps the next span"
          (and (cal:backend-delete-event store (first (rows next)))
               (search "EXDATE;VALUE=DATE:20280229" (disk))
               (null (rows start next))
               (= 2 (length (rows start later))))))
      (let* ((ev (first (cal:parse-ics-string "BEGIN:VCALENDAR
BEGIN:VEVENT
UID:utc
DTSTART:20280229T150000Z
RRULE:FREQ=DAILY;COUNT=4
EXDATE:20280229T150000Z,20280301T150000Z
EXDATE:20280302T150000Z,20280303T160000Z
END:VEVENT
END:VCALENDAR")))
             (again (first (cal:parse-ics-string (cal:format-ics-calendar (list ev))))))
        (check "Repeated and comma-separated EXDATEs round-trip, preserving UTC time-of-day"
          (and (= 4 (length (cal:event-exdates again)))
               (equal '("2028-03-03")
                      (mapcar (lambda (e) (calendar-date-iso (cal:event-occurrence-date e)))
                              (cal:expand-event-occurrences again start later)))))))))

(defun calendar-unit-tests (dir)
  (deletion-tests dir)
  ;; Date math & leap years
  (check "Gregorian leap year and month-length math handles century rules"
    (and (calendar-leap-year-p 2024)
         (not (calendar-leap-year-p 2026))
         (not (calendar-leap-year-p 1900))
         (calendar-leap-year-p 2000)
         (= 29 (calendar-days-in-month 2024 2))
         (= 28 (calendar-days-in-month 2026 2))
         (= 0 (calendar-day-of-week 2026 12 13))  ; Sunday
         (= 4 (calendar-day-of-week 2024 2 29)))) ; Thursday

  (let* ((d1 (make-calendar-date 2026 12 31))
         (d2 (calendar-date-shift d1 1))
         (d0 (calendar-date-shift d1 -31)))
    (check "calendar-date-shift crosses year/month boundaries cleanly"
      (and (string= "2027-01-01" (calendar-date-iso d2))
           (string= "2026-11-30" (calendar-date-iso d0))
           (= 1 (calendar-date-diff d2 d1)))))

  ;; Standalone ui-calendar-grid interactions (Sun..Sat & Mon..Sun, keyboard, double-click)
  (let* ((activated nil)
         (selected-count 0)
         (today (make-calendar-date 2026 12 13))
         (grid (make-instance 'ui-calendar-grid
                 :today today :value today :week-start :sunday
                 :action (lambda (g) (declare (ignore g)) (incf selected-count))
                 :on-activate (lambda (g d) (declare (ignore g)) (setf activated d)))))
    (ui-layout grid 0 0 320 260)
    (check "ui-calendar-grid initializes with 42 day cells and header controls"
      (and (= 45 (length (ui-children grid)))
           (= 2026 (calendar-year grid))
           (= 12 (calendar-month grid))
           (calendar-date-equal today (ui-value grid))))
    ;; Keyboard nav: right ('l'), down ('j'), left ('h'), up ('k'), PageDown, PageUp, 't', Enter
    (ui-handle-key grid 0 #x6c 0 1) ; +1 -> Dec 14
    (ui-handle-key grid 0 #x6a 0 1) ; +7 -> Dec 21
    (check "ui-calendar-grid h/j/k/l navigation moves across days and weeks"
      (string= "2026-12-21" (calendar-date-iso (ui-value grid))))
    (ui-handle-key grid 0 #xff56 0 1) ; PageDown -> Jan 2027
    (check "PageDown steps ui-calendar-grid to next month/year"
      (and (= 2027 (calendar-year grid)) (= 1 (calendar-month grid))
           (string= "2027-01-21" (calendar-date-iso (ui-value grid)))))
    (ui-handle-key grid 0 #xff55 0 1) ; PageUp -> Dec 2026
    (ui-handle-key grid 0 #x74 0 1)   ; 't' -> today (Dec 13)
    (check "PageUp and 't' return ui-calendar-grid to today"
      (calendar-date-equal today (ui-value grid)))
    (ui-handle-key grid 0 #xff0d 0 1) ; Enter -> activate
    (check "Enter activates selected date via calendar-on-activate"
      (and (typep activated 'calendar-date)
           (calendar-date-equal today activated)))
    ;; Monday week start recalculates grid lead cleanly
    (setf (calendar-week-start grid) :monday)
    (let ((first-cell (svref (generix.ui::%cal-cells grid) 0)))
      ;; Dec 1, 2026 is Tuesday -> Monday-start grid starts on Nov 30, 2026
      (check "Monday week-start aligns Dec 2026 leading cell to Mon 2026-11-30"
        (string= "2026-11-30" (calendar-date-iso (ui-object first-cell)))))
    ;; Double-click activation on a day cell
    (setf activated nil)
    (let ((cell (svref (generix.ui::%cal-cells grid) 15)))
      (generix.ui::activate cell)
      (generix.ui::activate cell)
      (check "Double-clicking a calendar-day-cell triggers calendar-on-activate"
        (and (typep activated 'calendar-date)
             (calendar-date-equal (ui-object cell) activated)))))

  ;; RFC 5545 unfolding, escaping, parsing & round-trip writing
  (let* ((sample-ics
           (concatenate 'string
             "BEGIN:VCALENDAR" #(#\Return #\Newline)
             "VERSION:2.0" #(#\Return #\Newline)
             "PRODID:-//Test//Generix//EN" #(#\Return #\Newline)
             "BEGIN:VEVENT" #(#\Return #\Newline)
             "UID:evt-folded-001@test" #(#\Return #\Newline)
             "DTSTART:20261213T093000" #(#\Return #\Newline)
             "DTEND:20261213T104500" #(#\Return #\Newline)
             "SUMMARY:Architecture\\, Review\\; & Sync" #(#\Return #\Newline)
             "  with Folded Continuation" #(#\Return #\Newline)
             "LOCATION:Lab 4B\\, Main" #(#\Return #\Newline)
             "DESCRIPTION:Line one\\nLine two\\\\backslash" #(#\Return #\Newline)
             "CATEGORIES:Work,Architecture" #(#\Return #\Newline)
             "RRULE:FREQ=WEEKLY;INTERVAL=1;COUNT=4;BYDAY=SU,TU" #(#\Return #\Newline)
             "BEGIN:VALARM" #(#\Return #\Newline)
             "ACTION:DISPLAY" #(#\Return #\Newline)
             "DESCRIPTION:Ignored alarm text" #(#\Return #\Newline)
             "END:VALARM" #(#\Return #\Newline)
             "END:VEVENT" #(#\Return #\Newline)
             "BEGIN:VEVENT" #(#\Return #\Newline)
             "UID:evt-allday-002@test" #(#\Return #\Newline)
             "DTSTART;VALUE=DATE:20261214" #(#\Return #\Newline)
             "DTEND;VALUE=DATE:20261215" #(#\Return #\Newline)
             "SUMMARY:Generix Release Day" #(#\Return #\Newline)
             "END:VEVENT" #(#\Return #\Newline)
             "END:VCALENDAR" #(#\Return #\Newline)))
         (parsed (cal:parse-ics-string sample-ics :calendar-name "test"))
         (e1 (first parsed))
         (e2 (second parsed)))
    (check "RFC 5545 parser unfolds continuations, unescapes text, ignores VALARM, and parses DATE/DATE-TIME"
      (and (= 2 (length parsed))
           (string= "evt-folded-001@test" (cal:event-uid e1))
           (string= "Architecture, Review; & Sync with Folded Continuation" (cal:event-summary e1))
           (string= "Lab 4B, Main" (cal:event-location e1))
           (string= (format nil "Line one~%Line two\\backslash") (cal:event-description e1))
           (equal '("Work" "Architecture") (cal:event-categories e1))
           (not (cal:event-all-day-p e1))
           (cal:event-all-day-p e2)
           (string= "Generix Release Day" (cal:event-summary e2))))
    ;; Round-trip serialize -> re-parse
    (let* ((emitted (cal:format-ics-calendar parsed :calname "test"))
           (reparsed (cal:parse-ics-string emitted :calendar-name "test"))
           (r1 (first reparsed))
           (r2 (second reparsed)))
      (check "RFC 5545 format/parse round-trip preserves UID, SUMMARY, times, notes, categories, and RRULE"
        (and (= 2 (length reparsed))
             (string= (cal:event-uid e1) (cal:event-uid r1))
             (string= (cal:event-summary e1) (cal:event-summary r1))
             (string= (cal:event-location e1) (cal:event-location r1))
             (string= (cal:event-description e1) (cal:event-description r1))
             (equal (cal:event-categories e1) (cal:event-categories r1))
             (string= (cal:format-ics-rrule (cal:event-rrule e1))
                      (cal:format-ics-rrule (cal:event-rrule r1)))
             (cal:event-all-day-p r2)
             (string= (cal:event-summary e2) (cal:event-summary r2)))))
    ;; RRULE expansion checks: DAILY, WEEKLY+BYDAY, MONTHLY, YEARLY
    (let* ((weekly-occs (cal:expand-event-occurrences e1
                                                      (make-calendar-date 2026 12 1)
                                                      (make-calendar-date 2026 12 31)))
           (weekly-isos (mapcar (lambda (o) (calendar-date-iso (cal:event-occurrence-date o))) weekly-occs)))
      (check "WEEKLY BYDAY=SU,TU COUNT=4 expands to exact 4 occurrences"
        (equal '("2026-12-13" "2026-12-15" "2026-12-20" "2026-12-22") weekly-isos)))
    (let* ((daily-ev (cal:make-calendar-event
                      :summary "Daily Standup"
                      :dtstart (cal:make-ics-datetime 2026 12 10 :hour 9 :minute 0)
                      :rrule "FREQ=DAILY;INTERVAL=2;UNTIL=20261216T235959"))
           (daily-occs (cal:expand-event-occurrences daily-ev
                                                     (make-calendar-date 2026 12 1)
                                                     (make-calendar-date 2026 12 31)))
           (daily-isos (mapcar (lambda (o) (calendar-date-iso (cal:event-occurrence-date o))) daily-occs)))
      (check "DAILY INTERVAL=2 UNTIL expands cleanly"
        (equal '("2026-12-10" "2026-12-12" "2026-12-14" "2026-12-16") daily-isos)))
    (let* ((monthly-ev (cal:make-calendar-event
                        :summary "Month-End Review"
                        :dtstart (cal:make-ics-datetime 2026 1 31 :all-day-p t)
                        :rrule "FREQ=MONTHLY;COUNT=3"))
           (monthly-occs (cal:expand-event-occurrences monthly-ev
                                                       (make-calendar-date 2026 1 1)
                                                       (make-calendar-date 2026 4 30)))
           (monthly-isos (mapcar (lambda (o) (calendar-date-iso (cal:event-occurrence-date o))) monthly-occs)))
      (check "MONTHLY clamps Jan 31 -> Feb 28 -> Mar 31 without overflow"
        (equal '("2026-01-31" "2026-02-28" "2026-03-31") monthly-isos)))
    (let* ((yearly-ev (cal:make-calendar-event
                       :summary "Annual Lisp Day"
                       :dtstart (cal:make-ics-datetime 2024 2 29 :all-day-p t)
                       :rrule "FREQ=YEARLY;COUNT=3"))
           (yearly-occs (cal:expand-event-occurrences yearly-ev
                                                      (make-calendar-date 2024 1 1)
                                                      (make-calendar-date 2027 12 31)))
           (yearly-isos (mapcar (lambda (o) (calendar-date-iso (cal:event-occurrence-date o))) yearly-occs)))
      (check "YEARLY handles leap-day Feb 29 -> Feb 28 cleanly"
        (equal '("2024-02-29" "2025-02-28" "2026-02-28") yearly-isos))))

  ;; Atomic local-ics-backend save, load, delete & zero temp leftovers
  (let* ((cal-dir (merge-pathnames "ics-store/" dir))
         (backend (cal:make-local-ics-backend :directory cal-dir))
         (ev (cal:make-calendar-event
              :uid "atomic-test-1@local"
              :summary "Atomic Save Check"
              :dtstart (cal:make-ics-datetime 2026 12 13 :hour 14 :minute 0)
              :dtend (cal:make-ics-datetime 2026 12 13 :hour 15 :minute 0)
              :location "Desk")))
    (cal:backend-save-event backend ev)
    (let* ((files (list-dir-names cal-dir))
           (reloaded (cal:backend-load-events (cal:make-local-ics-backend :directory cal-dir))))
      (check "Atomic save writes personal.ics with zero temp leftovers and reloads identically"
        (and (equal '("personal.ics") files)
             (= 1 (length reloaded))
             (string= "atomic-test-1@local" (cal:event-uid (first reloaded)))
             (string= "Atomic Save Check" (cal:event-summary (first reloaded))))))
    (check "Atomic delete removes event by UID cleanly"
      (and (cal:backend-delete-event backend "atomic-test-1@local")
           (null (cal:backend-load-events backend))
           (equal '("personal.ics") (list-dir-names cal-dir))))

    ;; SilverBullet Daily Note creation in temp dir (NEVER touches real SilverBullet!)
    (let* ((daily-dir (merge-pathnames "daily-notes/" dir))
           (d (make-calendar-date 2026 12 13)))
      (multiple-value-bind (path created-p)
          (cal:ensure-daily-note d :directory daily-dir :events (list ev))
        (let ((text (uiop:read-file-string path :external-format :utf-8)))
          (check "ensure-daily-note creates valid SilverBullet YAML frontmatter atomically with no temp leftovers"
            (and created-p
                 (probe-file path)
                 (equal '("2026-12-13.md") (list-dir-names daily-dir))
                 (search "tags: daily" text)
                 (search "date: 2026-12-13" text)
                 (search "Atomic Save Check" text)
                 (not (search (concatenate 'string "$" "{") text))))))
      ;; Second call must NOT overwrite existing user notes
      (let ((path (cal:daily-note-path d :directory daily-dir)))
        (with-open-file (out path :direction :output :if-exists :append :external-format :utf-8)
          (write-line "Custom user journal entry." out))
        ;; Model another writer winning after the existence check, with
        ;; no thread scheduling assumptions. Compare the complete contents.
        (let ((before (uiop:read-file-string path :external-format :utf-8)))
          (check "A note arriving during template creation wins without temp leftovers"
            (and (not (cal::%create-daily-note path "This template lost the race."))
                 (equal before (uiop:read-file-string path :external-format :utf-8))
                 (equal '("2026-12-13.md") (list-dir-names daily-dir)))))
        (multiple-value-bind (path2 created2)
            (cal:ensure-daily-note d :directory daily-dir)
          (check "ensure-daily-note preserves existing daily notes without overwriting"
            (and (not created2)
                 (equal path path2)
                 (search "Custom user journal entry."
                         (uiop:read-file-string path2 :external-format :utf-8)))))))

    ;; Presentations & Agentic serialization
    (let* ((d (make-calendar-date 2026 12 13))
           (z (cal:make-world-clock-zone "Tokyo" 540))
           (p-date (ag:serialize-for-agent d :detail-level :standard))
           (p-ev (ag:serialize-for-agent ev :detail-level :standard))
           (p-store (ag:serialize-for-agent backend :detail-level :standard))
           (p-zone (ag:serialize-for-agent z :detail-level :standard)))
      (check "Domain presentations register types and serialize to agentic context packets"
        (and (find-presentation-type 'calendar-date)
             (find-presentation-type 'cal:calendar-event)
             (find-presentation-type 'cal:calendar-store)
             (find-presentation-type 'cal:world-clock-zone)
             (eq 'calendar-date (present-object d))
             (eq 'cal:calendar-event (present-object ev))
             (typep p-date 'ag:agent-context-packet)
             (typep p-ev 'ag:agent-context-packet)
             (typep p-store 'ag:agent-context-packet)
             (typep p-zone 'ag:agent-context-packet)
             (search "Atomic Save Check" (ag:packet-markdown p-ev)))))

    ;; Desktop Menu Applications drawer entry
    (check "Desktop Menu Applications drawer registers Calendar & Agenda -> OPEN-CALENDAR"
      (let ((item (dm:find-desktop-menu-item :calendar)))
        (and item (string-equal "OPEN-CALENDAR" (dm:desktop-menu-item-command item)))))

    ;; UTC -> local conversion (including cross-midnight date shift)
    (let* ((cal:*calendar-display-time-zone* 5) ; UTC-5 (EST)
           (utc-ics (concatenate 'string
                      "BEGIN:VCALENDAR" #(#\Return #\Newline)
                      "VERSION:2.0" #(#\Return #\Newline)
                      "X-WR-CALNAME:Google Personal" #(#\Return #\Newline)
                      "BEGIN:VEVENT" #(#\Return #\Newline)
                      "UID:late-evening@google.com#20261223T010000Z" #(#\Return #\Newline)
                      "DTSTART:20261223T010000Z" #(#\Return #\Newline)
                      "DTEND:20261223T023000Z" #(#\Return #\Newline)
                      "SUMMARY:Evening Sync" #(#\Return #\Newline)
                      "X-CAL-MIRROR-RECURRING:TRUE" #(#\Return #\Newline)
                      "END:VEVENT" #(#\Return #\Newline)
                      "END:VCALENDAR" #(#\Return #\Newline)))
           (ev-utc (first (cal:parse-ics-string utc-ics :calendar-name "google" :read-only-p t)))
           (occs (cal:expand-event-occurrences ev-utc
                                               (make-calendar-date 2026 12 22)
                                               (make-calendar-date 2026 12 23))))
      (check "UTC timestamps convert to local display time and cross-midnight date cleanly"
        (and (= 1 (length occs))
             (string= "2026-12-22" (calendar-date-iso (cal:event-occurrence-date (first occs))))
             (string= "20:00-21:30" (cal:event-time-range-label (first occs)))
             (cal:event-read-only-p (first occs))
             (cal:event-mirror-recurring-p (first occs))
             (string= "Google Personal" (cal:event-calendar-name (first occs))))))

    ;; Read-only remote mirror fetch, ETag 304, offline cache preservation, and write refusal
    (let* ((m-dir (merge-pathnames "mirror-store/" dir))
           (m-backend (cal:make-local-ics-backend :directory m-dir))
           (mirror (cal:make-calendar-mirror "google" "https://cal.example.test/calendars/personal.ics"
                                             :name "Google Personal" :poll-seconds 300))
           (cal:*calendar-mirrors* (list mirror))
           (cal:*calendar-display-time-zone* 5)
           (calls 0)
           (mode :ok)
           (sample-mirror-ics (concatenate 'string
                                "BEGIN:VCALENDAR" #(#\Return #\Newline)
                                "VERSION:2.0" #(#\Return #\Newline)
                                "X-WR-CALNAME:Google Personal" #(#\Return #\Newline)
                                "BEGIN:VEVENT" #(#\Return #\Newline)
                                "UID:mir-1@google.com" #(#\Return #\Newline)
                                "DTSTART:20261222T190000Z" #(#\Return #\Newline)
                                "DTEND:20261222T200000Z" #(#\Return #\Newline)
                                "SUMMARY:Mirrored Dentist" #(#\Return #\Newline)
                                "END:VEVENT" #(#\Return #\Newline)
                                "END:VCALENDAR" #(#\Return #\Newline)))
           (cal:*calendar-mirror-fetch-fn*
             (lambda (m etag)
               (declare (ignore m))
               (incf calls)
               (cond
                 ((eq mode :offline) (values 0 nil nil "network error"))
                 ((and etag (string= etag "\"etag-v1\"")) (values 304 nil "\"etag-v1\"" nil))
                 (t (values 200 sample-mirror-ics "\"etag-v1\"" nil))))))
      (multiple-value-bind (ok1 changed1 err1) (cal:sync-calendar-mirrors :directory m-dir)
        (check "Mirror sync fetches 200, writes atomic cache under mirrors/, and loads read-only events"
          (and (= ok1 1) changed1 (null err1)
               (probe-file (cal:calendar-mirror-cache-path mirror :directory m-dir))
               (let ((loaded (cal:backend-load-events m-backend)))
                 (and (= 1 (length loaded))
                      (cal:event-read-only-p (first loaded))
                      (string= "Mirrored Dentist" (cal:event-summary (first loaded)))
                      (string= "14:00-15:00" (cal:event-time-range-label (first loaded))))))))
      (multiple-value-bind (ok2 changed2 err2) (cal:sync-calendar-mirrors :directory m-dir)
        (check "Second mirror sync sends cached ETag and honors 304 Not Modified"
          (and (= ok2 1) (not changed2) (null err2) (= calls 2))))
      (setf mode :offline)
      (multiple-value-bind (ok3 changed3 err3) (cal:sync-calendar-mirrors :directory m-dir)
        (check "Offline mirror sync preserves cached .ics file and reports sanitized error"
          (and (= ok3 0) (not changed3) (stringp err3)
               (= 1 (length (cal:backend-load-events m-backend))))))
      (let ((mir-ev (first (cal:backend-load-events m-backend))))
        (check "Mirrored events refuse local deletion and saving"
          (and (not (cal:backend-delete-event m-backend mir-ev))
               (not (cal:backend-delete-series m-backend mir-ev))
               (handler-case (progn (cal:backend-save-event m-backend mir-ev) nil)
                 (error () t))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Headless wlroots Compositor UI, Front Panel Clock, Preview PNG & 0 B Gate
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun click-at (s x y &optional (button 272) (mods 0))
  (hal-inject-pointer-motion (session-backend s) (float x 1.0f0) (float y 1.0f0))
  (pump s 3)
  (hal-inject-pointer-button (session-backend s) button 1 mods)
  (pump s 3)
  (hal-inject-pointer-button (session-backend s) button 0 mods)
  (pump s 4))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (generix.test-helpers:write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun find-clock-box (s)
  (let ((fp (session-front-panel s))
        (clk (generix.bar-widgets:find-bar-widget :clock))
        (inst (find-panel-instrument :clock-display)))
    (and fp
         (or (and clk (find clk (front-panel-hit-boxes fp) :key #'generix.canvas:presentation-box-object))
             (and inst (find inst (front-panel-hit-boxes fp) :key #'generix.canvas:presentation-box-object))))))

(defun compositor-tests (s dir)
  (let* ((cal:*calendar-directory* (merge-pathnames "live-ics/" dir))
         (cal:*daily-notes-directory* (merge-pathnames "live-daily/" dir))
         (eng (session-engine s))
         (today (calendar-date-today))
         (y (calendar-date-year today))
         (m (calendar-date-month today))
         (d (calendar-date-day today))
         (plus2 (calendar-date-shift today 2))
         (minus1 (calendar-date-shift today -1)))
    ;; Seed a few realistic .ics events before opening Calendar so dots & agenda populate
    (let ((seed-backend (cal:make-local-ics-backend :directory cal:*calendar-directory*)))
      (cal:backend-save-event
       seed-backend
       (cal:make-calendar-event
        :uid "seed-standup@local"
        :summary "Morning Systems Standup"
        :dtstart (cal:make-ics-datetime y m d :hour 9 :minute 0)
        :dtend (cal:make-ics-datetime y m d :hour 9 :minute 30)
        :location "Matrix #generix"
        :categories '("Work" "Meeting")
        :rrule "FREQ=DAILY;COUNT=10"
        :description "Review compositor frame budgets and motif widget milestones."))
      (cal:backend-save-event
       seed-backend
       (cal:make-calendar-event
        :uid "seed-lisp-study@local"
        :summary "Common Lisp Systems Guild"
        :dtstart (cal:make-ics-datetime y m 1 :hour 11 :minute 0)
        :dtend (cal:make-ics-datetime y m 1 :hour 12 :minute 0)
        :location "Library"
        :categories '("Personal")
        :rrule "FREQ=WEEKLY;BYDAY=MO,WE,FR"
        :description "Weekly CLOS & protocol reading group."))
      (cal:backend-save-event
       seed-backend
       (cal:make-calendar-event
        :uid "seed-review@local"
        :summary "Lisp Compositor Design Review"
        :dtstart (cal:make-ics-datetime y m d :hour 14 :minute 0)
        :dtend (cal:make-ics-datetime y m d :hour 15 :minute 30)
        :location "Studio A"
        :categories '("Work")
        :description "Inspect ui-calendar-grid dot indicators and SilverBullet daily notes flow."))
      (cal:backend-save-event
       seed-backend
       (cal:make-calendar-event
        :uid "seed-milestone@local"
        :summary "Release Freeze Deadline"
        :dtstart (cal:make-ics-datetime (calendar-date-year plus2)
                                        (calendar-date-month plus2)
                                        (calendar-date-day plus2) :all-day-p t)
        :categories '("Urgent" "Deadline")
        :description "Final check before tagging release."))
      (cal:backend-save-event
       seed-backend
       (cal:make-calendar-event
        :uid "seed-dinner@local"
        :summary "Dinner with Family"
        :dtstart (cal:make-ics-datetime (calendar-date-year minus1)
                                        (calendar-date-month minus1)
                                        (calendar-date-day minus1) :hour 18 :minute 30)
        :dtend (cal:make-ics-datetime (calendar-date-year minus1)
                                      (calendar-date-month minus1)
                                      (calendar-date-day minus1) :hour 20 :minute 0)
        :location "Downtown"
        :categories '("Personal")
        :description "Celebratory dinner.")))

    ;; 1. Front Panel :clock-display left-click opens Calendar (and toggles cleanly)
    (pump s 6)
    (let ((clock-box (find-clock-box s)))
      (check "Front Panel renders :clock-display hit-box" (not (null clock-box)))
      (when clock-box
        (let ((cx (+ (generix.canvas:presentation-box-x clock-box)
                     (floor (generix.canvas:presentation-box-w clock-box) 2)))
              (cy (+ (generix.canvas:presentation-box-y clock-box)
                     (floor (generix.canvas:presentation-box-h clock-box) 2))))
          ;; Super+Right click on :clock-display still inspects the instrument cleanly
          (click-at s cx cy 273 #x40)
          (let* ((iw (session-inspector-win s))
                 (iapp (and iw (native-window-live-p iw) (native-window-app iw))))
            (check "Super+Right on Front Panel :clock-display keeps instrument inspection intact"
              (and iapp
                   (let ((target (generix.apps:inspector-app-target iapp)))
                     (or (eq (generix.bar-widgets:find-bar-widget :clock) target)
                         (eq (find-panel-instrument :clock-display) target)))))
            (when (and iw (native-window-live-p iw))
              (invoke-command 'close-window (window-entry iw))
              (pump s 4)))
          ;; Left-click clock -> opens Calendar
          (click-at s cx cy 272 0)
          (check "Left-clicking Front Panel :clock-display opens Calendar & Agenda"
            (and cal::*calendar-window*
                 (native-window-live-p cal::*calendar-window*)
                 (typep (native-window-app cal::*calendar-window*) 'cal:calendar-app)))
          ;; Left-click clock again -> toggles Calendar closed
          (click-at s cx cy 272 0)
          (check "Left-clicking :clock-display a second time toggles Calendar closed"
            (or (null cal::*calendar-window*)
                (not (native-window-live-p cal::*calendar-window*))))
          ;; Left-click clock again -> reopens Calendar for interactive tests
          (click-at s cx cy 272 0))))

    (let* ((win cal::*calendar-window*)
           (app (and win (native-window-app win)))
           (grid (and app (cal:calendar-app-grid app))))
      (check "Calendar window is live and loaded seeded events for today"
        (and win app grid (>= (length (cal:calendar-app-events app)) 2)))

      ;; 2. Keyboard navigation on ui-calendar-grid inside the live window
      (app-handle-key app win eng 0 #x6c 0 1) ; 'l' -> tomorrow
      (pump s 4)
      (check "Keyboard 'l' steps calendar selection forward one day"
        (calendar-date-equal (calendar-date-shift today 1) (cal:calendar-app-selected-date app)))
      (app-handle-key app win eng 0 #x74 0 1) ; 't' -> back to today
      (pump s 4)
      (check "Keyboard 't' returns calendar selection to today"
        (calendar-date-equal today (cal:calendar-app-selected-date app)))

      (let ((date (calendar-date-shift today 1)))
        (cal:calendar-app-select-date app date)
        (invoke-command 'switch-activity :web)
        (run-check "Open follows the same Calendar back to its Activity and retains the date"
          (and (eq win (invoke-command 'cal:open-calendar nil))
               (member (window-entry win) (engine-list-active-surfaces eng))
               (= (surface-entry-id (window-entry win)) (engine-focused-surface-id eng))
               (calendar-date-equal date (cal:calendar-app-selected-date app))))
        (invoke-command 'cal:open-calendar today))

      ;; 3. Inline + New Event composer -> persists to personal.ics
      (cal:calendar-app-open-composer app :open t)
      (setf (ui-value (cal::%cal-title-input app)) "Evening Synth Jam"
            (ui-value (cal::%cal-start-input app)) "19:30"
            (ui-value (cal::%cal-end-input app)) "21:00"
            (ui-value (cal::%cal-location-input app)) "Music Room"
            (ui-value (cal::%cal-notes-input app)) "Test new patch on Shruthi")
      (let ((created (cal:calendar-app-save-composer-event app)))
        (pump s 6)
        (check "Inline + New Event composer saves to personal.ics and updates agenda"
          (and created
               (find "Evening Synth Jam" (cal:calendar-app-events app)
                     :key #'cal:event-summary :test #'string=)
               (find "Evening Synth Jam"
                     (cal:parse-ics-file (merge-pathnames "personal.ics" cal:*calendar-directory*))
                     :key #'cal:event-summary :test #'string=))))

      ;; Capture full-frame visual preview PNG of Calendar & Agenda!
      (capture s "build/calendar-preview.png")

      ;; 4. Delete event with ui-confirm-banner
      (cal:calendar-app-delete-selected-event app :confirm t)
      (pump s 4)
      (check "Delete Event opens ui-confirm-banner before removing event"
        (ui-visible-p (cal::%cal-confirm-banner app)))
      (generix.ui::banner-trigger-confirm (cal::%cal-confirm-banner app))
      (pump s 4)
      (check "Confirming ui-confirm-banner deletes event from agenda and personal.ics"
        (and (not (ui-visible-p (cal::%cal-confirm-banner app)))
             (not (find "Evening Synth Jam" (cal:calendar-app-events app)
                        :key #'cal:event-summary :test #'string=))
             (not (find "Evening Synth Jam"
                        (cal:parse-ics-file (merge-pathnames "personal.ics" cal:*calendar-directory*))
                        :key #'cal:event-summary :test #'string=))))

      (let* ((banner (cal::%cal-confirm-banner app))
             (path (merge-pathnames "personal.ics" cal:*calendar-directory*))
             (before (uiop:read-file-string path))
             (tbl (cal::%cal-agenda-table app)))
        (flet ((select-standup ()
                 (setf (ui-value tbl) (find "seed-standup@local" (cal:calendar-app-events app)
                                            :key #'cal:event-uid :test #'string=))
                 (cal::%update-event-detail app)))
          (select-standup)
          (app-handle-key app win eng 0 #x64 0 1)
          (check "The d prompt names one occurrence, its start date and its calendar"
            (let ((prompt (ui-label-text (generix.ui::banner-prompt-label banner))))
              (and (ui-visible-p banner) (search "occurrence" prompt)
                   (search (calendar-date-iso today) prompt) (search "personal.ics" prompt))))
          (setf (ui-value tbl) nil)
          (generix.ui::banner-trigger-confirm banner)
          (check "Changing selection under a prompt leaves the file alone"
            (and (search "Nothing deleted" (ui-label-text (cal::%cal-status-label app)))
                 (equal before (uiop:read-file-string path))))
          (select-standup)
          (generix.ui::activate (ui-find-node (ui-app-root app) :btn-delete-series))
          (pump s 3)
          (capture s "build/calendar-delete-series.png")
          (check "The separate Delete series button confirms the entire series"
            (and (ui-visible-p banner)
                 (search "entire series" (ui-label-text (generix.ui::banner-prompt-label banner)))))
          (app-handle-key app win eng 0 #xff1b 0 1)
          (app-handle-key app win eng 0 #xffff 0 1)
          (generix.ui::banner-trigger-confirm banner)
          (check "Delete skips only today on disk and immediately refreshes the visible agenda"
            (and (search "EXDATE" (uiop:read-file-string path))
                 (not (find "seed-standup@local" (cal:calendar-app-events app)
                            :key #'cal:event-uid :test #'string=))
                 (find "seed-standup@local" (cal:backend-events-in-range
                                             (cal:calendar-app-backend app) plus2 plus2)
                       :key #'cal:event-uid :test #'string=)))))

      ;; 5. SilverBullet Daily Note creation & opening via keyboard 'n' (in temp dir!)
      (app-handle-key app win eng 0 #x6e 0 1) ; 'n' -> Open Daily Note
      (pump s 6)
      (let* ((expected-note (cal:daily-note-path today :directory cal:*daily-notes-directory*))
             (ew (session-editor-win s))
             (eapp (and ew (native-window-live-p ew) (native-window-app ew)))
             (buf (and eapp (ed:editor-current-buffer eapp))))
        (check "Pressing 'n' creates Daily/YYYY-MM-DD.md with SilverBullet frontmatter and opens it in Editor"
          (and (probe-file expected-note)
               (search "tags: daily" (uiop:read-file-string expected-note :external-format :utf-8))
               buf
               (ed:buffer-pathname buf)
               (string= (file-namestring expected-note)
                        (file-namestring (ed:buffer-pathname buf))))))

      ;; 6. Strict 0 B idle allocation gate (4,096 idle session-step calls)
      (generix.notifications:dismiss-notification :all)
      (sb-ext:gc :full t)
      (pump s 12)
      (dotimes (i 60) (session-step s :timeout-ms 0))
      (let* ((root (ui-app-root app))
             (paints-before (ui-paint-count root))
             (bytes-before (sb-ext:get-bytes-consed)))
        (dotimes (i 4096) (session-step s :timeout-ms 0))
        (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
          (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
          (check "4096 idle session-step calls allocate 0 B with 0 repaints"
            (and (zerop bytes) (= paints-before (ui-paint-count root)))))))))

(ensure-directories-exist "build/")
(with-checks ("Calendar, Clock & Agenda + ui-calendar-grid")
  (with-temp-dir (dir "calendar-" :in "build/")
    (calendar-unit-tests dir)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&Calendar checks passed.~%")
