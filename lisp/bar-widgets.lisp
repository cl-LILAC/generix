;;;; Shared widget protocol. Load after front-panel; optional apps may register later.
(defpackage #:generix.bar-widgets
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel))
  (:export #:bar-widget-protocol #:bar-widget #:define-bar-widget #:register-bar-widget
           #:bar-widget-id #:bar-widget-label #:bar-widget-zones #:bar-widget-preferred-width
           #:bar-widget-poll #:bar-widget-render #:bar-widget-handle-click
           #:bar-widget-handle-scroll #:bar-widget-mouse-doc #:list-bar-widgets #:find-bar-widget
           #:reorder-bar-widget #:move-bar-widget #:toggle-bar-widget
           #:render-top-bar-widgets #:top-bar-widgets-handle-click #:top-bar-widgets-width
           #:*desktop-menu-trigger-fn* #:*host-activity-sampler* #:sample-host-activity))
(in-package #:generix.bar-widgets)

(define-protocol bar-widget-protocol
  "CONTEXT is the owning front-panel-state on either bar. BUTTON is a Linux button code."
  (:generic bar-widget-id (widget))
  (:generic bar-widget-label (widget))
  (:generic bar-widget-zones (widget))
  (:generic bar-widget-preferred-width (widget context))
  (:generic bar-widget-poll (widget now-ms context) "Return true when the display changed.")
  (:generic bar-widget-render (widget canvas x y w h theme context))
  (:generic bar-widget-handle-click (widget local-x local-y button context))
  (:generic bar-widget-handle-scroll (widget dy context))
  (:generic bar-widget-mouse-doc (widget context) "Return title, left, middle and right hints."))

(defclass bar-widget ()
  ((id :initarg :id :reader bar-widget-id)
   (label :initarg :label :reader bar-widget-label)
   (zones :initarg :zones :initform :both :reader bar-widget-zones)
   (width :initarg :width :initform 90 :reader preferred-width)
   (minimum :initarg :min-width :initform 0 :reader minimum-width)
   (paint :initarg :render :initform nil :reader painter)
   (poll :initarg :poll :initform nil :reader poller)
   (click :initarg :click :initform nil :reader clicker)
   (scroll :initarg :scroll :initform nil :reader scroller)
   (doc :initarg :mouse-doc :initform nil :reader documenter)))

(define-presentation-type bar-widget (presentation-object) "Live bar widget.")
(defmethod present-object ((w bar-widget)) (values 'bar-widget (bar-widget-label w)))
(defmethod minimum-width (widget) (declare (ignore widget)) 0)
(defmethod bar-widget-preferred-width ((w bar-widget) context)
  (declare (ignore context)) (preferred-width w))
(defmethod bar-widget-render ((widget bar-widget) canvas x y w h theme context)
  (if (painter widget) (funcall (painter widget) widget canvas x y w h theme context)
      (canvas-draw-text canvas (bar-widget-label widget) (+ x 4) (+ y 2) (theme-syn-kw theme) :font :ui)))
(defmethod bar-widget-poll ((w bar-widget) now context)
  (when (poller w) (funcall (poller w) w now context)))
(defmethod bar-widget-handle-click ((w bar-widget) x y button context)
  (when (clicker w) (funcall (clicker w) w x y button context)))
(defmethod bar-widget-handle-scroll ((w bar-widget) dy context)
  (when (scroller w) (funcall (scroller w) w dy context)))
(defmethod bar-widget-mouse-doc ((w bar-widget) context)
  (if (documenter w) (funcall (documenter w) w context)
      (values (bar-widget-label w) "Interact" "Splice widget" "Super+Right: inspect")))

(defvar *registry* (make-hash-table))
(defun register-bar-widget (widget)
  (check-type (bar-widget-id widget) keyword)
  (check-type (bar-widget-zones widget) (member :both :front-panel :top-strip))
  (setf (gethash (bar-widget-id widget) *registry*) widget)
  (fp::bar-definitions-changed)
  widget)

(defmacro define-bar-widget (id &rest initargs &key (class ''bar-widget) (label (string-capitalize id))
                                       &allow-other-keys)
  "Register a widget or replace its definition live. :CLASS selects a CLOS subclass.
:RENDER, :POLL, :CLICK, :SCROLL and :MOUSE-DOC take the corresponding protocol arguments."
  (let ((args (copy-list initargs)))
    (remf args :class) (remf args :label)
    `(register-bar-widget (make-instance ,class :id ,id :label ,label ,@args))))

(defparameter *legacy-aliases* '((:volume . :volume-meter) (:switchyard . :switchyard-leases)
                                 (:clock . :clock-display)))
(defmethod bar-widget-id ((w fp:bar-item))
  (let ((name (fp:instrument-name w)))
    (or (car (rassoc name *legacy-aliases*)) name)))
(defmethod bar-widget-label ((w fp:bar-item)) (fp::%instrument-doc w))
(defmethod bar-widget-zones ((w fp:bar-item)) :both)
(defmethod bar-widget-preferred-width ((w fp:bar-item) context) (declare (ignore context)) (fp:instrument-width w))
(defmethod bar-widget-poll ((w fp:bar-item) now context) (declare (ignore now context)) nil)
(defmethod bar-widget-mouse-doc ((w fp:bar-item) context)
  (declare (ignore context)) (describe-pointer-actions w))
(defun open-rack (ctx tab)
  (when (and fp:*hardware-rack-open-fn* tab)
    (let ((generix.session:*active-session* (or (fp::panel-session ctx) generix.session:*active-session*)))
      (fp:front-panel-close-drawers ctx)
      (funcall fp:*hardware-rack-open-fn* tab)
      t)))

(defmethod bar-widget-handle-scroll ((w fp:panel-instrument) dy context)
  (declare (ignore context))
  (when (and (eq :volume-meter (fp:instrument-name w)) (not (zerop dy)))
    (fp:audio-adjust-volume (if (minusp dy) 5 -5)) t))

(defmethod bar-widget-handle-click ((w fp:panel-instrument) x y button context)
  (declare (ignore x y))
  (case button
    (272 (fp:instrument-handle-click w (fp::widget-engine context) context) t)
    (273 (open-rack context (fp::instrument-rack-tab w)))))
(defmethod bar-widget-handle-click ((w fp:bar-widget) x y button context)
  ;; Retained subtrees dispatch to the exact ui-node through their bar mount.
  (declare (ignore x y button context)) nil)
(defmethod bar-widget-handle-scroll ((w fp:bar-item) dy context) (declare (ignore dy context)) nil)

(defun find-bar-widget (id)
  (or (gethash id *registry*) (fp::bar-item (or (cdr (assoc id *legacy-aliases*)) id))))

(defun list-bar-widgets (&optional zone)
  "List registered objects, or the mounted objects in display order for ZONE."
  (when zone (return-from list-bar-widgets (copy-list (ordered-items zone))))
  (remove-duplicates (append (loop for w being the hash-values of *registry* collect w)
                             (fp:list-bar-items)) :key #'bar-widget-id :from-end t))

(defparameter *default-front* #(:menu-button :workbench :apps-drawer :activities :host-activity
                                :brightness :legacy-items))
(define-setting :front-panel-widgets (or list simple-vector) *default-front*
  "Ordered widget IDs. :legacy-items expands registered, enabled panel instruments and retained UI bays.")
(define-setting :top-bar-widgets (or list simple-vector)
  #(:status-brand :status-activities :status-layout :status-probe :legacy-items :status-telemetry :status-segments)
  "Ordered top widgets, literal strings or named nullary string providers.")

(defun setting-key (zone) (ecase zone (:front-panel :front-panel-widgets) (:top-strip :top-bar-widgets)))

(defun hidden-spec-p (spec)
  (and (simple-vector-p spec) (= 2 (length spec)) (eq :hidden (svref spec 0))))

(defun normalize-spec (spec)
  (when (hidden-spec-p spec) (return-from normalize-spec spec))
  (when (consp spec)
    (destructuring-bind (kind value) spec
      (return-from normalize-spec
        (ecase kind
          (:widget (normalize-spec value))
          (:text (check-type value string) value)
          (:provider (check-type value symbol) value)))))
  (typecase spec
    (symbol spec) (string spec)
    (t (let ((id (bar-widget-id spec)))
         (unless (eq spec (find-bar-widget id)) (register-bar-widget spec))
         id))))

(defun layout-changed (key value)
  ;; Config exports values as executable Lisp. A vector of names round-trips
  ;; without evaluating its contents or printing a live CLOS object.
  (setf (generix.protocol::%setting-value (find-setting key))
        (or (handler-case
                (when (or (vectorp value) (list-length value))
                  (map 'simple-vector #'normalize-spec value))
              (error () nil))
            #()))
  (fp::bar-definitions-changed))

(dolist (key '(:front-panel-widgets :top-bar-widgets))
  (register-setting-observer key 'layout-changed))

(defclass string-widget (bar-widget)
  ((provider :initarg :provider :initform nil :reader provider)
   (text :initarg :text :initform "" :accessor provider-text)))
(defmethod bar-widget-poll ((w string-widget) now context)
  (declare (ignore now context))
  (when (provider w)
    (let ((next (handler-case (funcall (provider w))
                  (error () (setf (slot-value w 'provider) nil) ""))))
      (unless (stringp next) (setf next ""))
      (unless (string= next (provider-text w)) (setf (provider-text w) (copy-seq next)) t))))
(defmethod bar-widget-preferred-width ((w string-widget) context)
  (declare (ignore context)) (+ 8 (* 8 (length (provider-text w)))))
(defmethod bar-widget-render ((widget string-widget) canvas x y w h theme context)
  (declare (ignore w h context))
  (canvas-draw-text canvas (provider-text widget) (+ x 4) (+ y 2) (theme-syn-num theme) :font :mono-small))

(defvar *front-items* nil)
(defvar *top-items* nil)
(defvar *resolved-revision* -1)
(defun resolve-items (zone specs)
  (let ((hidden (loop for spec across (coerce specs 'vector) when (hidden-spec-p spec) collect (svref spec 1)))
        items)
    (labels ((add (w)
               (when (and w (not (member (bar-widget-id w) hidden :test #'equal)) (member (bar-widget-zones w) (list :both zone)))
                 (pushnew w items)))
             (resolve (spec)
               (cond ((eq spec :legacy-items)
                      (dolist (item (fp:list-bar-items :bar zone :enabled-only t))
                        (add (find-bar-widget (bar-widget-id item)))))
                     ((find-bar-widget spec)
                      (let ((w (find-bar-widget spec)))
                        (when (or (not (typep w 'fp:bar-item)) (fp:bar-item-enabled-p w)) (add w))))
                     ((and (eq zone :top-strip) (or (stringp spec) (and (symbolp spec) (fboundp spec))))
                      (add (make-instance 'string-widget :id spec :label (string spec) :zones :top-strip
                                          :text (if (stringp spec) spec "") :provider (unless (stringp spec) spec)))))))
      (map nil #'resolve specs)
      (when (and (null items) (eq zone :front-panel) (not (find :empty specs)))
        (map nil #'resolve *default-front*)))
    (nreverse items)))

(defun ordered-items (zone)
  (unless (= *resolved-revision* fp::*bar-revision*)
    (setf *front-items* (resolve-items :front-panel (setting-value :front-panel-widgets))
          *top-items* (resolve-items :top-strip (setting-value :top-bar-widgets))
          *resolved-revision* fp::*bar-revision*))
  (ecase zone (:front-panel *front-items*) (:top-strip *top-items*)))

(defun save-order (zone ids &optional removed)
  ;; Preserve unloaded plugin names and the live expansion point across edits.
  (let* ((prev (coerce (setting-value (setting-key zone)) 'list))
         (suffix (loop for entry in prev
                       unless (or (member entry ids :test #'equal) (eq entry :empty)
                                  (equal entry removed)
                                  (and (hidden-spec-p entry) (member (svref entry 1) ids :test #'equal))
                                  (and (find-bar-widget entry) (not (hidden-spec-p entry))))
                         collect entry))
         (items (append ids suffix)))
    (when (and removed (member :legacy-items prev)) (push (vector :hidden removed) items))
    (setf (setting-value (setting-key zone)) (coerce (or items '(:empty)) 'simple-vector))))
(defmacro define-order-command (name (bar widget &rest args) doc &body body)
  ;; Meta-Run supplies a single NIL. Its interactive view uses the same helpers
  ;; as a fully specified REPL invocation, including when both bars share an ID.
  `(progn
     (defun ,name (,bar &optional ,widget ,@args)
       ,doc
       (if (null ,bar) (fp:open-bar-customizer nil) (progn ,@body)))
     (generix.protocol::%register-command ',name ,doc
       ',(loop for arg in (list* bar widget args) collect (list :var arg :type 'presentation-object))
       nil #',name ',(generix.protocol::current-source-pathname))))

(define-order-command reorder-bar-widget (bar widget-id new-index)
  "Place a mounted widget at a zero-based index on BAR."
  (check-type new-index integer)
  (let ((ids (mapcar #'bar-widget-id (ordered-items bar))))
    (unless (member widget-id ids :test #'equal) (error "Unmounted widget ~S" widget-id))
    (let* ((rest (remove widget-id ids :test #'equal))
           (pos (max 0 (min new-index (length rest)))))
      (save-order bar (append (subseq rest 0 pos) (list widget-id) (nthcdr pos rest))))))

(define-order-command move-bar-widget (bar widget-id delta)
  "Move a widget by DELTA positions."
  (let ((index (position widget-id (ordered-items bar) :test #'equal :key #'bar-widget-id)))
    (unless index (error "Unmounted widget ~S" widget-id))
    (reorder-bar-widget bar widget-id (+ index delta))))

(define-order-command toggle-bar-widget (bar widget-id)
  "Add a widget at the end, or remove it if mounted."
  (let ((ids (mapcar #'bar-widget-id (ordered-items bar))))
    (if (member widget-id ids :test #'equal) (save-order bar (remove widget-id ids :test #'equal) widget-id)
        (let ((w (or (find-bar-widget widget-id) (error "Unknown widget ~S" widget-id))))
          (unless (member (bar-widget-zones w) (list :both bar)) (error "Invalid zone ~S" bar))
          (when (and (typep w 'fp:bar-item) (not (fp:bar-item-enabled-p w)))
            (fp:set-bar-item-enabled (fp:instrument-name w) t))
          (save-order bar (append ids (list widget-id)))))))
(defun rim (canvas x y w h theme &optional raised)
  (let ((r (theme-chrome-ramp theme)))
    (generix.ui::paint-bevel canvas x y w h (if raised (bevel-ramp-base r) (theme-well-base theme))
                            (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p (not raised))))

(defvar *desktop-menu-trigger-fn* nil
  "G4-B hook taking the desktop session and absolute screen X and Y.")
(defun box-for (widget context)
  (find widget (fp:front-panel-hit-boxes context) :key #'presentation-box-object))
(defun menu-click (w x y button ctx)
  (let ((box (box-for w ctx)))
    (when (and (= button 272) *desktop-menu-trigger-fn*)
      (funcall *desktop-menu-trigger-fn* (fp::panel-session ctx)
               (+ x (if box (presentation-box-x box) 0))
               (+ y (if box (presentation-box-y box) 0)))
      t)))
(defun tile (widget canvas x y w h theme context)
  (declare (ignore context))
  (rim canvas x y w h theme t)
  (canvas-draw-text canvas (bar-widget-label widget) (+ x 5) (+ y (max 1 (floor (- h 14) 2)))
                    (theme-syn-kw theme) :font :mono-bold))
(defun paint-menu-medallion (widget canvas x y w h theme context)
  (rim canvas x y w h theme t)
  (let ((cx (+ x (floor w 2))) (cy (+ y (floor h 2))))
    (unless (generix.ui::draw-icon canvas :lambda (- cx 12) (- cy 16) 24)
      (canvas-draw-text canvas (bar-widget-label widget) (+ x 4) (- cy 12)
                        (theme-syn-kw theme) :font :mono-bold))
    (canvas-fill-rect canvas (- cx 5) (+ cy 10) 10 6 #x161B20FF)
    (canvas-fill-rect canvas (- cx 4) (+ cy 11) 8 4
                      (ecase (fp::update-lambda-led context)
                        (:blocked #xF25567FF) (:working #xF5B942FF)
                        (:eval #xFFD180FF) (:idle #x52D17AFF)))))

(define-bar-widget :menu-button :label "[λ]" :zones :front-panel :width 36 :render #'paint-menu-medallion :click #'menu-click)
(define-bar-widget :apps-drawer :label "Apps" :zones :front-panel :width 46 :render #'tile
  :click (lambda (w x y button ctx)
           (declare (ignore x y))
           (when (= button 272)
             (let ((box (box-for w ctx)))
               (fp:front-panel-toggle-drawer ctx :tools (if box (presentation-box-x box) 0))) t)))

(defclass compound-bay (bar-widget) ())
(define-bar-widget :workbench :class 'compound-bay :zones :front-panel :width 98 :min-width 58
  :render (lambda (widget c x y w h theme ctx)
            (declare (ignore widget)) (fp::paint-workbench-bay c ctx x w (+ h 10) theme y)))
(define-bar-widget :activities :class 'compound-bay :zones :front-panel :width 176 :min-width 116
  :render (lambda (widget c x y w h theme ctx)
            (declare (ignore widget)) (fp::paint-activities-bay c ctx x w (+ h 10) theme y)))

(defclass clock-widget (bar-widget)
  ((hour24 :initform t :accessor hour24) (seconds :initform nil :accessor show-seconds)
   (stamp :initform -1 :accessor clock-stamp) (time :initform "--:--" :accessor clock-text)
   (date :initform "" :accessor clock-date)))
(defun update-clock (w universal-time)
  (multiple-value-bind (s m h day month year weekday) (decode-universal-time universal-time)
    (declare (ignore year))
    (setf (clock-text w)
          (format nil "~2,'0D:~2,'0D~@[~A~]~A"
                  (if (hour24 w) h (1+ (mod (1- h) 12))) m
                  (when (show-seconds w) (format nil ":~2,'0D" s))
                  (cond ((hour24 w) "") ((< h 12) " AM") (t " PM")))
          (clock-date w) (format nil "~A ~A ~D" (aref #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun") weekday)
                                 (aref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (1- month)) day))))
(defmethod bar-widget-poll ((w clock-widget) now ctx)
  (declare (ignore now ctx))
  (let* ((ut (get-universal-time)) (stamp (if (show-seconds w) ut (floor ut 60))))
    (unless (= stamp (clock-stamp w)) (setf (clock-stamp w) stamp) (update-clock w ut) t)))
(defmethod initialize-instance :after ((widget clock-widget) &key)
  (bar-widget-poll widget 0 nil))
(defmethod bar-widget-render ((widget clock-widget) c x y w h theme ctx)
  (declare (ignore ctx))
  (rim c x y w h theme)
  (canvas-draw-text c (clock-text widget) (+ x 5) (+ y (if (> h 34) 8 2))
                    (bevel-ramp-fg (theme-active-ramp theme)) :font :mono-bold)
  (when (> h 34)
    (canvas-draw-text c (clock-date widget) (+ x 5) (+ y 28) (theme-syn-num theme) :font :ui-small)))
(defun %invoke-clock-calendar (ctx)
  "Invoke the registered clock-click hook or Calendar command when a live session is active."
  (when (and (boundp 'generix.session:*active-session*)
             generix.session:*active-session*)
    (cond
      ((functionp fp:*clock-click-fn*)
       (funcall fp:*clock-click-fn* (and ctx (fp::widget-engine ctx)) ctx) t)
      ((and (symbolp fp:*clock-click-fn*) (fboundp fp:*clock-click-fn*))
       (funcall fp:*clock-click-fn* (and ctx (fp::widget-engine ctx)) ctx) t)
      (t
       (let ((cal-cmd (or (loop for cmd in (list-commands)
                                when (string-equal (symbol-name (command-name cmd)) "TOGGLE-CALENDAR")
                                  return (command-name cmd))
                          (loop for cmd in (list-commands)
                                when (string-equal (symbol-name (command-name cmd)) "OPEN-CALENDAR")
                                  return (command-name cmd)))))
         (when cal-cmd
           (invoke-command cal-cmd)
           t))))))
(defmethod bar-widget-handle-click ((widget clock-widget) x y button ctx)
  (declare (ignore x y))
  (case button
    (272 (when (%invoke-clock-calendar ctx)
           (return-from bar-widget-handle-click t))
         (setf (hour24 widget) (not (hour24 widget))))
    (273 (setf (show-seconds widget) (not (show-seconds widget))))
    (otherwise (return-from bar-widget-handle-click nil)))
  (setf (clock-stamp widget) -1)
  (bar-widget-poll widget 0 ctx))
(define-bar-widget :clock :class 'clock-widget :width 112
  :mouse-doc (lambda (w ctx) (declare (ignore w ctx)) (values "Clock" "Open Calendar" "Splice" "Show seconds")))

(defun brightness-call (name &rest args)
  (let* ((pkg (find-package :generix.brightness)) (sym (and pkg (find-symbol name pkg))))
    (when (and sym (fboundp sym)) (apply sym args))))
(defclass brightness-widget (bar-widget)
  ((deadline :initform -1 :accessor brightness-deadline)
   (percent :initform nil :accessor brightness-percent) (text :initform "--" :accessor brightness-text)))
(defun update-brightness (widget n)
  (unless (eql n (brightness-percent widget))
    (setf (brightness-percent widget) n (brightness-text widget) (if n (format nil "~D%" n) "--")) t))
(defmethod bar-widget-poll ((w brightness-widget) now ctx)
  (declare (ignore ctx))
  (when (and (>= now (brightness-deadline w))
             (or generix.settings:*auto-save-config-p*
                 (not (equal (ignore-errors (symbol-value (find-symbol "*BRIGHTNESS-SYSFS-ROOT*" :generix.brightness)))
                             #p"/sys/class/backlight/"))))
    (setf (brightness-deadline w) (+ now 2000))
    (update-brightness w (and (brightness-call "BRIGHTNESS-AVAILABLE-P")
                              (brightness-call "BRIGHTNESS-GET-PERCENT")))))
(defmethod bar-widget-render ((widget brightness-widget) c x y w h theme ctx)
  (declare (ignore ctx))
  (rim c x y w h theme)
  (unless (generix.ui::draw-icon c :sun (+ x 4) (+ y 3) 16)
    (canvas-draw-text c "☀" (+ x 4) (+ y 3) (theme-syn-num theme) :font :mono-small))
  (canvas-draw-text c (brightness-text widget) (+ x 22) (+ y 3) (theme-syn-num theme) :font :mono-small)
  (when (brightness-percent widget)
    (canvas-fill-rect c (+ x 3) (+ y h -5) (floor (* (max 0 (- w 6)) (brightness-percent widget)) 100)
                      2 (theme-syn-num theme))))
(defmethod bar-widget-handle-scroll ((widget brightness-widget) dy ctx)
  (declare (ignore ctx))
  (unless (zerop dy)
    (let ((n (brightness-call "BRIGHTNESS-STEP" (if (minusp dy) 5 -5))))
      (when n (update-brightness widget n) t))))
(defmethod bar-widget-handle-click ((widget brightness-widget) x y button ctx)
  (declare (ignore x y))
  (case button
    (272 (bar-widget-handle-scroll widget -1 ctx))
    (273 (bar-widget-handle-scroll widget 1 ctx))
    (274 (unless (fp::super-held-p ctx) (open-rack ctx :display)))))
(define-bar-widget :brightness :class 'brightness-widget :width 74
  :mouse-doc (lambda (w ctx)
               (declare (ignore w ctx))
               (values "Brightness" "+5%" (if fp:*hardware-rack-open-fn* "Rack / Super: splice" "Splice") "-5%")))

;;;; Linux telemetry runs on a single outstanding worker. The compositor consumes
;;;; complete snapshots. No subprocesses, filesystem walks or sorting in paint.
(defstruct host-history total idle (processes (make-hash-table)))
(defvar *host-history* (make-host-history))
(defun numbers (s)
  (loop for field in (uiop:split-string s :separator '(#\Space #\Tab))
        for n = (parse-integer field :junk-allowed t) when n collect n))
(defun cpu-counters ()
  (with-open-file (s "/proc/stat")
    ;; guest/guest_nice are already included in user/nice.
    (let ((fields (numbers (read-line s))))
      (values (loop for n in fields repeat 8 sum n) (+ (fourth fields) (or (fifth fields) 0))
              (loop for line = (read-line s nil) while (and line (uiop:string-prefix-p "cpu" line)) count t)))))
(defun memory-counters ()
  (with-open-file (s "/proc/meminfo")
    (loop with total for line = (read-line s nil) while line
          when (uiop:string-prefix-p "MemTotal:" line) do (setf total (first (numbers line)))
          when (uiop:string-prefix-p "MemAvailable:" line) return (values total (first (numbers line))))))
(defun disk-percent ()
  (multiple-value-bind (out err rc)
      (generix.async:run-bounded-command '("df" "--output=pcent" "/") :timeout 1 :output-limit 512)
    (declare (ignore err))
    (when (zerop rc) (first (numbers (subseq out (1+ (position #\Newline out))))))))
(defun gpu-percent ()
  (loop for path in (directory "/sys/class/drm/card*/device/gpu_busy_percent")
        for n = (ignore-errors (with-open-file (s path) (parse-integer (read-line s))))
        when n maximize n into peak and count t into seen
        finally (return (when (plusp seen) peak))))
(defun process-samples (history ticks cores total-kib)
  (let ((old (host-history-processes history)) (next (make-hash-table)) rows)
    (sb-ext:map-directory
     (lambda (path)
       (let ((pid (parse-integer (file-namestring path) :junk-allowed t)))
         (when pid
           (handler-case
               (with-open-file (s (format nil "/proc/~D/stat" pid) :external-format '(:utf-8 :replacement #\?))
                 (let* ((line (uiop:slurp-stream-string s))
                        (end (position #\) line :from-end t))
                        (comm (subseq line (1+ (position #\( line)) end))
                        (fields (uiop:split-string (subseq line (+ end 2)) :separator " "))
                        (start (parse-integer (nth 19 fields)))
                        (used (+ (parse-integer (nth 11 fields)) (parse-integer (nth 12 fields))))
                        (rss (* (sb-posix:getpagesize) (parse-integer (nth 21 fields) :junk-allowed t)))
                        (prev (gethash pid old)))
                   (setf (gethash pid next) (cons start used))
                   (push (list comm (if (and prev (= start (car prev)) (plusp ticks))
                                        (round (* 100 cores (max 0 (- used (cdr prev)))) ticks) 0)
                               (round (* 100 rss) (* 1024 total-kib))) rows)))
             (file-error () nil) (stream-error () nil)))))
     #p"/proc/" :files nil :directories :as-files :classify-symlinks nil)
    (setf (host-history-processes history) next)
    rows))
(defun sample-host-activity (&optional (history *host-history*))
  "Return (:CPU percent :GPU percent-or-NIL :RAM percent :DISK percent :PROCESSES ((comm cpu ram)...)).
Process CPU is interval usage, where one saturated core is 100%. The first observation establishes a baseline."
  (multiple-value-bind (total idle cores) (cpu-counters)
    (multiple-value-bind (mem available) (memory-counters)
      (let* ((delta (- total (or (host-history-total history) total)))
             (idle-delta (- idle (or (host-history-idle history) idle))))
        (setf (host-history-total history) total (host-history-idle history) idle)
        (list :cpu (when (plusp delta) (round (* 100 (- delta idle-delta)) delta))
              :gpu (ignore-errors (gpu-percent)) :ram (round (* 100 (- mem available)) mem)
              :disk (ignore-errors (disk-percent))
              :processes (process-samples history delta cores mem))))))
(defvar *host-activity-sampler* #'sample-host-activity "Nullary function returning the SAMPLE-HOST-ACTIVITY plist.")
(defclass host-widget (bar-widget)
  ((deadline :initform -1 :accessor host-deadline) (pending :initform nil :accessor host-pending)
   (channel :initform (generix.async:make-async-channel) :reader host-channel)
   (history :initform (make-host-history) :reader history)
   (snapshot :initform nil :accessor snapshot) (sort-key :initform :cpu :accessor sort-key)
   (metrics :initform #("--" "--" "--" "--") :accessor metrics)
   (rows :initform nil :accessor host-rows)))
(defun format-host (w)
  (let* ((data (snapshot w)) (key (if (eq :cpu (sort-key w)) #'second #'third))
         (procs (stable-sort (copy-list (getf data :processes)) #'> :key key)))
    (setf (metrics w) (map 'vector (lambda (k) (let ((n (getf data k))) (if n (format nil "~D%" n) "--")))
                           '(:cpu :gpu :ram :disk))
          (host-rows w) (loop for (name cpu ram) in procs repeat 3 for rank from 1
                              collect (format nil "~D. ~A ~D%" rank (truncate-text name 12)
                                              (if (eq :cpu (sort-key w)) cpu ram))))))
(defmethod bar-widget-poll ((w host-widget) now ctx)
  (declare (ignore ctx))
  (let ((changed nil))
    (dolist (reply (generix.async:channel-drain (host-channel w)))
      (setf (host-pending w) nil)
      (when (and (eq (car reply) :ok) (not (equal (second reply) (snapshot w))))
        (setf (snapshot w) (second reply)) (format-host w) (setf changed t)))
    (when (and (not (host-pending w)) (>= now (host-deadline w))
               (or generix.settings:*auto-save-config-p*
                   (not (eq *host-activity-sampler* #'sample-host-activity))))
      (let ((sampler *host-activity-sampler*))
        (setf (host-deadline w) (+ now 2000) (host-pending w) t)
        (generix.async:submit-async-job (lambda () (let ((*host-history* (history w))) (funcall sampler)))
                                        :channel (host-channel w) :timeout 3 :name "Bar host telemetry")))
    changed))
(defmethod bar-widget-render ((widget host-widget) c x y w h theme ctx)
  (declare (ignore ctx))
  (rim c x y w h theme)
  (let* ((wide (> h 35)) (pitch (if wide 15 0))
         (bar-width (max 6 (min 30 (floor w 12)))))
    (loop for tag across #("CPU" "GPU" "MEM" "DSK") for i from 0
          for key in '(:cpu :gpu :ram :disk) for n = (getf (snapshot widget) key)
          for xx = (+ x 3 (if wide 0 (floor (* i w) 4))) for yy = (+ y 1 (* pitch i))
          for ink = (case i (0 (theme-ok-fg theme)) (1 (theme-syn-kw theme))
                             (2 (theme-syn-num theme)) (3 (theme-warn-fg theme)))
          do (canvas-draw-text c tag xx yy ink :font :ui-small)
             (canvas-draw-text c (aref (metrics widget) i) (+ xx 25) yy (bevel-ramp-fg (theme-chrome-ramp theme)) :font :ui-small)
             (when (and wide n)
               (canvas-fill-rect c (+ xx 56) (+ yy 6) (floor (* bar-width (min 100 (max 0 n))) 100) 3 ink)))
    (when wide
      (loop for row in (host-rows widget) for yy from (+ y 3) by 17
            do (canvas-draw-text c row (+ x bar-width 64) yy (bevel-ramp-fg (theme-chrome-ramp theme)) :font :mono-small)))))
(defmethod bar-widget-handle-click ((w host-widget) x y button ctx)
  (declare (ignore x y ctx))
  (case button
    (273 (setf (sort-key w) (if (eq (sort-key w) :cpu) :ram :cpu)) (format-host w) t)
    (272 (let* ((pkg (find-package :generix.process-inspector))
                (cmd (and pkg (find-symbol "OPEN-PROCESS-INSPECTOR" pkg))))
           (when (and cmd (find-command cmd)) (invoke-command cmd nil) t)))))
(define-bar-widget :host-activity :class 'host-widget :width 244 :min-width 205
  :mouse-doc (lambda (w ctx) (declare (ignore w ctx))
               (values "Host activity" "Process Inspector" "Splice" "Sort by CPU / RAM")))
(define-bar-widget :status-brand :zones :top-strip :width 75 :label "GENERIX" :render #'tile)
(defclass status-activities (compound-bay) ())
(defmethod bar-widget-preferred-width ((widget status-activities) ctx)
  (let ((eng (fp::widget-engine ctx)))
    (if eng (loop for id in (generix.tier1:engine-activities eng)
                  sum (+ 40 (* 7 (length (symbol-name id))))) 180)))
(defmethod bar-widget-render ((widget status-activities) canvas x y w h theme ctx)
  (let* ((eng (fp::widget-engine ctx)) (ids (and eng (generix.tier1:engine-activities eng)))
         (windows (and eng (generix.tier1:engine-list-all-active-surfaces eng)))
         (remaining w))
    (loop for (id . tail) on ids do
      (let* ((key id) (n (count id windows :key #'generix.tier1:surface-entry-activity))
             (label (format nil "~S (~D)" id n))
             (width (if tail (min remaining (+ 40 (* 7 (length (symbol-name id))))) remaining))
             (r (if (eq id (generix.tier1:engine-active-activity eng))
                    (theme-active-ramp theme) (theme-chrome-ramp theme))))
        (when (> width 2)
          (canvas-fill-bevel-rect canvas x y (- width 2) h (bevel-ramp-base r)
                                  (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1)
          (canvas-draw-text canvas label (+ x 3) (+ y 2) (bevel-ramp-fg r) :font :mono-small)
          (funcall fp::*record-box* x y (- width 2) h key 'desktop-activity label
                   (lambda (hud engine) (declare (ignore hud engine))
                     (invoke-command 'switch-activity key))))
        (incf x width) (decf remaining width)))))
(define-bar-widget :status-activities :class 'status-activities :zones :top-strip)

(define-bar-widget :status-layout :zones :top-strip :width 94 :label "Cycle layout"
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget))
            (rim canvas x y w h theme t)
            (let ((eng (fp::widget-engine ctx)))
              (when eng (canvas-draw-text canvas (symbol-name (generix.tier1:engine-layout-mode eng))
                                          (+ x 4) (+ y 2) (theme-syn-kw theme) :font :mono-small))))
  :click (lambda (widget x y button ctx) (declare (ignore widget x y ctx))
           (when (= button 272) (invoke-command 'switch-layout-mode :cycle) t)))
(define-bar-widget :status-probe :zones :top-strip :width 84 :label "Inspection mode"
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget)) (rim canvas x y w h theme t)
            (let ((s (fp::panel-session ctx)))
              (canvas-draw-text canvas
                (if (and s (generix.overlay:hud-probe-mode-p (generix.session:session-hud s)))
                    "[PROBE:ON]" "[PROBE]") (+ x 4) (+ y 2) (theme-syn-num theme) :font :mono-small)))
  :click (lambda (widget x y button ctx) (declare (ignore widget x y ctx))
           (when (= button 272) (invoke-command 'toggle-probe-mode nil) t)))
(define-bar-widget :status-telemetry :zones :top-strip :width 270
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget)) (rim canvas x y w h theme)
            (let ((e (fp::widget-engine ctx)))
              (when e
                (let ((fault (generix.isolation:guarded-hook-tripped-p (generix.tier1:engine-layout-hook e))))
                  (canvas-draw-text canvas
                    (format nil "~A  GC ~DB  ARENA ~DB  ~A" (fp::front-panel-display-name ctx)
                            (generix.tier1:engine-last-gc-bytes e) (generix.tier1:engine-last-arena-bytes e)
                            (if fault "FAULT" "OK"))
                    (+ x 4) (+ y 2) (if fault (theme-err-fg theme) (theme-ok-fg theme)) :font :mono-small))))))
(defclass segment-widget (string-widget) ())
(defmethod provider-text ((widget segment-widget)) fp::*segment-text*)
(define-bar-widget :status-segments :class 'segment-widget :zones :top-strip :label "Status providers")

(defvar *zone* :front-panel)
(defmethod bar-widget-render ((item fp:bar-item) c x y w h theme ctx)
  (cond ((eq *zone* :front-panel) (fp::paint-instrument-bay item c ctx x w (+ h 10) theme y))
        ((typep item 'fp:bar-widget)
         (let* ((drawer (fp::widget-drawer item)) (arrow (if drawer (min 16 w) 0)))
           (fp::paint-bar-widget ctx item :top-strip c x y (- w arrow) h 0 0)
           (when drawer
             (let ((ax (+ x w (- arrow))))
               (rim c ax y arrow h theme t)
               (canvas-draw-triangle c (+ ax (floor arrow 2)) (+ y (floor h 2)) 3 :down (theme-syn-kw theme))
               (funcall fp::*record-box* ax y arrow h item 'presentation-object "Open drawer"
                        (lambda (hud engine) (declare (ignore hud engine))
                          (fp:front-panel-toggle-drawer ctx item
                            (+ x (round (aref (generix.tier1:engine-top-bar-rect (fp::widget-engine ctx)) 0))))))))))
        (t (fp:instrument-render item c x y w h (fp::widget-engine ctx) ctx theme))))

(defun top-bar-widgets-width (context)
  (loop for item in (ordered-items :top-strip) sum (+ 4 (bar-widget-preferred-width item context))))

(defun paint-items (zone canvas x y width height theme context)
  (let* ((*zone* zone) (items (ordered-items zone))
         (available (max 0 (- width (* 4 (max 0 (1- (length items)))))))
         (requested (loop for item in items sum (max 1 (bar-widget-preferred-width item context))))
         (reserved (loop for item in items sum (min (max 1 (bar-widget-preferred-width item context))
                                                    (minimum-width item)))))
    ;; Keep important labels legible before sharing surplus pixels between bays.
    ;; Below the sum of all minima, shrink every bay proportionally.
    (let ((honor-minima (>= available reserved)))
      (dolist (item items)
        (let* ((pref (max 1 (bar-widget-preferred-width item context)))
               (base (if honor-minima (min pref (minimum-width item)) 0))
               (flex (if honor-minima (- requested reserved) requested))
               (budget (if honor-minima (- available reserved) available))
               (w (+ base (if (plusp flex) (min (- pref base) (floor (* budget (- pref base)) flex)) 0)))
               (left x))
          (when (plusp w)
            (with-canvas-clip (canvas x y w height)
              (bar-widget-render item canvas x y w height theme context))
            (unless (or (typep item 'compound-bay)
                        (and (typep item 'fp:bar-item)
                             (or (eq zone :front-panel) (typep item 'fp:bar-widget))))
              (funcall fp::*record-box* left y w height item 'bar-widget (bar-widget-label item)
                       (lambda (hud engine) (declare (ignore hud engine))
                         (bar-widget-handle-click item 0 0 272 context))))
            (incf x (+ w 4)))
          (decf requested pref) (decf available w) (decf reserved base))))))

(defun paint-front (canvas x y w h theme context)
  (paint-items :front-panel canvas x y w h theme context))

(defun render-top-bar-widgets (canvas context &key (x 0) (y 0) (width (- (canvas-width canvas) x))
                                            (height (- (canvas-height canvas) y)) engine)
  "Paint the configured strip in canvas-local coordinates. CONTEXT is a front-panel-state.
Supply ENGINE when painting before the first Front Panel render. Returns the used width."
  (when engine (setf (fp::widget-engine context) engine))
  (let* ((engine (fp::widget-engine context))
         (w (min (top-bar-widgets-width context) width (- (canvas-width canvas) x)))
         (h (min height (- (canvas-height canvas) y)))
         (cache (fp::top-cache context)))
    (unless (and (not (minusp x)) (not (minusp y)) (plusp w) (plusp h))
      (when engine (fp::prepare-bar context engine :top-strip))
      (setf (fp::top-cache context) nil (fp::top-widget-boxes context) nil)
      (return-from render-top-bar-widgets 0))
    (if (fp::bar-image-valid-p cache engine x y w h)
        (fp::transfer-bar-image cache canvas x y nil)
        (let ((boxes nil) (theme (active-theme)))
          (when engine (fp::prepare-bar context engine :top-strip))
          (let ((fp::*record-box*
                  (lambda (left top ww hh obj type label action)
                    (push (make-presentation-box :x left :y top :w ww :h hh :object obj
                                                 :ptype type :label label :action-fn action) boxes))))
            (canvas-fill-rect canvas x y w h (bevel-ramp-base (theme-chrome-ramp theme)))
            (paint-items :top-strip canvas x y w h theme context))
          (setf (fp::top-widget-boxes context) boxes
                (fp::top-cache context) (fp::save-bar-image cache canvas engine x y w h x y))))
    w))

(defun invalidate-panel (ctx)
  (setf (fp:front-panel-dirty-p ctx) t)
  (when (fp::top-cache ctx) (setf (fp::bar-image-revision (fp::top-cache ctx)) -1))
  (let ((s (fp::panel-session ctx))) (when s (setf (generix.session::session-top-bar-dirty-p s) t))))

(defun invalidate-widget (ctx)
  (invalidate-panel ctx)
  ;; Both bars may present the same registered object in several sessions.
  (loop for other being the hash-keys of fp::*bar-panels* unless (eq ctx other) do (invalidate-panel other)))

(defun dispatch-box (box context x y button)
  (when box
    (let ((item (presentation-box-object box)))
      (when (if (not (eq (presentation-box-ptype box) 'bar-widget))
                (and (= button 272) (funcall (presentation-box-action-fn box) nil (fp::widget-engine context)))
                (bar-widget-handle-click item (- x (presentation-box-x box))
                                         (- y (presentation-box-y box)) button context))
        (invalidate-widget context) t))))

(defun top-bar-widgets-handle-click (context x y button)
  "Dispatch a button press at strip canvas-local X,Y. Returns true if consumed."
  (or (dispatch-box (fp::%box-hit-test (fp::top-widget-boxes context) x y) context x y button)
      (loop for mount in (fp::panel-mounts context)
            when (and (eq (fp::mount-surface mount) :top-strip) (fp::mount-visible-p mount))
              do (let* ((root (fp::mount-root mount))
                        (lx (- (floor x) (generix.ui::root-origin-x root)))
                        (ly (- (floor y) (generix.ui::root-origin-y root)))
                        (node (generix.ui:ui-hit-test root lx ly)))
                   (when node
                     (let ((sx (+ lx (fp::mount-x mount))) (sy (+ ly (fp::mount-y mount))))
                       (fp::bar-button context mount node sx sy button 1 0)
                       (fp::bar-button context mount node sx sy button 0 0))
                     (return t))))))

(defun widget-input (ctx kind sx sy button state dy)
  (let* ((eng (fp::widget-engine ctx)) (rect (generix.tier1:engine-top-bar-rect eng))
         (tx (- sx (aref rect 0))) (ty (- sy (aref rect 1)))
         (top (fp::top-protocol-box ctx sx sy))
         (box (or top (when (fp::panel-interactive-p ctx)
                        (fp::%box-hit-test (fp:front-panel-hit-boxes ctx) sx sy))))
         (obj (and box (presentation-box-object box))))
    ;; Legacy instrument boxes on the Front Panel have presentation-object
    ;; type. Route only the extra gestures here. Super+Right was filtered by
    ;; route-bar-input before this point.
    (when (and (not top) (typep obj 'fp:panel-instrument))
      (case kind
        (:pointer-axis
         (when (bar-widget-handle-scroll obj (if (zerop dy) button dy) ctx)
           (invalidate-widget ctx)
           (return-from widget-input t)))
        (:pointer-button
         (when (and (= state 1) (= button 273) (bar-widget-handle-click obj 0 0 button ctx))
           (pushnew button (fp::pending-release ctx))
           (return-from widget-input t)))))
    ;; Leave the special Workbench and activity sub-targets and original
    ;; instruments with session-input's drawer, splice and rename handlers.
    (when (and box (or (and top (typep obj 'fp:bar-item)) (eq (presentation-box-ptype box) 'bar-widget)))
      (case kind
        (:pointer-motion
         (multiple-value-bind (label left middle right) (bar-widget-mouse-doc obj ctx)
           (fp:front-panel-set-mouse-doc ctx label left middle right obj))
         t)
        (:pointer-axis
         (when (bar-widget-handle-scroll obj (if (zerop dy) button dy) ctx)
           (invalidate-widget ctx) t))
        (:pointer-button
         (when (= state 1)
           (cond ((dispatch-box box ctx (floor (if top tx sx)) (floor (if top ty sy)) button))
                 ((= button 274)
                  (generix.session::%presentation-action (fp::panel-session ctx) obj
                    (presentation-box-ptype box) (presentation-box-label box) :splice)))
           (pushnew button (fp::pending-release ctx))
           t))))))

(defun poll-widgets (ctx ticks)
  (let ((now (floor (* ticks 1000) internal-time-units-per-second)))
    (let ((front (ordered-items :front-panel)))
      (dolist (item front) (when (bar-widget-poll item now ctx) (invalidate-widget ctx)))
      (when (and (fp::widget-engine ctx) (plusp (generix.tier1:engine-top-bar-texture (fp::widget-engine ctx))))
        (dolist (item (ordered-items :top-strip))
          (unless (member item front)
            (when (bar-widget-poll item now ctx) (invalidate-widget ctx))))))))

(defun widget-customizer-rows ()
  (loop for zone in '(:front-panel :top-strip)
        for shown = (ordered-items zone)
        for available = (remove-if-not (lambda (w) (member (bar-widget-zones w) (list :both zone)))
                                       (list-bar-widgets))
        append (cons (make-instance 'generix.ui:ui-label
                                    :label (if (eq zone :front-panel) "Front Panel" "Top Strip"))
                     (loop for widget in (append shown (remove-if (lambda (w) (member w shown)) available))
                           for i from 0
                           collect (let* ((bar zone) (id (bar-widget-id widget))
                                          (enabled (not (null (member widget shown)))))
                                     (fp::customizer-row widget (or (not enabled) (zerop i))
                                       (or (not enabled) (= i (1- (length shown))))
                                       :name id :enabled enabled :label (string id)
                                       :move (lambda (dir) (move-bar-widget bar id (if (eq dir :left) -1 1)))
                                       :toggle (lambda (on)
                                                 (unless (eql on enabled) (toggle-bar-widget bar id)))))))))

(setf fp::*item-mounted-in-zone-p* (lambda (widget zone) (member widget (ordered-items zone)))
      fp::*compose-front-widgets* #'paint-front fp::*protocol-bar-input* #'widget-input
      fp::*compose-top-widgets* #'render-top-bar-widgets fp::*widget-customizer-rows* #'widget-customizer-rows)
(defvar generix.session:*panel-pollers* nil)
(pushnew 'poll-widgets generix.session:*panel-pollers*)
(fp::bar-definitions-changed)


;; Export the same integration entry points from the existing chrome package.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (import '(render-top-bar-widgets top-bar-widgets-handle-click top-bar-widgets-width
            *desktop-menu-trigger-fn*) :generix.front-panel)
  (export '(render-top-bar-widgets top-bar-widgets-handle-click top-bar-widgets-width
            *desktop-menu-trigger-fn*) :generix.front-panel))
