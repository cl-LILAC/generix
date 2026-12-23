;;;; Shared widget protocol. Load after front-panel; optional apps may register later.
(defpackage #:generix.bar-widgets
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel))
  (:export #:bar-widget-protocol #:bar-widget #:define-bar-widget #:register-bar-widget
           #:bar-widget-id #:bar-widget-label #:bar-widget-zones #:bar-widget-preferred-width
           #:bar-widget-poll #:bar-widget-render #:bar-widget-handle-click
           #:bar-widget-handle-scroll #:bar-widget-mouse-doc #:bar-widget-toggle-popover
           #:list-bar-widgets #:find-bar-widget
           #:reorder-bar-widget #:move-bar-widget #:toggle-bar-widget
           #:render-top-bar-widgets #:top-bar-widgets-handle-click #:top-bar-widgets-width
           #:*desktop-menu-trigger-fn* #:*host-activity-sampler* #:sample-host-activity
           #:*now-playing-provider* #:*now-playing-open-fn*
           #:now-playing-widget #:now-playing-title #:now-playing-artist
           #:now-playing-playing-p #:now-playing-track #:now-playing-button-rect))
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
   (doc :initarg :mouse-doc :initform nil :reader documenter)
   (drawer-fn :initarg :drawer-fn :initform nil :reader widget-drawer-fn)
   (drawer-width :initarg :drawer-width :initform nil :reader widget-drawer-width)
   (drawer-height :initarg :drawer-height :initform nil :reader widget-drawer-height)))

(defmethod fp:drawer-builder ((w bar-widget))
  (widget-drawer-fn w))

(defmethod fp:drawer-dimensions ((w bar-widget))
  (values (or (widget-drawer-width w) 196)
          (or (widget-drawer-height w) 140)))

(defmethod fp:drawer-title ((w bar-widget))
  (bar-widget-label w))

(define-presentation-type bar-widget (presentation-object) "Live bar widget.")
(defmethod present-object ((w bar-widget)) (values 'bar-widget (bar-widget-label w)))
(defmethod minimum-width (widget) (declare (ignore widget)) 0)
(defmethod bar-widget-preferred-width ((w bar-widget) context)
  (declare (ignore context)) (preferred-width w))
(defmethod bar-widget-render ((widget bar-widget) canvas x y w h theme context)
  (if (painter widget) (funcall (painter widget) widget canvas x y w h theme context)
      (canvas-draw-text canvas (bar-widget-label widget) (+ x 4) (+ y 2) (theme-chrome-accent-fg theme) :font :ui)))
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
  "Register bar widget WIDGET in the shared bar-widget registry and notify live bars."
  (let ((id (bar-widget-id widget))
        (zones (bar-widget-zones widget)))
    (check-type id keyword)
    (check-type zones (member :both :front-panel :top-strip))
    (setf (gethash id *registry*) widget))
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
(defmethod bar-widget-poll ((w fp:panel-instrument) now context)
  (declare (ignore context))
  (let ((poll (fp::%instrument-poll-fn w)))
    (when poll (funcall poll now))))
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
  "Look up a registered bar widget or legacy bar item by keyword ID."
  (or (gethash id *registry*) (fp::bar-item (or (cdr (assoc id *legacy-aliases*)) id))))

(defun widget-allowed-in-zone-p (widget zone)
  "Return true when WIDGET may be mounted on bar ZONE (:front-panel or :top-strip) with 0 B allocation."
  (let ((z (bar-widget-zones widget)))
    (or (eq z :both) (eq z zone))))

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
  #(:status-brand :status-activities :status-layout :status-probe :weather :legacy-items :status-telemetry :status-segments)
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
  (declare (ignore w context))
  (let ((litho-p (litho-theme-p theme)))
    (canvas-draw-text canvas (provider-text widget) (+ x 4)
                      (if litho-p (+ y (max 1 (floor (- h 11) 2))) (+ y 2))
                      (if litho-p
                          (theme-chrome-muted-fg theme)
                          (bevel-ramp-fg (theme-chrome-ramp theme)))
                      :font :mono-small)))

(defvar *front-items* nil)
(defvar *top-items* nil)
(defvar *resolved-revision* -1)
(defun resolve-items (zone specs)
  (let ((hidden (loop for spec across (coerce specs 'vector) when (hidden-spec-p spec) collect (svref spec 1)))
        items)
    (labels ((add (w)
               (when (and w (not (member (bar-widget-id w) hidden :test #'equal))
                          (widget-allowed-in-zone-p w zone))
                 (pushnew w items)))
             (resolve (spec)
               (let ((found (unless (eq spec :legacy-items) (find-bar-widget spec))))
                 (cond ((eq spec :legacy-items)
                        (dolist (item (fp:list-bar-items :bar zone :enabled-only t))
                          (add (find-bar-widget (bar-widget-id item)))))
                       (found
                        (when (or (not (typep found 'fp:bar-item)) (fp:bar-item-enabled-p found))
                          (add found)))
                       ((and (eq zone :top-strip) (or (stringp spec) (and (symbolp spec) (fboundp spec))))
                        (add (make-instance 'string-widget :id spec :label (string spec) :zones :top-strip
                                            :text (if (stringp spec) spec "") :provider (unless (stringp spec) spec))))))))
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
          (unless (widget-allowed-in-zone-p w bar) (error "Invalid zone ~S" bar))
          (when (and (typep w 'fp:bar-item) (not (fp:bar-item-enabled-p w)))
            (fp:set-bar-item-enabled (fp:instrument-name w) t))
          (save-order bar (append ids (list widget-id)))))))
(defvar *zone* :front-panel)

(defun rim (canvas x y w h theme &optional raised)
  (if (litho-theme-p theme)
      (cond
        ((and raised (eq *zone* :front-panel))
         (canvas-fill-rect canvas x y w h (theme-surface-2 theme))
         (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme)))
        ((eq *zone* :top-strip)
         (canvas-fill-rect canvas x y w h (theme-surface-0 theme)))
        (t
         (canvas-fill-rect canvas x y w h (theme-chrome-base theme))))
      (let ((r (theme-chrome-ramp theme)))
        (generix.ui:paint-bevel canvas x y w h (if raised (bevel-ramp-base r) (theme-well-base theme))
                                (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p (not raised)))))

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
  (let ((litho-p (litho-theme-p theme)))
    (rim canvas x y w h theme t)
    (canvas-draw-text canvas (bar-widget-label widget) (+ x 5)
                      (+ y (max 1 (floor (- h (if litho-p 13 14)) 2)))
                      (bevel-ramp-fg (theme-chrome-ramp theme)) :font :mono-bold)))
(defun paint-menu-medallion (widget canvas x y w h theme context)
  (let ((cx (+ x (floor w 2))) (cy (+ y (floor h 2))))
    (if (litho-theme-p theme)
        ;; Crisp solid-ink brand block under Chroma Lithograph
        (let* ((light-p (theme-chrome-light-p theme))
               (block-bg (if light-p (theme-active-base theme) (theme-surface-2 theme)))
               (glyph-fg (if light-p
                             (bevel-ramp-fg (theme-active-ramp theme))
                             (bevel-ramp-fg (theme-chrome-ramp theme))))
               (led-y (+ y h -7))
               (gw (measure-text "λ" :font :mono-bold)))
          (canvas-fill-rect canvas x y w h block-bg)
          (canvas-stroke-rect canvas x y w h 1 (theme-hairline theme))
          (unless light-p
            (canvas-fill-rect canvas (+ x 1) (+ y 1) (max 0 (- w 2)) 2 (theme-signal-accent theme)))
          (canvas-draw-text canvas "λ" (- cx (floor gw 2))
                            (+ y (max 3 (floor (- (max 12 (- h 10)) 13) 2)))
                            glyph-fg :font :mono-bold)
          (canvas-fill-rect canvas (- cx 6) (- led-y 1) 12 5 #x0C0D0BFF)
          (canvas-fill-rect canvas (- cx 5) led-y 10 3
                            (ecase (fp::update-lambda-led context)
                              (:blocked #xF25567FF) (:working #xF5B942FF)
                              (:eval #xFFD180FF) (:idle #x52D17AFF))))
        (progn
          (rim canvas x y w h theme t)
          (unless (generix.ui:draw-icon canvas :lambda (- cx 12) (- cy 16) 24)
            (canvas-draw-text canvas (bar-widget-label widget) (+ x 4) (- cy 12)
                              (theme-chrome-accent-fg theme) :font :mono-bold))
          (canvas-fill-rect canvas (- cx 5) (+ cy 10) 10 6 #x161B20FF)
          (canvas-fill-rect canvas (- cx 4) (+ cy 11) 8 4
                            (ecase (fp::update-lambda-led context)
                              (:blocked #xF25567FF) (:working #xF5B942FF)
                              (:eval #xFFD180FF) (:idle #x52D17AFF)))))))

(define-bar-widget :menu-button :label "[λ]" :zones :front-panel :width 36 :render #'paint-menu-medallion :click #'menu-click)
(define-bar-widget :apps-drawer :label "Apps" :zones :front-panel :width 46 :render #'tile
  :click (lambda (w x y button ctx)
           (declare (ignore x y))
           (when (= button 272)
             (let ((box (box-for w ctx)))
               (fp:front-panel-toggle-drawer ctx :tools (if box (presentation-box-x box) 0))) t)))

(defclass compound-bay (bar-widget) ())
(defclass activities-bay (compound-bay) ())
(defmethod bar-widget-preferred-width ((w activities-bay) context)
  (declare (ignore w context))
  (if (litho-theme-p (active-theme)) 248 176))
(defmethod minimum-width ((w activities-bay))
  (declare (ignore w))
  (if (litho-theme-p (active-theme)) 180 116))
(define-bar-widget :workbench :class 'compound-bay :zones :front-panel :width 98 :min-width 58
  :render (lambda (widget c x y w h theme ctx)
            (declare (ignore widget)) (fp::paint-workbench-bay c ctx x w (+ h 10) theme y)))
(define-bar-widget :activities :class 'activities-bay :zones :front-panel :width 176 :min-width 116
  :render (lambda (widget c x y w h theme ctx)
            (declare (ignore widget)) (fp::paint-activities-bay c ctx x w (+ h 10) theme y)))

(defclass clock-widget (bar-widget)
  ((hour24 :initform t :accessor hour24) (seconds :initform nil :accessor show-seconds)
   (stamp :initform -1 :accessor clock-stamp) (time :initform "--:--" :accessor clock-text)
   (date :initform "" :accessor clock-date)))
(defun update-clock (w universal-time)
  (multiple-value-bind (time-str date-str)
      (fp::format-clock-strings universal-time :hour24 (hour24 w) :show-seconds (show-seconds w))
    (setf (clock-text w) time-str
          (clock-date w) date-str)))
(defmethod bar-widget-poll ((w clock-widget) now ctx)
  (declare (ignore now ctx))
  (let* ((ut (get-universal-time)) (stamp (if (show-seconds w) ut (floor ut 60))))
    (unless (= stamp (clock-stamp w)) (setf (clock-stamp w) stamp) (update-clock w ut) t)))
(defmethod initialize-instance :after ((widget clock-widget) &key)
  (bar-widget-poll widget 0 nil))
(defmethod bar-widget-render ((widget clock-widget) c x y w h theme ctx)
  (declare (ignore ctx))
  (if (litho-theme-p theme)
      (let* ((tstr (clock-text widget))
             (tw (measure-text tstr :font :mono-bold))
             (fg (bevel-ramp-fg (theme-chrome-ramp theme))))
        (rim c x y w h theme)
        (if (>= h 30)
            (progn
              (canvas-draw-text c tstr (+ x (max 3 (floor (- w tw) 2)))
                                (+ y (if (> h 42) 8 3)) fg :font :mono-bold)
              (let* ((dstr (clock-date widget))
                     (dw (measure-text dstr :font :ui-small)))
                (canvas-draw-text c dstr (+ x (max 3 (floor (- w dw) 2)))
                                  (+ y (if (> h 42) 28 19))
                                  (theme-chrome-muted-fg theme) :font :ui-small)))
            (canvas-draw-text c tstr (+ x (max 3 (floor (- w tw) 2)))
                              (+ y (max 1 (floor (- h 13) 2))) fg :font :mono-bold)))
      (fp::render-clock-face c x y w h theme (clock-text widget)
                             :subtitle (when (> h 34) (clock-date widget))
                             :sunken-well-p t)))
(defmethod bar-widget-handle-click ((widget clock-widget) x y button ctx)
  (declare (ignore x y))
  (case button
    (272 (when (fp::invoke-clock-action (and ctx (fp::widget-engine ctx)) ctx :require-session-p t)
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
  (let* ((litho-p (litho-theme-p theme))
         (icon-fg (if litho-p (bevel-ramp-fg (theme-chrome-ramp theme)) (theme-syn-num theme)))
         (text-fg (if litho-p (bevel-ramp-fg (theme-chrome-ramp theme)) (theme-well-fg theme)))
         (pct (brightness-percent widget))
         (content-h (if (and litho-p pct) (max 14 (- h 7)) h))
         (iy (if litho-p (+ y (max 1 (floor (- content-h 16) 2))) (+ y 3)))
         (ty (if litho-p (+ y (max 1 (floor (- content-h 12) 2))) (+ y 3))))
    (unless (generix.ui:draw-icon c :sun (+ x 4) iy 16)
      (canvas-draw-text c "☀" (+ x 4) ty icon-fg :font :mono-small))
    (canvas-draw-text c (brightness-text widget) (+ x 22) ty text-fg :font :mono-small)
    (when pct
      (let ((bw (max 0 (- w 6))))
        (when litho-p
          (canvas-fill-rect c (+ x 3) (+ y h -5) bw 2 (theme-rule-muted theme)))
        (canvas-fill-rect c (+ x 3) (+ y h -5) (floor (* bw pct) 100)
                          2 (if litho-p (theme-signal-accent theme) (theme-syn-num theme)))))))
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
  (let* ((litho-p (litho-theme-p theme))
         (val-fg (if litho-p (bevel-ramp-fg (theme-chrome-ramp theme)) (theme-well-fg theme)))
         (pad (if litho-p 2 3))
         (mets (metrics widget)))
    (cond
      ((and litho-p (>= h 28) (<= h 42))
       ;; Slim Litho Plinth (h ~ 34..35): clean 2-row 2x2 metrics + top 2 processes, zero overlap
       (let ((r1 (+ y 3))
             (r2 (+ y 18))
             (col2 (+ x pad 56)))
         (canvas-draw-text c "CPU" (+ x pad) r1 (theme-chrome-ok-fg theme) :font :ui-small)
         (canvas-draw-text c (aref mets 0) (+ x pad 24) r1 val-fg :font :ui-small)
         (canvas-draw-text c "MEM" col2 r1 (theme-chrome-warn-fg theme) :font :ui-small)
         (canvas-draw-text c (aref mets 2) (+ col2 26) r1 val-fg :font :ui-small)
         (canvas-draw-text c "GPU" (+ x pad) r2 (theme-chrome-accent-fg theme) :font :ui-small)
         (canvas-draw-text c (aref mets 1) (+ x pad 24) r2 val-fg :font :ui-small)
         (canvas-draw-text c "DSK" col2 r2 (theme-chrome-err-fg theme) :font :ui-small)
         (canvas-draw-text c (aref mets 3) (+ col2 26) r2 val-fg :font :ui-small)
         (when (>= w 140)
           (let ((div-x (+ x 114))
                 (px (+ x 119))
                 (pw (max 0 (- w 121))))
             (canvas-fill-rect c div-x (+ y 4) 1 (max 4 (- h 8)) (theme-rule-muted theme))
             (with-canvas-clip (c px y pw h)
               (let ((rows (host-rows widget)))
                 (when (first rows)
                   (canvas-draw-text c (first rows) px r1 val-fg :font :ui-small))
                 (when (second rows)
                   (canvas-draw-text c (second rows) px r2 (theme-chrome-muted-fg theme) :font :ui-small))))))))
      (t
       (let* ((wide (> h 35)) (pitch (if wide 15 0))
              (base-y (if (and litho-p (not wide)) (+ y (max 1 (floor (- h 11) 2))) (+ y 1)))
              (bar-width (max 6 (min 30 (floor w 12)))))
         (loop for tag across #("CPU" "GPU" "MEM" "DSK") for i from 0
               for key in '(:cpu :gpu :ram :disk) for n = (getf (snapshot widget) key)
               for xx = (+ x pad (if wide 0 (floor (* i w) 4))) for yy = (+ base-y (* pitch i))
               for ink = (if litho-p
                             (case i (0 (theme-chrome-ok-fg theme)) (1 (theme-chrome-accent-fg theme))
                                     (2 (theme-chrome-warn-fg theme)) (3 (theme-chrome-err-fg theme)))
                             (case i (0 (theme-ok-fg theme)) (1 (theme-syn-kw theme))
                                     (2 (theme-syn-num theme)) (3 (theme-warn-fg theme))))
               do (canvas-draw-text c tag xx yy ink :font :ui-small)
                  (canvas-draw-text c (aref mets i) (+ xx 25) yy val-fg :font :ui-small)
                  (when (and wide n)
                    (when litho-p
                      (canvas-fill-rect c (+ xx 56) (+ yy 6) bar-width 3 (theme-rule-muted theme)))
                    (canvas-fill-rect c (+ xx 56) (+ yy 6) (floor (* bar-width (min 100 (max 0 n))) 100) 3 ink)))
         (when wide
           (loop for row in (host-rows widget) for yy from (+ y 3) by 17
                 do (canvas-draw-text c row (+ x bar-width (if litho-p 62 64)) yy val-fg :font :mono-small))))))))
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

;;; ---------------------------------------------------------------------------
;;; Now Playing Mini-Transport Bar Widget (:now-playing)
;;; Decoupled via *NOW-PLAYING-PROVIDER*, *NOW-PLAYING-OPEN-FN*, and
;;; DISPATCH-MEDIA-COMMAND so LispAmp or any future deck plugs straight in.
;;; ---------------------------------------------------------------------------

(defvar *now-playing-widget* nil
  "Cached reference to the registered :now-playing widget for 0 B activity checks.")

(defun now-playing-active-p ()
  "Return true when :now-playing is currently tracking active playback (0 B GC)."
  (let ((w *now-playing-widget*))
    (and w (now-playing-playing-p w))))

(defclass now-playing-widget (bar-widget)
  ((deadline          :initform -1 :type fixnum :accessor np-deadline)
   (scroll-deadline   :initform -1 :type fixnum :accessor np-scroll-deadline)
   (scroll-offset     :initform 0  :type fixnum :accessor np-scroll-offset)
   (has-media-p       :initform nil :accessor np-has-media-p)
   (playing-p         :initform nil :accessor now-playing-playing-p)
   (raw-title         :initform ""  :accessor now-playing-title)
   (raw-artist        :initform ""  :accessor now-playing-artist)
   (track             :initform nil :accessor now-playing-track)
   (title-display     :initform "No media | Click deck" :accessor np-title-display)
   (artist-display    :initform "Click deck to open"    :accessor np-artist-display)
   (compact-display   :initform "No media"              :accessor np-compact-display)
   (raw-levels        :initform (make-array 6 :element-type 'single-float :initial-element 0.0f0) :reader np-raw-levels)
   (level-steps       :initform (make-array 6 :element-type 'fixnum :initial-element 0) :reader np-level-steps)
   (peak-steps        :initform (make-array 6 :element-type 'fixnum :initial-element 0) :reader np-peak-steps)
   (progress-permille :initform -1  :type fixnum :accessor np-progress-permille)
   (last-w            :initform 248 :type fixnum :accessor np-last-w)
   (last-h            :initform 60  :type fixnum :accessor np-last-h)
   (tall-w            :initform 0   :type fixnum :accessor np-tall-w)
   (compact-w         :initform 0   :type fixnum :accessor np-compact-w)
   (cached-tall-w     :initform -1  :type fixnum :accessor np-cached-tall-w)
   (cached-compact-w  :initform -1  :type fixnum :accessor np-cached-compact-w)
   (max-title-chars   :initform 24  :type fixnum :accessor np-max-title-chars)
   (max-compact-chars :initform 22  :type fixnum :accessor np-max-compact-chars)
   (compact-len       :initform 0   :type fixnum :accessor np-compact-len))
  (:documentation "Front Panel / Top Strip sunken-LCD mini-transport widget with 6-bar LED meter and bitmap keys."))

;;; 9x9 pixel-art 1-bit transport & deck glyphs (MSB at bit 8 = leftmost pixel).
;;; Rendered as horizontal runs via CANVAS-FILL-RECT with 0 B heap allocation.
(defparameter *np-bitmap-prev*
  (make-array 9 :element-type '(unsigned-byte 16)
              :initial-contents '(#x182 #x186 #x18e #x19e #x1be #x19e #x18e #x186 #x182)))
(defparameter *np-bitmap-next*
  (make-array 9 :element-type '(unsigned-byte 16)
              :initial-contents '(#x083 #x0c3 #x0e3 #x0f3 #x0fb #x0f3 #x0e3 #x0c3 #x083)))
(defparameter *np-bitmap-play*
  (make-array 9 :element-type '(unsigned-byte 16)
              :initial-contents '(#x040 #x060 #x078 #x07c #x07e #x07c #x078 #x060 #x040)))
(defparameter *np-bitmap-pause*
  (make-array 9 :element-type '(unsigned-byte 16)
              :initial-contents '(#x0c6 #x0c6 #x0c6 #x0c6 #x0c6 #x0c6 #x0c6 #x0c6 #x0c6)))
(defparameter *np-bitmap-note*
  (make-array 9 :element-type '(unsigned-byte 16)
              :initial-contents '(#x03f #x03f #x021 #x021 #x021 #x027 #x0ef #x1ef #x0c6)))

(defun %np-paint-glyph (c rows x y ink)
  "Blit a 9x9 1-bit pixel glyph at (X, Y) in logical pixels with 0 B allocation."
  (declare (type (simple-array (unsigned-byte 16) (9)) rows)
           (type fixnum x y)
           (type (unsigned-byte 32) ink)
           (optimize (speed 3) (safety 1)))
  (dotimes (i 9)
    (let ((word (aref rows i))
          (start 0))
      (declare (type (unsigned-byte 16) word)
               (type fixnum start))
      (dotimes (j 10)
        (unless (and (< j 9) (logbitp (the (integer 0 8) (- 8 j)) word))
          (when (< start j)
            (canvas-fill-rect c (the fixnum (+ x start)) (the fixnum (+ y i))
                              (the fixnum (- j start)) 1 ink))
          (setf start (the fixnum (1+ j))))))))

(defmethod initialize-instance :after ((w now-playing-widget) &key)
  (setf *now-playing-widget* w))

(define-presentation-type now-playing-widget (bar-widget)
  "Live Front Panel media mini-transport bar widget.")

(defmethod present-object ((w now-playing-widget))
  (values 'now-playing-widget
          (if (np-has-media-p w)
              (format nil "Now Playing: ~A — ~A [~A]"
                      (now-playing-title w) (now-playing-artist w)
                      (if (now-playing-playing-p w) "PLAYING" "PAUSED"))
              "Now Playing: Idle")))

(defun %np-button-bounds (w h action)
  "Return widget-local (VALUES X Y BW BH) for ACTION (:prev :play-pause :next :deck) with 0 B consing."
  (declare (type fixnum w h))
  (if (>= h 44)
      (let* ((bh 19)
             (by (- h 24))
             (prev-w 24) (play-w 28) (next-w 24) (gap 3)
             (next-x (- w 5 next-w))
             (play-x (- next-x gap play-w))
             (prev-x (- play-x gap prev-w)))
        (ecase action
          (:prev       (values prev-x by prev-w bh))
          (:play-pause (values play-x by play-w bh))
          (:next       (values next-x by next-w bh))
          (:deck       (values 4 4 (max 24 (- w 8)) (max 16 (- by 6))))))
      (let* ((bh (min 18 (max 14 (- h 2))))
             (by (floor (- h bh) 2))
             (prev-w 19) (play-w 21) (next-w 19) (gap 2)
             (next-x (- w 3 next-w))
             (play-x (- next-x gap play-w))
             (prev-x (- play-x gap prev-w)))
        (ecase action
          (:prev       (values prev-x by prev-w bh))
          (:play-pause (values play-x by play-w bh))
          (:next       (values next-x by next-w bh))
          (:deck       (values 3 1 (max 20 (- prev-x 6)) (max 12 (- h 2))))))))

(defun now-playing-button-rect (widget action)
  "Return widget-local (VALUES X Y W H) of transport hit zone ACTION on WIDGET."
  (%np-button-bounds (np-last-w widget) (np-last-h widget) action))

(defun %np-point-in-button-p (w h lx ly action)
  (multiple-value-bind (bx by bw bh) (%np-button-bounds w h action)
    (and (<= bx lx) (< lx (+ bx bw))
         (<= by ly) (< ly (+ by bh)))))

(defun %np-marquee-slice (text max-chars off)
  "Return a MAX-CHARS window into TEXT scrolled by OFF characters, or truncated at OFF = 0."
  (let ((len (length text)))
    (cond
      ((<= len max-chars) text)
      ((zerop off) (truncate-text text max-chars))
      (t (let* ((sep "   |   ")
                (ring (concatenate 'string text sep text))
                (span (+ len (length sep)))
                (pos (mod off span)))
           (subseq ring pos (min (length ring) (+ pos max-chars))))))))

(defun %np-refresh-strings (w)
  "Pre-compute cached display strings on state or scroll change (never called on steady render/poll)."
  (let* ((tw (if (plusp (np-tall-w w)) (np-tall-w w) 248))
         (cw (if (plusp (np-compact-w w)) (np-compact-w w) 248))
         ;; Tall: 38px left meter + 14px pixel note + 6px pad = 58px chrome
         (max-t (max 10 (floor (max 48 (- tw 60)) 7)))
         (max-a (max 12 (floor (max 48 (- tw 46)) 6)))
         ;; Compact: 28px meter + 14px note + 68px 3 bitmap buttons = 110px chrome
         (max-c (max 8 (floor (max 32 (- cw 110)) 6))))
    (setf (np-cached-tall-w w) (np-tall-w w)
          (np-cached-compact-w w) (np-compact-w w)
          (np-max-title-chars w) max-t
          (np-max-compact-chars w) max-c)
    (if (not (np-has-media-p w))
        (setf (np-compact-len w) 0
              (np-title-display w) "No media"
              (np-artist-display w) "Click to open deck"
              (np-compact-display w) (truncate-text "No media" max-c))
        (let* ((title (now-playing-title w))
               (artist (now-playing-artist w))
               (compact-src (if (plusp (length artist))
                                (concatenate 'string title " / " artist)
                                title))
               (off (np-scroll-offset w))
               (shown-title (%np-marquee-slice title max-t off))
               (shown-compact (%np-marquee-slice compact-src max-c off)))
          (setf (np-compact-len w) (length compact-src)
                (np-title-display w) shown-title
                (np-artist-display w) (if (plusp (length artist))
                                          (truncate-text artist max-a)
                                          "Unknown Artist")
                (np-compact-display w) shown-compact)))))

(defun %np-reset-idle (w)
  (let ((raw (np-raw-levels w))
        (steps (np-level-steps w))
        (peaks (np-peak-steps w)))
    (declare (type (simple-array single-float (6)) raw)
             (type (simple-array fixnum (6)) steps peaks))
    (dotimes (i 6)
      (setf (aref raw i) 0.0f0
            (aref steps i) 0
            (aref peaks i) 0)))
  (setf (np-has-media-p w) nil
        (now-playing-playing-p w) nil
        (now-playing-title w) ""
        (now-playing-artist w) ""
        (now-playing-track w) nil
        (np-progress-permille w) -1
        (np-scroll-offset w) 0)
  (%np-refresh-strings w)
  t)

(defun %update-np-levels (raw steps peaks levels playing-p)
  "Update 6-bar equalizer steps and peak-hold caps with 0 B allocation."
  (declare (type (simple-array single-float (6)) raw)
           (type (simple-array fixnum (6)) steps peaks)
           (optimize (speed 3) (safety 1)))
  (let ((changed nil))
    (flet ((apply-level (i v)
             (declare (type (integer 0 5) i) (type single-float v))
             (let ((step (max 0 (min 16 (the fixnum (round (* 16.0f0 (max 0.0f0 (min 1.0f0 v)))))))))
               (unless (= v (aref raw i))
                 (setf (aref raw i) v))
               (unless (= step (aref steps i))
                 (setf (aref steps i) step changed t))
               (let ((pk (aref peaks i)))
                 (cond ((>= step pk)
                        (unless (= step pk) (setf (aref peaks i) step changed t)))
                       ((plusp pk)
                        (setf (aref peaks i) (the fixnum (max step (1- pk))) changed t)))))))
      (cond
        ((or (not playing-p) (null levels))
         (dotimes (i 6)
           (unless (and (zerop (aref steps i)) (zerop (aref peaks i)))
             (setf (aref raw i) 0.0f0
                   (aref steps i) 0
                   (aref peaks i) 0
                   changed t))))
        ((typep levels '(simple-array single-float (*)))
         (let ((len (length levels)))
           (declare (type fixnum len))
           (dotimes (i 6)
             (apply-level i (if (< i len) (aref levels i) 0.0f0)))))
        ((typep levels 'simple-vector)
         (let ((len (length levels)))
           (declare (type fixnum len))
           (dotimes (i 6)
             (let* ((elem (if (< i len) (svref levels i) 0.0f0))
                    (v (cond ((typep elem 'single-float) elem)
                             ((realp elem) (float elem 1.0f0))
                             (t 0.0f0))))
               (apply-level i v)))))
        ((vectorp levels)
         (let ((len (length levels)))
           (declare (type fixnum len))
           (dotimes (i 6)
             (let* ((elem (if (< i len) (aref levels i) 0.0f0))
                    (v (cond ((typep elem 'single-float) elem)
                             ((realp elem) (float elem 1.0f0))
                             (t 0.0f0))))
               (apply-level i v)))))))
    changed))

(defmethod bar-widget-poll ((w now-playing-widget) now ctx)
  "Throttled zero-allocation poll when nothing changed or no track is playing."
  (declare (ignore ctx))
  (when (< now (np-deadline w))
    (return-from bar-widget-poll nil))
  (setf (np-deadline w) (+ now (if (now-playing-playing-p w) 120 500)))
  (let ((prov *now-playing-provider*))
    (unless (or (functionp prov) (and (symbolp prov) prov (fboundp prov)))
      (return-from bar-widget-poll (when (np-has-media-p w) (%np-reset-idle w))))
    (let ((info (funcall prov)))
      (when (null info)
        (return-from bar-widget-poll (when (np-has-media-p w) (%np-reset-idle w))))
      (let* ((title (let ((v (getf info :title))) (if (stringp v) v "")))
             (artist (let ((v (getf info :artist))) (if (stringp v) v "")))
             (playing-p (not (null (getf info :playing-p))))
             (track (getf info :track))
             (levels (getf info :levels))
             (pos-sec (getf info :position))
             (dur-sec (getf info :duration))
             (progress (if (and (realp pos-sec) (realp dur-sec) (plusp dur-sec))
                           (max 0 (min 1000 (round (* 1000.0f0 (float pos-sec 1.0f0))
                                                   (float dur-sec 1.0f0))))
                           -1))
             (raw (np-raw-levels w))
             (steps (np-level-steps w))
             (peaks (np-peak-steps w))
             (changed nil)
             (text-changed nil))
        (let ((was-playing (now-playing-playing-p w)))
          (unless (np-has-media-p w)
            (setf (np-has-media-p w) t changed t text-changed t))
          (unless (eq playing-p was-playing)
            (setf (now-playing-playing-p w) playing-p changed t)
            (when (and playing-p (zerop (np-scroll-offset w)))
              (setf (np-scroll-deadline w) (+ now 700))))
          (unless (and (stringp (now-playing-title w)) (string= title (now-playing-title w)))
            (setf (now-playing-title w) (copy-seq title)
                  (np-scroll-offset w) 0
                  (np-scroll-deadline w) (+ now 700)
                  changed t text-changed t))
          (unless (and (stringp (now-playing-artist w)) (string= artist (now-playing-artist w)))
            (setf (now-playing-artist w) (copy-seq artist)
                  (np-scroll-offset w) 0
                  (np-scroll-deadline w) (+ now 700)
                  changed t text-changed t))
          (unless (= progress (np-progress-permille w))
            (setf (np-progress-permille w) progress changed t))
          (when (or (/= (np-tall-w w) (np-cached-tall-w w))
                    (/= (np-compact-w w) (np-cached-compact-w w)))
            (setf changed t text-changed t))
          (unless (eq track (now-playing-track w))
            (setf (now-playing-track w) track changed t))
          ;; Update 6-bar equalizer steps & peak caps with 0 B allocation when unchanged
          (when (%update-np-levels raw steps peaks levels playing-p)
            (setf changed t))
          (let* ((in-top-p (or (< (np-last-h w) 44) (not (null (member w *top-items* :test #'eq)))))
                 (in-front-p (or (>= (np-last-h w) 44) (not (null (member w *front-items* :test #'eq)))))
                 (needs-scroll-p
                   (or (and in-top-p (> (np-compact-len w) (np-max-compact-chars w)))
                       (and in-front-p (> (length (now-playing-title w)) (np-max-title-chars w))))))
            (cond
              (text-changed
               (%np-refresh-strings w))
              ((and playing-p needs-scroll-p (>= now (np-scroll-deadline w)))
               (setf (np-scroll-offset w) (1+ (np-scroll-offset w))
                     (np-scroll-deadline w) (+ now 300)
                     changed t)
               (%np-refresh-strings w)))))
        changed))))

(defmethod bar-widget-render ((widget now-playing-widget) c x y w h theme ctx)
  "Render dark sunken Motif LCD deck (or crisp Litho instrument bay) with 6-bar LED meter,
peak caps, pixel music glyph, progress hairline, and bitmapped transport keys. Allocates 0 B."
  (declare (ignore ctx))
  (setf (np-last-w widget) w (np-last-h widget) h)
  (if (>= h 44)
      (setf (np-tall-w widget) (max (np-tall-w widget) w))
      (setf (np-compact-w widget) (max (np-compact-w widget) w)))
  (let* ((cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (well (theme-well-base theme))
         (litho-p (litho-theme-p theme))
         (light-p (theme-chrome-light-p theme))
         (tall-p (>= h 44))
         (strip-p (or (eq *zone* :top-strip) (< h 28)))
         (has-media-p (np-has-media-p widget))
         (playing-p (now-playing-playing-p widget))
         (progress (np-progress-permille widget))
         (steps (np-level-steps widget))
         (peaks (np-peak-steps widget))
         (accent (if litho-p (theme-signal-accent theme) (theme-ok-fg theme)))
         (note-ink (cond (playing-p (if litho-p (theme-chrome-ok-fg theme) (theme-ok-fg theme)))
                         (has-media-p (if litho-p (theme-chrome-warn-fg theme) (theme-warn-fg theme)))
                         (t (if litho-p (theme-chrome-muted-fg theme) (theme-muted-fg theme))))))
    (declare (type (simple-array fixnum (6)) steps peaks)
             (type fixnum x y w h progress))
    ;; Outer frame: Litho instrument bay vs sunken Motif LCD rim
    (if litho-p
        (cond
          (tall-p
           (canvas-fill-rect c x y w h (theme-surface-2 theme))
           (canvas-stroke-rect c x y w h 1 (theme-rule-muted theme)))
          (strip-p
           (canvas-fill-rect c x y w h (theme-surface-2 theme))
           (canvas-stroke-rect c x y w h 1 (theme-rule-muted theme)))
          (t
           (canvas-fill-rect c x y w h (theme-chrome-base theme))))
        (generix.ui:paint-bevel c x y w h well (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 1 :sunken-p t))
    ;; Left micro 6-bar segmented LED equalizer meter with peak-hold caps
    (let* ((mx (+ x (if tall-p 5 3)))
           (mh (min (if tall-p 50 16) (max 10 (- h (if tall-p 10 4)))))
           (my (+ y (floor (- h mh) 2)))
           (mw (if tall-p 29 23))
           (bar-w (if tall-p 3 2))
           (bar-gap 1)
           (inner-h (max 4 (- mh 4)))
           (base-y (+ my mh -2))
           (green-cap (floor (* inner-h 60) 100))
           (amber-cap (floor (* inner-h 85) 100))
           (bay-bg (theme-gutter-bg theme)))
      (canvas-fill-rect c mx my mw mh bay-bg)
      (canvas-stroke-rect c mx my mw mh 1 (if litho-p (theme-rule-muted theme) (bevel-ramp-lo cr)))
      (dotimes (i 6)
        (let ((bx (+ mx 2 (* i (+ bar-w bar-gap)))))
          (if playing-p
              (let* ((st (aref steps i))
                     (pk (aref peaks i))
                     (fh (if (plusp st) (max 2 (floor (* inner-h st) 16)) 2))
                     (g-h (min fh green-cap))
                     (a-h (max 0 (- (min fh amber-cap) green-cap)))
                     (p-h (max 0 (- fh amber-cap))))
                (when (plusp g-h)
                  (canvas-fill-rect c bx (- base-y g-h) bar-w g-h
                                    (if (plusp st) (theme-ok-fg theme) (theme-well-dim-bg theme))))
                (when (plusp a-h)
                  (canvas-fill-rect c bx (- base-y green-cap a-h) bar-w a-h (theme-warn-fg theme)))
                (when (plusp p-h)
                  (canvas-fill-rect c bx (- base-y amber-cap p-h) bar-w p-h (theme-err-fg theme)))
                ;; Subtle 1px horizontal LED segmentation scanlines
                (loop for sy fixnum from (- base-y 3) downto (+ my 2) by 3 do
                  (canvas-fill-rect c bx sy bar-w 1 bay-bg))
                ;; Bright 1px peak-hold cap
                (when (plusp pk)
                  (let ((ph (max 2 (floor (* inner-h pk) 16))))
                    (canvas-fill-rect c bx (- base-y ph) bar-w 1
                                      (cond ((> ph amber-cap) (theme-err-fg theme))
                                            ((> ph green-cap) (theme-warn-fg theme))
                                            (t (theme-ok-fg theme)))))))
              ;; Dim flat baseline when paused or idle
              (canvas-fill-rect c bx (- base-y 2) bar-w 2 (theme-well-dim-bg theme))))))
    ;; Track display (pixel note icon + clipped title/artist + micro progress rail)
    (multiple-value-bind (prev-lx prev-ly prev-lw prev-lh) (%np-button-bounds w h :prev)
      (declare (ignore prev-ly prev-lw prev-lh))
      (if tall-p
          (let* ((tx (+ x 39))
                 (text-w (max 16 (- (+ x w) tx 6))))
            (%np-paint-glyph c *np-bitmap-note* tx (+ y 7) note-ink)
            (generix.ui:with-widget-clip (c (+ tx 12) y (max 0 (- text-w 12)) (- h 24))
              (canvas-draw-text c (np-title-display widget) (+ tx 12) (+ y 5)
                                (if litho-p
                                    (if has-media-p (bevel-ramp-fg cr) (theme-chrome-muted-fg theme))
                                    (if has-media-p (theme-syn-kw theme) (theme-muted-fg theme)))
                                :font :mono-bold))
            (generix.ui:with-widget-clip (c tx y text-w (- h 24))
              (canvas-draw-text c (np-artist-display widget) tx (+ y 20)
                                (if litho-p
                                    (theme-chrome-muted-fg theme)
                                    (if has-media-p (theme-well-fg theme) (theme-muted-fg theme)))
                                :font :ui-small))
            ;; Micro progress rail between artist and transport row
            (when (and has-media-p (>= text-w 24))
              (let ((ry (+ y h -28)))
                (canvas-fill-rect c tx ry text-w 2 (theme-gutter-bg theme))
                (when (plusp progress)
                  (canvas-fill-rect c tx ry (max 2 (floor (* text-w progress) 1000)) 2 accent))))
            (when (>= w 168)
              ;; Status LED + mode tag
              (canvas-fill-rect c tx (+ y h -15) 4 4 note-ink)
              (canvas-draw-text c (cond (playing-p "PLAY") (has-media-p "PAUS") (t "IDLE"))
                                (+ tx 7) (+ y h -19) note-ink :font :mono-small)))
          ;; Compact Top Strip readout
          (let* ((nx (+ x 29))
                 (ny (+ y (floor (- h 9) 2)))
                 (tx (+ nx 12))
                 (rail-w (max 0 (- (+ x prev-lx) tx 4))))
            (%np-paint-glyph c *np-bitmap-note* nx ny note-ink)
            (when (plusp rail-w)
              (generix.ui:with-widget-clip (c tx y rail-w h)
                (canvas-draw-text c (np-compact-display widget) tx (+ y (max 1 (floor (- h 12) 2)))
                                  (if litho-p
                                      (if has-media-p (bevel-ramp-fg cr) (theme-chrome-muted-fg theme))
                                      (if has-media-p (theme-syn-kw theme) (theme-muted-fg theme)))
                                  :font :mono-small))
              ;; Micro 1px playback progress hairline along bottom edge of readout
              (when (and has-media-p (>= h 16))
                (let ((ry (+ y h -2)))
                  (cond
                    ((>= progress 0)
                     (canvas-fill-rect c tx ry rail-w 1 (theme-gutter-bg theme))
                     (when (plusp progress)
                       (canvas-fill-rect c tx ry (max 2 (floor (* rail-w progress) 1000)) 1 accent)))
                    (playing-p
                     (canvas-fill-rect c tx ry rail-w 1 (theme-well-dim-bg theme))))))))))
    ;; Right-side clickable bitmapped transport keycaps: [|<] [>]/[||] [>|]
    (flet ((draw-btn (action glyph active-p)
             (multiple-value-bind (lx ly bw bh) (%np-button-bounds w h action)
               (let* ((bx (+ x lx)) (by (+ y ly))
                      (r (if active-p ar cr))
                      (fg (if litho-p
                              (cond
                                ((and active-p light-p) (bevel-ramp-fg ar))
                                (active-p (theme-chrome-accent-fg theme))
                                (t (bevel-ramp-fg cr)))
                              (bevel-ramp-fg r)))
                      (gx (+ bx (floor (- bw 9) 2)))
                      (gy (+ by (floor (- bh 9) 2))))
                 (if litho-p
                     (progn
                       (canvas-fill-rect c bx by bw bh
                                         (cond
                                           ((and active-p light-p) (theme-active-base theme))
                                           (active-p (theme-surface-2 theme))
                                           (strip-p (theme-surface-0 theme))
                                           (t (theme-surface-2 theme))))
                       (canvas-stroke-rect c bx by bw bh 1
                                           (if active-p (theme-hairline theme) (theme-rule-muted theme)))
                       (when (and active-p (>= bh 6))
                         (canvas-fill-rect c (+ bx 1) (+ by bh -2) (max 0 (- bw 2)) 2
                                           (theme-signal-accent theme))))
                     (generix.ui:paint-bevel c bx by bw bh
                                             (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                             :bevel 1))
                 (%np-paint-glyph c glyph gx (if (and active-p litho-p) (1- gy) gy) fg)))))
      (draw-btn :prev *np-bitmap-prev* nil)
      (draw-btn :play-pause (if playing-p *np-bitmap-pause* *np-bitmap-play*) playing-p)
      (draw-btn :next *np-bitmap-next* nil))))

(defmethod bar-widget-handle-click ((widget now-playing-widget) lx ly button ctx)
  (let ((w (np-last-w widget))
        (h (np-last-h widget))
        (now (floor (* (get-internal-real-time) 1000) internal-time-units-per-second)))
    (case button
      (272
       (cond
         ((%np-point-in-button-p w h lx ly :prev)
          (dispatch-media-command :prev)
          (setf (np-deadline widget) -1)
          (bar-widget-poll widget now ctx)
          t)
         ((%np-point-in-button-p w h lx ly :play-pause)
          (dispatch-media-command :play-pause)
          (setf (np-deadline widget) -1)
          (bar-widget-poll widget now ctx)
          t)
         ((%np-point-in-button-p w h lx ly :next)
          (dispatch-media-command :next)
          (setf (np-deadline widget) -1)
          (bar-widget-poll widget now ctx)
          t)
         (t
          (let ((fn *now-playing-open-fn*))
            (when (or (functionp fn) (and (symbolp fn) fn (fboundp fn)))
              (let ((generix.session:*active-session*
                      (or (and ctx (fp::panel-session ctx)) generix.session:*active-session*)))
                (funcall fn))
              t)))))
      (274
       (let ((trk (now-playing-track widget))
             (sess (and ctx (fp::panel-session ctx))))
         (when (and trk sess)
           (multiple-value-bind (pt lbl) (present-object trk)
             (generix.session::%presentation-action sess trk (or pt 'presentation-object)
                                                    (or lbl (now-playing-title widget)) :splice))
           t)))
      (otherwise nil))))

(defmethod bar-widget-mouse-doc ((widget now-playing-widget) ctx)
  (declare (ignore widget ctx))
  (values "Now Playing" "Transport / Open Deck" "Splice track" "Super+Right: inspect"))

(define-bar-widget :now-playing
  :class 'now-playing-widget
  :label "Now Playing"
  :width 248
  :min-width 144
  :zones :both)
(define-bar-widget :status-brand :zones :top-strip :width 75 :label "GENERIX" :render #'tile)
(defclass status-activities (compound-bay) ())
(defmethod bar-widget-preferred-width ((widget status-activities) ctx)
  (let ((eng (fp::widget-engine ctx)))
    (if eng (loop for id in (generix.tier1:engine-activities eng)
                  sum (+ 40 (* 7 (length (symbol-name id))))) 180)))
(defmethod bar-widget-render ((widget status-activities) canvas x y w h theme ctx)
  (let* ((eng (fp::widget-engine ctx)) (ids (and eng (generix.tier1:engine-activities eng)))
         (windows (and eng (generix.tier1:engine-list-all-active-surfaces eng)))
         (litho-p (litho-theme-p theme))
         (light-p (theme-chrome-light-p theme))
         (remaining w))
    (loop for (id . tail) on ids do
      (let* ((key id) (n (count id windows :key #'generix.tier1:surface-entry-activity))
             (label (format nil "~S (~D)" id n))
             (width (if tail (min remaining (+ 40 (* 7 (length (symbol-name id))))) remaining))
             (active-p (eq id (generix.tier1:engine-active-activity eng)))
             (r (if active-p (theme-active-ramp theme) (theme-chrome-ramp theme))))
        (when (> width 2)
          (if litho-p
              (progn
                (canvas-fill-rect canvas x y (- width 2) h
                                  (cond
                                    ((and active-p light-p) (theme-active-base theme))
                                    (active-p (theme-surface-2 theme))
                                    (t (theme-surface-0 theme))))
                (when (and active-p (>= h 4))
                  (canvas-fill-rect canvas x (+ y h -2) (- width 2) 2 (theme-signal-accent theme)))
                (canvas-draw-text canvas label (+ x 4) (+ y (max 1 (floor (- h 11) 2)))
                                  (cond
                                    ((and active-p light-p) (bevel-ramp-fg (theme-active-ramp theme)))
                                    (active-p (bevel-ramp-fg (theme-chrome-ramp theme)))
                                    (t (theme-chrome-muted-fg theme)))
                                  :font :mono-small))
              (progn
                (generix.ui:paint-bevel canvas x y (- width 2) h (bevel-ramp-base r)
                                        (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1)
                (canvas-draw-text canvas label (+ x 3) (+ y 2) (bevel-ramp-fg r) :font :mono-small)))
          (funcall fp::*record-box* x y (- width 2) h key 'desktop-activity label
                   (lambda (hud engine) (declare (ignore hud engine))
                     (invoke-command 'switch-activity key))))
        (incf x width) (decf remaining width)))))
(define-bar-widget :status-activities :class 'status-activities :zones :top-strip)

(define-bar-widget :status-layout :zones :top-strip :width 94 :label "Cycle layout"
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget))
            (rim canvas x y w h theme t)
            (let ((eng (fp::widget-engine ctx))
                  (litho-p (litho-theme-p theme)))
              (when eng
                (canvas-draw-text canvas (symbol-name (generix.tier1:engine-output-layout-mode
                                                       eng (fp::strip-output-id eng)))
                                  (+ x 4) (if litho-p (+ y (max 1 (floor (- h 11) 2))) (+ y 2))
                                  (theme-chrome-accent-fg theme) :font :mono-small))))
  :click (lambda (widget x y button ctx) (declare (ignore widget x y))
           (when (= button 272)
             (let ((session (fp::panel-session ctx)))
               (if session
                   (generix.session::switch-output-layout session (fp::strip-output-id (fp::widget-engine ctx)) :cycle)
                   (invoke-command 'switch-layout-mode :cycle)))
             t)))
(define-bar-widget :status-probe :zones :top-strip :width 84 :label "Inspection mode"
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget))
            (let* ((s (fp::panel-session ctx))
                   (on-p (and s (generix.overlay:hud-probe-mode-p (generix.session:session-hud s)))))
              (if (litho-theme-p theme)
                  (let ((light-p (theme-chrome-light-p theme)))
                    (canvas-fill-rect canvas x y w h
                                      (cond
                                        ((and on-p light-p) (theme-active-base theme))
                                        (on-p (theme-surface-2 theme))
                                        (t (theme-surface-0 theme))))
                    (when (and on-p (>= h 4))
                      (canvas-fill-rect canvas x (+ y h -2) w 2 (theme-signal-accent theme)))
                    (canvas-draw-text canvas (if on-p "[PROBE:ON]" "[PROBE]")
                                      (+ x 4) (+ y (max 1 (floor (- h 11) 2)))
                                      (cond
                                        ((and on-p light-p) (bevel-ramp-fg (theme-active-ramp theme)))
                                        (on-p (bevel-ramp-fg (theme-chrome-ramp theme)))
                                        (t (theme-chrome-muted-fg theme)))
                                      :font :mono-small))
                  (progn
                    (rim canvas x y w h theme t)
                    (canvas-draw-text canvas (if on-p "[PROBE:ON]" "[PROBE]")
                                      (+ x 4) (+ y 2)
                                      (if on-p (theme-chrome-warn-fg theme)
                                          (bevel-ramp-fg (theme-chrome-ramp theme)))
                                      :font :mono-small)))))
  :click (lambda (widget x y button ctx) (declare (ignore widget x y ctx))
           (when (= button 272) (invoke-command 'toggle-probe-mode nil) t)))
(define-bar-widget :status-telemetry :zones :top-strip :width 270
  :render (lambda (widget canvas x y w h theme ctx)
            (declare (ignore widget)) (rim canvas x y w h theme)
            (let ((e (fp::widget-engine ctx))
                  (litho-p (litho-theme-p theme)))
              (when e
                (let ((fault (generix.isolation:guarded-hook-tripped-p (generix.tier1:engine-layout-hook e))))
                  (canvas-draw-text canvas
                    (format nil "~A  GC ~DB  ARENA ~DB  ~A" (fp::front-panel-display-name ctx)
                            (generix.tier1:engine-last-gc-bytes e) (generix.tier1:engine-last-arena-bytes e)
                            (if fault "FAULT" "OK"))
                    (+ x 4) (if litho-p (+ y (max 1 (floor (- h 11) 2))) (+ y 2))
                    (if litho-p
                        (if fault (theme-chrome-err-fg theme) (theme-chrome-ok-fg theme))
                        (if fault (theme-err-fg theme) (theme-ok-fg theme)))
                    :font :mono-small))))))
(defclass segment-widget (string-widget) ())
(defmethod provider-text ((widget segment-widget)) fp::*segment-text*)
(define-bar-widget :status-segments :class 'segment-widget :zones :top-strip :label "Status providers")

(defmethod bar-widget-render ((item fp:bar-item) c x y w h theme ctx)
  (cond ((eq *zone* :front-panel) (fp::paint-instrument-bay item c ctx x w (+ h 10) theme y))
        ((typep item 'fp:bar-widget)
         (let* ((drawer (fp::widget-drawer item)) (arrow (if drawer (min 16 w) 0)))
           (fp::paint-bar-widget ctx item :top-strip c x y (- w arrow) h 0 0)
           (when drawer
             (let ((ax (+ x w (- arrow))))
               (rim c ax y arrow h theme t)
               (canvas-draw-triangle c (+ ax (floor arrow 2)) (+ y (floor h 2)) 3 :down
                                     (bevel-ramp-fg (theme-chrome-ramp theme)))
               (funcall fp::*record-box* ax y arrow h item 'presentation-object "Open drawer"
                        (lambda (hud engine) (declare (ignore hud engine))
                          (let ((rect (fp::strip-rect (fp::widget-engine ctx))))
                            (fp:front-panel-toggle-drawer
                             ctx item
                             (+ x (round (aref rect 0)))
                             :zone :top-strip
                             :anchor-y (+ (round (aref rect 1)) (round (aref rect 3)))))))))))
        (t (fp:instrument-render item c x y w h (fp::widget-engine ctx) ctx theme))))

(defun top-bar-widgets-width (context)
  "Return the total preferred width in pixels of all widgets mounted on the Top Strip."
  (loop for item in (ordered-items :top-strip) sum (+ 4 (bar-widget-preferred-width item context))))

(defun paint-items (zone canvas x y width height theme context)
  (let* ((*zone* zone) (items (ordered-items zone))
         (litho-p (litho-theme-p theme))
         (available (max 0 (- width (* 4 (max 0 (1- (length items)))))))
         (requested (loop for item in items sum (max 1 (bar-widget-preferred-width item context))))
         (reserved (loop for item in items sum (min (max 1 (bar-widget-preferred-width item context))
                                                    (minimum-width item)))))
    ;; Keep important labels legible before sharing surplus pixels between bays.
    ;; Below the sum of all minima, shrink every bay proportionally.
    (let ((honor-minima (>= available reserved))
          (limit (+ x width)))
      (loop for (item . tail) on items do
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
            (when (and litho-p tail (< (+ left w 2) limit))
              (let ((pad (if (eq zone :front-panel) 4 3)))
                (canvas-fill-rect canvas (+ left w 1) (+ y pad) 1 (max 1 (- height (* 2 pad)))
                                  (theme-rule-muted theme))))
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
         (cache (fp::strip-cache context)))
    (unless (and (not (minusp x)) (not (minusp y)) (plusp w) (plusp h))
      (when engine (fp::prepare-bar context engine :top-strip))
      (setf (fp::strip-cache context) nil (fp::strip-boxes context) nil)
      (return-from render-top-bar-widgets 0))
    (if (fp::bar-image-valid-p cache engine x y w h canvas)
        (fp::transfer-bar-image cache canvas x y nil)
        (let ((boxes nil) (theme (active-theme)))
          (when engine (fp::prepare-bar context engine :top-strip))
          (let ((fp::*record-box*
                  (lambda (left top ww hh obj type label action)
                    (push (make-presentation-box :x left :y top :w ww :h hh :object obj
                                                 :ptype type :label label :action-fn action) boxes))))
            (canvas-fill-rect canvas x y w h
                              (if (litho-theme-p theme)
                                  (theme-surface-0 theme)
                                  (bevel-ramp-base (theme-chrome-ramp theme))))
            (paint-items :top-strip canvas x y w h theme context))
          (setf (fp::strip-boxes context) boxes
                (fp::strip-cache context) (fp::save-bar-image cache canvas engine x y w h x y))))
    w))

(defun invalidate-panel (ctx)
  (setf (fp:front-panel-dirty-p ctx) t)
  (when (fp::top-cache ctx) (setf (fp::bar-image-revision (fp::top-cache ctx)) -1))
  (let ((s (fp::panel-session ctx))) (when s (setf (generix.session::session-top-bar-dirty-p s) t))))

(defun invalidate-widget (ctx)
  (invalidate-panel ctx)
  ;; Both bars may present the same registered object in several sessions.
  (loop for other being the hash-keys of fp::*bar-panels* unless (eq ctx other) do (invalidate-panel other)))

(defvar *click-zone* nil
  "Dynamically bound to :TOP-STRIP or :FRONT-PANEL while dispatching a bar widget click.")
(defvar *click-box* nil
  "Dynamically bound to the hit PRESENTATION-BOX while dispatching a bar widget click.")

(defun bar-widget-toggle-popover (widget context)
  "Toggle WIDGET's retained popover card anchored to the bar zone where it was clicked."
  (when (and widget context (fp:drawer-builder widget))
    (let* ((eng (fp::widget-engine context))
           (zone (or *click-zone*
                     (if (and (fp::strip-boxes context)
                              (find widget (fp::strip-boxes context) :key #'presentation-box-object))
                         :top-strip
                         :front-panel)))
           (box (or *click-box*
                    (if (eq zone :top-strip)
                        (find widget (fp::strip-boxes context) :key #'presentation-box-object)
                        (box-for widget context)))))
      (if (eq zone :top-strip)
          (let* ((rect (and eng (fp::strip-rect eng)))
                 (rx (if rect (round (aref rect 0)) 0))
                 (ry (if rect (round (aref rect 1)) 0))
                 (rh (if rect (round (aref rect 3)) 24)))
            (fp:front-panel-toggle-drawer context widget
                                          (+ rx (if box (presentation-box-x box) 0))
                                          :zone :top-strip
                                          :anchor-y (+ ry rh)))
          (fp:front-panel-toggle-drawer context widget
                                        (if box (presentation-box-x box) 0)
                                        :zone :front-panel)))))

(defun dispatch-box (box context x y button &optional zone)
  (when box
    (let ((item (presentation-box-object box))
          (*click-zone* zone)
          (*click-box* box))
      (when (if (not (eq (presentation-box-ptype box) 'bar-widget))
                (and (= button 272) (funcall (presentation-box-action-fn box) nil (fp::widget-engine context)))
                (bar-widget-handle-click item (- x (presentation-box-x box))
                                         (- y (presentation-box-y box)) button context))
        (invalidate-widget context) t))))

(defun top-bar-widgets-handle-click (context x y button)
  "Dispatch a button press at strip canvas-local X,Y. Returns true if consumed."
  (or (dispatch-box (fp::%box-hit-test (fp::strip-boxes context) x y) context x y button :top-strip)
      (loop for mount in (fp::panel-mounts context)
            when (and (fp::same-bar-p mount :top-strip) (fp::mount-visible-p mount))
              do (let* ((root (fp::mount-root mount))
                        (lx (- (floor x) (- (generix.ui:ui-draw-x root root) (generix.ui:ui-x root))))
                        (ly (- (floor y) (- (generix.ui:ui-draw-y root root) (generix.ui:ui-y root))))
                        (node (generix.ui:ui-hit-test root lx ly)))
                   (when node
                     (let ((sx (+ lx (fp::mount-x mount))) (sy (+ ly (fp::mount-y mount))))
                       (fp::bar-button context mount node sx sy button 1 0)
                       (fp::bar-button context mount node sx sy button 0 0))
                     (return t))))))

(defun widget-input (ctx kind sx sy button state dy)
  (let* ((eng (fp::widget-engine ctx)) (fp::*extra-strip* (fp::extra-strip-at ctx sx sy))
         (rect (fp::strip-rect eng))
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
           (cond ((dispatch-box box ctx (floor (if top tx sx)) (floor (if top ty sy)) button
                                (if top :top-strip :front-panel)))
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
  "Build unified Bar Customizer rows for both Front Panel and Top Strip zones."
  (loop for zone in '(:front-panel :top-strip)
        for bar = zone
        for shown = (ordered-items zone)
        for available = (remove-if-not (lambda (w) (widget-allowed-in-zone-p w zone))
                                       (list-bar-widgets))
        for ordered = (append shown (remove-if (lambda (w) (member w shown)) available))
        append (fp::build-customizer-zone-rows
                zone ordered
                :id-fn #'bar-widget-id
                :enabled-fn (let ((mounted shown)) (lambda (w) (not (null (member w mounted)))))
                :move-fn (let ((z bar)) (lambda (id dir) (move-bar-widget z id (if (eq dir :left) -1 1))))
                :toggle-fn (let ((z bar)) (lambda (id on was) (unless (eql on was) (toggle-bar-widget z id)))))))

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
