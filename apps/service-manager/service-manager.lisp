;;;; Generix Service & System Manager — Native Motif/CDE × Chroma Lithograph
;;;; pluggable service supervisor, log tailer, fault restart resolver, generation
;;;; manager, and safe 2-step system power console.

(in-package #:generix.service-manager)

;;; ---------------------------------------------------------------------------
;;; 1. Visual Helpers & Theme-Adaptive Pill Colors (0 B at Render Time)
;;; ---------------------------------------------------------------------------

(defun %state-pill-label (state)
  (case state
    (:running    "RUN")
    (:starting   "START")
    (:stopping   "STOPG")
    (:stopped    "STOP")
    (:failed     "FAIL")
    (:degraded   "DEGR")
    (:restarting "RSTRT")
    (otherwise   "UNKN")))

(defun %state-pill-colors (theme state)
  "Return (VALUES BG-RGBA FG-RGBA) for service STATE without allocating."
  (case state
    (:running
     (values (theme-ok-bg theme) (theme-ok-fg theme)))
    ((:failed)
     (values (theme-err-bg theme) (theme-err-fg theme)))
    ((:starting :stopping :degraded :restarting)
     (values (theme-warn-bg theme) (theme-warn-fg theme)))
    (otherwise
     (values (theme-well-dim-bg theme) (theme-muted-fg theme)))))

(defun %state-color-role (state)
  (case state
    (:running :ok)
    (:failed :err)
    ((:starting :stopping :degraded :restarting) :warn)
    (otherwise :muted)))

(defun %log-level-tag (level)
  (case level
    (:error "ERR")
    (:warn  "WRN")
    (:debug "DBG")
    (otherwise "INF")))

(defun %log-level-colors (theme level)
  (case level
    (:error (values (theme-err-bg theme) (theme-err-fg theme)))
    (:warn  (values (theme-warn-bg theme) (theme-warn-fg theme)))
    (:debug (values (theme-well-dim-bg theme) (theme-muted-fg theme)))
    (otherwise (values (theme-ok-bg theme) (theme-ok-fg theme)))))

(defun %gen-status-pill (status active-p known-good-p trial-p unhealthy-p)
  (cond
    (unhealthy-p "UNHEALTHY")
    (trial-p     "TRIAL")
    (known-good-p (if active-p "ACTIVE·GOOD" "KNOWN-GOOD"))
    (active-p    "ACTIVE")
    ((eq status :active) "ACTIVE")
    (t "AVAILABLE")))

(defun %gen-status-colors (theme active-p known-good-p trial-p unhealthy-p)
  (cond
    (unhealthy-p (values (theme-err-bg theme) (theme-err-fg theme)))
    (trial-p     (values (theme-warn-bg theme) (theme-warn-fg theme)))
    ((or known-good-p active-p) (values (theme-ok-bg theme) (theme-ok-fg theme)))
    (t           (values (theme-well-dim-bg theme) (theme-muted-fg theme)))))

(defun %power-action-label (action)
  (case action
    (:suspend   "Suspend")
    (:hibernate "Hibernate")
    (:reboot    "Reboot")
    (:poweroff  "Poweroff")
    (:lock      "Lock")
    (otherwise  (string-capitalize (symbol-name action)))))

(defun %inspect-service-object (obj)
  (when (and obj (boundp 'session:*active-session*) session:*active-session*)
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything obj)))
    obj))

;;; ---------------------------------------------------------------------------
;;; 2. Zero-Allocation Service List Widget (SVC-LIST-VIEW)
;;; ---------------------------------------------------------------------------

(defconstant +svc-row-h+ 44)

(defstruct (svc-row-cache (:conc-name srow-))
  service
  (state :unknown :type keyword)
  (pill-str "UNKN" :type string)
  (pill-w 42 :type fixnum)
  (name-str "" :type string)
  (name-w 60 :type fixnum)
  (core-p nil)
  (pid-str "--" :type string)
  (pid-w 24 :type fixnum)
  (enabled-str "DIS" :type string)
  (enabled-p nil)
  (desc-str "" :type string))

(defclass svc-list-view (ui-node)
  ((rows :initform #() :accessor svc-list-rows)
   (selected-index :initform 0 :accessor svc-list-selected-index)
   (hovered-index :initform -1 :accessor svc-list-hovered-index)
   (on-select :initarg :on-select :initform nil :accessor svc-list-on-select))
  (:default-initargs :focusable-p t :min-w 280 :min-h 120)
  (:documentation "Zero-allocation two-line service list widget displaying state pills, names, PIDs, enabled flags, and descriptions."))

(defun svc-list-selected (widget)
  (let ((rows (svc-list-rows widget))
        (idx (svc-list-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (srow-service (svref rows idx)))))

(defun svc-list-rebuild-cache (widget services &key keep-name)
  "Pre-compute row strings and widths for SERVICES so UI-RENDER allocates 0 B."
  (let* ((n (length services))
         (vec (make-array n))
         (new-sel 0))
    (loop for s in services for i from 0 do
      (when (and keep-name (string-equal keep-name (service-name s)))
        (setf new-sel i))
      (let* ((st (service-state s))
             (pill (%state-pill-label st))
             (pill-w (max 42 (+ 10 (measure-text pill :font :mono-small))))
             (name (service-display-name s))
             (name-w (measure-text name :font :ui-bold))
             (pid-str (if (service-pid s) (format nil "PID ~D" (service-pid s)) "PID --"))
             (pid-w (measure-text pid-str :font :mono-small))
             (en-p (not (null (service-enabled-p s))))
             (en-str (if en-p "EN" "DIS"))
             (desc (if (plusp (length (service-description s)))
                       (service-description s)
                       (service-name s))))
        (setf (svref vec i)
              (make-svc-row-cache
               :service s
               :state st
               :pill-str pill
               :pill-w pill-w
               :name-str name
               :name-w name-w
               :core-p (not (null (service-core-p s)))
               :pid-str pid-str
               :pid-w pid-w
               :enabled-str en-str
               :enabled-p en-p
               :desc-str desc))))
    (setf (svc-list-rows widget) vec
          (svc-list-selected-index widget)
          (if (zerop n) -1 (max 0 (min new-sel (1- n)))))
    (ui-invalidate widget :layout t)))

(defun svc-list-select-index (widget idx &key notify)
  (let* ((rows (svc-list-rows widget))
         (n (length rows)))
    (when (plusp n)
      (let ((clamped (max 0 (min idx (1- n)))))
        (setf (svc-list-selected-index widget) clamped)
        (ui-invalidate widget)
        (when (and notify (svc-list-on-select widget))
          (funcall (svc-list-on-select widget) (srow-service (svref rows clamped))))
        clamped))))

(defmethod ui-measure ((w svc-list-view) width height)
  (declare (ignore height))
  (let ((n (length (svc-list-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 64 (* n +svc-row-h+))))))

(defmethod ui-render ((w svc-list-view) c theme root)
  ;; Strictly zero allocations: renders solely from pre-cached SROW-* fields.
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (svc-list-rows w))
         (count (length rows))
         (sel (svc-list-selected-index w))
         (hov (svc-list-hovered-index w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (dim-bg (theme-well-dim-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (kw-fg (theme-syn-kw theme))
         (ok-fg (theme-ok-fg theme))
         (hair (theme-hairline theme))
         (accent (theme-active-base theme)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c "No services match the current filter/search."
                        (+ x 12) (+ y 16) muted :font :ui)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y (* i +svc-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +svc-row-h+) y))
          (cond
            ((= i sel)
             (canvas-fill-rect c x ry ww +svc-row-h+ cur-bg)
             (canvas-fill-rect c x ry 3 +svc-row-h+ accent))
            ((= i hov)
             (canvas-fill-rect c x ry ww +svc-row-h+ dim-bg)))
          ;; Line 1: State pill, service name, optional CORE tag, right-aligned PID & EN/DIS
          (let ((cx (+ x 8))
                (ly1 (+ ry 5))
                (pw (srow-pill-w row)))
            (multiple-value-bind (pbg pfg) (%state-pill-colors theme (srow-state row))
              (canvas-fill-rect c cx ly1 pw 17 pbg)
              (canvas-draw-text c (srow-pill-str row) (+ cx 5) (+ ly1 2) pfg :font :mono-small))
            (incf cx (+ pw 8))
            ;; Right side metadata (PID + EN/DIS)
            (let* ((en-x (+ x ww -32))
                   (pid-x (- en-x (+ (srow-pid-w row) 10)))
                   (name-max (max 20 (- pid-x cx 6))))
              (with-widget-clip (c cx (- ly1 1) name-max 20)
                (canvas-draw-text c (srow-name-str row) cx (+ ly1 1) fg :font :ui-bold)
                (when (srow-core-p row)
                  (canvas-draw-text c "CORE" (+ cx (srow-name-w row) 7) (+ ly1 2) kw-fg :font :mono-small)))
              (when (> pid-x (+ cx 24))
                (canvas-draw-text c (srow-pid-str row) pid-x (+ ly1 2) muted :font :mono-small))
              (when (> en-x (+ cx 24))
                (canvas-draw-text c (srow-enabled-str row) en-x (+ ly1 2)
                                  (if (srow-enabled-p row) ok-fg muted) :font :mono-small))))
          ;; Line 2: Description clipped cleanly
          (let ((ly2 (+ ry 25)))
            (with-widget-clip (c (+ x 58) ly2 (max 0 (- ww 66)) 16)
              (canvas-draw-text c (srow-desc-str row) (+ x 58) ly2 muted :font :mono-small)))
          ;; 1px hairline divider
          (canvas-fill-rect c (+ x 6) (+ ry +svc-row-h+ -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-pointer-action ((w svc-list-view) (button (eql 272)))
  (values :select "Select service"))
(defmethod ui-pointer-action ((w svc-list-view) (button (eql 273)))
  (values :inspect "Inspect MANAGED-SERVICE presentation"))

(defmethod ui-handle-pointer ((w svc-list-view) phase x y button mods)
  (declare (ignore x mods))
  (let* ((rows (svc-list-rows w))
         (n (length rows))
         (idx (if (plusp n) (floor (- y (ui-y w)) +svc-row-h+) -1))
         (valid (and (<= 0 idx) (< idx n))))
    (case phase
      (:motion
       (let ((next (if valid idx -1)))
         (unless (= next (svc-list-hovered-index w))
           (setf (svc-list-hovered-index w) next)
           (ui-invalidate w)))
       t)
      (:press
       (when valid
         (cond
           ((= button 272)
            (svc-list-select-index w idx :notify t)
            t)
           ((= button 273)
            (%inspect-service-object (srow-service (svref rows idx)))
            t)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Zero-Allocation Structured Log Tail Widget (SVC-LOG-VIEW)
;;; ---------------------------------------------------------------------------

(defconstant +log-row-h+ 20)

(defstruct (svc-log-row (:conc-name lrow-))
  line
  (level :info :type keyword)
  (tag-str "INF" :type string)
  (ts-str "" :type string)
  (ts-w 0 :type fixnum)
  (sub-str "" :type string)
  (sub-w 0 :type fixnum)
  (msg-str "" :type string))

(defclass svc-log-view (ui-node)
  ((rows :initform #() :accessor svc-log-rows))
  (:default-initargs :focusable-p nil :min-w 260 :min-h 120)
  (:documentation "Zero-allocation structured service log tail widget rendering timestamps, level tags, subsystems, and messages."))

(defun svc-log-view-set-lines (widget lines)
  "Pre-cache formatted row metadata for LINES so UI-RENDER allocates 0 B."
  (let* ((n (length lines))
         (vec (make-array n)))
    (loop for l in lines for i from 0 do
      (let* ((ts (log-line-timestamp l))
             (short-ts (if (> (length ts) 19) (subseq ts 0 19) ts))
             (ts-w (if (plusp (length short-ts)) (measure-text short-ts :font :mono-small) 0))
             (sub (log-line-subsystem l))
             (sub-w (if (plusp (length sub)) (measure-text sub :font :mono-small) 0)))
        (setf (svref vec i)
              (make-svc-log-row
               :line l
               :level (log-line-level l)
               :tag-str (%log-level-tag (log-line-level l))
               :ts-str short-ts
               :ts-w ts-w
               :sub-str sub
               :sub-w sub-w
               :msg-str (log-line-message l)))))
    (setf (svc-log-rows widget) vec)
    (ui-invalidate widget :layout t)))

(defmethod ui-measure ((w svc-log-view) width height)
  (declare (ignore height))
  (let ((n (length (svc-log-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 64 (+ 8 (* n +log-row-h+)))))))

(defmethod ui-render ((w svc-log-view) c theme root)
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (svc-log-rows w))
         (count (length rows))
         (well-bg (theme-well-base theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (kw-fg (theme-syn-kw theme)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c "No recent log entries for this service."
                        (+ x 10) (+ y 14) muted :font :mono-small)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y 4 (* i +log-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +log-row-h+) y))
          (let ((cx (+ x 6)))
            (multiple-value-bind (lbg lfg) (%log-level-colors theme (lrow-level row))
              (canvas-fill-rect c cx (+ ry 2) 28 15 lbg)
              (canvas-draw-text c (lrow-tag-str row) (+ cx 4) (+ ry 3) lfg :font :mono-small))
            (incf cx 34)
            (when (plusp (lrow-ts-w row))
              (canvas-draw-text c (lrow-ts-str row) cx (+ ry 3) muted :font :mono-small)
              (incf cx (+ (lrow-ts-w row) 8)))
            (when (plusp (lrow-sub-w row))
              (canvas-draw-text c (lrow-sub-str row) cx (+ ry 3) kw-fg :font :mono-small)
              (incf cx (+ (lrow-sub-w row) 8)))
            (let ((rem (max 0 (- (+ x ww -6) cx))))
              (when (plusp rem)
                (with-widget-clip (c cx ry rem +log-row-h+)
                  (canvas-draw-text c (lrow-msg-str row) cx (+ ry 3) fg :font :mono-small))))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Zero-Allocation Fault List Widget (SVC-FAULT-LIST-VIEW)
;;; ---------------------------------------------------------------------------

(defconstant +fault-row-h+ 56)

(defstruct (svc-fault-row (:conc-name frow-))
  fault
  (id-str "" :type string)
  (svc-str "" :type string)
  (cond-str "" :type string)
  (cond-w 60 :type fixnum)
  (msg-str "" :type string)
  (restarts-str "" :type string))

(defclass svc-fault-list-view (ui-node)
  ((rows :initform #() :accessor svc-fault-rows)
   (selected-index :initform 0 :accessor svc-fault-selected-index)
   (on-select :initarg :on-select :initform nil :accessor svc-fault-on-select))
  (:default-initargs :focusable-p t :min-w 360 :min-h 120)
  (:documentation "Zero-allocation list widget for pending interactive service faults and available restarts."))

(defun svc-fault-list-selected (widget)
  (let ((rows (svc-fault-rows widget))
        (idx (svc-fault-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (frow-fault (svref rows idx)))))

(defun svc-fault-list-rebuild-cache (widget faults)
  (let* ((n (length faults))
         (vec (make-array n)))
    (loop for f in faults for i from 0 do
      (let* ((cstr (string-upcase (symbol-name (fault-condition-type f))))
             (cw (+ 10 (measure-text cstr :font :mono-small))))
        (setf (svref vec i)
              (make-svc-fault-row
               :fault f
               :id-str (format nil "#~A" (fault-id f))
               :svc-str (fault-service-name f)
               :cond-str cstr
               :cond-w cw
               :msg-str (fault-message f)
               :restarts-str (format nil "Restarts: ~{~(~A~)~^  ·  ~}" (fault-restarts f))))))
    (setf (svc-fault-rows widget) vec
          (svc-fault-selected-index widget) (if (zerop n) -1 (min (max 0 (svc-fault-selected-index widget)) (1- n))))
    (ui-invalidate widget :layout t)))

(defmethod ui-measure ((w svc-fault-list-view) width height)
  (declare (ignore height))
  (let ((n (length (svc-fault-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 80 (* n +fault-row-h+))))))

(defmethod ui-render ((w svc-fault-list-view) c theme root)
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (svc-fault-rows w))
         (count (length rows))
         (sel (svc-fault-selected-index w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (err-bg (theme-err-bg theme))
         (err-fg (theme-err-fg theme))
         (ok-fg (theme-ok-fg theme))
         (kw-fg (theme-syn-kw theme))
         (hair (theme-hairline theme)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c "All clear — no pending interactive service faults."
                        (+ x 14) (+ y 20) ok-fg :font :ui-bold)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y (* i +fault-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +fault-row-h+) y))
          (when (= i sel)
            (canvas-fill-rect c x ry ww +fault-row-h+ cur-bg)
            (canvas-fill-rect c x ry 3 +fault-row-h+ err-fg))
          (let ((cx (+ x 10))
                (ly1 (+ ry 6)))
            (canvas-fill-rect c cx ly1 (frow-cond-w row) 17 err-bg)
            (canvas-draw-text c (frow-cond-str row) (+ cx 5) (+ ly1 2) err-fg :font :mono-small)
            (incf cx (+ (frow-cond-w row) 10))
            (canvas-draw-text c (frow-svc-str row) cx (+ ly1 1) fg :font :ui-bold)
            (let ((rx (+ x ww -90)))
              (when (> rx (+ cx 80))
                (canvas-draw-text c (frow-id-str row) rx (+ ly1 2) muted :font :mono-small))))
          (with-widget-clip (c (+ x 10) (+ ry 25) (max 0 (- ww 20)) 15)
            (canvas-draw-text c (frow-msg-str row) (+ x 10) (+ ry 25) fg :font :mono-small))
          (with-widget-clip (c (+ x 10) (+ ry 40) (max 0 (- ww 20)) 14)
            (canvas-draw-text c (frow-restarts-str row) (+ x 10) (+ ry 40) kw-fg :font :mono-small))
          (canvas-fill-rect c (+ x 6) (+ ry +fault-row-h+ -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-handle-pointer ((w svc-fault-list-view) phase x y button mods)
  (declare (ignore x mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((rows (svc-fault-rows w))
           (n (length rows))
           (idx (if (plusp n) (floor (- y (ui-y w)) +fault-row-h+) -1)))
      (when (and (<= 0 idx) (< idx n))
        (setf (svc-fault-selected-index w) idx)
        (ui-invalidate w)
        (when (svc-fault-on-select w)
          (funcall (svc-fault-on-select w) (frow-fault (svref rows idx))))
        t))))

;;; ---------------------------------------------------------------------------
;;; 5. Zero-Allocation Generation List Widget (SVC-GENERATION-LIST-VIEW)
;;; ---------------------------------------------------------------------------

(defconstant +gen-row-h+ 56)

(defstruct (svc-gen-row (:conc-name grow-))
  generation
  (pill-str "AVAILABLE" :type string)
  (pill-w 72 :type fixnum)
  (active-p nil)
  (known-good-p nil)
  (trial-p nil)
  (unhealthy-p nil)
  (title-str "" :type string)
  (created-str "" :type string)
  (desc-str "" :type string)
  (cmd-str "" :type string))

(defclass svc-generation-list-view (ui-node)
  ((rows :initform #() :accessor svc-gen-rows)
   (selected-index :initform 0 :accessor svc-gen-selected-index)
   (empty-note :initform "No generations available." :accessor svc-gen-empty-note)
   (on-select :initarg :on-select :initform nil :accessor svc-gen-on-select))
  (:default-initargs :focusable-p t :min-w 360 :min-h 120)
  (:documentation "Zero-allocation list widget for rollbackable lilac-init per-slot system generations."))

(defun svc-gen-list-selected (widget)
  (let ((rows (svc-gen-rows widget))
        (idx (svc-gen-selected-index widget)))
    (when (and (<= 0 idx) (< idx (length rows)))
      (grow-generation (svref rows idx)))))

(defun svc-gen-list-rebuild-cache (widget generations &key empty-note)
  (when empty-note
    (setf (svc-gen-empty-note widget) empty-note))
  (let* ((n (length generations))
         (vec (make-array n)))
    (loop for g in generations for i from 0 do
      (let* ((pill (%gen-status-pill (generation-status g) (generation-active-p g)
                                     (generation-known-good-p g) (generation-trial-p g)
                                     (generation-unhealthy-p g)))
             (pw (max 74 (+ 10 (measure-text pill :font :mono-small))))
             (meta (%generation-metadata g))
             (cmd (generation-command g))
             (cmd-str (cond
                        ((getf meta :origin)
                         (format nil "~:[~;Running  ·  ~]~(~A~)~@[  ·  from ~A~]~@[  ·  ~A~]"
                                 (getf meta :running-p) (getf meta :origin)
                                 (getf meta :parent) (getf meta :os-snapshot)))
                        ((stringp cmd) cmd)
                        ((and (listp cmd) cmd) (format nil "~{~A~^ ~}" cmd))
                        (t ""))))
        (setf (svref vec i)
              (make-svc-gen-row
               :generation g
               :pill-str pill
               :pill-w pw
               :active-p (not (null (generation-active-p g)))
               :known-good-p (not (null (generation-known-good-p g)))
               :trial-p (not (null (generation-trial-p g)))
               :unhealthy-p (not (null (generation-unhealthy-p g)))
               :title-str (format nil "~(~A~) / ~A" (generation-slot g) (generation-id g))
               :created-str (%format-universal-time-short (generation-created-at g))
               :desc-str (if (plusp (length (generation-description g)))
                             (generation-description g)
                             "(no description)")
               :cmd-str cmd-str))))
    (setf (svc-gen-rows widget) vec
          (svc-gen-selected-index widget) (if (zerop n) -1 (min (max 0 (svc-gen-selected-index widget)) (1- n))))
    (ui-invalidate widget :layout t)))

(defmethod ui-measure ((w svc-generation-list-view) width height)
  (declare (ignore height))
  (let ((n (length (svc-gen-rows w))))
    (values (max (ui-min-w w) width)
            (max (ui-min-h w) (max 80 (* n +gen-row-h+))))))

(defmethod ui-render ((w svc-generation-list-view) c theme root)
  (let* ((x (ui-draw-x w root))
         (y (ui-draw-y w root))
         (ww (ui-w w))
         (wh (ui-h w))
         (rows (svc-gen-rows w))
         (count (length rows))
         (sel (svc-gen-selected-index w))
         (well-bg (theme-well-base theme))
         (cur-bg (theme-cur-line-bg theme))
         (fg (theme-well-fg theme))
         (muted (theme-muted-fg theme))
         (kw-fg (theme-syn-kw theme))
         (accent (theme-active-base theme))
         (hair (theme-hairline theme)))
    (canvas-fill-rect c x y ww wh well-bg)
    (when (zerop count)
      (canvas-draw-text c (svc-gen-empty-note w) (+ x 14) (+ y 20) muted :font :ui)
      (return-from ui-render nil))
    (dotimes (i count)
      (let* ((row (svref rows i))
             (ry (+ y (* i +gen-row-h+))))
        (when (and (< ry (+ y wh)) (> (+ ry +gen-row-h+) y))
          (when (= i sel)
            (canvas-fill-rect c x ry ww +gen-row-h+ cur-bg)
            (canvas-fill-rect c x ry 3 +gen-row-h+ accent))
          (let ((cx (+ x 10))
                (ly1 (+ ry 6)))
            (multiple-value-bind (pbg pfg)
                (%gen-status-colors theme (grow-active-p row) (grow-known-good-p row)
                                    (grow-trial-p row) (grow-unhealthy-p row))
              (canvas-fill-rect c cx ly1 (grow-pill-w row) 17 pbg)
              (canvas-draw-text c (grow-pill-str row) (+ cx 5) (+ ly1 2) pfg :font :mono-small))
            (incf cx (+ (grow-pill-w row) 10))
            (canvas-draw-text c (grow-title-str row) cx (+ ly1 1) fg :font :ui-bold)
            (let ((tx (+ x ww -156)))
              (when (> tx (+ cx 120))
                (canvas-draw-text c (grow-created-str row) tx (+ ly1 2) muted :font :mono-small))))
          (with-widget-clip (c (+ x 10) (+ ry 25) (max 0 (- ww 20)) 15)
            (canvas-draw-text c (grow-desc-str row) (+ x 10) (+ ry 25) fg :font :mono-small))
          (when (plusp (length (grow-cmd-str row)))
            (with-widget-clip (c (+ x 10) (+ ry 40) (max 0 (- ww 20)) 14)
              (canvas-draw-text c (grow-cmd-str row) (+ x 10) (+ ry 40) kw-fg :font :mono-small)))
          (canvas-fill-rect c (+ x 6) (+ ry +gen-row-h+ -1) (max 0 (- ww 12)) 1 hair))))))

(defmethod ui-handle-pointer ((w svc-generation-list-view) phase x y button mods)
  (declare (ignore x mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((rows (svc-gen-rows w))
           (n (length rows))
           (idx (if (plusp n) (floor (- y (ui-y w)) +gen-row-h+) -1)))
      (when (and (<= 0 idx) (< idx n))
        (setf (svc-gen-selected-index w) idx)
        (ui-invalidate w)
        (when (svc-gen-on-select w)
          (funcall (svc-gen-on-select w) (grow-generation (svref rows idx))))
        t))))

;;; ---------------------------------------------------------------------------
;;; 6. Service Manager Application State & Mailbox
;;; ---------------------------------------------------------------------------

(defvar *active-service-manager-apps* nil)
(defvar *service-manager-window* nil)
(defvar *initial-service-backend* nil)
(defvar *initial-backend-choice* nil)

(defparameter +backend-choice-options+
  '((:auto           . "Auto")
    (:lilac-init     . "lilac-init")
    (:systemd-user   . "systemd User")
    (:systemd-system . "systemd System")
    (:mock           . "Mock")))

(defparameter +subview-tab-options+
  '((:services    . "1 Services")
    (:faults      . "2 Faults & Restarts")
    (:generations . "3 Generations")))

(defparameter +service-filter-options+
  '((:core    . "Core Desktop")
    (:all     . "All")
    (:running . "Running")
    (:failed  . "Failed")))

(defclass service-manager-app (ui-window-app)
  ((herb-start :initform nil :accessor %herb-start)
   (generation-cli :initform nil :accessor %generation-cli)
   (backend :initarg :backend :initform nil :accessor svc-app-backend)
   (backend-choice :initarg :backend-choice :initform :auto :accessor svc-app-backend-choice)
   (tab :initarg :tab :initform :services :accessor svc-app-tab)
   (filter :initarg :filter :initform :core :accessor svc-app-filter)
   (search-query :initform "" :accessor svc-app-search-query)
   (services :initform nil :accessor svc-app-services)
   (filtered-services :initform nil :accessor svc-app-filtered-services)
   (selected-service :initform nil :accessor svc-app-selected-service)
   (logs :initform nil :accessor svc-app-logs)
   (faults :initform nil :accessor svc-app-faults)
   (selected-fault :initform nil :accessor svc-app-selected-fault)
   (generations :initform nil :accessor svc-app-generations)
   (selected-generation :initform nil :accessor svc-app-selected-generation)
   (pending-power-action :initform nil :accessor svc-app-pending-power-action)
   (ping-info :initform nil :accessor %svc-ping-info)
   (inbox :initform (async:make-async-channel) :reader %svc-inbox)
   (refresh-seq :initform 0 :accessor %svc-refresh-seq)
   (log-seq :initform 0 :accessor %svc-log-seq)
   (closed-p :initform nil :accessor %svc-closed-p)
   ;; Retained widget references
   (backend-btn :initform nil :accessor %w-backend-btn)
   (status-led :initform nil :accessor %w-status-led)
   (status-pill :initform nil :accessor %w-status-pill)
   (power-banner :initform nil :accessor %w-power-banner)
   (power-banner-lbl :initform nil :accessor %w-power-banner-lbl)
   (power-confirm-btn :initform nil :accessor %w-power-confirm-btn)
   (tab-bar :initform nil :accessor %w-tab-bar)
   (deck :initform nil :accessor %w-deck)
   (filter-bar :initform nil :accessor %w-filter-bar)
   (search-input :initform nil :accessor %w-search-input)
   (svc-list :initform nil :accessor %w-svc-list)
   (svc-scroll :initform nil :accessor %w-svc-scroll)
   (det-name :initform nil :accessor %w-det-name)
   (det-state-badge :initform nil :accessor %w-det-state-badge)
   (det-meta :initform nil :accessor %w-det-meta)
   (det-desc :initform nil :accessor %w-det-desc)
   (det-deps :initform nil :accessor %w-det-deps)
   (btn-enable :initform nil :accessor %w-btn-enable)
   (log-hdr :initform nil :accessor %w-log-hdr)
   (log-view :initform nil :accessor %w-log-view)
   (fault-summary :initform nil :accessor %w-fault-summary)
   (fault-list :initform nil :accessor %w-fault-list)
   (gen-summary :initform nil :accessor %w-gen-summary)
   (gen-list :initform nil :accessor %w-gen-list)
   (footer-status :initform nil :accessor %w-footer-status))
  (:documentation "Native Generix Service & System Manager window application."))

(dolist (pair '((svc-app-backend              . "Active SERVICE-MANAGER-PROTOCOL backend instance of APP.")
                (svc-app-backend-choice       . "Selected backend switcher keyword (:AUTO, :LILAC-INIT, :SYSTEMD-USER, :SYSTEMD-SYSTEM, :MOCK).")
                (svc-app-tab                  . "Active subview tab keyword (:SERVICES, :FAULTS, or :GENERATIONS).")
                (svc-app-filter               . "Active service filter chip (:CORE, :ALL, :RUNNING, or :FAILED).")
                (svc-app-search-query         . "Current live search query string filtering services.")
                (svc-app-services             . "Full list of MANAGED-SERVICE objects last fetched by APP.")
                (svc-app-filtered-services    . "Filtered list of MANAGED-SERVICE objects currently displayed by APP.")
                (svc-app-selected-service     . "Currently selected MANAGED-SERVICE in APP, or NIL.")
                (svc-app-logs                 . "List of SERVICE-LOG-LINE entries for the selected service.")
                (svc-app-faults               . "List of pending SERVICE-FAULT-RECORD instances in APP.")
                (svc-app-selected-fault       . "Currently selected SERVICE-FAULT-RECORD in APP, or NIL.")
                (svc-app-generations          . "List of SYSTEM-GENERATION objects in APP.")
                (svc-app-selected-generation  . "Currently selected SYSTEM-GENERATION in APP, or NIL.")
                (svc-app-pending-power-action . "Armed destructive power action awaiting 2-click confirmation, or NIL.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun %svc-set-footer (app text)
  (when (%w-footer-status app)
    (setf (ui-label-text (%w-footer-status app)) text)))

(defun %svc-sync-p (app)
  (typep (svc-app-backend app) 'mock-service-backend))

(defun %svc-update-header-pill (app)
  (let* ((ping (%svc-ping-info app))
         (online-p (and ping (getf ping :online-p)))
         (svcs (svc-app-services app))
         (up (count :running svcs :key #'service-state))
         (failed (count :failed svcs :key #'service-state))
         (backend (svc-app-backend app))
         (kind (and backend (svc-backend-kind backend)))
         (pill-text
           (cond
             ((not online-p)
              (or (and ping (getf ping :status-text))
                  (format nil "~A OFFLINE" (if backend (string-upcase (svc-backend-label backend)) "BACKEND"))))
             ((eq kind :lilac-init)
              (format nil "LILAC-INIT · PID ~A · ~D UP~:[~; · ~D FAIL~]"
                      (or (getf ping :pid) 1) up (plusp failed) failed))
             ((eq kind :mock)
              (format nil "~A · ~D UP~:[~; · ~D FAIL~]"
                      (if (eq (mock-backend-mode backend) :lilac-init) "LILAC-INIT (MOCK) · PID 1" "SYSTEMD (MOCK)")
                      up (plusp failed) failed))
             (t
              (format nil "~A · ~D UP~:[~; · ~D FAIL~]"
                      (string-upcase (svc-backend-label backend))
                      up (plusp failed) failed))))
         (led-state (cond
                      ((not online-p) :err)
                      ((plusp failed) :warn)
                      (t :ok))))
    (when (%w-status-led app)
      (setf (led-state (%w-status-led app)) led-state))
    (when (%w-status-pill app)
      (setf (ui-badge-caption (%w-status-pill app)) pill-text
            (ui-badge-color-role (%w-status-pill app)) (if (not online-p) :err (if (plusp failed) :warn :ok))))))

(defun %svc-filter-services (services filter query)
  (let ((q (%trim-ws query)))
    (remove-if-not
     (lambda (s)
       (and (case filter
              (:core    (service-core-p s))
              (:running (eq :running (service-state s)))
              (:failed  (eq :failed (service-state s)))
              (otherwise t))
            (or (zerop (length q))
                (%string-contains-ci q (service-name s))
                (%string-contains-ci q (service-display-name s))
                (%string-contains-ci q (service-description s)))))
     services)))

(defun %svc-update-inspector (app)
  (let ((s (svc-app-selected-service app)))
    (cond
      (s
       (setf (ui-label-text (%w-det-name app)) (service-display-name s)
             (ui-badge-caption (%w-det-state-badge app)) (%state-pill-label (service-state s))
             (ui-badge-color-role (%w-det-state-badge app)) (%state-color-role (service-state s))
             (ui-label-text (%w-det-meta app))
             (format nil "Unit: ~A  ·  Backend: ~(~A~)  ·  PID: ~A  ·  Enabled: ~A  ·  Mem: ~A  ·  Up: ~A"
                     (service-name s)
                     (service-backend-kind s)
                     (or (service-pid s) "--")
                     (if (service-enabled-p s) "yes" "no")
                     (format-bytes-compact (service-memory-bytes s))
                     (format-uptime-compact (service-uptime-sec s)))
             (ui-label-text (%w-det-desc app))
             (if (plusp (length (service-description s))) (service-description s) "(no description)")
             (ui-label-text (%w-det-deps app))
             (format nil "Dependencies: ~A"
                     (if (service-dependencies s)
                         (format nil "~{~A~^, ~}" (service-dependencies s))
                         "(none)"))
             (ui-label-text (%w-btn-enable app))
             (if (service-enabled-p s) "Disable" "Enable")
             (ui-label-text (%w-log-hdr app))
             (format nil "RECENT LOGS — ~A (~D lines)" (service-display-name s) (length (svc-app-logs app)))))
      (t
       (setf (ui-label-text (%w-det-name app)) "No service selected"
             (ui-badge-caption (%w-det-state-badge app)) "--"
             (ui-badge-color-role (%w-det-state-badge app)) :muted
             (ui-label-text (%w-det-meta app)) "Select a service from the list to inspect or control."
             (ui-label-text (%w-det-desc app)) ""
             (ui-label-text (%w-det-deps app)) ""
             (ui-label-text (%w-btn-enable app)) "Enable"
             (ui-label-text (%w-log-hdr app)) "RECENT LOGS")))))

(defun %svc-fetch-logs-for-selected (app)
  (let ((s (svc-app-selected-service app))
        (backend (svc-app-backend app)))
    (cond
      ((or (null s) (null backend))
       (setf (svc-app-logs app) nil)
       (svc-log-view-set-lines (%w-log-view app) nil)
       (%svc-update-inspector app))
      ((%svc-sync-p app)
       (let ((lines (svc-read-logs backend (service-name s) :limit 80)))
         (setf (svc-app-logs app) lines)
         (svc-log-view-set-lines (%w-log-view app) lines)
         (%svc-update-inspector app)))
      (t
       (let ((seq (incf (%svc-log-seq app)))
             (sname (service-name s))
             (inbox (%svc-inbox app)))
         (async:submit-async-job
          (lambda ()
            (let ((lines (svc-read-logs backend sname :limit 80)))
              (async:channel-post inbox (list :logs seq sname lines))))
          :name "service-manager-logs"))))))

(defun %svc-apply-filter-and-list (app &key keep-name)
  (let* ((keep (or keep-name (and (svc-app-selected-service app)
                                  (service-name (svc-app-selected-service app)))))
         (filtered (%svc-filter-services (svc-app-services app)
                                         (svc-app-filter app)
                                         (svc-app-search-query app))))
    (setf (svc-app-filtered-services app) filtered)
    (svc-list-rebuild-cache (%w-svc-list app) filtered :keep-name keep)
    (setf (svc-app-selected-service app) (svc-list-selected (%w-svc-list app)))
    (%svc-fetch-logs-for-selected app)))

(defun %svc-apply-snapshot (app ping services faults generations &optional cli problem)
  (setf (%generation-cli app) cli)
  (setf (%svc-ping-info app) ping
        (svc-app-services app) services
        (svc-app-faults app) faults
        (svc-app-generations app) generations)
  (%svc-update-header-pill app)
  (%svc-apply-filter-and-list app)
  ;; Update Faults tab
  (svc-fault-list-rebuild-cache (%w-fault-list app) faults)
  (setf (svc-app-selected-fault app) (svc-fault-list-selected (%w-fault-list app)))
  (setf (ui-label-text (%w-fault-summary app))
        (if faults
            (format nil "~D pending interactive fault~:P — select a fault and invoke a recovery restart"
                    (length faults))
            "No pending faults — all supervised services are healthy"))
  ;; Update Generations tab
  (let* ((backend (svc-app-backend app))
         (systemd-p (or (typep backend 'systemd-backend)
                        (and (typep backend 'mock-service-backend)
                             (eq (mock-backend-mode backend) :systemd))))
         (note (cond (problem problem)
                     (cli "No installed generations")
                     (systemd-p "No local LILAC generation provider. Browse remote generations on the right.")
                     (t "No lilac-init generations found for this host."))))
    (dolist (id '(:svc-gen-activate :svc-gen-confirm :svc-gen-rollback))
      (let ((button (ui-find-node (ui-app-root app) id)))
        (when button (setf (ui-enabled-p button) (not (null generations))))))
    (let ((verify (ui-find-node (ui-app-root app) :svc-gen-verify)))
      (when verify (setf (ui-enabled-p verify) (and (eq cli :world) (not (null generations))))))
    (svc-gen-list-rebuild-cache (%w-gen-list app) generations :empty-note note)
    (setf (svc-app-selected-generation app) (svc-gen-list-selected (%w-gen-list app)))
    (setf (ui-label-text (%w-gen-summary app))
          (cond
            (problem problem)
            (cli (format nil "~D installed generations" (length generations)))
            (generations
             (format nil "~D lilac-init generation~:P — Activate Trial, Confirm Healthy, or Rollback"
                     (length generations)))
            (systemd-p "Browse only")
            (t "No generations recorded yet")))))

;;; ---------------------------------------------------------------------------
;;; 7. Public App Actions & Commands
;;; ---------------------------------------------------------------------------

(defun svc-app-refresh (app)
  "Refresh services, ping telemetry, faults, generations, and logs from APP's active backend."
  (let ((backend (svc-app-backend app)))
    (when backend
      (cond
        ((%svc-sync-p app)
         (let ((ping (svc-ping backend))
               (svcs (svc-list-services backend))
               (faults (svc-list-faults backend))
               (gens (svc-list-generations backend)))
           (%svc-apply-snapshot app ping svcs faults gens)
           (%svc-set-footer app (format nil "Refreshed ~D services (~A)"
                                        (length svcs) (svc-backend-label backend)))))
        (t
         (let ((seq (incf (%svc-refresh-seq app)))
               (inbox (%svc-inbox app)))
           (%svc-set-footer app (format nil "Refreshing ~A..." (svc-backend-label backend)))
           (async:submit-async-job
            (lambda ()
              (let ((ping (svc-ping backend))
                    (svcs (svc-list-services backend))
                    (faults (svc-list-faults backend)))
                (multiple-value-bind (gens cli problem) (herb-local-snapshot backend)
                  (async:channel-post inbox (list :snapshot seq ping svcs faults gens cli problem)))))
            :name "service-manager-refresh"))))))
  app)

(defun svc-app-switch-backend (app choice &key backend)
  "Switch APP to backend CHOICE (:AUTO, :LILAC-INIT, :SYSTEMD-USER, :SYSTEMD-SYSTEM, :MOCK) or explicit BACKEND."
  (let ((resolved (or backend (detect-service-backend :prefer choice))))
    ;; Discard pending snapshots and selection before switching generation providers.
    (incf (%svc-refresh-seq app))
    (svc-gen-list-rebuild-cache (%w-gen-list app) nil)
    (setf (%generation-cli app) nil
          (svc-app-selected-generation app) nil
          (svc-app-backend-choice app) choice
          (svc-app-backend app) resolved)
    (when (%w-backend-btn app)
      (setf (ui-value (%w-backend-btn app)) choice))
    (svc-app-cancel-power-action app)
    (svc-app-refresh app)
    resolved))

(defun svc-app-select-tab (app tab)
  "Switch APP's active subview tab to :SERVICES, :FAULTS, or :GENERATIONS."
  (let ((idx (case tab (:services 0) (:faults 1) (:generations 2) (otherwise 0))))
    (setf (svc-app-tab app) (nth idx '(:services :faults :generations)))
    (when (%w-tab-bar app) (setf (ui-value (%w-tab-bar app)) (svc-app-tab app)))
    (when (%w-deck app) (setf (ui-selected-index (%w-deck app)) idx))
    (when (and (= idx 2) (%herb-start app)) (funcall (%herb-start app)))
    (svc-app-tab app)))

(defun svc-app-select-filter (app filter)
  "Switch APP's service filter chip to :CORE, :ALL, :RUNNING, or :FAILED."
  (setf (svc-app-filter app) filter)
  (when (%w-filter-bar app) (setf (ui-value (%w-filter-bar app)) filter))
  (%svc-apply-filter-and-list app)
  filter)

(defun svc-app-set-search (app query)
  "Update APP's live service search query string and re-filter the service list."
  (setf (svc-app-search-query app) (or query ""))
  (%svc-apply-filter-and-list app)
  (svc-app-search-query app))

(defmethod win:app-title ((app service-manager-app))
  "Service Manager")

(defun %svc-scroll-selection-into-view (app)
  (let ((scroll (%w-svc-scroll app))
        (listw (%w-svc-list app)))
    (when (and scroll listw (>= (svc-list-selected-index listw) 0))
      (let* ((idx (svc-list-selected-index listw))
             (row-top (* idx +svc-row-h+))
             (row-bot (+ row-top +svc-row-h+))
             (vh (max 1 (- (ui-h scroll) 16)))
             (sy (ui-scroll-y scroll)))
        (cond
          ((< row-top sy)
           (ui-scroll-to scroll :y row-top))
          ((> row-bot (+ sy vh))
           (ui-scroll-to scroll :y (max 0 (- row-bot vh)))))))))

(defun svc-app-select-service (app service)
  "Select SERVICE in APP, updating the inspector and loading its log tail."
  (setf (svc-app-selected-service app) service)
  (when (and service (%w-svc-list app))
    (let* ((rows (svc-list-rows (%w-svc-list app)))
           (pos (position (service-name service) rows
                          :key (lambda (r) (service-name (srow-service r)))
                          :test #'string-equal)))
      (when pos
        (setf (svc-list-selected-index (%w-svc-list app)) pos)
        (ui-invalidate (%w-svc-list app))
        (%svc-scroll-selection-into-view app))))
  (%svc-fetch-logs-for-selected app)
  service)

(defun svc-app-service-action (app action)
  "Invoke lifecycle ACTION (:START, :STOP, :RESTART, :ENABLE, :DISABLE, or :TOGGLE-ENABLE) on APP's selected service."
  (let ((s (svc-app-selected-service app))
        (backend (svc-app-backend app)))
    (unless (and s backend)
      (%svc-set-footer app "No service selected.")
      (return-from svc-app-service-action (values nil "No service selected")))
    (let* ((eff-action (if (eq action :toggle-enable)
                           (if (service-enabled-p s) :disable :enable)
                           action))
           (sname (service-name s)))
      (flet ((run-op ()
               (ecase eff-action
                 (:start   (svc-start backend sname))
                 (:stop    (svc-stop backend sname))
                 (:restart (svc-restart backend sname))
                 (:enable  (svc-enable backend sname))
                 (:disable (svc-disable backend sname)))))
        (cond
          ((%svc-sync-p app)
           (multiple-value-bind (ok msg) (run-op)
             (svc-app-refresh app)
             (%svc-set-footer app (or msg (if ok "OK" "Failed")))
             (values ok msg)))
          (t
           (let ((inbox (%svc-inbox app)))
             (%svc-set-footer app (format nil "Running ~(~A~) on ~A..." eff-action sname))
             (async:submit-async-job
              (lambda ()
                (multiple-value-bind (ok msg) (run-op)
                  (async:channel-post inbox (list :action-done ok msg t))))
              :name "service-manager-action")
             (values t "Dispatched"))))))))

(defun svc-app-invoke-fault-restart (app restart-sym &optional fault)
  "Invoke RESTART-SYM (:RETRY-SERVICE, :DISABLE-SERVICE, :MARK-FAILED) on FAULT (defaulting to selected fault)."
  (let ((f (or fault (svc-app-selected-fault app)))
        (backend (svc-app-backend app)))
    (unless (and f backend)
      (%svc-set-footer app "No pending fault selected.")
      (return-from svc-app-invoke-fault-restart (values nil "No fault selected")))
    (let ((fid (fault-id f)))
      (cond
        ((%svc-sync-p app)
         (multiple-value-bind (ok msg) (svc-invoke-restart backend fid restart-sym)
           (svc-app-refresh app)
           (%svc-set-footer app (or msg (if ok "Fault resolved" "Restart failed")))
           (values ok msg)))
        (t
         (let ((inbox (%svc-inbox app)))
           (%svc-set-footer app (format nil "Invoking ~(~A~) on fault #~A..." restart-sym fid))
           (async:submit-async-job
            (lambda ()
              (multiple-value-bind (ok msg) (svc-invoke-restart backend fid restart-sym)
                (async:channel-post inbox (list :action-done ok msg t))))
            :name "service-manager-fault-restart")
           (values t "Dispatched")))))))

(defun svc-app-generation-action (app action &optional gen)
  "Run generation ACTION (:ACTIVATE, :CONFIRM, :VERIFY or :ROLLBACK) on GEN (defaulting to selected generation)."
  (let ((g (or gen (svc-app-selected-generation app)))
        (backend (svc-app-backend app)))
    (unless (and g backend)
      (%svc-set-footer app "No generation selected.")
      (return-from svc-app-generation-action (values nil "No generation selected")))
    (let ((slot (generation-slot g))
          (id (generation-id g))
          (cli (%generation-cli app)))
      (when (and (eq action :verify) (not (and (eq slot :desktop) (eq cli :world))))
        (%svc-set-footer app "Select an installed desktop world to verify")
        (return-from svc-app-generation-action (values nil "No desktop world selected")))
      (flet ((run-op ()
               (when cli
                 (return-from run-op (herb-local-action action slot id (generation-active-p g))))
               (ecase action
                 (:activate (svc-activate-generation backend slot id :trial t))
                 (:confirm  (svc-confirm-generation backend slot))
                 (:rollback (svc-rollback-generation backend slot :id (unless (generation-active-p g) id))))))
        (cond
          ((%svc-sync-p app)
           (multiple-value-bind (ok msg) (run-op)
             (svc-app-refresh app)
             (%svc-set-footer app (or msg (if ok "OK" "Failed")))
             (values ok msg)))
          (t
           (let ((inbox (%svc-inbox app)))
             (%svc-set-footer app (format nil "Running generation ~(~A~) on ~(~A~)..." action slot))
             (async:submit-async-job
              (lambda ()
                (multiple-value-bind (ok msg) (run-op)
                  (async:channel-post inbox (list :action-done ok msg t))))
              :name "service-manager-generation")
             (values t "Dispatched"))))))))

(defun svc-app-arm-power-action (app action)
  "Arm 2-step confirmation banner for destructive power ACTION, or execute :LOCK immediately."
  (validate-power-action action)
  (if (eq action :lock)
      (multiple-value-bind (ok msg) (svc-system-power (svc-app-backend app) :lock)
        (%svc-set-footer app (or msg (if ok "Locked" "Lock failed")))
        (values ok msg))
      (progn
        (setf (svc-app-pending-power-action app) action)
        (when (%w-power-banner-lbl app)
          (setf (ui-label-text (%w-power-banner-lbl app))
                (format nil "CONFIRM SYSTEM ~A? Click [Confirm ~A] to proceed or [Cancel] to abort."
                        (string-upcase (%power-action-label action))
                        (%power-action-label action))))
        (when (%w-power-confirm-btn app)
          (setf (ui-label-text (%w-power-confirm-btn app))
                (format nil "Confirm ~A" (%power-action-label action))))
        (when (%w-power-banner app)
          (setf (ui-visible-p (%w-power-banner app)) t))
        (%svc-set-footer app (format nil "Armed power action: ~A — confirm or cancel." (%power-action-label action)))
        (values t :armed))))

(defun svc-app-cancel-power-action (app)
  "Dismiss any armed destructive power confirmation banner without executing an action."
  (let ((was (svc-app-pending-power-action app)))
    (setf (svc-app-pending-power-action app) nil)
    (when (%w-power-banner app)
      (setf (ui-visible-p (%w-power-banner app)) nil))
    (when was
      (%svc-set-footer app (format nil "Cancelled ~A." (%power-action-label was))))
    was))

(defun svc-app-confirm-power-action (app)
  "Execute the currently armed destructive power action on APP's backend and disarm the banner."
  (let ((action (svc-app-pending-power-action app))
        (backend (svc-app-backend app)))
    (unless action
      (return-from svc-app-confirm-power-action (values nil "No power action armed")))
    (setf (svc-app-pending-power-action app) nil)
    (when (%w-power-banner app)
      (setf (ui-visible-p (%w-power-banner app)) nil))
    (multiple-value-bind (ok msg) (svc-system-power backend action)
      (%svc-set-footer app (or msg (format nil "~A dispatched" (%power-action-label action))))
      (values ok msg))))

(defun %svc-current-presentation (app)
  (case (svc-app-tab app)
    (:faults      (or (svc-app-selected-fault app) (svc-app-selected-service app)))
    (:generations (or (svc-app-selected-generation app) (svc-app-selected-service app)))
    (otherwise    (svc-app-selected-service app))))

(defun svc-app-inspect (app)
  "Open the Generix Object Inspector on the currently selected service, fault, or generation."
  (let ((obj (%svc-current-presentation app)))
    (when obj
      (%inspect-service-object obj)
      (%svc-set-footer app (format nil "Inspecting ~A" (nth-value 1 (present-object obj))))
      obj)))

(defun svc-app-send-to-agent (app)
  "Dispatch the currently selected service, fault, or generation to the Agent Desk via PRESENT-TO-AGENT."
  (let ((obj (%svc-current-presentation app)))
    (when obj
      (agent:present-to-agent obj :detail-level :standard)
      (%svc-set-footer app (format nil "Sent ~A to Agent Desk" (nth-value 1 (present-object obj))))
      obj)))

(defun svc-app-open-workbench-logs (app)
  "Open Super-Workbench in Logs mode for live lilac-logd inspection."
  (let* ((pkg (find-package :generix.workbench))
         (cmd (and pkg (find-symbol "OPEN-WORKBENCH-LOGS" pkg))))
    (cond
      ((and cmd (find-command cmd))
       (ignore-errors (invoke-command cmd (svc-app-selected-service app)))
       (%svc-set-footer app "Opened Super-Workbench Logs")
       t)
      ((find-command 'open-workbench)
       (ignore-errors (invoke-command 'open-workbench nil))
       (%svc-set-footer app "Opened Super-Workbench")
       t)
      (t
       (%svc-set-footer app "Super-Workbench Logs command unavailable")
       nil))))

;;; ---------------------------------------------------------------------------
;;; 8. Async Mailbox Poller (Strictly 0 B When Idle)
;;; ---------------------------------------------------------------------------

(defun %svc-drain-inbox (app)
  (let ((msgs (async:channel-drain (%svc-inbox app))))
    (when msgs
      (let ((changed nil))
        (dolist (msg msgs)
          (case (first msg)
            (:herbarium (funcall (second msg)) (setf changed t))
            (:snapshot
             (destructuring-bind (_ seq ping svcs faults gens &optional cli problem) msg
               (declare (ignore _))
               (when (= seq (%svc-refresh-seq app))
                 (%svc-apply-snapshot app ping svcs faults gens cli problem)
                 (%svc-set-footer app (format nil "Loaded ~D services (~A)"
                                              (length svcs) (svc-backend-label (svc-app-backend app))))
                 (setf changed t))))
            (:logs
             (destructuring-bind (_ seq sname lines) msg
               (declare (ignore _))
               (when (and (= seq (%svc-log-seq app))
                          (svc-app-selected-service app)
                          (string-equal sname (service-name (svc-app-selected-service app))))
                 (setf (svc-app-logs app) lines)
                 (svc-log-view-set-lines (%w-log-view app) lines)
                 (%svc-update-inspector app)
                 (setf changed t))))
            (:action-done
             (destructuring-bind (_ ok msg refresh-p) msg
               (declare (ignore _))
               (when (and ok refresh-p) (svc-app-refresh app))
               (%svc-set-footer app (or msg (if ok "Operation succeeded" "Operation failed")))
               (setf changed t)))))
        changed))))

(defun poll-service-manager (session)
  "Session poller draining async Service Manager worker mailboxes. Allocates 0 B when idle."
  (when *active-service-manager-apps*
    (dolist (app *active-service-manager-apps*)
      (when (and (not (%svc-closed-p app))
                 (symbol-value (%svc-inbox app)))
        (when (%svc-drain-inbox app)
          (dolist (w (session:session-native-windows session))
            (when (eq app (win:native-window-app w))
              (setf (win:native-window-dirty-p w) t)
              (return))))))))

(defmethod win:app-window-closing :after ((app service-manager-app) win)
  (setf (%svc-closed-p app) t
        *active-service-manager-apps* (remove app *active-service-manager-apps*))
  (when (eq win *service-manager-window*)
    (setf *service-manager-window* nil))
  (unless *active-service-manager-apps*
    (session:unregister-session-poller :service-manager)))

;;; ---------------------------------------------------------------------------
;;; 9. Retained Widget Tree Construction & Keyboard Navigation
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app service-manager-app) &key)
  (unless (svc-app-backend app)
    (setf (svc-app-backend app)
          (or *initial-service-backend* *service-backend*
              (detect-service-backend :prefer (svc-app-backend-choice app)))))
  (let* (;; Top header bar: Backend switcher, LED + status pill, Refresh, Power strip
         (backend-btn (make-instance 'ui-cycle-button
                        :id :svc-backend-btn
                        :prefix "Backend: "
                        :options +backend-choice-options+
                        :value (svc-app-backend-choice app)
                        :hint "Cycle backend (Auto / lilac-init / systemd User / systemd System / Mock) [b]"
                        :on-change (lambda (btn val)
                                     (declare (ignore btn))
                                     (svc-app-switch-backend app val))))
         (status-led (make-instance 'ui-status-led :id :svc-status-led :state :muted :size 9))
         (status-pill (make-instance 'ui-badge
                        :id :svc-status-pill
                        :surface :sunken-well
                        :color-role :ok
                        :caption "INITIALIZING..."
                        :weight 1
                        :hint "Live service supervisor status"))
         (refresh-btn (ui-btn "Refresh" (lambda () (svc-app-refresh app))
                              :id :svc-refresh-btn :hint "Refresh services, faults & generations [r]"))
         (lock-btn (ui-btn "Lock" (lambda () (svc-app-arm-power-action app :lock))
                           :id :svc-pwr-lock :hint "Lock desktop session"))
         (suspend-btn (ui-btn "Suspend" (lambda () (svc-app-arm-power-action app :suspend))
                              :id :svc-pwr-suspend :hint "Suspend machine (requires confirmation)"))
         (reboot-btn (ui-btn "Reboot" (lambda () (svc-app-arm-power-action app :reboot))
                             :id :svc-pwr-reboot :hint "Reboot machine (2-click confirmation)"))
         (poweroff-btn (ui-btn "Poweroff" (lambda () (svc-app-arm-power-action app :poweroff))
                               :id :svc-pwr-poweroff :hint "Power off machine (2-click confirmation)"))
         (header-bar (make-instance 'ui-hstack :raised-p t :gap 5 :padding 4
                       :children (list backend-btn status-led status-pill
                                       refresh-btn
                                       (make-instance 'ui-label :text "|" :color-role :muted :font :mono-small)
                                       lock-btn suspend-btn reboot-btn poweroff-btn)))
         ;; Inline 2-click destructive power confirmation banner (hidden by default!)
         (pwr-banner-lbl (make-instance 'ui-label
                           :id :svc-pwr-banner-lbl :font :ui-bold :color-role :err
                           :text "" :weight 1))
         (pwr-confirm-btn (ui-btn "Confirm" (lambda () (svc-app-confirm-power-action app))
                                  :id :svc-pwr-confirm-btn :primary t
                                  :hint "Execute armed power transition"))
         (pwr-cancel-btn (ui-btn "Cancel" (lambda () (svc-app-cancel-power-action app))
                                 :id :svc-pwr-cancel-btn :hint "Abort armed power transition [Esc]"))
         (power-banner (make-instance 'ui-hstack :id :svc-pwr-banner :well-p t :gap 6 :padding 5
                         :visible-p nil
                         :children (list (make-instance 'ui-status-led :state :err :size 9)
                                         pwr-banner-lbl pwr-confirm-btn pwr-cancel-btn)))
         ;; Subview Tab Bar (1 / 2 / 3)
         (tab-bar (make-instance 'ui-segmented-bar
                    :id :svc-tab-bar
                    :options +subview-tab-options+
                    :value (svc-app-tab app)
                    :min-w 420
                    :hint "Switch subview: Services [1], Faults & Restarts [2], Generations [3]"
                    :on-change (lambda (bar val)
                                 (declare (ignore bar))
                                 (svc-app-select-tab app val))))
         (tab-strip (make-instance 'ui-hstack :gap 6 :padding 2
                      :children (list tab-bar)))
         ;; --- Tab 1: Services ---
         (filter-bar (make-instance 'ui-segmented-bar
                       :id :svc-filter-bar
                       :options +service-filter-options+
                       :value (svc-app-filter app)
                       :min-w 416
                       :hint "Filter services (Core Desktop / All / Running / Failed)"
                       :on-change (lambda (bar val)
                                    (declare (ignore bar))
                                    (svc-app-select-filter app val))))
         (search-in (make-instance 'ui-text-input
                      :id :svc-search-input
                      :min-w 160 :weight 1 :value ""
                      :on-change (lambda (inp val)
                                   (declare (ignore inp))
                                   (svc-app-set-search app val))))
         (clear-btn (ui-btn "Clear" (lambda ()
                                      (setf (ui-value search-in) "")
                                      (svc-app-set-search app ""))
                            :id :svc-search-clear :hint "Clear search query"))
         (filter-strip (make-instance 'ui-hstack :gap 5 :padding 2
                         :children (list filter-bar
                                         (make-instance 'ui-label :text "/" :font :mono-bold)
                                         search-in clear-btn)))
         (svc-list (make-instance 'svc-list-view
                     :id :svc-list-view
                     :on-select (lambda (s) (svc-app-select-service app s))))
         (svc-scroll (make-instance 'ui-scroll-view
                       :id :svc-list-scroll :well-p t :shrink-p t :weight 1
                       :children (list svc-list)))
         (left-pane (make-instance 'ui-vstack :gap 4 :padding 2 :min-w 360
                      :children (list svc-scroll)))
         ;; Right inspector & log tail
         (det-name (make-instance 'ui-label :id :svc-det-name :font :ui-bold :color-role :well
                     :text "No service selected" :weight 1))
         (det-state-badge (make-instance 'ui-badge :id :svc-det-badge :surface :pill
                            :color-role :muted :caption "--"))
         (det-meta (make-instance 'ui-label :id :svc-det-meta :font :mono-small :color-role :num :text ""))
         (det-desc (make-instance 'ui-wrapped-label :id :svc-det-desc :font :ui :color-role :well :text ""))
         (det-deps (make-instance 'ui-label :id :svc-det-deps :font :mono-small :color-role :kw :text ""))
         (det-card (make-instance 'ui-vstack :well-p t :gap 3 :padding 6
                     :children (list (make-instance 'ui-hstack :gap 6 :padding 0
                                       :children (list det-name det-state-badge))
                                     det-meta det-desc det-deps)))
         (btn-enable (ui-btn "Enable" (lambda () (svc-app-service-action app :toggle-enable))
                             :id :svc-btn-enable :hint "Enable or disable service autostart"))
         (svc-actions (make-instance 'ui-hstack :gap 4 :padding 0
                        :children (list (ui-btn "Start" (lambda () (svc-app-service-action app :start))
                                                :id :svc-btn-start :primary t :hint "Start selected service")
                                        (ui-btn "Stop" (lambda () (svc-app-service-action app :stop))
                                                :id :svc-btn-stop :hint "Stop selected service")
                                        (ui-btn "Restart" (lambda () (svc-app-service-action app :restart))
                                                :id :svc-btn-restart :hint "Restart selected service")
                                        btn-enable
                                        (ui-btn "Inspect" (lambda () (svc-app-inspect app))
                                                :id :svc-btn-inspect :hint "Inspect CLOS presentation [i]")
                                        (ui-btn "Agent" (lambda () (svc-app-send-to-agent app))
                                                :id :svc-btn-agent :hint "Send context to Agent Desk [a]")
                                        (ui-btn "Workbench Logs" (lambda () (svc-app-open-workbench-logs app))
                                                :id :svc-btn-wb-logs :hint "Open Super-Workbench Logs [l]"))))
         (log-hdr (make-instance 'ui-label :id :svc-log-hdr :font :mono-small :color-role :kw
                    :text "RECENT LOGS"))
         (log-view (make-instance 'svc-log-view :id :svc-log-view))
         (log-scroll (make-instance 'ui-scroll-view :id :svc-log-scroll :well-p t :shrink-p t :weight 1
                       :children (list log-view)))
         (right-pane (make-instance 'ui-vstack :gap 5 :padding 2 :min-w 420
                       :children (list det-card svc-actions
                                       (make-instance 'ui-hstack :well-p t :padding 4 :gap 4
                                         :children (list log-hdr))
                                       log-scroll)))
         (svc-split (make-instance 'ui-split-pane :orientation :horizontal
                      :ratio 0.46f0 :preserve-ratio-p t :weight 1
                      :children (list left-pane right-pane)))
         (tab-services (make-instance 'ui-vstack :gap 4 :padding 2 :weight 1
                         :children (list filter-strip svc-split)))
         ;; --- Tab 2: Faults & Restarts ---
         (fault-summary (make-instance 'ui-label :id :svc-fault-summary :font :mono-small :color-role :warn
                          :text "Pending interactive faults" :weight 1))
         (fault-actions (make-instance 'ui-hstack :gap 4 :padding 2
                          :children (list fault-summary
                                          (ui-btn "Retry Service"
                                                  (lambda () (svc-app-invoke-fault-restart app :retry-service))
                                                  :id :svc-fault-retry :primary t
                                                  :hint "Invoke :RETRY-SERVICE restart on selected fault")
                                          (ui-btn "Disable Service"
                                                  (lambda () (svc-app-invoke-fault-restart app :disable-service))
                                                  :id :svc-fault-disable
                                                  :hint "Invoke :DISABLE-SERVICE restart on selected fault")
                                          (ui-btn "Mark Failed"
                                                  (lambda () (svc-app-invoke-fault-restart app :mark-failed))
                                                  :id :svc-fault-mark-failed
                                                  :hint "Invoke :MARK-FAILED restart on selected fault")
                                          (ui-btn "Inspect" (lambda () (svc-app-inspect app))
                                                  :id :svc-fault-inspect :hint "Inspect fault presentation [i]")
                                          (ui-btn "Agent" (lambda () (svc-app-send-to-agent app))
                                                  :id :svc-fault-agent :hint "Send fault to Agent Desk [a]"))))
         (fault-list (make-instance 'svc-fault-list-view
                       :id :svc-fault-list
                       :on-select (lambda (f) (setf (svc-app-selected-fault app) f))))
         (fault-scroll (make-instance 'ui-scroll-view :id :svc-fault-scroll :well-p t :shrink-p t :weight 1
                         :children (list fault-list)))
         (tab-faults (make-instance 'ui-vstack :gap 4 :padding 2 :weight 1
                       :children (list fault-actions fault-scroll)))
         ;; --- Tab 3: Generations ---
         (gen-summary (make-instance 'ui-label :id :svc-gen-summary :font :mono-small :color-role :kw
                        :text "lilac-init per-slot generations" :weight 1))
         (gen-actions (make-instance 'ui-hstack :gap 4 :padding 2
                        :children (list gen-summary
                                        (ui-btn "Activate Trial"
                                                (lambda () (svc-app-generation-action app :activate))
                                                :id :svc-gen-activate
                                                :hint "Activate selected generation in trial mode")
                                        (ui-btn "Confirm Healthy"
                                                (lambda () (svc-app-generation-action app :confirm))
                                                :id :svc-gen-confirm :primary t
                                                :hint "Promote active/trial generation to KNOWN-GOOD")
                                        (ui-btn "Rollback"
                                                (lambda () (svc-app-generation-action app :rollback))
                                                :id :svc-gen-rollback
                                                :hint "Roll slot back to KNOWN-GOOD or selected generation")
                                        (ui-btn "Verify" (lambda () (svc-app-generation-action app :verify))
                                                :id :svc-gen-verify :enabled-p nil
                                                :hint "Check installed files against the saved digest")
                                        (ui-btn "Inspect" (lambda () (svc-app-inspect app))
                                                :id :svc-gen-inspect :hint "Inspect generation presentation [i]")
                                        (ui-btn "Agent" (lambda () (svc-app-send-to-agent app))
                                                :id :svc-gen-agent :hint "Send generation to Agent Desk [a]"))))
         (gen-list (make-instance 'svc-generation-list-view
                     :id :svc-gen-list
                     :on-select (lambda (g) (setf (svc-app-selected-generation app) g))))
         (gen-scroll (make-instance 'ui-scroll-view :id :svc-gen-scroll :well-p t :shrink-p t :weight 1
                       :children (list gen-list)))
         (remote (multiple-value-bind (panel start)
                     (herb-panel (%svc-inbox app) (lambda () (svc-app-refresh app))
                                 (lambda () (not (typep (svc-app-backend app) 'mock-service-backend))))
                   (setf (%herb-start app) start)
                   panel))
         (comparison (make-instance 'ui-split-pane :orientation :horizontal
                       :ratio 0.48f0 :preserve-ratio-p t :weight 1
                       :children (list gen-scroll remote)))
         (tab-generations (make-instance 'ui-vstack :gap 4 :padding 2 :weight 1
                            :children (list gen-actions comparison)))
         ;; Deck & Footer
         (deck (make-instance 'ui-deck :id :svc-deck :selected-index 0 :weight 1
                 :children (list tab-services tab-faults tab-generations)))
         (footer-status (make-instance 'ui-label :id :svc-footer-status :font :mono-small :color-role :well
                          :text "Ready" :weight 1))
         (footer-keys (make-instance 'ui-label :font :mono-small :color-role :muted
                        :text "[1-3] Tabs  [j/k] Nav  [/] Search  [r] Refresh  [b] Backend  [i] Inspect  [a] Agent"))
         (footer-bar (make-instance 'ui-readout-strip :padding 4 :gap 8
                       :children (list footer-status footer-keys)))
         (root-stack (make-instance 'ui-vstack :gap 4 :padding 4
                       :children (list header-bar power-banner tab-strip deck footer-bar))))
    (setf (%w-backend-btn app) backend-btn
          (%w-status-led app) status-led
          (%w-status-pill app) status-pill
          (%w-power-banner app) power-banner
          (%w-power-banner-lbl app) pwr-banner-lbl
          (%w-power-confirm-btn app) pwr-confirm-btn
          (%w-tab-bar app) tab-bar
          (%w-deck app) deck
          (%w-filter-bar app) filter-bar
          (%w-search-input app) search-in
          (%w-svc-list app) svc-list
          (%w-svc-scroll app) svc-scroll
          (%w-det-name app) det-name
          (%w-det-state-badge app) det-state-badge
          (%w-det-meta app) det-meta
          (%w-det-desc app) det-desc
          (%w-det-deps app) det-deps
          (%w-btn-enable app) btn-enable
          (%w-log-hdr app) log-hdr
          (%w-log-view app) log-view
          (%w-fault-summary app) fault-summary
          (%w-fault-list app) fault-list
          (%w-gen-summary app) gen-summary
          (%w-gen-list app) gen-list
          (%w-footer-status app) footer-status)
    (ui-attach (ui-app-root app) root-stack)
    (pushnew app *active-service-manager-apps*)
    (session:register-session-poller :service-manager 'poll-service-manager)
    (svc-app-select-tab app (svc-app-tab app))
    (svc-app-refresh app)
    (ui-focus (ui-app-root app) svc-list)))

(defun %svc-move-selection (app delta)
  (case (svc-app-tab app)
    (:services
     (let* ((w (%w-svc-list app))
            (n (length (svc-list-rows w))))
       (when (plusp n)
         (let ((next (max 0 (min (1- n) (+ (svc-list-selected-index w) delta)))))
           (svc-list-select-index w next :notify t)
           t))))
    (:faults
     (let* ((w (%w-fault-list app))
            (n (length (svc-fault-rows w))))
       (when (plusp n)
         (let ((next (max 0 (min (1- n) (+ (svc-fault-selected-index w) delta)))))
           (setf (svc-fault-selected-index w) next
                 (svc-app-selected-fault app) (svc-fault-list-selected w))
           (ui-invalidate w)
           t))))
    (:generations
     (let* ((w (%w-gen-list app))
            (n (length (svc-gen-rows w))))
       (when (plusp n)
         (let ((next (max 0 (min (1- n) (+ (svc-gen-selected-index w) delta)))))
           (setf (svc-gen-selected-index w) next
                 (svc-app-selected-generation app) (svc-gen-list-selected w))
           (ui-invalidate w)
           t))))))

(defmethod win:app-handle-key ((app service-manager-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    ;; Escape exits search box or cancels armed power banner
    (when (and (= state 1) (= ks #xff1b) (zerop (logand mods #x4c)))
      (when (svc-app-pending-power-action app)
        (svc-app-cancel-power-action app)
        (return-from win:app-handle-key t))
      (when (eq focused (%w-search-input app))
        (ui-focus root (%w-svc-list app))
        (return-from win:app-handle-key t)))
    ;; Let ui-text-input handle keys while typing search
    (when (typep focused 'ui-text-input)
      (return-from win:app-handle-key (call-next-method)))
    ;; Keyboard-first shortcuts (no Ctrl/Alt/Super modifiers)
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (cond
        ((= ks #x31) (svc-app-select-tab app :services) (ui-play-sound :click) (return-from win:app-handle-key t))
        ((= ks #x32) (svc-app-select-tab app :faults) (ui-play-sound :click) (return-from win:app-handle-key t))
        ((= ks #x33) (svc-app-select-tab app :generations) (ui-play-sound :click) (return-from win:app-handle-key t))
        ((= ks #x2f) ; '/' -> focus search input on Services tab
         (svc-app-select-tab app :services)
         (ui-focus root (%w-search-input app))
         (return-from win:app-handle-key t))
        ((or (= ks #x6a) (= ks #xff54)) ; j / Down
         (%svc-move-selection app 1)
         (return-from win:app-handle-key t))
        ((or (= ks #x6b) (= ks #xff52)) ; k / Up
         (%svc-move-selection app -1)
         (return-from win:app-handle-key t))
        ((= ks #x72) ; r -> Refresh
         (svc-app-refresh app)
         (ui-play-sound :click)
         (return-from win:app-handle-key t))
        ((= ks #x62) ; b -> Cycle backend
         (let* ((opts (mapcar #'car +backend-choice-options+))
                (cur (or (position (svc-app-backend-choice app) opts) 0))
                (next (nth (mod (1+ cur) (length opts)) opts)))
           (svc-app-switch-backend app next)
           (ui-play-sound :click))
         (return-from win:app-handle-key t))
        ((= ks #x69) ; i -> Inspect
         (svc-app-inspect app)
         (return-from win:app-handle-key t))
        ((= ks #x61) ; a -> Agent
         (svc-app-send-to-agent app)
         (return-from win:app-handle-key t))
        ((= ks #x6c) ; l -> Open Workbench Logs
         (svc-app-open-workbench-logs app)
         (return-from win:app-handle-key t))))
    (call-next-method)))

;;; ---------------------------------------------------------------------------
;;; 10. Application Registration & Commands
;;; ---------------------------------------------------------------------------

(define-application service-manager (:title "Service Manager" :default-activity :ops)
  "Pluggable Service & System Manager for lilac-init and systemd with interactive faults, generations, logs, and safe power controls."
  (let* ((choice (or *initial-backend-choice* :auto))
         (backend (or *initial-service-backend* *service-backend*
                      (detect-service-backend :prefer choice))))
    (make-instance 'service-manager-app
      :backend backend
      :backend-choice choice)))

(defun open-service-manager (&key backend (backend-choice :auto))
  "Open or focus the native Service & System Manager window."
  (let ((s (and (boundp 'session:*active-session*) session:*active-session*)))
    (when s
      (let ((eng (session:session-engine s))
            (win *service-manager-window*))
        (unless (and win (win:native-window-live-p win)
                     (member win (session:session-native-windows s)))
          (let ((*initial-service-backend* backend)
                (*initial-backend-choice* (or backend-choice (if (typep backend 'mock-service-backend) :mock :auto))))
            (setf win (win:launch-application 'service-manager eng)
                  *service-manager-window* win)
            (push win (session:session-native-windows s))))
        (when (and win (win:native-window-live-p win))
          (let ((app (win:native-window-app win)))
            (when (and backend (not (eq backend (svc-app-backend app))))
              (svc-app-switch-backend app (or backend-choice :mock) :backend backend)))
          (invoke-command 'focus-window (win:window-entry win))
          win)))))

(define-command generix.front-panel::open-service-manager ((object presentation-object)) ()
  "Open or focus the native Service & System Manager."
  (declare (ignore object))
  (open-service-manager))
