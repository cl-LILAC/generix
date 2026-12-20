;;;; Generix Weather — Zero-alloc procedural HiDPI condition glyphs, Top Strip /
;;;; Front Panel bar widget (:weather), and retained compact popover card.

(in-package #:generix.weather)

;;; ---------------------------------------------------------------------------
;;; 1. Procedural HiDPI Condition Glyphs (0 B Steady-State Allocation)
;;; ---------------------------------------------------------------------------

(defun %paint-cloud (canvas cx cy r body-col outline-col)
  (declare (type fixnum cx cy r))
  (let* ((r-main (max 2 (floor (* r 5) 10)))
         (r-side (max 2 (floor (* r 38) 100)))
         (r-right (max 2 (floor (* r 34) 100)))
         (base-y (+ cy (floor r 6)))
         (lx (- cx (floor (* r 45) 100)))
         (rx (+ cx (floor (* r 42) 100)))
         (top-y (- base-y (floor (* r 22) 100))))
    (declare (type fixnum r-main r-side r-right base-y lx rx top-y))
    ;; Subtle outline lobes first for crisp silhouette on both light and dark chrome
    (canvas-fill-disc canvas (- cx (floor r 10)) top-y (1+ r-main) outline-col)
    (canvas-fill-disc canvas lx base-y (1+ r-side) outline-col)
    (canvas-fill-disc canvas rx (+ base-y 1) (1+ r-right) outline-col)
    (canvas-fill-rect canvas lx (- base-y (floor r-side 3)) (max 2 (- rx lx)) (+ r-side 2) outline-col)
    ;; Cloud fill
    (canvas-fill-disc canvas (- cx (floor r 10)) top-y r-main body-col)
    (canvas-fill-disc canvas lx base-y r-side body-col)
    (canvas-fill-disc canvas rx (+ base-y 1) r-right body-col)
    (canvas-fill-rect canvas lx (- base-y (floor r-side 3)) (max 2 (- rx lx)) (1+ r-side) body-col)))

(defun %paint-sun (canvas cx cy r sun-col)
  (declare (type fixnum cx cy r))
  (let ((core (max 2 (floor (* r 48) 100)))
        (r0 (max 3 (floor (* r 68) 100)))
        (r1 (max 4 (floor (* r 96) 100)))
        (d0 (max 2 (floor (* r 48) 100)))
        (d1 (max 3 (floor (* r 72) 100))))
    (declare (type fixnum core r0 r1 d0 d1))
    (canvas-fill-disc canvas cx cy core sun-col)
    (canvas-draw-line canvas cx (- cy r0) cx (- cy r1) sun-col)
    (canvas-draw-line canvas cx (+ cy r0) cx (+ cy r1) sun-col)
    (canvas-draw-line canvas (- cx r0) cy (- cx r1) cy sun-col)
    (canvas-draw-line canvas (+ cx r0) cy (+ cx r1) cy sun-col)
    (when (>= r 7)
      (canvas-draw-line canvas (- cx d0) (- cy d0) (- cx d1) (- cy d1) sun-col)
      (canvas-draw-line canvas (+ cx d0) (- cy d0) (+ cx d1) (- cy d1) sun-col)
      (canvas-draw-line canvas (- cx d0) (+ cy d0) (- cx d1) (+ cy d1) sun-col)
      (canvas-draw-line canvas (+ cx d0) (+ cy d0) (+ cx d1) (+ cy d1) sun-col))))

(defun paint-weather-glyph (canvas icon-kind cx cy size theme &key (surface :well) bg-rgba)
  "Render a crisp, surface-aware procedural weather icon of diameter SIZE centered at (CX, CY) with 0 B consing."
  (declare (type fixnum cx cy size))
  (let* ((r (max 4 (floor size 2)))
         (sun-col (theme-role-color theme :warn surface))
         (cloud-col (theme-role-color theme (if (eq surface :well) :well :fg) surface))
         (muted-col (theme-role-color theme :muted surface))
         (rain-col (theme-role-color theme :accent surface))
         (bolt-col (theme-role-color theme :err surface))
         (outline-col (if (eq surface :well)
                          (theme-well-dim-bg theme)
                          (theme-hairline theme)))
         (cutout-bg (or bg-rgba
                        (if (eq surface :well)
                            (theme-well-base theme)
                            (theme-surface-0 theme)))))
    (declare (type fixnum r))
    (case icon-kind
      (:clear-day
       (%paint-sun canvas cx cy r sun-col))
      (:clear-night
       (let ((mr (max 3 (floor (* r 68) 100))))
         (canvas-fill-disc canvas (- cx 1) cy mr sun-col)
         (canvas-fill-disc canvas (+ cx (max 2 (floor mr 2))) (- cy (max 1 (floor mr 3)))
                           (max 2 (- mr 1)) cutout-bg)
         (when (>= r 7)
           (canvas-fill-rect canvas (+ cx (floor r 2)) (- cy (floor r 2)) 2 2 cloud-col)
           (canvas-fill-rect canvas (+ cx (floor (* r 7) 10)) (+ cy (floor r 4)) 1 1 cloud-col))))
      (:partly-cloudy
       (%paint-sun canvas (+ cx (floor r 3)) (- cy (floor r 3)) (max 4 (floor (* r 62) 100)) sun-col)
       (%paint-cloud canvas (- cx (floor r 8)) (+ cy (floor r 8)) (max 4 (floor (* r 82) 100))
                     cloud-col outline-col))
      (:cloudy
       (%paint-cloud canvas (+ cx (floor r 6)) (- cy (floor r 6)) (max 4 (floor (* r 72) 100))
                     muted-col outline-col)
       (%paint-cloud canvas (- cx (floor r 10)) (+ cy (floor r 10)) (max 4 (floor (* r 82) 100))
                     cloud-col outline-col))
      (:fog
       (%paint-cloud canvas cx (- cy (floor r 4)) (max 4 (floor (* r 74) 100)) cloud-col outline-col)
       (let ((bw (max 6 (floor (* size 7) 10)))
             (y0 (+ cy (floor r 4)))
             (step (max 2 (floor r 4))))
         (canvas-fill-rect canvas (- cx (floor bw 2)) y0 bw 1 muted-col)
         (canvas-fill-rect canvas (- cx (floor bw 2) -2) (+ y0 step) (max 4 (- bw 3)) 1 muted-col)
         (when (>= size 18)
           (canvas-fill-rect canvas (- cx (floor bw 2)) (+ y0 (* 2 step)) (max 4 (- bw 2)) 1 muted-col))))
      ((:drizzle :rain)
       (%paint-cloud canvas cx (- cy (floor r 4)) (max 4 (floor (* r 76) 100)) cloud-col outline-col)
       (let* ((y0 (+ cy (floor r 4)))
              (dy (max 3 (floor (* r (if (eq icon-kind :rain) 46 30)) 100)))
              (dx (max 1 (floor dy 2)))
              (span (max 3 (floor r 2))))
         (canvas-draw-line canvas (- cx span) y0 (- cx span dx) (+ y0 dy) rain-col)
         (canvas-draw-line canvas cx y0 (- cx dx) (+ y0 dy) rain-col)
         (canvas-draw-line canvas (+ cx span) y0 (- (+ cx span) dx) (+ y0 dy) rain-col)))
      (:snow
       (%paint-cloud canvas cx (- cy (floor r 4)) (max 4 (floor (* r 76) 100)) cloud-col outline-col)
       (let ((y0 (+ cy (floor r 3)))
             (y1 (+ cy (floor (* r 68) 100)))
             (span (max 3 (floor r 2)))
             (dot (if (>= size 24) 2 1)))
         (canvas-fill-disc canvas (- cx span) y0 dot cloud-col)
         (canvas-fill-disc canvas cx y1 dot cloud-col)
         (canvas-fill-disc canvas (+ cx span) y0 dot cloud-col)))
      (:storm
       (%paint-cloud canvas cx (- cy (floor r 4)) (max 4 (floor (* r 76) 100)) muted-col outline-col)
       (let ((y0 (+ cy (floor r 6)))
             (y1 (+ cy (floor (* r 48) 100)))
             (y2 (+ cy (floor (* r 86) 100)))
             (dx (max 2 (floor r 4))))
         (canvas-draw-line canvas (+ cx 1) y0 (- cx dx) y1 sun-col)
         (canvas-draw-line canvas (- cx dx) y1 (+ cx dx) y1 sun-col)
         (canvas-draw-line canvas (+ cx dx) y1 (- cx 1) y2 bolt-col)))
      (otherwise
       (%paint-cloud canvas cx cy r cloud-col outline-col)))))

;;; Retained UI widget wrapper for the procedural glyph (reused in popover & full window)
(defclass weather-glyph-view (ui-node)
  ((icon-kind :initarg :icon-kind :initform :partly-cloudy :accessor glyph-icon-kind)
   (glyph-size :initarg :glyph-size :initform 36 :reader glyph-size))
  (:default-initargs :min-w 40 :min-h 40 :focusable-p nil)
  (:documentation "Zero-allocation retained UI node rendering a procedural HiDPI weather glyph."))

(defmethod ui-measure ((g weather-glyph-view) w h)
  (declare (ignore w h))
  (let ((sz (max 16 (glyph-size g))))
    (values (+ sz 6) (+ sz 6))))

(defmethod ui-render ((g weather-glyph-view) c theme root)
  (let* ((x (ui-draw-x g root))
         (y (ui-draw-y g root))
         (w (ui-w g))
         (h (ui-h g))
         (surf (if *ui-well-context-p* :well :chrome)))
    (paint-weather-glyph c (glyph-icon-kind g)
                         (+ x (floor w 2)) (+ y (floor h 2))
                         (min (glyph-size g) (- w 4) (- h 4))
                         theme :surface surf)))

;;; ---------------------------------------------------------------------------
;;; 2. Compact Retained Popover Card (Top Strip Drop-Down / Front Panel Pop-Up)
;;; ---------------------------------------------------------------------------

(defvar *active-popovers* nil
  "Weak/tracked list of live WEATHER-POPOVER-NODE instances updated when weather state changes.")

(defclass weather-popover-node (ui-vstack)
  ((glyph :reader %pop-glyph)
   (temp-lbl :reader %pop-temp-lbl)
   (cond-lbl :reader %pop-cond-lbl)
   (meta-lbl :reader %pop-meta-lbl)
   (alert-btn :reader %pop-alert-btn)
   (spark :reader %pop-spark)
   (temp-samples :initform (make-array 12 :element-type 'single-float :initial-element 0.0f0)
                 :reader %pop-temp-samples)
   (precip-samples :initform (make-array 12 :element-type 'single-float :initial-element 0.0f0)
                   :reader %pop-precip-samples)
   (synced-gen :initform -1 :accessor %pop-synced-gen))
  (:default-initargs :gap 4 :padding 4)
  (:documentation "Compact Weather popover card shown from the Top Strip or Front Panel widget."))

(defun %refresh-popover (node)
  "Update cached labels and in-place sparkline samples on popover NODE."
  (let* ((rep (weather-current-report))
         (cur (and rep (report-current rep)))
         (units (weather-units))
         (alerts (and rep (report-alerts rep)))
         (hourly (and rep (report-hourly rep)))
         (glyph (%pop-glyph node))
         (spark (%pop-spark node))
         (tsamp (%pop-temp-samples node))
         (psamp (%pop-precip-samples node)))
    (setf (%pop-synced-gen node) *weather-state-generation*
          (glyph-icon-kind glyph) *cached-icon-kind*
          (ui-label-text (%pop-temp-lbl node))
          (format nil "~A  ~A" *cached-temp-str* *cached-loc-str*)
          (ui-label-text (%pop-cond-lbl node))
          (if cur
              (format nil "~A  ·  ~A"
                      (nth-value 1 (wmo-code-info (current-wmo-code cur) :is-day-p (current-is-day-p cur)))
                      *cached-hilo-str*)
              *weather-status-message*)
          (ui-label-text (%pop-meta-lbl node))
          (if cur
              (format nil "Feels ~A · ~A · ~A%~@[ · AQI ~D~]"
                      (format-temp (current-feels-like-c cur) :units units :unit-suffix-p nil)
                      (format-wind (current-wind-kph cur) :dir-deg (current-wind-dir-deg cur) :units units)
                      (or (current-humidity cur) "--")
                      (current-us-aqi cur))
              "Click Refresh or Full Forecast"))
    ;; Alert button banner
    (let ((abtn (%pop-alert-btn node)))
      (if alerts
          (let ((top (first alerts)))
            (setf (ui-visible-p abtn) t
                  (ui-label-text abtn)
                  (if (> (length alerts) 1)
                      (format nil "! ~A (+~D)" (truncate-text (alert-event top) 22) (1- (length alerts)))
                      (format nil "! ~A" (truncate-text (alert-event top) 26)))))
          (setf (ui-visible-p abtn) nil)))
    ;; 12-hour mini sparkline (in-place mutation of pre-allocated float arrays)
    (if hourly
        (let ((lo 1000.0f0)
              (hi -1000.0f0)
              (n (min 12 (length hourly))))
          (loop for h in hourly for i from 0 below n
                for tv = (if (eq units :celsius)
                             (float (hour-temp-c h) 1.0f0)
                             (c-to-f (hour-temp-c h)))
                do (setf (aref tsamp i) tv
                         (aref psamp i) (float (hour-precip-prob h) 1.0f0)
                         lo (min lo tv)
                         hi (max hi tv)))
          (when (< n 12)
            (let ((last-t (if (plusp n) (aref tsamp (1- n)) 0.0f0)))
              (loop for i from n below 12 do
                (setf (aref tsamp i) last-t
                      (aref psamp i) 0.0f0))))
          (let ((pad (max 2.0f0 (* 0.15f0 (- hi lo)))))
            (setf (spark-minimum spark) (- lo pad)
                  (spark-maximum spark) (+ hi pad)
                  (spark-secondary-minimum spark) 0
                  (spark-secondary-maximum spark) 100
                  (ui-samples spark) tsamp
                  (ui-secondary-samples spark) psamp
                  (spark-readout spark)
                  (format nil "~D°..~D°~A" (round lo) (round hi) (if (eq units :celsius) "C" "F")))))
        (progn
          (fill tsamp 0.0f0)
          (fill psamp 0.0f0)
          (setf (spark-minimum spark) 0
                (spark-maximum spark) 100
                (spark-readout spark) "--")))
    (ui-invalidate node :layout t)))

(defun %close-active-popover ()
  (let* ((s sess:*active-session*)
         (fp (and s (sess:session-front-panel s))))
    (when fp
      (fp:front-panel-close-drawers fp))))

(defmethod initialize-instance :after ((node weather-popover-node) &key)
  (let* ((glyph (make-instance 'weather-glyph-view :id :pop-glyph :glyph-size 34 :min-w 38 :min-h 38))
         (temp-lbl (ui-lbl "--" :id :pop-temp :font :ui-bold :color-role :well :weight 1))
         (cond-lbl (ui-lbl "" :id :pop-cond :font :mono-small :color-role :kw :weight 1))
         (meta-lbl (ui-lbl "" :id :pop-meta :font :mono-small :color-role :muted :weight 1))
         (alert-btn (ui-btn "! Alert"
                            (lambda ()
                              (%close-active-popover)
                              (let ((al (first (and (weather-current-report)
                                                    (report-alerts (weather-current-report))))))
                                (invoke-command 'open-weather al)))
                            :id :pop-alert :visible-p nil :hint "Inspect active weather alert"))
         (spark (make-instance 'ui-sparkline
                  :id :pop-spark :min-h 54 :weight 1
                  :title "NEXT 12H"
                  :readout "--"
                  :color-role :warn :secondary-role :accent))
         (hero (ui-well :padding 5 :gap 2
                 (ui-row :padding 0 :gap 6
                   glyph
                   (ui-col :padding 0 :gap 1 :weight 1
                     temp-lbl cond-lbl))
                 meta-lbl))
         (actions (ui-row :padding 0 :gap 4
                    (ui-btn "Full Forecast"
                            (lambda ()
                              (%close-active-popover)
                              (invoke-command 'open-weather nil))
                            :id :pop-open-full :primary t :weight 1
                            :hint "Open full Weather window")
                    (ui-btn "Refresh"
                            (lambda ()
                              (weather-refresh-async :force t)
                              (ui-play-sound :click))
                            :id :pop-refresh
                            :hint "Fetch fresh forecast now")
                    (ui-btn "Note"
                            (lambda ()
                              (%close-active-popover)
                              (clip-weather-to-daily-note)
                              (ui-play-sound :click))
                            :id :pop-clip-note
                            :hint "Clip weather to today's Daily Note"))))
    (setf (slot-value node 'glyph) glyph
          (slot-value node 'temp-lbl) temp-lbl
          (slot-value node 'cond-lbl) cond-lbl
          (slot-value node 'meta-lbl) meta-lbl
          (slot-value node 'alert-btn) alert-btn
          (slot-value node 'spark) spark)
    (ui-rebuild-children node (list hero alert-btn spark actions))
    (%refresh-popover node)
    (pushnew node *active-popovers*)))

(defmethod ui-render :before ((node weather-popover-node) c theme root)
  (declare (ignore c theme root))
  (unless (= (%pop-synced-gen node) *weather-state-generation*)
    (%refresh-popover node)))

(defun %build-weather-popover ()
  (make-instance 'weather-popover-node :id :weather-popover))

;;; ---------------------------------------------------------------------------
;;; 3. Bar Widget (:weather) — Dual-Zone Top Strip & Front Panel Instrument
;;; ---------------------------------------------------------------------------

(defclass weather-bar-widget (bw:bar-widget)
  ()
  (:default-initargs
   :id :weather
   :label "Weather"
   :zones :both
   :width 96
   :min-width 68
   :drawer-fn #'%build-weather-popover
   :drawer-width 296
   :drawer-height 242)
  (:documentation "Zero-alloc Top Strip & Front Panel weather instrument with drop-down/pop-up forecast card."))

(defmethod fp:drawer-title ((w weather-bar-widget))
  (declare (ignore w))
  *cached-loc-str*)

(defmethod bw:bar-widget-preferred-width ((w weather-bar-widget) context)
  (declare (ignore w context))
  (let* ((base (+ 26 (measure-text *cached-temp-str* :font :mono-bold)))
         (alert-w (if (plusp *cached-alert-count*)
                      (+ 14 (measure-text *cached-alert-str* :font :mono-small))
                      0)))
    (max 76 (+ base alert-w 10))))

(defmethod bw:bar-widget-poll ((w weather-bar-widget) now-ms context)
  (declare (ignore w context))
  (weather-poll now-ms))

(defmethod bw:bar-widget-render ((widget weather-bar-widget) c x y w h theme ctx)
  "Render crisp weather icon, temperature, and optional alert badge with 0 B allocation."
  (declare (ignore widget ctx))
  (let* ((litho-p (litho-theme-p theme))
         (tall-p (>= h 44))
         (strip-p (< h 28))
         (cr (theme-chrome-ramp theme))
         (has-alert-p (plusp *cached-alert-count*))
         (severe-p *cached-severe-blink-p*)
         (alert-role (if has-alert-p (alert-severity-role *cached-alert-severity*) nil))
         (surface (if (and (not litho-p) (not strip-p)) :well :chrome)))
    ;; Background frame matching clock-widget & now-playing-widget
    (cond
      (litho-p
       (let ((bg (cond (tall-p (theme-surface-2 theme))
                       (strip-p (theme-surface-0 theme))
                       (t (theme-chrome-base theme)))))
         (canvas-fill-rect c x y w h bg)
         (when tall-p
           (canvas-stroke-rect c x y w h 1 (theme-rule-muted theme)))
         (when (and has-alert-p (or (not severe-p) *cached-blink-lit*))
           (canvas-fill-rect c x y w 2 (theme-role-color theme alert-role :chrome)))))
      (strip-p
       (paint-bevel c x y w h (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                    :bevel 1 :sunken-p nil))
      (t
       (paint-bevel c x y w h (theme-well-base theme) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                    :bevel 1 :sunken-p t)))
    (let ((fg (if (eq surface :well) (theme-well-fg theme) (bevel-ramp-fg cr)))
          (muted (if (eq surface :well) (theme-muted-fg theme) (theme-chrome-muted-fg theme)))
          (bg-cut (cond
                    ((not litho-p) (if strip-p (bevel-ramp-base cr) (theme-well-base theme)))
                    (tall-p (theme-surface-2 theme))
                    (strip-p (theme-surface-0 theme))
                    (t (theme-chrome-base theme)))))
      (cond
        ;; Compact Top Strip (h ~ 20..24)
        (strip-p
         (let* ((gsz (min 14 (max 10 (- h 4))))
                (gx (+ x 4 (floor gsz 2)))
                (gy (+ y (floor h 2)))
                (tx (+ x gsz 8))
                (ty (+ y (max 1 (floor (- h 12) 2)))))
           (paint-weather-glyph c *cached-icon-kind* gx gy gsz theme
                                :surface surface :bg-rgba bg-cut)
           (canvas-draw-text c *cached-temp-str* tx ty fg :font :mono-bold)
           (when has-alert-p
             (let* ((bw (max 18 (+ 6 (measure-text *cached-alert-str* :font :mono-small))))
                    (bx (- (+ x w) bw 3))
                    (by (+ y 2))
                    (bh (max 12 (- h 4)))
                    (pill-bg (if (and severe-p (not *cached-blink-lit*))
                                 (theme-well-dim-bg theme)
                                 (if (eq alert-role :err) (theme-err-bg theme) (theme-warn-bg theme)))))
               (when (> bx (+ tx 24))
                 (canvas-fill-rect c bx by bw bh pill-bg)
                 (canvas-draw-text c *cached-alert-str* (+ bx 3) (+ by (max 0 (floor (- bh 11) 2)))
                                   (auto-contrast-fg pill-bg) :font :mono-small))))))
        ;; Slim Litho Plinth (h ~ 30..43)
        ((not tall-p)
         (let* ((gsz 18)
                (gx (+ x 13))
                (gy (+ y (floor h 2)))
                (tx (+ x 26)))
           (paint-weather-glyph c *cached-icon-kind* gx gy gsz theme
                                :surface surface :bg-rgba bg-cut)
           (canvas-draw-text c *cached-temp-str* tx (+ y 3) fg :font :mono-bold)
           (canvas-draw-text c *cached-cond-str* tx (+ y 18) muted :font :ui-small)
           (when has-alert-p
             (let ((led-col (if (and severe-p (not *cached-blink-lit*))
                                (theme-well-dim-bg theme)
                                (theme-role-color theme alert-role surface))))
               (canvas-fill-disc c (+ x w -8) (+ y 8) 3 led-col)))))
        ;; Tall Motif / BeOS / Amiga Front Panel (h >= 44)
        (t
         (let* ((gsz 24)
                (gx (+ x 16))
                (gy (+ y (floor h 2)))
                (tx (+ x 33)))
           (paint-weather-glyph c *cached-icon-kind* gx gy gsz theme
                                :surface surface :bg-rgba bg-cut)
           (canvas-draw-text c *cached-temp-str* tx (+ y 6) fg :font :mono-bold)
           (canvas-draw-text c *cached-cond-str* tx (+ y 23) (theme-role-color theme :kw surface) :font :ui-small)
           (canvas-draw-text c *cached-loc-str* tx (+ y 38) muted :font :mono-small)
           (when has-alert-p
             (let ((led-col (if (and severe-p (not *cached-blink-lit*))
                                (theme-well-dim-bg theme)
                                (theme-role-color theme alert-role surface))))
               (canvas-fill-disc c (+ x w -9) (+ y 9) 4 (bevel-ramp-lo cr))
               (canvas-fill-disc c (+ x w -9) (+ y 9) 3 led-col)))))))))

(defmethod bw:bar-widget-handle-click ((widget weather-bar-widget) lx ly button ctx)
  (declare (ignore lx ly))
  (case button
    (272
     (bw:bar-widget-toggle-popover widget ctx)
     t)
    (273
     (weather-refresh-async :force t)
     (ui-play-sound :click)
     t)
    (274
     (let ((sess (and ctx (fp::panel-session ctx)))
           (target (or (weather-current-report) (weather-active-location))))
       (when (and sess target)
         (multiple-value-bind (pt lbl) (present-object target)
           (sess::%presentation-action sess target (or pt 'presentation-object) (or lbl "Weather") :splice))
         t)))
    (otherwise nil)))

(defmethod bw:bar-widget-handle-scroll ((widget weather-bar-widget) dy ctx)
  (declare (ignore widget ctx))
  (when (and (not (zerop dy)) (> (length (weather-saved-locations)) 1))
    (weather-cycle-location (if (minusp dy) -1 1) :fetch nil)
    t))

(defmethod bw:bar-widget-mouse-doc ((widget weather-bar-widget) ctx)
  (declare (ignore widget ctx))
  (values *cached-loc-str* "Weather Card" "Splice report" "Refresh / Scroll: city"))

(bw:define-bar-widget :weather
  :class 'weather-bar-widget
  :label "Weather"
  :zones :both)

(defun %invalidate-weather-bars ()
  (let ((s sess:*active-session*))
    (when s
      (let ((fp (sess:session-front-panel s)))
        (when fp
          (bw::invalidate-widget fp)
          (when (typep (fp:front-panel-open-drawer fp) 'weather-bar-widget)
            (setf (generix.tier1:engine-subpanel-texture (sess:session-engine s))
                  generix.hal:+hal-handle-null+)))))))

(pushnew '%invalidate-weather-bars *weather-listeners*)
