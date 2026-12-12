(in-package #:generix.front-panel)

;;; ---------------------------------------------------------------------------
;;; 1. Extensible Hardware Instrument Protocol (PANEL-INSTRUMENT-PROTOCOL)
;;; ---------------------------------------------------------------------------

(define-protocol panel-instrument-protocol
  "Extensible live Lisp-Machine hardware instrument bay contract for the Motif Front Panel."
  (:generic instrument-name (inst)
   "Return the keyword name of hardware instrument INST.")
  (:generic instrument-width (inst)
   "Return the horizontal width in pixels occupied by INST on the Front Panel.")
  (:generic instrument-render (inst canvas x y w h engine fp-state theme)
   "Render INST into CANVAS at (X, Y, W, H) using live ENGINE and THEME state.")
  (:generic instrument-handle-click (inst engine fp-state)
   "Handle a left-click on hardware instrument INST."))

(defclass panel-instrument ()
  ((name          :initarg :name          :reader instrument-name)
   (width         :initarg :width         :initform 116 :reader instrument-width)
   (documentation :initarg :documentation :initform ""  :reader %instrument-doc)
   (render-fn     :initarg :render-fn     :reader %instrument-render-fn)
   (click-fn      :initarg :click-fn      :initform nil :reader %instrument-click-fn))
  (:documentation "Live Front Panel hardware instrument registered via DEFINE-PANEL-INSTRUMENT."))

(defmethod instrument-render ((inst panel-instrument) canvas x y w h engine fp-state theme)
  (funcall (%instrument-render-fn inst) inst canvas x y w h engine fp-state theme))

(defmethod instrument-handle-click ((inst panel-instrument) engine fp-state)
  (when (%instrument-click-fn inst)
    (funcall (%instrument-click-fn inst) inst engine fp-state)))

(defmethod present-object ((inst panel-instrument))
  (values 'presentation-object
          (format nil "#<INSTRUMENT ~S>" (instrument-name inst))))

(defmethod describe-pointer-actions ((inst panel-instrument))
  (values (format nil "#<INSTRUMENT ~S>" (instrument-name inst))
          "Interact / Inspect Instrument"
          "Splice into Listener"
          "Edit Instrument Source"))

(defvar *panel-instruments* (make-hash-table :test #'eq))
(defvar *panel-instrument-order* nil)

(defun find-panel-instrument (name)
  (gethash name *panel-instruments*))

(defun list-panel-instruments ()
  (loop for name in *panel-instrument-order*
        for inst = (gethash name *panel-instruments*)
        when inst collect inst))

(defun define-panel-instrument (name &key (width 116) (documentation "") render-fn click-fn after)
  "Register instrument NAME. On first registration it takes the bay after the
instrument named AFTER, or the last bay; redefinition keeps its bay."
  (let ((inst (make-instance 'panel-instrument
                             :name name
                             :width width
                             :documentation documentation
                             :render-fn render-fn
                             :click-fn click-fn)))
    (setf (gethash name *panel-instruments*) inst)
    (unless (member name *panel-instrument-order*)
      (let ((tail (member after *panel-instrument-order*)))
        (if tail
            (setf (cdr tail) (cons name (cdr tail)))
            (setf *panel-instrument-order* (append *panel-instrument-order* (list name))))))
    inst))

;;; ---------------------------------------------------------------------------
;;; 2. Front Panel Live State (Telemetry Ring, Drawers, Genera Mouse-Doc Strip)
;;; ---------------------------------------------------------------------------

(defclass front-panel-state ()
  ((activity-page :initform 0 :accessor activity-page)
   (last-active :initform nil :accessor last-active)
   (open-drawer       :initarg :open-drawer       :initform nil :accessor front-panel-open-drawer)
   (drawer-anchor-x   :initarg :drawer-anchor-x   :initform 0   :accessor front-panel-drawer-anchor-x)
   (hit-boxes         :initarg :hit-boxes         :initform nil :accessor front-panel-hit-boxes)
   (subpanel-hit-boxes :initarg :subpanel-hit-boxes :initform nil :accessor front-panel-subpanel-hit-boxes)
   (dirty-p           :initarg :dirty-p           :initform t   :accessor front-panel-dirty-p)
   (hovered-obj       :initarg :hovered-obj       :initform nil :accessor front-panel-hovered-obj)
   (mouse-doc-obj     :initarg :mouse-doc-obj     :initform "#<DESKTOP-SESSION :DEV>" :accessor front-panel-mouse-doc-obj)
   (mouse-doc-left    :initarg :mouse-doc-left    :initform "Focus / Interact" :accessor front-panel-mouse-doc-left)
   (mouse-doc-mid     :initarg :mouse-doc-mid     :initform "Splice Object into Listener" :accessor front-panel-mouse-doc-mid)
   (mouse-doc-right   :initarg :mouse-doc-right   :initform "Inspect / Context Actions" :accessor front-panel-mouse-doc-right)
   (arena-samples     :initarg :arena-samples
                      :initform (make-array 36 :element-type 'fixnum :initial-element 8208)
                      :accessor front-panel-arena-samples)
   (gc-samples        :initarg :gc-samples
                      :initform (make-array 36 :element-type 'fixnum :initial-element 0)
                      :accessor front-panel-gc-samples)
   (display-name      :initarg :display-name      :initform "wayland-0" :accessor front-panel-display-name))
  (:documentation "CLOS CDE Front Panel live state (live-migratable across hot reloads)."))

(defun make-front-panel-state (&key (display-name "wayland-0"))
  (make-instance 'front-panel-state :display-name display-name))

(defun front-panel-set-mouse-doc (fp obj-label left mid right &optional hovered-obj)
  (let ((ol (or obj-label "#<DESKTOP-SESSION>"))
        (lh (or left "Focus / Interact"))
        (mh (or mid "Splice into Listener"))
        (rh (or right "Inspect / Actions")))
    (when (or (not (string= ol (front-panel-mouse-doc-obj fp)))
              (not (string= lh (front-panel-mouse-doc-left fp)))
              (not (string= mh (front-panel-mouse-doc-mid fp)))
              (not (string= rh (front-panel-mouse-doc-right fp)))
              (not (eq hovered-obj (front-panel-hovered-obj fp))))
      (setf (front-panel-mouse-doc-obj fp) ol
            (front-panel-mouse-doc-left fp) lh
            (front-panel-mouse-doc-mid fp) mh
            (front-panel-mouse-doc-right fp) rh
            (front-panel-hovered-obj fp) hovered-obj
            (front-panel-dirty-p fp) t))))

(defun front-panel-sample-telemetry (fp engine)
  "Push latest Tier 1 Arena & GC byte readings into the oscilloscope ring buffer."
  (let ((a (front-panel-arena-samples fp))
        (g (front-panel-gc-samples fp))
        (n (length (front-panel-arena-samples fp))))
    (loop for i from 0 below (1- n) do
      (setf (aref a i) (aref a (1+ i))
            (aref g i) (aref g (1+ i))))
    (setf (aref a (1- n)) (engine-last-arena-bytes engine)
          (aref g (1- n)) (engine-last-gc-bytes engine))))

(defun front-panel-toggle-drawer (fp drawer-name anchor-x)
  (setf (front-panel-open-drawer fp)
        (if (eq (front-panel-open-drawer fp) drawer-name) nil drawer-name)
        (front-panel-drawer-anchor-x fp) anchor-x
        (front-panel-dirty-p fp) t)
  (front-panel-open-drawer fp))

(defun front-panel-close-drawers (fp)
  (when (front-panel-open-drawer fp)
    (setf (front-panel-open-drawer fp) nil
          (front-panel-dirty-p fp) t)))

(defun %box-hit-test (boxes sx sy)
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b boxes)
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from %box-hit-test b)))
    nil))

(defun front-panel-hit-test (fp sx sy)
  (%box-hit-test (front-panel-hit-boxes fp) sx sy))

(defun front-panel-subpanel-hit-test (fp sx sy)
  (%box-hit-test (front-panel-subpanel-hit-boxes fp) sx sy))

;;; ---------------------------------------------------------------------------
;;; 3. Default Built-In Lisp-Machine Hardware Instruments (4 Console Bays)
;;; ---------------------------------------------------------------------------

(define-panel-instrument :gc-scope
  :width 144
  :documentation "Live Tier 1 GC / SBCL Arena oscilloscope sparkline (amber Arena, green 0B GC)."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst))
    (let ((cr (theme-chrome-ramp th))
          (gc-b (engine-last-gc-bytes engine)))
      (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (canvas-draw-text c "GC/ARENA" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
      (let ((gstr (format nil "~DB GC" gc-b)))
        (canvas-draw-text c gstr (- (+ x w) (measure-text gstr :font :mono-small) 6) (+ y 4)
                          (if (zerop gc-b) (theme-ok-fg th) (theme-warn-fg th))
                          :font :mono-small))
      (canvas-draw-sparkline c (+ x 5) (+ y 19) (- w 10) (max 14 (- h 24))
                             (front-panel-gc-samples fp) 32768
                             #x0A1014FF #x1A2830FF #x52D17AFF
                             :secondary-samples (front-panel-arena-samples fp)
                             :secondary-rgba #xE5B869FF)))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst fp))
    (invoke-command 'inspect-anything engine)))

(define-panel-instrument :worker-leds
  :width 126
  :documentation "Live Layer 2 out-of-core SBCL sandbox worker status LED bank."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (let* ((cr (theme-chrome-ramp th))
           (ws (list-workers))
           (bare-w (find-if (lambda (wk) (eq (worker-mode wk) :bare)) ws))
           (lde-w  (find-if (lambda (wk) (eq (worker-mode wk) :generix)) ws)))
      (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (canvas-draw-text c "L2 WORKERS" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
      (flet ((draw-led-row (ry label wk)
               (let* ((st (if wk (worker-status wk) :idle))
                      (lcol (case st
                              (:ready #x52D17AFF)
                              (:busy  #xF5B942FF)
                              (:dead  #xF25567FF)
                              (t      #x4E5A66FF)))
                      (stxt (case st
                              (:ready "RDY")
                              (:busy  "RUN")
                              (:dead  "ERR")
                              (t      "OFF"))))
                 (canvas-fill-rect c (+ x 7) (+ ry 3) 9 9 #x0E1216FF)
                 (canvas-fill-rect c (+ x 8) (+ ry 4) 7 7 lcol)
                 (canvas-draw-text c label (+ x 20) ry (bevel-ramp-fg cr) :font :mono-small)
                 (canvas-draw-text c stxt (- (+ x w) 28) ry (bevel-ramp-fg cr) :font :mono-small))))
        (draw-led-row (+ y 20) ":BARE" bare-w)
        (draw-led-row (+ y 36) ":LISP" lde-w))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine fp))
    (let ((ws (list-workers)))
      (if ws
          (invoke-command 'inspect-anything (first ws))
          (invoke-command 'launch-docs-window nil)))))

(define-panel-instrument :side2-agents
  :width 132
  :after :worker-leds
  :documentation "Live side2d coding-agent LED bank: link, blocked, working, idle agents and open prompts."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (let ((cr (theme-chrome-ramp th)))
      (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (multiple-value-bind (blocked working idle prompts link) (generix.side2:side2-agent-summary)
        (let ((link-text (case link
                           (:connected "LINK") (:connecting "DIAL") (:version-mismatch "VER!")
                           (:none "OFF") (:unavailable "N/A") (t "DOWN"))))
          (canvas-draw-text c "SIDE2" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
          (canvas-draw-text c link-text (- (+ x w) (measure-text link-text :font :mono-small) 6)
                            (+ y 4)
                            (case link
                              (:connected (theme-ok-fg th))
                              ((:none :unavailable) (bevel-ramp-fg cr))
                              (t (theme-warn-fg th)))
                            :font :mono-small))
        (flet ((led (lx ly label count lit)
                 (canvas-fill-rect c lx (+ ly 3) 9 9 #x0E1216FF)
                 (canvas-fill-rect c (+ lx 1) (+ ly 4) 7 7 (if (plusp count) lit #x4E5A66FF))
                 (canvas-draw-text c (format nil "~A ~D" label (min count 99)) (+ lx 13) ly
                                   (bevel-ramp-fg cr) :font :mono-small)))
          (let ((left (+ x 7)) (right (+ x 7 (floor w 2))))
            (led left (+ y 20) "BLK" blocked #xF25567FF)
            (led right (+ y 20) "RUN" working #xF5B942FF)
            (led left (+ y 36) "ASK" prompts #xF25567FF)
            (led right (+ y 36) "IDL" idle #x52D17AFF))))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine fp))
    (invoke-command 'open-side2-mission-control nil)))

(define-panel-instrument :hook-breaker
  :width 114
  :documentation "Live Tier 1 layout guarded-hook circuit-breaker status lamp."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst fp))
    (let* ((cr (theme-chrome-ramp th))
           (hook (engine-layout-hook engine))
           (tripped (guarded-hook-tripped-p hook))
           (fcnt (guarded-hook-fault-count hook)))
      (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (canvas-draw-text c "HOOK GUARD" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
      (canvas-fill-rect c (+ x 7) (+ y 20) (- w 14) 20
                        (if tripped #x6B2219FF #x193524FF))
      (canvas-stroke-rect c (+ x 7) (+ y 20) (- w 14) 20 1
                          (if tripped #xFFAE42FF #x52D17AFF))
      (canvas-draw-text c (if tripped "FAULT!" "HOOK: OK")
                        (+ x (if tripped 26 20)) (+ y 24)
                        (if tripped #xFFD37AFF #x7EE29FFF) :font :mono-small)
      (canvas-draw-text c (format nil "~D faults" fcnt) (+ x 24) (+ y 43)
                        (bevel-ramp-fg cr) :font :mono-small)))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst fp))
    (let ((hook (engine-layout-hook engine)))
      (if (guarded-hook-tripped-p hook)
          (invoke-command 'reset-layout-hook hook)
          (invoke-command 'inspect-anything hook)))))

(define-panel-instrument :clock-display
  :width 108
  :documentation "Workstation clock, Wayland socket indicator, and active tiling layout."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst))
    (let ((cr (theme-chrome-ramp th)))
      (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (multiple-value-bind (sec min hr day mon) (get-decoded-time)
        (declare (ignore sec day mon))
        (let ((dname (truncate-text (front-panel-display-name fp) 11))
              (tstr (format nil "~2,'0D:~2,'0D" hr min))
              (lstr (case (engine-layout-mode engine)
                      (:master-stack "MASTER")
                      (:tabbed "TABBED")
                      (:monocle "MONOCLE")
                      (:floating "FLOAT")
                      (t "TILED"))))
          (canvas-draw-text c dname (+ x 8) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
          (canvas-draw-text c tstr (+ x 24) (+ y 20) (bevel-ramp-fg cr) :font :mono-bold)
          (canvas-draw-text c lstr (+ x 16) (+ y 39) (bevel-ramp-fg cr) :font :mono-small)))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine fp))
    (invoke-command 'switch-layout-mode :cycle)))

;;; ---------------------------------------------------------------------------
;;; 3b. PipeWire Audio Controller & Front Panel Volume Instrument
;;; ---------------------------------------------------------------------------

(defvar *audio-cached-pct* 50)
(defvar *audio-cached-muted* nil)
(defvar *audio-last-poll-ts* 0)

(defun %parse-wpctl-volume (line)
  "Parse output like 'Volume: 0.65 [MUTED]' into (VALUES PCT MUTED-P)."
  (let* ((muted (not (null (search "MUTED" line))))
         (colon (position #\: line))
         (rest (if colon (string-trim '(#\Space #\Tab) (subseq line (1+ colon))) ""))
         (sp (position #\Space rest))
         (num-str (if sp (subseq rest 0 sp) rest))
         (val (ignore-errors (read-from-string num-str))))
    (values (if (numberp val)
                (max 0 (min 150 (round (* val 100))))
                *audio-cached-pct*)
            muted)))

(defun audio-get-state (&key force)
  "Return (VALUES VOLUME-PCT MUTED-P) from PipeWire via wpctl (cached 2s to preserve 0 B GC)."
  (let ((now (get-internal-real-time))
        (ttl (* 2 internal-time-units-per-second)))
    (when (or force (zerop *audio-last-poll-ts*) (>= (- now *audio-last-poll-ts*) ttl))
      (setf *audio-last-poll-ts* now)
      (ignore-errors
        (let* ((out (with-output-to-string (s)
                      (sb-ext:run-program "wpctl"
                                          '("get-volume" "@DEFAULT_AUDIO_SINK@")
                                          :search t :wait t :output s :error nil))))
          (when (> (length out) 0)
            (multiple-value-bind (pct muted) (%parse-wpctl-volume out)
              (setf *audio-cached-pct* pct
                    *audio-cached-muted* muted)))))))
  (values *audio-cached-pct* *audio-cached-muted*))

(defun audio-adjust-volume (delta-pct)
  "Adjust default PipeWire audio sink volume by DELTA-PCT (e.g. +5 or -5)."
  (let ((arg (if (>= delta-pct 0)
                 (format nil "~D%+" delta-pct)
                 (format nil "~D%-" (- delta-pct)))))
    (ignore-errors
      (sb-ext:run-program "wpctl"
                          (list "set-volume" "-l" "1.0" "@DEFAULT_AUDIO_SINK@" arg)
                          :search t :wait t :output nil :error nil)))
  (audio-get-state :force t))

(defun audio-toggle-mute ()
  "Toggle mute on the default PipeWire audio sink."
  (ignore-errors
    (sb-ext:run-program "wpctl"
                        '("set-mute" "@DEFAULT_AUDIO_SINK@" "toggle")
                        :search t :wait t :output nil :error nil))
  (audio-get-state :force t))

(define-panel-instrument :volume-meter
  :width 86
  :documentation "Live PipeWire audio sink level meter & click-to-mute control."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (pct muted) (audio-get-state)
      (let* ((cr (theme-chrome-ramp th))
             (ar (theme-active-ramp th))
             (bar-x (+ x 6))
             (bar-y (+ y 24))
             (bar-w (- w 12))
             (bar-h 14)
             (fill-w (truncate (* (min 100 pct) (- bar-w 2)) 100)))
        (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 2 :sunken-p t)
        (canvas-draw-text c "AUDIO" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
        (canvas-fill-rect c bar-x bar-y bar-w bar-h #x0E1216FF)
        (when (> fill-w 0)
          (canvas-fill-rect c (+ bar-x 1) (+ bar-y 1) fill-w (- bar-h 2)
                            (if muted #x6A5058FF (bevel-ramp-base ar))))
        (canvas-stroke-rect c bar-x bar-y bar-w bar-h 1 (bevel-ramp-lo cr))
        (let ((lbl (if muted "MUTE" (format nil "~D%" pct))))
          (canvas-draw-text c lbl (+ x (max 6 (truncate (- w (measure-text lbl :font :mono-small)) 2)))
                            (+ y 42)
                            (if muted (theme-warn-fg th) (bevel-ramp-fg cr))
                            :font :mono-small)))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine))
    (audio-toggle-mute)
    (setf (front-panel-dirty-p fp) t)))

;;; ---------------------------------------------------------------------------
;;; 3c. Pure-Sysfs Network & Battery Hardware Gauges (Zero Subprocesses, 0 B GC)
;;; ---------------------------------------------------------------------------

(defvar *net-cached-label* "OFF")
(defvar *net-cached-up* nil)
(defvar *net-last-poll-ts* 0)

(defun %read-sysfs-line (path)
  (ignore-errors
    (with-open-file (in path :direction :input)
      (string-trim '(#\Space #\Tab #\Return #\Newline) (or (read-line in nil "") "")))))

(defun network-get-state (&key force)
  "Read primary non-loopback link status directly from /sys/class/net (cached 5s)."
  (let ((now (get-internal-real-time))
        (ttl (* 5 internal-time-units-per-second)))
    (when (or force (zerop *net-last-poll-ts*) (>= (- now *net-last-poll-ts*) ttl))
      (setf *net-last-poll-ts* now)
      (let ((up nil) (lbl "OFF"))
        (dolist (p (ignore-errors (directory #P"/sys/class/net/*/operstate")))
          (let* ((dirs (pathname-directory p))
                 (iface (car (last dirs))))
            (when (and (stringp iface)
                       (not (string= iface "lo"))
                       (not (eql 0 (search "docker" iface)))
                       (not (eql 0 (search "veth" iface)))
                       (not (eql 0 (search "br-" iface)))
                       (not (eql 0 (search "tailscale" iface))))
              (let ((st (%read-sysfs-line p)))
                (when (string-equal st "up")
                  (setf up t
                        lbl (if (or (eql 0 (search "wl" iface))
                                    (probe-file (format nil "/sys/class/net/~A/wireless" iface)))
                                "WIFI"
                                "ETH"))
                  (return))))))
        (setf *net-cached-up* up
              *net-cached-label* lbl))))
  (values *net-cached-label* *net-cached-up*))

(define-panel-instrument :network-badge
  :width 74
  :documentation "Pure-sysfs network link status LED (ETH / WIFI / OFF)."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (lbl up-p) (network-get-state)
      (let ((cr (theme-chrome-ramp th)))
        (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 2 :sunken-p t)
        (canvas-draw-text c "NET" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
        (canvas-fill-rect c (+ x 8) (+ y 24) 10 10 #x0E1216FF)
        (canvas-fill-rect c (+ x 9) (+ y 25) 8 8 (if up-p #x52D17AFF #xF25567FF))
        (canvas-draw-text c lbl (+ x 24) (+ y 23) (bevel-ramp-fg cr) :font :mono-bold)
        (canvas-draw-text c (if up-p "LINK" "DOWN") (+ x 14) (+ y 42)
                          (if up-p (theme-ok-fg th) (theme-warn-fg th)) :font :mono-small))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine))
    (network-get-state :force t)
    (setf (front-panel-dirty-p fp) t)))

(defvar *bat-cached-pct* nil)
(defvar *bat-cached-status* "AC")
(defvar *bat-last-poll-ts* 0)

(defun battery-get-state (&key force)
  "Read laptop battery capacity & status from /sys/class/power_supply/BAT* (cached 10s)."
  (let ((now (get-internal-real-time))
        (ttl (* 10 internal-time-units-per-second)))
    (when (or force (zerop *bat-last-poll-ts*) (>= (- now *bat-last-poll-ts*) ttl))
      (setf *bat-last-poll-ts* now)
      (let ((found-pct nil) (found-st "AC"))
        (dolist (p (ignore-errors (directory #P"/sys/class/power_supply/BAT*/capacity")))
          (let* ((pct-str (%read-sysfs-line p))
                 (pct (and pct-str (ignore-errors (parse-integer pct-str :junk-allowed t))))
                 (st-path (make-pathname :name "status" :type nil :defaults p))
                 (st (or (%read-sysfs-line st-path) "Unknown")))
            (when pct
              (setf found-pct (max 0 (min 100 pct))
                    found-st (cond ((string-equal st "Charging") "CHG")
                                   ((string-equal st "Discharging") "BAT")
                                   ((string-equal st "Full") "FULL")
                                   (t "PWR")))
              (return))))
        (setf *bat-cached-pct* found-pct
              *bat-cached-status* found-st))))
  (values *bat-cached-pct* *bat-cached-status*))

(define-panel-instrument :battery-gauge
  :width 74
  :documentation "Pure-sysfs laptop battery / AC power instrument."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (pct st) (battery-get-state)
      (let ((cr (theme-chrome-ramp th)))
        (canvas-fill-bevel-rect c x y w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 2 :sunken-p t)
        (canvas-draw-text c "PWR" (+ x 6) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
        (if pct
            (let* ((bx (+ x 6)) (by (+ y 22)) (bw (- w 12)) (bh 13)
                   (fw (truncate (* pct (- bw 2)) 100))
                   (fcol (cond ((<= pct 20) #xF25567FF)
                               ((string= st "CHG") #x52D17AFF)
                               (t #xE5B869FF))))
              (canvas-fill-rect c bx by bw bh #x0E1216FF)
              (when (> fw 0) (canvas-fill-rect c (+ bx 1) (+ by 1) fw (- bh 2) fcol))
              (canvas-stroke-rect c bx by bw bh 1 (bevel-ramp-lo cr))
              (canvas-draw-text c (format nil "~D% ~A" pct st) (+ x 8) (+ y 41)
                                (bevel-ramp-fg cr) :font :mono-small))
            (progn
              (canvas-draw-text c "AC OK" (+ x 14) (+ y 23) (theme-ok-fg th) :font :mono-bold)
              (canvas-draw-text c "DESK" (+ x 18) (+ y 41) (bevel-ramp-fg cr) :font :mono-small))))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine))
    (battery-get-state :force t)
    (setf (front-panel-dirty-p fp) t)))

;;; ---------------------------------------------------------------------------
;;; 4. Motif / CDE Front Panel Renderer (Console + Instruments + Mouse-Doc)
;;; ---------------------------------------------------------------------------

(defun render-motif-front-panel (canvas engine fp screen-x screen-y)
  "Render the centered bottom CDE Front Panel + extensible hardware instruments +
integrated Genera Mouse-Documentation Strip into CANVAS."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (doc-h 24)
         (main-h (- h doc-h))
         (all-wins (engine-list-all-active-surfaces engine))
         (cur-act (engine-active-activity engine))
         (boxes '())
         (x 6))
    (flet ((rec (lx ly bw bh obj ptype lbl fn)
             (push (make-presentation-box :x (+ screen-x lx) :y (+ screen-y ly)
                                          :w bw :h bh
                                          :object obj :ptype ptype :label lbl :action-fn fn)
                   boxes))
           (draw-handle (hx)
             (canvas-fill-bevel-rect canvas hx 6 12 (- main-h 12)
                                     (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                     :bevel 2)
             (dolist (gy (list 14 (truncate main-h 2) (- main-h 18)))
               (canvas-draw-groove canvas (+ hx 3) gy 6 :orientation :horizontal
                                   :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr)))))
      ;; Outer dark outline + 2px raised Motif panel body
      (canvas-fill-rect canvas 0 0 w h #x161B20FF)
      (canvas-fill-bevel-rect canvas 1 1 (- w 2) (- h 2)
                              (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2)

      ;; Left sculpted handle
      (draw-handle x)
      (incf x 18)

      ;; 3 Launcher Columns with Upward Pop-Up Drawer Arrows (^)
      (dolist (spec (list (list :editor "(L)" "Editor" 'open-editor)
                          (list :shell  ">_"  "Shell"  'open-shell)
                          (list :tools  "SYS" "Tools"  'open-settings)))
        (destructuring-bind (dkey glyph title cmd-sym) spec
          (let* ((slot-w 72)
                 (arr-h 14)
                 (open-p (eq (front-panel-open-drawer fp) dkey))
                 (ax (+ screen-x x)))
            ;; Pop-up drawer trigger arrow (^)
            (canvas-fill-bevel-rect canvas x 5 slot-w arr-h
                                    (if open-p (bevel-ramp-sel cr) (bevel-ramp-base cr))
                                    (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                    :bevel 1 :sunken-p open-p)
            (canvas-draw-triangle canvas (+ x (truncate slot-w 2)) (+ 5 (truncate arr-h 2))
                                  3 :up (bevel-ramp-fg cr))
            (rec x 5 slot-w arr-h (list :drawer dkey) 'presentation-object
                 (format nil "[DRAWER:~A]" dkey)
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (front-panel-toggle-drawer fp dkey ax)))
            ;; Main launcher tile
            (let ((ty (+ 5 arr-h 2))
                  (th-h (- main-h arr-h 12)))
              (canvas-fill-bevel-rect canvas x ty slot-w th-h
                                      (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 2)
              ;; Recessed glyph well
              (canvas-fill-bevel-rect canvas (+ x 16) (+ ty 5) 40 18
                                      (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 1 :sunken-p t)
              (canvas-draw-text canvas glyph (+ x 25) (+ ty 7) (theme-syn-kw th) :font :mono-bold)
              (canvas-draw-text canvas title (+ x (max 6 (truncate (- slot-w (measure-text title :font :ui-small)) 2)))
                                (+ ty 27) (bevel-ramp-fg cr) :font :ui-small)
              (rec x ty slot-w th-h (find-command cmd-sym) 'desktop-command
                   (format nil "[LAUNCH:~A]" title)
                   (lambda (hh e)
                     (declare (ignore hh e))
                     (front-panel-close-drawers fp)
                     (invoke-command cmd-sym nil))))
            (incf x (+ slot-w 6)))))

      ;; Vertical Motif groove
      (canvas-draw-groove canvas x 6 (- main-h 12) :orientation :vertical
                          :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
      (incf x 8)

      ;; Center 2x2 Physical Activity Rocker Switch Bay
      (let* ((bay-w 176)
             (bay-h (- main-h 10))
             (activities (engine-activities engine))
             (pages (ceiling (length activities) 4))
             (page (if (eq cur-act (last-active fp))
                       (min (activity-page fp) (1- pages))
                       (floor (position cur-act activities) 4)))
             (acts (nthcdr (* 4 page) activities))
             (sw-w (truncate (- bay-w 14 (if (> pages 1) 22 0)) 2))
             (sw-h (truncate (- bay-h 12) 2)))
        (canvas-fill-bevel-rect canvas x 5 bay-w bay-h
                                (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 2 :sunken-p t)
        (setf (activity-page fp) page (last-active fp) cur-act)
        (when (> pages 1)
          (let ((px (+ x bay-w -24)))
            (canvas-fill-bevel-rect canvas px 9 19 (- bay-h 8)
                                    (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr))
            (canvas-draw-text canvas ">" (+ px 5) (truncate main-h 2) (bevel-ramp-fg cr))
            (rec px 9 19 (- bay-h 8) 'activity-pages 'presentation-object "Next activity page"
                 (lambda (hud engine)
                   (declare (ignore hud engine))
                   (setf (activity-page fp) (mod (1+ page) pages)
                         (front-panel-dirty-p fp) t)))))
        (loop for act in acts
              for idx from 0 below 4 do
                (let* ((col (mod idx 2))
                       (row (truncate idx 2))
                       (sx (+ x 5 (* col (+ sw-w 4))))
                       (sy (+ 9 (* row (+ sw-h 4))))
                       (active-p (eq act cur-act))
                       (cnt (count act all-wins :key #'surface-entry-activity))
                       (lbl (format nil "~S(~D)" act cnt))
                       (r (if active-p ar cr)))
                  (canvas-fill-bevel-rect canvas sx sy sw-w sw-h
                                          (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                          :bevel 2 :sunken-p active-p)
                  (with-canvas-clip (canvas (+ sx 2) sy (- sw-w 4) sw-h)
                    (canvas-draw-text canvas lbl
                                    (+ sx (max 4 (truncate (- sw-w (measure-text lbl :font :mono-small)) 2)))
                                    (+ sy (max 3 (truncate (- sw-h 12) 2)))
                                    (bevel-ramp-fg r) :font :mono-small))
                  (let ((target-act act))
                    (rec sx sy sw-w sw-h target-act 'desktop-activity lbl
                         (lambda (hh e)
                           (declare (ignore hh e))
                           (front-panel-close-drawers fp)
                           (invoke-command 'switch-activity target-act))))))
        (incf x (+ bay-w 8)))

      ;; Vertical Motif groove
      (canvas-draw-groove canvas x 6 (- main-h 12) :orientation :vertical
                          :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
      (incf x 8)

      ;; Right Wing: Extensible Live Lisp-Machine Hardware Instruments!
      (let ((inst-limit (- w 22)))
        (dolist (inst (list-panel-instruments))
          (let ((iw (instrument-width inst)))
            (when (<= (+ x iw) inst-limit)
              (instrument-render inst canvas x 5 iw (- main-h 10) engine fp th)
              (let ((cur-inst inst))
                (rec x 5 iw (- main-h 10) cur-inst 'presentation-object
                     (format nil "[INSTRUMENT:~A]" (instrument-name cur-inst))
                     (lambda (hh e)
                       (declare (ignore hh))
                       (front-panel-close-drawers fp)
                       (instrument-handle-click cur-inst e fp))))
              (incf x (+ iw 6))))))

      ;; Right sculpted handle
      (draw-handle (- w 18))

      ;; Bottom Integrated Genera Mouse-Documentation Strip!
      (let ((my main-h))
        (canvas-draw-groove canvas 3 my (- w 6) :orientation :horizontal
                            :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
        (canvas-fill-bevel-rect canvas 4 (+ my 2) (- w 8) (- doc-h 5)
                                (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 1 :sunken-p t)
        (let* ((obj-str (truncate-text (front-panel-mouse-doc-obj fp) 38))
               (obj-w (measure-text obj-str :font :mono-small))
               (obj-x (max 320 (- w obj-w 12)))
               (hints (format nil "[L] ~A   [M] ~A   [R] ~A"
                              (front-panel-mouse-doc-left fp)
                              (front-panel-mouse-doc-mid fp)
                              (front-panel-mouse-doc-right fp)))
               (max-hint-ch (max 20 (truncate (- obj-x 24) 7))))
          (canvas-draw-text canvas (truncate-text hints max-hint-ch)
                            12 (+ my 5) (theme-syn-kw th) :font :mono-small)
          (canvas-draw-text canvas obj-str obj-x (+ my 5) (theme-syn-num th) :font :mono-small))))
    (setf (front-panel-hit-boxes fp) (nreverse boxes)
          (front-panel-dirty-p fp) nil)))

;;; ---------------------------------------------------------------------------
;;; 5. Floating Motif Pop-Up Subpanel Drawer Renderer
;;; ---------------------------------------------------------------------------

(defun %subpanel-items (drawer editor-win)
  (case drawer
    (:editor
     (let ((items '()))
       (when (and (native-window-live-p editor-win)
                  (typep (native-window-app editor-win) 'lisp-editor-app))
         (let ((eapp (native-window-app editor-win)))
           (dolist (b (subseq (editor-buffers eapp) 0 (min 4 (length (editor-buffers eapp)))))
             (let ((buf b))
               (push (list (truncate-text (buffer-name buf) 20)
                           (lambda ()
                             (setf (editor-current-buffer eapp) buf
                                   (native-window-dirty-p editor-win) t)
                             (invoke-command 'focus-window (window-entry editor-win))))
                     items)))))
       (push (list "Open Lisp Editor" (lambda () (invoke-command 'open-editor nil))) items)
       (nreverse items)))
    (:shell
     (list (list "Run Launcher (Sup+Spc)" (lambda () (invoke-command 'open-launcher nil)))
           (list "Lisp Shell (Super+t)"   (lambda () (invoke-command 'open-shell nil)))
           (list "External Terminal"      (lambda () (invoke-command 'spawn-terminal nil)))
           (list "Command Palette"        (lambda () (invoke-command 'open-palette nil)))))
    (:tools
     (list (list "Settings & Keys"        (lambda () (invoke-command 'open-settings nil)))
           (list "Lisp Listener (Sup+l)"  (lambda () (invoke-command 'open-listener nil)))
           (list "Object Inspector (Sup+i)" (lambda () (invoke-command 'open-inspector nil)))
           (list "Document Examiner"      (lambda () (invoke-command 'launch-docs-window nil)))
           (list "Visual Probe (Sup+?)"   (lambda () (invoke-command 'toggle-probe-mode nil)))
           (list "Quit Session (Sup+Esc)" (lambda () (invoke-command 'quit-session nil)))))))

(defun render-front-panel-subpanel (canvas fp screen-x screen-y &key editor-win)
  "Render the open CDE pop-up subpanel drawer into CANVAS and return its hit-boxes."
  (let* ((drawer (front-panel-open-drawer fp))
         (w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (items (%subpanel-items drawer editor-win))
         (boxes '())
         (y 26))
    (canvas-fill-rect canvas 0 0 w h #x161B20FF)
    (canvas-fill-bevel-rect canvas 1 1 (- w 2) (- h 2)
                            (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                            :bevel 2)
    ;; Subpanel header strip
    (canvas-fill-bevel-rect canvas 4 4 (- w 8) 20
                            (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                            :bevel 1)
    (canvas-draw-text canvas (format nil "~A DRAWER" drawer)
                      10 7 (bevel-ramp-fg ar) :font :ui-bold)
    ;; Clickable Motif item buttons
    (dolist (spec items)
      (destructuring-bind (lbl fn) spec
        (when (< (+ y 24) (- h 4))
          (canvas-fill-bevel-rect canvas 6 y (- w 12) 22
                                  (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                  :bevel 2)
          (canvas-draw-text canvas lbl 13 (+ y 4) (bevel-ramp-fg cr) :font :ui)
          (let ((action fn))
            (push (make-presentation-box :x (+ screen-x 6) :y (+ screen-y y)
                                         :w (- w 12) :h 22
                                         :object (list :subpanel-item lbl)
                                         :ptype 'presentation-object
                                         :label lbl
                                         :action-fn (lambda (hh e)
                                                      (declare (ignore hh e))
                                                      (front-panel-close-drawers fp)
                                                      (funcall action)))
                  boxes))
          (incf y 25))))
    (setf (front-panel-subpanel-hit-boxes fp) (nreverse boxes))))

;;; ---------------------------------------------------------------------------
;;; 6. Motif Folder-Tab Strip Renderer (:TABBED Layout Mode)
;;; ---------------------------------------------------------------------------

(defvar *tab-bar-hit-boxes* nil
  "Interactive screen-space PRESENTATION-BOX list for the :TABBED layout folder-tab strip.")

(defun render-motif-tab-bar (canvas engine screen-x screen-y)
  "Render a CDE/Motif folder-tab strip for all tiled windows in ENGINE's active Activity.
Returns the updated *TAB-BAR-HIT-BOXES* list (screen coordinates)."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (tiled (remove-if #'surface-entry-floating-p (engine-list-active-surfaces engine)))
         (n (length tiled))
         (foc-id (engine-focused-surface-id engine))
         (active-entry (or (find foc-id tiled :key #'surface-entry-id) (first tiled)))
         (boxes '()))
    ;; Recessed Motif tab-tray background + bottom ridge line
    (canvas-fill-bevel-rect canvas 0 0 w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                            :bevel 1 :sunken-p t)
    (canvas-fill-rect canvas 0 (1- h) w 1 (bevel-ramp-lo cr))
    (when (> n 0)
      (let* ((active-idx (1+ (or (position active-entry tiled) 0)))
             (badge (format nil "TABBED ~D/~D" active-idx n))
             (badge-w (+ (measure-text badge :font :mono-small) 16))
             (avail-w (max 80 (- w badge-w 12)))
             (tab-gap 3)
             (tab-w (max 76 (min 260 (truncate (- avail-w (* tab-gap (1- n))) n))))
             (tx 4))
        (loop for entry in tiled
              for idx from 1 do
                (let* ((e entry)
                       (act-p (eq e active-entry))
                       (ty (if act-p 2 5))
                       (th-h (- h ty (if act-p 0 1)))
                       (ramp (if act-p ar cr))
                       (raw-title (if (> (length (surface-entry-title e)) 0)
                                      (surface-entry-title e)
                                      (surface-entry-app-id e)))
                       (close-w 18)
                       (close-y (+ ty (max 2 (truncate (- th-h 14) 2))))
                       (max-chars (max 4 (truncate (- tab-w close-w 26) 7)))
                       (lbl (format nil "~D: ~A" idx (truncate-text raw-title max-chars))))
                  (when (< (+ tx 32) (- w badge-w 4))
                    (let ((draw-w (min tab-w (- w badge-w 6 tx))))
                      ;; Raised Motif folder tab (active merges seamlessly downward!)
                      (canvas-fill-bevel-rect canvas tx ty draw-w th-h
                                              (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                              :bevel (if act-p 2 1))
                      (when act-p
                        ;; Seamless open bottom seam on the active tab
                        (canvas-fill-rect canvas (+ tx 2) (- h 2) (max 4 (- draw-w 4)) 2
                                          (bevel-ramp-base ramp)))
                      (canvas-draw-text canvas lbl (+ tx 8) (+ ty (if act-p 5 4))
                                        (bevel-ramp-fg ramp)
                                        :font (if act-p :ui-bold :ui-small))
                      ;; Inline [x] close control on the tab's right edge
                      (when (>= draw-w 60)
                        (let ((cx (+ tx draw-w (- close-w) -3)))
                          (canvas-fill-bevel-rect canvas cx close-y 14 14
                                                  (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                                  :bevel 1)
                          (canvas-draw-text canvas "x" (+ cx 4) (+ close-y 0)
                                            (bevel-ramp-fg cr) :font :mono-small)
                          (push (make-presentation-box
                                 :x (+ screen-x cx) :y (+ screen-y close-y) :w 14 :h 14
                                 :object (cons :tab-close e) :ptype 'desktop-window
                                 :label (format nil "[x] ~A" raw-title)
                                 :action-fn (lambda (hh eng)
                                              (declare (ignore hh eng))
                                              (invoke-command 'close-window e)))
                                boxes)))
                      ;; Main tab body hit-box (click = focus tab!)
                      (push (make-presentation-box
                             :x (+ screen-x tx) :y (+ screen-y ty)
                             :w (max 20 (- draw-w close-w 4)) :h th-h
                             :object e :ptype 'desktop-window
                             :label (format nil "Tab ~D: ~A" idx raw-title)
                             :action-fn (lambda (hh eng)
                                          (declare (ignore hh eng))
                                          (invoke-command 'focus-window e)))
                            boxes)
                      (incf tx (+ draw-w tab-gap))))))
        ;; Right-side [TABBED i/N] badge pill (click cycles layout)
        (let ((bx (- w badge-w 4)))
          (canvas-fill-bevel-rect canvas bx 4 badge-w (- h 8)
                                  (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr) :bevel 1)
          (canvas-draw-text canvas badge (+ bx 8) 7 (bevel-ramp-fg cr) :font :mono-small)
          (push (make-presentation-box
                 :x (+ screen-x bx) :y (+ screen-y 4) :w badge-w :h (- h 8)
                 :object :tabbed-badge :ptype 'presentation-object
                 :label badge
                 :action-fn (lambda (hh eng)
                              (declare (ignore hh eng))
                              (invoke-command 'switch-layout-mode :cycle)))
                boxes))))
    (setf *tab-bar-hit-boxes* (nreverse boxes))))
