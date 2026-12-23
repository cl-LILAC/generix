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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*hardware-rack-open-fn* *front-panel-async-probes-p*
            define-bar-widget list-bar-items set-bar-item-enabled move-bar-item
            remove-bar-widget export-bar-layout apply-bar-layout bar-customizer-app
            open-bar-customizer bar-item bar-widget bar-item-bar bar-item-slot bar-item-order bar-item-enabled-p)))

(defvar generix.session:*active-session* nil)
(defclass bar-item ()
  ((name          :initarg :name          :reader instrument-name)
   (width         :initarg :width         :initform 116 :reader instrument-width)
   (documentation :initarg :documentation :initform ""  :reader %instrument-doc)
   (bar :initarg :bar :initform :front-panel :reader default-bar)
   (slot :initarg :slot :initform :center :reader default-slot)
   (order :initarg :order :initform nil :reader default-order)
   (enabled :initarg :enabled-p :initform t :reader default-enabled-p)))

(defclass panel-instrument (bar-item)
  ((render-fn     :initarg :render-fn     :reader %instrument-render-fn)
   (poll-fn       :initarg :poll-fn       :initform nil :reader %instrument-poll-fn)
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

(defvar *hardware-rack-open-fn* nil
  "Optional function of one bay keyword, installed by generix/hardware-rack.")

(defun instrument-rack-tab (inst)
  (case (instrument-name inst)
    (:volume-meter :audio) (:network-badge :network) (:battery-gauge :power)))

(defmethod describe-pointer-actions ((inst panel-instrument))
  (when (and *hardware-rack-open-fn* (instrument-rack-tab inst))
    (return-from describe-pointer-actions
      (values (%instrument-doc inst)
              (if (eq :volume-meter (instrument-name inst)) "Mute / wheel: level" "Refresh")
              "Splice into Listener" "Hardware Rack")))
  (values (format nil "#<INSTRUMENT ~S>" (instrument-name inst))
          "Interact / Inspect Instrument"
          "Splice into Listener"
          "Edit Instrument Source"))

(defvar *panel-instruments* (make-hash-table :test #'eq))
(defvar *panel-instrument-order* nil)

(defun find-panel-instrument (name)
  (or (gethash name *panel-instruments*)
      (and (eq name :audio-gauge) (gethash :volume-meter *panel-instruments*))))

(defun list-panel-instruments ()
  (loop for name in *panel-instrument-order*
        for inst = (gethash name *panel-instruments*)
        when inst collect inst))

(defun define-panel-instrument (name &key (width 116) (documentation "") render-fn click-fn after
                                          (bar :front-panel) poll-fn)
  "Register instrument NAME. BAR sets the initial zone. Optional POLL-FN takes
monotonic milliseconds and returns true when the display changed. The first
registration takes the bay after the instrument named AFTER, or the last bay.
Redefinition keeps its bay."
  (when (and (fboundp 'bar-item) (typep (bar-item name) 'bar-widget))
    (error "A retained widget already owns ~S." name))
  (let ((inst (make-instance 'panel-instrument
                             :name name
                             :width width
                             :documentation documentation
                             :bar bar :poll-fn poll-fn
                             :render-fn render-fn
                             :click-fn click-fn)))
    (setf (gethash name *panel-instruments*) inst)
    (unless (member name *panel-instrument-order*)
      (let ((tail (member after *panel-instrument-order*)))
        (if tail
            (setf (cdr tail) (cons name (cdr tail)))
            (setf *panel-instrument-order* (append *panel-instrument-order* (list name))))))
    (when (fboundp 'bar-definitions-changed) (bar-definitions-changed))
    inst))

;;; ---------------------------------------------------------------------------
;;; 2. Front Panel Live State (Telemetry Ring, Drawers, Genera Mouse-Doc Strip)
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-top-bar-segment remove-top-bar-segment set-top-bar-custom-text *top-bar-segments*)))

(defstruct top-bar-segment name function order text)
(defvar *top-bar-segments* nil)
(defvar *rendered-segments* nil)
(defvar *segment-text* "")

(defun define-top-bar-segment (name fn &key (order 0))
  "Register or replace a small status producer. FN takes no arguments and returns a string or NIL.
Return cached strings to keep idle sampling allocation-free."
  (check-type name symbol)
  (check-type fn (or function symbol))
  (check-type order real)
  (setf *top-bar-segments*
        (stable-sort (append (remove name *top-bar-segments* :key #'top-bar-segment-name)
                             (list (make-top-bar-segment :name name :function fn :order order)))
                     #'< :key #'top-bar-segment-order))
  name)

(defun remove-top-bar-segment (name)
  (setf *top-bar-segments* (remove name *top-bar-segments* :key #'top-bar-segment-name))
  name)

(defun set-top-bar-custom-text (string)
  "Set the final user status segment. An empty string clears it."
  (check-type string string)
  (if (zerop (length string)) (remove-top-bar-segment :custom-text)
      (define-top-bar-segment :custom-text (constantly (copy-seq string)) :order most-positive-fixnum))
  string)

(defun sample-top-bar-segments ()
  (let* ((segments *top-bar-segments*) (changed (not (eq segments *rendered-segments*))))
    (dolist (segment segments)
      (let ((text (when (top-bar-segment-function segment)
                    (handler-case (funcall (top-bar-segment-function segment))
                      (error () (setf (top-bar-segment-function segment) nil))))))
        (unless (stringp text) (setf text ""))
        (unless (and (top-bar-segment-text segment) (string= text (top-bar-segment-text segment)))
          (setf (top-bar-segment-text segment) (copy-seq text) changed t))))
    (when changed
      (setf *rendered-segments* segments
            *segment-text* (with-output-to-string (out)
                             (dolist (s segments)
                               (when (plusp (length (top-bar-segment-text s)))
                                 (write-string " | " out) (write-string (top-bar-segment-text s) out))))))
    *segment-text*))

(defvar *bar-revision* 0)
(defstruct bar-image pixels (w 0 :type fixnum) (h 0 :type fixnum) (x 0) (y 0) (revision -1) (theme -1) engine)

(declaim (inline copy-bar-bytes))
(sb-alien:define-alien-routine ("memcpy" copy-bar-bytes) sb-alien:void
  (dst sb-sys:system-area-pointer) (src sb-sys:system-area-pointer) (bytes sb-alien:size-t))

(defun transfer-bar-image (image canvas x y save)
  (declare (type fixnum x y) (optimize (speed 3)))
  (let* ((pixels (bar-image-pixels image))
         (sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (px0 (if hi-p (canvas-scale-px x sfp) x))
         (py0 (if hi-p (canvas-scale-px y sfp) y))
         (px1 (if hi-p
                  (min (the fixnum (canvas-pixel-width canvas))
                       (canvas-scale-px (the fixnum (+ x (bar-image-w image))) sfp))
                  (the fixnum (+ x (bar-image-w image)))))
         (py1 (if hi-p
                  (min (the fixnum (canvas-pixel-height canvas))
                       (canvas-scale-px (the fixnum (+ y (bar-image-h image))) sfp))
                  (the fixnum (+ y (bar-image-h image)))))
         (pw (max 0 (the fixnum (- px1 px0))))
         (ph (max 0 (the fixnum (- py1 py0))))
         (stride (canvas-stride canvas))
         (row (the fixnum (ash pw 2))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum px0 py0 px1 py1 pw ph stride row))
    (when (and (plusp pw) (plusp ph) pixels
               (= (length (the (simple-array (unsigned-byte 8) (*)) pixels))
                  (the fixnum (* row ph))))
      (sb-sys:with-pinned-objects (pixels)
        (let ((data (sb-sys:vector-sap pixels))
              (src (sb-sys:sap+ (canvas-sap canvas)
                                (the fixnum (+ (the fixnum (* py0 stride)) (the fixnum (ash px0 2)))))))
          (flet ((transfer (a b n) (if save (copy-bar-bytes a b n) (copy-bar-bytes b a n))))
            (declare (inline transfer))
            (if (= row stride)
                (transfer data src (the fixnum (* row ph)))
                (dotimes (i ph)
                  (transfer (sb-sys:sap+ data (the fixnum (* row i)))
                            (sb-sys:sap+ src (the fixnum (* stride i)))
                            row)))))))))

(defun bar-image-valid-p (image engine x y w h &optional canvas)
  (and image
       (not (and canvas (generix.canvas::%canvas-gpu-dl canvas)))
       (eq engine (bar-image-engine image))
       (= w (bar-image-w image)) (= h (bar-image-h image))
       (= x (bar-image-x image)) (= y (bar-image-y image))
       (= *bar-revision* (bar-image-revision image)) (= (theme-generation) (bar-image-theme image))
       (or (null canvas)
           (let* ((sfp (canvas-scale-fp canvas))
                  (pw (if (> sfp +canvas-scale-fp-one+)
                          (min (canvas-pixel-width canvas) (canvas-scale-px w sfp))
                          w))
                  (ph (if (> sfp +canvas-scale-fp-one+)
                          (min (canvas-pixel-height canvas) (canvas-scale-px h sfp))
                          h)))
             (and (bar-image-pixels image)
                  (= (length (bar-image-pixels image)) (* pw ph 4)))))))

(defun save-bar-image (old canvas engine x y w h canvas-x canvas-y)
  (when (generix.canvas::%canvas-gpu-dl canvas)
    (return-from save-bar-image nil))
  (let* ((sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (px0 (if hi-p (canvas-scale-px canvas-x sfp) canvas-x))
         (py0 (if hi-p (canvas-scale-px canvas-y sfp) canvas-y))
         (px1 (if hi-p (min (canvas-pixel-width canvas) (canvas-scale-px (+ canvas-x w) sfp)) (+ canvas-x w)))
         (py1 (if hi-p (min (canvas-pixel-height canvas) (canvas-scale-px (+ canvas-y h) sfp)) (+ canvas-y h)))
         (pw (max 0 (- px1 px0)))
         (ph (max 0 (- py1 py0)))
         (size (* pw ph 4))
         (image (or old (make-bar-image))))
    (unless (= size (length (bar-image-pixels image)))
      (setf (bar-image-pixels image) (make-array size :element-type '(unsigned-byte 8))))
    (setf (bar-image-x image) x (bar-image-y image) y (bar-image-w image) w (bar-image-h image) h
          (bar-image-revision image) *bar-revision* (bar-image-theme image) (theme-generation)
          (bar-image-engine image) engine)
    (transfer-bar-image image canvas canvas-x canvas-y t)
    image))

(defvar *front-panel-async-probes-p* t
  "When T, hardware instrument :RENDER-FN reads cached state without blocking and
schedules TTL refreshes on a single-flight background thread. Bind to NIL for
strictly synchronous probes in deterministic tests.")

(defvar *probe-lock* (sb-thread:make-mutex :name "front-panel-probes"))
(defvar *hardware-probe-generation* 0
  "Monotonic counter incremented only when a background hardware probe observes a value change.")

(defun %litho-show-wholine-p ()
  "Return T when the optional Chroma Lithograph bottom Wholine is enabled (0 B allocation)."
  (and (find-setting :litho-show-wholine)
       (not (null (setting-value :litho-show-wholine)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(front-panel-target-height)))

(defun front-panel-target-height (&optional (th (active-theme)))
  "Return the target logical height in pixels for the bottom Front Panel under theme TH.
Under Chroma Lithograph returns 64 when :LITHO-SHOW-WHOLINE is enabled (40px Plinth +
24px Wholine), or 40 for the default sleek Wholine-free single-row Plinth. Under Motif /
BeOS / Amiga returns 94."
  (if (and th (litho-theme-p th))
      (if (%litho-show-wholine-p) 64 40)
      94))

;; The strip above the Front Panel retains its public canvas and cache. Other
;; outputs need their own backing pixels, local hit boxes and retained UI roots.
(defstruct extra-strip output-id canvas (texture +hal-handle-null+) cache boxes
  (rect (make-array 4 :element-type 'single-float :initial-element 0f0)))

(defvar *extra-strip* nil "Dynamically bound while painting or routing input to an additional top strip.")

(defclass front-panel-state ()
  ((widget-engine :initform nil :accessor widget-engine)
   (finish :initform nil :accessor panel-finish)
   (hardware-probe-gen :initform *hardware-probe-generation* :accessor panel-hardware-probe-gen)
   (lambda-state :initform :idle :accessor lambda-led-state)
   (lambda-model-state :initform :idle :accessor lambda-model-state)
   (lambda-generation :initform -1 :accessor lambda-generation)
   (lambda-pulse-until :initform 0 :accessor lambda-pulse-until)
   (front-cache :initform nil :accessor front-cache)
   (top-cache :initform nil :accessor top-cache)
   (top-widget-boxes :initform nil :accessor top-widget-boxes)
   (extra-strips :initform nil :accessor extra-strips)
   (rename-target :initform nil :accessor rename-target)
   (rename-text :initform "" :accessor rename-text)
   (panel-interactive :initform t :accessor panel-interactive-p)
   (dock-latched :initform nil :accessor dock-latched-p)
   (edge-revealed :initform nil :accessor edge-revealed-p)
   (dock-height :initform (front-panel-target-height (active-theme)) :accessor dock-height)
   (super-held :initform nil :accessor super-held-p)
   (mounts :initform nil :accessor panel-mounts)
   (session :initform nil :accessor panel-session)
   (theme-generation :initform nil :accessor panel-generation)
   (hover :initform nil :accessor hovered-mount)
   (focus :initform nil :accessor focused-mount)
   (focus-surface :initform nil :accessor panel-focus-surface)
   (capture :initform nil :accessor captured-mount)
   (target :initform nil :accessor captured-node)
   (button :initform nil :accessor captured-button)
   (swallow :initform nil :accessor pending-release)
   (activity-page :initform 0 :accessor activity-page)
   (last-active :initform nil :accessor last-active)
   (open-drawer       :initarg :open-drawer       :initform nil :accessor front-panel-open-drawer)
   (drawer-anchor-x   :initarg :drawer-anchor-x   :initform 0   :accessor front-panel-drawer-anchor-x)
   (drawer-anchor-y   :initarg :drawer-anchor-y   :initform nil :accessor front-panel-drawer-anchor-y)
   (drawer-anchor-zone :initarg :drawer-anchor-zone :initform :front-panel :accessor front-panel-drawer-anchor-zone)
   (hit-boxes         :initarg :hit-boxes         :initform nil :accessor front-panel-hit-boxes)
   (subpanel-hit-boxes :initarg :subpanel-hit-boxes :initform nil :accessor front-panel-subpanel-hit-boxes)
   (dirty-p           :initarg :dirty-p           :initform t   :accessor front-panel-dirty-p :reader panel-needs-paint-p)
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

(setf (documentation 'front-panel-drawer-anchor-zone 'function)
      "Return or set the bar zone (:FRONT-PANEL or :TOP-STRIP) anchoring the open subpanel drawer."
      (documentation 'front-panel-drawer-anchor-y 'function)
      "Return or set the optional Y coordinate anchoring a top-strip drop-down drawer.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'front-panel-pulse-lambda-led))

(defun lambda-agent-state ()
  ;; The public enumeration helpers copy lists. Walk the compositor-owned live
  ;; endpoints read-only here so even a burst of agent updates allocates nothing.
  (let ((state :idle))
    (dolist (endpoint generix.side2::*endpoints* state)
      (let ((daemon (generix.side2:endpoint-daemon endpoint)))
        (when (and daemon (generix.side2:side2-daemon-live-p daemon))
          (dolist (agent (generix.side2:side2-daemon-agents daemon))
            (case (generix.side2:side2-session-display-state agent)
              (:blocked (return-from lambda-agent-state :blocked))
              (:working (setf state :working)))))))))

(defun update-lambda-led (fp)
  (let ((generation (generix.side2:side2-model-generation)))
    (unless (= generation (lambda-generation fp))
      ;; The agent bank also shows counts, prompts and the link. These
      ;; can change while the lambda LED stays the same. Grid frames
      ;; have their own damage tracking and leave the model untouched.
      (setf (lambda-generation fp) generation
            (lambda-model-state fp) (lambda-agent-state)
            (front-panel-dirty-p fp) t)))
  (when (and (plusp (lambda-pulse-until fp))
             (>= (get-internal-real-time) (lambda-pulse-until fp)))
    (setf (lambda-pulse-until fp) 0))
  (let ((state (if (and (eq :idle (lambda-model-state fp)) (plusp (lambda-pulse-until fp)))
                   :eval (lambda-model-state fp))))
    (unless (eq state (lambda-led-state fp))
      (setf (lambda-led-state fp) state (front-panel-dirty-p fp) t))
    state))

(defun front-panel-pulse-lambda-led (fp &optional (kind :eval))
  "Flash gold for 450 ms after an evaluation. Active agent signals take priority."
  (when (eq kind :eval)
    (setf (lambda-pulse-until fp)
          (+ (get-internal-real-time) (ceiling (* 450 internal-time-units-per-second) 1000)))
    (update-lambda-led fp)))

(defmethod panel-needs-paint-p :before ((fp front-panel-state))
  (let ((finish (theme-chrome-finish)))
    (unless (eq finish (panel-finish fp))
      (setf (panel-finish fp) finish (top-cache fp) nil (front-panel-dirty-p fp) t)
      (when (panel-session fp)
        (let ((session (panel-session fp)))
          (setf (generix.session::session-top-bar-dirty-p session) t)
          (when (front-panel-open-drawer fp)
            (setf (engine-subpanel-texture (generix.session:session-engine session))
                  +hal-handle-null+))))))
  (let ((pgen *hardware-probe-generation*))
    (unless (eql pgen (panel-hardware-probe-gen fp))
      (setf (panel-hardware-probe-gen fp) pgen
            (front-panel-dirty-p fp) t)))
  (update-lambda-led fp))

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
  (setf (front-panel-dirty-p fp) t)
  (let ((a (front-panel-arena-samples fp))
        (g (front-panel-gc-samples fp))
        (n (length (front-panel-arena-samples fp))))
    (loop for i from 0 below (1- n) do
      (setf (aref a i) (aref a (1+ i))
            (aref g i) (aref g (1+ i))))
    (setf (aref a (1- n)) (engine-last-arena-bytes engine)
          (aref g (1- n)) (engine-last-gc-bytes engine))))

(defmethod (setf front-panel-open-drawer) :around (value (fp front-panel-state))
  (let ((old (front-panel-open-drawer fp)))
    (prog1 (call-next-method)
      (unless (eq old value)
        (generix.ui:ui-play-sound (if value :open :close))))))

(defun front-panel-toggle-drawer (fp drawer-name anchor-x &key (zone :front-panel) anchor-y)
  "Toggle subpanel/popover DRAWER-NAME anchored at ANCHOR-X in ZONE (:FRONT-PANEL or :TOP-STRIP)."
  (setf (front-panel-open-drawer fp)
        (if (eq (front-panel-open-drawer fp) drawer-name) nil drawer-name)
        (front-panel-drawer-anchor-x fp) anchor-x
        (front-panel-drawer-anchor-zone fp) zone
        (front-panel-drawer-anchor-y fp) anchor-y
        (front-panel-dirty-p fp) t)
  (when (and (panel-session fp) (front-panel-open-drawer fp))
    (setf (engine-subpanel-texture (generix.session:session-engine (panel-session fp))) +hal-handle-null+))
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
  (when (panel-interactive-p fp)
    (or (widget-hit-box fp :front-panel sx sy) (%box-hit-test (front-panel-hit-boxes fp) sx sy))))

(defun front-panel-subpanel-hit-test (fp sx sy)
  (when (front-panel-open-drawer fp)
    (or (widget-hit-box fp :drawer sx sy) (%box-hit-test (front-panel-subpanel-hit-boxes fp) sx sy))))

;;; ---------------------------------------------------------------------------
;;; Layout records contain only data. Keeping preferences separate from definitions
;;; allows config to be loaded before the application which supplies a widget.
(defgeneric drawer-dimensions (drawer)
  (:documentation "Return (VALUES WIDTH HEIGHT) in logical pixels for subpanel or popover DRAWER."))

(defgeneric drawer-builder (drawer)
  (:documentation "Return a nullary UI-NODE builder function for DRAWER's retained popover body, or NIL."))

(defgeneric drawer-title (drawer)
  (:documentation "Return the title string painted in DRAWER's header bar."))

(defmethod drawer-dimensions (drawer)
  (declare (ignore drawer))
  (values 196 140))

(defmethod drawer-dimensions ((drawer (eql :tools)))
  (values 196 (+ 185 (if *hardware-rack-open-fn* 25 0)
                 (if (find-command 'open-epoch) 25 0))))

(defmethod drawer-builder (drawer)
  (declare (ignore drawer))
  nil)

(defmethod drawer-title (drawer)
  (format nil "~A DRAWER" drawer))

(defmethod drawer-title ((drawer bar-item))
  (string-capitalize (substitute #\Space #\- (symbol-name (instrument-name drawer)))))

(defclass bar-widget (bar-item)
  ((builder :initarg :builder :reader widget-builder)
   (drawer :initarg :drawer-fn :reader widget-drawer)
   (drawer-width :initarg :drawer-width :initform nil :reader widget-drawer-width)
   (drawer-height :initarg :drawer-height :initform nil :reader widget-drawer-height)))

(defmethod drawer-builder ((item bar-widget))
  (widget-drawer item))

(defmethod drawer-dimensions ((item bar-widget))
  (values (or (widget-drawer-width item) 196)
          (or (widget-drawer-height item) 140)))

(defmethod present-object ((item bar-widget))
  (values 'presentation-object (format nil "Bar widget ~S" (instrument-name item))))

(defvar *widgets* nil)
(defvar *bar-layout* nil)
(defvar *bar-panels* (make-hash-table :weakness :key))


(defun bar-item (name)
  (or (find name *widgets* :key #'instrument-name) (find-panel-instrument name)))

(defun layout-row (item) (assoc (instrument-name item) *bar-layout*))
(defun bar-item-bar (item) (or (second (layout-row item)) (default-bar item)))
(defun bar-item-slot (item) (or (third (layout-row item)) (default-slot item)))
(defun bar-item-order (item)
  (or (fourth (layout-row item)) (default-order item)
      (position (instrument-name item) *panel-instrument-order*) 0))
(defun bar-item-enabled-p (item)
  (let ((row (layout-row item))) (if row (fifth row) (default-enabled-p item))))

(defun item-precedes-p (a b)
  (let ((as (position (bar-item-slot a) '(:left :center :right)))
        (bs (position (bar-item-slot b) '(:left :center :right))))
    (or (< as bs) (and (= as bs) (< (bar-item-order a) (bar-item-order b))))))

(defun list-bar-items (&key bar enabled-only)
  "Return descriptions in display order, including disabled items unless ENABLED-ONLY."
  (stable-sort (loop for item in (append (list-panel-instruments) *widgets*)
                     when (and (or (null bar) (eq bar (bar-item-bar item)))
                               (or (not enabled-only) (bar-item-enabled-p item)))
                       collect item)
               #'item-precedes-p))

(defun define-bar-widget (name &key (bar :front-panel) (slot :left) (order 0)
                                    (width 116) (enabled-p t) builder drawer-fn (doc ""))
  "Mount a retained subtree. BUILDER and optional DRAWER-FN are nullary function
designators returning a fresh UI-NODE per panel. SLOT selects the :LEFT,
:CENTER or :RIGHT group within the instrument area; ORDER sorts within a group.
Redefinition replaces live trees and preserves the user's layout preferences."
  (check-type name keyword)
  (check-type bar (member :front-panel :top-strip))
  (check-type slot (member :left :center :right))
  (check-type order integer)
  (check-type width (integer 1 65535))
  (check-type enabled-p boolean)
  (check-type doc string)
  (unless (or (functionp builder) (and (symbolp builder) (fboundp builder)))
    (error "Invalid builder for ~S: ~S" name builder))
  (when (and drawer-fn (not (or (functionp drawer-fn) (and (symbolp drawer-fn) (fboundp drawer-fn)))))
    (error "Invalid drawer for ~S: ~S" name drawer-fn))
  (when (find-panel-instrument name) (error "An instrument already owns ~S." name))
  (let ((old (find name *widgets* :key #'instrument-name))
        (item (make-instance 'bar-widget :name name :bar bar :slot slot :order order
                             :width width :enabled-p enabled-p :documentation doc
                             :builder builder :drawer-fn drawer-fn)))
    (setf *widgets* (if old (substitute item old *widgets*) (append *widgets* (list item))))
    (bar-definitions-changed)
    item))

(defun item-record (item)
  (list (instrument-name item) (bar-item-bar item) (bar-item-slot item)
        (bar-item-order item) (bar-item-enabled-p item)))

(defun export-bar-layout (&optional path)
  "Return a fresh, readable (:BAR-LAYOUT 1 rows) spec. Optionally save it atomically."
  (let ((spec (list :bar-layout 1
                    (append (mapcar #'item-record (list-bar-items))
                            (loop for row in *bar-layout* unless (bar-item (first row))
                                  collect (copy-list row))))))
    (when path
      (ensure-directories-exist path)
      (uiop:with-temporary-file (:stream out :pathname tmp
                                  :directory (uiop:pathname-directory-pathname (merge-pathnames path))
                                  :keep t)
        (unwind-protect
             (progn (with-standard-io-syntax (write spec :stream out)) (terpri out) (close out)
                    (uiop:rename-file-overwriting-target tmp path))
          (when (probe-file tmp) (delete-file tmp)))))
    spec))

(defun read-layout (stream)
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
      ;; No reader dispatch, including evaluation, structure constructors or circular data.
      (set-macro-character #\# (lambda (s c) (declare (ignore s c)) (error "Invalid layout syntax")))
      (let ((spec (read stream t)) (end (gensym)))
        (unless (eq end (read stream nil end)) (error "Trailing layout data"))
        spec))))

(defun layout-rows (spec)
  (unless (and (= 3 (or (list-length spec) -1)) (eq (first spec) :bar-layout)
               (eql (second spec) 1) (list-length (third spec)))
    (error "Invalid bar layout header"))
  (let ((seen nil))
    (dolist (row (third spec))
      (unless (and (= 5 (or (list-length row) -1)) (symbolp (first row)) (first row)
                   (not (member (first row) seen)) (member (second row) '(:front-panel :top-strip))
                   (member (third row) '(:left :center :right)) (integerp (fourth row))
                   (typep (fifth row) 'boolean))
        (error "Invalid or duplicated bar layout item"))
      (push (first row) seen)))
  (copy-tree (third spec)))

(defun load-layout-setting (name value)
  (declare (ignore name))
  (setf *bar-layout* (unless (zerop (length value))
                       (with-input-from-string (in value) (layout-rows (read-layout in)))))
  (bar-definitions-changed))

(defun valid-layout-string-p (text)
  (and (stringp text)
       (or (zerop (length text))
           (handler-case (with-input-from-string (in text) (layout-rows (read-layout in)) t)
             (error () nil)))))

(define-setting :bar-layout (satisfies valid-layout-string-p) ""
  "Saved Front Panel and top strip item positions and visibility.")
(register-setting-observer :bar-layout 'load-layout-setting)

(defun apply-bar-layout (spec)
  "Apply a complete layout spec or read it from a pathname. Validate before publishing."
  (when (or (pathnamep spec) (stringp spec))
    (setf spec (with-open-file (in spec) (read-layout in))))
  (layout-rows spec)
  (setf (setting-value :bar-layout) (with-standard-io-syntax (write-to-string spec)))
  spec)

(defun set-bar-item-enabled (name enabled)
  (check-type enabled boolean)
  (let* ((item (or (bar-item name) (error "Unknown bar item ~S" name)))
         (spec (export-bar-layout)))
    (setf (fifth (assoc (instrument-name item) (third spec))) enabled)
    (apply-bar-layout spec)
    enabled))

(defun move-bar-item (name direction)
  "Move one place :LEFT or :RIGHT on the item's current bar, crossing slot groups as needed."
  (check-type direction (member :left :right))
  (let* ((item (or (bar-item name) (error "Unknown bar item ~S" name)))
         (items (list-bar-items :bar (bar-item-bar item)))
         (pos (position item items))
         (to (+ pos (if (eq direction :left) -1 1))))
    (when (< -1 to (length items))
      (let ((spec (export-bar-layout)) (slots (mapcar #'bar-item-slot items)))
        (rotatef (nth pos items) (nth to items))
        (loop for entry in items for slot in slots for i from 0
              for row = (assoc (instrument-name entry) (third spec))
              do (setf (third row) slot (fourth row) i))
        (apply-bar-layout spec)))
    item))

(defun remove-bar-widget (name)
  "Unregister a retained widget and discard its saved position."
  (let ((old (find name *widgets* :key #'instrument-name)))
    (when old
      (setf *widgets* (remove old *widgets*))
      (let ((spec (export-bar-layout)))
        (setf (third spec) (remove name (third spec) :key #'first))
        (apply-bar-layout spec))
      t)))

;;; Each panel owns its widget trees. Geometry is relative to the widget root
;;; for toolkit events, canvas-local for painting, and screen-local for picking.
(defclass bar-mount ()
  ((item :initarg :item :reader mounted-item)
   (panel :initarg :panel :reader mount-panel)
   (surface :initarg :surface :reader mount-surface)
   (strip :initarg :strip :initform nil :reader mount-strip)
   (root :initarg :root :reader mount-root)
   (x :initform 0 :accessor mount-x) (y :initform 0 :accessor mount-y)
   (visible :initform nil :accessor mount-visible-p)
   (dirty :initform t :accessor native-window-dirty-p)
   (damage :initform nil :accessor generix.windows::window-damage)))

(defvar *backend-panels* (make-hash-table :weakness :key))

(defun dirty-mount (mount)
  (let* ((fp (mount-panel mount)) (s (panel-session fp)))
    (when (mount-visible-p mount)
      (ecase (mount-surface mount)
        (:front-panel (setf (front-panel-dirty-p fp) t))
        (:top-strip (setf (top-cache fp) nil)
                    (when s (setf (generix.session::session-top-bar-dirty-p s) t)))
        (:drawer (when s (setf (engine-subpanel-texture (generix.session:session-engine s))
                               +hal-handle-null+)))))))

(defmethod (setf native-window-dirty-p) :after (value (mount bar-mount))
  (when value (dirty-mount mount)))

(defun sync-bar-grab (fp)
  (when (panel-session fp) (generix.session::sync-input-grab (panel-session fp))))

(defun release-bar-capture (fp &key cancel)
  (when (captured-mount fp)
    (let ((node (captured-node fp)) (button (captured-button fp)))
      (setf (captured-mount fp) nil (captured-node fp) nil (captured-button fp) nil)
      (when cancel
        (pushnew button (pending-release fp))
        (generix.ui:ui-handle-pointer node :cancel 0 0 button 0))
      (sync-bar-grab fp))))

(defmethod generix.ui::host-repair-input ((mount bar-mount) root)
  (let ((fp (mount-panel mount)))
    (when (and (eq mount (captured-mount fp))
               (not (generix.ui::eligible-p (captured-node fp) root)))
      (release-bar-capture fp :cancel t))))

(defmethod generix.ui::host-presentation-action ((mount bar-mount) node action)
  (let ((session (panel-session (mount-panel mount))))
    (when session (generix.ui::host-presentation-action session node action))))

(defun strip-cache (fp)
  (if *extra-strip* (extra-strip-cache *extra-strip*) (top-cache fp)))

(defun (setf strip-cache) (value fp)
  (if *extra-strip* (setf (extra-strip-cache *extra-strip*) value) (setf (top-cache fp) value)))

(defun strip-boxes (fp)
  (if *extra-strip* (extra-strip-boxes *extra-strip*) (top-widget-boxes fp)))

(defun (setf strip-boxes) (value fp)
  (if *extra-strip* (setf (extra-strip-boxes *extra-strip*) value) (setf (top-widget-boxes fp) value)))

(defun strip-rect (engine)
  (if *extra-strip* (extra-strip-rect *extra-strip*) (engine-top-bar-rect engine)))

(defun strip-output-id (engine)
  (cond (*extra-strip* (extra-strip-output-id *extra-strip*))
        ((engine-panel-output engine) (output-entry-id (engine-panel-output engine)))
        (t (engine-output-id engine))))

(defun extra-strip-at (fp x y)
  (dolist (strip (extra-strips fp))
    (let ((r (extra-strip-rect strip)))
      (when (and (<= (aref r 0) x) (< x (+ (aref r 0) (aref r 2)))
                 (<= (aref r 1) y) (< y (+ (aref r 1) (aref r 3))))
        (return strip)))))

(defun same-bar-p (mount surface)
  (and (eq surface (mount-surface mount))
       (or (not (eq surface :top-strip)) (eq (mount-strip mount) *extra-strip*))))

(defun bar-mount-for (fp item surface)
  (or (find-if (lambda (m) (and (eq item (mounted-item m)) (same-bar-p m surface)))
               (panel-mounts fp))
      (let* ((node (funcall (if (eq surface :drawer) (drawer-builder item) (widget-builder item))))
             (root (progn
                     (check-type node generix.ui:ui-node)
                     (when (or (generix.ui:ui-parent node)
                               (and (typep node 'generix.ui:ui-root) (generix.ui::root-window node)))
                       (error "The builder for ~S returned an already mounted widget."
                              (if (typep item 'bar-item) (instrument-name item) item)))
                     (if (typep node 'generix.ui:ui-root) node
                         (make-instance 'generix.ui:ui-root :children (list node)))))
             (mount (make-instance 'bar-mount :item item :panel fp :surface surface :root root
                                   :strip (and (eq surface :top-strip) *extra-strip*))))
        (setf (generix.ui::root-window root) mount (generix.ui::root-host root) mount)
        (push mount (panel-mounts fp))
        mount)))

(defun paint-bar-widget (fp item surface canvas x y w h sx sy)
  (let* ((mount (bar-mount-for fp item surface)) (root (mount-root mount)))
    (setf (mount-visible-p mount) t (mount-x mount) (+ sx x) (mount-y mount) (+ sy y)
          (generix.ui::root-origin-x root) x (generix.ui::root-origin-y root) y)
    (generix.ui::ensure-layout root w h)
    (generix.ui:ui-render root canvas (active-theme) root)
    (setf (generix.windows::window-damage mount) nil (native-window-dirty-p mount) nil)
    mount))

(defun prepare-bar (fp engine surface)
  (setf (widget-engine fp) engine)
  (unless (eql (theme-generation) (panel-generation fp))
    (release-bar-capture fp :cancel t)
    (when (front-panel-open-drawer fp) (setf (engine-subpanel-texture engine) +hal-handle-null+))
    (setf (panel-generation fp) (theme-generation)))
  (dolist (mount (panel-mounts fp))
    (when (same-bar-p mount surface) (setf (mount-visible-p mount) nil)))
  (let ((session generix.session:*active-session*))
    (when (and session (eq fp (generix.session:session-front-panel session))
               (eq engine (generix.session:session-engine session))
               (null (panel-session fp)))
      (let ((next (engine-input-callback engine)))
        (setf (panel-session fp) session (gethash fp *bar-panels*) t
              (gethash (engine-backend engine) *backend-panels*) fp
              (engine-input-callback engine)
              (lambda (kind a b c d &optional (mods 0))
                (unless (route-bar-input fp kind a b c d mods)
                  (when next (funcall next kind a b c d mods)))))))))

(defun active-mount-p (m)
  (and m (mount-visible-p m)
       (let ((fp (mount-panel m)))
         (ecase (mount-surface m)
           (:drawer (eq (front-panel-open-drawer fp) (mounted-item m)))
           (:top-strip (and (panel-session fp)
                            (/= +hal-handle-null+ (engine-top-bar-texture
                                                  (generix.session:session-engine (panel-session fp))))))
           (:front-panel (panel-interactive-p fp))))))

(defun bar-pick (fp sx sy &optional surface)
  (loop for m in (panel-mounts fp) when (and (or (null surface) (eq surface (mount-surface m)))
                                              (active-mount-p m))
        do (let ((node (generix.ui:ui-hit-test (mount-root m) (- (floor sx) (mount-x m))
                                               (- (floor sy) (mount-y m)))))
             (when node (return (values m node))))))

(defun top-protocol-box (fp sx sy)
  (let ((engine (widget-engine fp)) (*extra-strip* (extra-strip-at fp sx sy)))
    (when (and engine (plusp (engine-top-bar-texture engine)))
      (let* ((r (strip-rect engine)) (x (- sx (aref r 0))) (y (- sy (aref r 1))))
        (when (and (<= 0 x) (< x (aref r 2)) (<= 0 y) (< y (aref r 3)))
          (%box-hit-test (strip-boxes fp) x y))))))

(defun widget-hit-box (fp surface sx sy)
  (multiple-value-bind (m node) (bar-pick fp sx sy surface)
    (if node
      (make-presentation-box :x (+ (mount-x m) (generix.ui:ui-x node))
                             :y (+ (mount-y m) (generix.ui:ui-y node))
                             :w (generix.ui:ui-w node) :h (generix.ui:ui-h node)
                             :object (generix.ui:ui-object node) :ptype (generix.ui:ui-ptype node)
                             :label (generix.ui:ui-mouse-doc node)
                             :action-fn (lambda (hud eng)
                                          (declare (ignore hud eng))
                                          (bar-button fp m node sx sy 272 1 0)
                                          (bar-button fp m node sx sy 272 0 0)))
        (when (eq surface :top-strip) (top-protocol-box fp sx sy)))))

(defun bar-focus (fp mount node)
  (let ((old (focused-mount fp)))
    (unless (eq old mount)
      (when old (generix.ui:ui-focus (mount-root old) nil))
      (setf (focused-mount fp) mount
            (panel-focus-surface fp) (and mount (panel-session fp) (engine-focused-surface-id
                                                (generix.session:session-engine (panel-session fp))))))
    (when mount (generix.ui:ui-focus (mount-root mount) node))
    (unless (eq old mount) (sync-bar-grab fp))))

(defun bar-hover (fp mount node)
  (let ((old (hovered-mount fp)))
    (when (and old (not (eq old mount))) (generix.ui::set-hover (mount-root old) nil))
    (setf (hovered-mount fp) mount)
    (when mount
      (generix.ui::set-hover (mount-root mount) node)
      (multiple-value-bind (label left mid right) (generix.ui:ui-mouse-doc node)
        (front-panel-set-mouse-doc fp label left mid right (generix.ui:ui-object node))))))

(defun bar-button (fp mount node sx sy button state mods)
  (let* ((root (mount-root mount)) (x (- (floor sx) (mount-x mount))) (y (- (floor sy) (mount-y mount)))
         (phase (if (= state 1) :press :release))
         (generix.ui::*captured-target* (captured-node fp)))
    (when (and (= button 272) (= state 1))
      (let ((focus (loop for n = node then (generix.ui:ui-parent n) while n
                         when (generix.ui:ui-focusable-p n) return n)))
        (bar-focus fp (and focus mount) focus)))
    (unwind-protect
         (loop for n = node then (generix.ui:ui-parent n) while n do
           (multiple-value-bind (handled capture) (generix.ui:ui-handle-pointer n phase x y button mods)
             (when handled
               (when (and capture (= state 1) (active-mount-p mount) (generix.ui::eligible-p capture root))
                 (setf (captured-mount fp) mount (captured-node fp) capture (captured-button fp) button)
                 (sync-bar-grab fp))
               (return)))
           finally (when (and (= state 1) (= button 274))
                     (generix.ui::host-presentation-action mount node (generix.ui:ui-pointer-action node button))))
      (when (and (zerop state) (eql button (captured-button fp))) (release-bar-capture fp))))
  t)

(defun reconcile-bar-input (fp)
  (let ((focus (focused-mount fp)) (capture (captured-mount fp)))
    (when (and focus (or (not (active-mount-p focus))
                         (and (panel-session fp)
                              (/= (panel-focus-surface fp)
                                  (engine-focused-surface-id (generix.session:session-engine (panel-session fp)))))))
      (bar-focus fp nil nil))
    (when (and capture (not (active-mount-p capture))) (release-bar-capture fp :cancel t))
    (when (and (hovered-mount fp) (not (active-mount-p (hovered-mount fp)))) (bar-hover fp nil nil))))

(defvar *protocol-bar-input* nil)

(defun route-bar-input (fp kind a b c d mods)
  (let* ((s (panel-session fp)) (eng (generix.session:session-engine s))
         (generix.session:*active-session* s)
         (generix.ui::*input-engine* eng))
    (unless (member kind '(:key :pointer-motion :pointer-axis :pointer-button))
      (return-from route-bar-input nil))
    (reconcile-bar-input fp)
    (when (and (eq kind :pointer-button) (zerop d) (member c (pending-release fp)))
      (setf (pending-release fp) (delete c (pending-release fp)))
      (return-from route-bar-input t))
    (when (or (engine-locked-p eng)
              (generix.session::quit-confirmation-p s)
              (generix.tier1:fullscreen-at-point
               eng (if (member kind '(:pointer-motion :pointer-button)) a (engine-pointer-x eng))
                   (if (member kind '(:pointer-motion :pointer-button)) b (engine-pointer-y eng)))
              (generix.session::switcher-ids s) (generix.session::menu-target s)
              (generix.session::inspect-press s)
              (rename-target fp)
              (and (eq kind :pointer-button) (= c 273) (logtest mods #x40))
              (generix.session::capture-window s) (generix.session::%session-drag-mode s)
              (generix.overlay:hud-probe-mode-p (generix.session:session-hud s)))
      (release-bar-capture fp :cancel t)
      (bar-focus fp nil nil)
      (bar-hover fp nil nil)
      (return-from route-bar-input nil))
    (when (eq kind :key)
      (return-from route-bar-input
        (when (and (focused-mount fp) (not (logtest c #x48)))
          (let ((root (mount-root (focused-mount fp))))
            (or (loop for n = (generix.ui:ui-focused-node root) then (generix.ui:ui-parent n) while n
                      thereis (generix.ui:ui-handle-key n a b c d))
                (and (= d 1) (member b '(#xff09 #xfe20)) (generix.ui::traverse-focus root (logbitp 0 c))))))))
    (let* ((sx (if (eq kind :pointer-axis) (engine-pointer-x eng) a))
           (sy (if (eq kind :pointer-axis) (engine-pointer-y eng) b))
           (capture (captured-mount fp)))
      (multiple-value-bind (mount node)
          (if capture (values capture (captured-node fp))
              (unless (generix.notifications:toast-hit-test sx sy) (bar-pick fp sx sy)))
        (when (and (null mount) *protocol-bar-input*
                   (not (generix.notifications:toast-hit-test sx sy))
                   (not (front-panel-subpanel-hit-test fp sx sy))
                   (funcall *protocol-bar-input* fp kind sx sy c d b))
          (return-from route-bar-input t))
        (case kind
          (:pointer-motion
           (bar-hover fp mount node)
           (when mount
             (generix.session::%change-hover-window s nil)
             (generix.session::%set-cursor-shape-cached s +hal-cursor-pointer+)
             (let ((generix.ui::*captured-target* (captured-node fp)))
               (generix.ui:ui-handle-pointer node :motion (- (floor sx) (mount-x mount))
                                             (- (floor sy) (mount-y mount)) 0 mods))
             t))
          (:pointer-axis
           (when mount
             (loop for n = node then (generix.ui:ui-parent n) while n
                   thereis (generix.ui:ui-handle-scroll n a b c))
             t))
          (:pointer-button
           (cond ((and capture (/= c (captured-button fp)))
                  (when (= d 1) (pushnew c (pending-release fp))) t)
                 (mount
                  (when (and (= d 1) (not (eq (mount-surface mount) :drawer)))
                    (front-panel-close-drawers fp))
                  (bar-button fp mount node sx sy c d mods))
                 ((= d 1) (bar-focus fp nil nil) nil))))))))

;; Preserve the session's keyboard/probe/lock grab bits when a bar owns input.
(defmethod backend-set-input-grab :around (backend flags)
  (let ((fp (gethash backend *backend-panels*)))
    (call-next-method backend
                      (logior flags (if (and fp (captured-mount fp)) +hal-grab-pointer+ 0)
                              (if (and fp (focused-mount fp)) +hal-grab-keyboard+ 0)))))

(defun forget-mount (fp m)
  (when (eq m (captured-mount fp)) (release-bar-capture fp :cancel t))
  (when (eq m (focused-mount fp)) (bar-focus fp nil nil))
  (when (eq m (hovered-mount fp)) (bar-hover fp nil nil))
  (when (eq (mounted-item m) (front-panel-open-drawer fp)) (front-panel-close-drawers fp))
  (setf (mount-visible-p m) nil
        (generix.ui::root-window (mount-root m)) nil
        (generix.ui::root-host (mount-root m)) nil))

(defun forget-strip-mounts (fp strip)
  (setf (panel-mounts fp)
        (delete-if (lambda (m)
                     (when (and (eq :top-strip (mount-surface m)) (eq strip (mount-strip m)))
                       (forget-mount fp m)
                       t))
                   (panel-mounts fp))))

(defvar *item-mounted-in-zone-p* nil)

(defun %mount-item-live-p (m)
  (let ((item (mounted-item m)))
    (cond
      ((typep item 'bar-item)
       (and (eq item (bar-item (instrument-name item)))
            (bar-item-enabled-p item)
            (if *item-mounted-in-zone-p*
                (if (eq :drawer (mount-surface m))
                    (or (funcall *item-mounted-in-zone-p* item :front-panel)
                        (funcall *item-mounted-in-zone-p* item :top-strip))
                    (funcall *item-mounted-in-zone-p* item (mount-surface m)))
                (or (eq :drawer (mount-surface m))
                    (eq (mount-surface m) (bar-item-bar item))))))
      ((and (eq :drawer (mount-surface m)) *item-mounted-in-zone-p*)
       (or (funcall *item-mounted-in-zone-p* item :front-panel)
           (funcall *item-mounted-in-zone-p* item :top-strip)))
      (t nil))))

(defun bar-definitions-changed ()
  (incf *bar-revision*)
  (loop for fp being the hash-keys of *bar-panels*
        for s = (panel-session fp)
        when (and s (generix.session:session-running-p s)) do
          (setf (panel-mounts fp)
                (loop for m in (panel-mounts fp)
                      if (%mount-item-live-p m)
                        collect m else do (forget-mount fp m))
                (front-panel-dirty-p fp) t
                (generix.session::session-top-bar-dirty-p s) t)
          (dolist (win (generix.session:session-native-windows s))
            (when (and (native-window-live-p win) (typep (native-window-app win) 'bar-customizer-app))
              (refresh-customizer (native-window-app win))))))

;;; The status strip is painted by the legacy apps renderer. Composite its
;;; retained bays into the same CPU pixels at the existing texture upload.
;;; Its activity/layout buttons keep their original geometry and hit boxes.
(defvar *compose-top-widgets* nil)

(defun paint-top-items (canvas fp items)
  (let* ((s (panel-session fp)) (eng (generix.session:session-engine s))
         (theme (active-theme)) (ramp (theme-chrome-ramp theme))
         (litho-p (litho-theme-p theme))
         (boxes generix.apps:*top-bar-hit-boxes*)
         (x (+ 6 (loop for b in boxes maximize (+ (presentation-box-x b) (presentation-box-w b)))))
         (end (- (canvas-width canvas) 4)) (h (- (canvas-height canvas) 4)))
    (when *compose-top-widgets*
      ;; The old session paints stock controls first. Replace its pixels and
      ;; hit map together when the unified strip owns this upload.
      (let ((cw (canvas-width canvas)) (ch (canvas-height canvas)))
        (if litho-p
            (progn
              (canvas-fill-rect canvas 0 0 cw ch (theme-surface-0 theme))
              (when (> ch 0)
                (canvas-fill-rect canvas 0 (1- ch) cw 1 (theme-hairline theme))))
            (generix.ui:paint-bevel canvas 0 0 cw ch
                                    (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp))))
      (when (and (strip-cache fp) (generix.session::session-top-bar-dirty-p s))
        (setf (bar-image-revision (strip-cache fp)) -1))
      (funcall *compose-top-widgets* canvas fp :engine eng :x 4 :y 2 :width (- end 4) :height h)
      (setf generix.apps:*top-bar-hit-boxes*
            (mapcar #'generix.canvas::copy-presentation-box (strip-boxes fp)))
      ;; Session chrome translates canvas-local mount origins after upload.
      (dolist (m (panel-mounts fp))
        (when (same-bar-p m :top-strip)
          (let ((root (mount-root m)))
            (setf (mount-x m) (- (generix.ui:ui-draw-x root root) (generix.ui:ui-x root))
                  (mount-y m) (- (generix.ui:ui-draw-y root root) (generix.ui:ui-y root))))))
      (return-from paint-top-items))
    (prepare-bar fp eng :top-strip)
    (when (and items (< x end))
      (loop for (item . tail) on items do
        (let ((w (if (typep item 'bar-widget) (min (- end x) (instrument-width item))
                     (instrument-width item)))
              (anchor x))
          (when (and (plusp w) (<= (+ x w) end))
            (canvas-fill-rect canvas x 2 w h (if litho-p (theme-surface-0 theme) (bevel-ramp-base ramp)))
            (if (typep item 'bar-widget)
                (let ((arrow (if (widget-drawer item) (min w 16) 0)))
                  (paint-bar-widget fp item :top-strip canvas x 2 (- w arrow) h 0 0)
                  (when (plusp arrow)
                    (let ((ax (+ x w (- arrow))) (open (eq item (front-panel-open-drawer fp))))
                      (if litho-p
                          (progn
                            (canvas-fill-rect canvas ax 2 arrow h (theme-surface-0 theme))
                            (canvas-stroke-rect canvas ax 2 arrow h 1 (theme-rule-muted theme)))
                          (generix.ui:paint-bevel canvas ax 2 arrow h (bevel-ramp-base ramp)
                                                  (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)))
                      (canvas-draw-triangle canvas (+ ax (floor arrow 2)) (floor h 2) 3 :down (bevel-ramp-fg ramp))
                      (push (make-presentation-box
                             :x ax :y 2 :w arrow :h h :object item :label (%instrument-doc item)
                             :ptype 'presentation-object :action-fn
                             (lambda (hud engine) (declare (ignore hud engine))
                               (unless open (front-panel-toggle-drawer fp item anchor))))
                            generix.apps:*top-bar-hit-boxes*))))
                (let ((instrument item))
                  (with-canvas-clip (canvas x 2 w h)
                    (instrument-render instrument canvas x 2 w h eng fp theme))
                  (push (make-presentation-box
                         :x x :y 2 :w w :h h :object instrument :label (%instrument-doc instrument)
                         :ptype 'presentation-object :action-fn
                         (lambda (hud engine) (declare (ignore hud)) (instrument-handle-click instrument engine fp)))
                        generix.apps:*top-bar-hit-boxes*)))
            (when (and litho-p tail (< (+ x w 2) end))
              (canvas-fill-rect canvas (+ x w 1) 4 1 (max 1 (- h 4)) (theme-rule-muted theme)))
            (incf x (+ w 4))))))))

(defmethod backend-upload-texture :before (backend texture-id x y w h sap stride)
  (declare (ignore w h sap stride))
  (let* ((fp (gethash backend *backend-panels*)) (s (and fp (panel-session fp))))
    (when (and s (zerop x) (zerop y)
               (= texture-id (if *extra-strip* (extra-strip-texture *extra-strip*)
                                 (generix.session::session-top-bar-tex s))))
      (let ((c (if *extra-strip* (extra-strip-canvas *extra-strip*)
                   (generix.session:session-top-bar-canvas s))))
        (unless (and c (generix.canvas::%canvas-gpu-dl c))
          (paint-top-items c fp (list-bar-items :bar :top-strip :enabled-only t)))))))

(defclass bar-customizer-app (generix.ui:ui-window-app)
  ((rows :initform (generix.ui:ui-col :gap 3 :padding 2) :reader customizer-rows))
  (:default-initargs :title "Bar Customizer")
  (:documentation "Interactive window for toggling and reordering Front Panel and Top Strip bar widgets."))

(defun customizer-zone-header (zone &optional count)
  "Build a unified section header row for bar ZONE (:front-panel or :top-strip)."
  (generix.ui:ui-row :padding 0 :gap 6
    (generix.ui:ui-lbl (if (eq zone :front-panel) "Front Panel" "Top Strip")
                       :font :ui-bold :color-role :accent :weight 1)
    (when count
      (make-instance 'generix.ui:ui-badge
                     :caption (format nil "~D active" count)
                     :surface :chrome :color-role :muted))))

(defun customizer-row (item first-p last-p &key (name (instrument-name item))
                                              (enabled (bar-item-enabled-p item))
                                              (label (string name)) move toggle)
  "Build a single unified Bar Customizer row for ITEM with Show toggle, Inspect chip, status badge, and Left/Right controls."
  (flet ((move-button (btn-label direction active-p)
           (generix.ui:ui-btn btn-label
                              (lambda ()
                                (if move (funcall move direction) (move-bar-item name direction)))
                              :id (list name direction)
                              :enabled-p active-p
                              :hint (if (eq direction :left) "Move left" "Move right"))))
    (generix.ui:ui-row :padding 0 :gap 5
      (make-instance 'generix.ui:ui-toggle :label "Show" :id (list name :enabled)
                     :value enabled
                     :action (lambda (n)
                               (if toggle
                                   (funcall toggle (generix.ui:ui-value n))
                                   (set-bar-item-enabled name (generix.ui:ui-value n)))))
      (make-instance 'generix.ui:ui-presentation-chip :object item :id (list name :inspect) :weight 1
                     :action (lambda (node)
                               (declare (ignore node))
                               (invoke-command 'inspect-anything item))
                     :label (format nil "~:(~A~) [Inspect]" (substitute #\Space #\- label)))
      (make-instance 'generix.ui:ui-badge
                     :caption (if enabled "ON" "OFF")
                     :surface :pill
                     :color-role (if enabled :ok :muted))
      (move-button "Left" :left (not first-p))
      (move-button "Right" :right (not last-p)))))

(defun build-customizer-zone-rows (zone items &key (id-fn #'instrument-name)
                                               (enabled-fn #'bar-item-enabled-p)
                                               (label-fn (lambda (w) (string (funcall id-fn w))))
                                               move-fn toggle-fn)
  "Build the unified section header and ordered customizer rows for ZONE from ITEMS."
  (let* ((total (length items))
         (shown-count (count-if enabled-fn items))
         (rows (loop for item in items
                     for i from 0
                     for id = (funcall id-fn item)
                     for enabled = (not (null (funcall enabled-fn item)))
                     for first-p = (if move-fn (or (not enabled) (zerop i)) (zerop i))
                     for last-p = (if move-fn (or (not enabled) (= i (1- shown-count))) (= i (1- total)))
                     collect (customizer-row
                              item first-p last-p
                              :name id :enabled enabled :label (funcall label-fn item)
                              :move (when move-fn
                                      (let ((wid id))
                                        (lambda (dir) (funcall move-fn wid dir))))
                              :toggle (when toggle-fn
                                        (let ((wid id) (en enabled))
                                          (lambda (on) (funcall toggle-fn wid on en))))))))
    (cons (customizer-zone-header zone shown-count) rows)))

(defvar *widget-customizer-rows* nil)

(defun refresh-customizer (app)
  "Rebuild the live row list inside BAR-CUSTOMIZER-APP APP."
  (generix.ui:ui-rebuild-children
   (customizer-rows app)
   (if *widget-customizer-rows*
       (funcall *widget-customizer-rows*)
       (loop for bar in '(:front-panel :top-strip)
             append (build-customizer-zone-rows bar (list-bar-items :bar bar))))))

(defmethod initialize-instance :after ((app bar-customizer-app) &key)
  (generix.ui:ui-attach (generix.ui:ui-app-root app) (generix.ui:ui-scroll (customizer-rows app)))
  (refresh-customizer app))

(define-application bar-customizer (:title "Bar Customizer")
  "Arrange the live desktop bars." (make-instance 'bar-customizer-app))

(define-command open-bar-customizer ((object presentation-object)) ()
  "Toggle and reorder instruments and retained widgets on the live desktop."
  (declare (ignore object))
  (let ((s generix.session:*active-session*))
    (when s
      (let ((win (launch-application 'bar-customizer (generix.session:session-engine s))))
        (push win (generix.session:session-native-windows s))
        (invoke-command 'generix.session:focus-window (window-entry win))
        win))))

;;; 3. Default Built-In Lisp-Machine Hardware Instruments (4 Console Bays)
;;; ---------------------------------------------------------------------------

(defun paint-instrument-well (canvas x y w h theme)
  "Paint a sunken hardware instrument bay honoring :ui-chrome-finish with 0 B allocation,
or flat archival plinth backing under Chroma Lithograph (zero nested 2px bevels)."
  (if (litho-theme-p theme)
      (canvas-fill-rect canvas x y w h
                        (if (<= h 26) (theme-surface-0 theme) (theme-chrome-base theme)))
      (let ((cr (theme-chrome-ramp theme)))
        (generix.ui:paint-bevel canvas x y w h
                                (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                :bevel 2 :sunken-p t))))

(define-panel-instrument :gc-scope
  :width 144
  :documentation "Live Tier 1 GC / SBCL Arena oscilloscope sparkline (amber Arena, green 0B GC)."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst))
    (let* ((cr (theme-chrome-ramp th))
           (litho-p (litho-theme-p th))
           (pad (if litho-p 3 6))
           (gc-b (engine-last-gc-bytes engine))
           (val-fg (if (zerop gc-b) (theme-chrome-ok-fg th) (theme-chrome-warn-fg th))))
      (paint-instrument-well c x y w h th)
      (cond
        ((and litho-p (< h 28))
         ;; Top Strip: clean borderless inline GC readout + optional sleek inline trace
         (let ((ty (+ y (max 1 (floor (- h 11) 2))))
               (gstr (if (zerop gc-b) "0B" (format nil "~DB" gc-b))))
           (canvas-draw-text c "GC" (+ x pad) ty (theme-chrome-muted-fg th) :font :mono-small)
           (canvas-draw-text c gstr (+ x pad 18) ty val-fg :font :mono-small)
           (when (>= w 76)
             (let ((sx (+ x 48)) (sw (max 8 (- w 51))) (sh (max 8 (- h 6))))
               (canvas-draw-sparkline c sx (+ y 3) sw sh
                                      (front-panel-gc-samples fp) 32768
                                      #x0A1014FF #x1A2830FF #x52D17AFF
                                      :secondary-samples (front-panel-arena-samples fp)
                                      :secondary-rgba #xE5B869FF)))))
        ((and litho-p (<= h 42))
         ;; Slim Litho Plinth (h ~ 34..35): tight header + sleek 1-row sparkline trace
         (let ((gstr (if (zerop gc-b) "0B" (format nil "~DB" gc-b))))
           (canvas-draw-text c "GC" (+ x pad) (+ y 2) (bevel-ramp-fg cr) :font :mono-small)
           (canvas-draw-text c gstr (- (+ x w) (measure-text gstr :font :mono-small) pad) (+ y 2)
                             val-fg :font :mono-small)
           (let ((sx (+ x 2))
                 (sw (max 4 (- w 4)))
                 (sh (max 10 (- h 18))))
             (canvas-draw-sparkline c sx (+ y 16) sw sh
                                    (front-panel-gc-samples fp) 32768
                                    #x0A1014FF #x1A2830FF #x52D17AFF
                                    :secondary-samples (front-panel-arena-samples fp)
                                    :secondary-rgba #xE5B869FF)
             (canvas-stroke-rect c sx (+ y 16) sw sh 1 (theme-rule-muted th)))))
        (t
         (canvas-draw-text c (if (and litho-p (< w 115)) "GC" "GC/ARENA") (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
         (let ((gstr (if (zerop gc-b) "0B GC" (format nil "~DB GC" gc-b))))
           (canvas-draw-text c gstr (- (+ x w) (measure-text gstr :font :mono-small) pad) (+ y 4)
                             val-fg :font :mono-small))
         (let ((sx (+ x (if litho-p 2 5)))
               (sw (max 4 (- w (if litho-p 4 10))))
               (sh (max 14 (- h 24))))
           (canvas-draw-sparkline c sx (+ y 19) sw sh
                                  (front-panel-gc-samples fp) 32768
                                  #x0A1014FF #x1A2830FF #x52D17AFF
                                  :secondary-samples (front-panel-arena-samples fp)
                                  :secondary-rgba #xE5B869FF)
           (when litho-p
             (canvas-stroke-rect c sx (+ y 19) sw sh 1 (theme-rule-muted th))))))))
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
           (litho-p (litho-theme-p th))
           (pad (if litho-p 3 6))
           (ws (list-workers))
           (bare-w (find-if (lambda (wk) (eq (worker-mode wk) :bare)) ws))
           (lde-w  (find-if (lambda (wk) (eq (worker-mode wk) :generix)) ws)))
      (paint-instrument-well c x y w h th)
      (flet ((led-color (wk)
               (case (if wk (worker-status wk) :idle)
                 (:ready #x52D17AFF) (:busy #xF5B942FF) (:dead #xF25567FF) (t #x4E5A66FF)))
             (led-text (wk)
               (case (if wk (worker-status wk) :idle)
                 (:ready "RDY") (:busy "RUN") (:dead "ERR") (t "OFF"))))
        (cond
          ((and litho-p (< h 28))
           (let ((ty (+ y (max 1 (floor (- h 11) 2))))
                 (ly (+ y (floor (- h 6) 2))))
             (canvas-draw-text c "L2" (+ x pad) ty (theme-chrome-muted-fg th) :font :mono-small)
             (canvas-fill-rect c (+ x pad 18) ly 6 6 (led-color bare-w))
             (canvas-draw-text c "B" (+ x pad 26) ty (bevel-ramp-fg cr) :font :mono-small)
             (canvas-fill-rect c (+ x pad 38) ly 6 6 (led-color lde-w))
             (canvas-draw-text c "L" (+ x pad 46) ty (bevel-ramp-fg cr) :font :mono-small)))
          ((and litho-p (<= h 42))
           (flet ((slim-row (ry label wk)
                    (canvas-fill-rect c (+ x pad) (+ ry 3) 6 6 (led-color wk))
                    (canvas-draw-text c label (+ x pad 9) ry (bevel-ramp-fg cr) :font :mono-small)
                    (canvas-draw-text c (led-text wk) (- (+ x w) 23) ry (theme-chrome-muted-fg th) :font :mono-small)))
             (slim-row (+ y 3) ":BARE" bare-w)
             (slim-row (+ y 19) ":LISP" lde-w)))
          (t
           (canvas-draw-text c "L2 WORKERS" (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
           (flet ((draw-led-row (ry label wk)
                    (canvas-fill-rect c (+ x (if litho-p 3 7)) (+ ry 3) 9 9 #x0E1216FF)
                    (canvas-fill-rect c (+ x (if litho-p 4 8)) (+ ry 4) 7 7 (led-color wk))
                    (canvas-draw-text c label (+ x (if litho-p 16 20)) ry (bevel-ramp-fg cr) :font :mono-small)
                    (canvas-draw-text c (led-text wk) (- (+ x w) (if litho-p 24 28)) ry (bevel-ramp-fg cr) :font :mono-small)))
             (draw-led-row (+ y 20) ":BARE" bare-w)
             (draw-led-row (+ y 36) ":LISP" lde-w)))))))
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
    (let* ((cr (theme-chrome-ramp th))
           (litho-p (litho-theme-p th))
           (pad (if litho-p 3 6)))
      (paint-instrument-well c x y w h th)
      (multiple-value-bind (blocked working idle prompts link) (generix.side2:side2-agent-summary)
        (let ((link-text (case link
                           (:connected "LINK") (:connecting "DIAL") (:version-mismatch "VER!")
                           (:none "OFF") (:unavailable "N/A") (t "DOWN")))
              (link-fg (case link
                         (:connected (theme-chrome-ok-fg th))
                         ((:none :unavailable) (bevel-ramp-fg cr))
                         (t (theme-chrome-warn-fg th)))))
          (cond
            ((and litho-p (< h 28))
             (let ((ty (+ y (max 1 (floor (- h 11) 2))))
                   (ly (+ y (floor (- h 6) 2))))
               (canvas-fill-rect c (+ x pad) ly 6 6
                                 (cond ((plusp blocked) #xF25567FF)
                                       ((plusp working) #xF5B942FF)
                                       ((eq link :connected) #x52D17AFF)
                                       (t #x4E5A66FF)))
               (canvas-draw-text c "S2" (+ x pad 9) ty (bevel-ramp-fg cr) :font :mono-small)
               (canvas-draw-text c link-text (- (+ x w) (measure-text link-text :font :mono-small) pad)
                                 ty link-fg :font :mono-small)))
            ((and litho-p (<= h 42))
             (canvas-draw-text c "SIDE2" (+ x pad) (+ y 2) (bevel-ramp-fg cr) :font :mono-small)
             (canvas-draw-text c link-text (- (+ x w) (measure-text link-text :font :mono-small) pad)
                               (+ y 2) link-fg :font :mono-small)
             (let ((step (max 16 (floor (- w (* 2 pad)) 4)))
                   (ly (+ y 19)))
               (flet ((mini-led (idx count lit)
                        (let ((lx (+ x pad (* idx step))))
                          (canvas-fill-rect c lx (+ ly 3) 6 6 (if (plusp count) lit #x4E5A66FF))
                          (canvas-draw-text c (format nil "~D" (min count 99)) (+ lx 8) ly
                                            (bevel-ramp-fg cr) :font :mono-small))))
                 (mini-led 0 blocked #xF25567FF)
                 (mini-led 1 working #xF5B942FF)
                 (mini-led 2 prompts #xF25567FF)
                 (mini-led 3 idle #x52D17AFF))))
            (t
             (canvas-draw-text c "SIDE2" (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
             (canvas-draw-text c link-text (- (+ x w) (measure-text link-text :font :mono-small) pad)
                               (+ y 4) link-fg :font :mono-small)
             (flet ((led (lx ly label count lit)
                      (canvas-fill-rect c lx (+ ly 3) 9 9 #x0E1216FF)
                      (canvas-fill-rect c (+ lx 1) (+ ly 4) 7 7 (if (plusp count) lit #x4E5A66FF))
                      (canvas-draw-text c (format nil "~A ~D" label (min count 99)) (+ lx (if litho-p 12 13)) ly
                                        (bevel-ramp-fg cr) :font :mono-small)))
               (let ((left (+ x (if litho-p 3 7))) (right (+ x (if litho-p 3 7) (floor w 2))))
                 (led left (+ y 20) "BLK" blocked #xF25567FF)
                 (led right (+ y 20) "RUN" working #xF5B942FF)
                 (led left (+ y 36) "ASK" prompts #xF25567FF)
                 (led right (+ y 36) "IDL" idle #x52D17AFF)))))))))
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
           (litho-p (litho-theme-p th))
           (pad (if litho-p 3 6))
           (hook (engine-layout-hook engine))
           (tripped (guarded-hook-tripped-p hook))
           (fcnt (guarded-hook-fault-count hook)))
      (paint-instrument-well c x y w h th)
      (cond
        ((and litho-p (< h 28))
         (let ((ty (+ y (max 1 (floor (- h 11) 2))))
               (ly (+ y (floor (- h 6) 2))))
           (canvas-fill-rect c (+ x pad) ly 6 6 (if tripped #xF25567FF #x52D17AFF))
           (canvas-draw-text c (if tripped "FAULT!" "HOOK OK") (+ x pad 9) ty
                             (if tripped (theme-chrome-err-fg th) (theme-chrome-ok-fg th))
                             :font :mono-small)))
        ((and litho-p (<= h 42))
         (canvas-fill-rect c (+ x pad) (+ y 6) 6 6 (if tripped #xF25567FF #x52D17AFF))
         (canvas-draw-text c (if tripped "FAULT!" "HOOK OK") (+ x pad 9) (+ y 3)
                           (if tripped (theme-chrome-err-fg th) (theme-chrome-ok-fg th))
                           :font :mono-bold)
         (canvas-draw-text c (if (zerop fcnt) "0 faults" (format nil "~D faults" fcnt))
                           (+ x pad 9) (+ y 19)
                           (theme-chrome-muted-fg th) :font :ui-small))
        (t
         (let* ((lamp-bg (cond (litho-p (if tripped #x6B2219FF #x193524FF))
                               (tripped (theme-err-bg th))
                               (t (theme-ok-bg th))))
                (lamp-fg (cond (litho-p (if tripped #xFFD37AFF #x7EE29FFF))
                               (tripped (theme-err-fg th))
                               (t (theme-ok-fg th))))
                (lamp-border (if litho-p
                                 (if tripped (theme-signal-accent th) (theme-rule-muted th))
                                 lamp-fg)))
           (canvas-draw-text c "HOOK GUARD" (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
           (let ((bx (+ x (if litho-p 3 7)))
                 (bw (max 8 (- w (if litho-p 6 14)))))
             (canvas-fill-rect c bx (+ y 20) bw 20 lamp-bg)
             (canvas-stroke-rect c bx (+ y 20) bw 20 1 lamp-border)
             (canvas-draw-text c (if tripped "FAULT!" "HOOK: OK")
                               (+ x (if tripped (if litho-p 22 26) (if litho-p 16 20))) (+ y 24)
                               lamp-fg :font :mono-small))
           (canvas-draw-text c (if (zerop fcnt) "0 faults" (format nil "~D faults" fcnt))
                             (+ x (if litho-p 20 24)) (+ y 43)
                             (bevel-ramp-fg cr) :font :mono-small))))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst fp))
    (let ((hook (engine-layout-hook engine)))
      (if (guarded-hook-tripped-p hook)
          (invoke-command 'reset-layout-hook hook)
          (invoke-command 'inspect-anything hook)))))

(defvar *clock-click-fn* nil
  "Optional hook function (ENGINE FP) called on left-click of :CLOCK-DISPLAY / :CLOCK.
When NIL, invokes TOGGLE-CALENDAR / OPEN-CALENDAR if registered, or cycles layout.")

(defparameter *clock-weekdays* #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
(defparameter *clock-months*   #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun format-clock-strings (universal-time &key (hour24 t) show-seconds)
  "Format UNIVERSAL-TIME into (VALUES TIME-STRING DATE-STRING) shared by :CLOCK and :CLOCK-DISPLAY."
  (multiple-value-bind (s m h day month year weekday) (decode-universal-time universal-time)
    (declare (ignore year))
    (values (format nil "~2,'0D:~2,'0D~@[~A~]~A"
                    (if hour24 h (1+ (mod (1- h) 12))) m
                    (when show-seconds (format nil ":~2,'0D" s))
                    (cond (hour24 "") ((< h 12) " AM") (t " PM")))
            (format nil "~A ~A ~D"
                    (svref *clock-weekdays* weekday)
                    (svref *clock-months* (1- month))
                    day))))

(defvar *clock-display-stamp* -1)
(defvar *clock-display-time* "--:--")
(defvar *clock-display-date* "")

(defun cached-clock-strings (&optional (universal-time (get-universal-time)))
  "Return cached 24-hour (VALUES TIME-STRING DATE-STRING) updated once per minute (0 B steady state)."
  (let ((stamp (floor universal-time 60)))
    (unless (= stamp *clock-display-stamp*)
      (multiple-value-bind (time-str date-str) (format-clock-strings universal-time)
        (setf *clock-display-stamp* stamp
              *clock-display-time* time-str
              *clock-display-date* date-str)))
    (values *clock-display-time* *clock-display-date*)))

(defun invoke-clock-action (engine fp &key require-session-p fallback-layout-p)
  "Shared clock left-click dispatcher: calls *CLOCK-CLICK-FN*, Calendar command, or optional layout cycle."
  (when (and require-session-p
             (not (and (boundp 'generix.session:*active-session*)
                       generix.session:*active-session*)))
    (return-from invoke-clock-action nil))
  (cond
    ((functionp *clock-click-fn*)
     (funcall *clock-click-fn* engine fp) t)
    ((and (symbolp *clock-click-fn*) (fboundp *clock-click-fn*))
     (funcall *clock-click-fn* engine fp) t)
    (t
     (let ((cal-cmd (or (loop for cmd in (list-commands)
                              when (string-equal (symbol-name (command-name cmd)) "TOGGLE-CALENDAR")
                                return (command-name cmd))
                        (loop for cmd in (list-commands)
                              when (string-equal (symbol-name (command-name cmd)) "OPEN-CALENDAR")
                                return (command-name cmd)))))
       (cond
         (cal-cmd (invoke-command cal-cmd nil) t)
         (fallback-layout-p (invoke-command 'switch-layout-mode :cycle) t)
         (t nil))))))

(defun render-clock-face (canvas x y w h theme time-str
                          &key subtitle top-label bottom-label sunken-well-p)
  "Shared finish-aware, 7-theme high-contrast clock face renderer for :CLOCK and :CLOCK-DISPLAY."
  (let ((cr (theme-chrome-ramp theme))
        (litho-p (litho-theme-p theme)))
    (if sunken-well-p
        (let ((pad (if litho-p 3 5)))
          (if litho-p
              (progn
                (canvas-fill-rect canvas x y w h
                                  (if (<= h 26) (theme-surface-0 theme) (theme-chrome-base theme)))
                (let ((tw (measure-text time-str :font :mono-bold)))
                  (if (and subtitle (>= h 38))
                      (progn
                        (canvas-draw-text canvas time-str
                                          (+ x (max pad (floor (- w tw) 2)))
                                          (+ y (if (> h 42) 8 3))
                                          (bevel-ramp-fg cr) :font :mono-bold)
                        (let ((sw (measure-text subtitle :font :ui-small)))
                          (canvas-draw-text canvas subtitle
                                            (+ x (max pad (floor (- w sw) 2)))
                                            (+ y (if (> h 42) 28 20))
                                            (theme-chrome-muted-fg theme) :font :ui-small)))
                      (canvas-draw-text canvas time-str
                                        (+ x (max pad (floor (- w tw) 2)))
                                        (+ y (max 1 (floor (- h 13) 2)))
                                        (bevel-ramp-fg cr) :font :mono-bold))))
              (progn
                (generix.ui:paint-bevel canvas x y w h
                                        (theme-well-base theme) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                        :bevel 1 :sunken-p t)
                (canvas-draw-text canvas time-str (+ x pad) (+ y (if (> h 34) 8 2))
                                  (theme-well-fg theme) :font :mono-bold)
                (when (and subtitle (> h 34))
                  (canvas-draw-text canvas subtitle (+ x pad) (+ y 28)
                                    (theme-syn-num theme) :font :ui-small)))))
        (let ((fg (bevel-ramp-fg cr)))
          (paint-instrument-well canvas x y w h theme)
          (cond
            ((and litho-p (< h 30))
             (let ((tw (measure-text time-str :font :mono-bold)))
               (canvas-draw-text canvas time-str
                                 (+ x (max 2 (floor (- w tw) 2)))
                                 (+ y (max 1 (floor (- h 13) 2)))
                                 fg :font :mono-bold)))
            ((and litho-p (<= h 42))
             (let ((tw (measure-text time-str :font :mono-bold)))
               (if (and bottom-label (>= h 38))
                   (progn
                     (canvas-draw-text canvas time-str
                                       (+ x (max 2 (floor (- w tw) 2)))
                                       (+ y 3) fg :font :mono-bold)
                     (let ((bw (measure-text bottom-label :font :ui-small)))
                       (canvas-draw-text canvas bottom-label
                                         (+ x (max 2 (floor (- w bw) 2)))
                                         (+ y 20) (theme-chrome-muted-fg theme) :font :ui-small)))
                   (canvas-draw-text canvas time-str
                                     (+ x (max 2 (floor (- w tw) 2)))
                                     (+ y (max 1 (floor (- h 13) 2)))
                                     fg :font :mono-bold))))
            (t
             (when top-label
               (canvas-draw-text canvas top-label (+ x (if litho-p 4 8)) (+ y 4)
                                 (if litho-p (theme-chrome-muted-fg theme) fg) :font :mono-small))
             (canvas-draw-text canvas time-str (+ x (if litho-p 20 24)) (+ y 20) fg :font :mono-bold)
             (when bottom-label
               (canvas-draw-text canvas bottom-label (+ x (if litho-p 14 16)) (+ y 39)
                                 (if litho-p (theme-chrome-accent-fg theme) fg) :font :mono-small))))))))

(define-panel-instrument :clock-display
  :width 108
  :documentation "Workstation clock, Wayland socket indicator, and active tiling layout."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst))
    (multiple-value-bind (tstr _dstr) (cached-clock-strings)
      (declare (ignore _dstr))
      (let ((dname (truncate-text (front-panel-display-name fp) 11))
            (lstr (case (engine-focused-layout-mode engine)
                    (:master-stack "MASTER")
                    (:bsp "BSP")
                    (:tabbed "TABBED")
                    (:monocle "MONOCLE")
                    (:floating "FLOAT")
                    (t "TILED"))))
        (render-clock-face c x y w h th tstr :top-label dname :bottom-label lstr))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst))
    (invoke-clock-action engine fp :fallback-layout-p t)))

;;; ---------------------------------------------------------------------------
;;; 3b. PipeWire Audio Controller & Front Panel Volume Instrument
;;; ---------------------------------------------------------------------------

(defvar *audio-cached-pct* 50)
(defvar *audio-cached-muted* nil)
(defvar *audio-last-poll-ts* 0)
(defvar *audio-probe-inflight-p* nil)
(defvar *wpctl-available-p* :unchecked)

(defun %headless-backend-p ()
  (equal (sb-ext:posix-getenv "WLR_BACKENDS") "headless"))

(defun %wpctl-available-p ()
  (when (eq *wpctl-available-p* :unchecked)
    (setf *wpctl-available-p*
          (not (null (or (probe-file "/usr/bin/wpctl")
                         (probe-file "/bin/wpctl")
                         (probe-file "/usr/local/bin/wpctl"))))))
  *wpctl-available-p*)

(defun %default-wpctl-runner (&rest args)
  (when (%wpctl-available-p)
    (multiple-value-bind (out err code)
        (generix.async:run-bounded-command (cons "wpctl" args) :timeout 1
                                          :output-limit 1024 :error-limit 1024)
      (declare (ignore err))
      (when (zerop code) out))))

(defvar *wpctl-runner* #'%default-wpctl-runner)

(defun %parse-wpctl-volume (line)
  "Parse output like 'Volume: 0.65 [MUTED]' into (VALUES PCT MUTED-P)."
  (let* ((muted (not (null (search "MUTED" line))))
         (colon (position #\: line))
         (rest (if colon (string-trim '(#\Space #\Tab) (subseq line (1+ colon))) ""))
         (sp (position #\Space rest))
         (num-str (if sp (subseq rest 0 sp) rest))
         (val (ignore-errors (generix.json:parse-json num-str))))
    (values (if (numberp val)
                (max 0 (min 150 (round (* val 100))))
                *audio-cached-pct*)
            muted)))

(defun %probe-audio-with (runner)
  (ignore-errors
    (let ((out (funcall runner "get-volume" "@DEFAULT_AUDIO_SINK@")))
      (when (and (stringp out) (> (length out) 0))
        (%parse-wpctl-volume out)))))

(defun %apply-audio-probe (pct muted &optional (notify-p t))
  (sb-thread:with-mutex (*probe-lock*)
    (let ((changed (or (not (eql pct *audio-cached-pct*))
                       (not (eq muted *audio-cached-muted*)))))
      (setf *audio-cached-pct* pct
            *audio-cached-muted* muted
            *audio-last-poll-ts* (get-internal-real-time))
      (when (and notify-p changed)
        (incf *hardware-probe-generation*))
      changed)))

(defun %schedule-audio-probe (now)
  (let ((runner *wpctl-runner*)
        (start-p nil))
    (when (or (not (eq runner #'%default-wpctl-runner))
              (and generix.settings:*auto-save-config-p*
                   (not (%headless-backend-p))
                   (%wpctl-available-p)))
      (sb-thread:with-mutex (*probe-lock*)
        (unless *audio-probe-inflight-p*
          (setf *audio-probe-inflight-p* t
                *audio-last-poll-ts* now
                start-p t)))
      (when start-p
        (sb-thread:make-thread
         (lambda ()
           (unwind-protect
                (multiple-value-bind (pct muted) (%probe-audio-with runner)
                  (when pct
                    (%apply-audio-probe pct muted t)))
             (sb-thread:with-mutex (*probe-lock*)
               (setf *audio-probe-inflight-p* nil))))
         :name "generix-audio-probe")))))

(defun audio-get-state (&key force async)
  "Return (VALUES VOLUME-PCT MUTED-P) from PipeWire via wpctl (cached 2s to preserve 0 B GC).
When ASYNC is true (and *FRONT-PANEL-ASYNC-PROBES-P* is true), never blocks on the caller's
thread: returns cached values immediately and refreshes on a single-flight background thread."
  (let ((now (get-internal-real-time))
        (ttl (* 2 internal-time-units-per-second)))
    (when (or force (zerop *audio-last-poll-ts*) (>= (- now *audio-last-poll-ts*) ttl))
      (if (and async *front-panel-async-probes-p* (not force))
          (%schedule-audio-probe now)
          (progn
            (setf *audio-last-poll-ts* now)
            (multiple-value-bind (pct muted) (%probe-audio-with *wpctl-runner*)
              (when pct
                (%apply-audio-probe pct muted nil)))))))
  (values *audio-cached-pct* *audio-cached-muted*))

(defun audio-adjust-volume (delta-pct)
  "Adjust default PipeWire audio sink volume by DELTA-PCT (e.g. +5 or -5)."
  (let ((arg (if (>= delta-pct 0)
                 (format nil "~D%+" delta-pct)
                 (format nil "~D%-" (- delta-pct)))))
    (ignore-errors
      (funcall *wpctl-runner* "set-volume" "-l" "1.0" "@DEFAULT_AUDIO_SINK@" arg)))
  (audio-get-state :force t))

(defun audio-toggle-mute ()
  "Toggle mute on the default PipeWire audio sink."
  (ignore-errors
    (funcall *wpctl-runner* "set-mute" "@DEFAULT_AUDIO_SINK@" "toggle"))
  (audio-get-state :force t))

(define-panel-instrument :volume-meter
  :width 86
  :documentation "Live PipeWire audio sink level meter & click-to-mute control."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (pct muted) (audio-get-state :async t)
      (let* ((cr (theme-chrome-ramp th))
             (ar (theme-active-ramp th))
             (litho-p (litho-theme-p th))
             (pad (if litho-p 4 6))
             (lbl (if muted "MUTE" (format nil "~D%" pct))))
        (paint-instrument-well c x y w h th)
        (cond
          ((and litho-p (< h 28))
           ;; Top Strip: clean borderless AUDIO 60% + subtle 2px bottom fill bar
           (let* ((ty (+ y (max 1 (floor (- h 13) 2))))
                  (bw (max 6 (- w (* 2 pad))))
                  (fw (truncate (* (min 100 pct) bw) 100)))
             (canvas-draw-text c (if (< w 68) "VOL" "AUDIO") (+ x pad) ty
                               (theme-chrome-muted-fg th) :font :mono-small)
             (canvas-draw-text c lbl (- (+ x w) (measure-text lbl :font :mono-small) pad) ty
                               (if muted (theme-chrome-warn-fg th) (bevel-ramp-fg cr))
                               :font :mono-small)
             (canvas-fill-rect c (+ x pad) (+ y h -3) bw 2 (theme-rule-muted th))
             (when (plusp fw)
               (canvas-fill-rect c (+ x pad) (+ y h -3) fw 2
                                 (if muted (theme-chrome-muted-fg th) (theme-signal-accent th))))))
          ((and litho-p (<= h 42))
           ;; Slim Litho Plinth: non-overlapping AUDIO/VOL + % header + sleek horizontal bar
           (let* ((bw (max 6 (- w (* 2 pad))))
                  (fw (truncate (* (min 100 pct) bw) 100))
                  (by (+ y 22))
                  (lbl-w (measure-text lbl :font :mono-bold))
                  (prefix (if (< w 76) "VOL" "AUDIO"))
                  (prefix-w (measure-text prefix :font :mono-small)))
             (if (>= (- w (* 2 pad)) (+ prefix-w lbl-w 4))
                 (progn
                   (canvas-draw-text c prefix (+ x pad) (+ y 4)
                                     (theme-chrome-muted-fg th) :font :mono-small)
                   (canvas-draw-text c lbl (- (+ x w) lbl-w pad) (+ y 4)
                                     (if muted (theme-chrome-warn-fg th) (bevel-ramp-fg cr))
                                     :font :mono-bold))
                 (canvas-draw-text c lbl (+ x (max 1 (floor (- w lbl-w) 2))) (+ y 4)
                                   (if muted (theme-chrome-warn-fg th) (bevel-ramp-fg cr))
                                   :font :mono-bold))
             (canvas-fill-rect c (+ x pad) by bw 4 (theme-rule-muted th))
             (when (plusp fw)
               (canvas-fill-rect c (+ x pad) by fw 4
                                 (if muted (theme-chrome-muted-fg th) (theme-signal-accent th))))))
          (t
           (let* ((bar-x (+ x pad))
                  (bar-y (+ y 24))
                  (bar-w (max 6 (- w (* 2 pad))))
                  (bar-h 14)
                  (fill-w (truncate (* (min 100 pct) (- bar-w 2)) 100)))
             (canvas-draw-text c "AUDIO" (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
             (canvas-fill-rect c bar-x bar-y bar-w bar-h (if litho-p (theme-surface-0 th) #x0E1216FF))
             (when (> fill-w 0)
               (canvas-fill-rect c (+ bar-x 1) (+ bar-y 1) fill-w (- bar-h 2)
                                 (cond (litho-p (if muted (theme-rule-muted th) (theme-signal-accent th)))
                                       (muted #x6A5058FF)
                                       (t (bevel-ramp-base ar)))))
             (canvas-stroke-rect c bar-x bar-y bar-w bar-h 1 (if litho-p (theme-rule-muted th) (bevel-ramp-lo cr)))
             (canvas-draw-text c lbl (+ x (max pad (truncate (- w (measure-text lbl :font :mono-small)) 2)))
                               (+ y 42)
                               (if muted (theme-chrome-warn-fg th) (bevel-ramp-fg cr))
                               :font :mono-small)))))))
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
(defvar *net-probe-inflight-p* nil)

(defun %read-sysfs-line (path)
  (ignore-errors
    (with-open-file (in path :direction :input)
      (string-trim '(#\Space #\Tab #\Return #\Newline) (or (read-line in nil "") "")))))

(defun %probe-network-sysfs ()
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
    (values lbl up)))

(defvar *network-probe-fn* #'%probe-network-sysfs)

(defun %apply-network-probe (lbl up &optional (notify-p t))
  (sb-thread:with-mutex (*probe-lock*)
    (let ((changed (or (not (equal lbl *net-cached-label*))
                       (not (eq up *net-cached-up*)))))
      (setf *net-cached-up* up
            *net-cached-label* lbl
            *net-last-poll-ts* (get-internal-real-time))
      (when (and notify-p changed)
        (incf *hardware-probe-generation*))
      changed)))

(defun %schedule-network-probe (now)
  (let ((probe-fn *network-probe-fn*)
        (start-p nil))
    (when (or (not (eq probe-fn #'%probe-network-sysfs))
              (and generix.settings:*auto-save-config-p*
                   (not (%headless-backend-p))))
      (sb-thread:with-mutex (*probe-lock*)
        (unless *net-probe-inflight-p*
          (setf *net-probe-inflight-p* t
                *net-last-poll-ts* now
                start-p t)))
      (when start-p
        (sb-thread:make-thread
         (lambda ()
           (unwind-protect
                (ignore-errors
                  (multiple-value-bind (lbl up) (funcall probe-fn)
                    (when (stringp lbl)
                      (%apply-network-probe lbl up t))))
             (sb-thread:with-mutex (*probe-lock*)
               (setf *net-probe-inflight-p* nil))))
         :name "generix-net-probe")))))

(defun network-get-state (&key force async)
  "Read primary non-loopback link status directly from /sys/class/net (cached 5s).
When ASYNC is true (and *FRONT-PANEL-ASYNC-PROBES-P* is true), returns cached state
immediately and refreshes on a single-flight background thread."
  (let ((now (get-internal-real-time))
        (ttl (* 5 internal-time-units-per-second)))
    (when (or force (zerop *net-last-poll-ts*) (>= (- now *net-last-poll-ts*) ttl))
      (if (and async *front-panel-async-probes-p* (not force))
          (%schedule-network-probe now)
          (progn
            (setf *net-last-poll-ts* now)
            (ignore-errors
              (multiple-value-bind (lbl up) (funcall *network-probe-fn*)
                (when (stringp lbl)
                  (%apply-network-probe lbl up nil))))))))
  (values *net-cached-label* *net-cached-up*))

(define-panel-instrument :network-badge
  :width 74
  :documentation "Pure-sysfs network link status LED (ETH / WIFI / OFF)."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (lbl up-p) (network-get-state :async t)
      (let ((cr (theme-chrome-ramp th))
            (litho-p (litho-theme-p th)))
        (paint-instrument-well c x y w h th)
        (if (and litho-p (<= h 42))
            ;; Compact single-row ● WIFI indicator vertically centered (Plinth & Top Strip)
            (let* ((dot-sz (if (< h 28) 6 7))
                   (tw (measure-text lbl :font :mono-bold))
                   (content-w (+ dot-sz 5 tw))
                   (sx (+ x (max 3 (floor (- w content-w) 2))))
                   (dy (+ y (floor (- h dot-sz) 2)))
                   (ty (+ y (max 1 (floor (- h 13) 2)))))
              (canvas-fill-rect c sx dy dot-sz dot-sz (if up-p #x52D17AFF #xF25567FF))
              (canvas-draw-text c lbl (+ sx dot-sz 5) ty
                                (if up-p (bevel-ramp-fg cr) (theme-chrome-warn-fg th))
                                :font :mono-bold))
            (progn
              (canvas-draw-text c "NET" (+ x (if litho-p 3 6)) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
              (canvas-fill-rect c (+ x (if litho-p 4 8)) (+ y 24) 10 10 #x0E1216FF)
              (canvas-fill-rect c (+ x (if litho-p 5 9)) (+ y 25) 8 8 (if up-p #x52D17AFF #xF25567FF))
              (canvas-draw-text c lbl (+ x (if litho-p 20 24)) (+ y 23) (bevel-ramp-fg cr) :font :mono-bold)
              (canvas-draw-text c (if up-p "LINK" "DOWN") (+ x (if litho-p 12 14)) (+ y 42)
                                (if up-p (theme-chrome-ok-fg th) (theme-chrome-warn-fg th))
                                :font :mono-small))))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine))
    (network-get-state :force t)
    (setf (front-panel-dirty-p fp) t)))

(defvar *bat-cached-pct* nil)
(defvar *bat-cached-status* "N/A")
(defvar *bat-last-poll-ts* 0)
(defvar *bat-probe-inflight-p* nil)

(defun %battery-label (status)
  (cond ((string-equal status "Charging") "CHG")
        ((string-equal status "Discharging") "BAT")
        ((string-equal status "Full") "FULL")
        (t "PWR")))

(defun %battery-from-status (snapshot)
  (let ((battery (find-if (lambda (b) (typep (getf b :capacity) '(integer 0 100)))
                          (getf snapshot :batteries))))
    (if battery
        (values (getf battery :capacity) (%battery-label (getf battery :status)))
        (values nil (if (eq t (getf snapshot :ac-online-p)) "AC OK" "N/A")))))

(defun %probe-battery ()
  (let ((socket (generix.hostd:hostd-available-p)))
    (when socket
      (multiple-value-bind (snapshot ok) (generix.hostd:hostd-power-status :socket-path socket)
        (when ok (return-from %probe-battery (%battery-from-status snapshot))))))
  ;; Standalone desktop or unavailable host daemon.
  (let ((ac nil))
    (dolist (dir (ignore-errors (directory #P"/sys/class/power_supply/*/")))
      (flet ((attr (name) (%read-sysfs-line (merge-pathnames name dir))))
        (unless (or (equal "Device" (attr "scope")) (equal "0" (attr "present")))
          (let ((type (attr "type")))
            (cond ((equal type "Battery")
                   (let ((pct (ignore-errors (parse-integer (attr "capacity")))))
                     (when (typep pct '(integer 0 100))
                       (return-from %probe-battery (values pct (%battery-label (attr "status")))))))
                  ((and (member type '("Mains" "USB" "USB_C" "USB_PD") :test #'equal)
                        (equal "1" (attr "online")))
                   (setf ac t)))))))
    (values nil (if ac "AC OK" "N/A"))))

(defvar *battery-probe-fn* #'%probe-battery)

(defun %apply-battery-probe (pct status &optional (notify-p t))
  (sb-thread:with-mutex (*probe-lock*)
    (let ((changed (or (not (eql pct *bat-cached-pct*))
                       (not (equal status *bat-cached-status*)))))
      (setf *bat-cached-pct* pct
            *bat-cached-status* status
            *bat-last-poll-ts* (get-internal-real-time))
      (when (and notify-p changed)
        (incf *hardware-probe-generation*))
      changed)))

(defun %schedule-battery-probe (now)
  (let ((probe-fn *battery-probe-fn*)
        (start-p nil))
    (when (or (not (eq probe-fn #'%probe-battery))
              (and generix.settings:*auto-save-config-p*
                   (not (%headless-backend-p))))
      (sb-thread:with-mutex (*probe-lock*)
        (unless *bat-probe-inflight-p*
          (setf *bat-probe-inflight-p* t
                *bat-last-poll-ts* now
                start-p t)))
      (when start-p
        (sb-thread:make-thread
         (lambda ()
           (unwind-protect
                (ignore-errors
                  (multiple-value-bind (pct status) (funcall probe-fn)
                    (when (stringp status)
                      (%apply-battery-probe pct status t))))
             (sb-thread:with-mutex (*probe-lock*)
               (setf *bat-probe-inflight-p* nil))))
         :name "generix-bat-probe")))))

(defun battery-get-state (&key force async)
  "Read battery capacity and status via hostd or local sysfs (cached 10s).
When ASYNC is true (and *FRONT-PANEL-ASYNC-PROBES-P* is true), returns cached state
immediately and refreshes on a single-flight background thread."
  (let ((now (get-internal-real-time))
        (ttl (* 10 internal-time-units-per-second)))
    (when (or force (zerop *bat-last-poll-ts*) (>= (- now *bat-last-poll-ts*) ttl))
      (if (and async *front-panel-async-probes-p* (not force))
          (%schedule-battery-probe now)
          (progn
            (setf *bat-last-poll-ts* now)
            (ignore-errors
              (multiple-value-bind (pct status) (funcall *battery-probe-fn*)
                (when (stringp status)
                  (%apply-battery-probe pct status nil))))))))
  (values *bat-cached-pct* *bat-cached-status*))

(define-panel-instrument :battery-gauge
  :width 74
  :documentation "Laptop battery and external power instrument."
  :render-fn
  (lambda (inst c x y w h engine fp th)
    (declare (ignore inst engine fp))
    (multiple-value-bind (pct st) (battery-get-state :async t)
      (let* ((cr (theme-chrome-ramp th))
             (litho-p (litho-theme-p th))
             (pad (if litho-p 4 6))
             (missing-fg (if (equal st "AC OK") (theme-chrome-ok-fg th)
                             (theme-chrome-muted-fg th))))
        (paint-instrument-well c x y w h th)
        (cond
          ((and litho-p (< h 28))
           ;; Top Strip: clean borderless AC OK or battery % + 2px bottom fill bar
           (if pct
               (let* ((lbl (format nil "~D%" pct))
                      (bw (max 6 (- w (* 2 pad))))
                      (fw (truncate (* pct bw) 100))
                      (fcol (cond ((<= pct 20) #xF25567FF)
                                  ((string= st "CHG") #x52D17AFF)
                                  (t (theme-signal-accent th))))
                      (ty (+ y (max 1 (floor (- h 13) 2)))))
                 (canvas-draw-text c st (+ x pad) ty (theme-chrome-muted-fg th) :font :mono-small)
                 (canvas-draw-text c lbl (- (+ x w) (measure-text lbl :font :mono-bold) pad) ty
                                   (bevel-ramp-fg cr) :font :mono-bold)
                 (canvas-fill-rect c (+ x pad) (+ y h -3) bw 2 (theme-rule-muted th))
                 (when (plusp fw)
                   (canvas-fill-rect c (+ x pad) (+ y h -3) fw 2 fcol)))
               (let ((tw (measure-text st :font :mono-bold)))
                 (canvas-draw-text c st (+ x (max pad (floor (- w tw) 2)))
                                   (+ y (max 1 (floor (- h 13) 2)))
                                   missing-fg :font :mono-bold))))
          ((and litho-p (<= h 42))
           ;; Slim Litho Plinth: AC OK vertically centered, or PWR ~D% + sleek 4px bar
           (if pct
               (let* ((lbl (format nil "~D%" pct))
                      (bw (max 6 (- w (* 2 pad))))
                      (fw (truncate (* pct bw) 100))
                      (fcol (cond ((<= pct 20) #xF25567FF)
                                  ((string= st "CHG") #x52D17AFF)
                                  (t (theme-signal-accent th)))))
                 (canvas-draw-text c st (+ x pad) (+ y 4) (theme-chrome-muted-fg th) :font :mono-small)
                 (canvas-draw-text c lbl (- (+ x w) (measure-text lbl :font :mono-bold) pad) (+ y 4)
                                   (bevel-ramp-fg cr) :font :mono-bold)
                 (canvas-fill-rect c (+ x pad) (+ y 22) bw 4 (theme-rule-muted th))
                 (when (plusp fw)
                   (canvas-fill-rect c (+ x pad) (+ y 22) fw 4 fcol)))
               (let ((tw (measure-text st :font :mono-bold)))
                 (canvas-draw-text c st (+ x (max pad (floor (- w tw) 2)))
                                   (+ y (max 1 (floor (- h 13) 2)))
                                   missing-fg :font :mono-bold))))
          (t
           (canvas-draw-text c "PWR" (+ x pad) (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
           (if pct
               (let* ((bx (+ x pad)) (by (+ y 22)) (bw (max 6 (- w (* 2 pad)))) (bh 13)
                      (fw (truncate (* pct (- bw 2)) 100))
                      (fcol (cond ((<= pct 20) #xF25567FF)
                                  ((string= st "CHG") #x52D17AFF)
                                  (t #xE5B869FF))))
                 (canvas-fill-rect c bx by bw bh (if litho-p (theme-surface-0 th) #x0E1216FF))
                 (when (> fw 0) (canvas-fill-rect c (+ bx 1) (+ by 1) fw (- bh 2) fcol))
                 (canvas-stroke-rect c bx by bw bh 1 (if litho-p (theme-rule-muted th) (bevel-ramp-lo cr)))
                 (canvas-draw-text c (format nil "~D% ~A" pct st) (+ x (if litho-p 4 8)) (+ y 41)
                                   (bevel-ramp-fg cr) :font :mono-small))
               (progn
                 (canvas-draw-text c st (+ x (if litho-p 11 14)) (+ y 23)
                                   missing-fg :font :mono-bold)
                 (canvas-draw-text c (if (equal st "AC OK") "DESK" "PWR") (+ x (if litho-p 15 18)) (+ y 41)
                                   (bevel-ramp-fg cr) :font :mono-small))))))))
  :click-fn
  (lambda (inst engine fp)
    (declare (ignore inst engine))
    (%schedule-battery-probe (get-internal-real-time))
    (setf (front-panel-dirty-p fp) t)))

;;; ---------------------------------------------------------------------------
;;; 4. Motif / CDE Front Panel Renderer (Console + Instruments + Mouse-Doc)
;;; ---------------------------------------------------------------------------

(defvar *compose-front-widgets* nil)
(defvar *record-box* (constantly nil))
(defvar *bar-screen-x* 0)
(defvar *bar-screen-y* 0)

(defun paint-workbench-bay (canvas fp x width main-h th &optional (y 5))
  (let ((cr (theme-chrome-ramp th))
        (litho-p (litho-theme-p th))
        (screen-x *bar-screen-x*))
    ;; Workbench and its editor drawer share a single bay.
    (let* ((dkey :editor) (glyph "λ") (title "Workbench")
           (cmd-sym 'generix.workbench::toggle-super-workbench)
           (slot-w width)
           (open-p (eq (front-panel-open-drawer fp) dkey))
           (ax (+ screen-x x)))
      (cond
        ((and litho-p (<= main-h 46))
         ;; Slim single-row Litho flat cell: integrated 6px top drawer lip + 16x16 icon + "Workbench"
         (let* ((total-h (max 16 (- main-h 10)))
                (arr-h 6)
                (ty (+ y arr-h))
                (th-h (max 10 (- total-h arr-h)))
                (light-p (theme-chrome-light-p th)))
           (canvas-fill-rect canvas x y slot-w total-h (theme-surface-2 th))
           (canvas-stroke-rect canvas x y slot-w total-h 1
                               (if open-p (theme-hairline th) (theme-rule-muted th)))
           ;; Subtle integrated top drawer chevron lip
           (when open-p
             (canvas-fill-rect canvas (+ x 1) (+ y 1) (max 0 (- slot-w 2)) (- arr-h 1)
                               (if light-p (theme-active-base th) (theme-surface-0 th)))
             (canvas-fill-rect canvas (+ x 1) (+ y 1) (max 0 (- slot-w 2)) 2
                               (theme-signal-accent th)))
           (canvas-draw-triangle canvas (+ x (truncate slot-w 2)) (+ y 3) 2 :up
                                 (if (and open-p light-p)
                                     (bevel-ramp-fg (theme-active-ramp th))
                                     (theme-chrome-muted-fg th)))
           (funcall *record-box* x y slot-w arr-h (list :drawer dkey) 'presentation-object
                    (format nil "[DRAWER:~A]" dkey)
                    (lambda (hh e)
                      (declare (ignore hh e))
                      (front-panel-toggle-drawer fp dkey ax)))
           ;; Centered icon + "Workbench" label inside single row (never clips at ~84px)
           (with-canvas-clip (canvas (+ x 2) ty (max 0 (- slot-w 4)) th-h)
             (let* ((tw (measure-text title :font :ui-small))
                    (icon-sz (if (< slot-w 92) 14 16))
                    (icon-gap (if (< slot-w 92) 3 4))
                    (content-w (+ icon-sz icon-gap tw))
                    (cx (+ x (max 2 (floor (- slot-w content-w) 2))))
                    (iy (+ ty (max 0 (floor (- th-h icon-sz) 2))))
                    (ly (+ ty (max 1 (floor (- th-h 12) 2)))))
               (unless (generix.ui:draw-icon canvas :workbench cx iy icon-sz)
                 (canvas-draw-text canvas glyph (+ cx 2) ly
                                   (theme-chrome-accent-fg th) :font :mono-bold))
               (canvas-draw-text canvas title (+ cx icon-sz icon-gap) ly
                                 (bevel-ramp-fg cr) :font :ui-small)))
           (funcall *record-box* x ty slot-w th-h (find-command cmd-sym) 'desktop-command
                    (format nil "[LAUNCH:~A]" title)
                    (lambda (hh e)
                      (declare (ignore hh e))
                      (front-panel-close-drawers fp)
                      (invoke-command cmd-sym nil)))))
        (t
         (let ((arr-h 14))
           ;; Pop-up drawer trigger arrow (^)
           (if litho-p
               (let ((ar (theme-active-ramp th)))
                 (canvas-fill-rect canvas x y slot-w arr-h
                                   (if open-p (theme-active-base th) (theme-surface-2 th)))
                 (canvas-stroke-rect canvas x y slot-w arr-h 1
                                     (if open-p (theme-hairline th) (theme-rule-muted th)))
                 (when open-p
                   (canvas-fill-rect canvas (+ x 1) (+ y arr-h -2) (max 0 (- slot-w 2)) 1
                                     (theme-signal-accent th)))
                 (canvas-draw-triangle canvas (+ x (truncate slot-w 2)) (+ y (truncate arr-h 2))
                                       3 :up (if open-p (bevel-ramp-fg ar) (bevel-ramp-fg cr))))
               (progn
                 (generix.ui:paint-bevel canvas x y slot-w arr-h
                                         (if open-p (bevel-ramp-sel cr) (bevel-ramp-base cr))
                                         (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                         :bevel 1 :sunken-p open-p)
                 (canvas-draw-triangle canvas (+ x (truncate slot-w 2)) (+ y (truncate arr-h 2))
                                       3 :up (bevel-ramp-fg cr))))
           (funcall *record-box* x y slot-w arr-h (list :drawer dkey) 'presentation-object
                    (format nil "[DRAWER:~A]" dkey)
                    (lambda (hh e)
                      (declare (ignore hh e))
                      (front-panel-toggle-drawer fp dkey ax)))
           ;; Main launcher tile
           (let ((ty (+ y arr-h 2))
                 (th-h (- main-h arr-h 12)))
             (if litho-p
                 (progn
                   (canvas-fill-rect canvas x ty slot-w th-h (theme-surface-2 th))
                   (canvas-stroke-rect canvas x ty slot-w th-h 1 (theme-rule-muted th))
                   (when (and (> slot-w 6) (> th-h 4))
                     (canvas-fill-rect canvas (+ x 1) (+ ty 1) 3 (- th-h 2) (theme-signal-accent th))))
                 (generix.ui:paint-bevel canvas x ty slot-w th-h
                                         (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                         :bevel 2))
             (let* ((tw (measure-text title :font :ui-small))
                    (beside (>= width (+ tw 34)))
                    (ix (if beside (+ x (if litho-p 6 4)) (+ x (floor (- width 24) 2))))
                    (iy (if beside (+ ty (floor (- th-h 24) 2)) (+ ty 2))))
               (unless (generix.ui:draw-icon canvas :workbench ix iy 24)
                 (canvas-draw-text canvas glyph (+ ix 6) (+ iy 3)
                                   (if litho-p (theme-active-base th) (theme-chrome-accent-fg th))
                                   :font :mono-bold))
               (canvas-draw-text canvas title
                                 (if beside (+ ix (if litho-p 26 28)) (+ x (max 2 (floor (- width tw) 2))))
                                 (if beside (+ ty (floor (- th-h 12) 2)) (+ ty 27))
                                 (bevel-ramp-fg cr) :font :ui-small))
             (funcall *record-box* x ty slot-w th-h (find-command cmd-sym) 'desktop-command
                      (format nil "[LAUNCH:~A]" title)
                      (lambda (hh e)
                        (declare (ignore hh e))
                        (front-panel-close-drawers fp)
                        (invoke-command cmd-sym nil))))))))))

(defun activity-jewel (name theme active)
  (let ((color (theme-jewel-color name theme)))
    (if active color (adjust-rgba-luma color -0.5))))

(defun paint-activities-bay (canvas fp x width main-h th &optional (y 5))
  (let* ((engine (widget-engine fp)) (cur-act (engine-active-activity engine))
         (all-wins (engine-list-all-active-surfaces engine))
         (ar (theme-active-ramp th)) (cr (theme-chrome-ramp th))
         (litho-p (litho-theme-p th))
         (bay-w width)
         (bay-h (- main-h 10))
         (activities (engine-activities engine))
         (pages (ceiling (length activities) 4))
         (page (if (eq cur-act (last-active fp))
                   (min (activity-page fp) (1- pages))
                   (floor (position cur-act activities) 4)))
         (acts (nthcdr (* 4 page) activities)))
    (setf (activity-page fp) page (last-active fp) cur-act)
    (if litho-p
        ;; Chroma Lithograph: Single-row horizontal activity rocker pills
        (let* ((light-p (theme-chrome-light-p th))
               (pill-h (min 28 (max 18 (- bay-h 4))))
               (pill-y (+ y (floor (- bay-h pill-h) 2)))
               (n-shown (max 1 (min 4 (length acts))))
               (page-w (if (> pages 1) 20 0))
               (gap 3)
               (usable-w (max 24 (- bay-w page-w)))
               (sw-w (max 20 (floor (- usable-w (* gap (1- n-shown))) n-shown))))
          (when (> pages 1)
            (let ((px (+ x bay-w -18)))
              (canvas-fill-rect canvas px pill-y 18 pill-h (theme-surface-2 th))
              (canvas-stroke-rect canvas px pill-y 18 pill-h 1 (theme-rule-muted th))
              (canvas-draw-text canvas ">" (+ px 5) (+ pill-y (max 1 (floor (- pill-h 13) 2)))
                                (bevel-ramp-fg cr) :font :mono-small)
              (funcall *record-box* px pill-y 18 pill-h 'activity-pages 'presentation-object "Next activity page"
                       (lambda (hud engine)
                         (declare (ignore hud engine))
                         (setf (activity-page fp) (mod (1+ page) pages)
                               (front-panel-dirty-p fp) t)))))
          (loop for act in acts
                for idx from 0 below 4 do
                  (let* ((sx (+ x (* idx (+ sw-w gap))))
                         (active-p (eq act cur-act))
                         (cnt (count act all-wins :key #'surface-entry-activity))
                         (aname (symbol-name act))
                         (lbl (if (plusp cnt) (format nil "~A ~D" aname cnt) aname))
                         (pill-bg (cond ((and active-p light-p) (theme-active-base th))
                                        (t (theme-surface-2 th))))
                         (pill-border (if active-p (theme-hairline th) (theme-rule-muted th)))
                         (pill-fg (if (and active-p light-p) (bevel-ramp-fg ar) (bevel-ramp-fg cr)))
                         (jewel-sz 5))
                    (canvas-fill-rect canvas sx pill-y sw-w pill-h pill-bg)
                    (canvas-stroke-rect canvas sx pill-y sw-w pill-h 1 pill-border)
                    (when (and active-p (>= pill-h 6))
                      (canvas-fill-rect canvas sx (+ pill-y pill-h -2) sw-w 2 (theme-signal-accent th)))
                    (canvas-fill-rect canvas (+ sx 4) (+ pill-y (floor (- pill-h jewel-sz) 2))
                                      jewel-sz jewel-sz (activity-jewel act th active-p))
                    (let ((text-x (+ sx 4 jewel-sz 3))
                          (text-w (max 0 (- sw-w (+ 4 jewel-sz 5)))))
                      (with-canvas-clip (canvas text-x pill-y text-w pill-h)
                        (let* ((font (if active-p :ui-bold :ui-small))
                               (tw (measure-text lbl :font font))
                               (draw-lbl (if (and (> tw text-w) (plusp cnt)) aname lbl))
                               (draw-w (if (eq draw-lbl lbl) tw (measure-text draw-lbl :font font))))
                          (canvas-draw-text canvas draw-lbl
                                            (+ text-x (max 0 (floor (- text-w draw-w) 2)))
                                            (+ pill-y (max 2 (floor (- pill-h 12) 2)))
                                            pill-fg :font font))))
                    (let ((target-act act))
                      (funcall *record-box* sx pill-y sw-w pill-h target-act 'desktop-activity lbl
                               (lambda (hh e)
                                 (declare (ignore hh e))
                                 (front-panel-close-drawers fp)
                                 (generix.ui:ui-play-sound :rocker)
                                 (invoke-command 'switch-activity target-act)))))))
        ;; Motif / CDE: Center 2x2 Physical Activity Rocker Switch Bay
        (let* ((sw-w (truncate (- bay-w 14 (if (> pages 1) 22 0)) 2))
               (sw-h (truncate (- bay-h 12) 2)))
          (generix.ui:paint-bevel canvas x y bay-w bay-h
                                  (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                  :bevel 2 :sunken-p t)
          (when (> pages 1)
            (let ((px (+ x bay-w -24)))
              (generix.ui:paint-bevel canvas px (+ y 4) 19 (- bay-h 8)
                                      (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr))
              (canvas-draw-text canvas ">" (+ px 5) (+ y -5 (truncate main-h 2)) (bevel-ramp-fg cr))
              (funcall *record-box* px (+ y 4) 19 (- bay-h 8) 'activity-pages 'presentation-object "Next activity page"
                       (lambda (hud engine)
                         (declare (ignore hud engine))
                         (setf (activity-page fp) (mod (1+ page) pages)
                               (front-panel-dirty-p fp) t)))))
          (loop for act in acts
                for idx from 0 below 4 do
                  (let* ((col (mod idx 2))
                         (row (truncate idx 2))
                         (sx (+ x 5 (* col (+ sw-w 4))))
                         (sy (+ y 4 (* row (+ sw-h 4))))
                         (active-p (eq act cur-act))
                         (cnt (count act all-wins :key #'surface-entry-activity))
                         (lbl (format nil "~S(~D)" act cnt))
                         (r (if active-p ar cr)))
                    (generix.ui:paint-bevel canvas sx sy sw-w sw-h
                                            (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                            :bevel 2 :sunken-p active-p)
                    (canvas-fill-rect canvas (+ sx 4) (+ sy (floor (- sw-h 5) 2)) 5 5
                                      (activity-jewel act th active-p))
                    (with-canvas-clip (canvas (+ sx 11) sy (- sw-w 13) sw-h)
                      (canvas-draw-text canvas lbl
                                        (+ sx (max 11 (truncate (+ 8 sw-w (- (measure-text lbl :font :mono-small))) 2)))
                                        (+ sy (max 3 (truncate (- sw-h 12) 2)))
                                        (bevel-ramp-fg r) :font :mono-small))
                    (let ((target-act act))
                      (funcall *record-box* sx sy sw-w sw-h target-act 'desktop-activity lbl
                               (lambda (hh e)
                                 (declare (ignore hh e))
                                 (front-panel-close-drawers fp)
                                 (generix.ui:ui-play-sound :rocker)
                                 (invoke-command 'switch-activity target-act))))))))))

(defun paint-instrument-bay (inst canvas fp x iw main-h th &optional (y 5))
  (let ((cr (theme-chrome-ramp th)) (engine (widget-engine fp))
        (litho-p (litho-theme-p th))
        (screen-x *bar-screen-x*) (screen-y *bar-screen-y*)
        (cell-h (max 1 (- main-h 10))))
    (if (typep inst 'bar-widget)
        (let* ((drawer (widget-drawer inst))
               (dy (if drawer (if (and litho-p (<= cell-h 38)) 8 14) 0))
               (anchor (+ screen-x x)))
          (when drawer
            (if litho-p
                (progn
                  (canvas-fill-rect canvas x y iw dy (theme-surface-2 th))
                  (canvas-stroke-rect canvas x y iw dy 1 (theme-rule-muted th)))
                (generix.ui:paint-bevel canvas x y iw dy (bevel-ramp-base cr)
                                        (bevel-ramp-hi cr) (bevel-ramp-lo cr)))
            (canvas-draw-triangle canvas (+ x (floor iw 2)) (+ y (floor dy 2))
                                  (if (<= dy 8) 2 3) :up (bevel-ramp-fg cr))
            (funcall *record-box* x y iw dy (list :drawer (instrument-name inst)) 'presentation-object
                 (%instrument-doc inst)
                 (lambda (hud engine)
                   (declare (ignore hud engine))
                   (front-panel-toggle-drawer fp inst anchor))))
          (paint-bar-widget fp inst :front-panel canvas x (+ y dy) iw (max 1 (- cell-h dy))
                            screen-x screen-y))
        (progn
          (instrument-render inst canvas x y iw cell-h engine fp th)
          (let ((cur-inst inst))
            (funcall *record-box* x y iw cell-h cur-inst 'presentation-object
                 (format nil "[INSTRUMENT:~A]" (instrument-name cur-inst))
                 (lambda (hh e)
                   (declare (ignore hh))
                   (front-panel-close-drawers fp)
                   (instrument-handle-click cur-inst e fp))))))))

(defun %paint-litho-wholine (canvas fp w my doc-h th)
  "Render the full-bleed two-half Genera Wholine footer strip for LITHO-THEME with 0 B GC."
  (let* ((bg (theme-wholine-bg th))
         (fg (theme-wholine-fg th))
         (dim (theme-wholine-dim th))
         (sig (theme-signal-accent th))
         (raw-obj (or (front-panel-mouse-doc-obj fp) ""))
         (max-obj-w (max 80 (min 340 (floor (* w 42) 100))))
         (obj-w (min max-obj-w (measure-text raw-obj :font :mono-bold)))
         (obj-x (max 240 (- w obj-w 12)))
         (sep-x (- obj-x 16))
         (left-clip-w (max 0 (- sep-x 18)))
         (text-y (+ my 6))
         (box-y (+ my 4))
         (box-h 16))
    ;; Full-bleed dark-ink Wholine strip + 1px top structural ink rule
    (canvas-fill-rect canvas 0 my w doc-h bg)
    (canvas-fill-rect canvas 0 my w 1 (theme-hairline th))
    ;; Left half: boxed keycap badges (L / M / R) + hints, or modal rename/probe strip
    (when (plusp left-clip-w)
      (with-canvas-clip (canvas 10 (+ my 1) left-clip-w (- doc-h 2))
        (cond
          ((rename-target fp)
           (let ((cx 10))
             (canvas-fill-rect canvas cx box-y 30 box-h sig)
             (canvas-draw-text canvas "REN" (+ cx 4) (+ my 5) bg :font :mono-bold)
             (incf cx 36)
             (let ((aname (string (activity-name (rename-target fp))))
                   (rtxt (rename-text fp)))
               (canvas-draw-text canvas aname cx text-y fg :font :mono-bold)
               (incf cx (+ (measure-text aname :font :mono-bold) 4))
               (canvas-draw-text canvas ":" cx text-y dim :font :mono-small)
               (incf cx 10)
               (canvas-draw-text canvas rtxt cx text-y fg :font :mono-small)
               (incf cx (measure-text rtxt :font :mono-small))
               (canvas-draw-text canvas "_   Enter: save / Esc: cancel" cx text-y dim :font :mono-small))))
          ((and (panel-session fp)
                (generix.overlay:hud-probe-mode-p (generix.session:session-hud (panel-session fp))))
           (canvas-fill-rect canvas 10 box-y 46 box-h sig)
           (canvas-draw-text canvas "PROBE" 14 (+ my 5) bg :font :mono-bold)
           (canvas-draw-text canvas "Click an object to inspect   Esc to cancel"
                             64 text-y fg :font :mono-small))
          (t
           (let ((cx 10))
             (flet ((draw-keycap-hint (key hint)
                      (when (and hint (< cx (- sep-x 24)))
                        (let* ((bw 16)
                               (kw (measure-text key :font :mono-bold))
                               (kx (+ cx (max 2 (floor (- bw kw) 2)))))
                          (canvas-stroke-rect canvas cx box-y bw box-h 1 dim)
                          (canvas-draw-text canvas key kx (+ my 5) fg :font :mono-bold)
                          (incf cx (+ bw 6))
                          (canvas-draw-text canvas hint cx text-y fg :font :mono-small)
                          (incf cx (+ (measure-text hint :font :mono-small) 14))))))
               (draw-keycap-hint "L" (front-panel-mouse-doc-left fp))
               (draw-keycap-hint "M" (front-panel-mouse-doc-mid fp))
               (draw-keycap-hint "R" (front-panel-mouse-doc-right fp))))))))
    ;; Right half: clean vertical | separator + signal accent pip + bold hovered object label
    (when (> sep-x 16)
      (canvas-fill-rect canvas sep-x (+ my 4) 1 (max 4 (- doc-h 8)) dim)
      (canvas-fill-rect canvas (+ sep-x 6) (+ my 10) 4 4 sig))
    (let ((obj-clip-w (max 0 (- w obj-x 8))))
      (when (plusp obj-clip-w)
        (with-canvas-clip (canvas obj-x (+ my 1) obj-clip-w (- doc-h 2))
          (canvas-draw-text canvas raw-obj obj-x (+ my 5) fg :font :mono-bold))))))

(defun paint-front-panel (canvas engine fp screen-x screen-y)
  "Render the centered bottom CDE Front Panel + extensible hardware instruments +
optional Genera Mouse-Documentation Strip into CANVAS."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (litho-p (litho-theme-p th))
         (show-wholine-p (or (not litho-p)
                             (and (> h 48) (%litho-show-wholine-p))))
         (doc-h (if show-wholine-p 24 0))
         (main-h (- h doc-h))
         (compact-p (and litho-p (<= main-h 46)))
         (widget-y (if compact-p 3 5))
         (widget-h (if compact-p (max 1 (- main-h 6)) (max 1 (- main-h 10))))
         (boxes '())
         (x (if litho-p 2 6)))
    (flet ((rec (lx ly bw bh obj ptype lbl fn)
             (push (make-presentation-box :x (+ screen-x lx) :y (+ screen-y ly)
                                          :w bw :h bh
                                          :object obj :ptype ptype :label lbl :action-fn fn)
                   boxes))
           (draw-handle (hx side)
             (if litho-p
                 (let ((hy 4)
                       (hh (max 4 (- main-h 8))))
                   (canvas-fill-stipple-rect canvas hx hy 8 hh
                                             (theme-chrome-base th) (theme-rule-muted th)
                                             :step 4 :stripe-w 1)
                   (canvas-fill-rect canvas (if (eq side :left) (+ hx 10) (- hx 3))
                                     hy 1 hh (theme-rule-muted th)))
                 (progn
                   (generix.ui:paint-bevel canvas hx 6 12 (- main-h 12)
                                           (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                           :bevel 2)
                   (dolist (gy (list 14 (truncate main-h 2) (- main-h 18)))
                     (canvas-draw-groove canvas (+ hx 3) gy 6 :orientation :horizontal
                                         :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr)))))))
      ;; Outer frame + panel body
      (if litho-p
          (progn
            (canvas-fill-rect canvas 0 0 w h (theme-chrome-base th))
            (canvas-fill-rect canvas 0 0 w 2 (theme-hairline th))
            (when (and (plusp doc-h) (> main-h 2))
              (canvas-fill-rect canvas 0 (1- main-h) w 1 (theme-rule-muted th))))
          (progn
            (canvas-fill-rect canvas 0 0 w h (theme-hairline th))
            (generix.ui:paint-bevel canvas 1 1 (- w 2) (- h 2)
                                    (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                    :bevel 2)))

      ;; Left sculpted handle / compact stippled end-cap
      (draw-handle x :left)
      (incf x (if litho-p 13 18))

      (prepare-bar fp engine :front-panel)
      (let ((*record-box* #'rec) (*bar-screen-x* screen-x) (*bar-screen-y* screen-y))
        (if *compose-front-widgets*
            (funcall *compose-front-widgets* canvas x widget-y
                     (max 0 (- w x (if litho-p 15 22))) widget-h th fp)
            (let ((bay-main-h (+ widget-h 10))
                  (act-w (if litho-p 240 176))
                  (sep-y (+ widget-y 3))
                  (sep-h (max 1 (- widget-h 6))))
              (paint-workbench-bay canvas fp x 76 bay-main-h th widget-y)
              (when litho-p
                (canvas-fill-rect canvas (+ x 82) sep-y 1 sep-h (theme-rule-muted th)))
              (incf x 90)
              (paint-activities-bay canvas fp x act-w bay-main-h th widget-y)
              (when litho-p
                (canvas-fill-rect canvas (+ x act-w 7) sep-y 1 sep-h (theme-rule-muted th)))
              (incf x (+ act-w 16))
              (let* ((items (list-bar-items :bar :front-panel :enabled-only t))
                     (end (- w (if litho-p 15 22)))
                     (extra (floor (max 0 (- end x (loop for i in items sum (+ 6 (instrument-width i)))))
                                   (max 1 (count-if-not (lambda (i) (typep i 'bar-widget)) items)))))
                (loop for (item . tail) on items do
                  (let ((iw (if (typep item 'bar-widget) (min (- end x) (instrument-width item))
                                (+ extra (instrument-width item)))))
                    (when (and (plusp iw) (<= (+ x iw) end))
                      (paint-instrument-bay item canvas fp x iw bay-main-h th widget-y)
                      (when (and litho-p tail (< (+ x iw 3) end))
                        (canvas-fill-rect canvas (+ x iw 2) sep-y 1 sep-h (theme-rule-muted th)))
                      (incf x (+ iw 6)))))))))

      ;; Right sculpted handle / compact stippled end-cap
      (if litho-p
          (progn
            (draw-handle (- w 10) :right)
            (rec (- w 12) 4 12 (max 4 (- main-h 8)) (find-command 'open-bar-customizer) 'desktop-command
                 "Customize bars" (lambda (hud engine) (declare (ignore hud engine))
                                    (invoke-command 'open-bar-customizer nil))))
          (progn
            (draw-handle (- w 18) :right)
            (rec (- w 18) 6 12 (- main-h 12) (find-command 'open-bar-customizer) 'desktop-command
                 "Customize bars" (lambda (hud engine) (declare (ignore hud engine))
                                    (invoke-command 'open-bar-customizer nil)))))

      ;; Bottom Integrated Genera Mouse-Documentation Strip (optional under Litho)!
      (when (plusp doc-h)
        (let ((my main-h))
          (if litho-p
              (%paint-litho-wholine canvas fp w my doc-h th)
              (progn
                (canvas-draw-groove canvas 3 my (- w 6) :orientation :horizontal
                                    :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
                (generix.ui:paint-bevel canvas 4 (+ my 2) (- w 8) (- doc-h 5)
                                        (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                        :bevel 1 :sunken-p t)
                (let* ((obj-str (truncate-text (front-panel-mouse-doc-obj fp) 38))
                       (obj-w (measure-text obj-str :font :mono-small))
                       (obj-x (max 320 (- w obj-w 12)))
                       (hints (cond ((rename-target fp)
                                     (format nil "Rename ~A: ~A_    Enter to save / Esc to cancel"
                                             (activity-name (rename-target fp)) (rename-text fp)))
                                    ((and (panel-session fp) (generix.overlay:hud-probe-mode-p
                                                           (generix.session:session-hud (panel-session fp))))
                                     "INSPECTION MODE   Click an object to inspect   Esc to cancel")
                                    (t
                                     (format nil "[L] ~A   [M] ~A   [R] ~A"
                                             (front-panel-mouse-doc-left fp)
                                             (front-panel-mouse-doc-mid fp)
                                             (front-panel-mouse-doc-right fp)))))
                       (max-hint-ch (max 20 (truncate (- obj-x 24) 7))))
                  (canvas-draw-text canvas (truncate-text hints max-hint-ch)
                                    12 (+ my 5) (theme-syn-kw th) :font :mono-small)
                  (canvas-draw-text canvas obj-str obj-x (+ my 5) (theme-syn-num th) :font :mono-small)))))))
    (reconcile-bar-input fp)
    (setf (front-panel-hit-boxes fp) (nreverse boxes)
          (front-panel-dirty-p fp) nil)))

;;; ---------------------------------------------------------------------------
(defun render-motif-front-panel (canvas engine fp screen-x screen-y)
  "Render or blit the cached CDE Front Panel into CANVAS at (SCREEN-X, SCREEN-Y) with 0 B steady-state allocation."
  (let ((cache (front-cache fp)) (w (canvas-width canvas)) (h (canvas-height canvas)))
    (if (and (not (panel-needs-paint-p fp)) (bar-image-valid-p cache engine screen-x screen-y w h canvas))
        (transfer-bar-image cache canvas 0 0 nil)
        (progn
          (paint-front-panel canvas engine fp screen-x screen-y)
          (setf (front-cache fp) (save-bar-image cache canvas engine screen-x screen-y w h 0 0))))
    nil))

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
     (append
      (when *hardware-rack-open-fn*
        (list (list "Hardware Rack" (lambda () (funcall *hardware-rack-open-fn* :audio)))))
      (when (find-command 'open-epoch)
        (list (list "Generix Epoch" (lambda () (invoke-command 'open-epoch nil)))))
      (list (list "Settings & Keys"        (lambda () (invoke-command 'open-settings nil)))
           (list "Lisp Listener (Sup+l)"  (lambda () (invoke-command 'open-listener nil)))
           (list "Object Inspector (Sup+i)" (lambda () (invoke-command 'open-inspector nil)))
           (list "Document Examiner"      (lambda () (invoke-command 'launch-docs-window nil)))
           (list "Visual Probe (Sup+?)"   (lambda () (invoke-command 'toggle-probe-mode nil)))
           (list "Quit Session (Sup+Esc)" (lambda () (invoke-command 'generix.session:quit-session nil))))))))

(defun render-front-panel-subpanel (canvas fp screen-x screen-y &key editor-win)
  "Render the open CDE pop-up subpanel drawer into CANVAS and return its hit-boxes."
  (let* ((drawer (front-panel-open-drawer fp))
         (th (active-theme))
         (litho-p (litho-theme-p th))
         (jewel (and (not litho-p) (not (eq :flat-motif (theme-chrome-finish)))))
         (w (max 1 (- (canvas-width canvas) (cond (litho-p 4) (jewel 6) (t 0)))))
         (h (max 1 (- (canvas-height canvas) (cond (litho-p 4) (jewel 5) (t 0)))))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (items (%subpanel-items drawer editor-win))
         (boxes '())
         (y 26))
    (cond
      (litho-p
       (canvas-clear canvas 0)
       (canvas-fill-hard-shadow canvas 0 0 w h :offset-x 4 :offset-y 4 :rgba (theme-shadow-rgba th))
       (canvas-fill-rect canvas 0 0 w h (theme-surface-2 th))
       (canvas-stroke-rect canvas 0 0 w h 2 (theme-hairline th))
       ;; Solid-ink active header bar
       (when (and (> w 4) (> h 26))
         (canvas-fill-rect canvas 2 2 (- w 4) 22 (theme-active-base th))
         (canvas-fill-rect canvas 2 23 (- w 4) 1 (theme-hairline th))))
      (t
       (when jewel
         (canvas-clear canvas 0)
         (canvas-fill-drop-shadow canvas 0 0 w h :offset-x 4 :offset-y 4 :spread 2 :alpha 60)
         (canvas-fill-drop-shadow canvas 0 0 w h :offset-x 2 :offset-y 2 :spread 1 :alpha 112))
       (canvas-fill-rect canvas 0 0 w h (theme-hairline th))
       (generix.ui:paint-bevel canvas 1 1 (- w 2) (- h 2)
                               (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                               :bevel 2)
       ;; Subpanel header strip
       (generix.ui:paint-bevel canvas 4 4 (- w 8) 20
                               (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                               :bevel 1)))
    (with-canvas-clip (canvas 8 4 (max 0 (- w 16)) 20)
      (canvas-draw-text canvas (drawer-title drawer)
                        10 7 (bevel-ramp-fg ar) :font :ui-bold))
    (when (drawer-builder drawer)
      (paint-bar-widget fp drawer :drawer canvas 6 y (- w 12) (- h y 6) screen-x screen-y))
    ;; Clickable item buttons
    (loop for (spec . tail) on items do
      (destructuring-bind (lbl fn) spec
        (when (<= (+ y 22) (- h 2))
          (if litho-p
              (progn
                (canvas-fill-rect canvas 4 y (max 0 (- w 8)) 22 (theme-surface-2 th))
                (canvas-fill-rect canvas 6 (+ y 9) 3 4 (theme-signal-accent th))
                (when (and tail (<= (+ y 24) (- h 2)))
                  (canvas-fill-rect canvas 6 (+ y 23) (max 0 (- w 12)) 1 (theme-rule-muted th))))
              (generix.ui:paint-bevel canvas 6 y (- w 12) 22
                                      (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 2))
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
         (litho-p (litho-theme-p th))
         (tiled (remove-if #'surface-entry-floating-p (engine-list-active-surfaces engine)))
         (n (length tiled))
         (foc-id (engine-focused-surface-id engine))
         (active-entry (or (find foc-id tiled :key #'surface-entry-id) (first tiled)))
         (boxes '()))
    ;; Tab-tray background + bottom ridge line
    (if litho-p
        (progn
          (canvas-fill-rect canvas 0 0 w h (theme-chrome-base th))
          (canvas-fill-rect canvas 0 (1- h) w 1 (theme-hairline th)))
        (progn
          (generix.ui:paint-bevel canvas 0 0 w h (bevel-ramp-sel cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                  :bevel 1 :sunken-p t)
          (canvas-fill-rect canvas 0 (1- h) w 1 (bevel-ramp-lo cr))))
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
                      (if litho-p
                          (progn
                            (canvas-fill-rect canvas tx ty draw-w th-h
                                              (if act-p (theme-active-base th) (theme-surface-2 th)))
                            (canvas-stroke-rect canvas tx ty draw-w th-h 1
                                                (if act-p (theme-hairline th) (theme-rule-muted th)))
                            (when act-p
                              (canvas-fill-rect canvas tx ty draw-w 2 (theme-signal-accent th))))
                          (progn
                            ;; Raised Motif folder tab (active merges seamlessly downward!)
                            (generix.ui:paint-bevel canvas tx ty draw-w th-h
                                                    (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                                    :bevel (if act-p 2 1))
                            (when act-p
                              ;; Seamless open bottom seam on the active tab
                              (canvas-fill-rect canvas (+ tx 2) (- h 2) (max 4 (- draw-w 4)) 2
                                                (bevel-ramp-base ramp)))))
                      (canvas-draw-text canvas lbl (+ tx 8) (+ ty (if act-p 5 4))
                                        (bevel-ramp-fg ramp)
                                        :font (if act-p :ui-bold :ui-small))
                      ;; Inline [x] close control on the tab's right edge
                      (when (>= draw-w 60)
                        (let ((cx (+ tx draw-w (- close-w) -3)))
                          (if litho-p
                              (progn
                                (canvas-fill-rect canvas cx close-y 14 14 (theme-surface-2 th))
                                (canvas-stroke-rect canvas cx close-y 14 14 1 (theme-hairline th)))
                              (generix.ui:paint-bevel canvas cx close-y 14 14
                                                      (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                                      :bevel 1))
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
          (if litho-p
              (progn
                (canvas-fill-rect canvas bx 4 badge-w (- h 8) (theme-surface-2 th))
                (canvas-stroke-rect canvas bx 4 badge-w (- h 8) 1 (theme-hairline th)))
              (generix.ui:paint-bevel canvas bx 4 badge-w (- h 8)
                                      (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr) :bevel 1))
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
