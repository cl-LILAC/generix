;;;; Display profiles, the KEEP / REVERT confirmation timer and the Display Arranger.
;;;;
;;;; Saved profiles live in ~/.config/generix/displays.sexp, one keyword plist in
;;;; the declarative style of lilac-init manifests and lilac-os control frames:
;;;;
;;;;   (:schema :lilac-display-profiles
;;;;    :version 1
;;;;    :profiles
;;;;    ((:name "U2723QE + Laptop panel"
;;;;      :fingerprint-set ("edid-1f0c..." "edid-9a41...")
;;;;      :front-panel-output "edid-1f0c..."
;;;;      :outputs
;;;;      ((:name "DP-1" :make "Dell Inc." :model "U2723QE" :serial "7HX"
;;;;        :edid-fingerprint "edid-1f0c..."
;;;;        :enabled t :primary t :x 0 :y 0
;;;;        :mode (:width 2560 :height 1440 :refresh-mhz 143998)
;;;;        :scale 1.0 :transform :normal :window-layout :bsp)
;;;;       ...))))
;;;;
;;;; The file is data only. It is read with *READ-EVAL* NIL and a readtable in
;;;; which every reader macro except lists, strings and comments is an error.
;;;; Keys this version does not know are kept and written back, so another LILAC
;;;; component can add fields without Generix dropping them.
(defpackage #:generix.displays
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  ;; The Front Panel poller list is the desktop's shared once-per-step hook.
  (:local-nicknames (#:quota #:generix.ai-quota))
  (:export
   ;; Model
   #:display-mode #:make-display-mode #:mode-width #:mode-height #:mode-refresh-mhz
   #:mode-preferred-p
   #:display-output #:output-id #:copy-display-output #:output-name #:output-make #:output-model
   #:output-serial #:output-edid-fingerprint #:output-x #:output-y #:output-width
   #:output-height #:output-refresh-mhz #:output-scale #:output-transform #:output-window-layout
   #:output-enabled-p #:output-primary-p #:output-available-modes #:output-extra
   #:output-label #:output-logical-size #:output-config=
   #:display-profile #:make-display-profile #:copy-display-profile #:profile-name
   #:profile-fingerprint-set #:profile-outputs #:profile-front-panel-output
   #:profile-extra #:profile-front-panel-display
   #:compute-edid-fingerprint #:fingerprint-set #:find-matching-profile #:layout=
   ;; Arrangement geometry
   #:snap-position #:place-output #:tidy-layout #:layout-overlaps
   #:layout-contiguous-p #:layout-gap-free-p #:shared-edge
   ;; Persistence
   #:*displays-config-path* #:displays-config-path #:display-config-error
   #:load-display-profiles #:save-display-profiles
   ;; Applying, confirming and reverting
   #:display-manager #:*display-manager* #:manager-layout #:manager-profiles
   #:manager-active-profile #:manager-state #:manager-snapshot #:manager-deadline-ms
   #:manager-last-event #:manager-config-problem
   #:*display-apply-fn* #:apply-layout-in-memory #:*display-apply-log*
   #:*display-probe-fn* #:*display-clock-fn* #:*display-confirm-timeout-ms*
   #:display-apply-error #:update-connected-displays #:refresh-displays
   #:apply-display-layout #:keep-display-changes #:revert-display-changes
   #:tick-display-confirm #:save-layout-as-profile
   ;; Arranger
   #:ui-display-canvas #:display-arranger #:display-arranger-app #:open-display-arranger
   #:arranger-manager #:arranger-draft #:arranger-selected #:arranger-front-panel
   #:arranger-widget #:arranger-dirty-p #:arranger-select #:cycle-output-mode
   #:cycle-output-refresh #:cycle-output-layout #:set-output-scale #:set-output-transform #:set-primary-output
   #:toggle-output-enabled #:set-front-panel-here #:arranger-apply #:arranger-reset
   #:arranger-save-profile #:arranger-keep #:arranger-revert))
(in-package #:generix.displays)

;;; ---------------------------------------------------------------------------
;;; Modes, outputs and profiles
;;; ---------------------------------------------------------------------------

(defparameter *transforms*
  '(:normal :rotate-90 :rotate-180 :rotate-270
    :flipped :flipped-90 :flipped-180 :flipped-270)
  "The wl_output transforms, in protocol order.")

(defclass display-mode ()
  ((width :initarg :width :reader mode-width)
   (height :initarg :height :reader mode-height)
   (refresh-mhz :initarg :refresh-mhz :initform 60000 :reader mode-refresh-mhz)
   (preferred-p :initarg :preferred-p :initform nil :reader mode-preferred-p))
  (:documentation "One video mode an output can be driven at. Never mutated."))

(defun make-display-mode (width height &optional (refresh-mhz 60000) preferred-p)
  (make-instance 'display-mode :width width :height height :refresh-mhz refresh-mhz
                               :preferred-p preferred-p))

(defun format-mode (width height refresh-mhz)
  (format nil "~Dx~D@~DHz" width height (round refresh-mhz 1000)))

(defmethod print-object ((mode display-mode) stream)
  (print-unreadable-object (mode stream :type t)
    (write-string (format-mode (mode-width mode) (mode-height mode) (mode-refresh-mhz mode))
                  stream)))

(defun fnv1a-64 (text)
  "FNV-1a over the UTF-8 octets of TEXT. Stable across images, unlike SXHASH."
  (let ((hash #xcbf29ce484222325))
    (loop for octet across (sb-ext:string-to-octets text :external-format :utf-8)
          do (setf hash (ldb (byte 64 0) (* (logxor hash octet) #x100000001b3))))
    hash))

(defun compute-edid-fingerprint (&key make model serial edid name)
  "Return the identity string of a monitor.
The make, model and serial a compositor reports are preferred. A raw EDID
string identifies a monitor that has none of them, and the connector NAME is
the last resort for a display without any EDID."
  (flet ((clean (text)
           (string-upcase (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))))
    (let ((make (clean make)) (model (clean model)) (serial (clean serial))
          (edid (remove-if (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return #\:)))
                           (clean edid))))
      (cond ((some #'plusp (list (length make) (length model) (length serial)))
             ;; The unit separator keeps ("AB" "C") distinct from ("A" "BC").
             (format nil "edid-~(~16,'0X~)"
                     (fnv1a-64 (format nil "~A~C~A~C~A" make (code-char 31) model
                                       (code-char 31) serial))))
            ((plusp (length edid)) (format nil "edid-~(~16,'0X~)" (fnv1a-64 edid)))
            (t (format nil "port-~(~16,'0X~)" (fnv1a-64 (clean name))))))))

(defclass display-output ()
  ((id :initarg :id :initform nil :reader output-id) ; live HAL generation, never persisted
   (name :initarg :name :reader output-name)
   (make :initarg :make :initform "" :reader output-make)
   (model :initarg :model :initform "" :reader output-model)
   (serial :initarg :serial :initform "" :reader output-serial)
   (edid-fingerprint :initarg :edid-fingerprint :reader output-edid-fingerprint)
   ;; Position of the top-left corner in layout (compositor) coordinates.
   (x :initarg :x :initform 0 :accessor output-x)
   (y :initarg :y :initform 0 :accessor output-y)
   ;; The current mode, in physical pixels and millihertz.
   (width :initarg :width :initform nil :accessor output-width)
   (height :initarg :height :initform nil :accessor output-height)
   (refresh-mhz :initarg :refresh-mhz :initform nil :accessor output-refresh-mhz)
   (scale :initarg :scale :initform 1.0 :accessor output-scale)
   (transform :initarg :transform :initform :normal :accessor output-transform)
   (window-layout :initarg :window-layout :initform :activity :accessor output-window-layout
                  :type (member :activity :bsp :tabbed :floating)
                  :documentation "Window policy for this monitor. :ACTIVITY follows the current workspace.")
   (enabled-p :initarg :enabled-p :initform t :accessor output-enabled-p)
   (primary-p :initarg :primary-p :initform nil :accessor output-primary-p)
   (available-modes :initarg :available-modes :initform nil :accessor output-available-modes)
   ;; Fields of a saved output that this version does not interpret.
   (extra :initarg :extra :initform nil :accessor output-extra))
  (:documentation "A connected monitor: its identity, mode and place in the layout."))

(defmethod initialize-instance :after ((output display-output) &key edid)
  (unless (slot-boundp output 'edid-fingerprint)
    (setf (slot-value output 'edid-fingerprint)
          (compute-edid-fingerprint :make (output-make output) :model (output-model output)
                                    :serial (output-serial output) :edid edid
                                    :name (output-name output))))
  (unless (and (output-width output) (output-height output))
    (let ((mode (or (find-if #'mode-preferred-p (output-available-modes output))
                    (first (output-available-modes output)))))
      (unless mode (error "Display output ~A has neither a mode nor available modes."
                          (output-name output)))
      (setf (output-width output) (mode-width mode) (output-height output) (mode-height mode)
            (output-refresh-mhz output) (mode-refresh-mhz mode))))
  (unless (output-refresh-mhz output) (setf (output-refresh-mhz output) 60000)))

(defun copy-display-output (output)
  "Return an independent copy. Modes are immutable and stay shared."
  (make-instance 'display-output
    :id (output-id output) :name (output-name output) :make (output-make output) :model (output-model output)
    :serial (output-serial output) :edid-fingerprint (output-edid-fingerprint output)
    :x (output-x output) :y (output-y output) :width (output-width output)
    :height (output-height output) :refresh-mhz (output-refresh-mhz output)
    :scale (output-scale output) :transform (output-transform output)
    :window-layout (output-window-layout output)
    :enabled-p (output-enabled-p output) :primary-p (output-primary-p output)
    :available-modes (output-available-modes output) :extra (copy-tree (output-extra output))))

(defun output-label (output)
  "The arranger's one-line label, e.g. DP-1 2560x1440@144Hz [PRIMARY]."
  (format nil "~A ~A~:[~; [PRIMARY]~]~:[ [OFF]~;~]" (output-name output)
          (format-mode (output-width output) (output-height output) (output-refresh-mhz output))
          (output-primary-p output) (output-enabled-p output)))

(defmethod print-object ((output display-output) stream)
  (print-unreadable-object (output stream :type t)
    (format stream "~A at ~D,~D" (output-label output) (output-x output) (output-y output))))

(defun output-config= (a b)
  "True when A and B are the same monitor with the same configuration."
  (and (equal (output-name a) (output-name b))
       (equal (output-edid-fingerprint a) (output-edid-fingerprint b))
       (= (output-x a) (output-x b)) (= (output-y a) (output-y b))
       (= (output-width a) (output-width b)) (= (output-height a) (output-height b))
       (= (output-refresh-mhz a) (output-refresh-mhz b))
       (= (output-scale a) (output-scale b))
       (eq (output-transform a) (output-transform b))
       (eq (output-window-layout a) (output-window-layout b))
       (eq (not (output-enabled-p a)) (not (output-enabled-p b)))
       (eq (not (output-primary-p a)) (not (output-primary-p b)))))

(defun layout= (a b)
  "True when the output lists A and B configure the same monitors identically."
  (and (= (length a) (length b))
       (every (lambda (output)
                (let ((other (find (output-name output) b :key #'output-name :test #'equal)))
                  (and other (output-config= output other))))
              a)))

(defun fingerprint-set (outputs)
  "The sorted fingerprints of OUTPUTS: the key a saved profile is matched by."
  (sort (mapcar #'output-edid-fingerprint outputs) #'string<))

(defun enabled-outputs (outputs) (remove-if-not #'output-enabled-p outputs))

(defun ensure-primary (outputs)
  "Leave exactly one enabled output primary, preferring the one already marked."
  (let* ((enabled (enabled-outputs outputs))
         (primary (or (find-if #'output-primary-p enabled) (first enabled))))
    (dolist (output outputs outputs)
      (setf (output-primary-p output) (eq output primary)))))

(defclass display-profile ()
  ((name :initarg :name :initform nil :accessor profile-name)
   (fingerprint-set :initarg :fingerprint-set :reader profile-fingerprint-set)
   (outputs :initarg :outputs :initform nil :accessor profile-outputs)
   ;; Fingerprint of the output that hosts the Front Panel. NIL follows the primary.
   (front-panel-output :initarg :front-panel-output :initform nil
                       :accessor profile-front-panel-output)
   (extra :initarg :extra :initform nil :accessor profile-extra))
  (:documentation "A complete layout for one set of connected monitors."))

(defmethod initialize-instance :after ((profile display-profile) &key)
  (unless (slot-boundp profile 'fingerprint-set)
    (setf (slot-value profile 'fingerprint-set) (fingerprint-set (profile-outputs profile))))
  (unless (profile-name profile)
    (setf (profile-name profile)
          (format nil "~{~A~^ + ~}"
                  (loop for output in (profile-outputs profile)
                        collect (if (plusp (length (output-model output)))
                                    (output-model output) (output-name output)))))))

(defmethod print-object ((profile display-profile) stream)
  (print-unreadable-object (profile stream :type t)
    (format stream "~S ~D output~:P" (profile-name profile) (length (profile-outputs profile)))))

(defun make-display-profile (outputs &key name front-panel-output extra)
  "Return a profile holding copies of OUTPUTS with exactly one primary."
  (let ((copies (ensure-primary (mapcar #'copy-display-output outputs))))
    (make-instance 'display-profile
      :name name :outputs copies :extra (copy-tree extra)
      :front-panel-output (and (find front-panel-output copies :key #'output-edid-fingerprint
                                                               :test #'equal)
                               front-panel-output))))

(defun copy-display-profile (profile)
  (make-display-profile (profile-outputs profile) :name (profile-name profile)
                        :front-panel-output (profile-front-panel-output profile)
                        :extra (profile-extra profile)))

(defun profile-front-panel-display (profile)
  "The output that hosts the Front Panel: the chosen one while enabled, else the primary."
  (let ((chosen (find (profile-front-panel-output profile) (profile-outputs profile)
                      :key #'output-edid-fingerprint :test #'equal)))
    (if (and chosen (output-enabled-p chosen))
        chosen
        (find-if #'output-primary-p (profile-outputs profile)))))

(defun find-matching-profile (outputs profiles)
  "Return the saved profile for exactly this set of connected OUTPUTS."
  (find (fingerprint-set outputs) profiles :key #'profile-fingerprint-set :test #'equal))

(define-presentation-type display-output (desktop-output)
  "A connected monitor with its mode, scale, transform and layout position.")
(define-presentation-type display-profile (presentation-object)
  "A saved or live display layout for one set of monitors.")
(defmethod present-object ((output display-output))
  (values 'display-output (output-label output)))
(defmethod present-object ((profile display-profile))
  (values 'display-profile (format nil "Display layout ~A" (profile-name profile))))
(defmethod inspect-object ((output display-output) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (output-label output)
          (format nil "Make ~S   Model ~S   Serial ~S" (output-make output) (output-model output)
                  (output-serial output))
          (format nil "Fingerprint   ~A" (output-edid-fingerprint output))
          (format nil "Position   ~D, ~D" (output-x output) (output-y output))
          (format nil "Scale ~A   Transform ~(~A~)" (output-scale output) (output-transform output))
          (format nil "Window layout   ~A" (output-window-layout output))
          (format nil "Available modes   ~{~A~^, ~}"
                  (loop for mode in (output-available-modes output)
                        collect (format-mode (mode-width mode) (mode-height mode)
                                             (mode-refresh-mhz mode)))))))
(defmethod inspect-object ((profile display-profile) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list* (format nil "Layout ~A" (profile-name profile))
           (format nil "Front Panel on ~A"
                   (let ((host (profile-front-panel-display profile)))
                     (if host (output-name host) "no output")))
           (loop for output in (profile-outputs profile)
                 collect (generix.apps::item (output-label output) output 'display-output)))))

;;; ---------------------------------------------------------------------------
;;; Arrangement geometry. All coordinates are layout pixels.
;;; ---------------------------------------------------------------------------

(defparameter *min-shared-edge* 64
  "Adjacent outputs share at least this much edge, so the pointer can cross.")

(defun output-logical-size (output)
  "Width and height of OUTPUT in the layout: its mode, scaled and then rotated."
  (let ((w (max 1 (round (output-width output) (output-scale output))))
        (h (max 1 (round (output-height output) (output-scale output)))))
    (if (member (output-transform output) '(:rotate-90 :rotate-270 :flipped-90 :flipped-270))
        (values h w)
        (values w h))))

(defun output-rect (output)
  (multiple-value-bind (w h) (output-logical-size output)
    (values (output-x output) (output-y output) w h)))

(defun rects-overlap-p (ax ay aw ah bx by bw bh)
  (and (< ax (+ bx bw)) (< bx (+ ax aw)) (< ay (+ by bh)) (< by (+ ay ah))))

(defun shared-edge (a b)
  "Length of the edge outputs A and B share, or 0 when they do not touch."
  (multiple-value-bind (ax ay aw ah) (output-rect a)
    (multiple-value-bind (bx by bw bh) (output-rect b)
      (flet ((span (a0 a1 b0 b1) (max 0 (- (min a1 b1) (max a0 b0)))))
        (cond ((or (= (+ ax aw) bx) (= (+ bx bw) ax)) (span ay (+ ay ah) by (+ by bh)))
              ((or (= (+ ay ah) by) (= (+ by bh) ay)) (span ax (+ ax aw) bx (+ bx bw)))
              (t 0))))))

(defun rect-gap (a b)
  "Manhattan distance between the rectangles of A and B; 0 when they touch or overlap."
  (multiple-value-bind (ax ay aw ah) (output-rect a)
    (multiple-value-bind (bx by bw bh) (output-rect b)
      (+ (max 0 (- ax (+ bx bw)) (- bx (+ ax aw)))
         (max 0 (- ay (+ by bh)) (- by (+ ay ah)))))))

(defun layout-overlaps (outputs)
  "Return the pairs of enabled OUTPUTS whose rectangles overlap."
  (loop for (a . rest) on (enabled-outputs outputs)
        nconc (loop for b in rest
                    when (multiple-value-bind (ax ay aw ah) (output-rect a)
                           (multiple-value-bind (bx by bw bh) (output-rect b)
                             (rects-overlap-p ax ay aw ah bx by bw bh)))
                      collect (cons a b))))

(defun layout-contiguous-p (outputs)
  "True when every enabled output is reachable from the first across shared edges."
  (let* ((enabled (enabled-outputs outputs))
         (reached (and enabled (list (first enabled))))
         (frontier reached))
    (loop while frontier do
      (let ((current (pop frontier)))
        (dolist (other enabled)
          (when (and (not (member other reached)) (plusp (shared-edge current other)))
            (push other reached)
            (push other frontier)))))
    (= (length reached) (length enabled))))

(defun layout-gap-free-p (outputs)
  "True when the enabled OUTPUTS neither overlap nor leave a gap between them."
  (and (null (layout-overlaps outputs)) (layout-contiguous-p outputs)))

(defun snap-position (output others x y threshold)
  "Soft snapping for a drag in progress.
Return X and Y moved onto an edge of one of OTHERS wherever an edge of OUTPUT
would come within THRESHOLD of it; a coordinate with no edge that near is
returned unchanged."
  (multiple-value-bind (w h) (output-logical-size output)
    (let ((best-x nil) (best-y nil))
      (flet ((offer-x (target)
               (let ((distance (abs (- target x))))
                 (when (and (<= distance threshold)
                            (or (null best-x) (< distance (abs (- best-x x)))))
                   (setf best-x target))))
             (offer-y (target)
               (let ((distance (abs (- target y))))
                 (when (and (<= distance threshold)
                            (or (null best-y) (< distance (abs (- best-y y)))))
                   (setf best-y target)))))
        (dolist (other others)
          (multiple-value-bind (ox oy ow oh) (output-rect other)
            ;; Only a neighbour that is level with OUTPUT attracts its sides.
            (when (and (< (- oy threshold) (+ y h)) (< y (+ oy oh threshold)))
              (offer-x (+ ox ow)) (offer-x (- ox w)) (offer-x ox) (offer-x (- (+ ox ow) w)))
            (when (and (< (- ox threshold) (+ x w)) (< x (+ ox ow threshold)))
              (offer-y (+ oy oh)) (offer-y (- oy h)) (offer-y oy) (offer-y (- (+ oy oh) h))))))
      (values (or best-x x) (or best-y y)))))

(defun slide-stops (wanted low high threshold aligned others start-fn size-fn size)
  "Positions along a shared edge worth trying, all within LOW..HIGH.
ALIGNED are the positions where two corners meet. The wanted position snaps to
one of them within THRESHOLD. The edges of every other output are included so a
position can be found beside an output that is in the way."
  (let* ((clamped (max low (min high wanted)))
         (near (loop with best = nil
                     for stop in aligned
                     when (and (<= low stop high) (<= (abs (- stop clamped)) threshold)
                               (or (null best) (< (abs (- stop clamped)) (abs (- best clamped)))))
                       do (setf best stop)
                     finally (return best)))
         (stops (list (or near clamped))))
    (dolist (stop aligned)
      (when (<= low stop high) (pushnew stop stops)))
    (dolist (other others)
      (let ((start (funcall start-fn other)) (extent (funcall size-fn other)))
        (dolist (stop (list (+ start extent) (- start size)))
          (when (<= low stop high) (pushnew stop stops)))))
    stops))

(defun place-output (output others x y &optional (threshold 0))
  "Return the valid position for OUTPUT nearest to X, Y.
A valid position shares an edge with one of OTHERS and overlaps none of them,
so a layout built this way has neither gaps nor overlaps. Corners snap together
within THRESHOLD."
  (when (null others) (return-from place-output (values x y)))
  (multiple-value-bind (w h) (output-logical-size output)
    (let ((best-x nil) (best-y nil) (best-distance nil))
      (flet ((offer (cx cy)
               (when (notany (lambda (other)
                               (multiple-value-bind (ox oy ow oh) (output-rect other)
                                 (rects-overlap-p cx cy w h ox oy ow oh)))
                             others)
                 (let ((distance (+ (expt (- cx x) 2) (expt (- cy y) 2))))
                   (when (or (null best-distance) (< distance best-distance))
                     (setf best-x cx best-y cy best-distance distance)))))
             (height-of (other) (nth-value 3 (output-rect other)))
             (width-of (other) (nth-value 2 (output-rect other))))
        (dolist (other others)
          (multiple-value-bind (ox oy ow oh) (output-rect other)
            (let ((share-y (min *min-shared-edge* h oh)) (share-x (min *min-shared-edge* w ow)))
              ;; Beside OTHER: slide vertically along its left or right edge.
              (dolist (cy (slide-stops y (+ (- oy h) share-y) (- (+ oy oh) share-y) threshold
                                       (list oy (- (+ oy oh) h)) others
                                       #'output-y #'height-of h))
                (offer (+ ox ow) cy)
                (offer (- ox w) cy))
              ;; Above or below OTHER: slide horizontally.
              (dolist (cx (slide-stops x (+ (- ox w) share-x) (- (+ ox ow) share-x) threshold
                                       (list ox (- (+ ox ow) w)) others
                                       #'output-x #'width-of w))
                (offer cx (+ oy oh))
                (offer cx (- oy h)))))))
      (if best-distance
          (values best-x best-y)
          ;; Always free: flush against the right edge of the rightmost output.
          (let ((rightmost (first others)))
            (dolist (other (rest others))
              (when (> (+ (output-x other) (nth-value 2 (output-rect other)))
                       (+ (output-x rightmost) (nth-value 2 (output-rect rightmost))))
                (setf rightmost other)))
            (values (+ (output-x rightmost) (nth-value 2 (output-rect rightmost)))
                    (output-y rightmost)))))))

(defun tidy-layout (outputs &key anchor)
  "Close every gap and overlap in OUTPUTS and return OUTPUTS.
ANCHOR (default: the primary) keeps its place and the others move the least
they must. The enabled outputs then start at 0, 0 and disabled outputs are
parked in a row below them."
  (let* ((enabled (enabled-outputs outputs))
         (anchor (or (and anchor (output-enabled-p anchor) anchor)
                     (find-if #'output-primary-p enabled) (first enabled)))
         (placed (and anchor (list anchor)))
         (waiting (remove anchor enabled)))
    (loop while waiting do
      (let ((next (first waiting)) (next-gap nil))
        (dolist (candidate waiting)
          (let ((gap (loop for p in placed minimize (rect-gap candidate p))))
            (when (or (null next-gap) (< gap next-gap))
              (setf next candidate next-gap gap))))
        (multiple-value-bind (x y) (place-output next placed (output-x next) (output-y next))
          (setf (output-x next) x (output-y next) y))
        (push next placed)
        (setf waiting (remove next waiting))))
    (when enabled
      (let ((left (reduce #'min enabled :key #'output-x))
            (top (reduce #'min enabled :key #'output-y)))
        (dolist (output enabled)
          (decf (output-x output) left)
          (decf (output-y output) top)))
      (let* ((bottom (loop for output in enabled
                           maximize (+ (output-y output) (nth-value 1 (output-logical-size output)))))
             (row (+ bottom (max 160 (floor bottom 5))))
             (cursor 0))
        (dolist (output outputs)
          (unless (output-enabled-p output)
            (setf (output-x output) cursor (output-y output) row)
            (incf cursor (+ 120 (output-logical-size output)))))))
    outputs))

;;; ---------------------------------------------------------------------------
;;; displays.sexp
;;; ---------------------------------------------------------------------------

(defconstant +displays-schema-version+ 1)
(defconstant +max-config-bytes+ 1048576)

(defvar *displays-config-path* nil
  "Path of the profile file. NIL means ~/.config/generix/displays.sexp.")

(defun displays-config-path ()
  (if *displays-config-path*
      (pathname *displays-config-path*)
      (merge-pathnames ".config/generix/displays.sexp" (user-homedir-pathname))))

(defvar *config-source* nil "The file being read, for error reports.")

(define-condition display-config-error (error)
  ((path :initarg :path :initform nil :reader config-error-path)
   (reason :initarg :reason :reader config-error-reason))
  (:report (lambda (condition stream)
             (format stream "Invalid display profiles~@[ in ~A~]: ~A"
                     (config-error-path condition) (config-error-reason condition)))))

(defun config-error (control &rest arguments)
  (error 'display-config-error :path *config-source*
                               :reason (apply #'format nil control arguments)))

(defun write-display-profiles (profiles stream)
  "Write PROFILES to STREAM in the schema described at the top of this file."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-case* :downcase))
      (format stream ";;; LILAC display profiles, written by the Generix Display Arranger.~%")
      (format stream ";;; Data only: read with *read-eval* NIL and without reader macros.~%")
      (format stream ";;; A profile applies when the connected monitors match its :fingerprint-set.~%")
      (format stream "(:schema :lilac-display-profiles~% :version ~D~% :profiles~% ("
              +displays-schema-version+)
      (loop for profile in profiles
            for first = t then nil
            do (unless first (format stream "~%  "))
               (format stream "(:name ~S~%   :fingerprint-set ~S~%   :front-panel-output ~S"
                       (profile-name profile) (profile-fingerprint-set profile)
                       (profile-front-panel-output profile))
               (when (profile-extra profile)
                 (format stream "~%   ~{~S~^ ~}" (profile-extra profile)))
               (format stream "~%   :outputs~%   (")
               (loop for output in (profile-outputs profile)
                     for first-output = t then nil
                     do (unless first-output (format stream "~%    "))
                        (format stream "(:name ~S :make ~S :model ~S :serial ~S~%"
                                (output-name output) (output-make output) (output-model output)
                                (output-serial output))
                        (format stream "     :edid-fingerprint ~S~%"
                                (output-edid-fingerprint output))
                        (format stream "     :enabled ~:[nil~;t~] :primary ~:[nil~;t~] :x ~D :y ~D~%"
                                (output-enabled-p output) (output-primary-p output)
                                (output-x output) (output-y output))
                        (format stream "     :mode (:width ~D :height ~D :refresh-mhz ~D)~%"
                                (output-width output) (output-height output)
                                (output-refresh-mhz output))
                        (format stream "     :scale ~S :transform ~S"
                                (float (output-scale output) 1.0) (output-transform output))
                        (unless (eq :activity (output-window-layout output))
                          (format stream " :window-layout ~S" (output-window-layout output)))
                        (when (output-extra output)
                          (format stream "~%     ~{~S~^ ~}" (output-extra output)))
                        (format stream ")"))
               (format stream "))"))
      (format stream "))~%"))))

(defun read-display-data (stream)
  "Read the single data form in STREAM. Nothing in it can be evaluated."
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          ;; Stray symbols land here and not in CL-USER. T and NIL still resolve.
          (*package* (find-package '#:generix.displays))
          (*readtable* (copy-readtable nil))
          (end (gensym "END")))
      ;; The schema needs lists, keywords, strings and numbers only. Without
      ;; dispatch there is no #. evaluation, #S constructor or circular label.
      (dolist (char '(#\# #\' #\` #\, #\|))
        (set-macro-character char (lambda (stream char)
                                    (declare (ignore stream))
                                    (config-error "The character ~C is not allowed" char))))
      (let ((form (read stream nil end)))
        (when (eq form end) (config-error "The file is empty"))
        (unless (eq end (read stream nil end)) (config-error "Data follows the profile list"))
        form))))

(defun proper-list-p (value)
  (and (listp value) (handler-case (integerp (list-length value)) (type-error () nil))))

(defun plist-p (value)
  (and (proper-list-p value) (evenp (length value))
       (loop for (key) on value by #'cddr
             always (keywordp key))
       (let ((keys (loop for (key) on value by #'cddr collect key)))
         (= (length keys) (length (remove-duplicates keys))))))

(defun pure-data-p (value &optional (depth 0))
  (or (stringp value) (realp value) (keywordp value) (member value '(t nil))
      (and (< depth 8) (proper-list-p value)
           (every (lambda (item) (pure-data-p item (1+ depth))) value))))

(defun config-field (plist key type what &optional (default nil default-p))
  (let ((value (getf plist key '%missing)))
    (cond ((eq value '%missing)
           (if default-p default (config-error "~A has no ~(~S~)" what key)))
          ((typep value type) value)
          (t (config-error "~A has an invalid ~(~S~): ~S" what key value)))))

(defun extra-fields (plist known what)
  (loop for (key value) on plist by #'cddr
        unless (member key known)
          do (unless (pure-data-p value)
               (config-error "~A field ~(~S~) is not plain data" what key))
          and append (list key value)))

(defun parse-output (plist)
  (unless (plist-p plist) (config-error "An output is not a property list: ~S" plist))
  (let* ((name (config-field plist :name 'string "An output"))
         (what (format nil "Output ~A" name))
         (mode (config-field plist :mode '(satisfies plist-p) what))
         (transform (config-field plist :transform 'keyword what :normal)))
    (unless (member transform *transforms*)
      (config-error "~A has an unknown :transform ~(~S~)" what transform))
    (make-instance 'display-output
      :name name
      :make (config-field plist :make 'string what "")
      :model (config-field plist :model 'string what "")
      :serial (config-field plist :serial 'string what "")
      :edid-fingerprint (config-field plist :edid-fingerprint 'string what)
      :enabled-p (config-field plist :enabled '(member t nil) what t)
      :primary-p (config-field plist :primary '(member t nil) what nil)
      :x (config-field plist :x '(integer -1000000 1000000) what 0)
      :y (config-field plist :y '(integer -1000000 1000000) what 0)
      :width (config-field mode :width '(integer 1 65535) what)
      :height (config-field mode :height '(integer 1 65535) what)
      :refresh-mhz (config-field mode :refresh-mhz '(integer 1 1000000) what 60000)
      :scale (float (config-field plist :scale '(real 1/4 8) what 1.0) 1.0)
      :transform transform
      :window-layout (config-field plist :window-layout '(member :activity :bsp :tabbed :floating)
                                   what :activity)
      :extra (extra-fields plist '(:name :make :model :serial :edid-fingerprint :enabled
                                   :primary :x :y :mode :scale :transform :window-layout)
                           what))))

(defun parse-profile (plist)
  (unless (plist-p plist) (config-error "A profile is not a property list"))
  (let* ((name (config-field plist :name '(or null string) "A profile" nil))
         (what (format nil "Profile ~S" name))
         (records (config-field plist :outputs '(satisfies proper-list-p) what))
         (listed (config-field plist :fingerprint-set '(satisfies proper-list-p) what))
         (front-panel (config-field plist :front-panel-output '(or null string) what nil)))
    (unless (<= 1 (length records) 16) (config-error "~A needs between 1 and 16 outputs" what))
    (let ((outputs (mapcar #'parse-output records)))
      (unless (and (every #'stringp listed)
                   (equal (sort (copy-list listed) #'string<) (fingerprint-set outputs)))
        (config-error "~A: :fingerprint-set does not match its outputs" what))
      (unless (enabled-outputs outputs) (config-error "~A enables no output" what))
      (make-instance 'display-profile
        :name name :outputs (ensure-primary outputs)
        :front-panel-output (and (member front-panel listed :test #'equal) front-panel)
        :extra (extra-fields plist '(:name :fingerprint-set :front-panel-output :outputs)
                             what)))))

(defun parse-display-profiles (form)
  (unless (plist-p form) (config-error "The top-level form is not a property list"))
  (unless (eq (getf form :schema) :lilac-display-profiles)
    (config-error "Expected :schema :lilac-display-profiles, found ~(~S~)" (getf form :schema)))
  (unless (eql (getf form :version) +displays-schema-version+)
    (config-error "Schema version ~S is not supported (this build reads version ~D)"
                  (getf form :version) +displays-schema-version+))
  (let ((records (getf form :profiles)))
    (unless (and (proper-list-p records) (<= (length records) 64))
      (config-error ":profiles is not a list of at most 64 profiles"))
    (let ((profiles (mapcar #'parse-profile records)))
      (unless (= (length profiles)
                 (length (remove-duplicates profiles :key #'profile-fingerprint-set
                                                     :test #'equal)))
        (config-error "Two profiles describe the same set of monitors"))
      profiles)))

(defun load-display-profiles (&optional (path (displays-config-path)))
  "Return the profiles saved in PATH, or NIL when there is no such file.
Signal DISPLAY-CONFIG-ERROR when the file is not a valid version 1 profile list."
  (when (probe-file path)
    (let ((*config-source* path))
      (handler-case
          (with-open-file (in path :external-format :utf-8)
            (when (> (file-length in) +max-config-bytes+)
              (config-error "The file is larger than ~D bytes" +max-config-bytes+))
            (parse-display-profiles (read-display-data in)))
        (display-config-error (condition) (error condition))
        (error (condition) (config-error "~A" condition))))))

(defun save-display-profiles (profiles &optional (path (displays-config-path)))
  "Atomically replace PATH with PROFILES and return its absolute pathname."
  (let ((target (uiop:ensure-absolute-pathname (pathname path) *default-pathname-defaults*)))
    (ensure-directories-exist target)
    (uiop:with-temporary-file (:stream out :pathname temporary :direction :output
                               :directory (uiop:pathname-directory-pathname target)
                               :prefix ".displays-" :external-format :utf-8)
      (write-display-profiles profiles out)
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target temporary target))
    target))

;;; ---------------------------------------------------------------------------
;;; Applying a layout, with the KEEP / REVERT safety timer
;;; ---------------------------------------------------------------------------

(defvar *display-apply-log* nil
  "The requests the default adapter received, newest first, at most 32.")

(defun apply-layout-in-memory (layout reason)
  "Record the configuration for sessions using the in-memory adapter.
LAYOUT is a DISPLAY-PROFILE and REASON is :APPLY, :REVERT or :PROFILE. The
manager itself holds the resulting in-memory outputs."
  (push (list :reason reason
              :front-panel-output (profile-front-panel-output layout)
              :outputs (mapcar #'copy-display-output (profile-outputs layout)))
        *display-apply-log*)
  (let ((tail (nthcdr 31 *display-apply-log*)))
    (when tail (setf (cdr tail) nil)))
  t)

(defun apply-session-layout (layout reason)
  (let ((session generix.session:*active-session*))
    (if (or (null session) (not (typep (generix.session:session-backend session) 'generix.hal:c-hal-backend)))
        (apply-layout-in-memory layout reason)
        (let* ((outputs (profile-outputs layout))
               (backend (generix.session:session-backend session))
               (engine (generix.session:session-engine session))
               (heads (loop for o in outputs collect
                        (list :id (output-id o) :x (output-x o) :y (output-y o)
                              :width (output-width o) :height (output-height o)
                              :refresh-mhz (output-refresh-mhz o) :scale (output-scale o)
                              :transform (position (output-transform o) *transforms*)
                              :enabled (output-enabled-p o)))))
          (unless (generix.hal:backend-apply-output-config backend heads)
            (error "The compositor rejected the output configuration."))
          ;; The HAL publishes logical geometry events. Primary and panel
          ;; selection are compositor policy, applied only after backend success.
          (let* ((primary (find-if #'output-primary-p outputs))
                 (id (output-id primary)))
            (multiple-value-bind (w h) (output-logical-size primary)
              (setf (generix.tier1:engine-output-id engine) id
                    (generix.tier1:engine-output-width engine) w
                    (generix.tier1:engine-output-height engine) h))
            (setf (generix.tier1:engine-panel-output-id engine)
                  (if (profile-front-panel-output layout) (output-id (profile-front-panel-display layout)) 0))
            (dolist (o outputs)
              (generix.tier1:engine-set-output-layout-mode engine (output-id o) (output-window-layout o)))
            (generix.session::%resize-top-bar session (generix.tier1:engine-output-width engine))
            (generix.session::%sync-front-panel session :force t)
            (generix.tier1:engine-reconfigure-surfaces engine)
            t)))))

(defvar *display-apply-fn* 'apply-session-layout
  "Function of a complete display profile and reason. Signal an error on rejection.")

(defun monotonic-ms ()
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defvar *display-clock-fn* 'monotonic-ms
  "Function of no arguments returning monotonic milliseconds.")

(defvar *display-confirm-timeout-ms* 10000
  "How long an applied layout waits for KEEP before it is reverted.")

(define-condition display-apply-error (error)
  ((cause :initarg :cause :reader apply-error-cause))
  (:report (lambda (condition stream)
             (format stream "The display layout was not applied: ~A"
                     (apply-error-cause condition)))))

(defclass display-manager ()
  ((backend :initform nil :accessor manager-backend)
   (generation :initform -1 :accessor manager-generation)
   (layout :initform nil :accessor manager-layout)
   (profiles :initform nil :accessor manager-profiles)
   (profiles-loaded-p :initform nil :accessor manager-profiles-loaded-p)
   (config-problem :initform nil :accessor manager-config-problem)
   (active-profile :initform nil :accessor manager-active-profile)
   (state :initform :idle :accessor manager-state)
   (snapshot :initform nil :accessor manager-snapshot)
   (deadline-ms :initform 0 :accessor manager-deadline-ms)
   (last-event :initform nil :accessor manager-last-event))
  (:documentation "The applied layout, the saved profiles and the confirmation state.
STATE is :IDLE or :PENDING-CONFIRM. While pending, SNAPSHOT is the last
confirmed layout and DEADLINE-MS the monotonic time it is restored at."))

(defvar *display-manager* (make-instance 'display-manager))
(defvar *arranger-windows* nil "Open Display Arranger apps.")
(defgeneric arranger-handle-event (app event))
(defgeneric arranger-show-countdown (app remaining-ms))

(defun announce (manager event)
  (setf (manager-last-event manager) event)
  (dolist (app *arranger-windows*)
    (when (eq manager (slot-value app 'manager)) (arranger-handle-event app event)))
  event)

(defun ensure-profiles-loaded (manager)
  "Read displays.sexp once. An unreadable file leaves no profiles and a reported problem."
  (unless (manager-profiles-loaded-p manager)
    (setf (manager-profiles-loaded-p manager) t)
    (handler-case
        (setf (manager-profiles manager) (load-display-profiles)
              (manager-config-problem manager) nil)
      (display-config-error (condition)
        (setf (manager-profiles manager) nil
              (manager-config-problem manager) (princ-to-string condition)))))
  (manager-profiles manager))

(defun profile-layout-for (profile outputs)
  "Return a layout that applies the saved PROFILE to the connected OUTPUTS."
  (let ((saved (copy-list (profile-outputs profile))) (substituted nil))
    (flet ((claim (output)
             (let ((match (or (find-if (lambda (s)
                                         (and (equal (output-edid-fingerprint s)
                                                     (output-edid-fingerprint output))
                                              (equal (output-name s) (output-name output))))
                                       saved)
                              (find (output-edid-fingerprint output) saved
                                    :key #'output-edid-fingerprint :test #'equal))))
               (setf saved (remove match saved))
               match)))
      (let ((live (loop for output in outputs
                        for copy = (copy-display-output output)
                        for match = (claim output)
                        do (when match
                             (setf (output-x copy) (output-x match) (output-y copy) (output-y match)
                                   (output-scale copy) (output-scale match)
                                   (output-transform copy) (output-transform match)
                                   (output-window-layout copy) (output-window-layout match)
                                   (output-enabled-p copy) (output-enabled-p match)
                                   (output-primary-p copy) (output-primary-p match)
                                   (output-extra copy) (copy-tree (output-extra match)))
                             ;; A saved mode the monitor no longer offers is not forced on it.
                             (if (or (null (output-available-modes copy))
                                     (find-if (lambda (mode)
                                                (and (= (mode-width mode) (output-width match))
                                                     (= (mode-height mode) (output-height match))
                                                     (= (mode-refresh-mhz mode)
                                                        (output-refresh-mhz match))))
                                              (output-available-modes copy)))
                                 (setf (output-width copy) (output-width match)
                                       (output-height copy) (output-height match)
                                       (output-refresh-mhz copy) (output-refresh-mhz match))
                                 (setf substituted t)))
                        collect copy)))
        (when substituted (tidy-layout live))
        (make-display-profile live :name (profile-name profile)
                                   :front-panel-output (profile-front-panel-output profile)
                                   :extra (profile-extra profile))))))

(defun update-connected-displays (outputs &key (manager *display-manager*))
  "Adopt OUTPUTS as the connected monitors and return the profile that matched.
A saved profile for exactly this set is applied at once, without a
confirmation: it was kept before. An unknown set is adopted as reported."
  (ensure-profiles-loaded manager)
  ;; The layout a pending confirmation would restore belongs to the old set.
  (setf (manager-state manager) :idle (manager-snapshot manager) nil)
  (let ((profile (find-matching-profile outputs (manager-profiles manager))))
    (setf (manager-layout manager) (make-display-profile outputs)
          (manager-active-profile manager) nil)
    (when profile
      (handler-case
          (let ((layout (profile-layout-for profile outputs)))
            (funcall *display-apply-fn* layout :profile)
            (setf (manager-layout manager) layout))
        (error (condition)
          ;; Keep the reported layout and permit manual recovery.
          (announce manager :connected)
          (announce manager :failed)
          (format *error-output* "~&Display profile rejected: ~A~%" condition)
          (return-from update-connected-displays nil))))
    (setf (manager-active-profile manager) profile)
    (announce manager :connected)
    profile))

(defun probe-session-outputs ()
  (let ((session generix.session:*active-session*))
    (when session
      (let ((engine (generix.session:session-engine session)))
        (unless (typep (generix.session:session-backend session) 'generix.hal:c-hal-backend)
          ;; Software framebuffer sessions have no physical connector metadata.
          (return-from probe-session-outputs
            (loop for e in (generix.tier1:engine-list-outputs engine) for i from 1
                  for w = (generix.tier1:output-entry-width e) for h = (generix.tier1:output-entry-height e)
                  collect (make-instance 'display-output :name (format nil "OUTPUT-~D" i)
                            :id (generix.tier1:output-entry-id e)
                            :window-layout (or (generix.tier1:engine-output-layout-override
                                                engine (generix.tier1:output-entry-id e)) :activity)
                            :x (generix.tier1:output-entry-x e) :y (generix.tier1:output-entry-y e)
                            :primary-p (= (generix.tier1:output-entry-id e) (generix.tier1:engine-output-id engine))
                            :available-modes (list (make-display-mode w h 60000 t))))))
        (loop for head in (generix.hal:backend-probe-outputs (generix.session:session-backend session))
              collect (destructuring-bind (&key id name make model serial x y width height refresh-mhz
                                                 scale transform enabled modes) head
                        (make-instance 'display-output :id id :name name :make make :model model :serial serial
                          ;; Without a unit serial, two identical heads still need distinct rocker targets.
                          :edid-fingerprint (if (plusp (length serial))
                                                (compute-edid-fingerprint :make make :model model :serial serial)
                                                (compute-edid-fingerprint :name name))
                          :x x :y y :width width :height height :refresh-mhz refresh-mhz
                          :scale scale :transform (nth transform *transforms*) :enabled-p enabled
                          :window-layout (or (generix.tier1:engine-output-layout-override engine id) :activity)
                          :primary-p (= id (generix.tier1:engine-output-id engine))
                          :available-modes (loop for mode in modes collect (apply #'make-display-mode mode)))))))))

(defvar *display-probe-fn* 'probe-session-outputs
  "Function of no arguments returning the connected outputs, or NIL when unknown.")

(declaim (ftype function sync-arranger-window-layout))

(defun sync-live-window-layouts (manager layout)
  ;; A shortcut can change a pinned layout in between display polls, including
  ;; during a confirmation. Snapshot exactly what is on screen for Keep/Revert.
  (let ((engine (manager-backend manager)))
    (when (and engine layout (eq *display-apply-fn* 'apply-session-layout)
               (eq *display-probe-fn* 'probe-session-outputs))
      (dolist (output (profile-outputs layout))
        (let* ((id (output-id output))
               (mode (and id (or (generix.tier1:engine-output-layout-override engine id) :activity)))
               (old (output-window-layout output)))
          (when (and mode (not (eq old mode)))
            (setf (output-window-layout output) mode)
            (when (eq layout (manager-layout manager))
              (sync-arranger-window-layout manager id old mode)))))))
  layout)

(defun refresh-displays (&key (manager *display-manager*) force)
  "Probe the connected outputs and re-match profiles when the set changed."
  (when (and (eq *display-probe-fn* 'probe-session-outputs) generix.session:*active-session*)
    (let ((eng (generix.session:session-engine generix.session:*active-session*)))
      (unless (eq eng (manager-backend manager)) (setf force t))
      (setf (manager-backend manager) eng
            (manager-generation manager) (generix.tier1::engine-output-generation eng))
      (unless force (sync-live-window-layouts manager (manager-layout manager)))))
  (let ((probed (funcall *display-probe-fn*)))
    (cond ((and probed
               (or force (null (manager-layout manager))
                   ;; A disconnect and reconnect between two polls can leave
                   ;; the same EDIDs with entirely new HAL handles.
                   (set-difference (mapcar #'output-id probed)
                                   (mapcar #'output-id (profile-outputs (manager-layout manager))))
                   (not (equal (fingerprint-set probed)
                               (profile-fingerprint-set (manager-layout manager))))))
      (update-connected-displays probed :manager manager))
          ((and probed (eq :idle (manager-state manager))
                (or (not (layout= probed (profile-outputs (manager-layout manager))))
                    (not (equal (mapcar #'output-id probed)
                                (mapcar #'output-id (profile-outputs (manager-layout manager)))))))
           (setf (manager-layout manager)
                 (make-display-profile probed :front-panel-output (profile-front-panel-output (manager-layout manager))))
           (announce manager :connected))))
  (manager-layout manager))

(defun apply-display-layout (outputs &key front-panel-output (manager *display-manager*)
                                          (now-ms (funcall *display-clock-fn*)))
  "Apply OUTPUTS and start the confirmation countdown. Return :PENDING-CONFIRM.
The layout in force before is remembered and comes back unless
KEEP-DISPLAY-CHANGES is called within *DISPLAY-CONFIRM-TIMEOUT-MS*. Applying
again while a confirmation is pending keeps the original remembered layout."
  (unless (enabled-outputs outputs) (error "A display layout needs one enabled output."))
  (let* ((layout (make-display-profile
                  outputs :front-panel-output front-panel-output
                          :name (and (manager-layout manager)
                                     (profile-name (manager-layout manager)))))
         (previous (if (eq (manager-state manager) :pending-confirm)
                       (manager-snapshot manager)
                       (and (manager-layout manager)
                            (sync-live-window-layouts manager (copy-display-profile (manager-layout manager)))))))
    (handler-case (funcall *display-apply-fn* layout :apply)
      (error (condition)
        ;; The backend may have changed some outputs before it failed.
        (setf (manager-state manager) :idle (manager-snapshot manager) nil)
        (when previous
          (setf (manager-layout manager) previous)
          (ignore-errors (funcall *display-apply-fn* previous :revert)))
        (announce manager :failed)
        (error 'display-apply-error :cause condition)))
    (setf (manager-layout manager) layout
          (manager-snapshot manager) previous
          (manager-deadline-ms manager) (+ now-ms *display-confirm-timeout-ms*)
          (manager-state manager) :pending-confirm)
    (announce manager :applied)
    :pending-confirm))

(defun display-drafts-path ()
  ;; Never let an older desktop mistake a saved preview for a kept profile.
  (let ((path (displays-config-path)))
    (make-pathname :name (concatenate 'string (pathname-name path) "-drafts") :defaults path)))

(defun store-display-draft (layout)
  (let* ((path (display-drafts-path))
         (drafts (load-display-profiles path))
         (old (find-matching-profile (profile-outputs layout) drafts)))
    (save-display-profiles (cons layout (remove old drafts)) path)
    layout))

(defun forget-display-draft (layout)
  (let* ((path (display-drafts-path))
         (drafts (load-display-profiles path))
         (old (find-matching-profile (profile-outputs layout) drafts)))
    (when old (save-display-profiles (remove old drafts) path))))

(defun save-layout-as-profile (layout &key (manager *display-manager*))
  "Save LAYOUT as the profile for its set of monitors and return that profile.
An existing profile for the set keeps its name and unknown fields."
  (ensure-profiles-loaded manager)
  (let* ((existing (find (profile-fingerprint-set layout) (manager-profiles manager)
                         :key #'profile-fingerprint-set :test #'equal))
         (profile (make-display-profile
                   (profile-outputs layout)
                   :name (if existing (profile-name existing) (profile-name layout))
                   :front-panel-output (profile-front-panel-output layout)
                   :extra (if existing (profile-extra existing) (profile-extra layout))))
         (path (displays-config-path)))
    (setf (manager-profiles manager)
          (if existing
              (substitute profile existing (manager-profiles manager))
              (append (manager-profiles manager) (list profile))))
    ;; A file that could not be read is set aside, never silently replaced.
    (when (and (manager-config-problem manager) (probe-file path))
      (uiop:rename-file-overwriting-target
       path (make-pathname :type "invalid" :defaults path))
      (setf (manager-config-problem manager) nil))
    (save-display-profiles (manager-profiles manager) path)
    (setf (manager-active-profile manager) profile)
    profile))

(defun keep-display-changes (&key (manager *display-manager*))
  "Confirm the pending layout and save it to displays.sexp. Return the profile.
The layout stays in force even when the file cannot be written; that error is
signalled after the confirmation has ended."
  (when (eq (manager-state manager) :pending-confirm)
    (setf (manager-state manager) :idle (manager-snapshot manager) nil)
    (unwind-protect
         (prog1 (save-layout-as-profile (sync-live-window-layouts manager (manager-layout manager))
                                        :manager manager)
           (handler-case (forget-display-draft (manager-layout manager))
             (error (e) (format *error-output* "~&Display draft cleanup failed: ~A~%" e))))
      (announce manager :kept))))

(defun revert-display-changes (&key (manager *display-manager*) (reason :reverted))
  "Restore the layout that was in force before the pending apply."
  (when (eq (manager-state manager) :pending-confirm)
    (let ((previous (manager-snapshot manager)))
      ;; Leave the pending state first: a failing backend must not be retried
      ;; on every frame by the countdown.
      (setf (manager-state manager) :idle (manager-snapshot manager) nil)
      (handler-case
          (when previous
            (funcall *display-apply-fn* previous :revert)
            (setf (manager-layout manager) previous))
        (error (condition)
          (announce manager :failed)
          (error 'display-apply-error :cause condition)))
      (announce manager reason))))

(defun tick-display-confirm (now-ms &key (manager *display-manager*))
  "Advance the confirmation countdown to NOW-MS.
Return NIL when nothing is pending, the milliseconds left while waiting, or
:EXPIRED when the time ran out and the previous layout was restored."
  (when (eq (manager-state manager) :pending-confirm)
    (let ((remaining (- (manager-deadline-ms manager) now-ms)))
      (cond ((plusp remaining)
             (dolist (app *arranger-windows*)
               (when (eq manager (slot-value app 'manager))
                 (arranger-show-countdown app remaining)))
             remaining)
            (t (revert-display-changes :manager manager :reason :expired))))))

(defun poll-displays (&optional front-panel ticks)
  (declare (ignore front-panel ticks))
  (let ((s generix.session:*active-session*) (manager *display-manager*))
    (when (and s (eq *display-probe-fn* 'probe-session-outputs))
      (let* ((eng (generix.session:session-engine s))
             (generation (generix.tier1::engine-output-generation eng))
             (changed-session (not (eq eng (manager-backend manager)))))
        (if (or changed-session (/= generation (manager-generation manager)))
            (refresh-displays :manager manager :force changed-session)
            (sync-live-window-layouts manager (manager-layout manager))))))
  (when (eq (manager-state *display-manager*) :pending-confirm)
    (handler-case (tick-display-confirm (funcall *display-clock-fn*))
      (display-apply-error (e) (format *error-output* "~&Display rollback failed: ~A~%" e)))))

;; Older sessions only expose the panel pollers. Prefer the independent
;; session tick so rollback also runs with the panel hidden.
(let ((register (find-symbol "REGISTER-SESSION-POLLER" :generix.session)))
  (if (and register (fboundp register))
      (progn
        (setf quota::*panel-pollers* (remove 'poll-displays quota::*panel-pollers*))
        (funcall register :displays 'poll-displays))
      (pushnew 'poll-displays quota::*panel-pollers*)))

;;; ---------------------------------------------------------------------------
;;; Display Arranger
;;; ---------------------------------------------------------------------------

(defparameter *arranger-scales* '(1.0 1.25 1.5 2.0))
(defparameter *arranger-transforms*
  '((:normal . "Normal") (:rotate-90 . "90") (:rotate-180 . "180") (:rotate-270 . "270")))
(defparameter *snap-threshold-px* 12 "Snap distance in canvas pixels.")

(defclass display-arranger-app (ui-window-app)
  ((manager :initarg :manager :initform *display-manager* :reader arranger-manager)
   ;; The draft is edited freely; nothing reaches the manager before APPLY.
   (draft :initform nil :accessor arranger-draft)
   (front-panel :initform nil :accessor arranger-front-panel)
   (selected :initform nil :accessor arranger-selected)
   (message :initform nil :accessor arranger-message)
   (shown-seconds :initform nil :accessor arranger-shown-seconds))
  (:default-initargs :title "Display Arranger"))

(defun arranger-widget (app id)
  "Return the widget of APP whose ID is ID."
  (ui-find-node (ui-app-root app) id))

(defun arranger-dirty-p (app)
  "True when the draft differs from the layout in force."
  (let ((layout (manager-layout (arranger-manager app))))
    (and layout
         (not (and (layout= (arranger-draft app) (profile-outputs layout))
                   (equal (arranger-front-panel app) (profile-front-panel-output layout)))))))

(defclass inspector-panel (ui-vstack) ())
(defmethod ui-measure ((node inspector-panel) w h)
  (values 300 (nth-value 1 (call-next-method))))

(defclass confirm-banner (ui-hstack)
  ((remaining-ms :initform 0 :accessor banner-remaining-ms))
  (:default-initargs :padding 8 :gap 8 :visible-p nil))
(defclass banner-text (ui-node) ())
(defmethod ui-measure ((node banner-text) w h)
  (declare (ignore w h))
  (values 160 (+ 4 (ui-control-height))))
(defmethod ui-render ((node banner-text) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root))
        (w (ui-w node)) (h (ui-h node)))
    (with-widget-clip (canvas x y w h)
      (canvas-draw-text canvas (ui-label-text node) (+ x 4)
                        (+ y (max 1 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2)))
                        (auto-contrast-fg (theme-warn-bg theme)) :font :ui))))
(defmethod ui-render ((node confirm-banner) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root)) (w (ui-w node)) (h (ui-h node))
        (r (theme-chrome-ramp theme)))
    (paint-bevel canvas x y w h (theme-warn-bg theme) (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1)
    (canvas-stroke-rect canvas x y w h 2 (theme-warn-fg theme))
    ;; The bar drains with the countdown.
    (canvas-fill-rect canvas (+ x 2) (+ y h -6)
                      (floor (* (- w 4) (max 0 (banner-remaining-ms node)))
                             (max 1 *display-confirm-timeout-ms*))
                      4 (theme-err-fg theme))
    (call-next-method)))

(defclass ui-display-canvas (ui-node)
  ((app :initarg :app :reader canvas-app)
   ;; Node-local pixel = VIEW-X + VIEW-SCALE * layout pixel. Frozen during a drag.
   (view-scale :initform 1/10 :accessor view-scale)
   (view-x :initform 0 :accessor view-x)
   (view-y :initform 0 :accessor view-y)
   (drag :initform nil :accessor canvas-drag)
   (moved-p :initform nil :accessor drag-moved-p)
   (press-x :initform 0 :accessor press-x) (press-y :initform 0 :accessor press-y)
   (grab-x :initform 0 :accessor grab-x) (grab-y :initform 0 :accessor grab-y)
   (origin-x :initform 0 :accessor drag-origin-x) (origin-y :initform 0 :accessor drag-origin-y)
   (ghost-x :initform 0 :accessor ghost-x) (ghost-y :initform 0 :accessor ghost-y)
   (hover :initform nil :accessor canvas-hover))
  (:default-initargs :focusable-p t :min-w 260 :min-h 200)
  (:documentation "Scaled monitor rectangles that are selected by a click and arranged by dragging."))

(defun fit-canvas-view (canvas)
  "Scale and centre the draft in CANVAS, leaving room to drag round its edges."
  (let ((draft (arranger-draft (canvas-app canvas))))
    (when (and draft (plusp (ui-w canvas)) (plusp (ui-h canvas)))
      (let (left top right bottom)
        (dolist (output draft)
          (multiple-value-bind (x y w h) (output-rect output)
            (setf left (if left (min left x) x) top (if top (min top y) y)
                  right (if right (max right (+ x w)) (+ x w))
                  bottom (if bottom (max bottom (+ y h)) (+ y h)))))
        (let* ((width (max 1 (- right left))) (height (max 1 (- bottom top)))
               (scale (min 1/4 (* 3/4 (min (/ (max 16 (- (ui-w canvas) 48)) width)
                                           (/ (max 16 (- (ui-h canvas) 48)) height))))))
          (setf (view-scale canvas) scale
                (view-x canvas) (- (floor (- (ui-w canvas) (* scale width)) 2)
                                   (round (* scale left)))
                (view-y canvas) (- (floor (- (ui-h canvas) (* scale height)) 2)
                                   (round (* scale top)))))))))

(defun canvas-box (canvas x y w h)
  "Node-local left, top, right and bottom of a layout rectangle.
Both sides of a shared edge round to the same pixel, so touching monitors are
drawn touching."
  (let ((scale (view-scale canvas)))
    (values (+ (view-x canvas) (round (* scale x))) (+ (view-y canvas) (round (* scale y)))
            (+ (view-x canvas) (round (* scale (+ x w))))
            (+ (view-y canvas) (round (* scale (+ y h)))))))

(defun canvas-output-box (canvas output)
  (multiple-value-bind (x y w h) (output-rect output) (canvas-box canvas x y w h)))

(defun canvas-layout-point (canvas local-x local-y)
  (values (round (- local-x (view-x canvas)) (view-scale canvas))
          (round (- local-y (view-y canvas)) (view-scale canvas))))

(defun canvas-output-at (canvas local-x local-y)
  "The output drawn at the node-local point. The selected output is on top."
  (let* ((app (canvas-app canvas)) (selected (arranger-selected app)))
    (flet ((hit-p (output)
             (multiple-value-bind (left top right bottom) (canvas-output-box canvas output)
               (and (<= left local-x) (< local-x right) (<= top local-y) (< local-y bottom)))))
      (or (and selected (hit-p selected) selected)
          (find-if #'hit-p (arranger-draft app) :from-end t)))))

(defmethod ui-layout :after ((canvas ui-display-canvas) x y w h)
  (declare (ignore x y w h))
  (unless (canvas-drag canvas) (fit-canvas-view canvas)))

(defun front-panel-host (app)
  "The draft output that will carry the Front Panel."
  (let ((chosen (find (arranger-front-panel app) (arranger-draft app)
                      :key #'output-edid-fingerprint :test #'equal)))
    (if (and chosen (output-enabled-p chosen))
        chosen
        (find-if #'output-primary-p (arranger-draft app)))))

(defun output-detail-lines (app output)
  "Extra canvas lines for window layout, scale, transform and the Front Panel."
  (let ((rotation (cdr (assoc (output-transform output) *arranger-transforms*))))
    (append
     (unless (eq :activity (output-window-layout output))
       (list (string (output-window-layout output))))
     (unless (= 1.0 (output-scale output))
       (list (format nil "Scale ~Ax" (output-scale output))))
     (unless (eq :normal (output-transform output))
       (list (if rotation
                 (format nil "Rotated ~A" rotation)
                 (string-capitalize (substitute #\Space #\- (string (output-transform output)))))))
     (when (eq output (front-panel-host app)) (list "Front Panel")))))

(defun paint-output (canvas-node canvas theme root output)
  (let* ((app (canvas-app canvas-node))
         (selected-p (eq output (arranger-selected app)))
         (enabled-p (output-enabled-p output))
         (ramp (if selected-p (theme-active-ramp theme) (theme-chrome-ramp theme)))
         (surface (if selected-p :active :chrome))
         (ink (if enabled-p
                  (bevel-ramp-fg ramp)
                  (theme-semantic-fg theme :muted :surface :well))))
    (multiple-value-bind (left top right bottom) (canvas-output-box canvas-node output)
      (let ((x (+ (ui-draw-x canvas-node root) left)) (y (+ (ui-draw-y canvas-node root) top))
            (w (- right left)) (h (- bottom top)))
        (cond (enabled-p
               (paint-bevel canvas x y w h (bevel-ramp-base ramp)
                            (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)))
              (t (canvas-fill-rect canvas x y w h (theme-well-dim-bg theme))
                 (canvas-stroke-rect canvas x y w h (if selected-p 2 1)
                                     (theme-semantic-fg theme :muted :surface :well))))
        (when (eq output (canvas-hover canvas-node))
          (canvas-stroke-rect canvas x y w h 1 ink))
        (when (and enabled-p (> w 18) (> h 18))
          (let ((led-col (theme-semantic-fg theme (if (output-primary-p output) :ok :accent)
                                            :surface surface)))
            (canvas-fill-disc canvas (+ x 9) (+ y 9) 3 led-col)))
        (when (eq output (front-panel-host app))
          ;; A miniature Front Panel along the bottom edge.
          (let ((px (+ x (floor w 5)))
                (pw (- w (* 2 (floor w 5)))))
            (paint-bevel canvas px (+ y h -10) pw 6
                         (bevel-ramp-sel ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                         :bevel 1)
            (when (> pw 6)
              (canvas-draw-line canvas (+ px 2) (+ y h -11) (+ px pw -3) (+ y h -11)
                                (theme-hairline theme)))))
        (with-widget-clip (canvas (+ x 3) (+ y 3) (max 0 (- w 6)) (max 0 (- h 6)))
          (let* ((full (output-label output))
                 (lines (append
                         (if (<= (measure-text full :font :ui) (- w 14))
                             (list full)
                             (list* (output-name output)
                                    (format-mode (output-width output) (output-height output)
                                                 (output-refresh-mhz output))
                                    (append (and (output-primary-p output) (list "[PRIMARY]"))
                                            (and (not enabled-p) (list "[OFF]")))))
                         (output-detail-lines app output)))
                 (line-y (+ y (max 4 (floor (- h (* 18 (length lines))) 2)))))
            (dolist (line lines)
              (canvas-draw-text canvas line
                                (+ x (max 6 (floor (- w (measure-text line :font :ui)) 2)))
                                line-y ink :font :ui)
              (incf line-y 18))))))))

(defmethod ui-render ((node ui-display-canvas) canvas theme root)
  (let* ((app (canvas-app node)) (selected (arranger-selected app))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (r (theme-chrome-ramp theme)))
    (paint-bevel canvas x y (ui-w node) (ui-h node) (theme-well-base theme)
                 (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p t)
    (cond ((null (arranger-draft app))
           (canvas-draw-text canvas "No displays reported" (+ x 12) (+ y 12)
                             (theme-semantic-fg theme :muted :surface :well) :font :ui))
          (t (dolist (output (arranger-draft app))
               (unless (eq output selected) (paint-output node canvas theme root output)))
             (when selected (paint-output node canvas theme root selected))))
    (let ((dragged (canvas-drag node)))
      (when (and dragged (drag-moved-p node))
        ;; Where the monitor lands when it is released now.
        (multiple-value-bind (w h) (output-logical-size dragged)
          (multiple-value-bind (left top right bottom)
              (canvas-box node (ghost-x node) (ghost-y node) w h)
            (canvas-stroke-rect canvas (+ x left) (+ y top) (- right left) (- bottom top) 2
                                (theme-semantic-fg theme :ok :surface :well))))))))

(defmethod ui-pointer-action ((node ui-display-canvas) (button (eql 272)))
  (values :drag "Select, or drag to arrange"))

(declaim (ftype function arranger-select draft-changed sync-arranger))

(defun drag-neighbours (canvas)
  (remove (canvas-drag canvas) (enabled-outputs (arranger-draft (canvas-app canvas)))))

(defun drag-to (canvas local-x local-y)
  (let ((output (canvas-drag canvas))
        (threshold (ceiling *snap-threshold-px* (view-scale canvas))))
    (when (or (drag-moved-p canvas)
              (> (+ (abs (- local-x (press-x canvas))) (abs (- local-y (press-y canvas)))) 3))
      (setf (drag-moved-p canvas) t)
      (multiple-value-bind (px py) (canvas-layout-point canvas local-x local-y)
        (multiple-value-bind (x y)
            (snap-position output (drag-neighbours canvas) (- px (grab-x canvas))
                           (- py (grab-y canvas)) threshold)
          (setf (output-x output) x (output-y output) y)
          (multiple-value-bind (gx gy)
              (place-output output (drag-neighbours canvas) x y threshold)
            (setf (ghost-x canvas) gx (ghost-y canvas) gy))))
      (ui-invalidate canvas))))

(defun finish-drag (canvas)
  (let ((output (canvas-drag canvas)) (moved (drag-moved-p canvas)))
    (setf (canvas-drag canvas) nil (drag-moved-p canvas) nil)
    (when moved
      (setf (output-x output) (ghost-x canvas) (output-y output) (ghost-y canvas))
      (tidy-layout (arranger-draft (canvas-app canvas)) :anchor output)
      (draft-changed (canvas-app canvas)))))

(defun cancel-drag (canvas)
  (let ((output (canvas-drag canvas)))
    (setf (output-x output) (drag-origin-x canvas) (output-y output) (drag-origin-y canvas)
          (canvas-drag canvas) nil (drag-moved-p canvas) nil)
    (ui-invalidate canvas)))

(defmethod ui-handle-pointer ((canvas ui-display-canvas) phase x y button mods)
  (declare (ignore mods))
  (let* ((local-x (- x (ui-x canvas))) (local-y (- y (ui-y canvas)))
         (app (canvas-app canvas)))
    (case phase
      (:press
       (let ((output (canvas-output-at canvas local-x local-y)))
         (cond ((/= button 272)
                ;; Inspect and splice act on the monitor under the pointer.
                (when output (setf (ui-object canvas) output))
                nil)
               ((null output) t)
               (t (arranger-select app output)
                  (cond ((output-enabled-p output)
                         (multiple-value-bind (px py)
                             (canvas-layout-point canvas local-x local-y)
                           (setf (canvas-drag canvas) output (drag-moved-p canvas) nil
                                 (press-x canvas) local-x (press-y canvas) local-y
                                 (grab-x canvas) (- px (output-x output))
                                 (grab-y canvas) (- py (output-y output))
                                 (drag-origin-x canvas) (output-x output)
                                 (drag-origin-y canvas) (output-y output)
                                 (ghost-x canvas) (output-x output)
                                 (ghost-y canvas) (output-y output)))
                         (values t canvas))
                        (t t))))))
      (:motion
       (cond ((canvas-drag canvas) (drag-to canvas local-x local-y) t)
             (t (let ((output (canvas-output-at canvas local-x local-y)))
                  (unless (eq output (canvas-hover canvas))
                    (setf (canvas-hover canvas) output
                          (ui-object canvas) (or output (manager-layout (arranger-manager app)))))
                  nil))))
      (:release (when (canvas-drag canvas) (finish-drag canvas) t))
      (:cancel (when (canvas-drag canvas) (cancel-drag canvas) t)))))

(defmethod ui-handle-key ((canvas ui-display-canvas) kc ks mods state)
  (declare (ignore kc))
  (let* ((app (canvas-app canvas)) (draft (arranger-draft app)))
    (when (and (= state 1) (zerop mods) (member ks '(#xff51 #xff53)) draft
               (not (canvas-drag canvas)))
      (arranger-select app (nth (mod (+ (or (position (arranger-selected app) draft) 0)
                                        (if (= ks #xff51) -1 1))
                                     (length draft))
                                draft))
      t)))

;;; Edits to the draft

(defun sync-arranger-window-layout (manager id old mode)
  ;; A shortcut updates the running layout. Bring along an untouched control
  ;; without throwing away an open draft or cancelling an in-progress drag.
  (dolist (app *arranger-windows*)
    (when (eq manager (arranger-manager app))
      (let ((draft (find id (arranger-draft app) :key #'output-id)))
        (when (and draft (eq old (output-window-layout draft)))
          (setf (output-window-layout draft) mode))
        (sync-arranger app)))))

(defun reset-draft (app &key restore)
  (let* ((live (manager-layout (arranger-manager app)))
         (saved (when (and restore live)
                  (handler-case
                      (find-matching-profile (profile-outputs live) (load-display-profiles (display-drafts-path)))
                    (error (e) (format *error-output* "~&Cannot load display drafts: ~A~%" e) nil))))
         (layout (if saved (profile-layout-for saved (profile-outputs live)) live))
         (name (and (arranger-selected app) (output-name (arranger-selected app))))
         (draft (and layout (mapcar #'copy-display-output (profile-outputs layout)))))
    (setf (arranger-draft app) draft
          (arranger-front-panel app) (and layout (profile-front-panel-output layout))
          (arranger-selected app) (or (find name draft :key #'output-name :test #'equal)
                                      (find-if #'output-primary-p draft) (first draft)))
    (let ((canvas (arranger-widget app :canvas)))
      (setf (canvas-drag canvas) nil (canvas-hover canvas) nil)
      (fit-canvas-view canvas))))

(defun draft-changed (app)
  (setf (arranger-message app) nil)
  (fit-canvas-view (arranger-widget app :canvas))
  (sync-arranger app))

(defun arranger-select (app output)
  "Select OUTPUT, a draft output or the name of one."
  (let ((output (if (stringp output)
                    (find output (arranger-draft app) :key #'output-name :test #'equal)
                    output)))
    (when (and output (not (eq output (arranger-selected app))))
      (setf (arranger-selected app) output)
      (sync-arranger app))
    output))

(defun follow-resized-edges (outputs output x y w h)
  "OUTPUT used to occupy X, Y, W, H. Move the monitors beside its right and
bottom edges, and those beside them in turn, by the change in its size."
  (multiple-value-bind (new-w new-h) (output-logical-size output)
    (let ((moved (list output)))
      (labels ((follow (x y w h dx dy)
                 (dolist (other outputs)
                   (unless (member other moved)
                     (multiple-value-bind (ox oy ow oh) (output-rect other)
                       (let ((beside (and (/= dx 0) (>= ox (+ x w))
                                          (< oy (+ y h)) (< y (+ oy oh))))
                             (below (and (/= dy 0) (>= oy (+ y h))
                                         (< ox (+ x w)) (< x (+ ox ow)))))
                         (when (or beside below)
                           (push other moved)
                           (when beside (incf (output-x other) dx))
                           (when below (incf (output-y other) dy))
                           (follow ox oy ow oh (if beside dx 0) (if below dy 0)))))))))
        (follow x y w h (- new-w w) (- new-h h))))))

(defun edit-selected (app function &key (tidy t))
  "Call FUNCTION on the selected output, then restore a gap-free layout.
When the edit changes the output's size, its neighbours keep the side they
were on."
  (let ((output (arranger-selected app)) (draft (arranger-draft app)))
    (when output
      (multiple-value-bind (x y w h) (output-rect output)
        (funcall function output)
        (follow-resized-edges (enabled-outputs draft) output x y w h))
      (ensure-primary draft)
      (when tidy (tidy-layout draft :anchor output))
      (draft-changed app)
      output)))

(defun output-resolutions (output)
  (remove-duplicates (loop for mode in (output-available-modes output)
                           collect (cons (mode-width mode) (mode-height mode)))
                     :test #'equal :from-end t))

(defun modes-at (output width height)
  "The modes of OUTPUT at one resolution, fastest first."
  (sort (remove-if-not (lambda (mode)
                         (and (= width (mode-width mode)) (= height (mode-height mode))))
                       (output-available-modes output))
        #'> :key #'mode-refresh-mhz))

(defun set-output-mode (output mode)
  (setf (output-width output) (mode-width mode) (output-height output) (mode-height mode)
        (output-refresh-mhz output) (mode-refresh-mhz mode)))

(defun cycle-output-mode (app)
  "Give the selected output its next resolution, at that resolution's best refresh rate."
  (edit-selected app
    (lambda (output)
      (let ((resolutions (output-resolutions output)))
        (when resolutions
          (let* ((current (position (cons (output-width output) (output-height output))
                                    resolutions :test #'equal))
                 (next (nth (mod (1+ (or current -1)) (length resolutions)) resolutions))
                 (modes (modes-at output (car next) (cdr next))))
            (set-output-mode output (or (find-if #'mode-preferred-p modes) (first modes)))))))))

(defun cycle-output-refresh (app)
  "Give the selected output the next refresh rate its resolution offers."
  (edit-selected app
    (lambda (output)
      (let ((modes (modes-at output (output-width output) (output-height output))))
        (when modes
          (let ((current (position (output-refresh-mhz output) modes :key #'mode-refresh-mhz)))
            (set-output-mode output (nth (mod (1+ (or current -1)) (length modes)) modes))))))
    :tidy nil))

(defun set-output-scale (app scale)
  (edit-selected app (lambda (output) (setf (output-scale output) (float scale 1.0)))))

(defun set-output-transform (app transform)
  (check-type transform (member :normal :rotate-90 :rotate-180 :rotate-270
                                :flipped :flipped-90 :flipped-180 :flipped-270))
  (edit-selected app (lambda (output) (setf (output-transform output) transform))))

(defun cycle-output-layout (app)
  "Cycle the selected display's draft through Activity, BSP, tabbed and floating."
  (let ((selected (arranger-selected app)))
    (when (and selected (output-enabled-p selected))
      (setf (output-window-layout selected)
            (ecase (output-window-layout selected)
              (:activity :bsp) (:bsp :tabbed) (:tabbed :floating) (:floating :activity)))
      (draft-changed app)
      selected)))

(defun set-primary-output (app)
  (let ((selected (arranger-selected app)))
    (when (and selected (output-enabled-p selected))
      (dolist (output (arranger-draft app))
        (setf (output-primary-p output) (eq output selected)))
      (draft-changed app)
      selected)))

(defun toggle-output-enabled (app)
  "Enable or disable the selected output. The last enabled output stays on."
  (let ((selected (arranger-selected app)) (draft (arranger-draft app)))
    (when (and selected
               (or (not (output-enabled-p selected)) (rest (enabled-outputs draft))))
      (setf (output-enabled-p selected) (not (output-enabled-p selected)))
      (ensure-primary draft)
      (tidy-layout draft)
      (draft-changed app)
      selected)))

(defun set-front-panel-here (app)
  (let ((selected (arranger-selected app)))
    (when (and selected (output-enabled-p selected))
      (setf (arranger-front-panel app) (output-edid-fingerprint selected))
      (draft-changed app)
      selected)))

;;; Actions

(defun report-failure (app what condition)
  (setf (arranger-message app) (format nil "~A: ~A" what condition))
  (sync-arranger app)
  nil)

(defun arranger-apply (app)
  "Apply the draft. The layout then waits for KEEP CHANGES or reverts."
  (when (arranger-draft app)
    (handler-case
        (apply-display-layout (arranger-draft app) :front-panel-output (arranger-front-panel app)
                                                   :manager (arranger-manager app))
      (error (condition) (report-failure app "Not applied" condition)))))

(defun arranger-reset (app)
  "Discard the draft and show the layout in force."
  (reset-draft app)
  (setf (arranger-message app) nil)
  (sync-arranger app))

(defun arranger-save-profile (app)
  "Save the draft as the profile for the connected monitors without applying it."
  (when (and (arranger-draft app) (eq :idle (manager-state (arranger-manager app))))
    (handler-case
        (let ((profile (store-display-draft
                        (make-display-profile (arranger-draft app)
                                              :front-panel-output (arranger-front-panel app)))))
          (setf (arranger-message app)
                (format nil "Saved profile ~A~:[~; (not applied yet)~]" (profile-name profile)
                        (arranger-dirty-p app)))
          (sync-arranger app)
          profile)
      (error (condition) (report-failure app "Not saved" condition)))))

(defun arranger-keep (app)
  (handler-case (keep-display-changes :manager (arranger-manager app))
    (error (condition) (report-failure app "Kept, but the profile was not saved" condition))))

(defun arranger-revert (app)
  (handler-case (revert-display-changes :manager (arranger-manager app))
    (error (condition) (report-failure app "Revert failed" condition))))

(defmethod arranger-show-countdown ((app display-arranger-app) remaining-ms)
  (let ((seconds (ceiling remaining-ms 1000)))
    (unless (eql seconds (arranger-shown-seconds app))
      (setf (arranger-shown-seconds app) seconds)
      (let ((banner (arranger-widget app :confirm-banner)))
        (setf (banner-remaining-ms banner) (* 1000 seconds)
              (ui-label-text (arranger-widget app :countdown))
              (format nil "Display layout changed. Reverting in ~D s unless you keep it." seconds))
        (ui-invalidate banner)))))

(defmethod arranger-handle-event ((app display-arranger-app) event)
  (let ((manager (arranger-manager app)))
    (ecase event
      (:applied (setf (arranger-message app) nil (arranger-shown-seconds app) nil))
      (:kept
       (setf (arranger-message app)
             (format nil "Layout kept and saved as ~A"
                     (let ((profile (manager-active-profile manager)))
                       (if profile (profile-name profile) "a new profile")))))
      (:reverted
       (reset-draft app)
       (setf (arranger-message app) "Reverted to the previous layout"))
      (:expired
       (reset-draft app)
       (setf (arranger-message app)
             (format nil "Not confirmed within ~D s: the previous layout is back"
                     (round *display-confirm-timeout-ms* 1000))))
      ;; The draft is kept so the refused layout can be adjusted and tried again.
      (:failed (setf (arranger-message app) "The display backend rejected the layout"))
      (:connected
       (reset-draft app :restore t)
       (setf (arranger-message app)
             (let ((profile (manager-active-profile manager)))
               (and profile (format nil "Restored profile ~A" (profile-name profile)))))))
    (sync-arranger app)))

(defun set-control (node text enabled-p)
  (unless (equal text (ui-label-text node)) (setf (ui-label-text node) text))
  (unless (eq (not enabled-p) (not (ui-enabled-p node)))
    (setf (ui-enabled-p node) (and enabled-p t))))

(defun set-latched (button latched-p)
  "Update BUTTON's latched and primary state via public UI-BUTTON accessors."
  (let ((flag (and latched-p t)))
    (unless (and (eq flag (ui-button-latched-p button))
                 (eq flag (ui-button-primary-p button)))
      (setf (ui-button-latched-p button) flag
            (ui-button-primary-p button) flag))))

(defun sync-arranger (app)
  "Bring every widget in line with the draft, the selection and the manager."
  (let* ((manager (arranger-manager app))
         (selected (arranger-selected app))
         (pending (eq :pending-confirm (manager-state manager)))
         (enabled (and selected (output-enabled-p selected)))
         (banner (arranger-widget app :confirm-banner)))
    (flet ((widget (id) (arranger-widget app id)))
      (let ((dled (widget :display-led)))
        (when dled
          (setf (led-state dled)
                (cond ((not selected) :off)
                      ((not enabled) :warn)
                      ((output-primary-p selected) :ok)
                      (t :accent)))))
      (let ((sled (widget :status-led)))
        (when sled
          (setf (led-state sled)
                (cond ((manager-config-problem manager) :err)
                      ((or pending (arranger-dirty-p app)) :warn)
                      ((manager-active-profile manager) :ok)
                      (t :muted)))))
      (set-control (widget :selected)
                   (if selected (output-label selected) "No display selected") t)
      (set-control (widget :identity)
                   (if selected
                       (format nil "~A ~A   Serial ~A"
                               (if (plusp (length (output-make selected)))
                                   (output-make selected) "Unknown make")
                               (output-model selected)
                               (if (plusp (length (output-serial selected)))
                                   (output-serial selected) "none"))
                       "")
                   t)
      (set-control (widget :fingerprint)
                   (if selected (output-edid-fingerprint selected) "") t)
      (set-control (widget :mode)
                   (if selected
                       (format nil "Resolution   ~Dx~D" (output-width selected)
                               (output-height selected))
                       "Resolution")
                   (and enabled (rest (output-resolutions selected)) t))
      (set-control (widget :refresh)
                   (if selected
                       (format nil "Refresh   ~D Hz" (round (output-refresh-mhz selected) 1000))
                       "Refresh")
                   (and enabled
                        (rest (modes-at selected (output-width selected)
                                        (output-height selected)))
                        t))
      (dolist (scale *arranger-scales*)
        (let ((button (widget (list :scale scale))))
          (set-control button (ui-label-text button) enabled)
          (set-latched button (and selected (= scale (output-scale selected))))))
      (loop for (transform) in *arranger-transforms* do
        (let ((button (widget (list :transform transform))))
          (set-control button (ui-label-text button) enabled)
          (set-latched button (and selected (eq transform (output-transform selected))))))
      (set-control (widget :window-layout)
                   (if selected
                       (format nil "Window layout   ~A"
                               (ecase (output-window-layout selected)
                                 (:activity "Follow Activity") (:bsp "BSP")
                                 (:tabbed "Tabbed") (:floating "Floating")))
                       "Window layout")
                   enabled)
      (set-control (widget :primary) "SET PRIMARY"
                   (and enabled (not (output-primary-p selected))))
      (set-control (widget :enable) (if (and selected (not enabled)) "ENABLE" "DISABLE")
                   (and selected
                        (or (not enabled) (rest (enabled-outputs (arranger-draft app))))
                        t))
      (set-control (widget :front-panel) "FRONT PANEL HERE"
                   (and enabled (not (eq selected (front-panel-host app)))))
      (set-control (widget :apply) "APPLY" (and (arranger-draft app) (not pending) t))
      (set-control (widget :reset) "RESET" (and (not pending) (arranger-dirty-p app)))
      (set-control (widget :save) "SAVE PROFILE" (and (arranger-draft app) (not pending) t))
      (set-control (widget :status)
                   (cond ((arranger-message app))
                         (pending "Waiting for confirmation")
                         ((manager-config-problem manager))
                         ((null (arranger-draft app)) "No displays reported")
                         ((arranger-dirty-p app) "Unapplied changes")
                         ((manager-active-profile manager)
                          (format nil "Profile ~A" (profile-name (manager-active-profile manager))))
                         (t "No saved profile for these monitors"))
                   t)
      (unless (eq pending (ui-visible-p banner)) (setf (ui-visible-p banner) pending))
      (when pending
        (arranger-show-countdown app (- (manager-deadline-ms manager)
                                        (funcall *display-clock-fn*))))
      (ui-invalidate (widget :canvas)))))

(defmethod initialize-instance :after ((app display-arranger-app) &key)
  (let* ((canvas (make-instance 'ui-display-canvas :app app :id :canvas :weight 1))
         (info-card
           (make-instance 'ui-section-card :title "Selected Display" :well-body-p t
             :header-actions (list (make-instance 'ui-status-led :id :display-led :state :ok :size 8))
             :children
             (list (ui-lbl "" :id :selected :font :ui-bold :color-role :accent :shrink-p t :min-w 48)
                   (ui-lbl "" :id :identity :font :mono-small :shrink-p t :min-w 48)
                   (ui-lbl "" :id :fingerprint :font :mono-small :color-role :muted :shrink-p t :min-w 48))))
         (inspector
           (make-instance 'inspector-panel :padding 8 :gap 6 :children
             (list info-card
                   (ui-btn "Resolution" (lambda () (cycle-output-mode app))
                           :id :mode :hint "Cycle output resolution")
                   (ui-btn "Refresh" (lambda () (cycle-output-refresh app))
                           :id :refresh :hint "Cycle output refresh rate")
                   (ui-lbl "Scale" :color-role :muted)
                   (apply #'ui-row :padding 0 :gap 4
                          (loop for scale in *arranger-scales*
                                collect (let ((scale scale))
                                          (ui-btn (format nil "~A" scale)
                                                  (lambda () (set-output-scale app scale))
                                                  :id (list :scale scale) :weight 1
                                                  :hint (format nil "Set display scale to ~Ax" scale)))))
                   (ui-lbl "Transform" :color-role :muted)
                   (apply #'ui-row :padding 0 :gap 4
                          (loop for (transform . text) in *arranger-transforms*
                                collect (let ((transform transform))
                                          (ui-btn text
                                                  (lambda () (set-output-transform app transform))
                                                  :id (list :transform transform) :weight 1
                                                  :hint (format nil "Rotate display (~A)" text)))))
                   (make-instance 'ui-divider)
                   (ui-btn "Window layout" (lambda () (cycle-output-layout app))
                           :id :window-layout :hint "Cycle Follow Activity, BSP, Tabbed, Floating")
                   (ui-row :padding 0 :gap 4
                     (ui-btn "SET PRIMARY" (lambda () (set-primary-output app))
                             :id :primary :weight 1 :hint "Make selected monitor primary")
                     (ui-btn "DISABLE" (lambda () (toggle-output-enabled app))
                             :id :enable :weight 1 :hint "Enable or disable selected monitor"))
                   (ui-btn "FRONT PANEL HERE" (lambda () (set-front-panel-here app))
                           :id :front-panel :hint "Anchor Front Panel on this display"))))
         (banner
           (make-instance 'confirm-banner :id :confirm-banner :children
             (list (make-instance 'banner-text :id :countdown :weight 1)
                   (ui-btn "KEEP CHANGES" (lambda () (arranger-keep app))
                           :id :keep :primary t :hint "Confirm and persist new layout")
                   (ui-btn "REVERT NOW" (lambda () (arranger-revert app))
                           :id :revert :hint "Immediately restore previous layout"))))
         (actions
           (ui-row :padding 0 :gap 6
             (ui-status-bar :weight 1
               (make-instance 'ui-status-led :id :status-led :state :ok :size 8)
               (ui-lbl "" :id :status :font :mono-small :weight 1 :shrink-p t :min-w 48))
             (ui-btn "APPLY" (lambda () (arranger-apply app))
                     :id :apply :primary t :hint "Apply draft layout with 10 s revert guard")
             (ui-btn "RESET" (lambda () (arranger-reset app))
                     :id :reset :hint "Discard unapplied draft edits")
             (ui-btn "SAVE PROFILE" (lambda () (arranger-save-profile app))
                     :id :save :hint "Save draft profile without applying"))))
    (ui-attach (ui-app-root app)
               (ui-col :padding 8 :gap 6
                 (ui-row :padding 0 :gap 8 :weight 1 canvas inspector)
                 banner actions)))
  (push app *arranger-windows*)
  (refresh-displays :manager (arranger-manager app))
  (reset-draft app :restore t)
  (sync-arranger app))

(defmethod generix.windows:app-window-closing :after ((app display-arranger-app) window)
  (declare (ignore window))
  (setf *arranger-windows* (delete app *arranger-windows*)))

(define-application display-arranger (:title "Display Arranger" :default-activity :dev)
  "Arrange monitors, choose modes and keep or revert a layout."
  (make-instance 'display-arranger-app))

(define-command open-display-arranger ((object presentation-object)) ()
  "Open the Display Arranger in the current Activity."
  (declare (ignore object))
  (let ((session generix.session:*active-session*))
    (when session
      (let ((window (generix.windows:launch-application
                     'display-arranger (generix.session:session-engine session))))
        (push window (generix.session:session-native-windows session))
        (invoke-command 'focus-window (generix.windows:window-entry window))
        window))))
