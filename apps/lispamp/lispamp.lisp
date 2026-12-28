;;;; LispAmp. Retain the deck, register one session hook, and render only
;;;; prepared values. Neither a paint nor a hit test can start a transport.
(in-package #:generix.lispamp)

(defclass lispamp-app (ui-window-app)
  ((backend :initarg :backend :initform (make-instance 'nyxt-ytm-backend) :accessor lispamp-backend)
   (dormant :initform nil :accessor dormant-p)
   (sources :accessor sources)
   (fallback :initform nil :accessor discovery-fallback)
   (track :initform nil :accessor current-track)
   (displayed-player :initform nil :accessor displayed-player)
   (history :initform nil :accessor lispamp-history)
   (bookmarks :initform (default-bookmarks) :accessor lispamp-bookmarks)
   (closed :initform nil :accessor closed-p)
   (drawer-tab :initform :recent :accessor drawer-tab)
   (remaining :initform nil :accessor remaining-p)
   (elapsed :initform -1 :accessor last-second)
   (palette :initform :winamp :accessor visualizer-palette)
   (cover :initform nil :accessor current-cover)
   (art-key :initform nil :accessor art-key)
   (loading :initform nil :accessor loading-key)
   (art-channel :initform (async:make-async-channel) :reader art-channel)
   (rotation :initform 0 :accessor disc-angle)
   (queue :initform :initial :accessor displayed-queue)
   (visuals :initform nil :accessor visuals-of)
   (mode :initform :spectrum :accessor visualizer-mode)
   (analyzer :initform (make-analyzer) :reader analyzer-of)
   (stereo :initform (zeros +stereo-size+) :reader stereo-buffer)
   (tap :initform nil :accessor current-tap)
   (tap-factory :initarg :tap-factory :initform (lambda () (make-instance 'pw-tap)) :reader tap-factory)
   (frame :initform 0 :accessor demo-frame)
   (next-frame :initform 0 :accessor next-frame)
   (next-query :initform 0 :accessor next-query)
   (await-player :initform nil :accessor await-player)
   (focused :initform :initial :accessor deck-focused-p)
   (channel :initform (async:make-async-channel) :reader replies)
   (busy :initform nil :accessor busy-p)
   (pending :initform nil :accessor pending)
   (shade-geometry :initform nil :accessor shade-geometry)
   (full-height :initform nil :accessor full-height)
   (lift :initform nil :accessor deck-lift)
   (video-action-sig :initform :unset :accessor video-action-sig)
   (prefs :initform nil :accessor lispamp-prefs))
  (:default-initargs :title "LispAmp")
  (:documentation "Audio deck window with transport controls and a stereo analyzer."))

(dolist (entry '((lispamp-backend . "Return the audio source selected in the deck.")
                 (lispamp-history . "Return tracks seen by this deck, newest first.")
                 (lispamp-bookmarks . "Return this deck's pinned YouTube Music destinations.")
                 (lispamp-prefs . "Return this deck's configurable display and behavior preferences plist.")
                 (visualizer-mode . "Return the active visualization mode or :OFF.")
                 (visualizer-palette . "Return the color palette used by the visualizer.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defvar *prefs-file* nil
  "Optional pathname override for LispAmp's persisted preferences file.")

(defparameter *pref-specs*
  '((:tall-deck "Studio Lower Deck"
     "Show Recent tracks, Sources and Pinned mixes below the deck in tall panes" t)
    (:multi-meter "Multi-Meter Rack"
     "Show 20-Band Spectrum, Oscilloscope and Analog L/R VU together" t)
    (:signal-strip "Signal & PW Telemetry"
     "Show live PipeWire routing, L/R peak, bass and treble telemetry" t)
    (:keybinds "Keybind Reference"
     "Show compact keyboard and mouse shortcut bar along the bottom" t)
    (:bar-meter-background "Background Bar EQ"
     "Keep top-bar EQ meter live when LispAmp is behind another Workbench tab" nil)))

(defun default-prefs ()
  (loop for (key label desc default) in *pref-specs*
        append (list key default)))

(defun prefs-file ()
  (or *prefs-file*
      (merge-pathnames "generix/lispamp/preferences.sexp"
                       (uiop:ensure-directory-pathname
                        (or (uiop:getenvp "XDG_CONFIG_HOME")
                            (merge-pathnames ".config/" (user-homedir-pathname)))))))

(defun read-prefs ()
  (let ((prefs (default-prefs))
        (path (prefs-file)))
    (when (and path (probe-file path))
      (ignore-errors
        (let ((raw (with-standard-io-syntax
                     (let ((*read-eval* nil)
                           (*package* (find-package :keyword)))
                       (with-open-file (in path :direction :input)
                         (read in nil nil))))))
          (when (and (listp raw) (evenp (length raw)))
            (loop for (k v) on raw by #'cddr
                  when (assoc k *pref-specs*)
                    do (setf (getf prefs k) (not (null v))))))))
    prefs))

(defun save-prefs (prefs)
  (let ((path (prefs-file)))
    (when path
      (ignore-errors
        (ensure-directories-exist path)
        (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
          (with-standard-io-syntax
            (let ((*print-readably* nil) (*print-pretty* t))
              (prin1 prefs out)
              (terpri out))))))))

(defun deck-pref (app key)
  "Return the current boolean value of LispAmp preference KEY on APP."
  (let ((prefs (or (lispamp-prefs app) (setf (lispamp-prefs app) (default-prefs)))))
    (if (member key prefs)
        (not (null (getf prefs key)))
        (fourth (assoc key *pref-specs*)))))

(declaim (ftype function player-closed show-hosted-player attach-patch-feed refresh-patch-image
                build-main build-mini select-drawer-page sync-face dock-from-deck upgrade-player
                sync-prefs-ui update-signal-strip))

(defun set-deck-pref (app key value)
  "Update LispAmp preference KEY on APP, persist it to disk, and refresh the deck."
  (when (assoc key *pref-specs*)
    (unless (lispamp-prefs app) (setf (lispamp-prefs app) (default-prefs)))
    (setf (getf (lispamp-prefs app) key) (not (null value)))
    (save-prefs (lispamp-prefs app))
    (when (widget app :main)
      (sync-prefs-ui app)
      (update-signal-strip app (lispamp-backend app))
      (sync-monitor app)
      (ui-invalidate (widget app :main) :layout t)))
  (deck-pref app key))

(defun reset-prefs (app)
  (setf (lispamp-prefs app) (default-prefs))
  (save-prefs (lispamp-prefs app))
  (when (widget app :main)
    (sync-prefs-ui app)
    (update-signal-strip app (lispamp-backend app))
    (sync-monitor app)
    (ui-invalidate (widget app :main) :layout t))
  (lispamp-prefs app))

(defvar *docking* nil)
(defvar *embedded-players* (make-hash-table :test #'eq :weakness :key))

(defun widget (app id) (ui-widget app id))
(defun player-root (app) (or (ui-root-of (widget app :main)) (ui-app-root app)))
(defun hosted-deck (win)
  (let ((owner (win:native-window-app win)))
    (if (typep owner 'lispamp-app) owner (gethash owner *embedded-players*))))
(defun register-widget (app id node) (ui-register-widget app id node))
(defun shaded-p (app) (ui-visible-p (widget app :mini)))
(defun drawer-p (app) (ui-visible-p (widget app :drawer)))
(defun prefs-open-p (app) (let ((p (widget app :prefs-panel))) (and p (ui-visible-p p))))
(defun demo-p (app) (typep (lispamp-backend app) 'mock-audio-deck-backend))

(defun row (&rest children)
  (make-instance 'ui-hstack :gap 4 :padding 0 :children children))

;;; Clipped by UI-NODE. Keep long metadata out of the layout calculation.
(defclass lcd-text (ui-node)
  ((app :initarg :app :reader lcd-app)
   (role :initarg :role :reader lcd-role)
   (font :initarg :font :accessor lcd-font)
   (break-at :initform 0 :accessor line-break-at)
   (offset :initform 0 :accessor ticker-offset)
   (hold :initform 0 :accessor ticker-hold)
   (span :initform 0 :accessor ticker-span)))

(defun lcd (app id text &key (role :well) (font :mono) (width 0) (height 22) (weight 1))
  (register-widget app id (make-instance 'lcd-text :app app :id id :text text :role role :font font
                                        :weight weight :min-w width :min-h height)))

;; Store a character boundary, not substrings. The first line stays put
;; while unusually long titles continue scrolling on the second line.
(defun title-break (text font width)
  (let ((lo 0) (hi (length text)))
    (loop while (> (- hi lo) 1)
          for mid = (floor (+ lo hi) 2)
          do (if (<= (measure-text text :font font :end mid) width)
                 (setf lo mid) (setf hi mid)))
    (let* ((space (position #\Space text :from-end t :end (1+ lo)))
           (previous (and space (position #\Space text :from-end t :end space))))
      (cond ((and previous (> space (* 2 (- (length text) space)))
                  (<= (measure-text text :font font :start (1+ previous)) width))
             (1+ previous))
            ((and space (plusp space)) (1+ space))
            (t lo)))))

(defmethod ui-layout ((n lcd-text) x y w h)
  (declare (ignore x y))
  (let* ((font (lcd-font n)) (text (ui-label-text n)) (available (max 0 (- w 14)))
         (size (measure-text text :font font))
         (split (if (and (eq (ui-id n) :ticker) (consp font) (>= h (* 2 (1+ (cdr font))))
                         (> size available))
                    (title-break text font available) 0))
         (tail (if (zerop split) size (measure-text text :font font :start split)))
         (span (if (> tail available) (+ 44 tail) 0)))
    (unless (and (= split (line-break-at n)) (= span (ticker-span n)))
      (setf (line-break-at n) split (ticker-span n) span (ticker-offset n) 0 (ticker-hold n) 54))))

(defmethod ui-render ((n lcd-text) c theme root)
  (when (and (eq :source-info (ui-id n)) (plusp (ticker-span n))) (return-from ui-render))
  (let* ((font (lcd-font n)) (left (+ 7 (ui-draw-x n root))) (x (- left (ticker-offset n)))
         (split (line-break-at n))
         (line (if (consp font) (+ (cdr font) 2) 16))
         (y (+ (ui-draw-y n root) (max 0 (floor (- (ui-h n) (if (plusp split) (* 2 line) line)) 2))))
         (color (case (lcd-role n)
                  (:display (glass-text theme)) (:detail (glass-detail theme))
                  (:accent (deck-light (lcd-app n))) (:counter #xffca7aff)
                  (:state (if (playing-p (current-track (lcd-app n)))
                              (deck-light (lcd-app n)) #xffca7aff))
                  (t (theme-role-color theme (lcd-role n))))))
    (with-widget-clip (c left (ui-draw-y n root) (max 0 (- (ui-w n) 14)) (ui-h n))
      (when (plusp split)
        (canvas-draw-text c (ui-label-text n) left y color :font font :end split)
        (incf y line))
      (canvas-draw-text c (ui-label-text n) x y color :font font :start split)
      (when (and (plusp (ticker-offset n)) (< (+ x (ticker-span n)) (+ left (ui-w n))))
        (canvas-draw-text c (ui-label-text n) (+ x (ticker-span n)) y color :font font :start split)))))

(defun set-text (app id text)
  (let ((n (widget app id)))
    (unless (equal (ui-label-text n) text)
      (when (typep n 'lcd-text) (setf (ticker-offset n) 0 (ticker-hold n) 54))
      (setf (ui-label-text n) text))))

(defun message-line (app text)
  (set-text app :notice text)
  (setf (ui-node-tooltip (widget app :notice)) text))

(defclass deck-clock (ui-button) ((app :initarg :app :reader clock-app)))
(defparameter *segments* #(#x3f #x06 #x5b #x4f #x66 #x6d #x7d #x07 #x7f #x6f))

(defun draw-digit (canvas x y size mask lit dim)
  (let ((len (* 4 size)) (half (* 5 size)))
    (flet ((bar (bit dx dy w h)
             (canvas-fill-rect canvas (+ x dx) (+ y dy) w h (if (logbitp bit mask) lit dim))))
      (bar 0 size 0 len size) (bar 1 half size size len) (bar 2 half (+ half size) size len)
      (bar 3 size (* 2 half) len size) (bar 4 0 (+ half size) size len)
      (bar 5 0 size size len) (bar 6 size half len size))))

(defmethod ui-measure ((n deck-clock) w h) (declare (ignore w h)) (values 116 48))
(defmethod ui-render ((n deck-clock) c theme root)
  (let* ((text (ui-label-text n)) (units (- (* (length text) 8) 4))
         (size (max 1 (min 6 (floor (+ (ui-w n) 2) (- units 2)) (floor (ui-h n) 11))))
         (x (+ (ui-draw-x n root) (floor (- (ui-w n) (* size units)) 2)))
         (y (+ (ui-draw-y n root) (floor (- (ui-h n) (* size 11)) 2)))
         (color (deck-light (clock-app n))))
    (loop for ch across text do
      (if (eql ch #\:)
          (progn
            (canvas-fill-rect c (+ x size) (+ y (* 3 size)) size size color)
            (canvas-fill-rect c (+ x size) (+ y (* 7 size)) size size color)
            (incf x (* 4 size)))
          (progn
            (draw-digit c x y size (if (eql ch #\-) #x40 (svref *segments* (digit-char-p ch)))
                        color (mix-rgba (glass theme) color 0.12f0))
            (incf x (* 8 size)))))))

(defmethod ui-pointer-action ((n deck-clock) (button (eql 272)))
  (values :toggle "Elapsed / remaining"))

;;; Album-art publication is independent of transport polling. At most one
;;; worker per deck, and only a result for the most recent key may be shown.
(defun album-art (app)
  "Return the decoded cover currently displayed by APP, or NIL."
  (when (current-cover app) (cover-image (current-cover app))))

(defun set-cover (app cover)
  (let ((bay (widget app :art)))
    (setf (current-cover app) cover
          (ui-object bay) (album-art app)
          (ui-ptype bay) (when cover 'img:generix-image))
    (ui-invalidate bay)
    (refresh-patch-image app)
    (ui-invalidate (widget app :main))
    (ui-invalidate (widget app :mini))))

(defun start-cover-load (app)
  (let ((key (art-key app)) (dir *art-cache-dir*) (runner *art-runner*))
    (when (and key (not (loading-key app)))
      (setf (loading-key app) key)
      (async:submit-async-job
       (lambda ()
         (let ((*art-cache-dir* dir) (*art-runner* runner))
           (load-cover key)))
       :name "LispAmp artwork" :channel (art-channel app) :timeout 14))))

(defun sync-cover (app track)
  (let ((key (when track (if (demo-p app) (track-queue-index track) (track-art-url track)))))
    (unless (equal key (art-key app))
      (setf (art-key app) key)
      (set-cover app nil)
      (start-cover-load app))))

(defun publish-cover (app)
  (let ((reply (first (async:channel-drain (art-channel app)))))
    (when reply
      (let ((key (loading-key app)))
        (setf (loading-key app) nil)
        (if (equal key (art-key app))
            (when (eq :ok (car reply)) (set-cover app (second reply)))
            (start-cover-load app))))))

(defun deck-tint (app)
  (if (current-cover app) (cover-accent (current-cover app)) #x59e5caff))

(defun palette-name (app)
  (ecase (visualizer-palette app)
    (:winamp "Classic") (:amber "Amber") (:ice "Ice") (:album "Cover")
    (:phosphor "Phosphor") (:crimson "Crimson")))

(defun deck-light (app)
  (ecase (visualizer-palette app)
    (:winamp #x88ffcbff) (:amber #xffd07aff) (:ice #x92ecffff)
    (:phosphor #x98ff8bff) (:crimson #xff8792ff)
    (:album (mix-rgba (deck-tint app) #xffffffff 0.34f0))))

(defun cycle-palette (app)
  (setf (visualizer-palette app)
        (ecase (visualizer-palette app)
          (:winamp :amber) (:amber :ice) (:ice :album) (:album :phosphor)
          (:phosphor :crimson) (:crimson :winamp)))
  (set-text app :col (palette-name app))
  (ui-invalidate (widget app :main))
  (ui-invalidate (widget app :mini)))

(defclass beat-light (ui-node)
  ((app :initarg :app :reader light-app))
  (:default-initargs :min-w 16 :min-h 16))

(defmethod ui-render ((n beat-light) c theme root)
  (let* ((app (light-app n)) (on (playing-p (current-track app))))
    (lamp c (+ (ui-draw-x n root) (floor (ui-w n) 2)) (+ (ui-draw-y n root) (floor (ui-h n) 2))
          (glass theme) (if on (deck-light app) #xffbd65ff)
          (if on (+ 0.64f0 (* 0.36f0 (analyzer-beat (analyzer-of app)))) 0.82f0))))

(defclass vinyl-bay (ui-button)
  ((app :initarg :app :reader bay-app)))
(defmethod ui-measure ((n vinyl-bay) w h) (declare (ignore w h)) (values 160 160))
(defmethod ui-pointer-action ((n vinyl-bay) (button (eql 272)))
  (values :open "Open cover in Image Viewer"))

(defun blit-cover (c image x y side &optional pixel-art-p)
  "Fast HiDPI-safe center-crop bilinear blit directly into CANVAS-SAP (0 B allocation)."
  (declare (type fixnum x y side)
           (optimize (speed 3) (safety 1)))
  (let* ((iw (the fixnum (img:image-width image)))
         (ih (the fixnum (img:image-height image)))
         (src (the (simple-array (unsigned-byte 8) (*)) (img:image-rgba image)))
         (dst (canvas-sap c))
         (sfp (canvas-scale-fp c))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (cw (the fixnum (canvas-pixel-width c)))
         (px0 (if hi-p (canvas-scale-px x sfp) x))
         (py0 (if hi-p (canvas-scale-px y sfp) y))
         (px1 (if hi-p (canvas-scale-px (the fixnum (+ x side)) sfp) (the fixnum (+ x side))))
         (py1 (if hi-p (canvas-scale-px (the fixnum (+ y side)) sfp) (the fixnum (+ y side))))
         (pside-w (the fixnum (- px1 px0)))
         (pside-h (the fixnum (- py1 py0))))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum iw ih cw px0 py0 px1 py1 pside-w pside-h))
    (when (and (plusp iw) (plusp ih) (plusp pside-w) (plusp pside-h))
      (multiple-value-bind (cx0 cy0 cx1 cy1) (generix.canvas::%physical-clip-bounds c)
        (declare (type fixnum cx0 cy0 cx1 cy1))
        (let* ((x0 (max cx0 px0))
               (y0 (max cy0 py0))
               (x1 (min cx1 px1))
               (y1 (min cy1 py1)))
          (declare (type fixnum x0 y0 x1 y1))
          (when (and (< x0 x1) (< y0 y1))
            (let* ((crop (min iw ih))
                   (src-ox (the fixnum (ash (the fixnum (- iw crop)) -1)))
                   (src-oy (the fixnum (ash (the fixnum (- ih crop)) -1)))
                   (max-x (the fixnum (+ src-ox crop -1)))
                   (max-y (the fixnum (+ src-oy crop -1)))
                   (max-f (the fixnum (* (1- crop) 256))))
              (declare (type fixnum crop src-ox src-oy max-x max-y max-f))
              (loop for py fixnum from y0 below y1 do
                (let* ((fy-raw (the fixnum (- (the fixnum (floor (the fixnum (* (the fixnum (+ (* 2 (the fixnum (- py py0))) 1))
                                                                                (the fixnum (* crop 128))))
                                                                 pside-h))
                                              128)))
                       (fy (max 0 (min max-f fy-raw)))
                       (iy0 (the fixnum (+ src-oy (ash fy -8))))
                       (iy1 (min max-y (the fixnum (1+ iy0))))
                       (wy (if pixel-art-p (if (logbitp 7 fy) 256 0) (logand fy 255)))
                       (wyi (the fixnum (- 256 wy)))
                       (row0 (the fixnum (* iy0 iw)))
                       (row1 (the fixnum (* iy1 iw)))
                       (dst-row (the fixnum (* py cw))))
                  (declare (type fixnum fy-raw fy iy0 iy1 wy wyi row0 row1 dst-row))
                  (loop for px fixnum from x0 below x1 do
                    (let* ((fx-raw (the fixnum (- (the fixnum (floor (the fixnum (* (the fixnum (+ (* 2 (the fixnum (- px px0))) 1))
                                                                                    (the fixnum (* crop 128))))
                                                                     pside-w))
                                                  128)))
                           (fx (max 0 (min max-f fx-raw)))
                           (ix0 (the fixnum (+ src-ox (ash fx -8))))
                           (ix1 (min max-x (the fixnum (1+ ix0))))
                           (wx (if pixel-art-p (if (logbitp 7 fx) 256 0) (logand fx 255)))
                           (wxi (the fixnum (- 256 wx)))
                           (w00 (the fixnum (* wxi wyi)))
                           (w10 (the fixnum (* wx wyi)))
                           (w01 (the fixnum (* wxi wy)))
                           (w11 (the fixnum (* wx wy)))
                           (o00 (the fixnum (ash (the fixnum (+ row0 ix0)) 2)))
                           (o10 (the fixnum (ash (the fixnum (+ row0 ix1)) 2)))
                           (o01 (the fixnum (ash (the fixnum (+ row1 ix0)) 2)))
                           (o11 (the fixnum (ash (the fixnum (+ row1 ix1)) 2)))
                           (r (ash (the fixnum (+ (* (aref src o00) w00) (* (aref src o10) w10)
                                                  (* (aref src o01) w01) (* (aref src o11) w11) 32768)) -16))
                           (g (ash (the fixnum (+ (* (aref src (+ o00 1)) w00) (* (aref src (+ o10 1)) w10)
                                                  (* (aref src (+ o01 1)) w01) (* (aref src (+ o11 1)) w11) 32768)) -16))
                           (b (ash (the fixnum (+ (* (aref src (+ o00 2)) w00) (* (aref src (+ o10 2)) w10)
                                                  (* (aref src (+ o01 2)) w01) (* (aref src (+ o11 2)) w11) 32768)) -16))
                           (a (ash (the fixnum (+ (* (aref src (+ o00 3)) w00) (* (aref src (+ o10 3)) w10)
                                                  (* (aref src (+ o01 3)) w01) (* (aref src (+ o11 3)) w11) 32768)) -16))
                           (doff (the fixnum (ash (the fixnum (+ dst-row px)) 2))))
                      (declare (type fixnum fx-raw fx ix0 ix1 wx wxi w00 w10 w01 w11 o00 o10 o01 o11 r g b a doff))
                      (if (= a 255)
                          (setf (sb-sys:sap-ref-32 dst doff)
                                (logior #xFF000000 (ash r 16) (ash g 8) b))
                          (let* ((bg (sb-sys:sap-ref-32 dst doff))
                                 (br (ldb (byte 8 16) bg))
                                 (bg-g (ldb (byte 8 8) bg))
                                 (bb (ldb (byte 8 0) bg))
                                 (inv (the fixnum (- 255 a)))
                                 (or-v (ash (the fixnum (+ (* r a) (* br inv) 127)) -8))
                                 (og-v (ash (the fixnum (+ (* g a) (* bg-g inv) 127)) -8))
                                 (ob-v (ash (the fixnum (+ (* b a) (* bb inv) 127)) -8)))
                            (setf (sb-sys:sap-ref-32 dst doff)
                                  (logior #xFF000000 (ash or-v 16) (ash og-v 8) ob-v)))))))))))))))

(defmethod ui-render ((n vinyl-bay) c theme root)
  (let* ((app (bay-app n)) (image (album-art app))
         (side (max 1 (min (ui-w n) (ui-h n))))
         (x (+ (ui-draw-x n root) (floor (- (ui-w n) side) 2)))
         (y (+ (ui-draw-y n root) (floor (- (ui-h n) side) 2)))
         (r (if (eq n (ui-hovered-node root)) (theme-active-ramp theme) (theme-chrome-ramp theme))))
    (paint-bevel c x y side side (glass theme)
                 (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 2 :sunken-p t)
    (if image
        (blit-cover c image (+ x 5) (+ y 5) (- side 10) (demo-p app))
        (let* ((cx (+ x (floor side 2))) (cy (+ y (floor side 2)))
               (rad (max 22 (floor (- side 12) 2)))
               (angle (disc-angle app))
               (arc-r (round (* rad 0.76f0)))
               (dot-r (max 1 (round rad 28)))
               (label-r (max 11 (round (* rad 0.36f0)))))
          (canvas-fill-disc c cx cy rad #x8695a0ff)
          (canvas-fill-disc c cx cy (max 1 (- rad 2)) #x202b36ff)
          (canvas-fill-disc c cx cy (round (* rad 0.86f0)) #x111b25ff)
          (canvas-fill-disc c cx cy (round (* rad 0.82f0)) #x202b36ff)
          (when (>= side 110)
            (canvas-fill-disc c cx cy (round (* rad 0.68f0)) #x111b25ff)
            (canvas-fill-disc c cx cy (round (* rad 0.64f0)) #x202b36ff)
            (canvas-fill-disc c cx cy (round (* rad 0.50f0)) #x111b25ff)
            (canvas-fill-disc c cx cy (round (* rad 0.47f0)) #x202b36ff))
          (dotimes (i 7)
            (let ((p (logand 2047 (+ angle (* i 13)))))
              (canvas-fill-disc c (+ cx (round (* arc-r (aref *sine-table* p))))
                                (+ cy (round (* arc-r (aref *sine-table* (logand 2047 (+ p 512))))))
                                dot-r (mix-rgba (theme-well-base theme) (theme-well-fg theme) (/ (1+ i) 9f0)))))
          (canvas-fill-disc c cx cy label-r #xb05260ff)
          (let ((size (if (>= label-r 22) 2 1)))
            (paint-glyph c :lambda (- cx (* 8 size)) (- cy (* 8 size)) #xfff6eaff size))))))

(defclass ui-spectrum-scope (ui-button)
  ((app :initarg :app :reader scope-app))
  (:default-initargs :weight 0)
  (:documentation "Clickable LispAmp visualization that cycles between analyzer views."))
(defmethod ui-pointer-action ((n ui-spectrum-scope) (button (eql 272)))
  (if (eq (ui-id n) :mini-scope)
      (values :toggle "Toggle the shade meter")
      (values :cycle "Cycle meters, right-click to edit visuals")))
(defmethod ui-pointer-action ((n ui-spectrum-scope) (button (eql 273)))
  (values :edit "Edit in Remix or Afterimage"))
(defmethod ui-handle-pointer ((n ui-spectrum-scope) phase x y button mods)
  (if (and (eq phase :press) (= button 273))
      (progn (edit-visual (scope-app n)) t)
      (call-next-method)))

(defmethod ui-render ((n ui-spectrum-scope) c theme root)
  (let* ((app (scope-app n)) (a (analyzer-of app)) (mode (visualizer-mode app))
         (palette (visualizer-palette app)) (tint (deck-tint app)) (ink (deck-light app))
         (x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n)))
    (when (and (> w 30) (> h 9))
      (cond ((eq mode :off)
             (canvas-draw-text c (if (< w 190) "OFF" "Meters off   Click to enable")
                               (+ x 3) (+ y (max 0 (floor (- h 15) 2)))
                               (glass-detail theme) :font :mono-small))
            ((or (eq :spectrum mode) (eq :mini-scope (ui-id n)) (< h 24) (< w 86))
             (paint-spectrum a c theme x y w h palette tint))
            ((eq :scope mode) (paint-scope a c theme x y w h ink))
            (t (paint-vu a c x y w h ink))))))

;;; Session history and pinned player locations.
(defclass track-chip (ui-presentation-chip)
  ((app :initarg :app :reader chip-app)
   (length-label :initarg :length-label :initform nil :reader length-label)))
(defclass history-chip (track-chip) ())
(defmethod ui-measure ((n track-chip) w h) (declare (ignore w h)) (values 96 34))
(defmethod ui-pointer-action ((n history-chip) (button (eql 272))) (values :inspect "Inspect track"))
(defmethod ui-pointer-action ((n history-chip) (button (eql 274))) (values :splice "Insert in Workbench REPL"))

(defun splice-track (track)
  (let ((win (invoke-command 'generix.workbench:open-workbench-shell nil)))
    (when win
      (let* ((wb (win:native-window-app win))
             (model (generix.workbench::shell-model wb))
             (field (generix.shell::shell-field model))
             (text (with-standard-io-syntax
                     (format nil "'(:artist ~S :title ~S :album ~S :seconds ~S)"
                             (track-artist track) (track-title track)
                             (track-album track) (track-duration-sec track)))))
        (ui-text-insert field text)
        (setf (generix.shell:shell-app-input-buffer model) (ui-value field))
        (ui-focus (ui-app-root wb) field)))))

(defmethod ui-handle-pointer ((n history-chip) phase x y button mods)
  (if (and (eq phase :press) (= button 274))
      (progn (splice-track (ui-object n)) t)
      (call-next-method)))

(defun log-selection (app track)
  (if track
      (handler-case
          (progn (log-track-to-daily-note track)
                 (message-line app (format nil "Logged   ~A" (track-title track))))
        (error (problem) (message-line app (princ-to-string problem))))
      (message-line app "No track to log")))

(defun short-caption (track)
  (if (plusp (length (track-artist track)))
      (format nil "~A / ~A" (track-artist track) (track-title track))
      (track-title track)))

(declaim (ftype function request-deck choose-source time-string))
(defun track-row (app track history)
  (make-instance 'ui-hstack :padding 0 :gap 0
    :children
    (list
     (make-instance (if history 'history-chip 'track-chip)
       :app app :weight 1 :text (short-caption track) :object track :ptype 'audio-track
       :length-label (when (plusp (track-duration-sec track)) (time-string (track-duration-sec track)))
       :tooltip (if history "Inspect track. Middle-click to insert it in the Workbench REPL."
                    (short-caption track))
       :action (if history
                   (lambda (n)
                     (invoke-command 'open-inspector nil)
                     (invoke-command 'inspect-anything (ui-object n)))
                   (lambda (n) (request-deck app :jump (ui-object n)))))
     (make-instance 'player-key :app app :mark :log :style :link :min-w 65
                    :text "Log" :id (if history :history-log :queue-log)
                    :hint "Log this track to today's note" :tooltip "Log this track to today's note"
                    :on-click (lambda () (log-selection app track))))))

(defun same-track-p (a b)
  (and a b (equal (track-title a) (track-title b)) (equal (track-artist a) (track-artist b))
       (equal (track-album a) (track-album b)) (equal (track-source-name a) (track-source-name b))))

(defun remember-track (app track)
  (unless (same-track-p track (first (lispamp-history app)))
    (let ((copy (copy-audio-track track)))
      (push copy (lispamp-history app))
      (dolist (id '(:history :studio-history))
        (let ((list (widget app id)))
          (when list
            (ui-rebuild-children list (cons (track-row app copy t) (ui-children list)))
            (setf (ui-scroll-y (ui-parent list)) 0)))))))

(defun open-ytm (app &optional mark)
  ;; The player button and mix links always address Nyxt, including while
  ;; following another MPRIS player. Source switching cancels queued seeks.
  (let ((source (find-if (lambda (s) (typep s 'nyxt-ytm-backend)) (sources app))))
    (choose-source app source (if mark :open :focus) mark)))

(defun rebuild-pins (app)
  (dolist (id '(:pins :studio-pins))
    (let ((list (widget app id)))
      (when list
        (ui-rebuild-children list
          (loop for mark in (lispamp-bookmarks app)
                collect (make-instance 'track-chip :app app :object mark :ptype 'audio-bookmark
                                       :tooltip "Open this YouTube Music bookmark in Nyxt"
                                       :text (bookmark-label mark) :min-h 27
                                       :action (lambda (n) (open-ytm app (ui-object n))))))
        (setf (ui-scroll-y (ui-parent list)) 0)))))

(defun pin-url (app)
  (let* ((field (widget app :url)) (url (string-trim " " (ui-value field))))
    (cond ((not (ytm-url-p url))
           (message-line app "Paste an https://music.youtube.com/ URL and press Enter")
           (ui-focus (player-root app) field))
          (t
           (pushnew (make-audio-bookmark :label (if (> (length url) (length *ytm-home*))
                                                   (subseq url (length *ytm-home*)) "YouTube Music")
                                         :url url :kind :pin)
                    (lispamp-bookmarks app) :test #'equal :key #'bookmark-url)
           (setf (ui-value field) "")
           (rebuild-pins app)
           (message-line app "Pinned in this session")
           (ui-focus (player-root app) nil)))))

(defun search-ytm (app)
  (let* ((field (widget app :url)) (url (ytm-search-url (ui-value field))))
    (if (and url (ytm-url-p url))
        (progn
          (ui-focus (player-root app) nil)
          (open-ytm app (make-audio-bookmark :url url :kind :search :label (ui-value field))))
        (message-line app "Enter a search term or a YouTube Music URL"))))

(defun sync-queue (app queue)
  (unless (equalp queue (displayed-queue app))
    (let ((items (widget app :queue)))
      (setf (displayed-queue app) queue)
      (ui-rebuild-children items
        (loop for track in queue collect (track-row app track nil)))
      (setf (ui-scroll-y (ui-parent items)) 0))))

;;; Publication. The worker never changes UI nodes. The poller has no timer,
;;; socket or per-step allocation when the track is paused or absent.
(defun time-string (seconds &optional minus)
  (let ((n (max 0 (floor seconds))))
    (format nil "~A~2,'0D:~2,'0D" (if minus "-" "") (floor n 60) (mod n 60))))

(defun refresh-clock (app &optional force)
  (let* ((track (current-track app)) (pos (if track (track-position-sec track) 0))
         (duration (if track (track-duration-sec track) 0)) (second (floor pos)))
    (when (or force (/= second (last-second app)))
      (setf (last-second app) second)
      (let ((remaining (and (remaining-p app) (plusp duration))))
        (setf (ui-enabled-p (widget app :clock)) (plusp duration))
        (set-text app :clock (if remaining (time-string (- duration pos) t) (time-string pos)))
        (set-text app :elapsed (if remaining "REMAINING" "ELAPSED"))
        (set-text app :mini-time (ui-label-text (widget app :clock)))
        (set-text app :duration (if (plusp duration) (time-string duration) "--:--")))
      (setf (ui-value (widget app :seek))
            (if (plusp duration) (min 1000 (round (* 1000 pos) duration)) 0)))))

(defun detach-tap (app)
  (when (current-tap app)
    (when (typep (current-tap app) 'pw-tap) (setf (tap-consumer (current-tap app)) nil))
    (tap-stop (current-tap app))
    (setf (current-tap app) nil)))

(defun visualizing-p (app)
  (and (playing-p (current-track app)) (not (closed-p app))
       (or (and (not (eq :off (visualizer-mode app)))
                (or (not (dormant-p app))
                    (deck-pref app :bar-meter-background)))
           (visual-active-p app))))

(defun sync-monitor (app)
  (if (and (visualizing-p app) (not (demo-p app)))
      (unless (current-tap app)
        ;; Avoid matching a browser while following an unrelated MPRIS player.
        (let* ((backend (lispamp-backend app))
               (*pw-target* (if (and (eq :auto *pw-target*) (typep backend 'mpris-cockpit-backend)
                                     (zerop (browser-score (string-downcase (or (player-instance backend) "")))))
                                nil *pw-target*)))
          (setf (current-tap app) (funcall (tap-factory app))))
        (attach-patch-feed app)
        (tap-start (current-tap app)))
      (detach-tap app))
  (attach-patch-feed app)
  (unless (visualizing-p app) (reset-analyzer (analyzer-of app)))
  (dolist (id '(:beat :mini-scope :scope :signal-strip :multi-meter))
    (let ((w (widget app id)))
      (when w (ui-invalidate w)))))

(defun cycle-meters (app)
  (setf (visualizer-mode app)
        (ecase (visualizer-mode app) (:spectrum :scope) (:scope :vu) (:vu :off) (:off :spectrum)))
  (sync-monitor app))

(defun toggle-mini-meter (app)
  (setf (visualizer-mode app) (if (eq :off (visualizer-mode app)) :spectrum :off))
  (sync-monitor app))

(defun cycle-visualizer (app)
  (or (cycle-scene-if-open app) (cycle-meters app)))

(defun publish-volume (app volume)
  (let ((pct (round (* 100 volume))))
    (set-text app :vol-text (if (ui-enabled-p (widget app :volume)) (format nil "~D" pct) "--"))
    (setf (ui-value (widget app :mute)) (zerop volume)
          (ui-value (widget app :volume)) pct)))

(defun publish-state (app track)
  (let* ((b (lispamp-backend app))
         (target (and (typep b 'mpris-cockpit-backend) (player-instance b))))
    ;; A poll can pick a different service while the user is dragging a
    ;; fader. Retire commands and the monitor associated with the old target.
    (when (and (displayed-player app) (not (equal target (displayed-player app))))
      (setf (pending app) (delete-if-not (lambda (item) (eq (first item) :poll)) (pending app)))
      (detach-tap app))
    (setf (displayed-player app) target (current-track app) track)
    (when track
      (setf (await-player app) nil)
      (when (playing-p track) (setf (stopped-p b) nil))
      (remember-track app track))
    (dolist (source (sources app))
      (let ((node (widget app source)))
        (when node (setf (ui-value node) (eq b source))))
      (let ((snode (widget app (cons :studio source))))
        (when snode (setf (ui-value snode) (eq b source)))))
    (sync-cover app track)
    (sync-queue app (deck-queue b))
    (sync-face app b track)
    (publish-volume app (deck-volume b))
    (refresh-clock app t)
    (sync-monitor app)))

(defun run-operation (b op arg)
  (ecase op
    ;; A paused Nyxt player is still a player. Only fall back when absent.
    (:discover
     (return-from run-operation
       (or (deck-poll-state b)
           (let ((fallback (deck-poll-state arg)))
             (if fallback
                 (values fallback arg)
                 (progn
                   (setf (deck-status b) "No player found | Start playback and refocus LispAmp")
                   nil))))))
    (:poll nil) (:play-pause (deck-play-pause b)) (:play (deck-play b))
    (:pause (deck-pause b)) (:stop (deck-stop b)) (:next (deck-next b)) (:prev (deck-prev b))
    (:seek (deck-seek b arg))
    (:volume (let ((target (or (deck-desired-volume b) (fraction arg))))
               (deck-set-volume b target)))
    (:shuffle (deck-toggle-shuffle b)) (:repeat (deck-toggle-repeat b))
    (:like (deck-toggle-like b)) (:jump (deck-jump b arg))
    (:focus (deck-focus-surface b)) (:open (deck-open-bookmark b arg)))
  (values (deck-poll-state b)))

(defun request-deck (app op &optional arg)
  (let ((b (lispamp-backend app)))
    (when (and (typep b 'mpris-cockpit-backend)
               (member op '(:play :pause :stop :play-pause :next :prev :seek :volume :shuffle :repeat))
               (not (player-allows-p (selected-player b) op)))
      (return-from request-deck nil))
    (when (member op '(:play :pause :stop :play-pause :next :prev :seek :jump))
      (setf (stopped-p b) (eq op :stop)))
    (when (eq op :volume)
      (publish-volume app (note-user-volume b arg)))
    (cond
      ((demo-p app) (publish-state app (run-operation b op arg)))
      ((busy-p app)
       ;; Only the last unsent slider position matters.
       (when (member op '(:seek :volume :poll))
         (setf (pending app) (delete op (pending app) :key #'first)))
       (when (< (length (pending app)) 16)
         (setf (pending app) (nconc (pending app) (list (list op arg))))))
      (t
       (setf (busy-p app) b)
       (async:submit-async-job (lambda () (run-operation b op arg))
                               :name "LispAmp transport" :channel (replies app) :timeout 8))))
  t)

(defun toggle-mute (app)
  (let ((b (lispamp-backend app)))
    (when (current-track app)
      (request-deck app :volume (if (plusp (deck-volume b)) 0f0 (last-audible-volume b))))))

(defun refresh-player (app)
  ;; An empty default deck may have opened before a browser started playing.
  ;; Retry on focus, with no timer or change to explicit source selections.
  (if (and (discovery-fallback app) (null (current-track app)))
      (request-deck app :discover (discovery-fallback app))
      (request-deck app :poll)))

(defun choose-source (app source op &optional arg)
  (setf (discovery-fallback app) nil)
  (unless (eq source (lispamp-backend app))
    (detach-tap app)
    (setf (lispamp-backend app) source (current-track app) nil (pending app) nil)
    (publish-state app nil))
  ;; Starting Nyxt or loading a bookmark may take several seconds. Stop
  ;; probing as soon as a media element exists, even if playback is paused.
  (setf (await-player app)
        (when (member op '(:focus :open))
          (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
  (request-deck app op arg))

(defun publish-reply (app now)
  (let ((reply (first (async:channel-drain (replies app)))))
    (when reply
      (let ((b (busy-p app)) (fallback (third reply)))
        (setf (busy-p app) nil (next-query app) (+ now internal-time-units-per-second))
        ;; Discard stale replies after a manual switch. User input queued
        ;; during discovery also takes precedence over automatic selection.
        (when (eq b (lispamp-backend app))
          (cond ((not (eq :ok (first reply)))
                 (setf (deck-status b) "Player request failed")
                 (publish-state app nil))
                ((not (and fallback (pending app)))
                 (when fallback
                   (setf (lispamp-backend app) fallback (discovery-fallback app) nil))
                 (publish-state app (second reply)))))
        (when (pending app) (apply #'request-deck app (pop (pending app))))))))

(defun advance-ticker (ticker)
  (when (plusp (ticker-span ticker))
    (if (plusp (ticker-hold ticker)) (decf (ticker-hold ticker))
        (progn
          (setf (ticker-offset ticker) (mod (1+ (ticker-offset ticker)) (ticker-span ticker)))
          (when (zerop (ticker-offset ticker)) (setf (ticker-hold ticker) 54))
          (ui-invalidate ticker)))))

(defun animate-deck (app now)
  (let* ((track (current-track app)) (b (lispamp-backend app)) (demo (demo-p app))
         (hidden (dormant-p app)))
    (setf (next-frame app) (+ now (floor internal-time-units-per-second 30)))
    (when demo
      (let ((new (deck-poll-state b)))
        (unless (eq new track) (publish-state app new))))
    (unless hidden
      (refresh-clock app)
      (if (shaded-p app)
          (advance-ticker (widget app :mini-track))
          (dolist (id '(:ticker :artist :album)) (advance-ticker (widget app id))))
      (unless (or (album-art app) (shaded-p app))
        (setf (disc-angle app) (logand 2047 (+ 15 (disc-angle app))))
        (ui-invalidate (widget app :art))))
    (when (visualizing-p app)
      (let ((tap (current-tap app)) (stereo (stereo-buffer app)))
        (when (and (typep tap 'pw-tap) (tap-problem tap)) (message-line app (tap-problem tap)))
        (when (if demo
                  (mock-excitation stereo (incf (demo-frame app)) (deck-volume b))
                  (and tap (tap-snapshot tap stereo)))
          (analyze-frame (analyzer-of app) stereo)
          (advance-visuals app)
          (unless hidden
            (if (shaded-p app)
                (ui-invalidate (widget app :mini-scope))
                (progn
                  (ui-invalidate (widget app :beat))
                  (ui-invalidate (widget app :scope))
                  (let ((sig (widget app :signal-strip))
                        (mm (widget app :multi-meter)))
                    (when (and sig (ui-visible-p sig)) (ui-invalidate sig))
                    (when (and mm (ui-visible-p mm)) (ui-invalidate mm)))))))))))

(defun poll-decks (session)
  (dolist (w (session:session-native-windows session))
    (let ((app (hosted-deck w)))
      (when (and app (not (closed-p app)))
        (unless (widget app :prefs-panel) (upgrade-player app))
        (when (loading-key app) (publish-cover app))
        ;; A user can resume playback in the browser. Refresh once on
        ;; returning to the deck, without polling a paused player on a timer.
        (unless (demo-p app)
          (let ((focused (and (not (dormant-p app))
                              (= (wm:surface-entry-id (win:window-entry w))
                                 (wm:engine-focused-surface-id (session:session-engine session))))))
            (when (and focused (not (deck-focused-p app)) (not (busy-p app))
                       (not (playing-p (current-track app))))
              (refresh-player app))
            (setf (deck-focused-p app) focused)))
        (when (or (busy-p app) (await-player app) (playing-p (current-track app)))
          (let ((now (get-internal-real-time)))
            (when (busy-p app) (publish-reply app now))
            (when (and (await-player app) (>= now (await-player app)))
              (setf (await-player app) nil))
            (when (and (not (demo-p app)) (not (busy-p app)) (>= now (next-query app))
                       (or (await-player app) (playing-p (current-track app))))
              (request-deck app :poll))
            (when (and (playing-p (current-track app)) (>= now (next-frame app)))
              (animate-deck app now))))))))

(defun deck-active-p (session)
  (dolist (w (session:session-native-windows session))
    (let ((app (hosted-deck w)))
      (when (and app (not (closed-p app))
                 (or (busy-p app) (loading-key app) (playing-p (current-track app))))
        (return t)))))

(defmethod win:app-window-closing :before ((app lispamp-app) w)
  (declare (ignore w))
  (unless (eq app *docking*)
    (setf (closed-p app) t (pending app) nil)
    (close-visuals app)
    (detach-tap app)
    (player-closed app)))

;;; Keep the compact content exactly 28 px tall inside the current theme's
;;; native title bar. Restore the user's floating/tiled geometry on unshade.
(defun app-window (app)
  (let ((s session:*active-session*))
    (when s (find app (session:session-native-windows s) :key #'win:native-window-app))))

(defun place-deck-window (engine entry width height &key x y)
  ;; Use the work area of the window's own output. A fixed allowance for
  ;; desktop chrome can hide the bottom slider behind the Front Panel.
  (multiple-value-bind (left top w h)
      (wm::output-work-area engine (wm:engine-find-output engine (wm:surface-entry-output-id entry)))
    (let* ((width (min width (max 220 (- w 12))))
           (height (min height (max 64 (- h 12))))
           (fy (max (+ top 6) (min (or y (+ top 62)) (+ top h (- height) -6)))))
      (wm:engine-set-floating engine (wm:surface-entry-id entry) t
        :x (or x (+ left (floor (- w width) 2))) :y fy :width width :height height)
      fy)))

(defun resize-deck (app shade)
  (let* ((win (app-window app)) (entry (and win (win:window-entry win))))
    (when entry
      (let ((engine (session:session-engine session:*active-session*))
            (sid (wm:surface-entry-id entry))
            (width (wm:surface-entry-width entry)) (height (wm:surface-entry-height entry)))
        (cond
          (shade
           (setf (shade-geometry app)
                 (list (wm:surface-entry-floating-p entry) :x (wm:surface-entry-x entry)
                       :y (wm:surface-entry-y entry) :width width :height height)
                 (getf (wm:surface-entry-ext entry) :compact-strip) t)
           (let ((content-h (nth-value 3 (frame-content-geometry (active-theme) width height))))
             (place-deck-window engine entry (max 480 (min width 720)) (+ 28 (- height content-h))
                                :x (wm:surface-entry-x entry) :y (wm:surface-entry-y entry))))
          ((shade-geometry app)
           (remf (wm:surface-entry-ext entry) :compact-strip)
           (apply #'wm:engine-set-floating engine sid (shade-geometry app))
           (setf (shade-geometry app) nil))
          ((wm:surface-entry-floating-p entry)
           (let ((x (wm:surface-entry-x entry)) (y (wm:surface-entry-y entry)))
             (if (or (drawer-p app) (prefs-open-p app) (inline-visual-p app))
                 (let ((new-y (place-deck-window engine entry width
                                (max height (if (or (drawer-p app) (prefs-open-p app)) 600 720)) :x x :y y)))
                   (unless (full-height app)
                     (setf (full-height app) height)
                     (unless (= new-y y) (setf (deck-lift app) (cons y new-y)))))
                 ;; Undo an automatic lift unless the user moved the window.
                 (let ((lift (deck-lift app)))
                   (place-deck-window engine entry width (or (full-height app) height)
                     :x x :y (if (and lift (= y (cdr lift))) (car lift) y))
                   (setf (full-height app) nil (deck-lift app) nil))))))))))

(defun toggle-shade (app)
  (let ((on (not (shaded-p app))))
    (setf (ui-visible-p (widget app :main)) (not on)
          (ui-visible-p (widget app :mini)) on)
    (when (and on (inline-visual-p app)) (suspend-inline app))
    (resize-deck app on)
    (sync-monitor app)))

(defun toggle-drawer (app)
  (when (inline-visual-p app) (hide-inline app))
  (when (shaded-p app) (toggle-shade app))
  (when (prefs-open-p app)
    (setf (ui-visible-p (widget app :prefs-panel)) nil
          (ui-value (widget app :prefs)) nil))
  (when (drawer-p app)
    (message-line app (if (current-track app) "" (deck-status (lispamp-backend app)))))
  (setf (ui-visible-p (widget app :drawer)) (not (drawer-p app))
        (ui-value (widget app :pl)) (drawer-p app))
  (ui-invalidate (widget app :main) :layout t)
  (resize-deck app nil))

(defun toggle-prefs (app)
  (when (inline-visual-p app) (hide-inline app))
  (when (shaded-p app) (toggle-shade app))
  (when (drawer-p app)
    (setf (ui-visible-p (widget app :drawer)) nil
          (ui-value (widget app :pl)) nil))
  (let ((on (not (prefs-open-p app))))
    (setf (ui-visible-p (widget app :prefs-panel)) on
          (ui-value (widget app :prefs)) on)
    (when on (sync-prefs-ui app))
    (ui-invalidate (widget app :main) :layout t)
    (resize-deck app nil)))

(defun %resolve-external-sources (active-backend)
  (let ((out nil))
    (dolist (entry *external-audio-sources*)
      (let* ((spec (cdr entry))
             (fac (getf spec :factory))
             (inst (cond
                     ((typep fac 'audio-source) fac)
                     ((functionp fac) (ignore-errors (funcall fac)))
                     (t nil))))
        (when (typep inst 'audio-source)
          (push (if (and active-backend
                         (or (eq inst active-backend)
                             (equal (source-name inst) (source-name active-backend))))
                    active-backend
                    inst)
                out))))
    (nreverse out)))

(defmethod initialize-instance :after ((app lispamp-app) &key auto-select-p)
  (setf (lispamp-prefs app) (read-prefs))
  (let* ((backend (lispamp-backend app))
         (builtins (loop for type in '(nyxt-ytm-backend mpris-cockpit-backend mock-audio-deck-backend)
                         collect (if (typep backend type) backend (make-instance type))))
         (externals (%resolve-external-sources backend))
         (all (append builtins externals)))
    (unless (member backend all :test #'eq)
      (setf all (append all (list backend))))
    (setf (sources app) all))
  (ui-attach (ui-app-root app) (build-main app))
  (ui-attach (ui-app-root app) (build-mini app))
  (rebuild-pins app)
  (sync-prefs-ui app)
  (sync-face app (lispamp-backend app) nil)
  (message-line app "Connecting to player...")
  (when (and auto-select-p (typep (lispamp-backend app) 'nyxt-ytm-backend))
    (setf (discovery-fallback app)
          (find-if (lambda (s) (typep s 'mpris-cockpit-backend)) (sources app))))
  (refresh-player app))

(defun volume-step (app delta)
  (request-deck app :volume (fraction (+ delta (deck-volume (lispamp-backend app))))))

(defun deck-key (app ks mods state)
  (let ((root (player-root app)))
    (cond
      ((or (/= state 1) (logtest mods #x4c)) nil)
      ((eq (ui-focused-node root) (widget app :url))
       (when (= ks #xff1b) (ui-focus root nil) t))
      ((and (= ks #xff1b) (prefs-open-p app))
       (toggle-prefs app) t)
      (t (case ks
           (#x20 (request-deck app :play-pause))
           (#x6e (request-deck app :next)) (#x70 (request-deck app :prev))
           (#xff51 (let ((tr (current-track app)))
                     (when (and tr (plusp (track-duration-sec tr)))
                       (request-deck app :seek (max 0f0 (- (float (track-position-sec tr) 1f0) 10f0))))))
           (#xff53 (let ((tr (current-track app)))
                     (when (and tr (plusp (track-duration-sec tr)))
                       (request-deck app :seek (min (float (track-duration-sec tr) 1f0)
                                                    (+ (float (track-position-sec tr) 1f0) 10f0))))))
           (#x67 (toggle-visual app)) (#x73 (toggle-shade app)) (#x76 (cycle-visualizer app))
           (#x63 (cycle-palette app)) (#x6d (toggle-mute app))
           (#x6c (toggle-drawer app)) (#x79 (open-ytm app))
           (#x2c (toggle-prefs app))
           ((#x2b #xffab) (volume-step app 0.05f0)) ((#x2d #xffad) (volume-step app -0.05f0))
           (otherwise (return-from deck-key nil)))
         t))))

(defmethod win:app-handle-key ((app lispamp-app) window engine kc ks mods state)
  (or (deck-key app ks mods state) (call-next-method)))

(defvar *initial-backend* nil)

(define-application lispamp (:title "LispAmp | Audio Deck")
  "Nyxt YouTube Music, MPRIS and an interactive stereo analyzer."
  (make-instance 'lispamp-app :auto-select-p (null *initial-backend*)
                              :backend (or *initial-backend* (make-instance 'nyxt-ytm-backend))))

(defun active-deck (&optional (session session:*active-session*))
  (when session
    ;; An explicit floating player takes priority over a hidden embedded one.
    (let ((embedded nil) (owner nil))
      (dolist (win (session:session-native-windows session) (values embedded owner))
        (let ((app (hosted-deck win)))
          (when (and app (not (closed-p app)))
            (if (eq app (win:native-window-app win))
                (return (values app win))
                (setf embedded app owner win))))))))

(defun open-lispamp (&key backend)
  "Open a floating audio deck. By default, try Nyxt YouTube Music, then MPRIS.
When BACKEND is supplied and LispAmp is already open, switch the active deck to BACKEND."
  (let* ((*initial-backend* backend) (win (session:open-session-tool 'lispamp)))
    (when win
      (let ((app (win:native-window-app win)))
        (when (and backend (typep app 'lispamp-app))
          (unless (member backend (sources app) :test #'eq)
            (let ((same (find (source-name backend) (sources app)
                              :key #'source-name :test #'equal)))
              (if same
                  (setf (sources app) (substitute backend same (sources app)))
                  (setf (sources app) (append (sources app) (list backend))))))
          (choose-source app backend :poll)))
      (place-deck-window (session:session-engine session:*active-session*) (win:window-entry win) 878 384)
      win)))

(defun toggle-lispamp ()
  "Close the floating deck, reveal an embedded one or open a player."
  (multiple-value-bind (app win) (active-deck)
    (cond ((not app) (open-lispamp))
          ((eq app (win:native-window-app win)) (invoke-command 'close-window (win:window-entry win)))
          (t (show-hosted-player win)))))

;; As in Hardware Rack, keep the keyword-based constructor separate from
;; the presentation-taking command used by the Apps menu.
(define-command generix.front-panel::open-lispamp ((object presentation-object)) ()
  "Open the LispAmp audio deck."
  (open-lispamp :backend (when (typep object 'audio-source) object)))

(defun lispamp-handle-media-command (command &optional (app (active-deck)))
  "True if LispAmp accepted a transport command. NIL lets global key handlers fall through."
  (when (and app (not (closed-p app)) (member command '(:play-pause :play :pause :stop :next :prev)))
    (request-deck app command)))

(defun lispamp-now-playing-snapshot (&optional (app (active-deck)))
  "Snapshot for the Front Panel. LEVELS are L/R peaks, L/R RMS, bass and treble.
No transport is queried. Returns NIL without an open deck."
  (when app
    (let ((track (current-track app)))
      (list :title (if track (track-title track) "") :artist (if track (track-artist track) "")
            :playing-p (playing-p track)
            :position (if track (float (track-position-sec track) 1f0) 0f0)
            :duration (if track (float (track-duration-sec track) 1f0) 0f0)
            :levels (copy-seq (analyzer-levels (analyzer-of app)))
            :track (when track (copy-audio-track track))))))

(defun focus-or-open-lispamp ()
  "Follow the active deck to its Activity, or launch LispAmp if none is open."
  (multiple-value-bind (app win) (active-deck)
    (if (and app win (win:native-window-live-p win))
        (and (if (eq app (win:native-window-app win)) (session:reveal-window win) (show-hosted-player win))
             (win:window-entry win))
        (open-lispamp))))

(session:register-session-poller :lispamp 'poll-decks)
(session:register-session-high-rate-hook :lispamp 'deck-active-p)
(unless session:*media-command-fn*
  (setf session:*media-command-fn* 'lispamp-handle-media-command))
(unless generix.bar-widgets:*now-playing-provider*
  (setf generix.bar-widgets:*now-playing-provider* 'lispamp-now-playing-snapshot))
(unless generix.bar-widgets:*now-playing-open-fn*
  (setf generix.bar-widgets:*now-playing-open-fn* 'focus-or-open-lispamp))

(pushnew '("lispamp" . "generix/lispamp") generix.packages:*builtin-package-systems*
         :key #'car :test #'string=)

(defun lispamp-package-version ()
  "Return the version of the LispAmp live package."
  "0.5.1")

(defun lispamp-package-self-check ()
  "Check the bitmap controls, sleeves, MPRIS discovery and GLisp library offline."
  (assert (and (= 29 (length *deck-bitmaps*))
               (= 29 (length (remove-duplicates *deck-bitmaps* :key #'car)))))
  (dolist (item *deck-bitmaps*)
    (assert (and (= 16 (length (cdr item))) (some #'plusp (cdr item))
                 (every (lambda (row) (typep row '(unsigned-byte 16))) (cdr item)))))
  (let ((sheet (img:decode-png-octets *sleeves*)))
    (assert (and (= 384 (img:image-width sheet)) (= 96 (img:image-height sheet)))))
  (check-scene-library)
  (assert (equal "LispAmp" (generix.workbench:extension-label (generix.workbench:find-workbench-mode :shaders))))
  (let* ((deck (make-instance 'mpris-cockpit-backend
                 :runner (lambda (argv &rest options)
                           (declare (ignore options))
                           (values (cond ((equal "playerctl" (first argv)) "")
                                         ((equal "ListNames" (car (last argv)))
                                          "{\"type\":\"as\",\"data\":[[\"org.mpris.MediaPlayer2.firefox\"]]}")
                                         (t "{\"type\":\"a{sv}\",\"data\":[{\"PlaybackStatus\":{\"type\":\"s\",\"data\":\"Playing\"}}]}"))
                                   "" 0 nil)))))
    (assert (playing-p (deck-poll-state deck)))
    (assert (equal "firefox" (player-instance deck))))
  (list :ok t :app :lispamp :version (lispamp-package-version)))
