;;;; LispAmp. Retain the deck, register one session hook, and render only
;;;; prepared values. Neither a paint nor a hit test can start a transport.
(in-package #:generix.lispamp)

(defclass lispamp-app (ui-window-app)
  ((backend :initarg :backend :initform (make-instance 'nyxt-ytm-backend) :accessor lispamp-backend)
   (sources :accessor sources)
   (track :initform nil :accessor current-track)
   (history :initform nil :accessor lispamp-history)
   (bookmarks :initform (default-bookmarks) :accessor lispamp-bookmarks)
   (widgets :initform (make-hash-table) :reader widgets)
   (closed :initform nil :accessor closed-p)
   (remaining :initform nil :accessor remaining-p)
   (elapsed :initform -1 :accessor last-second)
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
   (full-height :initform nil :accessor full-height))
  (:default-initargs :title "LispAmp"))

(defun widget (app id) (gethash id (widgets app)))
(defun register-widget (app id node)
  (setf (gethash id (widgets app)) node))
(defun shaded-p (app) (ui-visible-p (widget app :mini)))
(defun drawer-p (app) (ui-visible-p (widget app :drawer)))
(defun demo-p (app) (typep (lispamp-backend app) 'mock-audio-deck-backend))

(defclass deck-button (ui-button) ())
(defmethod ui-measure ((n deck-button) w h)
  (declare (ignore w h))
  (values (+ 14 (measure-text (ui-label-text n) :font :mono-bold)) 24))
(defmethod ui-render ((n deck-button) c theme root)
  (let* ((down (generix.ui::pressed-p n))
         (r (if (or (ui-value n) (eq n (ui-hovered-node root)))
                (theme-active-ramp theme) (theme-chrome-ramp theme)))
         (x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
         (text (ui-label-text n)) (dx (if down 1 0)))
    (canvas-fill-bevel-rect c x y w h (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                            :bevel 2 :sunken-p (or down (ui-value n)))
    (canvas-draw-text c text (+ x dx (max 2 (floor (- w (measure-text text :font :mono-bold)) 2)))
                      (+ y dx (max 1 (floor (- h 15) 2))) (bevel-ramp-fg r) :font :mono-bold)))

(defun button (app id title fn &key (weight 0) (width 0))
  (register-widget app id
    (make-instance 'deck-button :id id :text title :min-w width :weight weight
                   :action (lambda (n) (declare (ignore n)) (funcall fn)))))

(defun row (&rest children)
  (make-instance 'ui-hstack :gap 4 :padding 0 :children children))

(defun label (text)
  (make-instance 'ui-label :text text :font :ui-bold))

;;; Clipped by UI-NODE. Keep long metadata out of the layout calculation.
(defclass lcd-text (ui-node)
  ((role :initarg :role :reader lcd-role)
   (font :initarg :font :reader lcd-font)
   (offset :initform 0 :accessor ticker-offset)
   (hold :initform 0 :accessor ticker-hold)
   (span :initform 0 :accessor ticker-span)))

(defun lcd (app id text &key (role :well) (font :mono) (width 0) (height 22) (weight 1))
  (register-widget app id (make-instance 'lcd-text :id id :text text :role role :font font
                                        :weight weight :min-w width :min-h height)))

(defmethod ui-layout ((n lcd-text) x y w h)
  (declare (ignore x y h))
  (let ((size (measure-text (ui-label-text n) :font (lcd-font n))))
    (setf (ticker-span n) (if (> size (- w 10)) (+ 52 size) 0))
    (when (zerop (ticker-span n)) (setf (ticker-offset n) 0))))

(defmethod ui-render ((n lcd-text) c theme root)
  (let* ((font (lcd-font n)) (x (+ 5 (ui-draw-x n root) (- (ticker-offset n))))
         (y (+ (ui-draw-y n root) (max 1 (floor (- (ui-h n) (if (consp font) (+ (cdr font) 3) 15)) 2))))
         (color (theme-role-color theme (lcd-role n))))
    (canvas-draw-text c (ui-label-text n) x y color :font font)
    (when (plusp (ticker-offset n))
      (canvas-draw-text c (ui-label-text n) (+ x (ticker-span n)) y color :font font))))

(defun set-text (app id text)
  (let ((n (widget app id)))
    (unless (equal (ui-label-text n) text)
      (when (typep n 'lcd-text) (setf (ticker-offset n) 0 (ticker-hold n) 54))
      (setf (ui-label-text n) text))))

(defun message-line (app text) (set-text app :notice text))

(defclass deck-clock (ui-button) ())
(defparameter *segments* #(#x3f #x06 #x5b #x4f #x66 #x6d #x7d #x07 #x7f #x6f))

(defun draw-digit (canvas x y size mask lit dim)
  (let ((len (* 4 size)) (half (* 5 size)))
    (flet ((bar (bit dx dy w h)
             (canvas-fill-rect canvas (+ x dx) (+ y dy) w h (if (logbitp bit mask) lit dim))))
      (bar 0 size 0 len size) (bar 1 half size size len) (bar 2 half (+ half size) size len)
      (bar 3 size (* 2 half) len size) (bar 4 0 (+ half size) size len)
      (bar 5 0 size size len) (bar 6 size half len size))))

(defmethod ui-measure ((n deck-clock) w h) (declare (ignore w h)) (values 196 54))
(defmethod ui-render ((n deck-clock) c theme root)
  (let* ((text (ui-label-text n)) (units (- (* (length text) 8) 4))
         (size (max 1 (min 5 (floor (ui-w n) units) (floor (- (ui-h n) 4) 11))))
         (x (+ (ui-draw-x n root) (floor (- (ui-w n) (* size units)) 2)))
         (y (+ (ui-draw-y n root) (floor (- (ui-h n) (* size 11)) 2)))
         (color (if (eql (char text 0) #\-) (theme-warn-fg theme) (theme-ok-fg theme))))
    (loop for ch across text do
      (if (eql ch #\:)
          (progn
            (canvas-fill-rect c (+ x size) (+ y (* 3 size)) size size color)
            (canvas-fill-rect c (+ x size) (+ y (* 7 size)) size size color)
            (incf x (* 4 size)))
          (progn
            (draw-digit c x y size (if (eql ch #\-) #x40 (svref *segments* (digit-char-p ch)))
                        color (theme-gutter-bg theme))
            (incf x (* 8 size)))))))

(defmethod ui-pointer-action ((n deck-clock) (button (eql 272)))
  (values :toggle "Elapsed / remaining"))

;;; A self-contained 48 px vinyl label. Album art URLs stay data, so opening
;;; the deck never fetches third-party images or reads a player-supplied path.
(defclass vinyl-bay (ui-node) () (:default-initargs :min-w 52 :min-h 52))
(defmethod ui-render ((n vinyl-bay) c theme root)
  (let ((x (+ (ui-draw-x n root) (floor (- (ui-w n) 48) 2)))
        (y (+ (ui-draw-y n root) (floor (- (ui-h n) 48) 2)))
        (r (theme-chrome-ramp theme)))
    (canvas-fill-bevel-rect c x y 48 48 (theme-gutter-bg theme)
                            (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 2 :sunken-p t)
    (flet ((disc (radius color)
             (loop for dy from (- radius) to radius
                   for dx = (isqrt (- (* radius radius) (* dy dy)))
                   do (canvas-fill-rect c (+ x 24 (- dx)) (+ y 24 dy) (1+ (* 2 dx)) 1 color))))
      (disc 20 (theme-muted-fg theme)) (disc 19 (theme-well-base theme))
      (disc 16 (theme-gutter-bg theme)) (disc 14 (theme-well-base theme))
      (disc 10 (bevel-ramp-base (theme-active-ramp theme))))
    (canvas-draw-text c "λ" (+ x 19) (+ y 14) (bevel-ramp-fg (theme-active-ramp theme))
                      :font '(:mono-bold . 16))))

;;; Spectrum, time trace and meters share the same audio frame.
(defclass ui-spectrum-scope (ui-button)
  ((app :initarg :app :reader scope-app))
  (:default-initargs :min-h 88 :weight 1))
(defmethod ui-measure ((n ui-spectrum-scope) w h) (declare (ignore w h)) (values 210 88))
(defmethod ui-pointer-action ((n ui-spectrum-scope) (button (eql 272)))
  (values :cycle "Spectrum / scope / VU / off"))

(defun meter-ink (theme index)
  (cond ((>= index 14) (theme-err-fg theme)) ((>= index 10) (theme-warn-fg theme))
        (t (theme-ok-fg theme))))

(defun paint-spectrum (a c theme x y w h)
  (let ((step (max 2 (floor w 20))) (bands (analyzer-bands a)) (caps (analyzer-caps a)))
    (incf x (floor (- w (* 20 step)) 2))
    (dotimes (i 20)
      (let ((px (+ x (* i step))) (level (round (* 18 (aref bands i))))
            (cap (aref caps i)))
        (dotimes (j 18)
          (let ((top (floor (* h (- 17 j)) 18)) (bottom (floor (* h (- 18 j)) 18)))
            (canvas-fill-rect c px (+ y top) (- step 2) (max 1 (- bottom top 1))
                              (if (< j level) (meter-ink theme j) (theme-gutter-bg theme)))))
        (when (plusp cap)
          (canvas-fill-rect c px (+ y h -2 (- (round (* (- h 2) cap))))
                            (- step 2) 2 (theme-well-fg theme)))))))

(defun paint-scope (a c theme x y w h)
  (let* ((wave (analyzer-wave a)) (mid (+ y (floor h 2))) (previous mid))
    (canvas-fill-rect c x mid w 1 (theme-muted-fg theme))
    (dotimes (i w)
      (let* ((p (* 127 i)) (j (floor p w)) (alpha (/ (float (mod p w) 1f0) w))
             (sample (+ (* (- 1f0 alpha) (aref wave j)) (* alpha (aref wave (1+ j)))))
             (next (- mid (round (* 0.47f0 h sample)))))
        (canvas-fill-rect c (+ x i) (min previous next) 1 (+ 2 (abs (- next previous)))
                          (theme-ok-fg theme))
        (setf previous next)))))

(defun paint-vu (a c theme x y w h)
  (let ((levels (analyzer-levels a)) (step (max 3 (floor (- w 18) 36))))
    (dotimes (channel 2)
      (let ((top (+ y (* channel (floor h 2)))) (height (- (floor h 2) 4)))
        (canvas-draw-text c (if (zerop channel) "L" "R") x (+ top 4) (theme-well-fg theme) :font :mono)
        (dotimes (j 36)
          (canvas-fill-rect c (+ x 16 (* step j)) top (- step 2) height
                            (if (< j (* 36 (aref levels (+ 2 channel))))
                                (meter-ink theme (floor j 2)) (theme-gutter-bg theme))))
        (canvas-fill-rect c (+ x 16 (round (* 35 step (aref levels channel)))) top
                          3 height (theme-warn-fg theme))))))

(defmethod ui-render ((n ui-spectrum-scope) c theme root)
  (let* ((app (scope-app n)) (a (analyzer-of app)) (mode (visualizer-mode app))
         (x (+ 4 (ui-draw-x n root))) (y (ui-draw-y n root)) (w (- (ui-w n) 8)) (h (- (ui-h n) 20)))
    (when (and (> w 40) (> h 15))
      (ecase mode
        (:spectrum (paint-spectrum a c theme x y w h))
        (:scope (paint-scope a c theme x y w h))
        (:vu (paint-vu a c theme x y w h))
        (:off (canvas-draw-text c "VISUALIZER OFF" (+ x 5) (+ y 10) (theme-muted-fg theme) :font :mono)))
      (canvas-draw-text c (ecase mode (:spectrum "SPECTRUM   20 BAND") (:scope "SCOPE   128 SAMPLES")
                              (:vu "VU   PEAK / RMS") (:off "Click to enable"))
                        x (+ y h 3) (theme-muted-fg theme) :font :mono-small)
      (canvas-draw-text c "V" (+ x w -11) (+ y h 3) (theme-syn-kw theme) :font :mono-small))))

;;; Session history and pinned player locations.
(defclass deck-list (ui-scroll-view) ())
(defmethod ui-measure ((n deck-list) w h) (declare (ignore w h)) (values 100 84))

(defclass history-chip (ui-presentation-chip) ())
(defmethod ui-measure ((n history-chip) w h) (declare (ignore w h)) (values 240 27))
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
        (generix.ui::text-replace field text)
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
      (format nil "~A — ~A" (track-artist track) (track-title track))
      (track-title track)))

(defun history-row (app track)
  (row (make-instance 'history-chip :weight 1 :text (short-caption track)
                      :object track :ptype 'audio-track
                      :action (lambda (n)
                                (invoke-command 'open-inspector nil)
                                (invoke-command 'inspect-anything (ui-object n))))
       (make-instance 'deck-button :text "Log" :id :history-log
                      :action (lambda (n) (declare (ignore n)) (log-selection app track)))))

(defun same-track-p (a b)
  (and a b (equal (track-title a) (track-title b)) (equal (track-artist a) (track-artist b))
       (equal (track-album a) (track-album b)) (equal (track-source-name a) (track-source-name b))))

(defun remember-track (app track)
  (unless (same-track-p track (first (lispamp-history app)))
    (let ((copy (copy-audio-track track)))
      (push copy (lispamp-history app))
      (let ((list (widget app :history)))
        (ui-rebuild-children list (cons (history-row app copy) (ui-children list)))
        (setf (ui-scroll-y (ui-parent list)) 0)))))

(declaim (ftype function request-deck choose-source))

(defun open-ytm (app &optional mark)
  ;; The player button and mix links always address Nyxt, including while
  ;; following another MPRIS player. Source switching cancels queued seeks.
  (let ((source (find-if (lambda (s) (typep s 'nyxt-ytm-backend)) (sources app))))
    (choose-source app source (if mark :open :focus) mark)))

(defun rebuild-pins (app)
  (let ((list (widget app :pins)))
    (ui-rebuild-children list
      (loop for mark in (lispamp-bookmarks app)
            collect (make-instance 'ui-presentation-chip :object mark :ptype 'audio-bookmark
                                   :text (bookmark-label mark) :min-h 27
                                   :action (lambda (n) (open-ytm app (ui-object n))))))
    (setf (ui-scroll-y (ui-parent list)) 0)))

(defun pin-url (app)
  (let* ((field (widget app :url)) (url (string-trim " " (ui-value field))))
    (cond ((not (ytm-url-p url))
           (message-line app "Paste an https://music.youtube.com/ URL and press Enter")
           (ui-focus (ui-app-root app) field))
          (t
           (pushnew (make-audio-bookmark :label (if (> (length url) (length *ytm-home*))
                                                   (subseq url (length *ytm-home*)) "YouTube Music")
                                         :url url :kind :pin)
                    (lispamp-bookmarks app) :test #'equal :key #'bookmark-url)
           (setf (ui-value field) "")
           (rebuild-pins app)
           (message-line app "Pinned in this session")
           (ui-focus (ui-app-root app) nil)))))

(defun source-key (app source)
  (let ((key (button app source
                     (etypecase source
                       (nyxt-ytm-backend "Nyxt YT Music")
                       (mpris-cockpit-backend "MPRIS2")
                       (mock-audio-deck-backend "Demo / Mock")
                       (audio-source (source-name source)))
                     (lambda () (choose-source app source :poll)) :weight 1)))
    (setf (ui-object key) source (ui-ptype key) 'audio-source)
    key))

(defun list-pane (app id title)
  (let ((items (register-widget app id (make-instance 'ui-vstack :id id :gap 2 :padding 2))))
    (make-instance 'ui-vstack :padding 4 :raised-p t :weight 1
      :children (list (label title)
                      (make-instance 'deck-list :weight 1 :children (list items))))))

(defun build-drawer (app)
  (let* ((history (list-pane app :history "Session history"))
         (pins (list-pane app :pins "Pinned YT Music mixes & playlists"))
         (lists (row history pins))
         (url (register-widget app :url
                (make-instance 'ui-text-input :id :url :weight 1
                               :action (lambda (n) (declare (ignore n)) (pin-url app))))))
    (setf (ui-weight lists) 1 (ui-weight history) 2)
    (register-widget app :drawer
      (make-instance 'ui-vstack :id :drawer :visible-p nil :weight 1 :gap 6 :padding 4 :raised-p t
        :children (list (apply #'row (label "Source")
                               (mapcar (lambda (s) (source-key app s)) (sources app)))
                        lists (row (label "YouTube Music URL") url
                                   (button app :pin "+ Pin URL" (lambda () (pin-url app)))))))))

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
      (let ((elapsed (time-string pos)))
        (set-text app :clock (if (remaining-p app) (time-string (- duration pos) t) elapsed))
        (set-text app :elapsed elapsed)
        (set-text app :mini-time elapsed)
        (set-text app :duration (time-string duration)))
      (setf (ui-value (widget app :seek))
            (if (plusp duration) (min 1000 (round (* 1000 pos) duration)) 0)))))

(defun detach-tap (app)
  (when (current-tap app)
    (tap-stop (current-tap app))
    (setf (current-tap app) nil)))

(defun visualizing-p (app)
  (and (playing-p (current-track app)) (not (eq :off (visualizer-mode app)))
       (not (shaded-p app)) (not (closed-p app))))

(defun sync-monitor (app)
  (if (and (visualizing-p app) (not (demo-p app)))
      (unless (current-tap app)
        (setf (current-tap app) (funcall (tap-factory app)))
        (tap-start (current-tap app)))
      (detach-tap app))
  (unless (visualizing-p app) (reset-analyzer (analyzer-of app)))
  (ui-invalidate (widget app :scope)))

(defun cycle-visualizer (app)
  (setf (visualizer-mode app)
        (ecase (visualizer-mode app) (:spectrum :scope) (:scope :vu) (:vu :off) (:off :spectrum)))
  (sync-monitor app))

(defun publish-state (app track)
  (let* ((b (lispamp-backend app)) (playing (playing-p track))
         (name (if track (track-text track) "Select a player or open YouTube Music"))
         (volume (round (* 100 (deck-volume b)))))
    (setf (current-track app) track)
    (when track
      (setf (await-player app) nil)
      (remember-track app track))
    (dolist (source (sources app)) (setf (ui-value (widget app source)) (eq b source)))
    (set-text app :ticker name)
    (set-text app :mini-track (if track (short-caption track) (source-name b)))
    (set-text app :source (source-name b))
    (set-text app :playing (cond (playing "▶ PLAY") (track "Ⅱ PAUSE") (t "STANDBY")))
    (set-text app :vol-text (format nil "VOL ~3D" volume))
    (setf (ui-value (widget app :volume)) volume
          (ui-value (widget app :play)) playing
          (ui-value (widget app :mini-play)) playing
          (ui-value (widget app :shuffle)) (deck-shuffle-p b)
          (ui-value (widget app :repeat)) (deck-repeat-p b))
    (message-line app (deck-status b))
    (refresh-clock app t)
    (sync-monitor app)))

(defun run-operation (b op arg)
  (ecase op
    ;; On a default open, probe MPRIS once if Nyxt has no media. Explicit
    ;; selections always stay on their chosen transport, including when paused.
    (:discover
     (return-from run-operation
       (or (deck-poll-state b)
           (let ((fallback (deck-poll-state arg)))
             (when fallback (values fallback arg))))))
    (:poll nil) (:play-pause (deck-play-pause b)) (:play (deck-play b))
    (:pause (deck-pause b)) (:stop (deck-stop b)) (:next (deck-next b)) (:prev (deck-prev b))
    (:seek (deck-seek b arg)) (:volume (deck-set-volume b arg))
    (:shuffle (deck-toggle-shuffle b)) (:repeat (deck-toggle-repeat b))
    (:focus (deck-focus-surface b)) (:open (deck-open-bookmark b arg)))
  (values (deck-poll-state b)))

(defun request-deck (app op &optional arg)
  (let ((b (lispamp-backend app)))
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

(defun choose-source (app source op &optional arg)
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
                 (when fallback (setf (lispamp-backend app) fallback))
                 (publish-state app (second reply)))))
        (when (pending app) (apply #'request-deck app (pop (pending app))))))))

(defun animate-deck (app now)
  (let* ((track (current-track app)) (b (lispamp-backend app)) (demo (demo-p app))
         (ticker (widget app (if (shaded-p app) :mini-track :ticker))))
    (setf (next-frame app) (+ now (floor internal-time-units-per-second 30)))
    (when demo
      (let ((new (deck-poll-state b)))
        (unless (eq new track) (publish-state app new))))
    (refresh-clock app)
    (when (plusp (ticker-span ticker))
      (cond ((plusp (ticker-hold ticker)) (decf (ticker-hold ticker)))
            (t
             (setf (ticker-offset ticker) (mod (1+ (ticker-offset ticker)) (ticker-span ticker)))
             (when (zerop (ticker-offset ticker)) (setf (ticker-hold ticker) 54))
             (ui-invalidate ticker))))
    (when (visualizing-p app)
      (let ((tap (current-tap app)) (stereo (stereo-buffer app)))
        (when (and (typep tap 'pw-tap) (tap-problem tap)) (message-line app (tap-problem tap)))
        (when (if demo
                  (mock-excitation stereo (incf (demo-frame app)) (deck-volume b))
                  (and tap (tap-snapshot tap stereo)))
          (analyze-frame (analyzer-of app) stereo)
          (ui-invalidate (widget app :scope)))))))

(defun poll-decks (session)
  (dolist (w (session:session-native-windows session))
    (let ((app (win:native-window-app w)))
      (when (and (typep app 'lispamp-app) (not (closed-p app)))
        ;; A user can resume playback in the browser. Refresh once on
        ;; returning to the deck, without polling a paused player on a timer.
        (unless (demo-p app)
          (let ((focused (= (wm:surface-entry-id (win:window-entry w))
                            (wm:engine-focused-surface-id (session:session-engine session)))))
            (when (and focused (not (deck-focused-p app)) (not (busy-p app))
                       (not (playing-p (current-track app))))
              (request-deck app :poll))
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
    (let ((app (win:native-window-app w)))
      (when (and (typep app 'lispamp-app) (not (closed-p app))
                 (or (busy-p app) (playing-p (current-track app))))
        (return t)))))

(defmethod win:app-window-closing :before ((app lispamp-app) w)
  (declare (ignore w))
  (setf (closed-p app) t (pending app) nil)
  (detach-tap app))

;;; Keep the compact content exactly 28 px tall inside the current theme's
;;; native title bar. Restore the user's floating/tiled geometry on unshade.
(defun app-window (app)
  (let ((s session:*active-session*))
    (when s (find app (session:session-native-windows s) :key #'win:native-window-app))))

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
             (wm:engine-set-floating engine sid t :x (wm:surface-entry-x entry) :y (wm:surface-entry-y entry)
                                     :width (max 480 (min width 720))
                                     :height (+ 28 (- height content-h)))))
          ((shade-geometry app)
           (remf (wm:surface-entry-ext entry) :compact-strip)
           (apply #'wm:engine-set-floating engine sid (shade-geometry app))
           (setf (shade-geometry app) nil))
          ((wm:surface-entry-floating-p entry)
           (when (drawer-p app) (setf (full-height app) height))
           (wm:engine-set-floating engine sid t :width width
             :height (if (drawer-p app)
                         (max height (min 600 (- (wm:engine-output-height engine) 130)))
                         (or (full-height app) height)))))))))

(defun toggle-shade (app)
  (let ((on (not (shaded-p app))))
    (setf (ui-visible-p (widget app :main)) (not on)
          (ui-visible-p (widget app :mini)) on)
    (resize-deck app on)
    (sync-monitor app)))

(defun toggle-drawer (app)
  (when (shaded-p app) (toggle-shade app))
  (setf (ui-visible-p (widget app :drawer)) (not (drawer-p app))
        (ui-value (widget app :pl)) (drawer-p app))
  (resize-deck app nil))

(defun transport-key (app id label &optional (op id))
  (button app id label (lambda () (request-deck app op)) :width 36 :weight 1))

(defun make-meter-bank (app)
  (let ((clock (register-widget app :clock
                 (make-instance 'deck-clock :id :clock :text "00:00"
                   :action (lambda (n)
                             (declare (ignore n))
                             (setf (remaining-p app) (not (remaining-p app)))
                             (refresh-clock app t)))))
        (scope (register-widget app :scope
                 (make-instance 'ui-spectrum-scope :id :scope :app app :text "Visualizer"
                   :action (lambda (n) (declare (ignore n)) (cycle-visualizer app))))))
    (make-instance 'ui-vstack :padding 7 :gap 6 :well-p t :weight 2 :children (list clock scope))))

(defun make-track-bank (app)
  (make-instance 'ui-vstack :padding 9 :gap 7 :well-p t :weight 4
    :children
    (list (row (lcd app :source "NYXT · YTM" :font :mono-bold :role :kw :width 105)
               (lcd app :playing "STANDBY" :role :ok :width 92 :weight 0))
          (lcd app :ticker "LispAmp" :role :ok :font '(:mono-bold . 18) :height 34)
          (row (make-instance 'vinyl-bay)
               (make-instance 'ui-vstack :weight 1 :gap 1 :padding 2
                 :children (list (lcd app :format "48 kHz · STEREO · CL-FFT" :role :num :font :mono-bold)
                                 (lcd app :vol-text "VOL  75" :role :well))))
          (lcd app :hint "SPACE play    N / P skip    V visualizer    S shade" :font :mono-small :role :muted))))

(defun build-main (app)
  (let* ((face (row (make-meter-bank app) (make-track-bank app)))
         (seek (register-widget app :seek
                 (make-instance 'ui-slider :id :seek :max 1000 :weight 1
                   :action (lambda (n)
                             (when (current-track app)
                               (request-deck app :seek
                                (* (/ (ui-value n) 1000f0) (track-duration-sec (current-track app)))))))))
         (volume (register-widget app :volume
                   (make-instance 'ui-slider :id :volume :min-w 65 :weight 3
                     :action (lambda (n) (request-deck app :volume (/ (ui-value n) 100f0))))))
         (transport
           (row (transport-key app :prev "|<") (transport-key app :play ">")
                (transport-key app :pause "||") (transport-key app :stop "[]")
                (transport-key app :next ">|") (transport-key app :shuffle "SHF")
                (transport-key app :repeat "REP") (label "Vol") volume
                (button app :pl "PL" (lambda () (toggle-drawer app)))
                (button app :ytm "YTM" (lambda () (open-ytm app)))
                (button app :log "Log" (lambda () (log-selection app (current-track app))))
                (button app :shade "Shade" (lambda () (toggle-shade app))))))
    (setf (ui-min-h transport) 34 (ui-weight face) 1)
    (register-widget app :main
      (make-instance 'ui-vstack :id :main :padding 8 :gap 6 :raised-p t
        :children
        (list face
              (row (register-widget app :elapsed (label "00:00")) seek
                   (register-widget app :duration (label "00:00")))
              transport
              (row (make-instance 'ui-hstack :well-p t :weight 1 :padding 2
                     :children (list (lcd app :notice "" :role :well :font :mono-small)))
                   (button app :open-ytm "Open YTM in Nyxt" (lambda () (open-ytm app))))
              (build-drawer app))))))

(defun build-mini (app)
  (register-widget app :mini
    (make-instance 'ui-hstack :id :mini :visible-p nil :padding 2 :gap 3 :well-p t
      :children (list (lcd app :mini-time "00:00" :role :ok :width 60 :weight 0 :font :mono-bold)
                      (lcd app :mini-track "" :font :mono-bold :width 144 :weight 6)
                      (transport-key app :mini-prev "|<" :prev)
                      (transport-key app :mini-play ">" :play-pause)
                      (transport-key app :mini-next ">|" :next)
                      (button app :unshade "Unshade" (lambda () (toggle-shade app)))))))

(defmethod initialize-instance :after ((app lispamp-app) &key auto-select-p)
  (let ((backend (lispamp-backend app)))
    (setf (sources app)
          (loop for type in '(nyxt-ytm-backend mpris-cockpit-backend mock-audio-deck-backend)
                collect (if (typep backend type) backend (make-instance type)))))
  (ui-attach (ui-app-root app) (build-main app))
  (ui-attach (ui-app-root app) (build-mini app))
  (rebuild-pins app)
  (message-line app "Connecting to player...")
  (if (and auto-select-p (typep (lispamp-backend app) 'nyxt-ytm-backend))
      (request-deck app :discover (find-if (lambda (s) (typep s 'mpris-cockpit-backend)) (sources app)))
      (request-deck app :poll)))

(defun volume-step (app delta)
  (request-deck app :volume (fraction (+ delta (deck-volume (lispamp-backend app))))))

(defmethod win:app-handle-key ((app lispamp-app) window engine kc ks mods state)
  (let ((root (ui-app-root app)))
    (cond
      ((or (/= state 1) (logtest mods #x4c)) (call-next-method))
      ((eq (ui-focused-node root) (widget app :url))
       (if (= ks #xff1b) (progn (ui-focus root nil) t) (call-next-method)))
      (t (case ks
           (#x20 (request-deck app :play-pause))
           (#x6e (request-deck app :next)) (#x70 (request-deck app :prev))
           (#x73 (toggle-shade app)) (#x76 (cycle-visualizer app))
           (#x6c (toggle-drawer app)) (#x79 (open-ytm app))
           ((#x2b #xffab) (volume-step app 0.05f0)) ((#x2d #xffad) (volume-step app -0.05f0))
           (otherwise (return-from win:app-handle-key (call-next-method))))
         t))))

(defvar *initial-backend* nil)

(define-application lispamp (:title "LispAmp   ·   Audio Deck")
  "Nyxt YouTube Music, MPRIS and an interactive stereo analyzer."
  (make-instance 'lispamp-app :auto-select-p (null *initial-backend*)
                              :backend (or *initial-backend* (make-instance 'nyxt-ytm-backend))))

(defun active-deck (&optional (session session:*active-session*))
  (when session
    (dolist (win (session:session-native-windows session))
      (let ((app (win:native-window-app win)))
        (when (and (typep app 'lispamp-app) (not (closed-p app)))
          (return (values app win)))))))

(defun open-lispamp (&key backend)
  "Open a floating audio deck. The default backend is Nyxt YouTube Music."
  (let* ((*initial-backend* backend) (win (session:open-session-tool 'lispamp)))
    (when win
      (let* ((engine (session:session-engine session:*active-session*))
             (height 350) (width (max 640 (min 860 (- (wm:engine-output-width engine) 32)))))
        (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry win)) t
                                :width width :height height :y 62))
      win)))

(defun toggle-lispamp ()
  "Close the most recent deck or open one."
  (multiple-value-bind (app win) (active-deck)
    (if app (invoke-command 'close-window (win:window-entry win)) (open-lispamp))))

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
            :playing-p (playing-p track) :levels (copy-seq (analyzer-levels (analyzer-of app)))
            :track (when track (copy-audio-track track))))))

(defun focus-or-open-lispamp ()
  "Focus the active LispAmp window if open, otherwise launch LispAmp."
  (multiple-value-bind (app win) (active-deck)
    (if (and app win (win:native-window-live-p win))
        (invoke-command 'focus-window (win:window-entry win))
        (open-lispamp))))

(session:register-session-poller :lispamp 'poll-decks)
(session:register-session-high-rate-hook :lispamp 'deck-active-p)
(unless session:*media-command-fn*
  (setf session:*media-command-fn* 'lispamp-handle-media-command))
(unless generix.bar-widgets:*now-playing-provider*
  (setf generix.bar-widgets:*now-playing-provider* 'lispamp-now-playing-snapshot))
(unless generix.bar-widgets:*now-playing-open-fn*
  (setf generix.bar-widgets:*now-playing-open-fn* 'focus-or-open-lispamp))
