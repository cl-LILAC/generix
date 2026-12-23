;;;; Native player. Explicit layout keeps one set of controls and one
;;;; transport alive across narrow panes, floating windows and shade mode.
(in-package #:generix.lispamp)

(defun cap (app id mark name action &key (style :key) alt (width 28) (weight 0)
                                        (font :mono-bold) (hint name))
  (register-widget app id
    (make-instance 'player-key :id id :app app :text name :mark mark :alt alt
                   :style style :min-w width :weight weight :font font
                   :hint hint :tooltip hint :on-click action)))

(defun transport-key (app op caption &optional (style :transport))
  (cap app op op caption (lambda () (request-deck app op)) :style style))

(defun make-scope (app id)
  (register-widget app id
    (make-instance 'ui-spectrum-scope :id id :app app :text "Meters"
      :tooltip (if (eq id :mini-scope) "Toggle the shade meter. Right-click to edit visuals."
                   "Cycle meters. Right-click to edit visuals.")
      :on-click (if (eq id :mini-scope) (lambda () (toggle-mini-meter app)) (lambda () (cycle-meters app))))))

(defun set-drawer-tab (app tab)
  (when (and (eq tab :up-next) (not (ui-visible-p (widget app :up-next))))
    (setf tab :recent))
  (setf (drawer-tab app) tab)
  (loop for key in '(:recent :up-next :pinned :sources) for i from 0 do
    (setf (ui-value (widget app key)) (eq key tab))
    (when (eq key tab) (setf (ui-selected-index (widget app :pages)) i)))
  (ui-invalidate (widget app :drawer) :layout t))

(defun select-drawer-page (app tab)
  (when (or (not (drawer-p app)) (shaded-p app)) (toggle-drawer app))
  (set-drawer-tab app tab))

(defun source-caption (b)
  (typecase b
    (nyxt-ytm-backend "YouTube Music / Nyxt")
    (mock-audio-deck-backend "Demo / LispAmp")
    (mpris-cockpit-backend
     (let* ((player (selected-player b)) (instance (player-instance b))
            (name (when instance
                    (if (search "firefox" instance :test #'char-equal) "Firefox"
                        (clean-text instance 32)))))
       (cond ((not player) "MPRIS / Find player")
             ((mpris-player-ytm-p player) (format nil "YouTube Music / ~A" name))
             (t (format nil "MPRIS / ~A" name)))))
    (t (source-name b))))

(defun sync-face (app b track)
  ;; Only the desktop publishes. Availability follows the reported player,
  ;; including a new MPRIS target selected by a later discovery pass.
  (let* ((mpris (typep b 'mpris-cockpit-backend))
         (player (and mpris (selected-player b)))
         (rich (or (demo-p app) (typep b 'nyxt-ytm-backend)))
         (playing (playing-p track)) (stopped (and track (not playing) (stopped-p b)))
         (ready (not (null track))))
    (set-text app :source (source-caption b))
    (set-text app :ticker (cond ((not track) "Choose a player")
                                ((plusp (length (track-title track))) (track-title track))
                                (t "Untitled track")))
    (set-text app :artist (if track (track-artist track) "Start playback, then refocus LispAmp"))
    (set-text app :album (if track (track-album track) ""))
    (set-text app :playing (cond (playing "PLAYING") (stopped "STOPPED") (track "PAUSED") (t "STANDBY")))
    (set-text app :mini-track
              (cond ((null track) (source-caption b))
                    ((zerop (length (track-artist track))) (track-title track))
                    (t (format nil "~A / ~A" (track-title track) (track-artist track)))))
    (setf (ui-value (widget app :play)) playing
          (ui-value (widget app :pause)) (and ready (not playing) (not stopped))
          (ui-value (widget app :stop)) stopped
          (ui-value (widget app :mini-play)) playing
          (ui-value (widget app :shuffle)) (deck-shuffle-p b)
          (ui-value (widget app :repeat)) (deck-repeat-p b)
          (ui-value (widget app :like)) (deck-liked-p b)
          (ui-visible-p (widget app :like)) (and rich ready)
          (ui-enabled-p (widget app :like)) (and rich ready)
          (ui-visible-p (widget app :up-next)) rich
          (ui-enabled-p (widget app :log)) ready
          (ui-visible-p (widget app :raise-player)) (and mpris ready))
    (dolist (id '(:prev :play :pause :stop :next :mute :volume :mini-prev :mini-play :mini-next
                  :seek :shuffle :repeat))
      (let ((op (case id (:mini-prev :prev) (:mini-next :next) (:mini-play :play-pause) (:mute :volume) (t id))))
        (setf (ui-enabled-p (widget app id))
              (and ready
                   (cond (mpris (player-allows-p player op))
                         ((eq op :seek) (plusp (track-duration-sec track)))
                         ((member op '(:shuffle :repeat)) rich)
                         (t t))))))
    (when (and (not rich) (eq (drawer-tab app) :up-next)) (set-drawer-tab app :recent))
    (when (or (not ready) (equal "Connecting to player..." (ui-label-text (widget app :notice)))
              (equal (ui-label-text (widget app :notice)) (ui-label-text (widget app :source-info))))
      (message-line app (if ready "" (deck-status b))))
    (set-text app :source-info (deck-status b))
    (setf (ui-node-tooltip (widget app :source-info)) (deck-status b))))

(defclass track-list (ui-vstack) ())

(defclass source-choice (ui-button)
  ((app :initarg :app :reader choice-app)))

(defmethod ui-measure ((n source-choice) w h)
  (declare (ignore w h))
  (values 125 29))

(defmethod ui-render ((n source-choice) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n)) (mid (+ y (floor h 2)))
         (ink (deck-light (choice-app n))) (selected (ui-value n))
         (hovered (or (ui-pressed-p n) (eq (ui-hovered-node root) n)))
         (description (ui-button-hint n)))
    (canvas-fill-rect c x y w h
      (mix-rgba (glass theme) ink (cond (hovered 0.23f0) (selected 0.13f0) (t 0f0))))
    (when selected (paint-glyph c :check (+ x 5) (- mid 8) ink))
    (canvas-draw-text c (ui-label-text n) (+ x 28) (- mid 9)
                      (if selected ink (glass-text theme)) :font :mono-bold)
    (when (>= w (+ 208 (measure-text description :font :mono)))
      (with-widget-clip (c (+ x 199) y (- w 204) h)
        (canvas-draw-text c description (+ x 199) (- mid 9) (glass-detail theme) :font :mono)))))

(defun source-key (app source)
  (multiple-value-bind (label hint)
      (typecase source
        (nyxt-ytm-backend (values "YouTube Music / Nyxt" "Use the Nyxt bridge for likes and queue control."))
        (mpris-cockpit-backend (values "Firefox / MPRIS" "Follow Firefox or the active desktop media player."))
        (mock-audio-deck-backend (values "Local demo" "Try four silent tracks with simulated stereo."))
        (t (values (source-name source) "Select this source.")))
    (register-widget app source
      (make-instance 'source-choice :app app :id source :object source :ptype 'audio-source
                     :text label :hint hint :tooltip hint
                     :on-click (lambda () (choose-source app source :poll))))))

(defun list-pane (app id)
  (let ((items (register-widget app id (make-instance 'track-list :id id :gap 0 :padding 2))))
    (make-instance 'ui-scroll-view :shrink-p t :min-w 60 :min-h 62 :weight 1
                   :auto-hide-p t :children (list items))))

(defun build-drawer (app)
  (let* ((url (register-widget app :url
                (make-instance 'ui-text-input :id :url :weight 1 :min-w 70
                  :tooltip "Enter a search term or YouTube Music URL. Enter opens Nyxt."
                  :action (lambda (n) (declare (ignore n)) (search-ytm app)))))
         (pins (make-instance 'ui-vstack :padding 0 :gap 3
                 :children
                 (list (row url
                            (cap app :search :open "Search Nyxt" (lambda () (search-ytm app))
                                 :width 92 :style :caption :hint "Open YouTube Music search in Nyxt")
                            (cap app :pin :pin "Pin URL" (lambda () (pin-url app))
                                 :width 68 :style :caption :hint "Pin a YouTube Music URL for this session"))
                       (list-pane app :pins))))
         (sources (make-instance 'ui-vstack :padding 0 :gap 2
                    :children
                    (append (mapcar (lambda (s) (source-key app s)) (sources app))
                            (list
                             (row (cap app :open-ytm :open "Open YTM in Nyxt" (lambda () (open-ytm app))
                                       :style :caption :width 142 :hint "Open YouTube Music in Nyxt")
                                  (cap app :raise-player :float "Show player" (lambda () (request-deck app :focus))
                                       :style :caption :width 94)
                                  (lcd app :source-info "" :role nil :font :mono-small))))))
         (pages (register-widget app :pages
                  (make-instance 'ui-deck :weight 1 :selected-index 0
                    :children (list (list-pane app :history) (list-pane app :queue) pins sources)))))
    (flet ((tab (id mark caption width)
             (cap app id mark caption (lambda () (set-drawer-tab app id))
                  :width width :weight 1 :style :caption)))
      (prog1
          (register-widget app :drawer
            (make-instance 'ui-vstack :id :drawer :visible-p nil :weight 1 :gap 4 :padding 5 :raised-p t
              :children
              (list (row (tab :recent :tracks "Recent" 42) (tab :up-next :play "Up next" 42)
                         (tab :pinned :pin "Pinned" 42) (tab :sources :power "Sources" 42)
                         (cap app :log :log "Log" (lambda () (log-selection app (current-track app)))
                              :style :caption :width 50 :hint "Log the current track to today's note")
                         (cap app :close-drawer :close "Close" (lambda () (toggle-drawer app))))
                    pages)))
        (set-drawer-tab app :recent)))))

(defclass source-selector (ui-button)
  ((app :initarg :app :reader selector-app)))

(defmethod ui-render ((n source-selector) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
         (mid (+ y (floor h 2))) (caption (ui-label-text n)) (app (selector-app n))
         (text (cond ((and (< w 192) (equal caption "YouTube Music / Firefox")) "YTM / Firefox")
                     ((and (< w 192) (equal caption "YouTube Music / Nyxt")) "YTM / Nyxt")
                     (t caption)))
         (font (if (< w 244) :mono-small :mono)) (ink (glass-text theme))
         (span (min (- w 20) (+ 28 (measure-text text :font font))))
         (hover (or (ui-pressed-p n) (eq n (ui-hovered-node root)))))
    (when hover
      (canvas-fill-rect c x y w h (mix-rgba (glass theme) ink 0.12f0)))
    (if (uiop:string-prefix-p "YouTube Music" caption)
        (progn
          (canvas-fill-disc c (+ x 10) mid 8 #xff5356ff)
          (paint-glyph c :play (+ x 2) (- mid 8) #xffffffff))
        (paint-glyph c (if (demo-p app) :sleeve :meters) (+ x 2) (- mid 8) (deck-light app)))
    (with-widget-clip (c (+ x 23) y (max 0 (- w 43)) h)
      (canvas-draw-text c text (+ x 24) (- mid (if (eq font :mono) 9 7)) ink :font font))
    (paint-glyph c :down (+ x span) (- mid 8) (if hover (deck-light app) (glass-detail theme)))))

(defclass player-face (ui-container)
  ((app :initarg :app :reader face-app))
  (:default-initargs :id :face :weight 1))

(defmethod ui-measure ((n player-face) w h)
  (let ((preferred (cond ((< w 490) 356) ((< w 570) 325)
                         ((or (< w 700) (and (zerop (ui-weight n)) (< h 550))) 264)
                         (t 303))))
    ;; Reserve a complete source chooser even on a short output. A narrow
    ;; Workbench pane can still scroll when less than the minimum fits.
    (values 268 (if (or (drawer-p (face-app n)) (zerop (ui-weight n)))
                    (min preferred (max (if (< w 570) 256 220) (- h 164)))
                    preferred))))

(defun arrange-keys (app x y w h)
  ;; The wide strip becomes two full-width banks in a narrow split pane.
  (let* ((two (< w 570)) (gap (if (< w 750) 6 10))
         (row-h (if two (floor (- h gap) 2) h))
         (second-y (if two (+ y row-h gap) y))
         (transport-w (if two (floor (* w 63) 100) (floor (* w 34) 100)))
         (mode-x (+ x transport-w gap))
         (mode-w (if two (- w gap transport-w) (floor w 8)))
         (drawers-w (if two transport-w (floor w 4)))
         (drawers-x (if two x (- (+ x w) drawers-w)))
         (volume-x (if two mode-x (+ mode-x mode-w gap)))
         (volume-w (if two mode-w (- drawers-x gap volume-x))))
    (flet ((place (key left top width height)
             (ui-layout (widget app key) left top (max 0 width) (max 0 height))))
      (loop for key in '(:prev :play :pause :stop :next)
            for lo in '(0 19 43 62 81) for hi in '(19 43 62 81 100)
            for a = (floor (* lo transport-w) 100)
            do (place key (+ x a) y (- (floor (* hi transport-w) 100) a) row-h))
      (let ((left (floor mode-w 2)) (half (floor drawers-w 2)))
        (place :shuffle mode-x y left row-h)
        (place :repeat (+ mode-x left) y (- mode-w left) row-h)
        (place :pl drawers-x second-y half row-h)
        (place :visual (+ drawers-x half) second-y (- drawers-w half) row-h))
      (place :volume-bay volume-x second-y volume-w row-h)
      (place :mute (+ 2 volume-x) (+ 2 second-y) 28 (- row-h 4))
      (place :volume (+ volume-x 31) second-y (- volume-w 72) row-h)
      (place :vol-text (+ volume-x volume-w -39) second-y 39 row-h))))

(defun arrange-display (app x y w h)
  (let* ((narrow (< w 490)) (stacked (or narrow (> h (max 260 (floor w 2)))))
         (gap (if (< w 690) 7 12)) (head (if (< h 160) 24 30))
         (tag-y (+ y (floor gap 2)))
         (meter-h (max 38 (min (floor h 3) (max 48 (floor (* h 29) 100)))))
         (meter-y (- (+ y h) gap meter-h))
         (body-y (+ tag-y head)) (room (- meter-y body-y gap))
         (art-w (if stacked (max 0 (min room (floor w 3) (max 78 (- w 250))))
                    (min h (floor (* w 39) 100) (max 96 (- w 356)))))
         (left (if stacked x (+ x art-w 6))) (right (+ x w))
         (inner (+ left gap)) (width (- right inner gap))
         (like (ui-visible-p (widget app :like)))
         (clock-w (cond ((< width 430) 123) ((> meter-h 94) 211) (t 155)))
         (title-x (if stacked (+ inner art-w 6) inner))
         (title-w (- right gap title-x))
         (large (and (> title-w 745) (> h 340)))
         (group-h (min (cond (large 122) (stacked 88) (t 83)) room))
         (group-y (+ body-y (floor (- room group-h) 2)))
         (title-h (if stacked (floor (* group-h 51) 100) (floor (* group-h 58) 100)))
         (title-font (cond ((or narrow (< title-h 26)) '(:mono-bold . 16))
                           ((or (< title-w 480) (< title-h 32)) '(:mono-bold . 20))
                           ((or (< title-w 555) (< title-h 39)) '(:mono-bold . 24))
                           (large '(:mono-bold . 35))
                           (t '(:mono-bold . 28))))
         (info-y (+ group-y title-h))
         (info-h (max 0 (- group-h title-h)))
         (artist (widget app :artist)) (album (widget app :album))
         (both (and (plusp (length (ui-label-text artist))) (plusp (length (ui-label-text album)))))
         (info-font (cond ((or narrow (< info-h 20)) :mono-bold)
                          (large '(:mono-bold . 20)) (t '(:mono-bold . 16))))
         (stack (and stacked both (>= info-h 28)))
         (artist-w (cond ((zerop (length (ui-label-text artist))) 0)
                         ((or stack (not both)) title-w)
                         (t (min (floor (* title-w 54) 100)
                                 (+ 14 (measure-text (ui-label-text artist) :font info-font)))))))
    (flet ((place (key px py pw ph)
             (ui-layout (widget app key) px py (max 0 pw) (max 0 ph))))
      (place :glass left y (- right left) h)
      (place :art (if stacked inner x)
             (if stacked (+ body-y (floor (- room art-w) 2)) (+ y (floor (- h art-w) 2)))
             art-w art-w)
      (place :source inner tag-y (min 365 (- width 97)) head)
      (place :beat (- right gap 96) tag-y 16 head)
      (place :playing (- right gap 80) tag-y 80 head)
      (setf (lcd-font (widget app :ticker)) title-font (lcd-font artist) info-font
            (lcd-font album) (cond ((or narrow (< info-h 20)) :mono)
                                   (large '(:mono . 20)) (t '(:mono . 16))))
      (place :ticker (- title-x 6) group-y (- title-w (if like 26 -6)) title-h)
      (place :like (- right gap 30) group-y 30 title-h)
      (let ((inset (if (or stack (not both)) 0 (+ artist-w 24))))
        (place :artist (- title-x 6) info-y artist-w (if stack (floor info-h 2) info-h))
        (place :slash (+ title-x artist-w -6) info-y (if (plusp inset) 24 0) info-h)
        (place :album (+ title-x inset -6) (if stack (+ info-y (floor info-h 2)) info-y)
               (- title-w inset) (if stack (floor info-h 2) info-h)))
      (place :rule inner (- meter-y (floor gap 2)) width 1)
      (place :clock inner meter-y clock-w (- meter-h 15))
      (place :elapsed (- inner 6) (+ meter-y meter-h -16) (- clock-w 36) 17)
      (place :duration (+ inner clock-w -50) (+ meter-y meter-h -16) 58 17)
      (place :scope (+ inner clock-w gap) (+ meter-y 2) (- width clock-w gap) (- meter-h 2)))))

(defmethod ui-layout ((n player-face) x y w h)
  (let* ((app (face-app n)) (two (< w 570))
         (head (if (< h 270) 26 31))
         (short (< h (if two 315 256)))
         (top (+ y head 6)) (keys (cond (two (if short 64 86)) (short 35) ((< w 700) 42) (t 48)))
         (keys-y (- (+ y h) keys)) (rail (cond (short 24) ((< h 280) 30) (t 36)))
         (dock (ui-visible-p (widget app :dock-amp)))
         (col-w (if (< w 400) 31 107)) (shade-x (+ x w -32))
         (dock-x (- shade-x (if dock 38 0))) (col-x (- dock-x col-w 6))
         (brand (if (< w 430) 104 135)))
    (ui-layout (widget app :brand) x y brand head)
    (ui-layout (widget app :notice) (+ x brand 6) y (max 0 (- col-x x brand 14)) head)
    (ui-layout (widget app :col) col-x (+ y 2) col-w (- head 4))
    (ui-layout (widget app :dock-amp) dock-x (+ y 2) 32 (- head 4))
    (ui-layout (widget app :shade) shade-x (+ y 2) 32 (- head 4))
    (arrange-display app x top w (max 0 (- keys-y top rail)))
    (ui-layout (widget app :seek) x (- keys-y rail) w rail)
    (arrange-keys app x keys-y w keys)))

(defclass face-detail (ui-node) ())

(defmethod ui-render ((n face-detail) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root))
         (w (ui-w n)) (h (ui-h n)) (r (theme-chrome-ramp theme))
         (hi (bevel-ramp-hi r)) (lo (bevel-ramp-lo r)))
    (ecase (ui-id n)
      (:brand
       (let* ((mid (+ y (floor h 2))) (side (min 26 (- h 2))) (top (- mid (floor side 2))))
         (paint-bevel c x top side side #xffcb75ff hi lo :bevel 1 :sunken-p t)
         (paint-glyph c :lambda (+ x (floor (- side 16) 2)) (- mid 8) #x132133ff)
         (canvas-draw-text c "LispAmp" (+ x side 8) (- mid (if (< w 120) 11 14))
                           (bevel-ramp-fg r) :font (if (< w 120) '(:mono-bold . 16) '(:mono-bold . 22)))))
      (:rule (canvas-fill-rect c x y w 1 (mix-rgba (glass theme) (glass-detail theme) 0.29f0)))
      ((:glass :volume-bay)
       (paint-bevel c x y w h (glass theme) hi lo :bevel 2 :sunken-p t)))))

(defclass header-message (lcd-text) ())

(defmethod ui-render ((n header-message) c theme root)
  (if (plusp (length (ui-label-text n)))
      (call-next-method)
      (let* ((r (theme-chrome-ramp theme)) (x (ui-draw-x n root))
             (y (+ (ui-draw-y n root) (floor (ui-h n) 2) -5)))
        (dotimes (i 3)
          (canvas-fill-rect c x y (ui-w n) 1 (bevel-ramp-lo r))
          (canvas-fill-rect c x (1+ y) (ui-w n) 1 (bevel-ramp-hi r))
          (incf y 4)))))

(defun build-face (app)
  (flet ((detail (id) (register-widget app id (make-instance 'face-detail :id id)))
         (fader (id high hint action)
           (register-widget app id (make-instance 'player-fader :app app :id id :max high
                                      :action action :tooltip hint))))
    (register-widget app :face
      (make-instance 'player-face :app app :children
        (list
         (detail :brand)
         (register-widget app :notice
           (make-instance 'header-message :app app :id :notice :text "" :font :mono-small :role nil))
         (cap app :col :paint (palette-name app) (lambda () (cycle-palette app))
              :hint "Cycle display colors (C)" :style :caption :font :mono-small)
         (cap app :dock-amp :dock "Dock in Workbench" (lambda () (dock-from-deck app)))
         (cap app :shade :shade "Shade (S)" (lambda () (toggle-shade app)))
         (detail :glass)
         (register-widget app :art
           (make-instance 'vinyl-bay :app app :id :art :tooltip "Open cover in Image Viewer"
             :on-click (lambda ()
                         (when (album-art app)
                           (invoke-command 'generix.image-studio:open-image-viewer (album-art app))))))
         (register-widget app :source
           (make-instance 'source-selector :app app :id :source :text ""
             :hint "Choose playback source" :tooltip "Choose playback source"
             :on-click (lambda ()
                         (if (and (drawer-p app) (eq (drawer-tab app) :sources))
                             (toggle-drawer app) (select-drawer-page app :sources)))))
         (register-widget app :beat (make-instance 'beat-light :id :beat :app app))
         (lcd app :playing "STANDBY" :font :mono-bold :role :state)
         (lcd app :ticker "" :role :display)
         (cap app :like :heart "Like" (lambda () (request-deck app :like))
              :style :glass :alt :liked :hint "Toggle Like")
         (lcd app :artist "" :role :accent)
         (lcd app :slash "/" :role :detail)
         (lcd app :album "" :role :detail)
         (detail :rule)
         (register-widget app :clock
           (make-instance 'deck-clock :app app :id :clock :text "00:00" :tooltip "Elapsed / remaining"
             :on-click (lambda ()
                         (setf (remaining-p app) (not (remaining-p app)))
                         (refresh-clock app t))))
         (lcd app :elapsed "ELAPSED" :role :detail :font :mono-small)
         (lcd app :duration "00:00" :role :detail :font :mono-small)
         (make-scope app :scope)
         (fader :seek 1000 "Seek"
           (lambda (n)
             (when (current-track app)
               (request-deck app :seek (* (/ (ui-value n) 1000f0)
                                          (track-duration-sec (current-track app)))))))
         (transport-key app :prev "Previous (P)")
         (transport-key app :play "Play (Space toggles)")
         (transport-key app :pause "Pause")
         (transport-key app :stop "Stop")
         (transport-key app :next "Next (N)")
         (transport-key app :shuffle "Shuffle" :toggle)
         (transport-key app :repeat "Repeat" :toggle)
         (detail :volume-bay)
         (cap app :mute :volume "Mute / restore (M)" (lambda () (toggle-mute app)) :style :glass :alt :mute)
         (fader :volume 100 "Volume (+ / -)"
           (lambda (n) (request-deck app :volume (/ (ui-value n) 100f0))))
         (lcd app :vol-text "" :role :counter :font :mono-bold)
         (cap app :pl :tracks "Tracks" (lambda () (toggle-drawer app))
              :style :caption :hint "Recent, queue, pinned and sources (L)")
         (cap app :visual :visual "Visuals" (lambda () (toggle-visual app))
              :style :caption :hint "Show GLisp and Afterimage (G)"))))))

(defun build-main (app)
  (register-widget app :main
    (make-instance 'ui-vstack :id :main :padding 9 :gap 7 :raised-p t
      :children (list (build-face app) (build-drawer app)))))

(defclass shade-strip (ui-hstack) ())
(defmethod ui-render :before ((n shade-strip) c theme root)
  (canvas-fill-rect c (ui-draw-x n root) (ui-draw-y n root) (ui-w n) (ui-h n) (glass theme)))

(defmethod ui-measure ((n ui-spectrum-scope) w h)
  (declare (ignore w h))
  (if (eq (ui-id n) :mini-scope) (values 64 20) (values 160 52)))

(defun build-mini (app)
  (register-widget app :mini
    (make-instance 'shade-strip :id :mini :visible-p nil :padding 2 :gap 2
      :children
      (list (cap app :mini-open :lambda "Expand player" (lambda () (toggle-shade app)))
            (lcd app :mini-track "" :role :display :width 45 :weight 1)
            (lcd app :mini-time "00:00" :role :accent :width 80 :weight 0 :font :mono-bold)
            (make-scope app :mini-scope)
            (cap app :mini-prev :prev "Previous" (lambda () (request-deck app :prev)))
            (cap app :mini-play :play "Play / pause" (lambda () (request-deck app :play-pause)) :alt :pause)
            (cap app :mini-next :next "Next" (lambda () (request-deck app :next)))
            (cap app :unshade :expand "Expand (S)" (lambda () (toggle-shade app)))))))

;;; Short, typed rows. Text is clipped independently from the action,
;;; artist and duration so a long title never pushes Log out of reach.
(defmethod ui-render :before ((n track-list) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)))
    (canvas-fill-rect c x y (ui-w n) (ui-h n) (glass theme))
    (unless (ui-children n)
      (canvas-draw-text c (if (eq :history (ui-id n)) "No recent tracks" "No visible tracks in the queue")
                        (+ x 10) (+ y 8) (glass-detail theme) :font :mono))))

(defmethod ui-render ((n track-chip) c theme root)
  (let* ((app (chip-app n)) (obj (ui-object n)) (pin (typep obj 'audio-bookmark))
         (current (and (not pin) (same-track-p obj (current-track app))))
         (title (if pin (bookmark-label obj) (track-title obj)))
         (artist (unless pin (track-artist obj)))
         (x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n)) (h (ui-h n))
         (base (glass theme)) (fg (glass-text theme)) (mid (+ y (floor h 2)))
         (sky (glass-detail theme)) (ink (deck-light app))
         (right (- (+ x w) 6)) (duration (length-label n))
         (meta (- right (if duration 54 0)))
         (author-width (if (and (> w 340) (plusp (length artist)))
                           (min (floor w 3) (measure-text artist :font :mono)) 0))
         (hover (or (eq n (ui-hovered-node root)) (ui-pressed-p n))))
    (when (or current hover)
      (canvas-fill-rect c x y w h (mix-rgba base ink (if hover 0.18f0 0.08f0))))
    (paint-glyph c (cond (pin :pin) (current :meters) ((typep n 'history-chip) :sleeve) (t :play))
                 (+ x 6) (- mid 8) ink)
    (with-widget-clip (c (+ x 27) y (max 0 (- meta author-width x 38)) h)
      (canvas-draw-text c title (+ x 27) (- mid 9) (if current ink fg) :font :mono))
    (when (plusp author-width)
      (with-widget-clip (c (- meta author-width) y author-width h)
        (canvas-draw-text c artist (- meta author-width) (- mid 9) sky :font :mono)))
    (when duration
      (canvas-draw-text c duration (- right 42) (- mid 9) sky :font :mono))
    (canvas-fill-rect c x (+ y h -1) w 1 (mix-rgba base sky 0.18f0))))
