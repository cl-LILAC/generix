(in-package #:generix.lispamp)

(defparameter *ytm-home* "https://music.youtube.com/")
(defparameter *nyxt-offline* "Nyxt not connected | Choose Sources, then Open YTM in Nyxt")

(defun ytm-url-p (url)
  (and (stringp url) (<= (length url) 4096)
       (or (equal url "https://music.youtube.com") (uiop:string-prefix-p *ytm-home* url))
       (every (lambda (c) (and (> (char-code c) 32) (char/= c #\\))) url)))

(defun ytm-search-url (input)
  "Keep official YTM locations intact. Encode search terms as UTF-8, including literal + and &."
  (let ((text (string-trim '(#\Space #\Tab) input)))
    (cond ((zerop (length text)) nil)
          ((ytm-url-p text) text)
          (t (with-output-to-string (out)
               (write-string "https://music.youtube.com/search?q=" out)
               (loop for b across (sb-ext:string-to-octets text :external-format :utf-8)
                     do (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (find (code-char b) "-._~"))
                            (write-char (code-char b) out)
                            (format out "%~2,'0X" b))))))))

(defun default-bookmarks ()
  (list (make-audio-bookmark :label "Synthwave mixes" :kind :mix
                             :url "https://music.youtube.com/search?q=synthwave+mix")
        (make-audio-bookmark :label "Liked Music" :url "https://music.youtube.com/playlist?list=LM")
        (make-audio-bookmark :label "Library / Playlists" :kind :library
                             :url "https://music.youtube.com/library/playlists")
        (make-audio-bookmark :label "Explore" :kind :browse :url "https://music.youtube.com/explore")))

(defun clean-text (value &optional (limit 512))
  (if (stringp value)
      (substitute-if #\Space (lambda (ch) (< (char-code ch) 32))
                     (subseq value 0 (min (length value) limit)))
      ""))

(defun seconds-value (n)
  (if (realp n) (min 1e9 (max 0 n)) 0))

(defun fraction (n) (float (max 0 (min 1 n)) 1f0))

(defgeneric send-control (backend op argument))

(defmethod deck-play-pause ((b audio-source)) (send-control b :play-pause nil))
(defmethod deck-play ((b audio-source)) (send-control b :play nil))
(defmethod deck-pause ((b audio-source)) (send-control b :pause nil))
(defmethod deck-stop ((b audio-source)) (send-control b :stop nil))
(defmethod deck-prev ((b audio-source)) (send-control b :prev nil))
(defmethod deck-next ((b audio-source)) (send-control b :next nil))
(defun note-user-volume (b value)
  "Optimistically record a user-requested volume and lock out stale in-flight polls."
  (let ((v (fraction value)))
    (when (plusp (deck-volume b)) (setf (last-audible-volume b) (deck-volume b)))
    (setf (deck-volume b) v
          (deck-desired-volume b) v
          (deck-volume-lock-until b) (+ (get-internal-real-time) (* 2 internal-time-units-per-second))
          (deck-track-reapply-count b) 0)
    (incf (deck-volume-generation b))
    v))

(defun track-transition-p (prev next)
  (and next
       (or (null prev)
           (not (equal (track-title prev) (track-title next)))
           (not (equal (track-artist prev) (track-artist next))))))

(defun sync-polled-volume (b volume start-gen track-changed-p &key reapply-fn)
  "Reconcile a polled backend VOLUME against user-requested volume and track transitions."
  (let* ((now (get-internal-real-time))
         (desired (deck-desired-volume b))
         (gen-changed-p (/= start-gen (deck-volume-generation b))))
    (when track-changed-p
      (setf (deck-track-change-grace-until b) (+ now (* 5 internal-time-units-per-second))
            (deck-track-reapply-count b) 0))
    (cond
      ;; An explicit user volume change happened while this poll was in flight.
      (gen-changed-p (deck-volume b))
      ((null volume) (deck-volume b))
      ;; Within the post-adjustment lock window, ignore stale player readings.
      ((and desired (< now (deck-volume-lock-until b)))
       (if (<= (abs (- volume desired)) 0.02f0)
           (setf (deck-volume b) volume)
           (deck-volume b)))
      ;; Player unexpectedly snapped volume to 100% on or right after a track transition.
      ((and desired (< desired 0.95f0) (>= volume 0.99f0)
            (or track-changed-p (< now (deck-track-change-grace-until b)))
            (< (deck-track-reapply-count b) 2))
       (incf (deck-track-reapply-count b))
       (setf (deck-volume b) desired
             (deck-volume-lock-until b) (+ now (* 2 internal-time-units-per-second)))
       (when reapply-fn (funcall reapply-fn desired))
       desired)
      ;; Otherwise accept the backend's volume (e.g., deliberate mid-track browser change).
      (t
       (when (and (zerop volume) (plusp (deck-volume b)))
         (setf (last-audible-volume b) (deck-volume b)))
       (when desired
         (setf (deck-desired-volume b) volume))
       (setf (deck-volume b) volume)))))

(defmethod deck-seek ((b audio-source) seconds) (send-control b :seek (seconds-value seconds)))
(defmethod deck-set-volume ((b audio-source) fraction)
  (let ((v (fraction fraction)))
    (unless (and (eql v (deck-desired-volume b))
                 (< (get-internal-real-time) (deck-volume-lock-until b)))
      (note-user-volume b v))
    (send-control b :volume v)))
(defmethod deck-toggle-shuffle ((b audio-source)) (send-control b :shuffle nil))
(defmethod deck-toggle-repeat ((b audio-source)) (send-control b :repeat nil))
(defmethod deck-toggle-like ((b audio-source)) (send-control b :like nil))
(defmethod deck-jump ((b audio-source) (track audio-track))
  ;; A queued click may arrive after playback has already advanced.
  (when (find-if (lambda (current)
                   (and (eql (track-queue-index current) (track-queue-index track))
                        (equal (track-title current) (track-title track))))
                 (deck-queue b))
    (send-control b :jump track)))
(defmethod deck-focus-surface ((b audio-source)) (send-control b :focus nil))
(defmethod deck-open-bookmark ((b audio-source) (mark audio-bookmark))
  (when (ytm-url-p (bookmark-url mark)) (send-control b :open (bookmark-url mark))))

;;; Nyxt. The socket returns a printed list of strings. Avoid DECODE-REPLY's
;;; fixed Browser Desk vocabulary, retaining its bounded, data-only reader.
(defclass nyxt-ytm-backend (audio-source)
  ((transport :initarg :transport :initform nyxt:*nyxt-transport* :reader ytm-transport)
   (endpoint :initarg :endpoint :initform (nyxt::endpoint) :reader ytm-endpoint)
   (timeout :initarg :timeout :initform nyxt:*nyxt-timeout* :reader ytm-timeout))
  (:default-initargs :name "NYXT · YTM")
  (:documentation "Control a pinned YouTube Music buffer through the Nyxt socket."))

(defun artwork-area (sizes)
  (or (when (stringp sizes)
        (loop for size in (uiop:split-string sizes :separator '(#\Space))
              for x = (position #\x size :test #'char-equal)
              maximize (or (and x (< (length size) 16)
                                (ignore-errors (* (parse-integer size :end x)
                                                  (parse-integer size :start (1+ x))))) 0)))
      0))

(defun best-art-url (entries)
  ;; Prefer the largest known area. Equal or missing sizes favor the last entry.
  (when (typep entries 'simple-vector)
    (loop with best = -1 with url
          for item across entries for src = (json:json-field item "src")
          for area = (artwork-area (json:json-field item "sizes"))
          when (and (stringp src) (<= 1 (length src) 4096) (>= area best))
            do (setf url src best area)
          finally (return url))))

;; Queue rows expose a time label, not the media element's numeric
;; duration. Ignore missing, live or malformed labels.
(defun queue-duration (value)
  (cond ((realp value) (seconds-value value))
        ((and (stringp value) (<= 4 (length value) 9))
         (let ((fields (uiop:split-string value :separator '(#\:))))
           (if (and (<= 2 (length fields) 3)
                    (every (lambda (f) (and (plusp (length f)) (every #'digit-char-p f))) fields)
                    (every (lambda (f) (and (= 2 (length f)) (< (parse-integer f) 60))) (cdr fields)))
               (loop with total = 0 for f in fields do (setf total (+ (* 60 total) (parse-integer f)))
                     finally (return total))
               0)))
        (t 0)))

(defun parse-queue (rows)
  (when (typep rows 'simple-vector)
    (loop for row across rows repeat 24
          for index = (json:json-field row "index") for title = (clean-text (json:json-field row "title"))
          when (and (typep index '(integer 0 65535)) (plusp (length title)))
            collect (make-audio-track :title title :artist (clean-text (json:json-field row "artist"))
                                      :duration-sec (queue-duration (json:json-field row "duration"))
                                      :queue-index index :source-name "NYXT · YTM"))))

(defun parse-nyxt-media-json (json)
  "Return track, volume, Like state and visible queue. No media element means the player isn't ready."
  (let ((object (generix.json:parse-json json)))
    (flet ((field (name) (generix.json:json-field object name)))
      (when (member (field "paused") '(t :false))
        (let ((art (or (best-art-url (field "artwork")) (field "artUrl"))) (volume (field "volume")))
          (values (make-audio-track :title (clean-text (field "title"))
                                    :artist (clean-text (field "artist"))
                                    :album (clean-text (field "album"))
                                    :duration-sec (seconds-value (field "duration"))
                                    :position-sec (seconds-value (field "currentTime"))
                                    :playing-p (eq :false (field "paused"))
                                    :source-name "NYXT · YTM"
                                    :art-url (when (stringp art) (clean-text art 4096)))
                  (when (realp volume) (fraction volume))
                  (or (eq t (field "liked")) (equal "true" (field "liked")))
                  (parse-queue (field "queue"))))))))

(defmethod deck-like-available-p ((b nyxt-ytm-backend)) t)

;; Static Parenscript is compiled by Nyxt in the selected buffer. Do not
;; evaluate strings obtained from a player. No HTTP requests or media URLs.
(defparameter *like-selector*
  "ytmusic-player-bar ytmusic-like-button-renderer #button-shape-like button[aria-pressed], ytmusic-player-bar ytmusic-like-button-renderer .like button[aria-pressed], ytmusic-player-bar #like-button[aria-pressed], ytmusic-player-bar ytmusic-like-button-renderer button[aria-pressed]")
(defparameter *queue-selector*
  "ytmusic-player-queue ytmusic-player-queue-item, ytmusic-player-queue ytmusic-responsive-list-item-renderer")
(defparameter *media-read-form*
  (format nil "(nyxt:ps-eval :buffer b
     (let* ((m (ps:chain document (query-selector \"video, audio\")))
            (mp (or (ps:chain document (get-element-by-id \"movie_player\"))
                    (let ((yp (ps:chain document (query-selector \"ytmusic-player\"))))
                      (and yp (or (ps:@ yp player-api_)
                                  (and (ps:@ yp get-player) (ps:chain yp (get-player))))))))
            (vol (cond ((and mp (ps:@ mp is-muted) (ps:chain mp (is-muted))) 0)
                       ((and mp (ps:@ mp get-volume)) (/ (ps:chain mp (get-volume)) 100.0))
                       ((and m (ps:@ m muted)) 0)
                       (m (ps:@ m volume))
                       (t nil)))
            (s (ps:@ navigator media-session)) (d (and s (ps:@ s metadata)))
            (like (ps:chain document (query-selector ~S)))
            (rows (ps:chain document (query-selector-all ~S))) (queue (array)))
       (ps:chain rows
         (for-each (lambda (row index)
           (cond ((or (ps:chain row (has-attribute \"selected\"))
                      (equal (ps:chain row (get-attribute \"aria-current\")) \"true\"))
                  (setf (ps:@ queue length) 0))
                 ((and (< (ps:@ queue length) 24) (> (ps:chain row (get-client-rects) length) 0))
                  (let ((name (ps:chain row (query-selector \".song-title, .title\")))
                        (artist (ps:chain row (query-selector \".byline, .subtitle\")))
                        (duration (ps:chain row (query-selector \".duration, .song-duration\"))))
                    (when name
                      (ps:chain queue (push (ps:create \"index\" index
                        \"title\" (ps:chain name text-content (trim) (slice 0 512))
                        \"duration\" (and duration (ps:chain duration text-content (trim) (slice 0 10)))
                        \"artist\" (and artist (ps:chain artist text-content (trim) (slice 0 512)))))))))))))
       (ps:chain (aref window \"JSON\")
         (stringify (ps:create \"title\" (or (and d (ps:@ d title)) (ps:@ document title))
                               \"artist\" (and d (ps:@ d artist)) \"album\" (and d (ps:@ d album))
                               \"artwork\" (and d (ps:@ d artwork))
                               \"liked\" (and like (ps:chain like (get-attribute \"aria-pressed\")))
                               \"queue\" queue
                               \"currentTime\" (and m (ps:@ m current-time))
                               \"duration\" (and m (ps:@ m duration))
                               \"paused\" (and m (ps:@ m paused))
                               \"volume\" vol)))))"
          *like-selector* *queue-selector*))

(defun media-control-form (op arg)
  (let ((form
          (case op
            (:jump
             (format nil "(let* ((row (aref (ps:chain document (query-selector-all ~S)) ~D))
                                 (name (and row (ps:chain row (query-selector \".song-title, .title\")))))
                            (when (and name (equal (ps:chain name text-content (trim) (slice 0 512)) ~A))
                              (ps:chain name (click))))"
                     *queue-selector* (track-queue-index arg) (nyxt::literal (track-title arg))))
            (:play "(ps:chain m (play))")
            (:pause "(ps:chain m (pause))")
            (:play-pause "(if (ps:@ m paused) (ps:chain m (play)) (ps:chain m (pause)))")
            (:stop "(progn (ps:chain m (pause)) (setf (ps:@ m current-time) 0))")
            (:seek (format nil "(setf (ps:@ m current-time) ~,3F)" arg))
            (:volume
             (let ((pct (round (* 100 arg))))
               (format nil "(let* ((vol ~,3F) (pct ~D)
                                   (mp (or (ps:chain document (get-element-by-id \"movie_player\"))
                                           (let ((yp (ps:chain document (query-selector \"ytmusic-player\"))))
                                             (and yp (or (ps:@ yp player-api_)
                                                         (and (ps:@ yp get-player) (ps:chain yp (get-player))))))))
                                   (sl (ps:chain document (query-selector \"ytmusic-player-bar #volume-slider, ytmusic-player-bar tp-yt-paper-slider#volume-slider\"))))
                              (when (and mp (ps:@ mp set-volume))
                                (ps:chain mp (set-volume pct))
                                (if (> vol 0)
                                    (when (and (ps:@ mp is-muted) (ps:chain mp (is-muted)) (ps:@ mp un-mute))
                                      (ps:chain mp (un-mute)))
                                    (when (ps:@ mp mute)
                                      (ps:chain mp (mute)))))
                              (when sl
                                (setf (ps:@ sl value) pct))
                              (setf (ps:@ m volume) vol
                                    (ps:@ m muted) (<= vol 0)))"
                       arg pct)))
            (otherwise
             (let ((selector (ecase op
                               (:like *like-selector*)
                               (:prev "ytmusic-player-bar .previous-button")
                               (:next "ytmusic-player-bar .next-button")
                               (:shuffle "ytmusic-player-bar .shuffle, ytmusic-player-bar .shuffle-button")
                               (:repeat "ytmusic-player-bar .repeat, ytmusic-player-bar .repeat-button"))))
               (format nil "(let ((el (ps:chain document (query-selector ~S))))
                              (when el (ps:chain el (click))))" selector))))))
    (format nil "(nyxt:ps-eval :buffer b
                   (let ((m (ps:chain document (query-selector \"video, audio\"))))
                     (when m ~A) 1))" form)))

(defun ytm-source-form (op arg)
  ;; Pin by object identity in NYXT-USER. Ignore closed buffers and buffers
  ;; that navigated off the exact music.youtube.com origin.
  (let* ((focus (member op '(:open :focus)))
         (url (nyxt::literal (if (eq op :open) arg *ytm-home*))))
    (nyxt::browser-source
     (format nil
       "(let* ((pin (intern \"*GENERIX-LISPAMP-BUFFER*\" :nyxt-user))
               (eligible (remove-if-not
                 (lambda (item)
                   (let ((u (ignore-errors (nyxt::render-url (nyxt::url item)))))
                     (and (stringp u) (uiop:string-prefix-p \"https://music.youtube.com/\" u))))
                 (nyxt::buffer-list)))
               (b (or (and (boundp pin) (find (symbol-value pin) eligible))
                      (find current eligible) (first eligible))))
           ~A
           (when b (setf (symbol-value pin) b))
           ~A)"
       (if focus
           (format nil "(if b (progn (nyxt::set-current-buffer b) ~A)
                          (setf b (nyxt::make-buffer-focus :url ~A)))"
                   (if (eq op :open) (format nil "(nyxt:ffi-buffer-load b (quri:uri ~A))" url) "nil")
                   url)
           "")
       (cond (focus "(list \"ok\")")
             ((eq op :poll)
              (format nil "(if b (list \"media\" ~A) (list \"missing\"))" *media-read-form*))
             (t (format nil "(if b (progn ~A (list \"ok\")) (list \"missing\"))"
                        (media-control-form op arg))))))))

(defun ytm-exchange (b op &optional arg)
  (let ((nyxt:*nyxt-timeout* (ytm-timeout b)))
    (handler-case
        (sb-ext:with-timeout nyxt:*nyxt-timeout*
          (nyxt::parse-reply
           (funcall (ytm-transport b) (ytm-endpoint b) :lispamp (ytm-source-form op arg))))
      (sb-ext:timeout () nil)
      (error () nil))))

(defmethod deck-poll-state ((b nyxt-ytm-backend))
  (let ((prev-track (deck-track b))
        (start-gen (deck-volume-generation b))
        (reply (ytm-exchange b :poll)))
    (multiple-value-bind (track volume liked queue)
        (when (and (listp reply) (equal (first reply) "media") (stringp (second reply)))
          (ignore-errors (parse-nyxt-media-json (second reply))))
      (sync-polled-volume b volume start-gen (track-transition-p prev-track track)
                          :reapply-fn (lambda (v) (send-control b :volume v)))
      (setf (deck-liked-p b) liked (deck-queue b) queue
            (deck-status b) (cond ((null reply) *nyxt-offline*)
                                  ((equal reply '("missing")) "Open YTM in Nyxt to start listening")
                                  ((null track) "Waiting for the YouTube Music player")
                                  (t "YouTube Music"))
            (deck-track b) track))))

(defun raise-ytm ()
  (nyxt::focus-nyxt-window)
  (nyxt:refresh-nyxt))

(defmethod send-control ((b nyxt-ytm-backend) op arg)
  (let ((reply (ytm-exchange b op arg)))
    (cond ((equal reply '("ok"))
           (case op
             ((:focus :open) (agent:post-to-desktop 'raise-ytm))
             (:shuffle (setf (deck-shuffle-p b) (not (deck-shuffle-p b))))
             (:repeat (setf (deck-repeat-p b) (not (deck-repeat-p b)))))
           t)
          ((and (member op '(:open :focus)) (eq (ytm-transport b) 'nyxt::socket-transport)
                (not (consp (ytm-endpoint b))) (not (nyxt::bridge-socket-p (ytm-endpoint b)))
                (find-executable-in-path "nyxt"))
           ;; Only an explicit open/focus gesture may start the browser.
           (ignore-errors (uiop:launch-program (list "nyxt" (or arg *ytm-home*))
                                               :input nil :output nil :error-output nil)))
          (t (setf (deck-status b) *nyxt-offline*) nil))))

;;; Both readers publish the same snapshot. Keep the exact service and track
;;; path with a busctl result so controls never need to guess their target.
(defstruct mpris-player instance track volume shuffle repeat ytm-p service track-id)

;; Live updates can inherit a selected 0.3 player. Keep its layout readable
;; until the next poll supplies authoritative status and capability flags.
(defstruct (reported-player (:include mpris-player)) status denied)

(defun player-allows-p (player op)
  (when player
    (let ((denied (and (reported-player-p player) (reported-player-denied player))))
      (and (not (member :all denied))
           (not (member (if (eq op :play-pause)
                            (if (track-playing-p (mpris-player-track player)) :pause :play)
                            op)
                        denied))
           (case op
             (:volume (numberp (mpris-player-volume player)))
             (:seek (and (plusp (track-duration-sec (mpris-player-track player)))
                         (or (null (mpris-player-service player)) (not (null (mpris-player-track-id player))))))
             (:shuffle (not (eq :unavailable (mpris-player-shuffle player))))
             (:repeat (not (eq :unavailable (mpris-player-repeat player))))
             (t t))))))

(defun run-player-command (argv &rest options)
  (when (find-executable-in-path (first argv))
    (apply #'async:run-bounded-command argv options)))

(defvar *player-runner* #'run-player-command)

(defparameter *browser-mpris-tokens*
  '("firefox" "librewolf" "waterfox" "zen" "floorp" "chromium" "chrome"
    "brave" "vivaldi" "edge" "opera" "epiphany" "webkit"))

(defun browser-instance-token (instance)
  (when (stringp instance)
    (let ((lower (string-downcase instance)))
      (find-if (lambda (tok) (search tok lower)) *browser-mpris-tokens*))))

(defun browser-mpris-player-p (player)
  (and player
       (or (mpris-player-ytm-p player)
           (not (null (browser-instance-token (mpris-player-instance player)))))))

(defun firefox-mpris-player-p (player)
  (and player
       (stringp (mpris-player-instance player))
       (not (null (search "firefox" (mpris-player-instance player) :test #'char-equal)))))

(defclass mpris-cockpit-backend (audio-source)
  ((selected :initform nil :accessor selected-player)
   (runner :initarg :runner :initform *player-runner* :reader player-runner)
   (pw-runner :initarg :pw-runner :initform :default :reader player-pw-runner)
   (like-bridge :initarg :like-bridge :initform :default :reader player-like-bridge)
   (like-available-p :initform nil :accessor deck-like-available-p)
   (like-checked-until :initform 0 :accessor player-like-checked-until)
   (stream-id :initform nil :accessor player-stream-id)
   (stream-pid :initform nil :accessor player-stream-pid)
   (stream-service :initform nil :accessor player-stream-service)
   (stream-checked-until :initform 0 :accessor player-stream-checked-until)
   (stream-volume-pending-p :initform nil :accessor stream-volume-pending-p)
   (raw-mpris-volume :initform nil :accessor raw-mpris-volume))
  (:default-initargs :name "MPRIS")
  (:documentation "Follow and control a session MPRIS player via playerctl or busctl."))

(defun effective-like-bridge (b)
  (let ((bridge (player-like-bridge b)))
    (cond
      ((functionp bridge) bridge)
      ((and (eq bridge :default) (eq (player-runner b) *player-runner*))
       (lambda (op)
         (let* ((pkg (find-package :generix.firefox-bridge))
                (sym (and pkg (find-symbol (ecase op
                                             (:state "FIREFOX-YTM-LIKE-STATE")
                                             (:toggle "FIREFOX-YTM-TOGGLE-LIKE"))
                                           pkg))))
           (when (and sym (fboundp sym))
             (ignore-errors (funcall sym :timeout 1))))))
      (t nil))))

(defun query-firefox-like (b op)
  (let ((bridge (effective-like-bridge b)))
    (when bridge
      (ignore-errors (funcall bridge op)))))

(defun sync-firefox-like (b player &key force)
  (if (and player (firefox-mpris-player-p player) (effective-like-bridge b))
      (let ((now (get-internal-real-time)))
        (when (or force (>= now (player-like-checked-until b)))
          (setf (player-like-checked-until b) (+ now (* 3 internal-time-units-per-second)))
          (let ((state (query-firefox-like b :state)))
            (cond ((eq state :liked)
                   (setf (deck-like-available-p b) t (deck-liked-p b) t))
                  ((eq state :unliked)
                   (setf (deck-like-available-p b) t (deck-liked-p b) nil))
                  (t
                   (setf (deck-like-available-p b) nil (deck-liked-p b) nil))))))
      (setf (deck-like-available-p b) nil (deck-liked-p b) nil)))

(defun effective-pw-runner (b)
  (let ((r (player-pw-runner b)))
    (if (eq r :default)
        (when (eq (player-runner b) *player-runner*) *player-runner*)
        r)))

(defun pw-command (b argv &optional (output-limit 65536))
  (let ((runner (effective-pw-runner b)))
    (when runner
      (ignore-errors
        (multiple-value-bind (stdout stderr code truncated)
            (funcall runner argv :timeout 1 :output-limit output-limit)
          (declare (ignore stderr))
          (when (and (eql 0 code) (not truncated)) stdout))))))

(defun player-instance (b)
  (when (selected-player b) (mpris-player-instance (selected-player b))))

(defmethod deck-toggle-like ((b mpris-cockpit-backend))
  (let ((player (selected-player b)))
    (when (and player (firefox-mpris-player-p player))
      (let ((state (query-firefox-like b :toggle)))
        (when (member state '(:liked :unliked))
          (setf (deck-like-available-p b) t
                (deck-liked-p b) (eq state :liked)
                (player-like-checked-until b)
                (+ (get-internal-real-time) (* 3 internal-time-units-per-second)))
          t)))))

(defun player-command (b argv)
  (ignore-errors
    (multiple-value-bind (stdout stderr code truncated)
        (funcall (player-runner b) argv :timeout 1 :output-limit 65536)
      (declare (ignore stderr))
      (when (and (eql 0 code) (not truncated)) stdout))))

(defun mpris-seconds (microseconds)
  (if (realp microseconds) (float (seconds-value (/ microseconds 1000000)) 1f0) 0f0))

(defun mpris-snapshot (instance status &key artist title album position duration volume
                                          art shuffle repeat url service track-id denied)
  (when (and (plusp (length instance))
             (member status '("Playing" "Paused" "Stopped") :test #'equal))
    (make-reported-player :status status :denied denied
     :instance instance :service service :track-id track-id :ytm-p (ytm-url-p url)
     :volume (when (and (realp volume) (>= volume 0)) (fraction volume))
     :shuffle shuffle :repeat repeat
     :track (make-audio-track :source-name "MPRIS" :artist (clean-text artist)
                              :title (clean-text title) :album (clean-text album)
                              :art-url (when (stringp art) (clean-text art 4096))
                              :playing-p (equal status "Playing")
                              :position-sec (mpris-seconds position)
                              :duration-sec (mpris-seconds duration)))))

;;; playerctl queries all players in one process. Delimit fields with US.
(defparameter *player-format*
  (with-output-to-string (out)
    (loop for key in '("playerInstance" "status" "artist" "title" "album" "position"
                       "mpris:length" "volume" "mpris:artUrl" "shuffle" "loop" "xesam:url")
          for i from 0 do (unless (zerop i) (write-char (code-char 31) out))
                          (format out "{{~A}}" key))))

(defun player-number (s)
  (ignore-errors (let ((n (json:parse-json s))) (when (realp n) n))))

;; A missing optional MPRIS property is different from a switch set to
;; Off. Keep that distinction on the private snapshot only.
(defun switch-state (value yes no)
  (cond ((member value yes :test #'equalp) t)
        ((member value no :test #'equalp) nil)
        (t :unavailable)))

(defun playerctl-players (b)
  (let ((text (player-command b (list "playerctl" "--all-players" "metadata" "--format" *player-format*))))
    (when text
      (loop for line in (uiop:split-string text :separator '(#\Newline))
            for row = (uiop:split-string line :separator (list (code-char 31)))
            for player = (when (<= 11 (length row) 12)
                           (destructuring-bind (name status artist title album pos len vol art shuffle repeat &optional url) row
                             (mpris-snapshot name status :artist artist :title title :album album
                               :position (player-number pos) :duration (player-number len)
                               :volume (player-number vol) :art art :url url
                               :shuffle (switch-state shuffle '("true" "On") '("false" "Off"))
                               :repeat (switch-state repeat '("Playlist" "Track") '("None")))))
            when player collect player))))

;;; Firefox advertises its active media session even on desktops without
;;; playerctl. Read typed D-Bus replies, without activating absent players.
(defparameter *mpris-prefix* "org.mpris.MediaPlayer2.")
(defparameter *mpris-interface* "org.mpris.MediaPlayer2.Player")
(defparameter *mpris-path* "/org/mpris/MediaPlayer2")

(defun busctl (b &rest args)
  (player-command b (append '("busctl" "--user" "--json=short" "--auto-start=no" "--timeout=500ms")
                            args)))

(defun bus-reply (b signature &rest call)
  (let* ((text (apply #'busctl b "call" call))
         (reply (and text (ignore-errors (json:parse-json text))))
         (data (json:json-field reply "data")))
    (when (and (equal signature (json:json-field reply "type"))
               (typep data 'simple-vector) (= (length data) 1))
      (aref data 0))))

(defun bus-value (object key)
  (json:json-field (json:json-field object key) "data"))

(defun bus-player (b service)
  (let* ((props (bus-reply b "a{sv}" service *mpris-path*
                           "org.freedesktop.DBus.Properties" "GetAll" "s" *mpris-interface*))
         (metadata (bus-value props "Metadata"))
         (artists (bus-value metadata "xesam:artist"))
         (id (bus-value metadata "mpris:trackid")))
    (mpris-snapshot (subseq service (length *mpris-prefix*)) (bus-value props "PlaybackStatus")
      :service service :track-id (when (and (stringp id) (uiop:string-prefix-p "/" id)
                                             (not (equal "/org/mpris/MediaPlayer2/TrackList/NoTrack" id))) id)
      :denied (loop for (field op) in '(("CanControl" :all) ("CanSeek" :seek) ("CanPlay" :play)
                                        ("CanPause" :pause) ("CanGoNext" :next) ("CanGoPrevious" :prev))
                    when (eq :false (bus-value props field)) collect op)
      :artist (when (typep artists 'simple-vector)
                (format nil "~{~A~^, ~}" (loop for a across artists repeat 16 when (stringp a) collect a)))
      :title (bus-value metadata "xesam:title") :album (bus-value metadata "xesam:album")
      :url (bus-value metadata "xesam:url") :art (bus-value metadata "mpris:artUrl")
      :duration (bus-value metadata "mpris:length") :position (bus-value props "Position")
      :volume (bus-value props "Volume") :shuffle (if (json:json-field props "Shuffle")
                                                      (eq t (bus-value props "Shuffle")) :unavailable)
      :repeat (switch-state (bus-value props "LoopStatus") '("Track" "Playlist") '("None")))))

(defun bus-players (b)
  (let ((names (bus-reply b "as" "org.freedesktop.DBus" "/org/freedesktop/DBus"
                          "org.freedesktop.DBus" "ListNames"))
        (deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
    (when (typep names 'simple-vector)
      (loop for name across names
            for player = (and (stringp name) (uiop:string-prefix-p *mpris-prefix* name)
                              (bus-player b name))
            when player collect player
            until (or (and player (playing-p (mpris-player-track player)))
                      (>= (get-internal-real-time) deadline))))))

(defun bus-control (b player op arg)
  (let ((service (mpris-player-service player)))
    (flet ((call (interface method &rest args)
             (apply #'busctl b "call" service *mpris-path* interface method args))
           (property (name type value)
             (busctl b "set-property" service *mpris-path* *mpris-interface* name type value)))
      (case op
        (:focus (call "org.mpris.MediaPlayer2" "Raise"))
        (:open (call *mpris-interface* "OpenUri" "s" arg))
        (:seek (when (mpris-player-track-id player)
                 (call *mpris-interface* "SetPosition" "ox" (mpris-player-track-id player)
                       (princ-to-string (round (* 1000000 arg))))))
        (:volume (property "Volume" "d" (format nil "~,3F" arg)))
        (:shuffle (property "Shuffle" "b" (if (deck-shuffle-p b) "false" "true")))
        (:repeat (property "LoopStatus" "s" (if (deck-repeat-p b) "None" "Playlist")))
        (otherwise
         (call *mpris-interface*
               (ecase op
                 (:play-pause "PlayPause") (:play "Play") (:pause "Pause") (:stop "Stop")
                 (:next "Next") (:prev "Previous"))))))))

(defun parse-wpctl-volume-line (text)
  "Parse 'Volume: 0.65 [MUTED]' into a 0..1 single-float (0 when muted), or NIL."
  (when (stringp text)
    (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) text)))
      (when (uiop:string-prefix-p "Volume:" trimmed)
        (let* ((rest (string-trim '(#\Space #\Tab) (subseq trimmed 7)))
               (end (position-if (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline))) rest))
               (num-str (if end (subseq rest 0 end) rest))
               (val (player-number num-str)))
          (when (and (realp val) (>= val 0))
            (if (search "[MUTED]" trimmed) 0f0 (fraction val))))))))

(defun pid-matches-p (prop pid)
  (and (integerp pid) (plusp pid)
       (cond ((integerp prop) (= prop pid))
             ((stringp prop) (eql pid (ignore-errors (parse-integer prop))))
             (t nil))))

(defun parse-pw-stream-id (dump &key pid instance ytm-p title)
  "Return the best matching PipeWire Stream/Output/Audio integer node ID for a browser player."
  (let ((objs (ignore-errors (json:parse-json dump)))
        (token (browser-instance-token instance))
        (best 0)
        (best-id nil))
    (when (typep objs 'simple-vector)
      (loop for obj across objs
            for id = (json:json-field obj "id")
            for info = (json:json-field obj "info")
            for props = (json:json-field info "props")
            when (and (typep id '(integer 1))
                      (equal "Stream/Output/Audio" (json:json-field props "media.class"))
                      (not (equal "Notification" (json:json-field props "media.role"))))
              do (let* ((pid-hit (pid-matches-p (json:json-field props "application.process.id") pid))
                        (haystack (string-downcase
                                   (format nil "~A ~A ~A"
                                           (or (json:json-field props "node.name") "")
                                           (or (json:json-field props "application.name") "")
                                           (or (json:json-field props "application.process.binary") ""))))
                        (tok-hit (and token (not (null (search token haystack)))))
                        (score (+ (if pid-hit 20 0) (if tok-hit 10 0))))
                   (when (plusp score)
                     (let ((state (json:json-field info "state"))
                           (media (or (json:json-field props "media.name") "")))
                       (cond ((equal "running" state) (incf score 6))
                             ((equal "idle" state) (incf score 2)))
                       (when (and ytm-p (search "youtube music" media :test #'char-equal))
                         (incf score 4))
                       (when (and (stringp title) (plusp (length title))
                                  (search title media :test #'char-equal))
                         (incf score 4)))
                     (when (> score best)
                       (setf best score best-id id))))))
    best-id))

(defun resolve-player-pid (b player)
  (let ((service (mpris-player-service player)))
    (cond
      ((null service) nil)
      ((equal service (player-stream-service b)) (player-stream-pid b))
      (t
       (let ((pid (bus-reply b "u" "org.freedesktop.DBus" "/org/freedesktop/DBus"
                             "org.freedesktop.DBus" "GetConnectionUnixProcessID" "s" service)))
         (setf (player-stream-service b) service
               (player-stream-pid b) (when (integerp pid) pid)))))))

(defun discover-player-stream (b player &key force)
  "Find the PipeWire Stream/Output/Audio node ID for a browser MPRIS player.
Returns (VALUES STREAM-ID PIPEWIRE-OK-P)."
  (let ((now (get-internal-real-time)))
    (when (and (not force) (player-stream-id b) (< now (player-stream-checked-until b)))
      (return-from discover-player-stream (values (player-stream-id b) t)))
    (let ((dump (pw-command b '("pw-dump") (* 8 1024 1024))))
      (setf (player-stream-checked-until b) (+ now (* 5 internal-time-units-per-second)))
      (if (null dump)
          (values (setf (player-stream-id b) nil) nil)
          (let* ((pid (resolve-player-pid b player))
                 (track (mpris-player-track player))
                 (id (parse-pw-stream-id dump :pid pid
                                         :instance (mpris-player-instance player)
                                         :ytm-p (mpris-player-ytm-p player)
                                         :title (when track (track-title track)))))
            (values (setf (player-stream-id b) id) t))))))

(defun read-stream-volume (b id)
  (when (integerp id)
    (parse-wpctl-volume-line (pw-command b (list "wpctl" "get-volume" (princ-to-string id))))))

(defun write-stream-volume (b id fraction)
  (when (integerp id)
    (let ((sid (princ-to-string id))
          (v (fraction fraction)))
      (if (<= v 0f0)
          (and (pw-command b (list "wpctl" "set-volume" "-l" "1.0" sid "0.000"))
               (pw-command b (list "wpctl" "set-mute" sid "1")))
          (and (pw-command b (list "wpctl" "set-mute" sid "0"))
               (pw-command b (list "wpctl" "set-volume" "-l" "1.0" sid (format nil "~,3F" v))))))))

(defun mpris-send-volume (b player fraction)
  (if (mpris-player-service player)
      (bus-control b player :volume fraction)
      (player-command b (list "playerctl" "--player" (mpris-player-instance player)
                              "volume" (format nil "~,3F" fraction)))))

(defun normalize-browser-mpris-volume (b player)
  ;; Clear stale MPRIS attenuation (e.g. from older versions or another client)
  ;; once PipeWire owns the browser stream gain so web players cannot jump later.
  (when (and (realp (raw-mpris-volume b)) (< (raw-mpris-volume b) 0.99f0))
    (mpris-send-volume b player 1.0f0)
    (setf (raw-mpris-volume b) 1.0f0)))

(defmethod deck-poll-state ((b mpris-cockpit-backend))
  (let* ((prev-track (deck-track b))
         (start-gen (deck-volume-generation b))
         (players (or (playerctl-players b) (bus-players b)))
         (player (or (find-if #'playing-p players :key #'mpris-player-track)
                     (find (player-instance b) players :key #'mpris-player-instance :test #'equal)
                     (first players)))
         (track (when player (mpris-player-track player))))
    ;; A volume override belongs to one player. A second browser taking
    ;; focus at 100% is not the old browser resetting on a track change.
    (when (and (selected-player b)
               (not (equal (player-instance b) (and player (mpris-player-instance player)))))
      (setf (deck-desired-volume b) nil (deck-volume-lock-until b) 0
            (deck-track-change-grace-until b) 0 (deck-track-reapply-count b) 0
            (last-audible-volume b) 0.75f0
            (player-stream-id b) nil (player-stream-pid b) nil
            (player-stream-service b) nil (player-stream-checked-until b) 0
            (stream-volume-pending-p b) nil (raw-mpris-volume b) nil
            (deck-like-available-p b) nil (deck-liked-p b) nil
            (player-like-checked-until b) 0))
    (setf (selected-player b) player
          (stopped-p b) (and player (equal (reported-player-status player) "Stopped"))
          (deck-status b) (if player
                              (format nil "MPRIS | ~:[~;YouTube Music | ~]~A" (mpris-player-ytm-p player)
                                      (clean-text (player-instance b)))
                              "No MPRIS player available")
          (deck-shuffle-p b) (and player (eq t (mpris-player-shuffle player)))
          (deck-repeat-p b) (and player (eq t (mpris-player-repeat player))))
    (when player
      (let ((track-changed-p (track-transition-p prev-track track)))
        (setf (raw-mpris-volume b) (mpris-player-volume player))
        ;; Browsers forward MPRIS SetVolume to HTMLMediaElement.volume, which web
        ;; players like YouTube Music periodically overwrite back to 100% while
        ;; MPRIS keeps reporting the old level. Control the PipeWire stream instead.
        (when (and (browser-mpris-player-p player) (effective-pw-runner b))
          (multiple-value-bind (id pw-ok) (discover-player-stream b player :force track-changed-p)
            (cond
              (id
               (when (and (stream-volume-pending-p b) (deck-desired-volume b))
                 (when (write-stream-volume b id (deck-desired-volume b))
                   (setf (stream-volume-pending-p b) nil)
                   (normalize-browser-mpris-volume b player)))
               (let ((svol (read-stream-volume b id)))
                 (unless svol
                   (setf id (discover-player-stream b player :force t)
                         svol (read-stream-volume b id)))
                 (when (numberp svol)
                   (setf (mpris-player-volume player) svol))))
              (pw-ok
               (setf (mpris-player-volume player)
                     (or (deck-desired-volume b) (deck-volume b)))))))
        (sync-polled-volume b (mpris-player-volume player) start-gen track-changed-p
                            :reapply-fn (when (player-allows-p player :volume)
                                          (lambda (v) (send-control b :volume v))))
        (sync-firefox-like b player :force track-changed-p)))
    (unless player
      (setf (deck-like-available-p b) nil (deck-liked-p b) nil (player-like-checked-until b) 0))
    (setf (deck-track b) track)))

(defmethod send-control ((b mpris-cockpit-backend) op arg)
  (let ((player (selected-player b)))
    (when player
      (when (and (eq op :volume) (browser-mpris-player-p player) (effective-pw-runner b))
        (multiple-value-bind (id pw-ok) (discover-player-stream b player)
          (cond
            (id
             (let ((ok (or (write-stream-volume b id arg)
                           (let ((fresh (discover-player-stream b player :force t)))
                             (and fresh (write-stream-volume b fresh arg))))))
               (when ok
                 (setf (stream-volume-pending-p b) nil)
                 (normalize-browser-mpris-volume b player)
                 (return-from send-control t))))
            (pw-ok
             (setf (stream-volume-pending-p b) t)
             (return-from send-control t)))))
      (if (mpris-player-service player)
          (bus-control b player op arg)
          (player-command b
            (list* "playerctl" "--player" (player-instance b)
                   (ecase op
                     (:play-pause '("play-pause")) (:play '("play")) (:pause '("pause")) (:stop '("stop"))
                     (:next '("next")) (:prev '("previous")) (:focus '("raise"))
                     (:open (list "open" arg))
                     (:seek (list "position" (format nil "~,3F" arg)))
                     (:volume (list "volume" (format nil "~,3F" arg)))
                     (:shuffle (list "shuffle" (if (deck-shuffle-p b) "Off" "On")))
                     (:repeat (list "loop" (if (deck-repeat-p b) "None" "Playlist"))))))))))

;;; Demo clock is injectable for deterministic tests. No timer thread.
(defclass mock-audio-deck-backend (audio-source)
  ((index :initform 0 :accessor demo-index)
   (likes :initform nil :accessor demo-likes)
   (now :initarg :clock :initform #'get-internal-real-time :reader demo-clock)
   (stamp :initform 0 :accessor demo-stamp)
   (history :initform nil :accessor demo-history)
   (url :initform nil :accessor demo-url))
  (:default-initargs :name "MOCK")
  (:documentation "Silent playlist with an injectable clock for demos and tests."))

(defparameter *demo-tracks*
  #(("Glass Meridian" "Midnight on the Ring Road" "Neon Cartography" 240)
    ("Pocket Operator" "Sprite DMA" "Four Channels" 187)
    ("Elsie Park Trio" "Blue Hour, Side B" "At the Lantern" 327)
    ("Circuit Bloom" "After the Last Train" "Night Bus" 218)))

(defun demo-track (index)
  (destructuring-bind (artist title album seconds) (aref *demo-tracks* index)
    (make-audio-track :title title :artist artist :album album :duration-sec seconds
                      :source-name "MOCK" :queue-index index)))

(defun demo-queue (b)
  (let ((n (length *demo-tracks*)) (stride (if (deck-shuffle-p b) 3 1)))
    (setf (deck-queue b) (loop for i from 1 below n
                               collect (demo-track (mod (+ (demo-index b) (* stride i)) n))))))

(defun demo-select (b index playing)
  (setf (demo-index b) (mod index (length *demo-tracks*))
        (demo-stamp b) (funcall (demo-clock b))
        (deck-track b) (demo-track (demo-index b))
        (track-playing-p (deck-track b)) playing
        (deck-liked-p b) (not (null (member (demo-index b) (demo-likes b)))))
  (demo-queue b)
  (push (copy-audio-track (deck-track b)) (demo-history b))
  (deck-track b))

(defmethod deck-like-available-p ((b mock-audio-deck-backend)) t)

(defun backend-route-summary (b)
  "Return a concise ASCII audio routing telemetry string for BACKEND."
  (typecase b
    (nyxt-ytm-backend "NYXT | YTM | 48 kHz STEREO")
    (mock-audio-deck-backend "DEMO | 48 kHz SYNTH STEREO")
    (mpris-cockpit-backend
     (let ((player (selected-player b)))
       (if (null player)
           "MPRIS | STANDBY | 48 kHz STEREO"
           (let* ((inst (or (player-instance b) "MPRIS"))
                  (label (cond ((search "firefox" inst :test #'char-equal) "FIREFOX")
                               ((browser-instance-token inst)
                                (string-upcase (browser-instance-token inst)))
                               (t (string-upcase (clean-text inst 18)))))
                  (ytm-p (or (mpris-player-ytm-p player) (deck-like-available-p b)))
                  (sid (player-stream-id b)))
             (format nil "~A~:[~; | YTM~]~@[ | PW #~D~] | 48 kHz STEREO"
                     label ytm-p sid)))))
    (t "AUDIO | 48 kHz STEREO")))

(defmethod initialize-instance :after ((b mock-audio-deck-backend) &key (playing-p t))
  (setf (deck-status b) "Demo | synthesized stereo"
        (track-position-sec (demo-select b 0 playing-p)) 167f0))

(defmethod deck-poll-state ((b mock-audio-deck-backend))
  (let ((track (deck-track b)) (now (funcall (demo-clock b))))
    (when (playing-p track)
      (incf (track-position-sec track)
            (/ (float (max 0 (- now (demo-stamp b))) 1f0) internal-time-units-per-second))
      (when (>= (track-position-sec track) (track-duration-sec track))
        (if (deck-repeat-p b)
            (setf (track-position-sec track) 0f0)
            (demo-select b (+ (demo-index b) (if (deck-shuffle-p b) 3 1)) t))))
    (setf (demo-stamp b) now)
    (deck-track b)))

(defmethod send-control ((b mock-audio-deck-backend) op arg)
  (let ((track (deck-poll-state b)))
    (ecase op
      (:play (setf (track-playing-p track) t))
      (:pause (setf (track-playing-p track) nil))
      (:play-pause (setf (track-playing-p track) (not (playing-p track))))
      (:stop (setf (track-playing-p track) nil (track-position-sec track) 0f0))
      (:next (demo-select b (+ (demo-index b) (if (deck-shuffle-p b) 3 1)) (playing-p track)))
      (:prev (demo-select b (1- (demo-index b)) (playing-p track)))
      (:seek (setf (track-position-sec track) (min (track-duration-sec track) arg)))
      (:volume (setf (deck-volume b) arg))
      (:jump (demo-select b (track-queue-index arg) t))
      (:like (if (deck-liked-p b)
                 (setf (demo-likes b) (delete (demo-index b) (demo-likes b)))
                 (push (demo-index b) (demo-likes b)))
             (setf (deck-liked-p b) (not (deck-liked-p b))))
      (:shuffle (setf (deck-shuffle-p b) (not (deck-shuffle-p b))) (demo-queue b))
      (:repeat (setf (deck-repeat-p b) (not (deck-repeat-p b))))
      (:focus (setf (demo-url b) *ytm-home*))
      (:open (setf (demo-url b) arg))))
  t)

;;; User-initiated logging. Use Calendar's template when available, preserving
;;; its directory override. Serialize additions and replace beside the note.
(defvar *daily-notes-directory* nil "Override the daily note directory for explicit track logging.")
(defvar *log-lock* (sb-thread:make-mutex :name "LispAmp Daily Note"))

(defun ensure-track-note (date)
  (let* ((pkg (find-package :generix.calendar))
         (fn (and pkg (find-symbol "ENSURE-DAILY-NOTE" pkg))))
    (if (and fn (fboundp fn))
        (if *daily-notes-directory* (funcall fn date :directory *daily-notes-directory*)
            (funcall fn date))
        (merge-pathnames
         (format nil "~A.md" (calendar-date-iso date))
         (uiop:ensure-directory-pathname
          (or *daily-notes-directory*
              (merge-pathnames "Documents/SilverBulletAiMemory/Daily/" (user-homedir-pathname))))))))

(defun note-field (text)
  ;; Metadata is untrusted text. Prevent SilverBullet inline Lua or wiki links.
  (with-output-to-string (out)
    (loop for c across (clean-text text)
          do (case c (#\$ (write-string "&#36;" out)) (#\[ (write-string "&#91;" out))
                   (#\< (write-string "&lt;" out)) (otherwise (write-char c out))))))

(defun log-track-to-daily-note (track &optional (now (get-universal-time)))
  "Append one timestamped listening entry without evaluating metadata as markup."
  (check-type track audio-track)
  (sb-thread:with-mutex (*log-lock*)
    (multiple-value-bind (second minute hour day month year) (decode-universal-time now)
      (declare (ignore second))
      (let* ((date (make-calendar-date year month day)) (path (ensure-track-note date))
             (tmp (make-pathname :name (format nil ".lispamp-~D-~D" (sb-posix:getpid)
                                               (get-internal-real-time))
                                 :type "tmp" :defaults path)))
        (ensure-directories-exist path)
        (unwind-protect
             (progn
               (with-open-file (out tmp :direction :output :if-exists :error :external-format :utf-8)
                 (if (probe-file path)
                     (write-string (uiop:read-file-string path :external-format :utf-8) out)
                     (format out "---~%tags: daily~%date: ~A~%---~%# ~A~%~%"
                             (calendar-date-iso date) (calendar-date-iso date)))
                 (format out "~&- ♫ ~2,'0D:~2,'0D — ~A — ~A (~A)~%" hour minute
                         (note-field (track-artist track)) (note-field (track-title track))
                         (note-field (track-album track))))
               (uiop:rename-file-overwriting-target tmp path)
               path)
          (when (probe-file tmp) (delete-file tmp)))))))
