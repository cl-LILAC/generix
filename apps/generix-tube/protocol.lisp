;;;; Domain objects, presentation types, settings, and pluggable video player
;;;; protocol for Generix Tube.
;;;;
;;;; Keeping video playback behind VIDEO-PLAYER-PROTOCOL lets Generix Tube start
;;;; with external mpv JSON IPC (Option 2) and swap in a future GXBR libmpv or
;;;; FFmpeg daemon without touching the UI or client layers.

(in-package #:generix.tube)

(defvar *tube-apps* nil
  "Active GENERIX-TUBE-APP instances tracked by the session poller and embedded surface claimer.")

;;; ---------------------------------------------------------------------------
;;; 1. User Settings
;;; ---------------------------------------------------------------------------

(define-setting :generix-tube-url (or null string) nil
  "Base HTTP/HTTPS URL of the generix-tube companion daemon (falls back to GENERIX_TUBE_URL, ~/.config/generix-tube/url, or http://127.0.0.1:8760).")

(define-setting :generix-tube-token-file (or null string pathname) "~/.config/generix-tube/token"
  "Path to the 0600 file holding the bearer token for the generix-tube daemon.")

(define-setting :generix-tube-ca-cert (or null string pathname) nil
  "Optional CA certificate path for HTTPS requests to generix-tube.")

(define-setting :generix-tube-quality keyword :1080p
  "Preferred playback quality preset for Generix Tube (:BEST, :1080P, :720P, or :480P).")

(define-setting :generix-tube-mpv-binary string "mpv"
  "Path or command name of the mpv player binary used by MPV-IPC-BACKEND and LispAmp audio handoff.")

(define-setting :generix-tube-player-backend keyword :auto
  "Video playback backend for Generix Tube (:AUTO prefers GXBR-MPV when available, :GXBR-MPV forces libmpv over GXBR v2, :MPV-IPC forces external mpv JSON IPC).")

(define-setting :generix-tube-gxbr-mpv-binary (or null string) nil
  "Optional explicit path to the standalone generix-mpv GXBR v2 video daemon binary.")

(define-setting :generix-tube-gxbr-shm-p boolean nil
  "When T, forces generix-mpv to present frames via memfd SHM instead of zero-copy DMA-BUF.")

(define-setting :generix-tube-sub-lang string "en"
  "Preferred subtitle/caption language code for Generix Tube (e.g. \"en\").")

(define-setting :generix-tube-sub-auto-p boolean nil
  "When T, automatically fetches and enables captions whenever a video starts playing.")

(define-setting :generix-tube-sub-size integer 44
  "Subtitle font size in points (16..120) for Generix Tube playback.")

(define-setting :generix-tube-sub-color string "#FFFFFFFF"
  "Subtitle text color (#AARRGGBB or #RRGGBB) for Generix Tube playback.")

(define-setting :generix-tube-sub-bg-color string "#B8000000"
  "Subtitle background box color (#AARRGGBB; #00000000 disables the box and uses outline-only).")

(define-setting :generix-tube-sub-border-color string "#FF000000"
  "Subtitle outline/border color (#AARRGGBB or #RRGGBB).")

(define-setting :generix-tube-sub-border-size number 2.0
  "Subtitle outline thickness or box padding (0.0..8.0).")

(define-setting :generix-tube-sub-pos integer 95
  "Vertical subtitle position percentage (5 = top, 50 = middle, 95 = near bottom, 100 = bottom edge).")

(define-setting :generix-tube-sub-font (or null string) nil
  "Optional subtitle font family override (NIL uses libmpv/fontconfig default sans-serif).")

;;; ---------------------------------------------------------------------------
;;; 2. Domain Structs & Formatters
;;; ---------------------------------------------------------------------------

(defstruct (tube-video (:conc-name tube-video-))
  "A YouTube video entry from subscriptions, search, queue, history, or playlists."
  (id "" :type string)
  (url "" :type string)
  (title "" :type string)
  (channel-id "" :type string)
  (channel-title "" :type string)
  (description "" :type string)
  (published-at "" :type string)
  (duration-sec nil)
  (view-count nil)
  (thumbnail-url "" :type string)
  (thumbnail-png-url "" :type string)
  (short-p nil :type boolean)
  (live-p nil :type boolean)
  (watched-p nil :type boolean)
  (position-sec 0.0f0 :type single-float)
  (in-queue-p nil :type boolean)
  (queue-note "" :type string))

(defstruct (tube-channel (:conc-name tube-channel-))
  "A subscribed YouTube channel tracked by the generix-tube companion daemon."
  (id "" :type string)
  (handle "" :type string)
  (title "" :type string)
  (rss-url "" :type string)
  (video-count 0 :type fixnum)
  (unwatched-count 0 :type fixnum)
  (last-polled-at "" :type string)
  (last-error "" :type string)
  (muted-p nil :type boolean))

(defstruct (tube-chapter (:conc-name tube-chapter-))
  "A timestamped video chapter marker."
  (title "" :type string)
  (start-sec 0.0f0 :type single-float)
  (end-sec 0.0f0 :type single-float))

(defstruct (tube-transcript-cue (:conc-name tube-transcript-cue-))
  "One timestamped caption/transcript cue line."
  (start-sec 0.0f0 :type single-float)
  (end-sec 0.0f0 :type single-float)
  (text "" :type string))

(defstruct (tube-comment (:conc-name tube-comment-))
  "One YouTube video comment fetched from the companion daemon."
  (id "" :type string)
  (author "" :type string)
  (channel-id "" :type string)
  (creator-p nil :type boolean)
  (verified-p nil :type boolean)
  (published-time "" :type string)
  (likes "0" :type string)
  (reply-count "0" :type string)
  (text "" :type string))

(defstruct (tube-resolved-stream (:conc-name tube-stream-))
  "Resolved playback streams, chapters, subtitles, and Premium status for a video."
  (video-id "" :type string)
  (title "" :type string)
  (channel-title "" :type string)
  (channel-id "" :type string)
  (description "" :type string)
  (duration-sec nil)
  (view-count nil)
  (live-p nil :type boolean)
  (used-cookies-p nil :type boolean)
  (premium-available-p nil :type boolean)
  (presets nil :type list)      ; alist of (keyword . plist)
  (chapters nil :type list)     ; list of tube-chapter
  (subtitles nil :type list)    ; list of plists (:lang :auto :name)
  (expires-at "" :type string))

(dolist (entry
         '((make-tube-video . "Construct a TUBE-VIDEO record from keyword fields.")
           (tube-video-p . "Return true when OBJECT is a TUBE-VIDEO.")
           (tube-video-id . "Return the 11-character YouTube video ID.")
           (tube-video-url . "Return the canonical YouTube watch URL for a TUBE-VIDEO.")
           (tube-video-title . "Return the display title of a TUBE-VIDEO.")
           (tube-video-channel-id . "Return the UC... channel ID of a TUBE-VIDEO.")
           (tube-video-channel-title . "Return the channel display name of a TUBE-VIDEO.")
           (tube-video-description . "Return the text description of a TUBE-VIDEO.")
           (tube-video-published-at . "Return the ISO-8601 publication timestamp of a TUBE-VIDEO.")
           (tube-video-duration-sec . "Return the duration in seconds of a TUBE-VIDEO, or NIL when unknown.")
           (tube-video-view-count . "Return the view count integer of a TUBE-VIDEO, or NIL when unknown.")
           (tube-video-thumbnail-url . "Return the upstream YouTube thumbnail URL of a TUBE-VIDEO.")
           (tube-video-thumbnail-png-url . "Return the companion daemon PNG thumbnail endpoint path for a TUBE-VIDEO.")
           (tube-video-short-p . "Return true when a TUBE-VIDEO is a YouTube Short.")
           (tube-video-live-p . "Return true when a TUBE-VIDEO is a live stream.")
           (tube-video-watched-p . "Return true when a TUBE-VIDEO has been marked watched.")
           (tube-video-position-sec . "Return the saved playback resume position in seconds for a TUBE-VIDEO.")
           (tube-video-in-queue-p . "Return true when a TUBE-VIDEO is in the persistent queue.")
           (tube-video-queue-note . "Return any note attached to a queued TUBE-VIDEO.")
           (make-tube-channel . "Construct a TUBE-CHANNEL record from keyword fields.")
           (tube-channel-p . "Return true when OBJECT is a TUBE-CHANNEL.")
           (tube-channel-id . "Return the UC... channel identifier of a TUBE-CHANNEL.")
           (tube-channel-handle . "Return the @handle of a TUBE-CHANNEL, or empty string.")
           (tube-channel-title . "Return the display name of a TUBE-CHANNEL.")
           (tube-channel-rss-url . "Return the Atom RSS feed URL of a TUBE-CHANNEL.")
           (tube-channel-video-count . "Return the total cached RSS video count for a TUBE-CHANNEL.")
           (tube-channel-unwatched-count . "Return the unwatched RSS video count for a TUBE-CHANNEL.")
           (tube-channel-last-polled-at . "Return the last RSS poll timestamp of a TUBE-CHANNEL.")
           (tube-channel-last-error . "Return the last RSS poll error of a TUBE-CHANNEL, or empty string.")
           (tube-channel-muted-p . "Return true when a TUBE-CHANNEL is muted from the feed.")
           (make-tube-chapter . "Construct a TUBE-CHAPTER marker from keyword fields.")
           (tube-chapter-title . "Return the title of a TUBE-CHAPTER.")
           (tube-chapter-start-sec . "Return the start time in seconds of a TUBE-CHAPTER.")
           (tube-chapter-end-sec . "Return the end time in seconds of a TUBE-CHAPTER.")
           (make-tube-transcript-cue . "Construct a TUBE-TRANSCRIPT-CUE from keyword fields.")
           (tube-transcript-cue-start-sec . "Return the start timestamp in seconds of a TUBE-TRANSCRIPT-CUE.")
           (tube-transcript-cue-end-sec . "Return the end timestamp in seconds of a TUBE-TRANSCRIPT-CUE.")
           (tube-transcript-cue-text . "Return the caption text of a TUBE-TRANSCRIPT-CUE.")
           (make-tube-comment . "Construct a TUBE-COMMENT record from keyword fields.")
           (tube-comment-p . "Return true when OBJECT is a TUBE-COMMENT.")
           (tube-comment-id . "Return the unique YouTube comment identifier.")
           (tube-comment-author . "Return the display name or handle of a TUBE-COMMENT author.")
           (tube-comment-channel-id . "Return the UC... channel ID of a TUBE-COMMENT author, or empty string.")
           (tube-comment-creator-p . "Return true when a TUBE-COMMENT was posted by the video creator.")
           (tube-comment-verified-p . "Return true when a TUBE-COMMENT author has a verified badge.")
           (tube-comment-published-time . "Return the relative publication timestamp string of a TUBE-COMMENT.")
           (tube-comment-likes . "Return the compact like count string of a TUBE-COMMENT.")
           (tube-comment-reply-count . "Return the compact reply count string of a TUBE-COMMENT.")
           (tube-comment-text . "Return the text body of a TUBE-COMMENT.")
           (make-tube-resolved-stream . "Construct a TUBE-RESOLVED-STREAM from keyword fields.")
           (tube-resolved-stream-p . "Return true when OBJECT is a TUBE-RESOLVED-STREAM.")
           (tube-stream-video-id . "Return the YouTube video ID of a TUBE-RESOLVED-STREAM.")
           (tube-stream-title . "Return the resolved video title of a TUBE-RESOLVED-STREAM.")
           (tube-stream-channel-title . "Return the channel name of a TUBE-RESOLVED-STREAM.")
           (tube-stream-channel-id . "Return the UC... channel ID of a TUBE-RESOLVED-STREAM.")
           (tube-stream-description . "Return the full video description of a TUBE-RESOLVED-STREAM.")
           (tube-stream-duration-sec . "Return the duration in seconds of a TUBE-RESOLVED-STREAM.")
           (tube-stream-view-count . "Return the view count of a TUBE-RESOLVED-STREAM.")
           (tube-stream-live-p . "Return true when a TUBE-RESOLVED-STREAM is live.")
           (tube-stream-used-cookies-p . "Return true when a TUBE-RESOLVED-STREAM was resolved with YouTube cookies.")
           (tube-stream-premium-available-p . "Return true when YouTube Premium enhanced streams are present.")
           (tube-stream-presets . "Return the preset alist ((:BEST . plist) ...) of a TUBE-RESOLVED-STREAM.")
           (tube-stream-chapters . "Return the list of TUBE-CHAPTER structs for a TUBE-RESOLVED-STREAM.")
           (tube-stream-subtitles . "Return the list of available subtitle track plists for a TUBE-RESOLVED-STREAM.")
           (tube-stream-expires-at . "Return the ISO-8601 signed stream expiry timestamp.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defun tube-stream-preset (stream preset-key)
  "Look up PRESET-KEY (e.g. :1080P, :BEST, :AUDIO-ONLY) in STREAM, falling back cleanly."
  (when stream
    (let ((alist (tube-stream-presets stream)))
      (or (cdr (assoc preset-key alist))
          (unless (eq preset-key :audio-only)
            (or (cdr (assoc :1080p alist))
                (cdr (assoc :best alist))
                (cdr (assoc :720p alist))
                (cdr (assoc :480p alist))))
          (cdr (first alist))))))

(defun tube-format-duration (seconds)
  "Format SECONDS (number or NIL) as crisp ASCII H:MM:SS or M:SS."
  (if (and (numberp seconds) (>= seconds 0))
      (let* ((total (truncate seconds))
             (h (truncate total 3600))
             (rem (mod total 3600))
             (m (truncate rem 60))
             (s (mod rem 60)))
        (if (plusp h)
            (format nil "~D:~2,'0D:~2,'0D" h m s)
            (format nil "~D:~2,'0D" m s)))
      "--:--"))

(defun tube-format-views (count)
  "Format integer view COUNT as compact ASCII (e.g. 42.1K, 1.4M)."
  (cond
    ((not (and (integerp count) (plusp count))) "")
    ((>= count 1000000) (format nil "~,1FM views" (/ count 1000000.0)))
    ((>= count 1000)    (format nil "~,1FK views" (/ count 1000.0)))
    (t                  (format nil "~D views" count))))

;;; ---------------------------------------------------------------------------
;;; 3. Presentation Types & Object Inspector Support
;;; ---------------------------------------------------------------------------

(define-presentation-type tube-video (presentation-object)
  "A YouTube video managed by Generix Tube.")
(define-presentation-type tube-channel (presentation-object)
  "A subscribed YouTube channel managed by Generix Tube.")
(define-presentation-type tube-resolved-stream (presentation-object)
  "A resolved YouTube playback stream with presets and chapters.")

(defmethod present-object ((v tube-video))
  (values 'tube-video (format nil "~A | ~A" (tube-video-title v) (tube-video-channel-title v))))

(defmethod present-object ((c tube-channel))
  (values 'tube-channel (format nil "~A (~D unwatched)" (tube-channel-title c) (tube-channel-unwatched-count c))))

(defmethod present-object ((s tube-resolved-stream))
  (values 'tube-resolved-stream (format nil "~A [~D presets]" (tube-stream-title s) (length (tube-stream-presets s)))))

(defmethod inspect-object ((v tube-video) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (tube-video-title v)
          (format nil "Channel: ~A (~A)" (tube-video-channel-title v) (tube-video-channel-id v))
          (format nil "Duration: ~A  |  ~A" (tube-format-duration (tube-video-duration-sec v))
                  (tube-format-views (tube-video-view-count v)))
          (format nil "State: ~:[Unwatched~;Watched~]  |  Resume: ~A  |  ~:[Not Queued~;In Queue~]"
                  (tube-video-watched-p v) (tube-format-duration (tube-video-position-sec v))
                  (tube-video-in-queue-p v))
          (tube-video-url v))))

(defmethod inspect-object ((c tube-channel) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (tube-channel-title c)
          (format nil "ID: ~A  Handle: ~A" (tube-channel-id c) (tube-channel-handle c))
          (format nil "Videos: ~D (~D unwatched)" (tube-channel-video-count c) (tube-channel-unwatched-count c))
          (tube-channel-rss-url c))))

;;; ---------------------------------------------------------------------------
;;; 4. Pluggable Video Player Protocol
;;; ---------------------------------------------------------------------------

(define-protocol video-player-protocol
  "Pluggable playback backend protocol for Generix Tube.
Option 2 implements MPV-IPC-BACKEND; future GXBR libmpv or FFmpeg daemons
implement the exact same generic functions without changing Tube UI."
  (:generic player-start-video (backend stream &key preset start-sec title)
            "Launch or load STREAM using PRESET starting at START-SEC.")
  (:generic player-play-pause (backend)
            "Toggle playback pause state on BACKEND.")
  (:generic player-seek (backend seconds &key relative-p)
            "Seek playback to absolute SECONDS, or by relative delta when RELATIVE-P is true.")
  (:generic player-set-speed (backend speed)
            "Set playback speed multiplier (e.g. 1.0, 1.25, 1.5, 2.0) on BACKEND.")
  (:generic player-set-volume (backend percent)
            "Set playback volume percentage (0..130) on BACKEND.")
  (:generic player-toggle-mute (backend)
            "Toggle audio mute state on BACKEND.")
  (:generic player-toggle-repeat (backend)
            "Toggle single-video repeat/loop state on BACKEND.")
  (:generic player-toggle-captions (backend)
            "Toggle subtitle/caption visibility on BACKEND.")
  (:generic player-load-subtitle (backend path &key show-p)
            "Attach a local WebVTT/SRT/ASS subtitle file PATH live onto BACKEND, showing it when SHOW-P is true.")
  (:generic player-set-subtitle-style (backend &key size color bg-color border-color border-size pos font)
            "Apply live subtitle size, text color, background box color, border, position, and font on BACKEND.")
  (:generic player-has-subtitle-p (backend)
            "Return true when BACKEND has a subtitle track loaded for the active video.")
  (:generic player-captions-visible-p (backend)
            "Return true when captions are currently visible on BACKEND.")
  (:generic player-poll-state (backend)
            "Poll BACKEND for live playback state and return T when alive, NIL otherwise.")
  (:generic player-stop (backend)
            "Stop playback and release stream resources on BACKEND.")
  (:generic player-shutdown (backend)
            "Stop playback and cleanly terminate any persistent player daemon owned by BACKEND.")
  (:generic player-resize (backend width height)
            "Resize BACKEND's video render viewport to WIDTH x HEIGHT pixels.")
  (:generic player-set-visible (backend visible-p)
            "Toggle whether BACKEND actively presents video frames.")
  (:generic player-surface-tag (backend)
            "Return the Tier 1 foreign surface app-id tag owned by BACKEND, or NIL.")
  (:generic player-surface-id (backend)
            "Return the Tier 1 foreign surface ID currently bound to BACKEND, or 0.")
  (:generic (setf player-surface-id) (sid backend)
            "Bind Tier 1 foreign surface ID SID to BACKEND.")
  (:generic player-embedded-p (backend)
            "Return true when BACKEND is configured for embedded in-window playback.")
  (:generic (setf player-embedded-p) (flag backend)
            "Set whether BACKEND is embedded in-window (T) or popped out (NIL).")
  (:generic player-fullscreen-p (backend)
            "Return true when BACKEND's video surface is fullscreen.")
  (:generic (setf player-fullscreen-p) (flag backend)
            "Set whether BACKEND's video surface is fullscreen.")
  (:generic player-render-mode (backend)
            "Return the active presentation mode keyword (:DMABUF, :SHM, :HEADLESS, :WAYLAND-IPC, or :MOCK)."))

(defclass video-player-backend ()
  ((name :initarg :name :initform "Player" :reader player-name)
   (alive-p :initform nil :accessor player-alive-p)
   (playing-p :initform nil :accessor player-playing-p)
   (position-sec :initform 0.0f0 :accessor player-position-sec)
   (duration-sec :initform 0.0f0 :accessor player-duration-sec)
   (speed :initform 1.0f0 :accessor player-speed)
   (volume :initform 100.0f0 :accessor player-volume)
   (muted-p :initform nil :accessor player-muted-p)
   (repeat-p :initform nil :accessor player-repeat-p)
   (current-video-id :initform nil :accessor player-current-video-id)
   (current-title :initform "" :accessor player-current-title)
   (status-text :initform "Idle" :accessor player-status-text))
  (:documentation "Base class for Generix Tube playback backends."))

(defmethod player-shutdown ((b video-player-backend))
  (player-stop b))

(defmethod player-resize ((b video-player-backend) width height)
  (declare (ignore b width height))
  (values))

(defmethod player-set-visible ((b video-player-backend) visible-p)
  (declare (ignore b visible-p))
  (values))

(defmethod player-surface-tag ((b video-player-backend))
  (declare (ignore b))
  nil)

(defmethod player-surface-id ((b video-player-backend))
  (declare (ignore b))
  0)

(defmethod (setf player-surface-id) (sid (b video-player-backend))
  (declare (ignore b))
  sid)

(defmethod player-embedded-p ((b video-player-backend))
  (declare (ignore b))
  t)

(defmethod (setf player-embedded-p) (flag (b video-player-backend))
  (declare (ignore b))
  flag)

(defmethod player-fullscreen-p ((b video-player-backend))
  (declare (ignore b))
  nil)

(defmethod (setf player-fullscreen-p) (flag (b video-player-backend))
  (declare (ignore b))
  flag)

(defmethod player-render-mode ((b video-player-backend))
  (declare (ignore b))
  :mock)

(defmethod player-load-subtitle ((b video-player-backend) path &key (show-p t))
  (declare (ignore b path show-p))
  nil)

(defmethod player-set-subtitle-style ((b video-player-backend)
                                      &key size color bg-color border-color border-size pos font)
  (declare (ignore b size color bg-color border-color border-size pos font))
  (values))

(defmethod player-has-subtitle-p ((b video-player-backend))
  (declare (ignore b))
  nil)

(defmethod player-captions-visible-p ((b video-player-backend))
  (declare (ignore b))
  nil)

(dolist (entry
         '((player-name . "Return the human-readable backend name.")
           (player-alive-p . "Return true when the playback process or surface is active.")
           (player-playing-p . "Return true when playback is currently running (not paused).")
           (player-position-sec . "Return the latest playback position in seconds.")
           (player-duration-sec . "Return the latest media duration in seconds.")
           (player-speed . "Return the active playback speed multiplier.")
           (player-volume . "Return the active playback volume percentage (0..130).")
           (player-muted-p . "Return true when audio playback is currently muted.")
           (player-repeat-p . "Return true when single-video repeat/loop is enabled.")
           (player-current-video-id . "Return the video ID currently loaded in the backend, or NIL.")
           (player-current-title . "Return the display title of the video currently loaded in the backend.")
           (player-status-text . "Return a short ASCII status description of the playback backend.")))
  (setf (documentation (car entry) 'function) (cdr entry)))
