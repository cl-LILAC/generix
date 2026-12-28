;;;; The transport owns the player. The desktop owns presentations and painting.
(defpackage #:generix.lispamp
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:agent #:generix.agentic) (#:async #:generix.async)
                    (#:nyxt #:generix.nyxt-bridge) (#:session #:generix.session)
                    (#:win #:generix.windows) (#:wm #:generix.tier1)
                    (#:img #:generix.image) (#:json #:generix.json))
  (:export
   #:audio-track #:make-audio-track #:track-title #:track-artist #:track-album
   #:track-duration-sec #:track-position-sec #:track-art-url #:track-source-name #:track-playing-p
   #:audio-bookmark #:make-audio-bookmark #:bookmark-label #:bookmark-url #:bookmark-kind
   #:audio-source #:source-name #:audio-deck-protocol #:deck-poll-state #:deck-track
   #:*art-cache-dir* #:dominant-accent #:visualizer-palette #:album-art #:ytm-search-url
   #:deck-liked-p #:deck-like-available-p #:deck-toggle-like #:deck-queue #:deck-jump
   #:deck-volume #:deck-status #:deck-shuffle-p #:deck-repeat-p
   #:deck-play-pause #:deck-play #:deck-pause #:deck-stop #:deck-next #:deck-prev
   #:deck-seek #:deck-set-volume #:deck-toggle-shuffle #:deck-toggle-repeat
   #:deck-focus-surface #:deck-open-bookmark
   #:deck-video-actions #:deck-can-focus-surface-p #:deck-supports-repeat-p
   #:*external-audio-sources* #:register-audio-source #:unregister-audio-source
   #:nyxt-ytm-backend #:mpris-cockpit-backend
   #:mock-audio-deck-backend #:parse-nyxt-media-json #:log-track-to-daily-note
   #:*daily-notes-directory* #:*pw-target* #:pw-tap #:tap-start #:tap-stop #:tap-snapshot
   #:+fft-size+ #:make-analyzer #:analyze-frame #:analyzer-bins #:analyzer-bands
   #:analyzer-caps #:analyzer-wave #:analyzer-levels #:unpack-f32le #:mock-excitation
   #:ui-spectrum-scope #:lispamp #:lispamp-app #:lispamp-backend #:lispamp-history
   #:lispamp-bookmarks #:visualizer-mode #:open-lispamp #:toggle-lispamp
   #:*prefs-file* #:lispamp-prefs #:deck-pref #:set-deck-pref
   #:lispamp-handle-media-command #:lispamp-now-playing-snapshot
   #:lispamp-package-version #:lispamp-package-self-check))

(in-package #:generix.lispamp)

(define-protocol audio-deck-protocol
  "One serialized request at a time per source. Real transports run on workers.
POLL-STATE returns the current track or NIL. Seek is absolute in seconds and volume is 0..1."
  (:generic deck-poll-state (backend) "Refresh the backend and return its track or NIL if no player is ready.")
  (:generic deck-play-pause (backend) "Toggle playback on the selected player.")
  (:generic deck-play (backend) "Start or resume playback.")
  (:generic deck-pause (backend) "Pause the current track.")
  (:generic deck-stop (backend) "Ask the selected player to stop.")
  (:generic deck-next (backend) "Advance to the next track.")
  (:generic deck-prev (backend) "Return to the previous track.")
  (:generic deck-seek (backend seconds) "Seek to an absolute position in seconds.")
  (:generic deck-set-volume (backend fraction) "Request a volume between zero and one.")
  (:generic deck-toggle-shuffle (backend) "Toggle shuffle on players that support it.")
  (:generic deck-toggle-repeat (backend) "Toggle repeat on players that support it.")
  (:generic deck-toggle-like (backend) "Toggle the current track’s Like state when supported.")
  (:generic deck-jump (backend track) "Select a track from the current queue.")
  (:generic deck-focus-surface (backend) "Bring the player window to the foreground.")
  (:generic deck-open-bookmark (backend bookmark) "Open a YouTube Music bookmark in the selected player."))

(defstruct (audio-track (:conc-name track-))
  "One playback snapshot, with position and duration in seconds."
  (title "") (artist "") (album "") (duration-sec 0) (position-sec 0)
  art-url (source-name "") playing-p queue-index)
(defstruct (audio-bookmark (:conc-name bookmark-))
  "A named YouTube Music destination in the playlist drawer."
  label url (kind :playlist))

(defclass audio-source ()
  ((name :initarg :name :reader source-name)
   (track :initform nil :accessor deck-track)
   (volume :initarg :volume :initform 0.75f0 :accessor deck-volume)
   (audible-volume :initform 0.75f0 :accessor last-audible-volume)
   (stopped :initform nil :accessor stopped-p)
   (desired-volume :initform nil :accessor deck-desired-volume)
   (volume-lock-until :initform 0 :accessor deck-volume-lock-until)
   (volume-generation :initform 0 :accessor deck-volume-generation)
   (track-change-grace-until :initform 0 :accessor deck-track-change-grace-until)
   (track-reapply-count :initform 0 :accessor deck-track-reapply-count)
   (liked :initform nil :accessor deck-liked-p)
   (queue :initform nil :accessor deck-queue)
   (shuffle :initform nil :accessor deck-shuffle-p)
   (repeat :initform nil :accessor deck-repeat-p)
   (status :initform "" :accessor deck-status))
  (:documentation "Base class for a player and its last polled state."))

(defgeneric deck-like-available-p (backend)
  (:documentation "Return true when BACKEND can currently query and toggle track Like state."))

(defmethod deck-like-available-p ((b audio-source)) nil)

(defgeneric deck-video-actions (backend)
  (:documentation "Return a list of extra video/player control action plists (:ID :LABEL :ACTIVE-P :HINT :FN) for BACKEND, or NIL."))

(defmethod deck-video-actions ((b audio-source))
  (declare (ignore b))
  nil)

(defgeneric deck-can-focus-surface-p (backend)
  (:documentation "Return true when BACKEND supports raising or focusing its backing player window."))

(defmethod deck-can-focus-surface-p ((b audio-source))
  (declare (ignore b))
  nil)

(defgeneric deck-supports-repeat-p (backend)
  (:documentation "Return true when BACKEND supports toggling repeat/loop playback."))

(defmethod deck-supports-repeat-p ((b audio-source))
  (declare (ignore b))
  nil)

(defvar *external-audio-sources* nil
  "Alist of (ID . (:factory FN-OR-SOURCE :description STRING)) external audio sources registered for LispAmp's Sources list.")

(defun register-audio-source (id factory-or-source &key (description "Control this external audio/video source."))
  "Register an external AUDIO-SOURCE (or zero-arg factory function) under ID so LispAmp shows it in Sources."
  (setf *external-audio-sources*
        (append (remove id *external-audio-sources* :key #'car :test #'eq)
                (list (cons id (list :factory factory-or-source :description description)))))
  id)

(defun unregister-audio-source (id)
  "Remove external audio source ID from *EXTERNAL-AUDIO-SOURCES*."
  (setf *external-audio-sources* (remove id *external-audio-sources* :key #'car :test #'eq))
  (values))

;; Document the generated constructors and readers for Workbench lookup.
(dolist (entry '((make-audio-track . "Construct a playback snapshot from keyword fields.")
                 (track-title . "Return the track title.")
                 (track-artist . "Return the display name of the artist or artists.")
                 (track-album . "Return the album name.")
                 (track-duration-sec . "Return the track length in seconds, or zero when unknown.")
                 (track-position-sec . "Return the playback position in seconds.")
                 (track-art-url . "Return the cover location when supplied by the player.")
                 (track-source-name . "Return the name of the transport that supplied the track.")
                 (track-playing-p . "Return true if the track was playing when sampled.")
                 (make-audio-bookmark . "Construct a named YouTube Music destination.")
                 (bookmark-label . "Return the text shown for a bookmark.")
                 (bookmark-url . "Return the target URL of a bookmark.")
                 (bookmark-kind . "Return the category of a bookmark.")
                 (source-name . "Return the transport label shown on the deck.")
                 (deck-track . "Return the last track snapshot without polling.")
                 (deck-volume . "Return the deck volume as a fraction of full volume.")
                 (deck-liked-p . "Return true when the player reports a liked track.")
                 (deck-queue . "Return the upcoming tracks available for selection.")
                 (deck-shuffle-p . "Return true when shuffle is active.")
                 (deck-repeat-p . "Return true when repeat is active.")
                 (deck-status . "Return the latest player status for the notice line.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defun playing-p (track) (and track (track-playing-p track)))
(defun track-text (track)
  (format nil "~A — ~A~@[ (~A)~]" (track-artist track) (track-title track)
          (unless (equal "" (track-album track)) (track-album track))))

(define-presentation-type audio-track (presentation-object) "A track in a LispAmp session.")
(define-presentation-type audio-bookmark (presentation-object) "A pinned YouTube Music location.")
(define-presentation-type audio-source (presentation-object) "An audio transport and its current state.")

(defmethod present-object ((o audio-track)) (values 'audio-track (track-text o)))
(defmethod present-object ((o audio-bookmark)) (values 'audio-bookmark (bookmark-label o)))
(defmethod present-object ((o audio-source)) (values 'audio-source (source-name o)))

(defmethod inspect-object ((o audio-track) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (track-text o) (track-source-name o)
          (format nil "~:[Paused~;Playing~]   ~,1F / ~,1F s" (track-playing-p o)
                  (track-position-sec o) (track-duration-sec o))
          (or (track-art-url o) "No artwork URL"))))
(defmethod inspect-object ((o audio-bookmark) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (bookmark-label o) (string (bookmark-kind o)) (bookmark-url o))))
(defmethod inspect-object ((o audio-source) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (source-name o) (deck-status o) (format nil "Volume ~D%" (round (* 100 (deck-volume o))))
          (if (deck-track o) (track-text (deck-track o)) "No track"))))

(defmethod agent:serialize-for-agent ((o audio-track) &key (detail-level :standard))
  (agent:make-context-packet
   :audio-track (track-title o)
   :fields (agent:context-fields "Artist" (track-artist o) "Album" (track-album o)
                                 "Source" (track-source-name o)
                                 "State" (if (track-playing-p o) "Playing" "Paused")
                                 "Duration (s)" (track-duration-sec o) "Position (s)" (track-position-sec o)
                                 "Artwork" (when (eq detail-level :full) (track-art-url o)))))
(defmethod agent:serialize-for-agent ((o audio-bookmark) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :audio-bookmark (bookmark-label o)
                             :fields (agent:context-fields "Kind" (bookmark-kind o) "URL" (bookmark-url o))))
(defmethod agent:serialize-for-agent ((o audio-source) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :audio-source (source-name o)
    :fields (agent:context-fields "Status" (deck-status o) "Volume" (deck-volume o)
                                  "Track" (and (deck-track o) (track-text (deck-track o))))))

;;; A tap fills the caller's interleaved stereo snapshot. A future native tap
;;; need only implement these three operations. No transport depends on pw-cat.
(defgeneric tap-start (tap)
  (:documentation "Start collecting stereo samples for the analyzer."))
(defgeneric tap-stop (tap)
  (:documentation "Disconnect the monitor and release its resources."))
(defgeneric tap-snapshot (tap destination)
  (:documentation "Copy a fresh interleaved stereo frame to DESTINATION if available."))
