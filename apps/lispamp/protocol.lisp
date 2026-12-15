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
   #:deck-liked-p #:deck-toggle-like #:deck-queue #:deck-jump
   #:deck-volume #:deck-status #:deck-shuffle-p #:deck-repeat-p
   #:deck-play-pause #:deck-play #:deck-pause #:deck-stop #:deck-next #:deck-prev
   #:deck-seek #:deck-set-volume #:deck-toggle-shuffle #:deck-toggle-repeat
   #:deck-focus-surface #:deck-open-bookmark #:nyxt-ytm-backend #:mpris-cockpit-backend
   #:mock-audio-deck-backend #:parse-nyxt-media-json #:log-track-to-daily-note
   #:*daily-notes-directory* #:*pw-target* #:pw-tap #:tap-start #:tap-stop #:tap-snapshot
   #:+fft-size+ #:make-analyzer #:analyze-frame #:analyzer-bins #:analyzer-bands
   #:analyzer-caps #:analyzer-wave #:analyzer-levels #:unpack-f32le #:mock-excitation
   #:ui-spectrum-scope #:lispamp #:lispamp-app #:lispamp-backend #:lispamp-history
   #:lispamp-bookmarks #:visualizer-mode #:open-lispamp #:toggle-lispamp
   #:lispamp-handle-media-command #:lispamp-now-playing-snapshot))

(in-package #:generix.lispamp)

(define-protocol audio-deck-protocol
  "One serialized request at a time per source. Real transports run on workers.
POLL-STATE returns the current track or NIL. Seek is absolute in seconds and volume is 0..1."
  (:generic deck-poll-state (backend))
  (:generic deck-play-pause (backend))
  (:generic deck-play (backend))
  (:generic deck-pause (backend))
  (:generic deck-stop (backend))
  (:generic deck-next (backend))
  (:generic deck-prev (backend))
  (:generic deck-seek (backend seconds))
  (:generic deck-set-volume (backend fraction))
  (:generic deck-toggle-shuffle (backend))
  (:generic deck-toggle-repeat (backend))
  (:generic deck-toggle-like (backend))
  (:generic deck-jump (backend track))
  (:generic deck-focus-surface (backend))
  (:generic deck-open-bookmark (backend bookmark)))

(defstruct (audio-track (:conc-name track-))
  (title "") (artist "") (album "") (duration-sec 0) (position-sec 0)
  art-url (source-name "") playing-p queue-index)
(defstruct (audio-bookmark (:conc-name bookmark-)) label url (kind :playlist))

(defclass audio-source ()
  ((name :initarg :name :reader source-name)
   (track :initform nil :accessor deck-track)
   (volume :initarg :volume :initform 0.75f0 :accessor deck-volume)
   (desired-volume :initform nil :accessor deck-desired-volume)
   (volume-lock-until :initform 0 :accessor deck-volume-lock-until)
   (volume-generation :initform 0 :accessor deck-volume-generation)
   (track-change-grace-until :initform 0 :accessor deck-track-change-grace-until)
   (track-reapply-count :initform 0 :accessor deck-track-reapply-count)
   (liked :initform nil :accessor deck-liked-p)
   (queue :initform nil :accessor deck-queue)
   (shuffle :initform nil :accessor deck-shuffle-p)
   (repeat :initform nil :accessor deck-repeat-p)
   (status :initform "" :accessor deck-status)))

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
(defgeneric tap-start (tap))
(defgeneric tap-stop (tap))
(defgeneric tap-snapshot (tap destination))
