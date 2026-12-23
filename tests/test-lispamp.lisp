;;;; make test-lispamp. No browser, audio device, D-Bus or user notes needed.
(in-package #:cl-user)
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/lispamp")
(asdf:load-system "generix/calendar")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.lispamp-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:amp #:generix.lispamp) (#:agent #:generix.agentic)
                    (#:cal #:generix.calendar)))
(in-package #:generix.lispamp-tests)

(defun analyzer-tests ()
  (let* ((a (amp:make-analyzer)) (n amp:+fft-size+) (pcm (amp::zeros (* n 2)))
         (bins (amp:analyzer-bins a)) (levels (amp:analyzer-levels a))
         (caps (amp:analyzer-caps a)))
    (dotimes (i n)
      (let ((s (float (* 0.85d0 (sin (* 2 pi 17 (/ i n)))) 1f0)))
        (setf (aref pcm (* i 2)) s (aref pcm (1+ (* i 2))) s)))
    (dotimes (i 10) (amp:analyze-frame a pcm))
    (run-check "Hann-windowed sine peaks at bin 17 with coherent gain correction"
      (and (= 17 (position (reduce #'max bins) bins)) (< (abs (- (aref bins 17) 0.85)) 1e-5)
           (< (abs (- (aref bins 16) 0.425)) 1e-5)))
    (run-check "Six levels, independent peaks/RMS, 128 centered samples"
      (and (= 6 (length levels)) (< 0.849 (aref levels 0) 0.851)
           (< 0.60 (aref levels 3) 0.602) (= 128 (length (amp:analyzer-wave a)))
           (= (aref pcm 8) (aref (amp:analyzer-wave a) 4))))
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (amp:analyze-frame a pcm))
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (run-check (format nil "4096 FFT steps allocated ~D B" bytes) (zerop bytes))))
    (fill pcm 0f0)
    (dotimes (i 7) (amp:analyze-frame a pcm))
    (run-check "Caps hold seven frames above silence"
      (and (= 1 (aref caps 9)) (every #'zerop (amp:analyzer-bands a))))
    (amp:analyze-frame a pcm)
    (let ((first (aref caps 9)))
      (amp:analyze-frame a pcm)
      (run-check "Gravity accelerates falling caps"
        (< 0 (aref caps 9) (- first (- 1 first)) first 1)))
    (dotimes (i 20) (amp:analyze-frame a pcm))
    (run-check "Caps settle" (every #'zerop caps))
    (amp:mock-excitation pcm 15)
    (amp:analyze-frame a pcm)
    (run-check "Mock harmonics excite all twenty bounded bands"
      (and (= 20 (length caps)) (every (lambda (f) (< 0 f 1.001)) (amp:analyzer-bands a))
           (every (lambda (f) (<= -1 f 1)) (amp:analyzer-wave a))))
    (let ((pulse (amp::analyzer-beat a)) (previous (copy-seq (amp:analyzer-wave a))))
      (fill pcm 0f0)
      (amp:analyze-frame a pcm)
      (run-check "Low-band transients pulse and decay while the previous trace persists"
        (and (> pulse (amp::analyzer-beat a) 0) (equalp previous (amp::analyzer-trail a))))
      (amp:analyze-frame a pcm)
      (run-check "Two-frame phosphor afterglow fades to silence"
        (and (equalp previous (amp::analyzer-afterglow a))
             (every #'zerop (amp::analyzer-trail a))
             (progn (amp:analyze-frame a pcm) (every #'zerop (amp::analyzer-afterglow a))))))
    (let ((bytes (make-array 16 :element-type '(unsigned-byte 8)
                              :initial-contents '(0 0 128 63 0 0 0 191 0 0 128 127 0 0 192 127))))
      (run-check "f32le decodes signed PCM and silences nonfinite values"
        (equalp #(1f0 -0.5f0 0f0 0f0) (amp:unpack-f32le bytes (amp::zeros 4)))))))

(defparameter *media-json*
  "{\"title\":\"Red Shift\",\"artist\":\"Test Trio\",\"album\":\"Helix\",\"artUrl\":\"cover.png\",
    \"paused\":false,\"duration\":240.5,\"currentTime\":15.75,\"volume\":0.6}")

(defun transport-tests ()
  (let* ((forms nil)
         (nyxt (make-instance 'amp:nyxt-ytm-backend :endpoint "test"
                  :transport (lambda (endpoint op source)
                               (assert (and (equal "test" endpoint) (eq op :lispamp)))
                               (push source forms)
                               (if (search "stringify" source)
                                   (prin1-to-string (list "media" *media-json*)) "(\"ok\")"))))
         (track (amp:deck-poll-state nyxt)))
    (run-check "Nyxt player query selects the YTM buffer and reads media metadata"
      (and (search "media-session" (first forms)) (search "https://music.youtube.com/" (first forms))
           (amp:track-playing-p track) (equal "Red Shift" (amp:track-title track))
           (equal "cover.png" (amp:track-art-url track)) (= 15.75 (amp:track-position-sec track))
           (= 240.5 (amp:track-duration-sec track)) (< (abs (- 0.6 (amp:deck-volume nyxt))) 1e-5)))
    (run-check "Null media is distinct from paused live streams"
      (and (null (amp:parse-nyxt-media-json "{\"paused\":null}"))
           (let ((t1 (amp:parse-nyxt-media-json "{\"paused\":true,\"duration\":null}")))
             (and t1 (zerop (amp:track-duration-sec t1)) (not (amp:track-playing-p t1))))))
    (run-check "Seek is numeric, volume clamped and player controls scoped to YTM"
      (and (amp:deck-seek nyxt 103) (search "103.000" (car forms))
           (amp:deck-set-volume nyxt 2) (search "1.000" (car forms))
           (search "movie_player" (car forms)) (search "set-volume" (car forms))
           (search "volume-slider" (car forms)) (search "muted" (car forms))
           (amp:deck-next nyxt) (search "next-button" (car forms))))
    (run-check "Media read form queries YTM movie_player volume consistently"
      (and (search "movie_player" amp::*media-read-form*)
           (search "get-volume" amp::*media-read-form*)
           (search "is-muted" amp::*media-read-form*)))
    ;; Volume persistence: stale in-flight poll and track-transition 1.0 snap-back
    (let* ((sent-vols nil)
           (json-reply "{\"title\":\"Track A\",\"artist\":\"Band\",\"paused\":false,\"volume\":1.0}")
           (on-poll-hook nil)
           (vol-nyxt (make-instance 'amp:nyxt-ytm-backend :endpoint "vol-test"
                       :transport
                       (lambda (endpoint op source)
                         (declare (ignore endpoint op))
                         (cond
                           ((search "stringify" source)
                            (when on-poll-hook (funcall on-poll-hook))
                            (prin1-to-string (list "media" json-reply)))
                           (t
                            (when (search "set-volume" source) (push source sent-vols))
                            "(\"ok\")"))))))
      (amp:deck-poll-state vol-nyxt)
      ;; 1. In-flight poll race: user adjusts volume to 0.40 while poll is in flight returning 1.0
      (setf on-poll-hook (lambda () (amp::note-user-volume vol-nyxt 0.40f0) (setf on-poll-hook nil)))
      (amp:deck-poll-state vol-nyxt)
      (run-check "Stale in-flight poll returning 1.0 does not snap user volume back"
        (< (abs (- 0.40f0 (amp:deck-volume vol-nyxt))) 0.001f0))
      ;; 2. Lock window still active: poll returning 1.0 is ignored
      (amp:deck-poll-state vol-nyxt)
      (run-check "Post-adjustment lock window blocks stale 1.0 poll readings"
        (< (abs (- 0.40f0 (amp:deck-volume vol-nyxt))) 0.001f0))
      ;; 3. Lock window expired + track transition snaps to 1.0 -> keep 0.40 and re-apply to YTM
      (setf (amp::deck-volume-lock-until vol-nyxt) 0
            sent-vols nil
            json-reply "{\"title\":\"Track B\",\"artist\":\"Band\",\"paused\":false,\"volume\":1.0}")
      (amp:deck-poll-state vol-nyxt)
      (run-check "Track transition reset to 1.0 keeps user volume and re-applies to YTM"
        (and (< (abs (- 0.40f0 (amp:deck-volume vol-nyxt))) 0.001f0)
             (= 1 (length sent-vols))
             (search "0.400" (first sent-vols))
             (search "set-volume" (first sent-vols))))
      ;; 4. Deliberate mid-track browser volume change outside lock & grace window syncs cleanly
      (setf (amp::deck-volume-lock-until vol-nyxt) 0
            (amp::deck-track-change-grace-until vol-nyxt) 0
            json-reply "{\"title\":\"Track B\",\"artist\":\"Band\",\"paused\":false,\"volume\":0.65}")
      (amp:deck-poll-state vol-nyxt)
      (run-check "Deliberate mid-track browser volume change syncs cleanly"
        (< (abs (- 0.65f0 (amp:deck-volume vol-nyxt))) 0.001f0)))
    (run-check "Lookalike host cannot open as a pin"
      (and (not (amp:deck-open-bookmark nyxt
                    (amp:make-audio-bookmark :url "https://music.youtube.com.invalid/")))
           (= 4 (length forms))))
    (let ((offline (make-instance 'amp:nyxt-ytm-backend :transport
                                   (lambda (&rest args) (declare (ignore args)) (error "No socket")))))
      (run-check "No Nyxt socket is a recoverable state"
        (and (null (amp:deck-poll-state offline)) (search "Nyxt not connected" (amp:deck-status offline))))))
  (let* ((calls nil)
         (mpris (make-instance 'amp:mpris-cockpit-backend
                  :runner (lambda (argv &rest keys)
                            (declare (ignore keys))
                            (push argv calls)
                            (values (format nil "~{~A~^~%~}"
                                      (loop for p in '("radio" "synth") for status in '("Paused" "Playing")
                                            collect (format nil "~{~A~}"
                                                      (loop for s in (list p status "Group" "Tune" "EP"
                                                                           "1500000" "60000000" "0.5" "" "On" "None")
                                                            for i from 0 unless (zerop i) collect (code-char 31)
                                                            collect s))))
                                    "" 0 nil))))
         (track (amp:deck-poll-state mpris)))
    (run-check "MPRIS chooses a playing instance and converts microseconds"
      (and (amp:track-playing-p track) (= 1.5 (amp:track-position-sec track))
           (= 60 (amp:track-duration-sec track)) (amp:deck-shuffle-p mpris)))
    (let ((absent (make-instance 'amp:nyxt-ytm-backend
                    :transport (lambda (&rest args) (declare (ignore args)) "(\"missing\")"))))
      (multiple-value-bind (fallback source) (amp::run-operation absent :discover mpris)
        (run-check "Default source selection falls back to a playing MPRIS instance"
          (and (eq mpris source) (amp:track-playing-p fallback)))))
    (amp:deck-prev mpris)
    (run-check "MPRIS command addressed to chosen instance"
      (equal (car calls) '("playerctl" "--player" "synth" "previous"))))
  (let* ((time 0) (mock (make-instance 'amp:mock-audio-deck-backend :clock (lambda () time))))
    (incf time (* 3 internal-time-units-per-second))
    (amp:deck-pause mock)
    (incf time (* 2 internal-time-units-per-second))
    (run-check "Demo position advances only during playback"
      (= 170 (amp:track-position-sec (amp:deck-poll-state mock))))
    (amp:deck-play mock)
    (amp:deck-seek mock 239)
    (incf time internal-time-units-per-second)
    (run-check "Demo advances to the next track and records history"
      (and (equal "Sprite DMA" (amp:track-title (amp:deck-poll-state mock)))
           (= 2 (length (amp::demo-history mock)))))))

(defparameter *bus-names*
  "{\"type\":\"as\",\"data\":[[\":1.2\",\"org.example.Reader\",\"org.mpris.MediaPlayer2.gone\",
      \"org.mpris.MediaPlayer2.radio\",\"org.mpris.MediaPlayer2.firefox.instance_1_42\"]]}")

(defun firefox-properties (&optional (state "Playing") (url "https://music.youtube.com/"))
  (format nil
    "{\"type\":\"a{sv}\",\"data\":[{
       \"PlaybackStatus\":{\"type\":\"s\",\"data\":~S},
       \"Volume\":{\"type\":\"d\",\"data\":0.625},\"Position\":{\"type\":\"x\",\"data\":4250000},
       \"Metadata\":{\"type\":\"a{sv}\",\"data\":{
         \"xesam:url\":{\"type\":\"s\",\"data\":~S},
         \"xesam:title\":{\"type\":\"s\",\"data\":\"Red Shift\"},
         \"xesam:artist\":{\"type\":\"as\",\"data\":[\"Trio\",\"Guest\"]},
         \"xesam:album\":{\"type\":\"s\",\"data\":\"Helix\"},
         \"mpris:trackid\":{\"type\":\"o\",\"data\":\"/org/mpris/MediaPlayer2/firefox\"},
         \"mpris:length\":{\"type\":\"x\",\"data\":180000000}}}}]}" state url))

(defun bus-tests ()
  (let* ((calls nil) (state "Playing") (url "https://music.youtube.com/") (truncated nil)
         (service "org.mpris.MediaPlayer2.firefox.instance_1_42")
         (b (make-instance 'amp:mpris-cockpit-backend
              :runner (lambda (argv &key timeout output-limit)
                        (push argv calls)
                        (assert (and (= timeout 1) (= output-limit 65536)))
                        (cond ((equal "playerctl" (first argv)) (values "" "missing" 127 nil))
                              ((member "ListNames" argv :test #'equal) (values *bus-names* "" 0 truncated))
                              ((member "org.mpris.MediaPlayer2.gone" argv :test #'equal) (values "{" "" 0 nil))
                              ((member "org.mpris.MediaPlayer2.radio" argv :test #'equal)
                               (values "{\"type\":\"a{sv}\",\"data\":[{\"PlaybackStatus\":{\"data\":\"Paused\"}}]}" "" 0 nil))
                              ((member "GetAll" argv :test #'equal)
                               (values (firefox-properties state url) "" 0 nil))
                              (t (values "" "" 0 nil))))))
         (track (amp:deck-poll-state b)))
    (run-check "Without playerctl, Firefox YTM wins over paused and disappeared players"
      (and (amp:track-playing-p track) (equal (amp:track-title track) "Red Shift")
           (equal (amp:track-artist track) "Trio, Guest") (equal (amp:track-album track) "Helix")
           (= 4.25 (amp:track-position-sec track)) (= 180 (amp:track-duration-sec track))
           (= 0.625 (amp:deck-volume b)) (search "YouTube Music" (amp:deck-status b))
           (search "firefox.instance_1_42" (amp:deck-status b)) (= 5 (length calls))))
    (amp:deck-play-pause b)
    (run-check "PlayPause addresses only the selected service without activating it"
      (and (member "--auto-start=no" (car calls) :test #'equal)
           (equal (last (car calls) 5)
                  (list "call" service "/org/mpris/MediaPlayer2" "org.mpris.MediaPlayer2.Player" "PlayPause"))))
    (amp:deck-seek b 2.5)
    (run-check "Absolute seeking carries the Firefox track path and microseconds"
      (equal (last (car calls) 4) '("SetPosition" "ox" "/org/mpris/MediaPlayer2/firefox" "2500000")))
    (setf state "Paused" url "https://music.youtube.com.example.invalid/")
    (run-check "Paused Firefox stays selected and a lookalike origin loses the YTM label"
      (and (equal "Red Shift" (amp:track-title (amp:deck-poll-state b)))
           (not (amp:track-playing-p (amp:deck-track b))) (not (search "YouTube Music" (amp:deck-status b)))))
    (let ((before (amp::selected-player b)))
      (amp::note-user-volume b 0.23f0)
      (setf state "Stopped")
      (amp:deck-poll-state b)
      (run-check "A stopped browser publishes a distinct transport state"
        (and (amp::stopped-p b) (not (amp:track-playing-p (amp:deck-track b)))))
      (setf state "Playing" (amp::selected-player b) (amp::mpris-snapshot "radio" "Paused" :volume 0.23f0))
      (amp:deck-poll-state b)
      (run-check "A new player never inherits another player's volume lock"
        (and (equal (amp::mpris-player-instance before) (amp::player-instance b))
             (null (amp::deck-desired-volume b)) (= (amp:deck-volume b) 0.625f0))))
    (setf truncated t)
    (amp:deck-poll-state b)
    (let ((before calls))
      (amp:deck-next b)
      (run-check "An incomplete discovery clears the target and sends no stray control"
        (and (not (amp:deck-track b)) (not (amp::player-instance b)) (eq before calls)))))
  (run-check "Live package self-check and public docstrings"
    (and (getf (amp:lispamp-package-self-check) :ok)
         (null (generix.workbench:audit-exported-docstrings :generix.lispamp)))))

(defun browser-stream-volume-tests ()
  (let* ((pw-dump-json
           "[{\"id\":12,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Stream/Output/Audio\",
               \"media.role\":\"Notification\",\"application.process.id\":3308,\"node.name\":\"Firefox\"}}},
             {\"id\":40,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Stream/Output/Audio\",
               \"application.process.id\":9999,\"application.name\":\"mpv\",\"node.name\":\"mpv\"}}},
             {\"id\":54,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Stream/Output/Audio\",
               \"application.process.id\":3308,\"application.process.binary\":\"firefox\",
               \"application.name\":\"Firefox\",\"node.name\":\"Firefox\",\"media.name\":\"YouTube Music\"}}}]")
         (active-id 54)
         (pw-vol 0.70f0)
         (pw-muted nil)
         (mpris-vol 0.10d0)
         (pw-present t)
         (pw-available t)
         (bus-calls nil)
         (pw-calls nil)
         (b (make-instance 'amp:mpris-cockpit-backend
              :runner (lambda (argv &key timeout output-limit)
                        (declare (ignore timeout output-limit))
                        (push argv bus-calls)
                        (cond
                          ((equal "playerctl" (first argv)) (values "" "missing" 127 nil))
                          ((member "ListNames" argv :test #'equal)
                           (values "{\"type\":\"as\",\"data\":[[\"org.mpris.MediaPlayer2.firefox.instance_1_54\"]]}" "" 0 nil))
                          ((member "GetConnectionUnixProcessID" argv :test #'equal)
                           (values "{\"type\":\"u\",\"data\":[3308]}" "" 0 nil))
                          ((member "set-property" argv :test #'equal)
                           (when (member "Volume" argv :test #'equal)
                             (setf mpris-vol (amp::player-number (car (last argv)))))
                           (values "" "" 0 nil))
                          ((member "GetAll" argv :test #'equal)
                           (values (format nil
                                     "{\"type\":\"a{sv}\",\"data\":[{\"PlaybackStatus\":{\"type\":\"s\",\"data\":\"Playing\"},
                                       \"Volume\":{\"type\":\"d\",\"data\":~,3F},\"Position\":{\"type\":\"x\",\"data\":5000000},
                                       \"Metadata\":{\"type\":\"a{sv}\",\"data\":{\"xesam:url\":{\"type\":\"s\",\"data\":\"https://music.youtube.com/watch?v=x\"},
                                         \"xesam:title\":{\"type\":\"s\",\"data\":\"Haze\"},\"xesam:artist\":{\"type\":\"as\",\"data\":[\"Vibe\"]},
                                         \"mpris:trackid\":{\"type\":\"o\",\"data\":\"/org/mpris/MediaPlayer2/firefox\"},
                                         \"mpris:length\":{\"type\":\"x\",\"data\":180000000}}}}]}"
                                     mpris-vol)
                                   "" 0 nil))
                          (t (values "" "" 0 nil))))
              :pw-runner (lambda (argv &key timeout output-limit)
                           (declare (ignore timeout output-limit))
                           (push argv pw-calls)
                           (cond
                             ((not pw-available) (values "" "unavailable" 1 nil))
                             ((equal "pw-dump" (first argv))
                              (values (if pw-present
                                          (if (= active-id 54)
                                              pw-dump-json
                                              (format nil "[{\"id\":~D,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Stream/Output/Audio\",\"application.process.id\":3308,\"application.process.binary\":\"firefox\",\"media.name\":\"YouTube Music\"}}}]" active-id))
                                          "[]")
                                      "" 0 nil))
                             ((and (equal "wpctl" (first argv)) (equal "get-volume" (second argv)))
                              (if (equal (third argv) (princ-to-string active-id))
                                  (values (format nil "Volume: ~,2F~:[~; [MUTED]~]~%" pw-vol pw-muted) "" 0 nil)
                                  (values "" "not found" 1 nil)))
                             ((and (equal "wpctl" (first argv)) (equal "set-volume" (second argv)))
                              (if (equal (nth 4 argv) (princ-to-string active-id))
                                  (progn (setf pw-vol (amp::fraction (amp::player-number (nth 5 argv))))
                                         (values "" "" 0 nil))
                                  (values "" "not found" 1 nil)))
                             ((and (equal "wpctl" (first argv)) (equal "set-mute" (second argv)))
                              (if (equal (third argv) (princ-to-string active-id))
                                  (progn (setf pw-muted (equal "1" (fourth argv)))
                                         (values "" "" 0 nil))
                                  (values "" "not found" 1 nil)))
                             (t (values "" "unknown" 1 nil)))))))
    (amp:deck-poll-state b)
    (run-check "Browser MPRIS reads real PipeWire stream volume over stale MPRIS volume"
      (and (eql 54 (amp::player-stream-id b))
           (< (abs (- 0.70f0 (amp:deck-volume b))) 0.001f0)
           (< (abs (- 0.10d0 mpris-vol)) 0.001d0)))
    (amp:deck-set-volume b 0.35f0)
    (run-check "Browser volume writes to PipeWire stream and normalizes stale MPRIS volume to 1.0"
      (and (< (abs (- 0.35f0 pw-vol)) 0.001f0) (not pw-muted)
           (< (abs (- 1.0d0 mpris-vol)) 0.001d0)))
    (amp:deck-set-volume b 0.0f0)
    (amp:deck-poll-state b)
    (run-check "Zero volume mutes the PipeWire stream and reports 0"
      (and pw-muted (zerop (amp:deck-volume b))))
    ;; Stream recreated on a new node ID: stale 54 fails wpctl, re-discovery picks 61.
    (setf active-id 61)
    (amp:deck-set-volume b 0.45f0)
    (run-check "Recreated browser PipeWire stream is rediscovered and updated on retry"
      (and (eql 61 (amp::player-stream-id b)) (not pw-muted)
           (< (abs (- 0.45f0 pw-vol)) 0.001f0)))
    ;; Stream temporarily absent (paused): queue pending stream volume and apply on reappear.
    (setf pw-present nil (amp::player-stream-id b) nil (amp::player-stream-checked-until b) 0
          bus-calls nil)
    (amp:deck-set-volume b 0.25f0)
    (run-check "Volume change while browser stream is absent queues without writing MPRIS volume"
      (and (amp::stream-volume-pending-p b)
           (not (some (lambda (c) (member "set-property" c :test #'equal)) bus-calls))))
    (setf pw-present t active-id 77 pw-vol 1.0f0 (amp::player-stream-checked-until b) 0)
    (amp:deck-poll-state b)
    (run-check "Queued browser volume applies as soon as the PipeWire stream reappears"
      (and (eql 77 (amp::player-stream-id b)) (not (amp::stream-volume-pending-p b))
           (< (abs (- 0.25f0 pw-vol)) 0.001f0)
           (< (abs (- 0.25f0 (amp:deck-volume b))) 0.001f0)))
    ;; Fallback to MPRIS Volume when PipeWire is unavailable.
    (setf pw-available nil (amp::player-stream-id b) nil (amp::player-stream-checked-until b) 0)
    (amp:deck-set-volume b 0.60f0)
    (run-check "When PipeWire is unavailable, browser volume falls back to MPRIS"
      (< (abs (- 0.60d0 mpris-vol)) 0.001d0)))
  ;; Native non-browser players keep using MPRIS Volume without probing PipeWire.
  (let* ((pw-called nil) (mpris-set nil)
         (native (make-instance 'amp:mpris-cockpit-backend
                   :runner (lambda (argv &key timeout output-limit)
                             (declare (ignore timeout output-limit))
                             (cond
                               ((equal "playerctl" (first argv))
                                (if (equal "metadata" (third argv))
                                    (values (format nil "~{~A~}"
                                              (loop for s in '("mpv" "Playing" "Artist" "Song" "" "0" "60000000" "0.8" "" "Off" "None")
                                                    for i from 0 unless (zerop i) collect (code-char 31)
                                                    collect s))
                                            "" 0 nil)
                                    (progn (setf mpris-set argv) (values "" "" 0 nil))))
                               (t (values "" "" 1 nil))))
                   :pw-runner (lambda (argv &rest keys)
                                (declare (ignore argv keys))
                                (setf pw-called t)
                                (values "" "" 1 nil)))))
    (amp:deck-poll-state native)
    (amp:deck-set-volume native 0.50f0)
    (run-check "Non-browser MPRIS players keep native MPRIS volume without PipeWire probing"
      (and (not pw-called)
           (equal mpris-set '("playerctl" "--player" "mpv" "volume" "0.500")))))
  ;; Firefox MPRIS YTM Like bridge integration and route telemetry summary.
  (let* ((liked nil) (bridge-live t)
         (props (firefox-properties "Playing"))
         (b (make-instance 'amp:mpris-cockpit-backend
              :runner (lambda (argv &rest args)
                        (declare (ignore args))
                        (cond ((equal "playerctl" (first argv)) (values "" "" 127 nil))
                              ((member "ListNames" argv :test #'equal)
                               (values "{\"type\":\"as\",\"data\":[[\"org.mpris.MediaPlayer2.firefox.instance_42\"]]}" "" 0 nil))
                              ((member "GetConnectionUnixProcessID" argv :test #'equal)
                               (values "{\"type\":\"u\",\"data\":[4242]}" "" 0 nil))
                              (t (values props "" 0 nil))))
              :pw-runner (lambda (argv &rest args)
                           (declare (ignore args))
                           (cond ((equal "pw-dump" (first argv))
                                  (values "[{\"id\":54,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Stream/Output/Audio\",\"application.process.id\":4242,\"application.name\":\"Firefox\"}}}]" "" 0 nil))
                                 ((equal "get-volume" (second argv))
                                  (values "Volume: 0.70" "" 0 nil))
                                 (t (values "" "" 0 nil))))
              :like-bridge (lambda (op)
                             (when bridge-live
                               (ecase op
                                 (:state (if liked :liked :unliked))
                                 (:toggle (setf liked (not liked)) (if liked :liked :unliked))))))))
    (amp:deck-poll-state b)
    (run-check "Firefox MPRIS enables Like when bridge reports YTM state and shows PW telemetry"
      (and (amp:deck-like-available-p b) (not (amp:deck-liked-p b))
           (equal "FIREFOX | YTM | PW #54 | 48 kHz STEREO" (amp::backend-route-summary b))))
    (amp:deck-toggle-like b)
    (run-check "Firefox MPRIS Like toggles through bridge and latches liked state"
      (and (amp:deck-like-available-p b) (amp:deck-liked-p b)))
    (setf bridge-live nil (amp::player-like-checked-until b) 0)
    (amp:deck-poll-state b)
    (run-check "Firefox MPRIS hides Like cleanly when bridge or YTM tab disappears"
      (and (not (amp:deck-like-available-p b)) (not (amp:deck-liked-p b))))))

(defun monitor-test (directory)
  ;; Exercise a real blocking binary pipe and process teardown. This fixture
  ;; never connects to PipeWire. It sleeps after delivering one stereo frame.
  (let* ((path (merge-pathnames "fake-cat" directory))
         (tap (make-instance 'amp:pw-tap :program (namestring path) :target "browser"))
         (received nil)
         (pcm (amp::zeros 1024)))
    (with-open-file (out path :direction :output :if-exists :error)
      (format out "#!/bin/sh~%printf '\\000\\000\\200\\077'~%head -c 4092 /dev/zero~%exec sleep 5~%"))
    (sb-posix:chmod (namestring path) #o700)
    (unwind-protect
         (progn
           (setf (amp::tap-consumer tap) (lambda (block) (setf received (copy-seq block))))
           (amp:tap-start tap)
           (run-check "Monitor publishes one complete snapshot from a fragmented pipe"
             (and (equal '("--target" "browser" "-") (last (amp::tap-argv tap) 3))
                  (loop repeat 200 thereis (amp:tap-snapshot tap pcm) do (sleep 0.005))
                  (= 1 (aref pcm 0)) (zerop (aref pcm 1023))
                  (not (amp:tap-snapshot tap pcm))))
           (run-check "Afterimage receives the same complete stereo frame as the spectrum"
             (equalp received pcm)))
      (amp:tap-stop tap))
    (run-check "Disconnect reaps the blocked monitor thread and child"
      (and (not (amp::tap-thread tap)) (not (amp::tap-process tap)) (not (amp::tap-problem tap))))))

(defun artwork-tests (directory)
  (let* ((amp:*art-cache-dir* directory) (amp::*covers* nil)
         (file (merge-pathnames "local art.png" directory))
         (local (format nil "file://~Alocal%20art.png" (namestring directory)))
         (url "https://art.example.invalid/front.webp")
         (calls 0)
         (amp::*art-runner*
           (lambda (argv &key timeout output-limit)
             (declare (ignore output-limit))
             (incf calls)
             (assert (and (equal "curl" (first argv)) (equal url (car (last argv)))
                          (equal "=https" (second (member "--proto-redir" argv :test #'equal)))
                          (equal "2097152" (second (member "--max-filesize" argv :test #'equal)))
                          (equal "5" (second (member "--max-time" argv :test #'equal))) (<= timeout 6)))
             (uiop:copy-file file (second (member "--output" argv :test #'equal)))
             (values "" "" 0 nil))))
    (generix.image:write-rgba-png file
      (make-array 16 :element-type '(unsigned-byte 8)
                     :initial-contents '(255 255 255 255 255 0 0 0 22 180 240 255 12 12 12 255)) 2 2)
    (let ((first (amp::load-cover local)))
      (run-check "Percent-encoded file URI uses the native decoder and the decoded LRU"
        (and (typep (amp::cover-image first) 'generix.image:generix-image)
             (eq first (amp::load-cover local)) (zerop calls)))
      (run-check "Dominant color ignores white, grey and transparent saturated pixels"
        (= #x16b4f0ff (amp::cover-accent first))))
    (run-check "No nonlocal file or unsupported scheme reaches the runner"
      (and (notany #'amp::load-cover '("file://server/home/foo" "file:///bad%00file" "ftp://host/"
                                      "http://host/x" "data:image/png,..." "https:///x" "https://a@b/x"))
           (zerop calls)))
    (run-check "Bounded HTTPS download publishes a valid .img atomically"
      (and (amp::load-cover url) (probe-file (amp::art-path url)) (= 1 calls)))
    (setf amp::*covers* nil)
    (run-check "A cold memory cache decodes from disk without another transfer"
      (and (= #x16b4f0ff (amp::cover-accent (amp::load-cover url))) (= 1 calls)))
    (let ((image (amp::cover-image (amp::load-cover url))))
      (dotimes (i 16) (amp::cache-cover i (amp::make-cover :key i :image image)))
      (run-check "The LRU evicts its oldest decoded image"
        (and (= 16 (length amp::*covers*)) (not (amp::cache-cover url)))))
    (when (some #'find-executable-in-path '("magick" "convert" "ffmpeg"))
      (let ((webp (merge-pathnames "one.img" directory)))
        ;; One lossless WebP pixel, including RIFF and VP8L headers.
        (with-open-file (out webp :direction :output :element-type '(unsigned-byte 8))
          (write-sequence #(82 73 70 70 26 0 0 0 87 69 66 80 86 80 56 76 13 0 0 0
                            47 0 0 0 16 7 16 17 17 136 136 254 7 0) out))
        (run-check "An extensionless WebP cover decodes through the external helper"
          (= 1 (generix.image:image-width (amp::decode-art webp))))))))

(defun cockpit-tests ()
  (let* ((response "{\"paused\":false,\"liked\":\"true\",\"artwork\":[
                     {\"src\":\"small\",\"sizes\":\"96x96\"},
                     {\"src\":\"full\",\"sizes\":\"128x128 512x512\"},
                     {\"src\":\"mid\",\"sizes\":\"320x320\"}],
                     \"queue\":[{\"index\":5,\"title\":\"Sunrise\",\"artist\":\"Ko\",\"duration\":\"3:17\"}]}")
         (form nil)
         (b (make-instance 'amp:nyxt-ytm-backend :transport
              (lambda (endpoint op source)
                (declare (ignore endpoint op))
                (setf form source)
                (if (search "stringify" source) (prin1-to-string (list "media" response)) "(\"ok\")")))))
    (run-check "Highest resolution wins even when artwork is unsorted"
      (and (equal "full" (amp:track-art-url (amp:deck-poll-state b)))
           (search "artwork" form) (search "aria-pressed" form) (search "get-client-rects" form)))
    (run-check "Missing sizes fall back to the last artwork entry"
      (equal "last" (amp:track-art-url (amp:parse-nyxt-media-json
                "{\"paused\":true,\"artwork\":[{\"src\":\"first\"},{\"src\":\"last\"}]}"))))
    (run-check "Like reports DOM state and clicks the player control"
      (and (amp:deck-liked-p b) (amp:deck-toggle-like b)
           (search "like-button" form) (search "(click)" form)))
    (run-check "Queue lengths accept clock labels and ignore invalid or live rows"
      (and (= 197 (amp:track-duration-sec (first (amp:deck-queue b))))
           (= 3705 (amp::queue-duration "1:01:45"))
           (every #'zerop (mapcar #'amp::queue-duration '(nil "Live" "4:60" "2:0" "0:12:999")))))
    (run-check "Jump uses the rendered DOM index and checks the queued title"
      (let ((track (first (amp:deck-queue b))))
        (and (equal "Ko" (amp:track-artist track)) (amp:deck-jump b track)
             (search "Sunrise" form) (search " 5)" form)
             (not (amp:deck-jump b (amp:make-audio-track :title "missing")))))))
  (let* ((location "https://music.youtube.com/watch?v=test&list=LM")
         (search (amp:ytm-search-url "  Café + 100% & #1 ")))
    (run-check "Quick Search escapes UTF-8 and reserved characters and reuses the pinned buffer"
      (and (equal search "https://music.youtube.com/search?q=Caf%C3%A9%20%2B%20100%25%20%26%20%231")
           (equal location (amp:ytm-search-url location))
           (search "ffi-buffer-load" (amp::ytm-source-form :open search))
           (not (amp:ytm-search-url "   ")))))
  (let ((dump "[{\"id\":1,\"info\":{\"state\":\"running\",\"props\":{\"media.class\":\"Audio/Sink\",
                \"node.name\":\"Nyxt\"}}},{\"info\":{\"state\":\"running\",\"props\":{\"node.name\":\"Firefox\",
                \"media.class\":\"Stream/Output/Audio\"}}},{\"info\":{\"state\":\"running\",\"props\":{
                \"media.class\":\"Stream/Output/Audio\",\"application.process.binary\":\"WebKitWebProcess\",
                \"object.serial\":799}}}]")
        (calls 0) (amp::*pw-cache-until* 0) (amp::*pw-cached-target* nil))
    (flet ((runner (argv &key timeout output-limit)
             (incf calls)
             (assert (and (equal argv '("pw-dump")) (<= timeout 1) (plusp output-limit)))
             (values dump "" 0 nil)))
      (run-check "Cached PipeWire discovery prefers a running WebKit stream and ignores sinks"
        (and (equal "799" (amp::discover-browser-target #'runner))
             (equal "799" (amp::discover-browser-target #'runner)) (= 1 calls))))
    (setf amp::*pw-cache-until* 0)
    (run-check "Missing PipeWire graph falls back to the sink monitor"
      (and (not (amp::discover-browser-target (lambda (&rest args) (declare (ignore args)) (error "missing"))))
           (find "{ stream.capture.sink=true stream.monitor=true }"
                 (amp::tap-argv (make-instance 'amp:pw-tap :target nil)) :test #'equal)))))

(defun note-tests (directory)
  (let* ((cal:*daily-notes-directory* directory)
         (amp:*daily-notes-directory* nil)
         (time (encode-universal-time 0 7 14 2 3 2025))
         (track (amp:parse-nyxt-media-json *media-json*))
         (path (amp:log-track-to-daily-note track time))
         (line "- ♫ 14:07 — Test Trio — Red Shift (Helix)"))
    (run-check "Logger uses Calendar's directory and template"
      (and (equal (truename path) (truename (merge-pathnames "2025-03-02.md" directory)))
           (search line (uiop:read-file-string path))))
    (amp:log-track-to-daily-note (amp:make-audio-track :title (format nil "New~%[[Link]]")) time)
    (let ((text (uiop:read-file-string path)))
      (run-check "Atomic append preserves previous entries and neutralizes metadata markup"
        (and (search line text) (search "New &#91;&#91;Link" text))))))

(with-checks ("LispAmp signal and transports")
  (analyzer-tests)
  (transport-tests)
  (bus-tests)
  (browser-stream-volume-tests)
  (cockpit-tests)
  (with-temp-dir (directory "lispamp-art-" :in "build/") (artwork-tests directory))
  (with-temp-dir (dir "lispamp-monitor-" :in "build/") (monitor-test dir))
  (with-temp-dir (dir "lispamp-note-" :in "build/") (note-tests dir)))

(defun pump (s &optional (steps 4))
  (dotimes (i steps) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (png w h) (capture-session-png s path)
    (run-check path (and (= w 1120) (= h 760) (probe-file png)))))

(defun check-idle (s root)
  (generix.notifications:dismiss-notification :all)
  (pump s 16)
  (sb-ext:gc :full t)
  (when (fboundp 'sb-impl::run-pending-finalizers)
    (funcall 'sb-impl::run-pending-finalizers))
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (let ((paints (ui-paint-count root)) (uploads (ui-upload-count root))
        (before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (run-check (format nil "4096 paused session steps allocated ~D B" bytes)
        (and (zerop bytes) (= paints (ui-paint-count root)) (= uploads (ui-upload-count root)))))))

(defun menu-tests (s)
  (let* ((calls 0)
         (generix.nyxt-bridge:*nyxt-transport*
           (lambda (endpoint op source)
             (declare (ignore endpoint source))
             (assert (eq op :lispamp))
             (incf calls)
             (prin1-to-string (list "media" "{\"title\":\"Standby\",\"paused\":true}")))))
    (run-check "The Apps drawer command opens LispAmp"
      (generix.desktop-menu:desktop-menu-item-invoke
       (generix.desktop-menu:find-desktop-menu-item :lispamp) (session-engine s)))
    (let ((app (amp::active-deck)))
      (loop repeat 100 while (amp::busy-p app) do (pump s 1))
      (run-check "An existing Nyxt player is primary, including when paused"
        (and (typep (amp:lispamp-backend app) 'amp:nyxt-ytm-backend)
             (equal "Standby" (getf (amp:lispamp-now-playing-snapshot) :title))))
      (check-idle s (ui-app-root app))
      (run-check "Paused Nyxt remains disconnected from audio and is never re-polled"
        (and (= 1 calls) (not (amp::current-tap app)))))
    (amp:toggle-lispamp)
    (pump s)))

(defun late-player-tests (s)
  (let* ((ready nil) (queries 0) (props (firefox-properties "Paused"))
         (bus-name "org.mpris.MediaPlayer2.firefox")
         (generix.nyxt-bridge:*nyxt-transport* (lambda (&rest args) (declare (ignore args)) "(\"missing\")"))
         (amp::*player-runner*
           (lambda (argv &rest args)
             (declare (ignore args))
             (cond ((equal "playerctl" (first argv)) (values "" "" 127 nil))
                   ((member "ListNames" argv :test #'equal)
                    (incf queries)
                    (values (if ready
                                (format nil "{\"type\":\"as\",\"data\":[[~S]]}" bus-name)
                                "{\"type\":\"as\",\"data\":[[]]}") "" 0 nil))
                   (t (values props "" 0 nil)))))
         (win (amp:open-lispamp)) (app (native-window-app win))
         (nyxt (amp:lispamp-backend app)))
    (flet ((settle ()
             (pump s)
             (loop repeat 100 while (amp::busy-p app) do (pump s 1))
             (assert (not (amp::busy-p app)))))
      (settle)
      (run-check "An empty deck explains how to retry"
        (and (= queries 1) (search "refocus" (amp:deck-status nyxt))))
      (setf ready t (amp::deck-focused-p app) nil)
      (settle)
      (run-check "Refocusing the default deck discovers a late Firefox player and updates Now Playing"
        (and (= queries 2) (typep (amp:lispamp-backend app) 'amp:mpris-cockpit-backend)
             (equal "Red Shift" (getf (amp:lispamp-now-playing-snapshot) :title))))
      (run-check "Firefox gets a readable source, transport and standby recovery"
        (flet ((node (id) (amp::widget app id)))
          (and (equal "YouTube Music / Firefox" (ui-label-text (node :source)))
               (equal "Red Shift" (ui-label-text (node :ticker)))
               (equal "" (ui-label-text (node :notice)))
               (equal "PAUSED" (ui-label-text (node :playing)))
               (ui-value (node :pause)) (ui-enabled-p (node :seek))
               (ui-enabled-p (node :volume)) (ui-visible-p (node :raise-player))
               (not (ui-enabled-p (node :shuffle))) (not (ui-enabled-p (node :repeat)))
               (not (ui-visible-p (node :like))) (not (ui-visible-p (node :up-next))))))
      (capture s "build/lispamp-firefox.png")
      (check-idle s (ui-app-root app))
      (let ((root (ui-app-root app)) (canvas (native-window-canvas win))
            (theme (generix.theme:active-theme)))
        (dotimes (i 8) (ui-render root canvas theme root))
        (let ((before (settled-heap-bytes)))
          (dotimes (i 185) (ui-render root canvas theme root))
          (let ((bytes (- (settled-heap-bytes) before)))
            (run-check (format nil "185 paused Firefox paints allocated ~D B" bytes) (zerop bytes)))))
      (setf props "{\"type\":\"a{sv}\",\"data\":[{
                     \"PlaybackStatus\":{\"data\":\"Stopped\"},\"CanGoNext\":{\"data\":false},
                     \"CanPlay\":{\"data\":true},\"CanGoPrevious\":{\"data\":true},
                     \"CanSeek\":{\"data\":false},\"Shuffle\":{\"data\":false},
                     \"Position\":{\"data\":2500000},\"LoopStatus\":{\"data\":\"None\"}}]}"
            (amp::remaining-p app) t)
      (amp::request-deck app :poll)
      (settle)
      (flet ((node (id) (amp::widget app id)))
        (run-check "A stream with no duration keeps elapsed time and blank total"
          (and (equal "00:02" (ui-label-text (node :clock))) (not (ui-enabled-p (node :clock)))
               (equal "--:--" (ui-label-text (node :duration))) (not (ui-enabled-p (node :seek)))))
        (run-check "Stopped Firefox respects explicit denials and optional controls set to off"
          (and (ui-value (node :stop)) (equal "STOPPED" (ui-label-text (node :playing)))
               (ui-enabled-p (node :shuffle)) (ui-enabled-p (node :repeat))
               (ui-enabled-p (node :play)) (ui-enabled-p (node :prev))
               (not (ui-enabled-p (node :next))) (not (ui-enabled-p (node :mini-next)))
               (not (ui-enabled-p (node :mute))) (not (ui-enabled-p (node :volume)))
               (equal "--" (ui-label-text (node :vol-text)))
               (not (amp:lispamp-handle-media-command :next app))
               (not (amp::request-deck app :volume 0.8f0)) (not (amp::busy-p app)))))
      (setf bus-name "org.mpris.MediaPlayer2.radio"
            props "{\"type\":\"a{sv}\",\"data\":[{
                    \"PlaybackStatus\":{\"data\":\"Paused\"},\"CanControl\":{\"data\":false},
                    \"Volume\":{\"data\":0.4}}]}")
      (amp::request-deck app :poll)
      ;; Pretend a click was waiting while discovery switched services.
      (setf (amp::pending app) (list (list :prev nil)))
      (settle)
      (run-check "A new read-only MPRIS target drops stale input and disables all transports"
        (and (= queries 4) (null (amp::pending app))
             (equal "MPRIS / radio" (ui-label-text (amp::widget app :source)))
             (every (lambda (id) (not (ui-enabled-p (amp::widget app id))))
                    '(:play :pause :mini-play :stop :prev :next :volume :mute :seek :shuffle :repeat))))
      (amp::choose-source app nyxt :poll)
      (settle)
      (setf (amp::deck-focused-p app) nil)
      (settle)
      (run-check "Manual Nyxt selection prevents rediscovery even when the buffer is missing"
        (and (= queries 4) (eq nyxt (amp:lispamp-backend app)) (null (amp::current-track app)))))
    (amp:toggle-lispamp)
    (pump s)))

(defclass counting-tap ()
  ((starts :initform 0 :accessor starts)
   (stops :initform 0 :accessor stops)))
(defmethod amp:tap-start ((tap counting-tap)) (incf (starts tap)))
(defmethod amp:tap-stop ((tap counting-tap)) (incf (stops tap)))

(defun lifecycle-tests ()
  ;; A real asynchronous deck with controlled Nyxt replies and no hardware.
  (let* ((paused nil) (tap (make-instance 'counting-tap))
         (backend (make-instance 'amp:nyxt-ytm-backend
                    :transport
                    (lambda (endpoint op form)
                      (declare (ignore endpoint op))
                      (cond ((search "stringify" form)
                             (prin1-to-string
                              (list "media" (if paused "{\"title\":\"Red Shift\",\"paused\":true}" *media-json*))))
                            (t (setf paused (not (null (search "(pause)" form)))) "(\"ok\")")))))
         (app (make-instance 'amp:lispamp-app :backend backend :tap-factory (constantly tap))))
    (flet ((settle ()
             (loop repeat 200 while (amp::busy-p app)
                   do (amp::publish-reply app (get-internal-real-time)) (sleep 0.005))
             (assert (not (amp::busy-p app)))))
      (settle)
      (run-check "Playing starts exactly one tap" (and (= 1 (starts tap)) (eq tap (amp::current-tap app))))
      (amp::cycle-visualizer app) (amp::cycle-visualizer app) (amp::cycle-visualizer app)
      (run-check "Scope and VU share a monitor, off disconnects"
        (and (= 1 (starts tap)) (= 1 (stops tap)) (not (amp::current-tap app))))
      (amp::cycle-visualizer app)
      (amp:lispamp-handle-media-command :pause app) (settle)
      (run-check "A paused Nyxt reply releases the reader"
        (and (= 2 (stops tap)) (not (amp::current-tap app))))
      (amp:lispamp-handle-media-command :play app) (settle)
      (amp:lispamp-handle-media-command :stop app) (settle)
      (run-check "Stop releases the reader" (and (= 3 (stops tap)) (not (amp::current-tap app))))
      (amp:lispamp-handle-media-command :play app) (settle)
      (app-window-closing app nil)
      (run-check "Window close releases a live reader and rejects further commands"
        (and (= 4 (starts tap) (stops tap)) (null (amp::current-tap app))
             (not (amp:lispamp-handle-media-command :play app)))))))

(defun player-layout-tests ()
  ;; Render without a window to exercise exact Workbench split widths, even
  ;; below the host's minimum floating size. No audio clock or browser.
  (let* ((original (generix.theme:active-theme))
         (app (make-instance 'amp:lispamp-app
                :backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0) :playing-p nil)))
         (root (ui-app-root app)) (canvas (generix.canvas:make-rgba-canvas 1280 720)))
    (labels ((node (id) (amp::widget app id))
             (reachable (id)
               (let ((n (node id)))
                 (and (plusp (ui-w n)) (plusp (ui-h n))
                      (<= 0 (ui-x n) (+ (ui-x n) (ui-w n)) (ui-w root))
                      (<= 0 (ui-y n) (+ (ui-y n) (ui-h n)) (ui-h root))
                      (eq n (ui-hit-test root (+ (ui-x n) (floor (ui-w n) 2))
                                              (+ (ui-y n) (floor (ui-h n) 2)))))))
             (arrange (w h)
               (generix.ui::ensure-layout root w h)
               (ui-render root canvas (generix.theme:active-theme) root))
             (paints (name)
               (let ((theme (generix.theme:active-theme)))
                 (dotimes (i 6) (ui-render root canvas theme root))
                 (let ((before (settled-heap-bytes)))
                   (dotimes (i 100) (ui-render root canvas theme root))
                   (let ((n (- (settled-heap-bytes) before)))
                     (run-check (format nil "100 ~A paints allocated ~D B" name n) (zerop n)))))))
      (unwind-protect
           (progn
             (loop repeat 200 while (amp::loading-key app)
                   do (amp::publish-cover app) (sleep 0.002))
             (assert (amp:album-art app))
             (dolist (theme (generix.theme:list-themes))
               (generix.theme:set-active-theme theme)
               (run-check (format nil "Full and narrow layouts hit every control on ~A" (generix.theme:theme-name theme))
                 (loop for (w h) in '((288 372) (360 392) (507 385) (508 365) (586 345) (588 292)
                                        (625 300) (772 320) (860 348) (1220 655))
                       always (progn
                                (arrange w h)
                                (every #'reachable '(:col :dock-amp :shade :art :source :like :clock :scope
                                                   :seek :prev :play :pause :stop :next :repeat :shuffle
                                                   :mute :volume :pl :visual))))))
             (generix.theme:set-active-theme original)
             (arrange 360 392)
             (run-check "A narrow title wraps at a word boundary before scrolling"
               (and (plusp (amp::line-break-at (node :ticker))) (zerop (amp::ticker-span (node :ticker)))))
             (paints "narrow two-line")
             (let ((before (amp:deck-volume (amp:lispamp-backend app))))
               (ui-handle-pointer (node :volume) :press (+ 4 (ui-x (node :volume))) (ui-y (node :volume)) 272 0)
               (let ((generix.ui::*captured-target* (node :volume)))
                 (ui-handle-pointer (node :volume) :cancel 0 0 272 0))
               (run-check "Cancelling a fader drag restores the original volume"
                 (= before (amp:deck-volume (amp:lispamp-backend app)))))
             (let ((key (node :play)))
               (ui-handle-pointer key :press (+ 4 (ui-x key)) (+ 4 (ui-y key)) 272 0)
               (run-check "Pressed keys have a real captured state" (ui-pressed-p key))
               (ui-handle-pointer key :release 0 0 272 0)
               (run-check "Releasing outside does not send Play"
                 (not (amp:track-playing-p (amp::current-track app)))))
             (amp::toggle-drawer app)
             (dolist (tab '(:recent :up-next :pinned :sources))
               (amp::set-drawer-tab app tab)
               (arrange 288 594)
               (run-check (format nil "Drawer actions fit a narrow pane on ~A" tab)
                 (and (every #'reachable '(:recent :up-next :pinned :sources :close-drawer :log))
                      (case tab
                        (:pinned (every #'reachable '(:url :pin :search)))
                        (:sources (every #'reachable (cons :open-ytm (amp::sources app))))
                        (t t)))))
             (run-check "Source actions stay reachable on a short output"
               (loop for (w h) in '((288 438) (485 448) (588 420) (860 420))
                     always (progn (arrange w h)
                                   (every #'reachable (append '(:clock :prev :next :art :mute :volume :source
                                                                 :seek :open-ytm :close-drawer)
                                                               (amp::sources app))))))
             (amp::set-drawer-tab app :up-next) (arrange 860 555)
             (paints "queue")
             (amp::show-inline app)
             (arrange 288 438)
             (run-check "Even at 288 by 438, the picture leaves room for the complete visual controls"
               (and (>= (ui-h (amp::visuals-view (amp::rack app))) 52)
                    (>= (ui-h (node :trim-panel)) 26)
                    (every #'reachable '(:back-scene :next-scene :edit-visual :full-visual :hide-visual
                                         :trim-name :trim-value-slider))))
             (amp::hide-inline app)
             (amp::toggle-shade app)
             (arrange 350 28)
             (run-check "Shade keeps the meter and all mini keys clickable"
               (every #'reachable '(:mini-open :mini-scope :mini-prev :mini-play :mini-next :unshade)))
             (paints "shade"))
        (generix.theme:set-active-theme original)
        (app-window-closing app nil)
        (generix.canvas:destroy-rgba-canvas canvas)))))

(defun studio-deck-tests (dir)
  (let* ((amp:*prefs-file* (merge-pathnames "test-lispamp-prefs.sexp" dir))
         (original (generix.theme:active-theme))
         (backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0) :playing-p t))
         (app (make-instance 'amp:lispamp-app :backend backend))
         (root (ui-app-root app))
         (canvas (generix.canvas:make-rgba-canvas 1360 1200)))
    (labels ((node (id) (amp::widget app id))
             (save-canvas (path)
               (let* ((w (generix.canvas:canvas-width canvas))
                      (h (generix.canvas:canvas-height canvas))
                      (sap (generix.canvas:canvas-sap canvas))
                      (rgba (make-array (* w h 4) :element-type '(unsigned-byte 8))))
                 (dotimes (i (* w h))
                   (let ((o (* i 4)))
                     (setf (aref rgba o) (sb-sys:sap-ref-8 sap (+ o 2))
                           (aref rgba (+ o 1)) (sb-sys:sap-ref-8 sap (+ o 1))
                           (aref rgba (+ o 2)) (sb-sys:sap-ref-8 sap o)
                           (aref rgba (+ o 3)) (sb-sys:sap-ref-8 sap (+ o 3)))))
                 (generix.image:write-rgba-png path rgba w h)))
             (render-at (w h)
               (generix.ui::ensure-layout root w h)
               (ui-render root canvas (generix.theme:active-theme) root)))
      (unwind-protect
           (progn
             (loop repeat 200 while (amp::loading-key app)
                   do (amp::publish-cover app) (sleep 0.002))
             (dotimes (i 18) (amp::animate-deck app (get-internal-real-time)))
             (let ((snap (amp:lispamp-now-playing-snapshot app)))
               (run-check "Now-playing snapshot includes live track position and duration"
                 (and (> (getf snap :position) 0f0) (> (getf snap :duration) 0f0))))
             (run-check "Default preferences enable studio bays and keep background EQ off"
               (and (amp:deck-pref app :tall-deck) (amp:deck-pref app :multi-meter)
                    (amp:deck-pref app :signal-strip) (amp:deck-pref app :keybinds)
                    (not (amp:deck-pref app :bar-meter-background))))
             ;; Background bar EQ preference controls dormant monitoring.
             (setf (amp::dormant-p app) t)
             (run-check "Dormant deck stops visualizing when Background Bar EQ is off"
               (not (amp::visualizing-p app)))
             (amp:set-deck-pref app :bar-meter-background t)
             (run-check "Enabling Background Bar EQ keeps dormant audio analysis active and persists"
               (and (amp::visualizing-p app) (probe-file amp:*prefs-file*)))
             ;; Verify persistence across a fresh app instance.
             (let ((reloaded (make-instance 'amp:lispamp-app
                               :backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0) :playing-p nil))))
               (unwind-protect
                    (run-check "Fresh LispAmp instance reloads saved preferences from disk"
                      (and (amp:deck-pref reloaded :bar-meter-background)
                           (amp:deck-pref reloaded :tall-deck)))
                 (app-window-closing reloaded nil)))
             (amp:set-deck-pref app :bar-meter-background nil)
             (setf (amp::dormant-p app) nil)
             ;; Tall studio layout on dark & light themes + 0 B steady-state paint gate.
             (generix.theme:set-active-theme :litho-charcoal)
             (render-at 1360 1200)
             (save-canvas "build/lispamp-studio-dark.png")
             (run-check "Tall studio pane caps faceplate and displays signal, multi-meter, lower deck and keybinds"
               (and (<= (ui-h (node :face)) 380)
                    (ui-visible-p (node :signal-strip)) (> (ui-h (node :signal-strip)) 20)
                    (ui-visible-p (node :multi-meter)) (>= (ui-h (node :multi-meter)) 136)
                    (ui-visible-p (node :tall-bay)) (>= (ui-h (node :tall-bay)) 200)
                    (ui-visible-p (node :keybinds)) (>= (ui-h (node :keybinds)) 20)))
             (let ((theme (generix.theme:active-theme)))
               (dotimes (i 6) (ui-render root canvas theme root))
               (let ((before (settled-heap-bytes)))
                 (dotimes (i 100) (ui-render root canvas theme root))
                 (let ((bytes (- (settled-heap-bytes) before)))
                   (run-check (format nil "100 tall studio paints allocated ~D B" bytes) (zerop bytes)))))
             (generix.theme:set-active-theme :litho-stone)
             (render-at 1360 1200)
             (save-canvas "build/lispamp-studio-light.png")
             ;; Toggling prefs hides individual bays cleanly.
             (amp:set-deck-pref app :multi-meter nil)
             (amp:set-deck-pref app :keybinds nil)
             (render-at 1360 1200)
             (run-check "Disabling Multi-Meter and Keybinds hides those bays"
               (and (not (ui-visible-p (node :multi-meter)))
                    (not (ui-visible-p (node :keybinds)))
                    (ui-visible-p (node :tall-bay))))
             (amp::reset-prefs app)
             ;; Preferences panel opens via comma and closes via Escape, with 0 B paint.
             (generix.theme:set-active-theme :litho-charcoal)
             (amp::deck-key app #x2c 0 1)
             (render-at 1360 1200)
             (save-canvas "build/lispamp-prefs.png")
             (run-check "Comma opens Preferences panel and hides studio bays"
               (and (amp::prefs-open-p app)
                    (not (ui-visible-p (node :tall-bay)))
                    (not (ui-visible-p (node :multi-meter)))))
             (let ((theme (generix.theme:active-theme)))
               (dotimes (i 6) (ui-render root canvas theme root))
               (let ((before (settled-heap-bytes)))
                 (dotimes (i 100) (ui-render root canvas theme root))
                 (let ((bytes (- (settled-heap-bytes) before)))
                   (run-check (format nil "100 Preferences paints allocated ~D B" bytes) (zerop bytes)))))
             (amp::deck-key app #xff1b 0 1)
             (render-at 1360 1200)
             (run-check "Escape closes Preferences panel and restores tall studio bays"
               (and (not (amp::prefs-open-p app))
                    (ui-visible-p (node :tall-bay))
                    (ui-visible-p (node :multi-meter)))))
        (generix.theme:set-active-theme original)
        (app-window-closing app nil)
        (generix.canvas:destroy-rgba-canvas canvas)))))

(defun desktop-tests (s directory)
  (let* ((amp:*daily-notes-directory* directory) (cal:*daily-notes-directory* directory)
         (navigation nil)
         (generix.nyxt-bridge:*nyxt-transport*
           (lambda (endpoint op source)
             (declare (ignore endpoint op))
             ;; Record the request without posting a real browser-focus event.
             (when (search "ffi-buffer-load" source) (setf navigation source))
             "(\"missing\")"))
         (backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0)))
         (win (amp:open-lispamp :backend backend)) (app (native-window-app win))
         (eng (session-engine s)) (root (ui-app-root app)))
    (labels ((node (id) (amp::widget app id))
             (key (ch) (window-handle-key win eng 0 (char-code ch) 0 1) (pump s 2))
             (click (id &optional (button 272))
               (pump s 2)
               (let* ((n (if (typep id 'ui-node) id (node id))) (entry (window-entry win))
                      (x (+ (ui-x n) (floor (ui-w n) 2))) (y (+ (ui-y n) (floor (ui-h n) 2)))
                      (sx (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)))
                      (sy (+ y (surface-entry-y entry) (generix.ui::root-origin-y root))))
                 (assert (eq n (ui-hit-test root x y)) () "Obscured control ~A" id)
                 (window-handle-pointer-button win eng sx sy button 1 0)
                 (window-handle-pointer-button win eng sx sy button 0 0))
               (pump s 2)))
      (pump s 8)
      (let* ((entry (window-entry win))
             (home (surface-entry-activity entry))
             (away (if (eq home :web) :dev :web))
             (z (surface-entry-z-order entry)))
        (invoke-command 'switch-activity away)
        (assert (not (member entry (engine-list-active-surfaces eng))))
        (run-check "Now Playing follows the same floating deck across Activities"
          (and (eq entry (funcall *now-playing-open-fn*))
               (eq home (engine-active-activity eng))
               (eq home (surface-entry-activity entry))
               (member entry (engine-list-active-surfaces eng))
               (= (surface-entry-id entry) (engine-focused-surface-id eng))
               (> (surface-entry-z-order entry) z)
               (eq app (amp::active-deck)))))
      (run-check "Apps drawer, default deck and now-playing snapshot"
        (let ((snap (amp:lispamp-now-playing-snapshot)))
          (and (generix.desktop-menu:find-desktop-menu-item :lispamp)
               (not (amp::drawer-p app)) (eq backend (amp:lispamp-backend app))
               (equal "02:47" (ui-label-text (node :clock)))
               (equal "Glass Meridian" (getf snap :artist))
               (getf snap :playing-p) (typep (getf snap :track) 'amp:audio-track)
               (= 6 (length (getf snap :levels))) (some #'plusp (getf snap :levels)))))
      (loop repeat 100 until (amp:album-art app) do (pump s 1))
      (run-check "The mock deck uses a decoded image and sampled accent in the real bay"
        (and (typep (amp:album-art app) 'generix.image:generix-image)
             (eq (ui-object (node :art)) (amp:album-art app))
             (= (amp:dominant-accent (amp:album-art app)) (amp::deck-tint app))))
      (let ((art (node :art)) (scope (node :scope)))
        (run-check "Large square sleeve and a full-width twenty-band display share the readout"
          (and (>= (ui-w art) 152) (>= (ui-h art) 152)
               (= (ui-w art) (ui-h art)) (>= (ui-w scope) 320) (>= (ui-h scope) 42)
               (< (+ (ui-x art) (ui-w art)) (ui-x scope)))))
      (let* ((img (amp:album-art app))
             (c1 (generix.canvas:make-rgba-canvas 200 200))
             (c2 (generix.canvas:make-rgba-canvas 200 200 :scale-fp (* 2 generix.canvas:+canvas-scale-fp-one+))))
        (unwind-protect
             (progn
               (amp::blit-cover c1 img 10 10 156)
               (amp::blit-cover c2 img 10 10 156)
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 64)
                   (amp::blit-cover c1 img 10 10 156)
                   (amp::blit-cover c2 img 10 10 156))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (run-check (format nil "128 1x+2x HiDPI hero blit-cover calls allocated ~D B" bytes)
                     (zerop bytes)))))
          (generix.canvas:destroy-rgba-canvas c1)
          (generix.canvas:destroy-rgba-canvas c2)))
      (capture s "build/lispamp-playing.png")
      (click :clock)
      (run-check "Clock switches to remaining time" (equal "-01:13" (ui-label-text (node :clock))))
      (click :clock)
      (click :pause)
      (run-check "Pause silences the Front Panel meters"
        (let ((snap (amp:lispamp-now-playing-snapshot)))
          (and (not (getf snap :playing-p)) (every #'zerop (getf snap :levels)))))
      (click :play) (click :next) (key #\n) (key #\p)
      (run-check "Buttons and shortcuts navigate the playlist"
        (equal "Sprite DMA" (getf (amp:lispamp-now-playing-snapshot) :title)))
      (click :stop)
      (run-check "Stop resets the counter and lights its own transport key"
        (and (equal "00:00" (ui-label-text (node :clock))) (ui-value (node :stop))
             (not (ui-value (node :pause))) (equal "STOPPED" (ui-label-text (node :playing)))))
      (run-check "Media hook handles transports and lets other commands fall through"
        (and (amp:lispamp-handle-media-command :prev) (amp:lispamp-handle-media-command :play)
             (not (amp:lispamp-handle-media-command :unhandled))))
      (click :seek) (click :volume) (key #\+) (key #\-)
      (run-check "Seek and volume sliders publish new values"
        (and (< 116 (amp:track-position-sec (amp:deck-track backend)) 124)
             (< 0.45 (amp:deck-volume backend) 0.55)))
      (click :mute)
      (run-check "Bitmap mute key silences the selected player"
        (and (zerop (amp:deck-volume backend)) (ui-value (node :mute))))
      (key #\m)
      (run-check "M restores the selected player's previous volume"
        (and (< 0.45 (amp:deck-volume backend) 0.55) (not (ui-value (node :mute)))))
      (click :shuffle) (click :repeat)
      (run-check "Shuffle and repeat toggle" (and (amp:deck-shuffle-p backend) (amp:deck-repeat-p backend)))
      (click :scope)
      (run-check "Click changes bars to scope" (eq :scope (amp:visualizer-mode app)))
      (key #\v)
      (run-check "V cycles to peak and RMS meters" (eq :vu (amp:visualizer-mode app)))
      (key #\v)
      (run-check "Off resets all levels" (and (eq :off (amp:visualizer-mode app))
                                              (every #'zerop (getf (amp:lispamp-now-playing-snapshot) :levels))))
      (key #\v) (click :pl)
      (run-check "Playlist drawer has typed history, pin and source rows"
        (let ((chip (first (ui-children (first (ui-children (node :history))))))
              (pin (first (ui-children (node :pins)))))
          (and (amp::drawer-p app) (eq :spectrum (amp:visualizer-mode app))
               (eq (ui-object chip) (first (amp:lispamp-history app)))
               (eq 'amp:audio-track (present-object (ui-object chip)))
               (eq 'amp:audio-bookmark (ui-ptype pin))
               (eq 'amp:audio-source (ui-ptype (node backend)))
               (equal '(:audio-track :audio-bookmark :audio-source)
                      (loop for n in (list chip pin (node backend))
                            collect (agent:packet-kind (agent:serialize-for-agent (ui-object n))))))))
      (click :source)
      (run-check "The source name opens a picker for the live player"
        (and (eq :sources (amp::drawer-tab app)) (ui-value (node backend))))
      (capture s "build/lispamp-sources.png")
      (click :up-next)
      (capture s "build/lispamp-queue.png")
      (let* ((queue (ui-children (node :queue))) (row (first (ui-children (second queue))))
             (next (amp:track-title (ui-object row))))
        (let ((current (amp::current-track app)))
          (click (second (ui-children (second queue))))
          (run-check "Log on a queued song records it without changing playback"
            (and (eq current (amp::current-track app))
                 (search next (uiop:read-file-string (first (uiop:directory-files directory)))))))
        (click row)
        (run-check "Up Next opens a typed queue item and advances playback"
          (and (eq 'amp:audio-track (ui-ptype row)) (equal next (amp:track-title (amp:deck-track backend)))))
        (click (first (ui-children (second (ui-children (node :queue)))))))
      (let ((url "https://music.youtube.com/search?q=jazz"))
        (click :pinned)
        (click :url)
        (setf (ui-value (node :url)) url)
        (click :pin)
        (run-check "Inline pin prepends a new session bookmark"
          (equal url (amp:bookmark-url (first (amp:lispamp-bookmarks app))))))
      (click :log)
      (run-check "Log writes the displayed track under the temporary Daily directory"
        (search "Glass Meridian" (uiop:read-file-string (first (uiop:directory-files directory)))))
      (amp::request-deck app :seek 167) (amp::request-deck app :volume 0.90f0)
      (dotimes (i 18) (amp::animate-deck app (get-internal-real-time)))
      (pump s)
      (capture s "build/lispamp-deck.png")
      (key #\c)
      (run-check "C selects Amber" (eq :amber (amp:visualizer-palette app)))
      (click :col)
      (run-check "Palette key selects Ice" (eq :ice (amp:visualizer-palette app)))
      (key #\c) (click :like) (key #\v) (key #\v)
      (dotimes (i 12) (amp::animate-deck app (get-internal-real-time)))
      (pump s)
      (run-check "Album tint, analog needles and Like latch are live"
        (and (eq :vu (amp:visualizer-mode app)) (eq :album (amp:visualizer-palette app))
             (every #'plusp (amp::analyzer-needles (amp::analyzer-of app)))
             (amp:deck-liked-p backend) (ui-value (node :like))))
      (capture s "build/lispamp-vu-art.png")
      (click :like) (key #\c)
      (run-check "Phosphor is still available" (eq :phosphor (amp:visualizer-palette app)))
      (key #\c)
      (run-check "Crimson is still available" (eq :crimson (amp:visualizer-palette app)))
      (key #\c)
      (run-check "Like toggles off and palette cycles back to classic"
        (and (not (amp:deck-liked-p backend)) (eq :winamp (amp:visualizer-palette app))))
      (run-check "The title and artist fit on separate lines"
        (and (zerop (amp::ticker-span (node :ticker)))
             (equal "Glass Meridian" (ui-label-text (node :artist)))
             (equal "Neon Cartography" (ui-label-text (node :album)))))
      (amp::set-text app :ticker "Midnight on the Ring Road (Extended 12-inch live mix, side two)")
      (pump s)
      (dotimes (i 55) (amp::animate-deck app (get-internal-real-time)))
      (run-check "Long titles scroll after a short hold" (plusp (amp::ticker-offset (node :ticker))))
      (key #\s)
      (run-check "Windowshade is a 28 px strip" (and (amp::shaded-p app) (= 28 (ui-h (node :mini)))))
      (capture s "build/lispamp-shade.png")
      (click :mini-scope)
      (run-check "A click on the shade meter turns it off and stops the monitor"
        (and (eq :off (amp:visualizer-mode app)) (not (amp::visualizing-p app))))
      (click :mini-scope)
      (run-check "The shade meter can be turned back on directly"
        (and (eq :spectrum (amp:visualizer-mode app)) (amp::visualizing-p app)))
      (click :mini-next) (click :unshade)
      (run-check "Unshade restores the open drawer" (and (not (amp::shaded-p app)) (amp::drawer-p app)))
      (key #\l) (key #\Space)
      (run-check "Paused session releases the monitor and high-rate hook"
        (and (null (amp::current-tap app)) (not (amp::deck-active-p s)) (not (amp::drawer-p app))))
      (check-idle s root)
      (key #\l)
      (click :recent)
      (let* ((row (first (ui-children (node :history)))) (chip (first (ui-children row))))
        (click (second (ui-children row)))
        (run-check "Per-track Log targets the selected presentation"
          (search (amp:track-title (ui-object chip))
                  (uiop:read-file-string (first (uiop:directory-files directory)))))
        (click chip 274)
        (run-check "Middle-click splices a quoted track in the Workbench"
          (let* ((wb (native-window-app (session-workbench-win s)))
                 (field (ui-focused-node (ui-app-root wb))))
            (and (eq :repl (generix.workbench:workbench-mode wb))
                 (search "'(:artist" (ui-value field))
                 (search (amp:track-title (ui-object chip)) (ui-value field)))))
        (click chip)
        (run-check "History opens the exact track in Object Inspector"
          (eq (ui-object chip)
              (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))))))
      (click :art)
      (run-check "The album bay opens the full-size image in Image Viewer"
        (let ((viewer (native-window-app (first (session-native-windows s)))))
          (and (typep viewer 'generix.image-studio:image-viewer-app)
               (eq (amp:album-art app) (viewport-image (generix.image-studio::viewer-viewport viewer))))))
      (click :pinned)
      (click :url)
      (setf (ui-value (node :url)) "chip tunes + jazz")
      (click :search)
      (loop repeat 100 while (amp::busy-p app) do (pump s 1))
      (run-check "Search YTM switches to Nyxt and dispatches the encoded query to the pinned player"
        (and (typep (amp:lispamp-backend app) 'amp:nyxt-ytm-backend)
             (search "set-current-buffer" navigation)
             (search "https://music.youtube.com/search?q=chip%20tunes%20%2B%20jazz" navigation)))
      (amp:toggle-lispamp) (pump s)
      (run-check "Closing the deck removes its public snapshot" (null (amp:lispamp-now-playing-snapshot))))))

(defun visualizer-tests (s dir)
  (let* ((amp::*scene-file* (merge-pathnames "test-visuals.sexp" dir))
         (win (amp:open-lispamp :backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0))))
         (app (native-window-app win)) (eng (session-engine s))
         (key (amp::widget app :visual)) (state (amp::rack app))
         (entry (window-entry win)) (old-y (surface-entry-y entry)) (old-h (surface-entry-height entry)))
    (pump s)
    (let ((x (+ (ui-x key) 10)) (y (+ (ui-y key) 12)))
      (ui-handle-pointer key :press x y 272 0)
      (ui-handle-pointer key :release x y 272 0))
    (pump s)
    (let ((view (amp::visuals-view state)))
      (run-check "Visuals opens an inline GLisp view" (and view (amp::inline-visual-p app)))
      (multiple-value-bind (x y w h)
          (generix.tier1::output-work-area eng (engine-find-output eng (surface-entry-output-id entry)))
        (declare (ignore x w))
        (let ((panel (amp::widget app :trim-panel)))
          (run-check "Expanded visualizer and live slider fit above the Front Panel"
            (and (<= y (surface-entry-y entry))
                 (<= (+ (surface-entry-y entry) (surface-entry-height entry)) (+ y h))
                 (ui-visible-p panel) (>= (ui-h panel) 22)
                 (<= (+ (ui-y panel) (ui-h panel)) (ui-h (ui-app-root app)))))))
      (let ((first (amp::visuals-scene state)))
        (generix.ui::activate (amp::widget app :scope))
        (run-check "Clicking the small display keeps the active GLisp scene"
          (and (eq (amp:visualizer-mode app) :scope) (eq first (amp::visuals-scene state))))
        (setf (amp:visualizer-mode app) :spectrum))
      (dotimes (i 34) (amp::animate-deck app (get-internal-real-time)))
      (run-check "Analyzer history retains separate stereo samples and earlier FFT bands"
        (and (= (aref (amp::visuals-xy state) 13) (aref (amp::stereo-buffer app) 13))
             (some #'plusp (subseq (amp::visuals-rows state) 600))))
      (dolist (scene amp::*factory-scenes*)
        (run-check (amp::scene-title scene) (amp::choose-scene app scene))
        (pump s)
        (let* ((program (shader-view-shader view))
               (uniforms (amp::visual-uniforms view program (generix.theme:active-theme)))
               (color (multiple-value-list
                       (gx.shader:shader-eval-cpu program 0.32f0 0.35f0 640 360 0.32f0 1.0f0 uniforms))))
          (run-check (format nil "~A has a CPU fragment and a rendered frame" (amp::scene-title scene))
            (and (= 4 (length color)) (every #'realp color) (plusp (shader-view-target-width view))
                 (not (shader-view-last-error view))))))
      (capture s "build/lispamp-aurora.png")
      (amp::detach-visual app)
      (run-check "Detaching the picture restores the regular deck's position and height"
        (and (= old-y (surface-entry-y entry)) (= old-h (surface-entry-height entry))))
      (amp::toggle-shade app)
      (pump s)
      (let ((detached (amp::visuals-window state)))
        (run-check "Detaching moves the view and survives shade"
          (and (amp::visualizing-p app)
               (eq (ui-root-of view) (ui-app-root (native-window-app detached)))))
        (window-handle-key detached eng 0 #x66 0 1)
        (pump s)
        (run-check "Fullscreen leaves the entire output to the picture"
          (and (amp::visual-fullscreen-p detached) (not (ui-visible-p (amp::widget app :visual-tools)))
               (not (ui-visible-p (amp::widget app :trim-panel)))))
        (window-handle-key detached eng 0 #xff1b 0 1)
        (pump s)
        (run-check "Escape restores the scene strip"
          (and (not (amp::visual-fullscreen-p detached)) (ui-visible-p (amp::widget app :visual-tools))))
        (window-handle-key detached eng 0 #x76 0 1)
        (pump s)
        (run-check "V wraps from Aurora to Phosphor"
          (equal "Phosphor" (amp::scene-title (amp::visuals-scene state)))))
      (ui-handle-pointer view :press 10 10 273 0)
      (pump s 8)
      (let* ((wb (native-window-app (session-workbench-win s)))
             (r (gethash wb amp::*remixes*)) (preview (amp::remix-preview r))
             (buf (generix.workbench:code-buffer (amp::remix-editor r)))
             (original (amp::remix-source r)) (old (shader-view-shader preview)))
        (run-check "Right-click opens a live Playground for this deck"
          (and (eq :shaders (generix.workbench:workbench-mode wb))
               (eq :remix (amp::music-frame-page (gethash wb amp::*music-frames*)))
               (eq (amp::visuals-preview state) preview)
               (search "phosphor" original) (plusp (shader-view-target-width preview))))
        (labels ((find-slider (node)
                   (if (typep node 'amp::parameter-slider) node
                       (when (typep node 'ui-container) (some #'find-slider (ui-children node))))))
          (ui-handle-pointer (find-slider (amp::remix-parameters r)) :press 0 0 273 0))
        (pump s)
        (let* ((box (amp::remix-mapping r)) (options (ui-children (second (ui-children box))))
               (drive (first (amp::view-controls preview))))
          (generix.ui::activate (fourth options))
          (run-check "Right-click exposes all sources and assigns Beat"
            (and (ui-visible-p box) (= 7 (length options)) (eq :beat (amp::drive-source drive))))
          (setf (amp::drive-gain drive) 145 (amp::drive-smooth drive) 64)
          (let ((spec (second (gx.shader:shader-uniform-specs old))))
            (setf (amp::analyzer-beat (amp::analyzer-of app)) 0.5f0
                  (amp::drive-value drive) 1f0)
            (run-check "Gain and smoothing shape Beat inside the declared zoom range"
              (< (abs (- (amp::mapped-value app spec drive) 1.261f0)) 0.0001f0))))
        (pump s)
        (capture s "build/lispamp-playground.png")
        (generix.editor:buffer-replace-text buf "(invalid-shader)")
        (ui-handle-key (amp::remix-editor r) 0 #xff0d 4 1)
        (run-check "Ctrl+Enter preserves last good program on an invalid edit"
          (and (eq old (shader-view-shader preview))
               (search "failed" (ui-label-text (amp::remix-status r)))
               (not (amp::save-remix r)) (not (probe-file amp::*scene-file*))))
        (generix.editor:buffer-replace-text buf (concatenate 'string original "  ; my remix"))
        (ui-handle-key (amp::remix-editor r) 0 #xff0d 4 1)
        (run-check "A corrected edit recompiles under a private name"
          (and (not (eq old (shader-view-shader preview))) (null (gx.shader:find-shader :lispamp))))
        (setf (ui-value (amp::remix-name r)) "Radio")
        (unless (amp::save-remix r) (error "~A" (ui-label-text (amp::remix-status r))))
        (let ((saved (first (amp::read-scenes))))
          (run-check "Save persists edited source, routing, gain and smoothing"
            (and (equal "Radio" (amp::scene-title saved)) (search "my remix" (amp::scene-source saved))
                 (equalp (first (amp::scene-settings saved)) '(:zoom 1.0 :beat 145 64)))))
        (amp::cycle-visualizer app)
        (run-check "A saved scene joins the V rotation"
          (eq (amp::visuals-scene state) (first amp::*factory-scenes*)))
        (amp::step-scene app t)
        (run-check "Previous restores the saved mapping"
          (eq :beat (amp::drive-source (first (amp::view-controls view)))))
        (invoke-command 'generix.workbench:open-shader-playground wb)
        (run-check "Opening Backdrop releases Remix textures"
          (and (eq :backdrop (amp::music-frame-page (gethash wb amp::*music-frames*)))
               (null (amp::visuals-preview state)) (null (shader-view-canvas preview))))
        (invoke-command 'close-window (window-entry (session-workbench-win s))))
      (invoke-command 'close-window (window-entry (amp::visuals-window state)))
      (run-check "Closing detached GLisp releases textures and preserves the shade meter"
        (and (amp::visualizing-p app) (not (amp::visuals-window state))
             (not (amp::view-inputs view))))
      (setf (amp:visualizer-mode app) :off)
      (amp::sync-monitor app)
      (run-check "Turning off the last visible meter stops monitoring"
        (not (amp::visualizing-p app)))
      (amp::cycle-visualizer app)
      (amp::toggle-shade app)
      (amp::show-inline app)
      (amp:lispamp-handle-media-command :pause app)
      (pump s 8)
      (check-idle s (ui-app-root app))
      (let ((root (ui-app-root app)) (c (native-window-canvas win)) (theme (generix.theme:active-theme)))
        (dotimes (i 4) (ui-render root c theme root))
        (let ((before (sb-ext:get-bytes-consed)))
          (dotimes (i 100) (ui-render root c theme root))
          (let ((bytes (- (sb-ext:get-bytes-consed) before)))
            (run-check (format nil "100 paused GLisp deck paints allocated ~D B" bytes) (zerop bytes)))))
      (invoke-command 'close-window (window-entry win)))))

(defun workspace-tests (s)
  (let* ((amp::*initial-backend* (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0)))
         (win (invoke-command 'generix.workbench:pop-out-super-workbench nil))
         (wb (native-window-app win)) (eng (session-engine s))
         (frame (gethash wb amp::*music-frames*)) (root (ui-app-root wb)))
    (when (generix.workbench:drawer-open-p wb) (generix.workbench:toggle-drawer wb))
    (run-check "Workbench builds its tools without starting a player" (null (amp::music-frame-deck frame)))
    (generix.workbench:select-mode wb :shaders)
    (pump s)
    (let* ((app (amp::music-frame-deck frame)) (tap (amp::current-tap app))
           (transport (amp::widget app :main)) (track (amp::current-track app)))
      (labels ((key (ch)
                 (window-handle-key win eng 0 (char-code ch) 0 1)
                 (pump s 2))
               (move-player ()
                 (generix.ui::activate (amp::music-frame-dock frame))
                 (pump s 4)))
        (run-check "Player mounts the full transport, shade strip and Now Playing"
          (and app (eq (ui-root-of transport) root) (eq (ui-root-of (amp::widget app :mini)) root)
               (eq (amp::active-deck) app) (eq :embedded (amp::player-location frame))
               (amp:lispamp-now-playing-snapshot)))
        (key #\l)
        (run-check "Player keyboard focus opens its normal drawer" (amp::drawer-p app))
        (capture s "build/afterimage-player07.png")
        (key #\l) (key #\s)
        (run-check "Player supports shade mode in the frame" (amp::shaded-p app))
        (key #\s)
        (key #\g)
        (pump s)
        (let ((visual (amp::visuals-view (amp::rack app)))
              (trim (amp::widget app :trim-panel))
              (slot (amp::music-frame-player frame)))
          (run-check "Embedded inline GLisp and its slider fill the free height below the transport"
            (and (> (ui-h visual) 140) (ui-visible-p trim)
                 (<= 0 (- (ui-y trim) (ui-y visual) (ui-h visual)) 5)
                 (<= 0 (- (+ (ui-y slot) (ui-h slot)) (ui-y trim) (ui-h trim)) 12)))
          (capture s "build/lispamp-embedded.png"))
        (key #\g)
        (move-player)
        (run-check "Detach moves the same transport, backend and track into a real window"
          (and (eq :floating (amp::player-location frame)) (eq (ui-root-of transport) (ui-app-root app))
               (eq (amp:lispamp-backend app) amp::*initial-backend*) (eq track (amp::current-track app))
               (eq tap (amp::current-tap app)) (native-window-live-p (amp::app-window app))))
        (run-check "A floating deck exposes the Workbench docking key"
          (ui-visible-p (amp::widget app :dock-amp)))
        (generix.ui::activate (amp::widget app :dock-amp))
        (pump s 4)
        (run-check "Dock retains the live player and removes only its frame"
          (and (eq :embedded (amp::player-location frame)) (not (amp::app-window app))
               (eq app (amp::active-deck)) (eq (ui-root-of transport) root) (not (amp::closed-p app))
               (eq track (amp::current-track app)) (native-window-live-p win)
               (not (ui-visible-p (amp::widget app :dock-amp)))))
        (generix.workbench:select-mode wb :code)
        (pump s)
        (run-check "Hidden players stop monitoring and still accept media keys"
          (and (amp::dormant-p app) (not (amp::visualizing-p app))
               (amp:lispamp-handle-media-command :pause)))
        (amp:toggle-lispamp)
        (pump s)
        (run-check "Toggle returns to the paused player without closing Workbench"
          (and (native-window-live-p win) (eq :shaders (generix.workbench:workbench-mode wb))
               (not (amp::dormant-p app)) (not (amp::playing-p (amp::current-track app)))))
        (check-idle s root)
        (generix.workbench:select-mode wb :code)
        (generix.workbench:workbench-split-open wb :shaders :direction :below)
        (pump s)
        (run-check "A split hosts the same player alongside the editor"
          (and (not (amp::dormant-p app)) (eq (ui-root-of transport) root)
               (eq :embedded (amp::player-location frame))))
        (generix.workbench:workbench-split-close wb :keep :primary)
        (run-check "Closing only the split suspends the player" (amp::dormant-p app))
        (generix.workbench:select-mode wb :shaders)
        (pump s)
        (let ((c (native-window-canvas win)) (theme (generix.theme:active-theme)))
          (dotimes (i 3) (ui-render root c theme root))
          (let ((start (sb-ext:get-bytes-consed)))
            (dotimes (i 100) (ui-render root c theme root))
            (let ((bytes (- (sb-ext:get-bytes-consed) start)))
              (run-check (format nil "100 embedded paints allocated ~D B" bytes) (zerop bytes)))))
        (move-player)
        (invoke-command 'close-window (window-entry win))
        (pump s)
        (run-check "The detached deck outlives Workbench"
          (and (native-window-live-p (amp::app-window app)) (not (amp::closed-p app))))
        (let* ((newwin (invoke-command 'generix.workbench:pop-out-super-workbench nil))
               (newwb (native-window-app newwin)) (newframe (gethash newwb amp::*music-frames*)))
          (generix.workbench:select-mode newwb :shaders)
          (run-check "A new Workbench offers to dock the existing player"
            (and (eq app (amp::music-frame-deck newframe)) (eq :floating (amp::player-location newframe))))
          (generix.ui::activate (amp::music-frame-dock newframe))
          (invoke-command 'close-window (window-entry newwin))
          (pump s)
          (run-check "Closing the embedded host releases its player"
            (and (amp::closed-p app) (not (amp::active-deck)))))))))

(defun direct-dock-test (s)
  ;; The regular player's title key can open a fresh Workbench, even if the
  ;; saved mode is LispAmp. It must transfer the only transport exactly once.
  (let* ((backend (make-instance 'amp:mock-audio-deck-backend :clock (constantly 0) :playing-p nil))
         (window (amp:open-lispamp :backend backend)) (deck (native-window-app window)))
    (pump s)
    (amp::select-drawer-page deck :pinned)
    (setf (ui-value (amp::widget deck :url)) "unsent search")
    (let ((original (amp::current-track deck)))
      (generix.ui::activate (amp::widget deck :dock-amp))
      (pump s 5)
      (let* ((host (session-workbench-win s)) (wb (native-window-app host))
             (frame (gethash wb amp::*music-frames*)))
        (run-check "Dock from a standalone player opens Workbench with the same track and draft"
          (and (not (native-window-live-p window)) (eq deck (amp::active-deck))
               (eq deck (amp::music-frame-deck frame)) (eq :embedded (amp::player-location frame))
               (eq :player (amp::music-frame-page frame)) (eq backend (amp:lispamp-backend deck))
               (eq original (amp::current-track deck)) (amp::drawer-p deck)
               (eq :pinned (amp::drawer-tab deck)) (equal "unsent search" (ui-value (amp::widget deck :url)))))
        (invoke-command 'close-window (window-entry host))
        (pump s)
        (run-check "No duplicate player survives closing the new Workbench" (not (amp::active-deck)))))))

(with-checks ("LispAmp desktop")
  (with-temp-dir (dir "lispamp-ui-" :in "build/")
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1120 :height 760 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (progn (menu-tests s) (late-player-tests s) (desktop-tests s dir) (lifecycle-tests) (player-layout-tests) (studio-deck-tests dir) (visualizer-tests s dir) (workspace-tests s) (direct-dock-test s))
        (destroy-desktop-session s)))))
