;;;; Comprehensive headless test suite for Generix Tube (apps/generix-tube/):
;;;;   - Clean ASDF load & Tier 2 package self-check
;;;;   - 100% exported docstring audit on :generix.tube
;;;;   - Secret-safe client JSON decoding & synthetic PNG thumbnail caching
;;;;   - Pluggable video-player-protocol + FFMETADATA chapters
;;;;   - 1-key LispAmp audio handoff (TUBE-LISPAMP-BACKEND)
;;;;   - UI tabs, detail views, keyboard controls, Object Shelf & Meta-Run
;;;;   - Strict 0 B steady-state ui-render and 4,096-step session-step idle gates
;;;;   - Dark & Light theme PNG captures for visual inspection

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defvar *repo-root*
  (truename (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*))))
(asdf:load-asd (merge-pathnames "generix.asd" *repo-root*))
(asdf:load-system "generix/generix-tube")

(defpackage #:generix.test-tube
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:tube #:generix.tube)
                    (#:lamp #:generix.lispamp)
                    (#:ui #:generix.ui)
                    (#:canvas #:generix.canvas)
                    (#:theme #:generix.theme)
                    (#:img #:generix.image)
                    (#:json #:generix.json)
                    (#:proto #:generix.protocol)
                    (#:pal #:generix.palette)
                    (#:shelf #:generix.shelf)
                    (#:session #:generix.session)
                    (#:wm #:generix.tier1)
                    (#:win #:generix.windows)
                    (#:notif #:generix.notifications)))

(in-package #:generix.test-tube)

(defparameter *repo-root* cl-user::*repo-root*)

(defun %make-synthetic-png-octets (w h)
  (let ((rgba (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (loop for y below h do
      (loop for x below w
            for idx = (* (+ (* y w) x) 4) do
              (setf (aref rgba idx) (min 255 (+ 28 (ash x -1)))
                    (aref rgba (+ idx 1)) (min 255 (+ 64 (ash y -1)))
                    (aref rgba (+ idx 2)) 190
                    (aref rgba (+ idx 3)) 255)))
    (img:encode-rgba-png rgba w h)))

(defun %canvas->rgba (c)
  (let* ((w (canvas:canvas-width c))
         (h (canvas:canvas-height c))
         (n (* w h 4))
         (sap (canvas:canvas-sap c))
         (dst (make-array n :element-type '(unsigned-byte 8))))
    (loop for i from 0 below n by 4 do
      (setf (aref dst i)       (sb-sys:sap-ref-8 sap (+ i 2))
            (aref dst (+ i 1)) (sb-sys:sap-ref-8 sap (+ i 1))
            (aref dst (+ i 2)) (sb-sys:sap-ref-8 sap i)
            (aref dst (+ i 3)) (sb-sys:sap-ref-8 sap (+ i 3))))
    dst))

(defun %mock-http (png-octets)
  (lambda (method path &key body content-type binary-p timeout)
    (declare (ignore body content-type timeout))
    (cond
      ((and (string= method "GET") (string= path "/api/status"))
       (values 200
               "{\"service\":\"generix-tube\",\"version\":\"0.1.0\",\"counts\":{\"channels\":4,\"videos\":28,\"unwatched_feed\":12,\"queue\":2,\"watched\":16},\"ytdlp\":{\"version\":\"2026.12.12\",\"deno_version\":\"deno 2.9.10\"},\"auth\":{\"configured\":true,\"verified\":true}}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/feed" path))
       (values 200
               "{\"count\":2,\"videos\":[{\"video_id\":\"AFhHArHk5JE\",\"url\":\"https://www.youtube.com/watch?v=AFhHArHk5JE\",\"channel_id\":\"UC1234567890123456789012\",\"channel_title\":\"David Hilowitz Music\",\"title\":\"Getting started with modular synths - Step 1\",\"description\":\"Building a DIY Eurorack case from scratch with rails and power.\",\"published_at\":\"2026-12-26T15:00:00Z\",\"duration_sec\":912,\"view_count\":142300,\"is_short\":false,\"is_live\":false,\"watched\":false,\"position_sec\":45.0,\"in_queue\":true},{\"video_id\":\"dQw4w9WgXcQ\",\"url\":\"https://www.youtube.com/watch?v=dQw4w9WgXcQ\",\"channel_id\":\"UCabcdefghijklmnopqrstuv\",\"channel_title\":\"Synth Lab\",\"title\":\"Wavefolder Patch Breakdown\",\"description\":\"Exploring West Coast synthesis timbres.\",\"published_at\":\"2026-12-25T10:00:00Z\",\"duration_sec\":620,\"view_count\":42100,\"is_short\":false,\"is_live\":false,\"watched\":true,\"position_sec\":0.0,\"in_queue\":false}]}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/recommended" path))
       (values 200
               "{\"source\":\"recommended\",\"used_cookies\":true,\"count\":1,\"continuation\":\"HOME_CONT_2\",\"videos\":[{\"video_id\":\"NmkRfKwTgYs\",\"url\":\"https://www.youtube.com/watch?v=NmkRfKwTgYs\",\"channel_id\":\"UC1234567890123456789012\",\"channel_title\":\"Modular Desk\",\"title\":\"Live Techno Patch From Scratch\",\"description\":\"2 days ago\",\"duration_sec\":1420,\"view_count\":89500,\"watched\":false,\"position_sec\":0.0,\"in_queue\":false}]}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/related/" path))
       (values 200
               "{\"video_id\":\"AFhHArHk5JE\",\"count\":1,\"videos\":[{\"video_id\":\"NmkRfKwTgYs\",\"url\":\"https://www.youtube.com/watch?v=NmkRfKwTgYs\",\"channel_id\":\"UC1234567890123456789012\",\"channel_title\":\"Modular Desk\",\"title\":\"Live Techno Patch From Scratch\",\"duration_sec\":1420,\"view_count\":89500,\"watched\":false,\"position_sec\":0.0,\"in_queue\":false}]}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/comments/" path))
       (values 200
               "{\"video_id\":\"AFhHArHk5JE\",\"count\":2,\"continuation\":\"CMT_CONT_2\",\"comments\":[{\"comment_id\":\"Ugx1\",\"author\":\"@DavidHilowitz\",\"channel_id\":\"UC1234567890123456789012\",\"is_creator\":true,\"is_verified\":true,\"published_time\":\"1 day ago\",\"likes\":\"412\",\"reply_count\":\"18\",\"text\":\"Parts list is in the description!\"},{\"comment_id\":\"Ugx2\",\"author\":\"@synthfan\",\"channel_id\":\"UC999\",\"is_creator\":false,\"is_verified\":false,\"published_time\":\"12 hours ago\",\"likes\":\"29\",\"reply_count\":\"0\",\"text\":\"That rails trick saved me an hour.\"}]}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/search" path))
       (values 200
               "{\"query\":\"eurorack\",\"backend\":\"innertube\",\"count\":1,\"videos\":[{\"video_id\":\"AFhHArHk5JE\",\"url\":\"https://www.youtube.com/watch?v=AFhHArHk5JE\",\"channel_id\":\"UC1234567890123456789012\",\"channel_title\":\"David Hilowitz Music\",\"title\":\"Getting started with modular synths - Step 1\",\"duration_sec\":912,\"view_count\":142300,\"watched\":false,\"position_sec\":0.0,\"in_queue\":false}]}"
               nil))
      ((and (string= method "GET") (string= path "/api/subscriptions"))
       (values 200
               "{\"count\":1,\"channels\":[{\"channel_id\":\"UC1234567890123456789012\",\"handle\":\"@DavidHilowitz\",\"title\":\"David Hilowitz Music\",\"rss_url\":\"https://www.youtube.com/feeds/videos.xml?channel_id=UC1234567890123456789012\",\"video_count\":15,\"unwatched_count\":3,\"last_polled_at\":\"2026-12-27T15:00:00Z\",\"last_error\":\"\",\"muted\":false}]}"
               nil))
      ((and (string= method "POST") (string= path "/api/resolve"))
       (values 200
               "{\"video_id\":\"AFhHArHk5JE\",\"title\":\"Getting started with modular synths - Step 1\",\"channel_title\":\"David Hilowitz Music\",\"channel_id\":\"UC1234567890123456789012\",\"description\":\"Full walkthrough of building a DIY Eurorack case.\",\"duration_sec\":912,\"view_count\":142300,\"is_live\":false,\"used_cookies\":true,\"premium_format_available\":true,\"presets\":{\"1080p\":{\"kind\":\"split\",\"format_id\":\"616+251\",\"video_url\":\"https://rr1.example.invalid/v616\",\"audio_url\":\"https://rr1.example.invalid/a251\",\"height\":1080,\"fps\":30,\"vcodec\":\"vp9\",\"acodec\":\"opus\",\"abr\":160,\"format_note\":\"1080p Premium\",\"is_premium\":true,\"http_headers\":{\"User-Agent\":\"Mozilla/5.0\"}},\"audio_only\":{\"kind\":\"audio\",\"format_id\":\"251\",\"url\":\"https://rr1.example.invalid/a251\",\"acodec\":\"opus\",\"abr\":160,\"ext\":\"webm\",\"http_headers\":{\"User-Agent\":\"Mozilla/5.0\"}}},\"chapters\":[{\"title\":\"Intro & Parts\",\"start_sec\":0.0,\"end_sec\":120.0},{\"title\":\"Mounting Rails\",\"start_sec\":120.0,\"end_sec\":480.0},{\"title\":\"Power Supply Test\",\"start_sec\":480.0,\"end_sec\":912.0}],\"subtitles\":[{\"lang\":\"en\",\"auto\":false,\"name\":\"English\"}],\"expires_at\":\"2026-12-27T20:00:00Z\"}"
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/subtitles/" path))
       (values 200
               (format nil "WEBVTT~%~%00:00:00.000 --> 00:00:05.000~%Welcome back to the studio.~%")
               nil))
      ((and (string= method "GET") (uiop:string-prefix-p "/api/transcript/" path))
       (values 200
               "{\"video_id\":\"AFhHArHk5JE\",\"lang\":\"en\",\"auto_generated\":false,\"cues\":[{\"start_sec\":0.0,\"end_sec\":4.5,\"text\":\"Welcome back to the studio.\"},{\"start_sec\":120.0,\"end_sec\":125.0,\"text\":\"Now let us mount the Eurorack rails.\"}]}"
               nil))
      ((and (string= method "GET") (string= path "/api/queue"))
       (values 200 "{\"count\":0,\"queue\":[]}" nil))
      ((and (string= method "POST") (member path '("/api/watch" "/api/queue") :test #'string=))
       (values 200 "{\"ok\":true}" nil))
      ((and (string= method "GET") binary-p (uiop:string-prefix-p "/api/thumbnails/" path))
       (values 200 png-octets nil))
      (t
       (values 404 nil (format nil "Unhandled mock route: ~A ~A" method path))))))

(defun %audit-package-docstrings (pkg-name)
  (let ((pkg (find-package pkg-name))
        (missing nil))
    (do-external-symbols (sym pkg)
      (let ((has-doc (or (and (fboundp sym) (documentation sym 'function))
                         (and (boundp sym) (documentation sym 'variable))
                         (and (find-class sym nil) (documentation (find-class sym) t))
                         (documentation sym 'type)
                         (documentation sym 'structure)
                         (proto:find-protocol sym)
                         (proto:find-application sym)
                         (proto:find-command sym))))
        (unless has-doc
          (push sym missing))))
    missing))

(defun run-tests ()
  (reset-checks)
  (let ((png-bytes (%make-synthetic-png-octets 320 180)))
    (with-temp-dir (tmp "tube-test-")
      (let ((tube:*tube-http-request-fn* (%mock-http png-bytes))
            (tube:*tube-thumbnail-cache-dir* (merge-pathnames "thumbs/" tmp)))

        (run-check "Tier 2 package version & self-check pass"
          (and (equal "0.5.0" (tube:generix-tube-package-version))
               (getf (tube:generix-tube-package-self-check) :ok)))

        (run-check "100% exported docstrings on :generix.tube"
          (let ((missing (%audit-package-docstrings :generix.tube)))
            (when missing
              (format t "~&  Missing docstrings: ~S~%" missing))
            (null missing)))

        (run-check "Client decodes status, feed, recommended, related, comments, search, subscriptions"
          (multiple-value-bind (st err1) (tube:tube-fetch-status)
            (multiple-value-bind (feed err2) (tube:tube-fetch-feed)
              (multiple-value-bind (sr backend err3) (tube:tube-search "eurorack")
                (multiple-value-bind (subs err4) (tube:tube-fetch-subscriptions)
                  (multiple-value-bind (recs rcont err5) (tube:tube-fetch-recommended)
                    (multiple-value-bind (rel err6) (tube:tube-fetch-related "AFhHArHk5JE")
                      (multiple-value-bind (cmts ccont err7) (tube:tube-fetch-comments "AFhHArHk5JE")
                        (and (null err1) (null err2) (null err3) (null err4)
                             (null err5) (null err6) (null err7)
                             (getf st :cookies-verified)
                             (equal "2026.12.12" (getf st :ytdlp-version))
                             (= 2 (length feed))
                             (equal "AFhHArHk5JE" (tube:tube-video-id (first feed)))
                             (equal "innertube" backend)
                             (= 1 (length sr))
                             (= 1 (length subs))
                             (equal "@DavidHilowitz" (tube:tube-channel-handle (first subs)))
                             (= 1 (length recs))
                             (equal "HOME_CONT_2" rcont)
                             (= 1 (length rel))
                             (equal "NmkRfKwTgYs" (tube:tube-video-id (first rel)))
                             (= 2 (length cmts))
                             (tube:tube-comment-creator-p (first cmts))
                             (equal "CMT_CONT_2" ccont))))))))))

        (run-check "Client resolves Premium 1080p, Opus audio_only, chapters & transcript"
          (multiple-value-bind (stream err) (tube:tube-resolve-video "AFhHArHk5JE")
            (multiple-value-bind (cues lang terr) (tube:tube-fetch-transcript "AFhHArHk5JE")
              (let ((p1080 (tube:tube-stream-preset stream :1080p))
                    (paudio (tube:tube-stream-preset stream :audio-only)))
                (and (null err) (null terr)
                     (tube:tube-stream-used-cookies-p stream)
                     (tube:tube-stream-premium-available-p stream)
                     (equal "616+251" (getf p1080 :format-id))
                     (getf p1080 :is-premium)
                     (equal "251" (getf paudio :format-id))
                     (equal "opus" (getf paudio :acodec))
                     (= 3 (length (tube:tube-stream-chapters stream)))
                     (= 2 (length cues))
                     (equal "en" lang))))))

        (run-check "PNG thumbnail fetch caches to disk and decodes natively"
          (multiple-value-bind (im path err) (tube:tube-fetch-thumbnail-png "AFhHArHk5JE" :width 320)
            (and (null err)
                 im path
                 (probe-file path)
                 (= 320 (img:image-width im))
                 (= 180 (img:image-height im)))))

        (run-check "Pluggable player protocol & 1-key LispAmp audio handoff preserve timestamp"
          (let* ((player (make-instance 'tube:mock-video-player-backend))
                 (app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil)))
            (unwind-protect
                 (multiple-value-bind (feed) (tube:tube-fetch-feed)
                   (multiple-value-bind (stream) (tube:tube-resolve-video "AFhHArHk5JE")
                     (setf (tube:tube-videos app) feed
                           (tube:tube-active-stream app) stream)
                     (assert (tube:tube-play-selected app :start-sec 137.0))
                     (assert (tube:player-alive-p player))
                     (assert (= 137.0f0 (tube:player-position-sec player)))
                     (tube:player-seek player 13.0 :relative-p t)
                     (assert (= 150.0f0 (tube:player-position-sec player)))
                     ;; Now hand off to LispAmp: stops video player & opens audio-source @ 150s
                     (let ((lback (tube:tube-handoff-selected-to-lispamp app :mock-p t)))
                       (assert (not (tube:player-alive-p player)))
                       (assert (typep lback 'tube:tube-lispamp-backend))
                       (assert (typep lback 'lamp:audio-source))
                       (let ((tr (lamp:deck-poll-state lback)))
                         (assert (equal "Getting started with modular synths - Step 1" (lamp:track-title tr)))
                         (assert (equal "David Hilowitz Music" (lamp:track-artist tr)))
                         (assert (= 150.0f0 (lamp:track-position-sec tr)))
                         (lamp:deck-play-pause lback)
                         (assert (not (lamp:track-playing-p (lamp:deck-poll-state lback))))
                         (lamp:deck-stop lback)
                         t))))
              (setf (tube::tube-closed-p app) t
                    tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))

        (run-check "Clicking a list row selects video and updates detail pane immediately"
          (let* ((player (make-instance 'tube:mock-video-player-backend))
                 (app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil)))
            (unwind-protect
                 (multiple-value-bind (feed) (tube:tube-fetch-feed)
                   (setf (tube:tube-videos app) feed)
                   (tube::%rebuild-list-pane app)
                   (tube::%sync-detail-header app)
                   (tube::%rebuild-detail-content app)
                   (let* ((rows (ui:ui-children (tube::w-list-box app)))
                          (row1 (second rows)))
                     (assert (= 2 (length rows)))
                     (assert (equal "AFhHArHk5JE" (tube:tube-video-id (tube:tube-selected-video app))))
                     ;; Single-click row 1 via real Generix UI pointer dispatch
                     (ui:ui-handle-pointer row1 :press 10 10 272 0)
                     (assert (equal "dQw4w9WgXcQ" (tube:tube-video-id (tube:tube-selected-video app))))
                     (assert (equal "Wavefolder Patch Breakdown" (ui:ui-label-text (tube::w-detail-title app))))
                     (assert (tube::row-selected-p row1))
                     (assert (not (tube::row-selected-p (first rows))))
                     (assert (tube:tube-toggle-sub-style-bar app))
                     (assert (not (tube:tube-toggle-sub-style-bar app)))
                     (multiple-value-bind (vtt-path verr) (tube:tube-fetch-subtitle-vtt "AFhHArHk5JE" :lang "en")
                       (assert (null verr))
                       (assert (and (stringp vtt-path) (probe-file vtt-path)))
                       (assert (tube:player-load-subtitle player vtt-path :show-p t))
                       (assert (tube:player-has-subtitle-p player))
                       (assert (tube:player-captions-visible-p player)))
                     (assert (tube:tube-apply-subtitle-style app))
                     t))
              (setf (tube::tube-closed-p app) t
                    tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))

        (run-check "Embedded mpv claimer, Pop-Out, Fullscreen, Related & Comments UI work cleanly"
          (let* ((player (make-instance 'tube:mpv-ipc-backend))
                 (app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil)))
            (unwind-protect
                 (multiple-value-bind (feed) (tube:tube-fetch-feed)
                   (multiple-value-bind (rel) (tube:tube-fetch-related "AFhHArHk5JE")
                     (multiple-value-bind (cmts ccont) (tube:tube-fetch-comments "AFhHArHk5JE")
                       (setf (tube:tube-videos app) feed
                             (tube::tube-related-video-id app) "AFhHArHk5JE"
                             (tube:tube-related-videos app) rel
                             (tube::tube-comments-video-id app) "AFhHArHk5JE"
                             (tube:tube-comments app) cmts
                             (tube::tube-comments-continuation app) ccont)
                       ;; Switch through Related and Comments detail tabs
                       (tube:tube-select-detail-tab app :related)
                       (assert (= 1 (length (ui:ui-children (tube::w-detail-box app)))))
                       (tube:tube-select-detail-tab app :comments)
                       (assert (>= (length (ui:ui-children (tube::w-detail-box app))) 5))
                       ;; Verify embedded surface claimer matches mpv app-id
                       (setf (tube:mpv-wayland-app-id player) "generix-tube-mpv:999-1"
                             (tube:player-alive-p player) t)
                       (assert (not (tube:tube-video-popped-out-p app)))
                       (assert (tube:tube-toggle-popout app))
                       (assert (not (tube:mpv-embedded-p player)))
                       (assert (equal "Dock" (ui:ui-label-text (tube::w-popout-btn app))))
                       (assert (tube:tube-toggle-fullscreen app))
                       (assert (tube:tube-video-fullscreen-p app))
                       (assert (not (tube:tube-toggle-popout app)))
                       (assert (tube:mpv-embedded-p player))
                       (assert (not (tube:tube-video-fullscreen-p app)))
                       (assert (equal "Pop Out" (ui:ui-label-text (tube::w-popout-btn app))))
                       (setf (tube:player-alive-p player) nil)
                       t)))
              (setf (tube::tube-closed-p app) t
                    tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))

        (run-check "Seek bar, volume/mute, Theater mode & LispAmp Tube video controls work cleanly"
          (let* ((player (make-instance 'tube:mock-video-player-backend))
                 (app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil))
                 (root (ui:ui-app-root app))
                 (c (canvas:make-rgba-canvas 1100 680)))
            (unwind-protect
                 (multiple-value-bind (feed) (tube:tube-fetch-feed)
                   (multiple-value-bind (stream) (tube:tube-resolve-video "AFhHArHk5JE")
                     (setf (tube:tube-videos app) feed
                           (tube:tube-active-stream app) stream)
                     (assert (tube:tube-play-selected app :start-sec 120.0))
                     (ui:ui-layout root 0 0 1100 680)
                     ;; Seek bar click jumps to ~50% of 912s (~456s)
                     (let* ((sb (tube::w-seek-bar app))
                            (mid-x (truncate (ui:ui-w sb) 2)))
                       (ui:ui-handle-pointer sb :press mid-x 9 272 0)
                       (ui:ui-handle-pointer sb :release mid-x 9 272 0)
                       (assert (> (tube:player-position-sec player) 400.0f0))
                       (assert (< (tube:player-position-sec player) 510.0f0)))
                     ;; Volume bar + mute toggle
                     (let ((vb (tube::w-vol-bar app)))
                       (ui:ui-handle-pointer vb :press 34 9 272 0)
                       (ui:ui-handle-pointer vb :release 34 9 272 0)
                       (assert (> (tube:player-volume player) 40.0f0))
                       (assert (< (tube:player-volume player) 60.0f0)))
                     (assert (tube:player-toggle-mute player))
                     (tube::%sync-transport-bar app :force t)
                     (assert (equal "MUTE" (ui:ui-label-text (tube::w-vol-lbl app))))
                     (assert (not (tube:player-toggle-mute player)))
                     ;; Theater mode hides browser chrome and maximizes video viewport above controls
                     (assert (tube:tube-toggle-theater app))
                     (assert (tube:tube-theater-mode-p app))
                     (assert (not (ui:ui-visible-p (tube::w-split app))))
                     (assert (ui:ui-visible-p (tube::w-theater-thumb app)))
                     (ui:ui-layout root 0 0 1100 680)
                     (assert (> (ui:ui-w (tube::w-theater-thumb app)) 1000))
                     (assert (> (ui:ui-h (tube::w-theater-thumb app)) 500))
                     ;; Save Theater mode screenshot for visual check
                     (let ((thr-path (merge-pathnames "build/generix-tube-theater.png" *repo-root*)))
                       (ensure-directories-exist thr-path)
                       (canvas:canvas-fill-rect c 0 0 1100 680 (theme:theme-chrome-base theme:*active-theme*))
                       (ui:ui-render root c theme:*active-theme* root)
                       (write-rgba-png thr-path (%canvas->rgba c) 1100 680))
                     ;; Verify LispAmp live Tube source exposes video controls & renders video bar
                     (let* ((src (tube:tube-lispamp-source))
                            (deck (make-instance 'lamp:lispamp-app :backend src :auto-select-p nil))
                            (droot (ui:ui-app-root deck))
                            (dc (canvas:make-rgba-canvas 878 420)))
                       (unwind-protect
                            (progn
                              (assert (member src (lamp::sources deck) :test #'eq))
                              (let ((tr (lamp:deck-poll-state src)))
                                (assert tr)
                                (assert (equal "Getting started with modular synths - Step 1" (lamp:track-title tr)))
                                (lamp::sync-face deck src tr))
                              (let ((vbar (lamp::widget deck :video-bar)))
                                (assert vbar)
                                (assert (ui:ui-visible-p vbar))
                                (assert (>= (length (ui:ui-children vbar)) 7)))
                              ;; Invoke Theater action directly from LispAmp's video-actions list
                              (let ((thr-act (find :theater (lamp:deck-video-actions src)
                                                   :key (lambda (a) (getf a :id)))))
                                (assert thr-act)
                                (funcall (getf thr-act :fn))
                                (assert (not (tube:tube-theater-mode-p app))))
                              (ui:ui-layout droot 0 0 878 420)
                              (canvas:canvas-fill-rect dc 0 0 878 420 (theme:theme-chrome-base theme:*active-theme*))
                              (ui:ui-render droot dc theme:*active-theme* droot)
                              (let ((lp-path (merge-pathnames "build/lispamp-tube-controls.png" *repo-root*)))
                                (write-rgba-png lp-path (%canvas->rgba dc) 878 420))
                              t)
                         (setf (lamp::closed-p deck) t)))
                     (assert (tube:tube-toggle-sub-style-bar app))
                     (assert (not (tube:tube-toggle-sub-style-bar app)))
                     (multiple-value-bind (vtt-path verr) (tube:tube-fetch-subtitle-vtt "AFhHArHk5JE" :lang "en")
                       (assert (null verr))
                       (assert (and (stringp vtt-path) (probe-file vtt-path)))
                       (assert (tube:player-load-subtitle player vtt-path :show-p t))
                       (assert (tube:player-has-subtitle-p player))
                       (assert (tube:player-captions-visible-p player)))
                     (assert (tube:tube-apply-subtitle-style app))
                     t))
              (setf (tube::tube-closed-p app) t
                    tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))

        (run-check "Steady-state ui-render allocates 0 bytes & renders dark/light screenshots"
          (let* ((player (make-instance 'tube:mock-video-player-backend))
                 (app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil))
                 (root (ui:ui-app-root app))
                 (c (canvas:make-rgba-canvas 1100 680)))
            (unwind-protect
                 (progn
                   (multiple-value-bind (st) (tube:tube-fetch-status)
                     (setf (tube::tube-status-plist app) st)
                     (tube::%sync-header-status app))
                   (multiple-value-bind (feed) (tube:tube-fetch-feed)
                     (multiple-value-bind (stream) (tube:tube-resolve-video "AFhHArHk5JE")
                       (multiple-value-bind (im path) (tube:tube-fetch-thumbnail-png "AFhHArHk5JE" :width 320)
                         (setf (tube:tube-videos app) feed
                               (tube:tube-active-stream app) stream
                               (tube::tube-thumb-video-id app) "AFhHArHk5JE"
                               (tube::tube-thumb-local-path app) path
                               (tube::thumb-view-image (tube::w-thumb app)) im
                               (tube::thumb-view-caption (tube::w-thumb app)) "")
                         (tube:tube-play-selected app :start-sec 125.0)
                         (tube::%rebuild-list-pane app)
                         (tube::%sync-detail-header app)
                         (tube::%rebuild-detail-content app)
                         (tube::%sync-transport-bar app :force t))))
                   ;; Layout & warmup renders (build CLOS dispatch caches)
                   (ui:ui-layout root 0 0 1100 680)
                   (loop repeat 4 do (ui:ui-render root c theme:*active-theme* root))
                   ;; Measure 64 steady-state renders -> must be 0 B
                   (let* ((b0 (settled-heap-bytes))
                          (_ (loop repeat 64 do (ui:ui-render root c theme:*active-theme* root)))
                          (b1 (settled-heap-bytes))
                          (delta (- b1 b0)))
                     (declare (ignore _))
                     (format t "~&  [metric] 64 steady-state ui-renders allocated ~D bytes~%" delta)
                     ;; Save dark and light captures for visual verification
                     (let ((dark-path (merge-pathnames "build/generix-tube-dark.png" *repo-root*))
                           (light-path (merge-pathnames "build/generix-tube-light.png" *repo-root*)))
                       (ensure-directories-exist dark-path)
                       (canvas:canvas-fill-rect c 0 0 1100 680 (theme:theme-chrome-base theme:*active-theme*))
                       (ui:ui-render root c theme:*active-theme* root)
                       (write-rgba-png dark-path (%canvas->rgba c) 1100 680)
                       (let ((light-theme (or (theme:find-theme :motif-parchment)
                                              (theme:find-theme :litho-stone)
                                              theme:*active-theme*)))
                         (canvas:canvas-fill-rect c 0 0 1100 680 (theme:theme-chrome-base light-theme))
                         (ui:ui-render root c light-theme root)
                         (write-rgba-png light-path (%canvas->rgba c) 1100 680)))
                     (zerop delta)))
              (setf (tube::tube-closed-p app) t
                    tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))

        (run-check "4,096-step idle session-step loop allocates 0 bytes with Generix Tube open"
          (let ((sess (session:make-workspace-session :backend :mock
                                                      :width 1100 :height 680
                                                      :launch-listener-p nil
                                                      :launch-inspector-p nil)))
            (unwind-protect
                 (let ((session:*active-session* sess)
                       (player (make-instance 'tube:mock-video-player-backend)))
                   (let ((app (make-instance 'tube:generix-tube-app :player player :auto-fetch-p nil)))
                     (unwind-protect
                          (progn
                            (notif:dismiss-notification :all)
                            ;; Warmup steps
                            (loop repeat 16 do (session:session-step sess :timeout-ms 0))
                            (let* ((b0 (settled-heap-bytes))
                                   (_ (loop repeat 4096 do (session:session-step sess :timeout-ms 0)))
                                   (b1 (settled-heap-bytes))
                                   (delta (- b1 b0)))
                              (declare (ignore _))
                              (format t "~&  [metric] 4,096 idle session-steps allocated ~D bytes~%" delta)
                              (zerop delta)))
                       (setf (tube::tube-closed-p app) t
                             tube::*tube-apps* (remove app tube::*tube-apps* :test #'eq)))))
              (ignore-errors (session:destroy-desktop-session sess))))))))
  (finish-checks "test-generix-tube"))

(run-tests)
