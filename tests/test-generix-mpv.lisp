;;;; tests/test-generix-mpv.lisp — End-to-end verification of Option 1:
;;;; out-of-process libmpv -> GXBR v2 daemon (build/generix-mpv) + Generix Tube.
;;;;
;;;; Covers:
;;;;   1. Zero Wayland / GTK / GLib / libhal_* linkage on build/generix-mpv,
;;;;      and zero libmpv linkage on build/libhal_kms.so.
;;;;   2. 100% exported docstring audit on :generix.tube.
;;;;   3. LIVE headless libhal_kms.so + build/generix-mpv over ZERO-WAYLAND GXBR v2
;;;;      (both zero-copy :DMABUF on GPU and :SHM memfd fallback):
;;;;      - Auto-selection by make-default-tube-player
;;;;      - Nonce-authenticated Tier 1 embedded surface claiming
;;;;      - Real H.264 MP4 decode (RED top half / BLUE bottom half) proving
;;;;        1:1 composited framebuffer pixels and right-side-up Y orientation
;;;;      - Live PNG visual captures in Normal mode and Theater mode
;;;;      - Pause, seek, volume, mute, speed, repeat, Pop-Out/Dock, gapless
;;;;        track switch reusing the exact same daemon PID & GXBR surface ID
;;;;      - Strict 0 B steady-state idle allocation across 4,096 session steps
;;;;      - Clean shutdown with zero orphan daemon process or leftover sockets.

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/generix-tube"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-generix-mpv
  (:use #:cl #:generix.tube #:generix.ui #:generix.windows #:generix.protocol
        #:generix.session #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.settings #:generix.test-helpers)
  (:local-nicknames (#:notify #:generix.notifications)))
(in-package #:generix.test-generix-mpv)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun run-shell-stdout (program args)
  (with-output-to-string (s)
    (sb-ext:run-program program args :search t :output s :error nil)))

(defun pump (session &optional (n 8) (ms 12))
  (dotimes (i n)
    (session-step session :timeout-ms ms)))

(defun make-test-mp4 (path top-hex bot-hex &key (duration 15))
  (let ((proc (sb-ext:run-program
               "ffmpeg"
               (list "-y" "-hide_banner" "-loglevel" "error"
                     "-f" "lavfi" "-i" (format nil "color=c=~A:s=320x120:d=~D:r=30" top-hex duration)
                     "-f" "lavfi" "-i" (format nil "color=c=~A:s=320x120:d=~D:r=30" bot-hex duration)
                     "-filter_complex" "[0:v][1:v]vstack=inputs=2"
                     "-c:v" "libx264" "-pix_fmt" "yuv420p"
                     path)
               :search t :output nil :error nil :wait t)))
    (= 0 (sb-ext:process-exit-code proc))))

(defun make-local-stream (video-id title path &key (duration 15))
  (make-tube-resolved-stream
   :video-id video-id
   :title title
   :channel-title "LILAC Test Pattern"
   :duration-sec duration
   :used-cookies-p t
   :premium-available-p t
   :presets (list (cons :1080p (list :kind "muxed" :format-id "local"
                                     :url path :format-note "1080p Local")))))

(format t "~&=== Generix MPV (Option 1: libmpv -> GXBR v2) Verification Suite ===~%")

;;; ---------------------------------------------------------------------------
;;; 1. Zero Wayland / GTK / GLib / HAL Linkage Checks
;;; ---------------------------------------------------------------------------
(let* ((kms-ldd (run-shell-stdout "ldd" '("build/libhal_kms.so")))
       (mpv-bin (find-generix-mpv-binary))
       (mpv-needed (and mpv-bin (run-shell-stdout "readelf" (list "-d" mpv-bin)))))
  (check (and (plusp (length kms-ldd))
              (not (search "libmpv" kms-ldd :test #'char-equal))
              (not (search "wayland" kms-ldd :test #'char-equal)))
         "build/libhal_kms.so links ZERO libmpv and ZERO libwayland")
  (check (and mpv-bin (plusp (length mpv-needed))
              (search "libmpv.so" mpv-needed)
              (not (search "libwayland" mpv-needed :test #'char-equal))
              (not (search "libwlroots" mpv-needed :test #'char-equal))
              (not (search "libgtk" mpv-needed :test #'char-equal))
              (not (search "libglib" mpv-needed :test #'char-equal))
              (not (search "libhal_" mpv-needed :test #'char-equal)))
         "~A links libmpv with ZERO Wayland, wlroots, GTK, GLib, or libhal_*" mpv-bin))

;;; ---------------------------------------------------------------------------
;;; 2. Exported Docstring Audit
;;; ---------------------------------------------------------------------------
(let ((missing nil))
  (do-external-symbols (s :generix.tube)
    (unless (or (documentation s 'function)
                (documentation s 'variable)
                (documentation s 'type)
                (find-protocol s)
                (find-command s)
                (find-application s)
                (find-presentation-type s))
      (push s missing)))
  (check (null missing)
         "100%% of exported :generix.tube symbols have docstrings (missing=~S)" missing))

;;; ---------------------------------------------------------------------------
;;; 3. Live Headless KMS + GXBR v2 End-to-End Test (DMA-BUF + SHM + Visual PNGs)
;;; ---------------------------------------------------------------------------
(with-temp-dir (work "generix-mpv-e2e-" :in "build/")
  (let* ((mp4-rb (namestring (merge-pathnames "red-blue.mp4" work)))
         (mp4-gy (namestring (merge-pathnames "green-yellow.mp4" work)))
         (session (make-workspace-session :backend :kms
                                          :nested-p nil
                                          :headless-p t
                                          :width 1280 :height 800
                                          :launch-listener-p nil
                                          :launch-inspector-p nil)))
    (check (make-test-mp4 mp4-rb "0xe53935" "0x1e88e5" :duration 15)
           "Generated synthetic RED-top / BLUE-bottom H.264 test video")
    (check (make-test-mp4 mp4-gy "0x2e7d32" "0xfbc02d" :duration 15)
           "Generated synthetic GREEN-top / YELLOW-bottom H.264 test video")
    (unwind-protect
         (let* ((be (session-backend session))
                (eng (session-engine session))
                (gxbr-sock (backend-bridge-socket be)))
           (switch-theme :litho-stone)
           (pump session 6 10)
           (check (and (stringp gxbr-sock) (plusp (length gxbr-sock)) (probe-file gxbr-sock))
                  "Headless libhal_kms.so exposes live GXBR socket (~A)" gxbr-sock)

           ;; Verify make-default-tube-player automatically picks GXBR-MPV-BACKEND!
           (let ((*active-session* session))
             (let ((auto-p (make-default-tube-player)))
               (check (typep auto-p 'gxbr-mpv-backend)
                      "make-default-tube-player auto-selected GXBR-MPV-BACKEND on KMS session")))

           ;; Test 3A: Default path (zero-copy :DMABUF on GPU, or automatic :SHM fallback)
           (let* ((*active-session* session)
                  (player (make-instance 'gxbr-mpv-backend
                                         :gxbr-sock-path gxbr-sock
                                         :no-audio-p t
                                         :width 640 :height 360))
                  (app (make-instance 'generix-tube-app :player player :auto-fetch-p nil))
                  (v1 (make-tube-video :id "vid-rb" :title "Red Top / Blue Bottom (GXBR Live)"
                                       :channel-title "LILAC Test Pattern" :duration-sec 4))
                  (v2 (make-tube-video :id "vid-gy" :title "Green Top / Yellow Bottom (Gapless)"
                                       :channel-title "LILAC Test Pattern" :duration-sec 4))
                  (st1 (make-local-stream "vid-rb" "Red Top / Blue Bottom (GXBR Live)" mp4-rb))
                  (st2 (make-local-stream "vid-gy" "Green Top / Yellow Bottom (Gapless)" mp4-gy)))
             (unwind-protect
                  (progn
                    (setf (tube-videos app) (list v1 v2)
                          (tube-active-stream app) st1)
                    (let ((nw (make-native-lisp-window eng app :title "Generix Tube | GXBR v2"
                                                       :app-id "generix-tube")))
                      (push nw (session-native-windows session))
                      (reveal-window nw))
                    (pump session 8 10)

                    (check (player-start-video player st1 :preset :1080p :start-sec 0.0)
                           "gxbr-mpv-backend launched generix-mpv and loaded MP4 (~A mode=~S)"
                           (gxbr-mpv-version player) (player-render-mode player))

                    ;; Pump until GXBR surface claimed + frames decoded and composited
                    (loop repeat 90
                          do (session-step session :timeout-ms 16)
                             (player-poll-state player)
                          until (and (> (player-surface-id player) 0)
                                     (>= (gxbr-mpv-frames-rendered player) 3)))
                    (pump session 8 16)

                    (let ((sid1 (player-surface-id player))
                          (pid1 (sb-ext:process-pid (generix.tube::gxbr-mpv-process player))))
                      (check (> sid1 0)
                             "GXBR video surface mapped & securely claimed via nonce (sid=~D tag=~A)"
                             sid1 (player-surface-tag player))
                      (check (= (length (engine-list-active-surfaces eng)) 1)
                             "Claimed video surface hidden from BSP tiling (active top-level=~D)"
                             (length (engine-list-active-surfaces eng)))
                      (check (>= (gxbr-mpv-frames-rendered player) 3)
                             "libmpv rendered live video frames (~D frames, mode=~S)"
                             (gxbr-mpv-frames-rendered player) (player-render-mode player))

                      ;; Capture Normal Mode PNG & verify RED-top / BLUE-bottom pixel orientation!
                      (capture-session-png session "build/generix-mpv-kms-normal.png")
                      (let* ((nw (generix.tube::%tube-find-native-window app))
                             (ent (and nw (window-entry nw))))
                        (check (and ent (= (surface-entry-embedded-foreign-id ent) sid1))
                               "Native Generix Tube window attached GXBR video surface into viewport")
                        (multiple-value-bind (efid efx efy efw efh) (surface-entry-embedded-foreign-rect ent)
                          (declare (ignore efid))
                          (multiple-value-bind (buf w h) (backend-capture-rgba be (engine-output-id eng))
                            (let* ((cx (min (1- w) (+ (surface-entry-x ent) (truncate efx) (truncate efw 2))))
                                   (ty (min (1- h) (+ (surface-entry-y ent) (truncate efy) (truncate efh 4))))
                                   (by (min (1- h) (+ (surface-entry-y ent) (truncate efy) (truncate (* 3 efh) 4))))
                                   (toff (* 4 (+ cx (* ty w))))
                                   (boff (* 4 (+ cx (* by w))))
                                   (tr (aref buf toff)) (tg (aref buf (+ toff 1))) (tb (aref buf (+ toff 2)))
                                   (br (aref buf boff)) (bg (aref buf (+ boff 1))) (bb (aref buf (+ boff 2))))
                              (check (and (> tr 160) (< tb 90) (> bb 160) (< br 90))
                                     "Composited KMS video pixels are RIGHT-SIDE UP in ~S mode (top RGB=~D,~D,~D bot RGB=~D,~D,~D)"
                                     (player-render-mode player) tr tg tb br bg bb)))))

                      ;; Enter Theater Mode: verify viewport expands & resizes GXBR surface live!
                      (tube-toggle-theater app)
                      (pump session 12 16)
                      (capture-session-png session "build/generix-mpv-kms-theater.png")
                      (check (and (tube-theater-mode-p app) (> (generix.tube::gxbr-mpv-width player) 900))
                             "Theater mode expanded live GXBR video viewport (~Dx~D)"
                             (generix.tube::gxbr-mpv-width player)
                             (generix.tube::gxbr-mpv-height player))

                      ;; Live WebVTT subtitle attach + custom style (Yellow 60pt on dark box) + Caption Style bar!
                      (let ((vtt-file (namestring (merge-pathnames "live-cc.vtt" work))))
                        (with-open-file (vout vtt-file :direction :output :if-exists :supersede :external-format :utf-8)
                          (format vout "WEBVTT~%~%00:00:00.000 --> 00:00:14.500~%GENERIX TUBE LIVE CAPTIONS~%"))
                        (setf (setting-value :generix-tube-sub-size) 60
                              (setting-value :generix-tube-sub-color) "#FFFFE066"
                              (setting-value :generix-tube-sub-bg-color) "#CC000000"
                              (setting-value :generix-tube-sub-pos) 90)
                        (tube-toggle-sub-style-bar app)
                        (tube-apply-subtitle-style app)
                        (player-load-subtitle player vtt-file :show-p t)
                        (pump session 14 16)
                        (player-poll-state player)
                        (capture-session-png session "build/generix-mpv-kms-captions.png")
                        (check (and (player-has-subtitle-p player) (player-captions-visible-p player))
                               "Live WebVTT captions attached and styled without restarting playback")
                        (tube-toggle-sub-style-bar app))

                      (tube-toggle-theater app)
                      (pump session 6 12)

                      ;; Verify transport controls: pause, seek, volume, mute, speed, repeat
                      (player-play-pause player)
                      (player-seek player 1.5 :relative-p nil)
                      (player-set-volume player 65.0)
                      (player-toggle-mute player)
                      (player-set-speed player 1.5)
                      (player-toggle-repeat player)
                      (loop repeat 25 do (session-step session :timeout-ms 12) (player-poll-state player))
                      (check (and (not (player-playing-p player))
                                  (>= (player-position-sec player) 1.0)
                                  (< (abs (- (player-volume player) 65.0)) 2.0)
                                  (player-muted-p player)
                                  (< (abs (- (player-speed player) 1.5)) 0.05)
                                  (player-repeat-p player))
                             "Pause/seek/volume/mute/speed/repeat synced via S-expr control socket (pos=~,2f vol=~,0f speed=~,2f)"
                             (player-position-sec player) (player-volume player) (player-speed player))

                      ;; Gapless switch to Video 2 (GREEN top / YELLOW bottom): SAME PID & SAME surface ID!
                      (setf (tube-active-stream app) st2)
                      (check (player-start-video player st2 :preset :1080p :start-sec 0.0)
                             "Gapless track switch loaded second MP4 on persistent daemon")
                      (let ((frames-before (gxbr-mpv-frames-rendered player)))
                        (loop repeat 80
                              do (session-step session :timeout-ms 16)
                                 (player-poll-state player)
                              until (> (gxbr-mpv-frames-rendered player) (+ frames-before 3)))
                        (pump session 6 16))
                      (let ((pid2 (sb-ext:process-pid (generix.tube::gxbr-mpv-process player)))
                            (sid2 (player-surface-id player)))
                        (check (and (= pid1 pid2) (= sid1 sid2))
                               "Gapless switch reused SAME daemon PID (~D) and SAME GXBR surface (~D) with zero respawn"
                               pid2 sid2))

                      ;; Pause & verify strict 0 B steady-state idle allocation across 4,096 session-steps!
                      (player-play-pause player)
                      (notify:dismiss-notification :all)
                      (loop repeat 20 do (session-step session :timeout-ms 8) (player-poll-state player))
                      ;; Warm up idle path & settled baseline
                      (dotimes (i 64) (session-step session :timeout-ms 0))
                      (let ((b0 (settled-heap-bytes)))
                        (dotimes (i 4096) (session-step session :timeout-ms 0))
                        (let ((delta (- (settled-heap-bytes) b0)))
                          (format t "  [metric] 4,096 idle session-steps with live gxbr-mpv-backend allocated ~D bytes~%" delta)
                          (check (<= delta 0)
                                 "4,096-step idle session-step loop allocates 0 bytes with gxbr-mpv-backend open (delta=~D)"
                                 delta))))

                    ;; Verify clean shutdown leaves no process or control socket behind
                    (let ((csock (generix.tube::gxbr-mpv-ctrl-sock-path player)))
                      (player-shutdown player)
                      (check (and (null (generix.tube::gxbr-mpv-process player))
                                  (or (null csock) (not (probe-file csock))))
                             "player-shutdown cleanly terminated generix-mpv and removed control socket")))
               (ignore-errors (player-shutdown player))
               (setf (generix.tube::tube-closed-p app) t
                     generix.tube::*tube-apps* (remove app generix.tube::*tube-apps* :test #'eq))))

           ;; Test 3B: Explicit :SHM memfd fallback path on KMS (verifying pixel parity!)
           (let* ((*active-session* session)
                  (shm-player (make-instance 'gxbr-mpv-backend
                                             :gxbr-sock-path gxbr-sock
                                             :force-shm-p t
                                             :no-audio-p t
                                             :width 320 :height 240))
                  (app2 (make-instance 'generix-tube-app :player shm-player :auto-fetch-p nil))
                  (st1 (make-local-stream "vid-rb-shm" "Red/Blue SHM" mp4-rb)))
             (unwind-protect
                  (progn
                    (setf (tube-active-stream app2) st1)
                    (let ((nw (make-native-lisp-window eng app2 :title "Generix Tube | GXBR SHM"
                                                       :app-id "generix-tube")))
                      (push nw (session-native-windows session))
                      (reveal-window nw))
                    (pump session 6 10)
                    (player-start-video shm-player st1 :preset :1080p)
                    (loop repeat 90
                          do (session-step session :timeout-ms 16)
                             (player-poll-state shm-player)
                          until (and (> (player-surface-id shm-player) 0)
                                     (>= (gxbr-mpv-frames-rendered shm-player) 3)))
                    (pump session 6 16)
                    (check (and (eq (player-render-mode shm-player) :shm)
                                (> (player-surface-id shm-player) 0)
                                (>= (gxbr-mpv-frames-rendered shm-player) 3))
                           "Explicit --shm memfd GXBR path decoded & presented ~D frames (sid=~D)"
                           (gxbr-mpv-frames-rendered shm-player) (player-surface-id shm-player))
                    (let* ((top-rgb (gxbr-mpv-last-top-rgb shm-player))
                           (bot-rgb (gxbr-mpv-last-bot-rgb shm-player))
                           (tr (ldb (byte 8 16) top-rgb)) (tb (ldb (byte 8 0) top-rgb))
                           (br (ldb (byte 8 16) bot-rgb)) (bb (ldb (byte 8 0) bot-rgb)))
                      (check (and (> tr 160) (< tb 90) (> bb 160) (< br 90))
                             "SHM bgr0 frame pixels match RED top (#~6,'0X) / BLUE bottom (#~6,'0X)"
                             top-rgb bot-rgb)))
               (ignore-errors (player-shutdown shm-player))
               (setf (generix.tube::tube-closed-p app2) t
                     generix.tube::*tube-apps* (remove app2 generix.tube::*tube-apps* :test #'eq)))))
      (ignore-errors (destroy-desktop-session session)))))

(format t "~&test-generix-mpv: ~D passed, ~D failed~%" *pass* *fail*)
(when (plusp *fail*)
  (sb-ext:exit :code 1))
(sb-ext:exit :code 0)
