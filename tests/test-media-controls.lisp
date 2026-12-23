;;;; Global Media Keys (XF86Audio*) & Front Panel :now-playing Mini-Transport Bar Widget tests.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-media-controls.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.media-controls-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.windows #:generix.session #:generix.bar-widgets #:generix.test-helpers)
  (:local-nicknames (#:fp #:generix.front-panel)
                    (#:bw #:generix.bar-widgets)
                    (#:ag #:generix.agentic)))
(in-package #:generix.media-controls-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (s &optional (count 5))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun send-key (s keysym &optional (mods 0))
  (let ((b (session-backend s)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (pump s 3)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump s 2)))

(defun click-at (s x y &optional (button 272))
  (let ((b (session-backend s)))
    (hal-inject-pointer-motion b x y)
    (pump s 2)
    (hal-inject-pointer-button b button 1 0)
    (pump s 3)
    (hal-inject-pointer-button b button 0 0)
    (pump s 2)))

(defun capture-preview (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 6) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and rgba (= w 1360) (= h 800) (= (length rgba) (* 4 w h))))
    (assert (> (distinct-octet-count rgba) 64))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun run-media-suite (s)
  (let* ((fp (session-front-panel s))
         (eng (session-engine s))
         (np (find-bar-widget :now-playing))
         (saved-front (setting-value :front-panel-widgets))
         (saved-top (setting-value :top-bar-widgets))
         (saved-chrome (setting-value :chrome-mode)))
    (unwind-protect
         (progn
           ;; 1. Decoupled hooks, commands, key formatting, and default Front Panel preservation
           (check "Media commands are registered for Command Palette and Settings Studio"
             (and (find-command 'media-play-pause)
                  (find-command 'media-pause)
                  (find-command 'media-stop)
                  (find-command 'media-next)
                  (find-command 'media-prev)
                  (string= "XF86AudioPlay" (format-key-chord 0 #x1008FF14))
                  (string= "XF86AudioPause" (format-key-chord 0 #x1008FF31))
                  (string= "XF86AudioStop" (format-key-chord 0 #x1008FF15))
                  (string= "XF86AudioPrev" (format-key-chord 0 #x1008FF16))
                  (string= "XF86AudioNext" (format-key-chord 0 #x1008FF17))))

           (let ((*media-command-fn* nil))
             (check "dispatch-media-command is a clean no-op when *media-command-fn* is NIL"
               (null (dispatch-media-command :play-pause))))

           (check ":now-playing widget is registered without modifying *default-front*"
             (and (typep np 'now-playing-widget)
                  (eq :both (bar-widget-zones np))
                  (not (find :now-playing bw::*default-front*))))

           ;; 2. All 5 XF86Audio* keysyms dispatch cleanly even while a native Lisp window has focus
           (let ((received nil))
             (let ((*media-command-fn* (lambda (action) (push action received) action)))
               ;; Focus the Listener window and its prompt so a native window holds keyboard focus
               (let ((lwin (session-listener-win s)))
                 (when lwin
                   (invoke-command 'focus-window (window-entry lwin))
                   (setf (generix.apps:listener-app-focused-p (native-window-app lwin)) t)
                   (generix.session::sync-input-grab s)
                   (pump s 2)))
               (send-key s #x1008FF14 0) ; XF86AudioPlay  -> :play-pause
               (send-key s #x1008FF31 0) ; XF86AudioPause -> :pause
               (send-key s #x1008FF15 0) ; XF86AudioStop  -> :stop
               (send-key s #x1008FF17 0) ; XF86AudioNext  -> :next
               (send-key s #x1008FF16 0) ; XF86AudioPrev  -> :prev
               (check "All 5 XF86Audio* keysyms dispatch to *media-command-fn* regardless of focused window"
                 (equal (nreverse received) '(:play-pause :pause :stop :next :prev)))))

           ;; 3. Mount :now-playing on the Front Panel and test live rendering, clicks, & preview
           (toggle-bar-widget :front-panel :now-playing)
           (pump s 4)
           (let* ((box (bw::box-for np fp))
                  (track-obj (list :track "Neon Mycelium" :artist "LispAmp Synth" :bpm 124))
                  (playing t)
                  (levels (vector 0.35f0 0.72f0 0.94f0 0.64f0 0.86f0 0.48f0))
                  (playing-plist (list :title "Neon Mycelium"
                                       :artist "LispAmp Synth"
                                       :playing-p t
                                       :levels levels
                                       :track track-obj))
                  (paused-plist (list :title "Neon Mycelium"
                                      :artist "LispAmp Synth"
                                      :playing-p nil
                                      :levels levels
                                      :track track-obj))
                  (actions nil)
                  (deck-opens 0))
             (check ":now-playing mounts on the Front Panel and records a hit box"
               (and box (member np (list-bar-widgets :front-panel))
                    (>= (presentation-box-w box) 132)))

             (let ((*now-playing-provider* (lambda () (if playing playing-plist paused-plist)))
                   (*now-playing-open-fn* (lambda () (incf deck-opens)))
                   (*media-command-fn*
                     (lambda (act)
                       (push act actions)
                       (when (eq act :play-pause) (setf playing (not playing)))
                       act)))
               (setf (bw::np-deadline np) -1)
               (bar-widget-poll np 1000 fp)
               (setf (fp:front-panel-dirty-p fp) t)
               (pump s 5)
               (setf box (bw::box-for np fp))

               ;; Presentation, agentic serializer & mouse-doc checks
               (multiple-value-bind (ptype plabel) (present-object np)
                 (multiple-value-bind (doc-title doc-l doc-m doc-r) (bar-widget-mouse-doc np fp)
                   (let ((pkt (ag:serialize-for-agent np :detail-level :standard)))
                     (check ":now-playing presentation, mouse-doc, and serialize-for-agent match spec"
                       (and (eq ptype 'now-playing-widget)
                            (search "Neon Mycelium" plabel)
                            (string= doc-title "Now Playing")
                            (string= doc-l "Transport / Open Deck")
                            (string= doc-m "Splice track")
                            (string= doc-r "Super+Right: inspect")
                            (typep pkt 'ag:agent-context-packet)
                            (eq :now-playing-widget (ag:packet-kind pkt)))))))

               ;; Capture live Front Panel preview with active 6-bar equalizer meter!
               (capture-preview s "build/now-playing-bar-preview.png")

               ;; Click [|<], [||]/[>], [>|], track title, and middle-click splice!
               (let ((bx (presentation-box-x box))
                     (by (presentation-box-y box)))
                 (flet ((click-zone (zone &optional (button 272))
                          (multiple-value-bind (lx ly lw lh) (now-playing-button-rect np zone)
                            (click-at s (+ bx lx (floor lw 2)) (+ by ly (floor lh 2)) button))))
                   (click-zone :prev)
                   (click-zone :play-pause)
                   (click-zone :next)
                   (click-zone :deck)
                   (click-zone :deck 274)))
               (check "Clicks on [|<], [>]/[||], [>|] route to dispatch-media-command and title opens deck"
                 (and (equal (nreverse actions) '(:prev :play-pause :next))
                      (= deck-opens 1)
                      (not playing)))
               (let ((lwin (session-listener-win s)))
                 (check "Middle-clicking :now-playing splices active :track into Presentation Listener"
                   (and lwin
                        (search "(%obj " (generix.apps:listener-app-input-buffer (native-window-app lwin))))))

               ;; 4. Zero-allocation gate: 4,096 unchanged bar-widget-poll calls -> 0 B
               (setf playing nil)
               (setf (bw::np-deadline np) -1)
               (bar-widget-poll np 2000 fp)
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed))
                     (changed nil))
                 (dotimes (i 4096)
                   (when (bar-widget-poll np (+ 2001 (* i 600)) fp)
                     (setf changed t)))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (format t "~&4096 unchanged bar-widget-poll calls allocated ~D B~%" bytes)
                   (check "4096 unchanged bar-widget-poll calls return NIL and allocate 0 B"
                     (and (not changed) (zerop bytes)))))

               ;; 5. Zero-allocation gate: 256 steady Front Panel repaints -> 0 B
               (let ((front-canvas (generix.session::%session-front-panel-canvas s)))
                 (fp:render-motif-front-panel front-canvas eng fp 0 706)
                 (dotimes (i 8) (fp:render-motif-front-panel front-canvas eng fp 0 706))
                 (sb-ext:gc :full t)
                 (let ((before (sb-ext:get-bytes-consed)))
                   (dotimes (i 256)
                     (fp:render-motif-front-panel front-canvas eng fp 0 706))
                   (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                     (format t "~&256 steady Front Panel repaints with :now-playing allocated ~D B~%" bytes)
                     (check "256 steady Front Panel repaints with :now-playing allocate 0 B"
                       (zerop bytes)))))

               ;; 6. Zero-allocation gate: 4,096 idle session-step calls -> 0 B
               (generix.notifications:dismiss-notification :all)
               (pump s 10)
               (dotimes (i 60) (session-step s :timeout-ms 0))
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096) (session-step s :timeout-ms 0))
                 (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                   (format t "~&4096 idle session-step calls with :now-playing allocated ~D B~%" bytes)
                   (check "4096 idle session-step calls allocate 0 B"
                     (zerop bytes)))))

             ;; 7. Top Strip compact :now-playing scrolls title+artist, reacts live, and renders 0 B
             (setf (setting-value :chrome-mode) :front-panel+top-strip)
             (toggle-bar-widget :front-panel :now-playing)
             (toggle-bar-widget :top-strip :now-playing)
             (pump s 4)
             (let* ((lvl-a (vector 0.20f0 0.30f0 0.40f0 0.25f0 0.35f0 0.15f0))
                    (lvl-b (vector 0.90f0 0.85f0 0.95f0 0.80f0 0.92f0 0.88f0))
                    (cur-levels lvl-a)
                    (long-title "Midnight on the Ring Road")
                    (long-artist "Glass Meridian")
                    (*now-playing-provider*
                      (lambda ()
                        (list :title long-title :artist long-artist
                              :playing-p t :levels cur-levels
                              :position 95.0f0 :duration 240.0f0 :track nil))))
               (setf (bw::np-deadline np) -1
                     (bw::np-scroll-offset np) 0
                     (bw::np-scroll-deadline np) -1)
               ;; Poll using real internal-time ticks (as poll-session-widgets does)
               (let ((t0 (* 100 internal-time-units-per-second)))
                 (bw::poll-widgets fp t0)
                 (session-sync-workspace s :force t)
                 (capture-preview s "build/now-playing-top-preview.png")
                 (let ((initial-compact (copy-seq (bw::np-compact-display np)))
                       (top-box (find np (fp::top-widget-boxes fp) :key #'presentation-box-object)))
                   ;; Advance 1.1 seconds in ticks -> must trigger scroll in compact top strip!
                   (setf cur-levels lvl-b
                         (generix.session::session-top-bar-dirty-p s) nil)
                   (bw::poll-widgets fp (+ t0 (floor (* 11 internal-time-units-per-second) 10)))
                   (let ((scrolled-compact (copy-seq (bw::np-compact-display np)))
                         (dirty-after-poll (generix.session::session-top-bar-dirty-p s))
                         (steps-b (copy-seq (bw::np-level-steps np)))
                         (peaks-b (copy-seq (bw::np-peak-steps np))))
                     (check "Top-bar compact :now-playing scrolls long title, reacts to levels, tracks peaks & progress, and dirties top bar"
                       (and top-box
                            (< (presentation-box-h top-box) 34)
                            (plusp (bw::np-scroll-offset np))
                            (not (string= initial-compact scrolled-compact))
                            dirty-after-poll
                            (>= (aref steps-b 0) 13)
                            (>= (aref peaks-b 0) (aref steps-b 0))
                            (<= 390 (bw::np-progress-permille np) 400)))))
                 ;; Verify poll-session-widgets passes raw ticks (no double ms division) and schedules fast ~100ms when playing
                 (let ((before-rt (get-internal-real-time)))
                   (setf (bw::np-deadline np) -1
                         (generix.session::next-widget-poll s) 1)
                   (generix.session::poll-session-widgets s)
                   (let* ((after-rt (get-internal-real-time))
                          (next-poll (generix.session::next-widget-poll s))
                          (delta-ms (floor (* (- next-poll before-rt) 1000) internal-time-units-per-second))
                          (now-ms (floor (* after-rt 1000) internal-time-units-per-second)))
                     (check "poll-session-widgets uses real ms timestamps and ~100ms cadence during playback"
                       (and (<= 50 delta-ms 300)
                            (<= (- now-ms 50) (bw::np-deadline np) (+ now-ms 300))))))
                 ;; Zero-allocation gate: 256 steady compact Top Strip repaints -> 0 B
                 (let ((top-canvas (session-top-bar-canvas s)))
                   (dotimes (i 4)
                     (render-top-bar-widgets top-canvas fp :engine eng :x 4 :y 2
                                             :width (- (canvas-width top-canvas) 8) :height 20))
                   (sb-ext:gc :full t)
                   (let ((before (sb-ext:get-bytes-consed)))
                     (dotimes (i 256)
                       (render-top-bar-widgets top-canvas fp :engine eng :x 4 :y 2
                                               :width (- (canvas-width top-canvas) 8) :height 20))
                     (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                       (format t "~&256 steady compact Top Strip repaints with :now-playing allocated ~D B~%" bytes)
                       (check "256 steady compact Top Strip repaints with :now-playing allocate 0 B"
                         (zerop bytes)))))))))
      (setf (setting-value :front-panel-widgets) saved-front
            (setting-value :top-bar-widgets) saved-top
            (setting-value :chrome-mode) saved-chrome))))

(ensure-directories-exist "build/")
(with-checks ("Global Media Keys & :now-playing Bar Widget")
  (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
    (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1360 :height 800 :launch-listener-p t :launch-inspector-p t)))
    (unwind-protect (run-media-suite s) (destroy-desktop-session s))))
(format t "~&Media controls checks passed.~%")
