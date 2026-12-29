;;;; Native Generix UI window, embedded Tier 1 mpv Wayland viewport (with live
;;;; Pop-Out & Fullscreen), Home/Related/Comments views, keyboard ergonomics,
;;;; Meta-Run & Object Shelf integrations, and Tier 2 live package self-check.
;;;;
;;;; Engineering invariants:
;;;;   - Strict 0 B steady-state idle (session-step) and steady-state ui-render.
;;;;   - All chrome uses generix.ui / generix.theme abstractions + crisp ASCII.
;;;;   - Surface-aware theme contrast across all 8 Generix themes.

(in-package #:generix.tube)

(defvar *tube-apps* nil
  "Active GENERIX-TUBE-APP instances tracked by the session poller and embedded surface claimer.")

(defvar *tube-cached-feed* nil
  "Latest fetched feed videos, shared with the Meta-Run provider.")

(defvar *tube-cached-queue* nil
  "Latest fetched queue videos, shared with the Meta-Run provider.")

;;; ---------------------------------------------------------------------------
;;; 1. Zero-Alloc Custom Display Widgets (Video/Thumbnail Viewport & List Row)
;;; ---------------------------------------------------------------------------

(defclass tube-thumb-view (ui-node)
  ((image :initarg :image :initform nil :accessor thumb-view-image)
   (caption :initarg :caption :initform "NO PREVIEW" :accessor thumb-view-caption)
   (embedded-active-p :initarg :embedded-active-p :initform nil :accessor thumb-view-embedded-active-p)
   (fill-p :initarg :fill-p :initform nil :accessor thumb-view-fill-p)
   (on-click :initarg :on-click :initform nil :accessor thumb-view-on-click)
   (on-double-click :initarg :on-double-click :initform nil :accessor thumb-view-on-double-click)
   (on-layout :initarg :on-layout :initform nil :accessor thumb-view-on-layout)
   (last-click-ms :initform 0 :accessor thumb-view-last-click-ms))
  (:default-initargs :min-w 220 :min-h 168)
  (:documentation "16:9 video viewport and PNG thumbnail preview panel with 0 B steady-state render."))

(defmethod ui-measure ((n tube-thumb-view) avail-w avail-h)
  (declare (ignore avail-h))
  (if (thumb-view-fill-p n)
      (values (ui-min-w n) (ui-min-h n))
      (let* ((w (max (ui-min-w n) (min 460 (max 240 avail-w))))
             (h (max (ui-min-h n) (min 258 (round (* w 9) 16)))))
        (values w h))))

(defmethod ui-layout :after ((n tube-thumb-view) x y w h)
  (declare (ignore x y w h))
  (when (thumb-view-on-layout n)
    (funcall (thumb-view-on-layout n))))

(defmethod ui-pointer-action ((n tube-thumb-view) (button (eql 272)))
  (declare (ignore n))
  (values :play-pause "Play/Pause video (double-click for fullscreen)"))

(defmethod ui-handle-pointer ((n tube-thumb-view) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((now-ms (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second))
           (dbl-p (and (plusp (thumb-view-last-click-ms n))
                       (< (- now-ms (thumb-view-last-click-ms n)) 420))))
      (setf (thumb-view-last-click-ms n) now-ms)
      (cond
        ((and dbl-p (thumb-view-on-double-click n))
         (funcall (thumb-view-on-double-click n)))
        ((thumb-view-on-click n)
         (funcall (thumb-view-on-click n))))
      (values t nil))))

(defmethod ui-render ((n tube-thumb-view) canvas theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (img (thumb-view-image n))
         (ramp (theme-chrome-ramp theme)))
    (with-widget-clip (canvas x y w h)
      (paint-bevel canvas x y w h
                   (theme-well-base theme) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                   :sunken-p t)
      (let ((ix (+ x 2)) (iy (+ y 2))
            (iw (max 1 (- w 4))) (ih (max 1 (- h 4))))
        (cond
          ((thumb-view-embedded-active-p n)
           ;; Embedded foreign mpv surface composites directly over this rect at Tier 0.
           (canvas-fill-rect canvas ix iy iw ih #xFF0B0D10))
          ((and img (typep img 'img:generix-image))
           (let* ((sw (img:image-width img))
                  (sh (img:image-height img))
                  (scale-w (/ (float iw 1.0f0) (float (max 1 sw) 1.0f0)))
                  (scale-h (/ (float ih 1.0f0) (float (max 1 sh) 1.0f0)))
                  (s (min scale-w scale-h))
                  (dw (max 1 (round (* sw s))))
                  (dh (max 1 (round (* sh s))))
                  (dx (+ ix (ash (- iw dw) -1)))
                  (dy (+ iy (ash (- ih dh) -1))))
             (canvas-blit-rgba canvas (img:image-rgba img) sw sh dx dy dw dh)))
          (t
           (let ((cap (thumb-view-caption n)))
             (when (and (stringp cap) (plusp (length cap)))
               (let* ((tw (canvas-measure-text canvas cap :font :mono-small))
                      (tx (+ ix (max 4 (ash (- iw tw) -1))))
                      (ty (+ iy (max 4 (ash (- ih 14) -1)))))
                 (canvas-draw-text canvas cap tx ty (theme-semantic-fg theme :muted :surface :well)
                                   :font :mono-small))))))))))

(defclass tube-seek-bar (ui-node)
  ((position-sec :initarg :position-sec :initform 0.0f0 :accessor seek-bar-position)
   (duration-sec :initarg :duration-sec :initform 0.0f0 :accessor seek-bar-duration)
   (chapter-fracs :initform #() :accessor seek-bar-chapter-fracs)
   (dragging-p :initform nil :accessor seek-bar-dragging-p)
   (on-seek :initarg :on-seek :initform nil :accessor seek-bar-on-seek))
  (:default-initargs :min-w 160 :min-h 18 :weight 1)
  (:documentation "Clickable and draggable video seek scrubber with chapter ticks and 0 B steady-state render."))

(defmethod ui-measure ((n tube-seek-bar) avail-w avail-h)
  (declare (ignore avail-w avail-h))
  (values (ui-min-w n) 18))

(defmethod ui-pointer-action ((n tube-seek-bar) (button (eql 272)))
  (declare (ignore n))
  (values :seek "Click or drag to seek video position"))

(defun %seek-bar-sec-at-x (n local-x)
  (let* ((w (max 1 (- (ui-w n) 8)))
         (dur (seek-bar-duration n))
         (frac (max 0.0f0 (min 1.0f0 (/ (float (- local-x 4) 1.0f0) (float w 1.0f0))))))
    (* frac (max 0.0f0 dur))))

(defmethod ui-handle-pointer ((n tube-seek-bar) phase x y button mods)
  (declare (ignore y mods))
  (let ((dur (seek-bar-duration n)))
    (cond
      ((and (eq phase :press) (= button 272) (plusp dur))
       (let ((target (%seek-bar-sec-at-x n x)))
         (setf (seek-bar-dragging-p n) t
               (seek-bar-position n) target)
         (when (seek-bar-on-seek n) (funcall (seek-bar-on-seek n) target))
         (ui-invalidate n :layout nil)
         (values t :capture)))
      ((and (eq phase :drag) (seek-bar-dragging-p n) (plusp dur))
       (let ((target (%seek-bar-sec-at-x n x)))
         (setf (seek-bar-position n) target)
         (when (seek-bar-on-seek n) (funcall (seek-bar-on-seek n) target))
         (ui-invalidate n :layout nil)
         (values t nil)))
      ((and (eq phase :release) (seek-bar-dragging-p n))
       (setf (seek-bar-dragging-p n) nil)
       (ui-invalidate n :layout nil)
       (values t :release))
      (t (values nil nil)))))

(defmethod ui-render ((n tube-seek-bar) canvas theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (ramp (theme-chrome-ramp theme))
         (ty (+ y (ash (- h 8) -1)))
         (tw (max 1 (- w 8)))
         (tx (+ x 4))
         (dur (seek-bar-duration n))
         (frac (if (plusp dur)
                   (max 0.0f0 (min 1.0f0 (/ (seek-bar-position n) dur)))
                   0.0f0))
         (fill-w (round (* tw frac)))
         (accent (theme-semantic-fg theme :accent :surface :well))
         (fg (theme-semantic-fg theme :fg :surface :well))
         (ticks (seek-bar-chapter-fracs n)))
    (with-widget-clip (canvas x y w h)
      (paint-bevel canvas tx ty tw 8
                   (theme-well-base theme) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                   :bevel 1 :sunken-p t)
      (when (plusp fill-w)
        (canvas-fill-rect canvas (+ tx 1) (+ ty 1) (max 0 (min (- tw 2) fill-w)) 6 accent))
      ;; Chapter tick marks (zero-alloc loop over precomputed simple-vector)
      (when (and (simple-vector-p ticks) (plusp (length ticks)))
        (dotimes (i (length ticks))
          (let* ((cf (svref ticks i))
                 (cx (+ tx (round (* tw cf)))))
            (when (and (> cx (+ tx 2)) (< cx (+ tx tw -2)))
              (canvas-fill-rect canvas cx (+ ty 1) 1 6 (theme-chrome-base theme))))))
      ;; Playhead thumb
      (when (plusp dur)
        (let ((kx (max tx (min (+ tx tw -6) (+ tx fill-w -3)))))
          (canvas-fill-rect canvas kx (+ y 2) 6 (max 4 (- h 4)) fg))))))

(defclass tube-volume-bar (ui-node)
  ((volume-pct :initarg :volume-pct :initform 100.0f0 :accessor volume-bar-pct)
   (muted-p :initarg :muted-p :initform nil :accessor volume-bar-muted-p)
   (dragging-p :initform nil :accessor volume-bar-dragging-p)
   (on-volume :initarg :on-volume :initform nil :accessor volume-bar-on-volume))
  (:default-initargs :min-w 68 :min-h 18 :weight 0)
  (:documentation "Clickable and draggable compact volume slider (0..100%) with 0 B steady-state render."))

(defmethod ui-measure ((n tube-volume-bar) avail-w avail-h)
  (declare (ignore avail-w avail-h))
  (values 68 18))

(defmethod ui-pointer-action ((n tube-volume-bar) (button (eql 272)))
  (declare (ignore n))
  (values :volume "Click or drag to adjust volume"))

(defun %vol-bar-pct-at-x (n local-x)
  (let* ((w (max 1 (- (ui-w n) 6)))
         (frac (max 0.0f0 (min 1.0f0 (/ (float (- local-x 3) 1.0f0) (float w 1.0f0))))))
    (* frac 100.0f0)))

(defmethod ui-handle-pointer ((n tube-volume-bar) phase x y button mods)
  (declare (ignore y mods))
  (cond
    ((and (eq phase :press) (= button 272))
     (let ((pct (%vol-bar-pct-at-x n x)))
       (setf (volume-bar-dragging-p n) t
             (volume-bar-pct n) pct
             (volume-bar-muted-p n) nil)
       (when (volume-bar-on-volume n) (funcall (volume-bar-on-volume n) pct))
       (ui-invalidate n :layout nil)
       (values t :capture)))
    ((and (eq phase :drag) (volume-bar-dragging-p n))
     (let ((pct (%vol-bar-pct-at-x n x)))
       (setf (volume-bar-pct n) pct
             (volume-bar-muted-p n) nil)
       (when (volume-bar-on-volume n) (funcall (volume-bar-on-volume n) pct))
       (ui-invalidate n :layout nil)
       (values t nil)))
    ((and (eq phase :release) (volume-bar-dragging-p n))
     (setf (volume-bar-dragging-p n) nil)
     (ui-invalidate n :layout nil)
     (values t :release))
    (t (values nil nil))))

(defmethod ui-render ((n tube-volume-bar) canvas theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (ramp (theme-chrome-ramp theme))
         (ty (+ y (ash (- h 8) -1)))
         (tw (max 1 (- w 6)))
         (tx (+ x 3))
         (muted (volume-bar-muted-p n))
         (frac (if muted 0.0f0 (max 0.0f0 (min 1.0f0 (/ (volume-bar-pct n) 100.0f0)))))
         (fill-w (round (* tw frac)))
         (col (theme-semantic-fg theme (if muted :muted :ok) :surface :well)))
    (with-widget-clip (canvas x y w h)
      (paint-bevel canvas tx ty tw 8
                   (theme-well-base theme) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                   :bevel 1 :sunken-p t)
      (when (plusp fill-w)
        (canvas-fill-rect canvas (+ tx 1) (+ ty 1) (max 0 (min (- tw 2) fill-w)) 6 col))
      (let ((kx (max tx (min (+ tx tw -4) (+ tx fill-w -2)))))
        (canvas-fill-rect canvas kx (+ y 3) 4 (max 4 (- h 6))
                          (theme-semantic-fg theme :fg :surface :well))))))

(defclass tube-list-row (ui-node)
  ((title-line :initarg :title-line :initform "" :accessor row-title-line)
   (meta-line :initarg :meta-line :initform "" :accessor row-meta-line)
   (tag-text :initarg :tag-text :initform "" :accessor row-tag-text)
   (tag-role :initarg :tag-role :initform :muted :accessor row-tag-role)
   (selected-p :initarg :selected-p :initform nil :accessor row-selected-p)
   (dimmed-p :initarg :dimmed-p :initform nil :accessor row-dimmed-p)
   (on-select :initarg :on-select :initform nil :accessor row-on-select)
   (on-activate :initarg :on-activate :initform nil :accessor row-on-activate)
   (last-click-ms :initform 0 :accessor row-last-click-ms))
  (:default-initargs :min-w 120 :min-h 40 :focusable-p t)
  (:documentation "Two-line cached video/channel/chapter/transcript/related list row with 0 B steady-state render."))

(defmethod ui-measure ((n tube-list-row) avail-w avail-h)
  (declare (ignore avail-h))
  (values (max (ui-min-w n) avail-w) (ui-min-h n)))

(defmethod ui-pointer-action ((n tube-list-row) (button (eql 272)))
  (declare (ignore n))
  (values :select "Select item (double-click to activate)"))

(defmethod ui-render ((n tube-list-row) canvas theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (sel (row-selected-p n))
         (bg (if sel (theme-active-base theme) (theme-well-base theme)))
         (surface (if sel :active :well))
         (fg (if sel
                 (auto-contrast-fg bg)
                 (theme-semantic-fg theme (if (row-dimmed-p n) :muted :fg) :surface :well)))
         (sub-fg (if sel
                     (auto-contrast-fg bg)
                     (theme-semantic-fg theme :muted :surface :well)))
         (tag (row-tag-text n)))
    (with-widget-clip (canvas x y w h)
      (canvas-fill-rect canvas x y w h bg)
      (when sel
        (canvas-fill-rect canvas x y 3 h (theme-semantic-fg theme :accent :surface :active)))
      (canvas-fill-rect canvas x (+ y h -1) w 1 (theme-hairline theme))
      (let ((tx (+ x 8))
            (ty (+ y 4)))
        (when (and (stringp tag) (plusp (length tag)))
          (let ((tcol (if sel
                          (auto-contrast-fg bg)
                          (theme-semantic-fg theme (row-tag-role n) :surface surface))))
            (canvas-draw-text canvas tag tx ty tcol :font :mono-small)
            (incf tx (+ (canvas-measure-text canvas tag :font :mono-small) 6))))
        (canvas-draw-text canvas (row-title-line n) tx ty fg :font :ui)
        (when (plusp (length (row-meta-line n)))
          (canvas-draw-text canvas (row-meta-line n) (+ x 8) (+ y 22) sub-fg :font :mono-small))))))

(defmethod ui-handle-pointer ((n tube-list-row) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((now-ms (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second))
           (dbl-p (and (plusp (row-last-click-ms n)) (< (- now-ms (row-last-click-ms n)) 420))))
      (setf (row-last-click-ms n) now-ms)
      (when (row-on-select n) (funcall (row-on-select n)))
      (when (and dbl-p (row-on-activate n)) (funcall (row-on-activate n)))
      (values t nil))))

;;; ---------------------------------------------------------------------------
;;; 2. GENERIX-TUBE-APP Application Class
;;; ---------------------------------------------------------------------------

(defclass generix-tube-app (ui-window-app)
  ((active-tab :initarg :active-tab :initform :feed :accessor tube-active-tab)
   (detail-tab :initarg :detail-tab :initform :info :accessor tube-detail-tab)
   (quality :initform (or (setting-value :generix-tube-quality) :1080p) :accessor tube-quality)
   (player :initarg :player :initform (make-default-tube-player) :accessor tube-player)
   (videos :initform nil :accessor tube-videos)
   (channels :initform nil :accessor tube-channels)
   (selected-index :initform 0 :accessor tube-selected-index)
   (recommended-continuation :initform "" :accessor tube-recommended-continuation)
   (active-stream :initform nil :accessor tube-active-stream)
   (transcript-cues :initform nil :accessor tube-transcript-cues)
   (transcript-video-id :initform nil :accessor tube-transcript-video-id)
   (transcript-filter :initform "" :accessor tube-transcript-filter)
   (related-videos :initform nil :accessor tube-related-videos)
   (related-video-id :initform nil :accessor tube-related-video-id)
   (comments :initform nil :accessor tube-comments)
   (comments-video-id :initform nil :accessor tube-comments-video-id)
   (comments-continuation :initform "" :accessor tube-comments-continuation)
   (video-popped-out-p :initform nil :accessor tube-video-popped-out-p)
   (video-fullscreen-p :initform nil :accessor tube-video-fullscreen-p)
   (theater-mode-p :initform nil :accessor tube-theater-mode-p)
   (pending-focus-mpv-p :initform nil :accessor tube-pending-focus-mpv-p)
   ;; Cached embedded foreign surface geometry (0 B when unchanged)
   (last-embed-sid :initform 0 :accessor tube-last-embed-sid)
   (last-embed-x :initform -1 :accessor tube-last-embed-x)
   (last-embed-y :initform -1 :accessor tube-last-embed-y)
   (last-embed-w :initform -1 :accessor tube-last-embed-w)
   (last-embed-h :initform -1 :accessor tube-last-embed-h)
   (status-plist :initform nil :accessor tube-status-plist)
   (status-message :initform "Ready" :accessor tube-status-message)
   (thumb-video-id :initform nil :accessor tube-thumb-video-id)
   (thumb-local-path :initform nil :accessor tube-thumb-local-path)
   (async-channel :initform (async:make-async-channel) :reader tube-async-channel)
   (pending-jobs :initform 0 :accessor tube-pending-jobs)
   (next-poll-tick :initform 0 :accessor tube-next-poll-tick)
   (last-sync-tick :initform 0 :accessor tube-last-sync-tick)
   (last-display-sec :initform -1 :accessor tube-last-display-sec)
   (last-display-playing :initform :unset :accessor tube-last-display-playing)
   (last-display-title :initform "" :accessor tube-last-display-title)
   (last-display-vol :initform -1 :accessor tube-last-display-vol)
   (last-display-muted :initform :unset :accessor tube-last-display-muted)
   (auto-fetch-p :initarg :auto-fetch-p :initform t :reader tube-auto-fetch-p)
   (closed-p :initform nil :accessor tube-closed-p)
   ;; Widget references for targeted 0-B updates
   (w-header :initform nil :accessor w-header)
   (w-nav-row :initform nil :accessor w-nav-row)
   (w-split :initform nil :accessor w-split)
   (w-theater-thumb :initform nil :accessor w-theater-thumb)
   (w-led :initform nil :accessor w-led)
   (w-status-badge :initform nil :accessor w-status-badge)
   (w-premium-badge :initform nil :accessor w-premium-badge)
   (w-quality-btn :initform nil :accessor w-quality-btn)
   (w-nav-bar :initform nil :accessor w-nav-bar)
   (w-search-input :initform nil :accessor w-search-input)
   (w-list-box :initform nil :accessor w-list-box)
   (w-list-scroll :initform nil :accessor w-list-scroll)
   (w-thumb :initform nil :accessor w-thumb)
   (w-detail-title :initform nil :accessor w-detail-title)
   (w-detail-meta :initform nil :accessor w-detail-meta)
   (w-popout-btn :initform nil :accessor w-popout-btn)
   (w-full-btn :initform nil :accessor w-full-btn)
   (w-theater-btn :initform nil :accessor w-theater-btn)
   (w-bar-theater-btn :initform nil :accessor w-bar-theater-btn)
   (w-bar-popout-btn :initform nil :accessor w-bar-popout-btn)
   (w-bar-full-btn :initform nil :accessor w-bar-full-btn)
   (w-detail-tabs :initform nil :accessor w-detail-tabs)
   (w-detail-box :initform nil :accessor w-detail-box)
   (w-detail-scroll :initform nil :accessor w-detail-scroll)
   (w-seek-bar :initform nil :accessor w-seek-bar)
   (w-elapsed-lbl :initform nil :accessor w-elapsed-lbl)
   (w-duration-lbl :initform nil :accessor w-duration-lbl)
   (w-vol-bar :initform nil :accessor w-vol-bar)
   (w-vol-lbl :initform nil :accessor w-vol-lbl)
   (w-mute-btn :initform nil :accessor w-mute-btn)
   (w-transport-title :initform nil :accessor w-transport-title)
   (w-transport-time :initform nil :accessor w-transport-time)
   (w-play-btn :initform nil :accessor w-play-btn)
   (w-speed-btn :initform nil :accessor w-speed-btn)
   (w-cc-btn :initform nil :accessor w-cc-btn)
   (w-cc-style-btn :initform nil :accessor w-cc-style-btn)
   (w-sub-style-bar :initform nil :accessor w-sub-style-bar)
   (w-sub-size-lbl :initform nil :accessor w-sub-size-lbl)
   (w-sub-color-btn :initform nil :accessor w-sub-color-btn)
   (w-sub-bg-btn :initform nil :accessor w-sub-bg-btn)
   (w-sub-pos-btn :initform nil :accessor w-sub-pos-btn)
   (w-sub-auto-btn :initform nil :accessor w-sub-auto-btn)
   (sub-style-open-p :initform nil :accessor tube-sub-style-open-p)
   (sub-loading-vid :initform nil :accessor tube-sub-loading-vid)
   (w-footer-msg :initform nil :accessor w-footer-msg))
  (:default-initargs :title "Generix Tube")
  (:documentation "Native Generix YouTube browser, embedded mpv IPC player, and LispAmp audio handoff window."))

(dolist (entry
         '((tube-active-tab . "Return the active primary navigation tab keyword (:RECOMMENDED, :FEED, :SEARCH, :QUEUE, :WATCH-LATER, :HISTORY, :SUBS).")
           (tube-detail-tab . "Return the active right-pane detail tab keyword (:INFO, :CHAPTERS, :TRANSCRIPT, :RELATED, :COMMENTS).")
           (tube-player . "Return the VIDEO-PLAYER-BACKEND instance owned by a GENERIX-TUBE-APP.")
           (tube-videos . "Return the list of TUBE-VIDEO items currently displayed in the left list.")
           (tube-channels . "Return the list of subscribed TUBE-CHANNEL items.")
           (tube-active-stream . "Return the latest TUBE-RESOLVED-STREAM for the selected or playing video, or NIL.")
           (tube-transcript-cues . "Return the list of TUBE-TRANSCRIPT-CUE structs loaded for the active video.")
           (tube-related-videos . "Return the list of Up Next / Related TUBE-VIDEO items loaded for the active video.")
           (tube-comments . "Return the list of TUBE-COMMENT structs loaded for the active video.")
           (tube-video-popped-out-p . "Return true when APP's video player is popped out into its own desktop window.")
           (tube-video-fullscreen-p . "Return true when APP's video player is currently fullscreen.")
           (tube-theater-mode-p . "Return true when APP is in full-window Theater mode with bottom video controls.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

;; Keep keyboard focus in Generix Tube while embedded mpv renders in the video pane.
(defmethod win:app-wants-keyboard-grab-p ((app generix-tube-app))
  (declare (ignore app))
  t)

(defun tube-selected-video (app)
  "Return the currently highlighted TUBE-VIDEO in APP, or NIL."
  (unless (eq (tube-active-tab app) :subs)
    (let ((vids (tube-videos app))
          (idx (tube-selected-index app)))
      (when (and vids (<= 0 idx) (< idx (length vids)))
        (nth idx vids)))))

(defun %tube-selected-channel (app)
  (when (eq (tube-active-tab app) :subs)
    (let ((chs (tube-channels app))
          (idx (tube-selected-index app)))
      (when (and chs (<= 0 idx) (< idx (length chs)))
        (nth idx chs)))))

(defun %set-footer (app text)
  (let ((clean (if (stringp text) text "")))
    (unless (equal clean (tube-status-message app))
      (setf (tube-status-message app) clean)
      (when (w-footer-msg app)
        (setf (ui-label-text (w-footer-msg app)) clean)))))

(defun %submit-tube-job (app tag thunk)
  (incf (tube-pending-jobs app))
  (let ((ch (tube-async-channel app)))
    (async:submit-async-job
     (lambda ()
       (handler-case
           (let ((res (multiple-value-list (funcall thunk))))
             (async:channel-post ch (cons tag (cons :ok res))))
         (error (e)
           (async:channel-post ch (list tag :err (format nil "~A" e)))))))))

;;; ---------------------------------------------------------------------------
;;; 2b. Embedded Tier 1 mpv Wayland Surface Lifecycle, Pop-Out & Fullscreen
;;; ---------------------------------------------------------------------------

(defun %tube-find-native-window (app)
  (let ((s (and (boundp 'session:*active-session*) session:*active-session*)))
    (when s
      (find app (session:session-native-windows s) :key #'win:native-window-app :test #'eq))))

(defun %tube-find-surface-entry (eng sid)
  (when (and eng sid (/= sid hal:+hal-handle-null+))
    (let ((n (wm:engine-surface-count eng)))
      (dotimes (i n nil)
        (let ((e (wm:engine-surface-at eng i)))
          (when (and e (wm:surface-entry-active-p e) (= (wm:surface-entry-id e) sid))
            (return e)))))))

(defun %tube-player-surface-id (app)
  (let ((p (tube-player app)))
    (or (player-surface-id p) 0)))

(defun %active-video-viewport (app)
  (if (tube-theater-mode-p app)
      (w-theater-thumb app)
      (w-thumb app)))

(defun %tube-sync-video-mode-buttons (app)
  (let ((pop-lbl (if (tube-video-popped-out-p app) "Dock" "Pop Out"))
        (full-lbl (if (tube-video-fullscreen-p app) "ExitFull" "Full"))
        (thr-lbl (if (tube-theater-mode-p app) "Normal" "Theater")))
    (when (w-popout-btn app) (setf (ui-label-text (w-popout-btn app)) pop-lbl))
    (when (w-bar-popout-btn app) (setf (ui-label-text (w-bar-popout-btn app)) pop-lbl))
    (when (w-full-btn app) (setf (ui-label-text (w-full-btn app)) full-lbl))
    (when (w-bar-full-btn app) (setf (ui-label-text (w-bar-full-btn app)) full-lbl))
    (when (w-theater-btn app) (setf (ui-label-text (w-theater-btn app)) thr-lbl))
    (when (w-bar-theater-btn app) (setf (ui-label-text (w-bar-theater-btn app)) thr-lbl))))

(defun %tube-detach-embedded-surface (app)
  (let* ((nw (%tube-find-native-window app))
         (entry (and nw (win:window-entry nw)))
         (s (and (boundp 'session:*active-session*) session:*active-session*))
         (eng (and s (session:session-engine s))))
    (when entry
      (wm:surface-entry-detach-foreign-surface entry))
    (dolist (vp (list (w-thumb app) (w-theater-thumb app)))
      (when (and vp (thumb-view-embedded-active-p vp))
        (setf (thumb-view-embedded-active-p vp) nil)
        (ui-invalidate vp :layout nil)))
    (when (plusp (tube-last-embed-sid app))
      (setf (tube-last-embed-sid app) 0
            (tube-last-embed-x app) -1
            (tube-last-embed-y app) -1
            (tube-last-embed-w app) -1
            (tube-last-embed-h app) -1)
      (when eng (wm:engine-mark-dirty eng)))))

(defun %tube-sync-embedded-surface (app &key force)
  "Sync the active video player's foreign surface into APP's viewport (0 B steady-state when unchanged)."
  (let* ((p (tube-player app))
         (sid (or (player-surface-id p) 0))
         (want-embed (and (player-alive-p p)
                          (plusp sid)
                          (not (tube-video-popped-out-p app))
                          (not (tube-video-fullscreen-p app))))
         (nw (%tube-find-native-window app))
         (entry (and nw (win:window-entry nw)))
         (thumb (%active-video-viewport app))
         (other-thumb (if (tube-theater-mode-p app) (w-thumb app) (w-theater-thumb app)))
         (root (ui-app-root app))
         (s (and (boundp 'session:*active-session*) session:*active-session*))
         (eng (and s (session:session-engine s))))
    (when (and other-thumb (thumb-view-embedded-active-p other-thumb))
      (setf (thumb-view-embedded-active-p other-thumb) nil)
      (ui-invalidate other-thumb :layout nil))
    (cond
      ((and want-embed entry thumb root eng
            (ui-visible-p thumb)
            (> (ui-w thumb) 8) (> (ui-h thumb) 8))
       (multiple-value-bind (cx cy cw ch)
           (frame-content-geometry *active-theme*
                                   (wm:surface-entry-width entry)
                                   (wm:surface-entry-height entry))
         (declare (ignore cw ch))
         (let* ((vx (+ cx (ui-x thumb) 2))
                (vy (+ cy (ui-y thumb) 2))
                (vw (max 16 (- (ui-w thumb) 4)))
                (vh (max 16 (- (ui-h thumb) 4))))
           (when (or force
                     (/= sid (tube-last-embed-sid app))
                     (/= vx (tube-last-embed-x app))
                     (/= vy (tube-last-embed-y app))
                     (/= vw (tube-last-embed-w app))
                     (/= vh (tube-last-embed-h app)))
             (wm:surface-entry-attach-foreign-surface entry sid vx vy vw vh)
             (ignore-errors
               (hal:backend-configure-surface (wm:engine-backend eng) sid vw vh 1))
             (ignore-errors (player-resize p vw vh))
             (setf (tube-last-embed-sid app) sid
                   (tube-last-embed-x app) vx
                   (tube-last-embed-y app) vy
                   (tube-last-embed-w app) vw
                   (tube-last-embed-h app) vh)
             (unless (thumb-view-embedded-active-p thumb)
               (setf (thumb-view-embedded-active-p thumb) t)
               (ui-invalidate thumb :layout nil))
             (wm:engine-mark-dirty eng)))))
      ((plusp (tube-last-embed-sid app))
       (%tube-detach-embedded-surface app)))))

(defun %tube-focus-mpv-surface (app)
  (let* ((s (and (boundp 'session:*active-session*) session:*active-session*))
         (eng (and s (session:session-engine s)))
         (sid (%tube-player-surface-id app))
         (mpv-entry (%tube-find-surface-entry eng sid)))
    (when mpv-entry
      (ignore-errors (invoke-command 'focus-window mpv-entry)))))

(defun %tube-claim-embedded-surface (engine entry)
  "Tier 1 claimer predicate: claims generix-mpv (GXBR v2) and mpv IPC surfaces spawned by Generix Tube."
  (let ((app-id (wm:surface-entry-app-id entry)))
    (when (and (stringp app-id)
               (or (uiop:string-prefix-p "generix-mpv:" app-id)
                   (uiop:string-prefix-p "generix-tube-mpv:" app-id)))
      (dolist (app *tube-apps* nil)
        (let* ((p (tube-player app))
               (expected (player-surface-tag p)))
          (when (and (not (tube-closed-p app))
                     (stringp expected)
                     (string= app-id expected))
            (setf (player-surface-id p) (wm:surface-entry-id entry))
            ;; Match Generix Tube's monitor & activity so Pop-Out / Fullscreen appear on the right display
            (let* ((nw (%tube-find-native-window app))
                   (tube-entry (and nw (win:window-entry nw))))
              (when tube-entry
                (setf (wm:surface-entry-output-id entry) (wm:surface-entry-output-id tube-entry)
                      (wm:surface-entry-activity entry) (wm:surface-entry-activity tube-entry))))
            (if (not (tube-video-popped-out-p app))
                (progn
                  (%tube-sync-embedded-surface app :force t)
                  (wm:engine-mark-dirty engine)
                  (return t))
                (progn
                  ;; Popped-out mode: let Tier 1 tile/show it and focus it on next poll so tabbed monitors switch to it.
                  (setf (tube-pending-focus-mpv-p app) t)
                  (return nil)))))))))

(defun tube-toggle-popout (app)
  "Toggle APP's video player between embedded in-window playback and a popped-out desktop window."
  (let* ((p (tube-player app))
         (next-popped (not (tube-video-popped-out-p app)))
         (s (and (boundp 'session:*active-session*) session:*active-session*))
         (eng (and s (session:session-engine s)))
         (sid (%tube-player-surface-id app))
         (mpv-entry (%tube-find-surface-entry eng sid))
         (nw (%tube-find-native-window app))
         (tube-entry (and nw (win:window-entry nw))))
    (setf (tube-video-popped-out-p app) next-popped
          (player-embedded-p p) (not next-popped))
    (if next-popped
        (progn
          (%tube-detach-embedded-surface app)
          (when (and eng mpv-entry)
            (when tube-entry
              (setf (wm:surface-entry-output-id mpv-entry) (wm:surface-entry-output-id tube-entry)
                    (wm:surface-entry-activity mpv-entry) (wm:surface-entry-activity tube-entry)))
            (wm:engine-set-surface-hidden eng sid nil :reconfigure t)
            (ignore-errors (invoke-command 'focus-window mpv-entry)))
          (when (and (w-thumb app) (player-alive-p p))
            (setf (thumb-view-caption (w-thumb app)) "POPPED OUT (press 'p' to dock)")
            (ui-invalidate (w-thumb app) :layout nil))
          (%set-footer app "Video popped out to dedicated window (press 'p' to dock back in)."))
        (progn
          (when (tube-video-fullscreen-p app)
            (setf (tube-video-fullscreen-p app) nil
                  (player-fullscreen-p p) nil)
            (when (and eng (plusp sid))
              (wm:engine-set-fullscreen eng sid nil)))
          (when (and eng mpv-entry)
            (wm:engine-set-surface-hidden eng sid t :reconfigure t))
          (%tube-sync-embedded-surface app :force t)
          (when tube-entry
            (ignore-errors (invoke-command 'focus-window tube-entry)))
          (%set-footer app "Video docked inside Generix Tube.")))
    (%tube-sync-video-mode-buttons app)
    next-popped))

(defun tube-toggle-fullscreen (app)
  "Toggle edge-to-edge fullscreen on APP's active video player."
  (let* ((p (tube-player app))
         (next-fs (not (tube-video-fullscreen-p app)))
         (s (and (boundp 'session:*active-session*) session:*active-session*))
         (eng (and s (session:session-engine s)))
         (sid (%tube-player-surface-id app))
         (mpv-entry (%tube-find-surface-entry eng sid))
         (nw (%tube-find-native-window app))
         (tube-entry (and nw (win:window-entry nw))))
    (unless (player-alive-p p)
      (%set-footer app "Start playing a video first to enter fullscreen.")
      (return-from tube-toggle-fullscreen nil))
    (setf (tube-video-fullscreen-p app) next-fs
          (player-fullscreen-p p) next-fs)
    (if next-fs
        (progn
          (%tube-detach-embedded-surface app)
          (when (and eng mpv-entry)
            (when tube-entry
              (setf (wm:surface-entry-output-id mpv-entry) (wm:surface-entry-output-id tube-entry)
                    (wm:surface-entry-activity mpv-entry) (wm:surface-entry-activity tube-entry)))
            (wm:engine-set-surface-hidden eng sid nil :reconfigure nil)
            (wm:engine-set-fullscreen eng sid t)
            (ignore-errors (invoke-command 'focus-window mpv-entry)))
          (%set-footer app "Fullscreen video active (press Super+f or 'f' to return)."))
        (progn
          (when (and eng (plusp sid))
            (wm:engine-set-fullscreen eng sid nil))
          (if (not (tube-video-popped-out-p app))
              (progn
                (when (and eng mpv-entry)
                  (wm:engine-set-surface-hidden eng sid t :reconfigure t))
                (%tube-sync-embedded-surface app :force t)
                (when tube-entry
                  (ignore-errors (invoke-command 'focus-window tube-entry)))
                (%set-footer app "Returned to embedded video player."))
              (progn
                (when (and eng mpv-entry)
                  (ignore-errors (invoke-command 'focus-window mpv-entry)))
                (%set-footer app "Exited fullscreen (popped-out window).")))))
    (%tube-sync-video-mode-buttons app)
    next-fs))

(defun tube-toggle-theater (app)
  "Toggle Theater mode: maximize the video viewport to fill the Generix Tube window while keeping bottom controls visible."
  (let ((next (not (tube-theater-mode-p app))))
    ;; If entering Theater mode while popped out or fullscreen, dock back in seamlessly
    (when (and next (or (tube-video-popped-out-p app) (tube-video-fullscreen-p app)))
      (when (tube-video-fullscreen-p app) (tube-toggle-fullscreen app))
      (when (tube-video-popped-out-p app) (tube-toggle-popout app)))
    (setf (tube-theater-mode-p app) next)
    (when (w-header app) (setf (ui-visible-p (w-header app)) (not next)))
    (when (w-nav-row app) (setf (ui-visible-p (w-nav-row app)) (not next)))
    (when (w-split app) (setf (ui-visible-p (w-split app)) (not next)))
    (when (w-theater-thumb app)
      (setf (ui-visible-p (w-theater-thumb app)) next)
      (when (and next (w-thumb app))
        (setf (thumb-view-image (w-theater-thumb app)) (thumb-view-image (w-thumb app))
              (thumb-view-caption (w-theater-thumb app))
              (if (player-alive-p (tube-player app)) "" "THEATER MODE | Press Enter to Play or T/Esc to exit"))))
    (%tube-sync-video-mode-buttons app)
    (ui-invalidate (ui-app-root app) :layout t)
    (let ((nw (%tube-find-native-window app)))
      (when nw (setf (win:native-window-dirty-p nw) t)))
    (%tube-sync-embedded-surface app :force t)
    (%set-footer app (if next
                         "Theater mode active (press T or Esc to return to browser)."
                         "Returned to browser layout."))
    next))

;;; ---------------------------------------------------------------------------
;;; 2b. Live Captions Fetch & Configurable Subtitle Styling
;;; ---------------------------------------------------------------------------

(defparameter *tube-sub-color-presets*
  '(("White"  . "#FFFFFFFF")
    ("Yellow" . "#FFFFE066")
    ("Cyan"   . "#FF7CE8FF")
    ("Green"  . "#FF90F090")
    ("Amber"  . "#FFFFB74D"))
  "Preset text colors for Generix Tube captions.")

(defparameter *tube-sub-bg-presets*
  '(("Box 70%"   . "#B8000000")
    ("Solid Box" . "#EE000000")
    ("Light 40%" . "#66000000")
    ("Slate Box" . "#C8141E2E")
    ("Outline"   . "#00000000"))
  "Preset background box styles for Generix Tube captions.")

(defparameter *tube-sub-pos-presets*
  '(("Bottom" . 95)
    ("Low"    . 85)
    ("Mid"    . 50)
    ("Top"    . 10))
  "Preset vertical positions for Generix Tube captions.")

(defun %sub-preset-label (value presets &key (test #'equalp))
  (let ((hit (find value presets :key #'cdr :test test)))
    (if hit (car hit) (princ-to-string value))))

(defun %cycle-sub-preset (current presets &key (test #'equalp))
  (let* ((idx (position current presets :key #'cdr :test test))
         (next-idx (if idx (mod (1+ idx) (length presets)) 0)))
    (nth next-idx presets)))

(defun %sync-sub-style-ui (app)
  (let* ((p (tube-player app))
         (vis (player-captions-visible-p p))
         (sz (or (setting-value :generix-tube-sub-size) 44))
         (col (or (setting-value :generix-tube-sub-color) "#FFFFFFFF"))
         (bg (or (setting-value :generix-tube-sub-bg-color) "#B8000000"))
         (pos (or (setting-value :generix-tube-sub-pos) 95))
         (auto-p (setting-value :generix-tube-sub-auto-p)))
    (when (w-cc-btn app)
      (setf (ui-button-latched-p (w-cc-btn app)) (not (null vis))))
    (when (w-cc-style-btn app)
      (setf (ui-button-latched-p (w-cc-style-btn app)) (not (null (tube-sub-style-open-p app)))))
    (when (w-sub-size-lbl app)
      (setf (ui-label-text (w-sub-size-lbl app)) (format nil "~Dpt" (truncate sz))))
    (when (w-sub-color-btn app)
      (setf (ui-label-text (w-sub-color-btn app))
            (format nil "Color: ~A" (%sub-preset-label col *tube-sub-color-presets*))))
    (when (w-sub-bg-btn app)
      (setf (ui-label-text (w-sub-bg-btn app))
            (format nil "Bg: ~A" (%sub-preset-label bg *tube-sub-bg-presets*))))
    (when (w-sub-pos-btn app)
      (setf (ui-label-text (w-sub-pos-btn app))
            (format nil "Pos: ~A" (%sub-preset-label pos *tube-sub-pos-presets* :test #'eql))))
    (when (w-sub-auto-btn app)
      (setf (ui-label-text (w-sub-auto-btn app))
            (if auto-p "Auto: ON" "Auto: OFF"))
      (setf (ui-button-latched-p (w-sub-auto-btn app)) (not (null auto-p))))))

(defun tube-apply-subtitle-style (app)
  "Apply the current :GENERIX-TUBE-SUB-* settings live to APP's active video player."
  (let ((p (tube-player app)))
    (player-set-subtitle-style p
                               :size (or (setting-value :generix-tube-sub-size) 44)
                               :color (or (setting-value :generix-tube-sub-color) "#FFFFFFFF")
                               :bg-color (or (setting-value :generix-tube-sub-bg-color) "#B8000000")
                               :border-color (or (setting-value :generix-tube-sub-border-color) "#FF000000")
                               :border-size (or (setting-value :generix-tube-sub-border-size) 2.0)
                               :pos (or (setting-value :generix-tube-sub-pos) 95)
                               :font (setting-value :generix-tube-sub-font)))
  (%sync-sub-style-ui app)
  t)

(defun tube-toggle-sub-style-bar (app)
  "Show or hide the live Caption Style configuration bar above the bottom controls dock."
  (let ((next (not (tube-sub-style-open-p app))))
    (setf (tube-sub-style-open-p app) next)
    (when (w-sub-style-bar app)
      (setf (ui-visible-p (w-sub-style-bar app)) next))
    (%sync-sub-style-ui app)
    (ui-invalidate (ui-app-root app) :layout t)
    (let ((nw (%tube-find-native-window app)))
      (when nw (setf (win:native-window-dirty-p nw) t)))
    (%tube-sync-embedded-surface app :force t)
    next))

(defun %tube-request-subtitles (app vid &key (show-p t))
  (when (and (stringp vid) (plusp (length vid)))
    (let ((lang (or (setting-value :generix-tube-sub-lang) "en")))
      (setf (tube-sub-loading-vid app) vid)
      (%set-footer app (format nil "Fetching captions (~A)..." lang))
      (%submit-tube-job app (list :subtitles vid show-p lang)
                        (lambda () (tube-fetch-subtitle-vtt vid :lang lang))))))

(defun tube-toggle-captions (app)
  "Toggle captions on APP's active video, fetching clean WebVTT captions on demand if not yet loaded."
  (let* ((p (tube-player app))
         (vid (player-current-video-id p)))
    (unless (and (player-alive-p p) (stringp vid) (plusp (length vid)))
      (%set-footer app "Start playing a video first to toggle captions.")
      (return-from tube-toggle-captions nil))
    (cond
      ((player-has-subtitle-p p)
       (let ((now-vis (player-toggle-captions p)))
         (%sync-sub-style-ui app)
         (%set-footer app (if now-vis "Captions ON." "Captions OFF."))
         now-vis))
      (t
       (%tube-request-subtitles app vid :show-p t)
       t))))

(defun %tube-adjust-sub-size (app delta)
  (let* ((cur (or (setting-value :generix-tube-sub-size) 44))
         (next (max 16 (min 120 (+ (truncate cur) delta)))))
    (setf (setting-value :generix-tube-sub-size) next)
    (tube-apply-subtitle-style app)
    (%set-footer app (format nil "Caption size: ~Dpt" next))))

(defun %tube-cycle-sub-color (app)
  (let* ((cur (or (setting-value :generix-tube-sub-color) "#FFFFFFFF"))
         (next (%cycle-sub-preset cur *tube-sub-color-presets*)))
    (setf (setting-value :generix-tube-sub-color) (cdr next))
    (tube-apply-subtitle-style app)
    (%set-footer app (format nil "Caption color: ~A (~A)" (car next) (cdr next)))))

(defun %tube-cycle-sub-bg (app)
  (let* ((cur (or (setting-value :generix-tube-sub-bg-color) "#B8000000"))
         (next (%cycle-sub-preset cur *tube-sub-bg-presets*)))
    (setf (setting-value :generix-tube-sub-bg-color) (cdr next))
    (tube-apply-subtitle-style app)
    (%set-footer app (format nil "Caption background: ~A" (car next)))))

(defun %tube-cycle-sub-pos (app)
  (let* ((cur (or (setting-value :generix-tube-sub-pos) 95))
         (next (%cycle-sub-preset cur *tube-sub-pos-presets* :test #'eql)))
    (setf (setting-value :generix-tube-sub-pos) (cdr next))
    (tube-apply-subtitle-style app)
    (%set-footer app (format nil "Caption position: ~A (~D%%)" (car next) (cdr next)))))

(defun %tube-toggle-sub-auto (app)
  (let ((next (not (setting-value :generix-tube-sub-auto-p))))
    (setf (setting-value :generix-tube-sub-auto-p) next)
    (%sync-sub-style-ui app)
    (%set-footer app (if next "Auto-captions ON for new videos." "Auto-captions OFF."))))

;;; ---------------------------------------------------------------------------
;;; 3. UI Rendering & List/Detail Synchronization
;;; ---------------------------------------------------------------------------

(defun %truncate-ascii (text max-len)
  (let* ((s (or text ""))
         (clean (with-output-to-string (out)
                  (loop for ch across s
                        for code = (char-code ch) do
                          (cond
                            ((<= 32 code 126) (write-char ch out))
                            ((or (char= ch #\Newline) (char= ch #\Tab)) (write-char #\Space out))
                            (t (write-char #\? out)))))))
    (if (> (length clean) max-len)
        (concatenate 'string (subseq clean 0 (max 0 (- max-len 3))) "...")
        clean)))

(defun %video-row-tag (v active-vid)
  (cond
    ((and active-vid (equal active-vid (tube-video-id v))) (values "[PLAY]" :ok))
    ((tube-video-live-p v) (values "[LIVE]" :err))
    ((tube-video-in-queue-p v) (values "[Q]" :accent))
    ((tube-video-watched-p v) (values "[DONE]" :muted))
    (t (values "[NEW]" :warn))))

(defun %rebuild-list-pane (app)
  (let ((box (w-list-box app)))
    (when box
      (let* ((tab (tube-active-tab app))
             (sel (tube-selected-index app))
             (active-vid (player-current-video-id (tube-player app)))
             (rows
               (cond
                 ((eq tab :subs)
                  (let ((chs (tube-channels app)))
                    (if (null chs)
                        (list (ui-lbl "No subscribed channels yet. Type @handle above or click [Sync Subs]."
                                      :color-role :muted :font :mono-small))
                        (loop for ch in chs for i from 0
                              collect (let ((idx i) (cid (tube-channel-id ch)))
                                        (make-instance
                                         'tube-list-row
                                         :tag-text (if (plusp (tube-channel-unwatched-count ch))
                                                       (format nil "[~D]" (tube-channel-unwatched-count ch))
                                                       "[0]")
                                         :tag-role (if (plusp (tube-channel-unwatched-count ch)) :accent :muted)
                                         :title-line (%truncate-ascii (tube-channel-title ch) 62)
                                         :meta-line (%truncate-ascii
                                                     (format nil "~A | ~D videos~@[ | ERR: ~A~]"
                                                             (if (plusp (length (tube-channel-handle ch)))
                                                                 (tube-channel-handle ch)
                                                                 cid)
                                                             (tube-channel-video-count ch)
                                                             (when (plusp (length (tube-channel-last-error ch)))
                                                               (tube-channel-last-error ch)))
                                                     72)
                                         :selected-p (= idx sel)
                                         :on-select (lambda () (%select-index app idx))
                                         :on-activate (lambda () (%open-channel-feed app cid))))))))
                 (t
                  (let ((vids (tube-videos app)))
                    (if (null vids)
                        (list (ui-lbl (case tab
                                        (:recommended "Loading personalized Home recommendations...")
                                        (:feed "Feed empty. Click [Sync Subs] or [Refresh], or search with '/'.")
                                        (:search "Type a query or paste a YouTube URL in the search box and press Enter.")
                                        (:queue "Queue is empty. Press 'q' on any video to add it.")
                                        (:watch-later "Watch Later is empty or cookies are not verified yet.")
                                        (:history "No watch history recorded yet.")
                                        (otherwise "No videos."))
                                      :color-role :muted :font :mono-small))
                        (append
                         (loop for v in vids for i from 0
                               collect (let ((idx i))
                                         (multiple-value-bind (tag role) (%video-row-tag v active-vid)
                                           (make-instance
                                            'tube-list-row
                                            :tag-text tag
                                            :tag-role role
                                            :title-line (%truncate-ascii (tube-video-title v) 58)
                                            :meta-line (%truncate-ascii
                                                        (format nil "~A | ~A~@[ | ~A~]~@[ | @~A~]"
                                                                (tube-video-channel-title v)
                                                                (tube-format-duration (tube-video-duration-sec v))
                                                                (let ((vw (tube-format-views (tube-video-view-count v))))
                                                                  (when (plusp (length vw)) vw))
                                                                (when (> (tube-video-position-sec v) 5.0f0)
                                                                  (tube-format-duration (tube-video-position-sec v))))
                                                        72)
                                            :selected-p (= idx sel)
                                            :dimmed-p (tube-video-watched-p v)
                                            :on-select (lambda () (%select-index app idx))
                                            :on-activate (lambda () (tube-play-selected app))))))
                         (when (and (eq tab :recommended)
                                    (plusp (length (tube-recommended-continuation app))))
                           (list (ui-btn "Load More Recommended..."
                                         (lambda () (%load-more-recommended app))))))))))))
        (ui-rebuild-children box rows)
        (ui-invalidate (ui-app-root app) :layout t)))))

(defun %open-related-video (app video &key play-p)
  "Select VIDEO from the Related tab (inserting it into the active list if needed) and optionally play it."
  (let* ((vid (tube-video-id video))
         (existing (position vid (tube-videos app) :key #'tube-video-id :test #'equal)))
    (if existing
        (%select-index app existing)
        (progn
          (setf (tube-videos app) (cons video (tube-videos app))
                (tube-selected-index app) 0)
          (%rebuild-list-pane app)
          (%sync-detail-header app)
          (%rebuild-detail-content app)))
    (when play-p
      (tube-play-selected app))))

(defun %rebuild-detail-content (app)
  (let ((box (w-detail-box app))
        (v (tube-selected-video app))
        (st (tube-active-stream app))
        (dtab (tube-detail-tab app)))
    (when box
      (let* ((matching-stream (and st v (equal (tube-stream-video-id st) (tube-video-id v)) st))
             (children
               (cond
                 ((null v)
                  (let ((ch (%tube-selected-channel app)))
                    (if ch
                        (list (ui-lbl (format nil "Channel: ~A" (%truncate-ascii (tube-channel-title ch) 48)) :font :ui)
                              (ui-lbl (format nil "ID: ~A" (tube-channel-id ch)) :color-role :muted :font :mono-small)
                              (ui-lbl (format nil "RSS: ~A" (%truncate-ascii (tube-channel-rss-url ch) 54)) :color-role :muted :font :mono-small)
                              (ui-lbl "Double-click or press Enter to view this channel's feed." :color-role :accent :font :mono-small))
                        (list (ui-lbl "Select a video to inspect info, chapters, transcript, related, or comments."
                                      :color-role :muted :font :mono-small)))))
                 ((eq dtab :info)
                  (let* ((stream-desc (and matching-stream (tube-stream-description matching-stream)))
                         (vid-desc (tube-video-description v))
                         (desc (cond
                                 ((and (stringp stream-desc) (plusp (length stream-desc))) stream-desc)
                                 ((and (stringp vid-desc) (plusp (length vid-desc))) vid-desc)
                                 (t "No description loaded yet. Play or Resolve to load full metadata.")))
                         (preset-str
                           (if matching-stream
                               (format nil "Streams: ~{~A~^, ~}~@[ | PREMIUM~]"
                                       (loop for (k . p) in (tube-stream-presets matching-stream)
                                             collect (format nil "~A(~A)"
                                                             (if (eq k :audio-only) "AUDIO" k)
                                                             (or (getf p :format-id) "?")))
                                       (tube-stream-premium-available-p matching-stream))
                               "Streams: resolved on Play or Chapters")))
                    (list (make-instance 'ui-wrapped-label
                                         :text (%truncate-ascii preset-str 120)
                                         :color-role (if (and matching-stream (tube-stream-premium-available-p matching-stream))
                                                         :ok :accent)
                                         :font :mono-small)
                          (make-instance 'ui-wrapped-label
                                         :text (%truncate-ascii (tube-video-url v) 120)
                                         :color-role :muted
                                         :font :mono-small)
                          (make-instance 'ui-wrapped-label
                                         :text (%truncate-ascii desc 1600)
                                         :font :mono-small))))
                 ((eq dtab :chapters)
                  (let ((chaps (and matching-stream (tube-stream-chapters matching-stream))))
                    (if (null chaps)
                        (list (ui-lbl (if matching-stream
                                          "This video has no chapters."
                                          "Play or click Chapters to resolve video chapters.")
                                      :color-role :muted :font :mono-small))
                        (loop for ch in chaps
                              collect (let ((start (tube-chapter-start-sec ch))
                                            (ctitle (tube-chapter-title ch)))
                                        (make-instance
                                         'tube-list-row
                                         :min-h 28
                                         :tag-text (format nil "[~A]" (tube-format-duration start))
                                         :tag-role :accent
                                         :title-line (%truncate-ascii ctitle 48)
                                         :meta-line ""
                                         :on-select (lambda () (%seek-or-start-at app start))
                                         :on-activate (lambda () (%seek-or-start-at app start))))))))
                 ((eq dtab :transcript)
                  (let* ((cues (and (equal (tube-transcript-video-id app) (tube-video-id v))
                                    (tube-transcript-cues app)))
                         (flt (string-trim '(#\Space #\Tab) (tube-transcript-filter app)))
                         (shown (if (plusp (length flt))
                                    (remove-if-not (lambda (c) (search flt (tube-transcript-cue-text c) :test #'char-equal)) cues)
                                    cues)))
                    (if (null shown)
                        (list (ui-lbl (if (null cues)
                                          "No transcript loaded yet. Click Text or press 't'."
                                          "No transcript lines match the filter.")
                                      :color-role :muted :font :mono-small))
                        (loop for c in (subseq shown 0 (min (length shown) 160))
                              collect (let ((start (tube-transcript-cue-start-sec c)))
                                        (make-instance
                                         'tube-list-row
                                         :min-h 26
                                         :tag-text (format nil "[~A]" (tube-format-duration start))
                                         :tag-role :muted
                                         :title-line (%truncate-ascii (tube-transcript-cue-text c) 52)
                                         :meta-line ""
                                         :on-select (lambda () (%seek-or-start-at app start))
                                         :on-activate (lambda () (%seek-or-start-at app start))))))))
                 ((eq dtab :related)
                  (let ((rel (and (equal (tube-related-video-id app) (tube-video-id v))
                                  (tube-related-videos app))))
                    (if (null rel)
                        (list (ui-lbl "Loading Up Next / Related videos..."
                                      :color-role :muted :font :mono-small))
                        (loop for rv in rel
                              collect (let ((item rv))
                                        (make-instance
                                         'tube-list-row
                                         :min-h 38
                                         :tag-text (if (tube-video-live-p item)
                                                       "[LIVE]"
                                                       (format nil "[~A]" (tube-format-duration (tube-video-duration-sec item))))
                                         :tag-role (if (tube-video-live-p item) :err :accent)
                                         :title-line (%truncate-ascii (tube-video-title item) 46)
                                         :meta-line (%truncate-ascii
                                                     (format nil "~A~@[ | ~A~]"
                                                             (tube-video-channel-title item)
                                                             (let ((vw (tube-format-views (tube-video-view-count item))))
                                                               (when (plusp (length vw)) vw)))
                                                     52)
                                         :on-select (lambda () (%open-related-video app item :play-p nil))
                                         :on-activate (lambda () (%open-related-video app item :play-p t))))))))
                 ((eq dtab :comments)
                  (let ((cmts (and (equal (tube-comments-video-id app) (tube-video-id v))
                                   (tube-comments app))))
                    (if (null cmts)
                        (list (ui-lbl "Loading top comments..."
                                      :color-role :muted :font :mono-small))
                        (append
                         (loop for cm in cmts
                               append (list
                                       (ui-lbl (%truncate-ascii
                                                (format nil "~@[~A ~]~A | ~A | +~A~@[ | ~A rep~]"
                                                        (when (tube-comment-creator-p cm) "[CREATOR]")
                                                        (tube-comment-author cm)
                                                        (tube-comment-published-time cm)
                                                        (tube-comment-likes cm)
                                                        (unless (member (tube-comment-reply-count cm) '("" "0") :test #'string=)
                                                          (tube-comment-reply-count cm)))
                                                64)
                                               :color-role (if (tube-comment-creator-p cm) :ok :accent)
                                               :font :mono-small)
                                       (make-instance 'ui-wrapped-label
                                                      :text (%truncate-ascii (tube-comment-text cm) 500)
                                                      :font :mono-small)))
                         (when (plusp (length (tube-comments-continuation app)))
                           (list (ui-btn "Load More Comments..."
                                         (lambda () (%load-more-comments app))))))))))))
        (ui-rebuild-children box children)
        (ui-invalidate (ui-app-root app) :layout t)))))

(defun %sync-detail-header (app)
  (let ((v (tube-selected-video app)))
    (when (w-detail-title app)
      (setf (ui-label-text (w-detail-title app))
            (if v (%truncate-ascii (tube-video-title v) 52) "Generix Tube")))
    (when (w-detail-meta app)
      (setf (ui-label-text (w-detail-meta app))
            (if v
                (%truncate-ascii
                 (format nil "~A | ~A~@[ | ~A~]"
                         (tube-video-channel-title v)
                         (tube-format-duration (tube-video-duration-sec v))
                         (let ((vw (tube-format-views (tube-video-view-count v))))
                           (when (plusp (length vw)) vw)))
                 56)
                (format nil "Companion: ~A" (tube-service-url)))))
    (when (and v (not (equal (tube-thumb-video-id app) (tube-video-id v))))
      (setf (tube-thumb-video-id app) (tube-video-id v)
            (tube-thumb-local-path app) nil)
      (when (w-thumb app)
        (setf (thumb-view-image (w-thumb app)) nil
              (thumb-view-caption (w-thumb app)) "LOADING PNG..."))
      (let ((vid (tube-video-id v)))
        (when (tube-auto-fetch-p app)
          (%submit-tube-job app (list :thumb vid)
                            (lambda () (tube-fetch-thumbnail-png vid :width 320))))))))

(defun %maybe-auto-fetch-detail-tab (app)
  "When the user selects a new video while viewing Related, Comments, Transcript, or Chapters, fetch lazily."
  (let ((v (tube-selected-video app))
        (dtab (tube-detail-tab app)))
    (when (and v (tube-auto-fetch-p app))
      (let ((vid (tube-video-id v)))
        (case dtab
          (:related
           (unless (equal (tube-related-video-id app) vid)
             (setf (tube-related-video-id app) vid
                   (tube-related-videos app) nil)
             (%set-footer app (format nil "Loading related videos for ~A..." vid))
             (%submit-tube-job app (list :related vid) (lambda () (tube-fetch-related vid :limit 25)))))
          (:comments
           (unless (equal (tube-comments-video-id app) vid)
             (setf (tube-comments-video-id app) vid
                   (tube-comments app) nil
                   (tube-comments-continuation app) "")
             (%set-footer app (format nil "Loading comments for ~A..." vid))
             (%submit-tube-job app (list :comments vid nil) (lambda () (tube-fetch-comments vid :limit 30)))))
          (:transcript
           (unless (equal (tube-transcript-video-id app) vid)
             (setf (tube-transcript-video-id app) vid
                   (tube-transcript-cues app) nil)
             (%set-footer app (format nil "Fetching transcript for ~A..." vid))
             (%submit-tube-job app (list :transcript vid) (lambda () (tube-fetch-transcript vid)))))
          (:chapters
           (unless (and (tube-active-stream app)
                        (equal (tube-stream-video-id (tube-active-stream app)) vid))
             (%set-footer app (format nil "Resolving chapters for ~A..." vid))
             (%submit-tube-job app (list :resolve-only vid) (lambda () (tube-resolve-video vid))))))))))

(defun %sync-seek-chapters (app)
  (let ((sb (w-seek-bar app))
        (st (tube-active-stream app)))
    (when sb
      (let* ((dur (and st (tube-stream-duration-sec st)))
             (chaps (and st (tube-stream-chapters st))))
        (setf (seek-bar-chapter-fracs sb)
              (if (and (numberp dur) (plusp dur) chaps)
                  (coerce
                   (loop for ch in chaps
                         for s = (tube-chapter-start-sec ch)
                         when (and (> s 0.5f0) (< s dur))
                           collect (max 0.0f0 (min 1.0f0 (/ (float s 1.0f0) (float dur 1.0f0)))))
                   'simple-vector)
                  #()))))))

(defun %sync-transport-bar (app &key force)
  "Update bottom seek bar, volume, and now-playing strip ONLY when visible state changes (0 B idle)."
  (let* ((p (tube-player app))
         (alive (player-alive-p p))
         (playing (and alive (player-playing-p p)))
         (pos (if alive (player-position-sec p) 0.0f0))
         (dur (if alive (player-duration-sec p) 0.0f0))
         (sec (if alive (truncate pos) -1))
         (title (if alive (player-current-title p) ""))
         (vol-int (round (player-volume p)))
         (muted (not (null (player-muted-p p)))))
    (when (or force
              (/= sec (tube-last-display-sec app))
              (not (eq playing (tube-last-display-playing app)))
              (not (equal title (tube-last-display-title app)))
              (/= vol-int (tube-last-display-vol app))
              (not (eq muted (tube-last-display-muted app))))
      (setf (tube-last-display-sec app) sec
            (tube-last-display-playing app) playing
            (tube-last-display-title app) title
            (tube-last-display-vol app) vol-int
            (tube-last-display-muted app) muted)
      (when (w-seek-bar app)
        (unless (seek-bar-dragging-p (w-seek-bar app))
          (setf (seek-bar-position (w-seek-bar app)) pos))
        (setf (seek-bar-duration (w-seek-bar app)) dur)
        (ui-invalidate (w-seek-bar app) :layout nil))
      (when (w-elapsed-lbl app)
        (setf (ui-label-text (w-elapsed-lbl app))
              (if alive (tube-format-duration pos) "--:--")))
      (when (w-duration-lbl app)
        (setf (ui-label-text (w-duration-lbl app))
              (if alive (tube-format-duration dur) "--:--")))
      (when (w-vol-bar app)
        (unless (volume-bar-dragging-p (w-vol-bar app))
          (setf (volume-bar-pct (w-vol-bar app)) (float vol-int 1.0f0)))
        (setf (volume-bar-muted-p (w-vol-bar app)) muted)
        (ui-invalidate (w-vol-bar app) :layout nil))
      (when (w-vol-lbl app)
        (setf (ui-label-text (w-vol-lbl app))
              (if muted "MUTE" (format nil "~D%" vol-int))))
      (when (w-mute-btn app)
        (setf (ui-label-text (w-mute-btn app)) (if muted "Unm" "Mute")))
      (when (w-transport-title app)
        (setf (ui-label-text (w-transport-title app))
              (if alive
                  (%truncate-ascii (format nil "~:[PAUSED~;PLAYING~]: ~A" playing title) 46)
                  "IDLE | Enter:Play embedded, T:Theater, p:Pop Out, f:Full, a:LispAmp")))
      (when (w-transport-time app)
        (setf (ui-label-text (w-transport-time app))
              (if alive
                  (format nil "~,2Fx" (player-speed p))
                  "1.00x")))
      (when (w-play-btn app)
        (setf (ui-label-text (w-play-btn app)) (if playing "Pause" "Play"))))))

(defun %sync-header-status (app)
  (let ((st (tube-status-plist app)))
    (when (w-led app)
      (setf (led-state (w-led app)) (if (getf st :ok) :ok :warn)))
    (when (w-status-badge app)
      (setf (ui-label-text (w-status-badge app))
            (if (getf st :ok)
                (format nil "ONLINE | yt-dlp ~A | ~D ch"
                        (or (getf st :ytdlp-version) "?")
                        (or (getf st :channels) 0))
                "OFFLINE")))
    (when (w-premium-badge app)
      (setf (ui-label-text (w-premium-badge app))
            (cond
              ((getf st :cookies-verified) "PREMIUM VERIFIED")
              ((getf st :cookies-configured) "COOKIES UNVERIFIED")
              (t "ANONYMOUS"))))))

;;; ---------------------------------------------------------------------------
;;; 4. Actions & Navigation
;;; ---------------------------------------------------------------------------

(defun %select-index (app idx)
  (let* ((items (if (eq (tube-active-tab app) :subs) (tube-channels app) (tube-videos app)))
         (n (length items)))
    (when (plusp n)
      (let ((clamped (max 0 (min (1- n) idx))))
        (setf (tube-selected-index app) clamped)
        ;; Update row selection highlight in-place (preserves double-click timing & scroll position)
        (let* ((box (w-list-box app))
               (children (and box (ui-children box))))
          (if (and children (>= (length children) n)
                   (loop for i below n always (typep (nth i children) 'tube-list-row)))
              (progn
                (loop for i below n do
                  (setf (row-selected-p (nth i children)) (= i clamped)))
                (ui-invalidate box))
              (%rebuild-list-pane app)))
        ;; Keep selected row visible in the scroll viewport
        (let* ((scroll (w-list-scroll app))
               (box (w-list-box app))
               (row (and box (nth clamped (ui-children box)))))
          (when (and scroll row (plusp (ui-h scroll)))
            (let* ((ry (ui-y row))
                   (rh (ui-h row))
                   (sy (ui-scroll-y scroll))
                   (vh (ui-h scroll)))
              (cond
                ((< ry sy) (ui-scroll-to scroll :y ry))
                ((> (+ ry rh) (+ sy vh)) (ui-scroll-to scroll :y (- (+ ry rh) vh)))))))
        (%sync-detail-header app)
        (%maybe-auto-fetch-detail-tab app)
        (%rebuild-detail-content app)))))

(defun %open-channel-feed (app channel-id)
  (setf (tube-active-tab app) :feed)
  (when (w-nav-bar app) (setf (ui-value (w-nav-bar app)) :feed))
  (%set-footer app (format nil "Loading channel ~A..." channel-id))
  (%submit-tube-job app :feed (lambda () (tube-fetch-feed :channel-id channel-id :limit 60))))

(defun %load-more-recommended (app)
  (let ((tok (tube-recommended-continuation app)))
    (when (and (plusp (length tok)) (tube-auto-fetch-p app))
      (%set-footer app "Loading more recommended videos...")
      (%submit-tube-job app :recommended-more
                        (lambda () (tube-fetch-recommended :limit 30 :continuation tok))))))

(defun %load-more-comments (app)
  (let ((v (tube-selected-video app))
        (tok (tube-comments-continuation app)))
    (when (and v (plusp (length tok)) (tube-auto-fetch-p app))
      (let ((vid (tube-video-id v)))
        (%set-footer app "Loading more comments...")
        (%submit-tube-job app (list :comments vid t)
                          (lambda () (tube-fetch-comments vid :limit 30 :continuation tok)))))))

(defun tube-select-tab (app tab)
  "Switch APP to primary navigation TAB (:RECOMMENDED, :FEED, :SEARCH, :QUEUE, :WATCH-LATER, :HISTORY, :SUBS)."
  (setf (tube-active-tab app) tab
        (tube-selected-index app) 0)
  (when (w-nav-bar app)
    (setf (ui-value (w-nav-bar app)) tab))
  (when (tube-auto-fetch-p app)
    (case tab
      (:recommended
       (%set-footer app "Loading personalized Home recommendations...")
       (%submit-tube-job app :recommended (lambda () (tube-fetch-recommended :limit 30))))
      (:feed
       (%set-footer app "Loading subscriptions feed...")
       (%submit-tube-job app :feed (lambda () (tube-fetch-feed :limit 60))))
      (:queue
       (%set-footer app "Loading queue...")
       (%submit-tube-job app :queue (lambda () (tube-fetch-queue))))
      (:watch-later
       (%set-footer app "Loading YouTube Watch Later (Premium cookies)...")
       (%submit-tube-job app :watch-later (lambda () (tube-fetch-playlist :playlist "WL" :limit 50))))
      (:history
       (%set-footer app "Loading watch history...")
       (%submit-tube-job app :history (lambda () (tube-fetch-history :limit 50))))
      (:subs
       (%set-footer app "Loading subscribed channels...")
       (%submit-tube-job app :subs (lambda () (tube-fetch-subscriptions))))
      (:search
       (%rebuild-list-pane app)
       (%sync-detail-header app)
       (%rebuild-detail-content app))))
  tab)

(defun tube-select-detail-tab (app dtab)
  "Switch APP's right detail pane to DTAB (:INFO, :CHAPTERS, :TRANSCRIPT, :RELATED, or :COMMENTS)."
  (setf (tube-detail-tab app) dtab)
  (when (w-detail-tabs app)
    (setf (ui-value (w-detail-tabs app)) dtab))
  (%maybe-auto-fetch-detail-tab app)
  (%rebuild-detail-content app)
  dtab)

(defun %submit-search-or-url (app)
  (let* ((inp (w-search-input app))
         (raw (string-trim '(#\Space #\Tab #\Return #\Newline) (or (and inp (ui-value inp)) ""))))
    (when (plusp (length raw))
      (if (eq (tube-active-tab app) :subs)
          (progn
            (%set-footer app (format nil "Subscribing to ~A..." raw))
            (%submit-tube-job app :subscribe (lambda () (tube-subscribe raw))))
          (progn
            (setf (tube-active-tab app) :search
                  (tube-selected-index app) 0)
            (when (w-nav-bar app) (setf (ui-value (w-nav-bar app)) :search))
            (%set-footer app (format nil "Searching: ~A..." raw))
            (%submit-tube-job app :search (lambda () (tube-search raw :limit 20))))))))

(defun %sync-current-progress-to-server (app &key watched-override)
  (let ((p (tube-player app)))
    (when (and (player-current-video-id p) (tube-auto-fetch-p app))
      (let ((vid (player-current-video-id p))
            (pos (player-position-sec p))
            (dur (player-duration-sec p)))
        (when (or watched-override (> pos 3.0f0))
          (%submit-tube-job
           app :watch-sync
           (lambda ()
             (if watched-override
                 (tube-update-watch-state vid :watched watched-override :position-sec pos :duration-sec dur)
                 (tube-update-watch-state vid :position-sec pos :duration-sec dur)))))))))

(defun %stop-player-cleanly (app)
  (%tube-detach-embedded-surface app)
  (setf (tube-video-fullscreen-p app) nil
        (tube-pending-focus-mpv-p app) nil)
  (player-stop (tube-player app))
  (%tube-sync-video-mode-buttons app)
  (%sync-transport-bar app :force t)
  (%rebuild-list-pane app))

(defun tube-play-selected (app &key start-sec)
  "Resolve and launch playback of APP's currently selected video in the active player backend."
  (when (eq (tube-active-tab app) :subs)
    (let ((ch (%tube-selected-channel app)))
      (when ch (%open-channel-feed app (tube-channel-id ch))))
    (return-from tube-play-selected nil))
  (let ((v (tube-selected-video app)))
    (unless v (return-from tube-play-selected nil))
    (let* ((vid (tube-video-id v))
           (resume (or start-sec (tube-video-position-sec v) 0.0f0))
           (st (tube-active-stream app)))
      (if (and st (equal (tube-stream-video-id st) vid))
          (progn
            (unless (and (typep (tube-player app) 'gxbr-mpv-backend)
                         (plusp (player-surface-id (tube-player app))))
              (%tube-detach-embedded-surface app))
            (setf (tube-video-fullscreen-p app) nil
                  (player-embedded-p (tube-player app)) (not (tube-video-popped-out-p app)))
            (let ((vp (%active-video-viewport app)))
              (when (and vp (> (ui-w vp) 32) (> (ui-h vp) 32))
                (ignore-errors (player-resize (tube-player app) (- (ui-w vp) 4) (- (ui-h vp) 4)))))
            (multiple-value-bind (ok err)
                (player-start-video (tube-player app) st
                                    :preset (tube-quality app)
                                    :start-sec resume
                                    :title (tube-video-title v))
              (when ok
                (%tube-sync-embedded-surface app :force t)
                (%sync-sub-style-ui app)
                (when (setting-value :generix-tube-sub-auto-p)
                  (%tube-request-subtitles app vid :show-p t)))
              (%sync-seek-chapters app)
              (%tube-sync-video-mode-buttons app)
              (%set-footer app (if ok (format nil "Playing: ~A" (tube-video-title v)) (or err "Playback failed")))
              (%sync-transport-bar app :force t)
              (%rebuild-list-pane app)
              ok))
          (progn
            (%set-footer app (format nil "Resolving stream for ~A..." (tube-video-title v)))
            (%submit-tube-job app (list :play vid resume (tube-video-title v))
                              (lambda () (tube-resolve-video vid)))
            t)))))

(defun tube-play-next (app)
  "Advance to the next video in APP's active list and start playback."
  (let* ((vids (tube-videos app))
         (n (length vids)))
    (when (plusp n)
      (let ((next-idx (min (1- n) (1+ (tube-selected-index app)))))
        (when (or (/= next-idx (tube-selected-index app)) (not (player-alive-p (tube-player app))))
          (%select-index app next-idx)
          (tube-play-selected app :start-sec 0.0f0))))))

(defun tube-play-prev (app)
  "Restart the current video if past 5 seconds, or play the previous video in APP's active list."
  (let ((p (tube-player app)))
    (cond
      ((and (player-alive-p p) (> (player-position-sec p) 5.0f0))
       (player-seek p 0.0 :relative-p nil)
       (%sync-transport-bar app :force t)
       t)
      ((plusp (length (tube-videos app)))
       (let ((prev-idx (max 0 (1- (tube-selected-index app)))))
         (%select-index app prev-idx)
         (tube-play-selected app :start-sec 0.0f0))))))

(defun %adjust-volume (app delta-pct)
  (let* ((p (tube-player app))
         (next (max 0.0f0 (min 100.0f0 (+ (player-volume p) (float delta-pct 1.0f0))))))
    (player-set-volume p next)
    (%sync-transport-bar app :force t)
    (%set-footer app (format nil "Volume: ~D%" (round next)))))

(defun %tube-resume-video-from-lispamp (video-id start-sec)
  "Open or focus Generix Tube and resume VIDEO-ID as video starting at START-SEC."
  (let* ((win (when (boundp 'session:*active-session*)
                (ignore-errors (session:open-session-tool 'generix-tube))))
         (app (and win (win:native-window-app win))))
    (when (and app (typep app 'generix-tube-app))
      (let ((existing (position video-id (tube-videos app) :key #'tube-video-id :test #'equal)))
        (if existing
            (progn
              (%select-index app existing)
              (tube-play-selected app :start-sec start-sec))
            (progn
              (%set-footer app (format nil "Resolving video ~A @ ~A..."
                                       video-id (tube-format-duration start-sec)))
              (%submit-tube-job app (list :play video-id start-sec nil)
                                (lambda () (tube-resolve-video video-id)))))))))

(defun %seek-or-start-at (app sec)
  (let ((v (tube-selected-video app))
        (p (tube-player app)))
    (cond
      ((and (player-alive-p p) v (equal (player-current-video-id p) (tube-video-id v)))
       (player-seek p sec :relative-p nil)
       (%sync-transport-bar app :force t))
      (v
       (tube-play-selected app :start-sec sec)))))

(defun tube-handoff-selected-to-lispamp (app &key mock-p)
  "Hand the active or selected video's Opus/AAC audio stream directly to LispAmp at the exact current timestamp."
  (let* ((p (tube-player app))
         (v (tube-selected-video app))
         (vid (or (and (player-alive-p p) (player-current-video-id p))
                  (and v (tube-video-id v))))
         (start-sec (cond
                      ((and (player-alive-p p) (equal vid (player-current-video-id p)))
                       (player-position-sec p))
                      (v (tube-video-position-sec v))
                      (t 0.0f0)))
         (st (tube-active-stream app)))
    (unless vid
      (%set-footer app "No video selected for LispAmp handoff.")
      (return-from tube-handoff-selected-to-lispamp nil))
    (when (player-alive-p p)
      (%sync-current-progress-to-server app)
      (%stop-player-cleanly app))
    (if (and st (equal (tube-stream-video-id st) vid))
        (multiple-value-bind (backend err)
            (tube-handoff-to-lispamp st :start-sec start-sec
                                        :art-path (tube-thumb-local-path app)
                                        :mock-p mock-p)
          (%set-footer app (if backend
                               (format nil "Handed audio to LispAmp @ ~A: ~A"
                                       (tube-format-duration start-sec) (tube-stream-title st))
                               (or err "LispAmp handoff failed")))
          backend)
        (progn
          (%set-footer app (format nil "Resolving audio stream for LispAmp handoff (~A)..." vid))
          (%submit-tube-job app (list :handoff vid start-sec mock-p)
                            (lambda () (tube-resolve-video vid)))
          t))))

(defun %toggle-queue-selected (app)
  (let ((v (tube-selected-video app)))
    (when v
      (let ((vid (tube-video-id v))
            (in-q (tube-video-in-queue-p v)))
        (setf (tube-video-in-queue-p v) (not in-q))
        (%rebuild-list-pane app)
        (%set-footer app (if in-q "Removed from queue." "Added to queue."))
        (when (tube-auto-fetch-p app)
          (%submit-tube-job app :queue-mut
                            (lambda ()
                              (if in-q (tube-queue-remove vid) (tube-queue-add vid)))))))))

(defun %toggle-watched-selected (app)
  (let ((v (tube-selected-video app)))
    (when v
      (let ((vid (tube-video-id v))
            (next (not (tube-video-watched-p v))))
        (setf (tube-video-watched-p v) next)
        (%rebuild-list-pane app)
        (%set-footer app (if next "Marked watched." "Marked unwatched."))
        (when (tube-auto-fetch-p app)
          (%submit-tube-job app :watch-sync
                            (lambda () (tube-update-watch-state vid :watched next))))))))

(defun tube-clip-selected-to-shelf (app)
  "Pin the selected video (including live timestamp if playing) onto Generix's Object Shelf."
  (let ((v (tube-selected-video app)))
    (when (and v session:*active-session*)
      (let* ((p (tube-player app))
             (pos (if (and (player-alive-p p) (equal (player-current-video-id p) (tube-video-id v)))
                      (truncate (player-position-sec p))
                      (truncate (tube-video-position-sec v))))
             (url (if (> pos 5)
                      (format nil "~A&t=~Ds" (tube-video-url v) pos)
                      (tube-video-url v))))
        (ignore-errors
          (shelf:pin-item
           session:*active-session*
           (shelf:value-item :url
                             (format nil "YT: ~A" (tube-video-title v))
                             url url
                             :detail (format nil "~A (~A)" (tube-video-channel-title v)
                                             (tube-format-duration (tube-video-duration-sec v))))))
        (%set-footer app (format nil "Pinned to Object Shelf: ~A" url))
        url))))

;;; ---------------------------------------------------------------------------
;;; 5. Async Reply Drain & 0-B Session Poller
;;; ---------------------------------------------------------------------------

(defun %handle-async-reply (app msg)
  (setf (tube-pending-jobs app) (max 0 (1- (tube-pending-jobs app))))
  (destructuring-bind (tag kind &rest values) msg
    (when (eq kind :err)
      (%set-footer app (format nil "Error: ~A" (first values)))
      (return-from %handle-async-reply nil))
    (cond
      ((eq tag :status)
       (destructuring-bind (plist err) values
         (if err
             (%set-footer app (format nil "Daemon status error: ~A" err))
             (progn
               (setf (tube-status-plist app) plist)
               (%sync-header-status app)))))
      ((eq tag :recommended)
       (destructuring-bind (vids cont err) values
         (if err
             (%set-footer app (format nil "Recommended error: ~A" err))
             (progn
               (setf (tube-videos app) vids
                     (tube-recommended-continuation app) (or cont "")
                     (tube-selected-index app) 0)
               (%set-footer app (format nil "Loaded ~D Home recommendations." (length vids)))
               (%rebuild-list-pane app)
               (%sync-detail-header app)
               (%maybe-auto-fetch-detail-tab app)
               (%rebuild-detail-content app)))))
      ((eq tag :recommended-more)
       (destructuring-bind (vids cont err) values
         (if err
             (%set-footer app (format nil "Load more error: ~A" err))
             (let* ((existing (tube-videos app))
                    (seen (make-hash-table :test 'equal)))
               (dolist (v existing) (setf (gethash (tube-video-id v) seen) t))
               (let ((added (loop for v in vids
                                  unless (gethash (tube-video-id v) seen)
                                    collect v)))
                 (setf (tube-videos app) (append existing added)
                       (tube-recommended-continuation app) (or cont ""))
                 (%set-footer app (format nil "Loaded +~D more recommendations (~D total)."
                                          (length added) (length (tube-videos app))))
                 (%rebuild-list-pane app))))))
      ((member tag '(:feed :queue :watch-later :history :search))
       (let ((vids (first values))
             (err (if (member tag '(:search :watch-later)) (third values) (second values))))
         (if err
             (%set-footer app (format nil "Fetch error: ~A" err))
             (progn
               (setf (tube-videos app) vids
                     (tube-recommended-continuation app) ""
                     (tube-selected-index app) 0)
               (when (eq tag :feed) (setf *tube-cached-feed* vids))
               (when (eq tag :queue) (setf *tube-cached-queue* vids))
               (%set-footer app (format nil "Loaded ~D videos (~A)." (length vids) tag))
               (%rebuild-list-pane app)
               (%sync-detail-header app)
               (%maybe-auto-fetch-detail-tab app)
               (%rebuild-detail-content app)))))
      ((eq tag :subs)
       (destructuring-bind (chs err) values
         (if err
             (%set-footer app (format nil "Subscriptions error: ~A" err))
             (progn
               (setf (tube-channels app) chs
                     (tube-selected-index app) 0)
               (%set-footer app (format nil "~D subscribed channels." (length chs)))
               (%rebuild-list-pane app)
               (%sync-detail-header app)
               (%rebuild-detail-content app)))))
      ((eq tag :subscribe)
       (destructuring-bind (ch err) values
         (if err
             (%set-footer app (format nil "Subscribe error: ~A" err))
             (progn
               (%set-footer app (format nil "Subscribed to ~A." (if ch (tube-channel-title ch) "channel")))
               (tube-select-tab app :subs)))))
      ((eq tag :sync-subs)
       (destructuring-bind (n err) values
         (if err
             (%set-footer app (format nil "Sync subs error: ~A" err))
             (progn
               (%set-footer app (format nil "Synced ~D YouTube subscriptions into RSS." n))
               (%submit-tube-job app :status (lambda () (tube-fetch-status)))
               (tube-select-tab app :feed)))))
      ((eq tag :refresh-feed)
       (destructuring-bind (n err) values
         (if err
             (%set-footer app (format nil "Refresh error: ~A" err))
             (progn
               (%set-footer app (format nil "RSS refreshed (+~D videos)." n))
               (tube-select-tab app :feed)))))
      ((eq tag :update-ytdlp)
       (destructuring-bind (ver updated-p err) values
         (if err
             (%set-footer app (format nil "yt-dlp update error: ~A" err))
             (progn
               (%set-footer app (format nil "yt-dlp ~A (~:[up to date~;updated!~])." ver updated-p))
               (%submit-tube-job app :status (lambda () (tube-fetch-status)))))))
      ((and (consp tag) (eq (first tag) :thumb))
       (destructuring-bind (img local-path err) values
         (declare (ignore err))
         (when (equal (second tag) (tube-thumb-video-id app))
           (setf (tube-thumb-local-path app) local-path)
           (dolist (vp (list (w-thumb app) (w-theater-thumb app)))
             (when vp
               (setf (thumb-view-image vp) img
                     (thumb-view-caption vp) (if img "" "NO THUMBNAIL"))
               (ui-invalidate vp :layout nil))))))
      ((and (consp tag) (eq (first tag) :resolve-only))
       (destructuring-bind (st err) values
         (if err
             (%set-footer app (format nil "Resolve error: ~A" err))
             (progn
               (setf (tube-active-stream app) st)
               (%set-footer app (format nil "Resolved ~A (~D chapters)." (tube-stream-title st) (length (tube-stream-chapters st))))
               (%rebuild-detail-content app)))))
      ((and (consp tag) (eq (first tag) :play))
       (destructuring-bind (_ vid resume title) tag
         (declare (ignore _ vid))
         (destructuring-bind (st err) values
           (if err
               (%set-footer app (format nil "Resolve error: ~A" err))
               (progn
                 (setf (tube-active-stream app) st)
                 (unless (and (typep (tube-player app) 'gxbr-mpv-backend)
                              (plusp (player-surface-id (tube-player app))))
                   (%tube-detach-embedded-surface app))
                 (setf (tube-video-fullscreen-p app) nil
                       (player-embedded-p (tube-player app)) (not (tube-video-popped-out-p app)))
                 (let ((vp (%active-video-viewport app)))
                   (when (and vp (> (ui-w vp) 32) (> (ui-h vp) 32))
                     (ignore-errors (player-resize (tube-player app) (- (ui-w vp) 4) (- (ui-h vp) 4)))))
                 (multiple-value-bind (ok perr)
                     (player-start-video (tube-player app) st
                                         :preset (tube-quality app)
                                         :start-sec resume
                                         :title (or title (tube-stream-title st)))
                   (when ok
                     (%tube-sync-embedded-surface app :force t)
                     (%sync-sub-style-ui app)
                     (when (setting-value :generix-tube-sub-auto-p)
                       (%tube-request-subtitles app (tube-stream-video-id st) :show-p t)))
                   (%sync-seek-chapters app)
                   (%tube-sync-video-mode-buttons app)
                   (%set-footer app (if ok (format nil "Playing: ~A" (tube-stream-title st)) (or perr "Playback failed")))
                   (%sync-transport-bar app :force t)
                   (%rebuild-list-pane app)
                   (%rebuild-detail-content app)))))))
      ((and (consp tag) (eq (first tag) :handoff))
       (destructuring-bind (_ vid start-sec mock-p) tag
         (declare (ignore _ vid))
         (destructuring-bind (st err) values
           (if err
               (%set-footer app (format nil "Handoff resolve error: ~A" err))
               (progn
                 (setf (tube-active-stream app) st)
                 (multiple-value-bind (backend herr)
                     (tube-handoff-to-lispamp st :start-sec start-sec
                                                 :art-path (tube-thumb-local-path app)
                                                 :mock-p mock-p)
                   (%set-footer app (if backend
                                        (format nil "Handed audio to LispAmp @ ~A: ~A"
                                                (tube-format-duration start-sec) (tube-stream-title st))
                                        (or herr "LispAmp handoff failed")))))))))
      ((and (consp tag) (eq (first tag) :subtitles))
       (destructuring-bind (_ vid show-p lang) tag
         (declare (ignore _))
         (when (equal vid (tube-sub-loading-vid app))
           (setf (tube-sub-loading-vid app) nil))
         (destructuring-bind (vtt-path err) values
           (cond
             (err
              (%set-footer app (format nil "Captions unavailable (~A): ~A" lang err)))
             ((and vtt-path (equal vid (player-current-video-id (tube-player app))))
              (tube-apply-subtitle-style app)
              (player-load-subtitle (tube-player app) vtt-path :show-p show-p)
              (%sync-sub-style-ui app)
              (%set-footer app (format nil "Captions ON (~A)." lang)))))))
      ((and (consp tag) (eq (first tag) :transcript))
       (destructuring-bind (cues lang err) values
         (if err
             (%set-footer app (format nil "Transcript unavailable: ~A" err))
             (progn
               (setf (tube-transcript-video-id app) (second tag)
                     (tube-transcript-cues app) cues)
               (%set-footer app (format nil "Loaded ~D transcript cues (~A)." (length cues) lang))
               (%rebuild-detail-content app)))))
      ((and (consp tag) (eq (first tag) :related))
       (destructuring-bind (vids err) values
         (if err
             (%set-footer app (format nil "Related videos error: ~A" err))
             (when (equal (second tag) (tube-related-video-id app))
               (setf (tube-related-videos app) vids)
               (%set-footer app (format nil "Loaded ~D related videos." (length vids)))
               (%rebuild-detail-content app)))))
      ((and (consp tag) (eq (first tag) :comments))
       (destructuring-bind (_ vid append-p) tag
         (declare (ignore _))
         (destructuring-bind (cmts cont err) values
           (if err
               (%set-footer app (format nil "Comments error: ~A" err))
               (when (equal vid (tube-comments-video-id app))
                 (setf (tube-comments app) (if append-p (append (tube-comments app) cmts) cmts)
                       (tube-comments-continuation app) (or cont ""))
                 (%set-footer app (format nil "Loaded ~D comments." (length (tube-comments app))))
                 (%rebuild-detail-content app)))))))))

(defun %poll-one-tube-app (app)
  ;; Fast path: 0 bytes allocated when no async jobs are pending and no player is alive.
  (when (plusp (tube-pending-jobs app))
    (dolist (msg (async:channel-drain (tube-async-channel app)))
      (%handle-async-reply app msg)))
  (let ((p (tube-player app)))
    (when (player-alive-p p)
      (when (tube-pending-focus-mpv-p app)
        (setf (tube-pending-focus-mpv-p app) nil)
        (%tube-focus-mpv-surface app))
      ;; If the user exited fullscreen via WM shortcut (Super+f), re-dock automatically when embedded
      (when (tube-video-fullscreen-p app)
        (let* ((s (and (boundp 'session:*active-session*) session:*active-session*))
               (eng (and s (session:session-engine s)))
               (sid (player-surface-id p)))
          (when (and eng (plusp sid) (/= (wm:engine-fullscreen-surface-id eng) sid))
            (setf (tube-video-fullscreen-p app) nil
                  (player-fullscreen-p p) nil)
            (when (not (tube-video-popped-out-p app))
              (wm:engine-set-surface-hidden eng sid t :reconfigure t)
              (%tube-sync-embedded-surface app :force t))
            (%tube-sync-video-mode-buttons app))))
      (%tube-sync-embedded-surface app)
      (let ((now (get-internal-real-time)))
        (when (>= now (tube-next-poll-tick app))
          (setf (tube-next-poll-tick app)
                (+ now (if (typep p 'gxbr-mpv-backend)
                           (max 1 (truncate internal-time-units-per-second 6))
                           internal-time-units-per-second)))
          (let ((still-alive (player-poll-state p)))
            (unless still-alive
              (%tube-detach-embedded-surface app)
              (setf (tube-video-fullscreen-p app) nil)
              (%tube-sync-video-mode-buttons app))
            (%sync-transport-bar app)
            (when (or (not still-alive)
                      (>= (- now (tube-last-sync-tick app)) (* 15 internal-time-units-per-second)))
              (setf (tube-last-sync-tick app) now)
              (%sync-current-progress-to-server app))))))))

(defun %poll-tube-session (session)
  (declare (ignore session))
  (dolist (app *tube-apps*)
    (unless (tube-closed-p app)
      (%poll-one-tube-app app)))
  nil)

;;; ---------------------------------------------------------------------------
;;; 6. Widget Tree Construction & Keyboard Handling
;;; ---------------------------------------------------------------------------

(defun %build-tube-ui (app)
  (let* ((led (make-instance 'ui-status-led :state :muted))
         (status-badge (make-instance 'ui-badge :text "CONNECTING..." :surface :sunken-well))
         (premium-badge (make-instance 'ui-badge :text "ANONYMOUS" :surface :sunken-well :color-role :accent))
         (quality-btn (make-instance 'ui-cycle-button
                                     :prefix "Q: "
                                     :options '((:best . "BEST") (:1080p . "1080P") (:720p . "720P") (:480p . "480P"))
                                     :value (tube-quality app)
                                     :hint "Cycle preferred stream resolution"
                                     :on-change (lambda (node val)
                                                  (declare (ignore node))
                                                  (setf (tube-quality app) val)
                                                  (%set-footer app (format nil "Quality preset: ~A" val)))))
         (header (ui-toolbar :gap 6 :padding 4
                             (ui-lbl "GENERIX TUBE" :font :ui-bold)
                             led
                             status-badge
                             premium-badge
                             quality-btn
                             (ui-btn "Sync Subs"
                                     (lambda ()
                                       (%set-footer app "Syncing YouTube subscriptions via Premium cookies...")
                                       (%submit-tube-job app :sync-subs (lambda () (tube-sync-youtube-subscriptions :poll t))))
                                     :hint "Pull your YouTube subscriptions into local RSS")
                             (ui-btn "Refresh"
                                     (lambda ()
                                       (%set-footer app "Refreshing Atom RSS feeds...")
                                       (%submit-tube-job app :refresh-feed (lambda () (tube-refresh-feed))))
                                     :hint "Poll subscribed channels' RSS feeds now")
                             (ui-btn "Update yt-dlp"
                                     (lambda ()
                                       (%set-footer app "Checking yt-dlp updates on companion daemon...")
                                       (%submit-tube-job app :update-ytdlp (lambda () (tube-trigger-ytdlp-update))))
                                     :hint "Upgrade yt-dlp in the persistent companion venv")))
         (nav-bar (make-instance 'ui-segmented-bar
                                 :options '((:recommended . "1:Home")
                                            (:feed . "2:Feed")
                                            (:search . "3:Find")
                                            (:queue . "4:Queue")
                                            (:watch-later . "5:Later")
                                            (:history . "6:Hist")
                                            (:subs . "7:Subs"))
                                 :value (tube-active-tab app)
                                 :on-change (lambda (node val)
                                              (declare (ignore node))
                                              (tube-select-tab app val))))
         (search-input (make-instance 'ui-text-input :value "" :min-w 160 :weight 1))
         (nav-row (ui-toolbar :gap 6 :padding 4
                              nav-bar
                              search-input
                              (ui-btn "Go" (lambda () (%submit-search-or-url app))
                                      :hint "Search YouTube, open pasted URL, or subscribe in Subs tab")))
         (list-box (ui-col :gap 0 :padding 2 :well-p t))
         (list-scroll (make-instance 'ui-scroll-view :well-p t :children (list list-box) :weight 1))
         (thumb (make-instance 'tube-thumb-view
                               :on-click (lambda ()
                                           (if (player-alive-p (tube-player app))
                                               (progn
                                                 (player-play-pause (tube-player app))
                                                 (%sync-transport-bar app :force t))
                                               (tube-play-selected app)))
                               :on-double-click (lambda () (tube-toggle-fullscreen app))
                               :on-layout (lambda ()
                                            (when (player-alive-p (tube-player app))
                                              (%tube-sync-embedded-surface app)))))
         (theater-thumb (make-instance 'tube-thumb-view
                                       :fill-p t :weight 1 :visible-p nil
                                       :caption "THEATER MODE | Press Enter to Play or T/Esc to exit"
                                       :on-click (lambda ()
                                                   (if (player-alive-p (tube-player app))
                                                       (progn
                                                         (player-play-pause (tube-player app))
                                                         (%sync-transport-bar app :force t))
                                                       (tube-play-selected app)))
                                       :on-double-click (lambda () (tube-toggle-fullscreen app))
                                       :on-layout (lambda ()
                                                    (when (player-alive-p (tube-player app))
                                                      (%tube-sync-embedded-surface app)))))
         (detail-title (ui-lbl "Generix Tube" :font :ui-bold))
         (detail-meta (ui-lbl (format nil "Companion: ~A" (tube-service-url)) :color-role :muted :font :mono-small))
         (theater-btn (ui-btn "Theater" (lambda () (tube-toggle-theater app))
                              :hint "Maximize video inside Generix Tube with bottom controls (T)"))
         (popout-btn (ui-btn "Pop Out" (lambda () (tube-toggle-popout app))
                             :hint "Pop video out to dedicated window or dock back in (p)"))
         (full-btn (ui-btn "Full" (lambda () (tube-toggle-fullscreen app))
                           :hint "Toggle fullscreen video playback (f)"))
         (action-row (ui-toolbar :gap 4 :padding 2
                                 (ui-btn "Play" (lambda () (tube-play-selected app)) :primary t
                                         :hint "Play video embedded in Generix Tube (Enter)")
                                 theater-btn
                                 popout-btn
                                 full-btn
                                 (ui-btn "LispAmp" (lambda () (tube-handoff-selected-to-lispamp app))
                                         :hint "Play Opus audio in LispAmp from current timestamp (a)")
                                 (ui-btn "+Q" (lambda () (%toggle-queue-selected app))
                                         :hint "Toggle video in persistent queue (q)")
                                 (ui-btn "Done" (lambda () (%toggle-watched-selected app))
                                         :hint "Toggle watched state (w)")
                                 (ui-btn "Shelf" (lambda () (tube-clip-selected-to-shelf app))
                                         :hint "Pin video URL and timestamp to Object Shelf (s)")))
         (detail-tabs (make-instance 'ui-segmented-bar
                                     :options '((:info . "Info")
                                                (:chapters . "Chap")
                                                (:transcript . "Text")
                                                (:related . "Next")
                                                (:comments . "Cmts"))
                                     :value (tube-detail-tab app)
                                     :on-change (lambda (node val)
                                                  (declare (ignore node))
                                                  (tube-select-detail-tab app val))))
         (detail-box (ui-col :gap 4 :padding 6 :well-p t))
         (detail-scroll (make-instance 'ui-scroll-view :well-p t :children (list detail-box) :weight 1))
         (right-pane (ui-col :gap 4 :padding 4 :weight 1
                             thumb detail-title detail-meta action-row detail-tabs detail-scroll))
         (split (make-instance 'ui-split-pane
                               :orientation :horizontal
                               :ratio 0.50
                               :preserve-ratio-p t
                               :weight 1
                               :children (list list-scroll right-pane)))
         ;; Bottom video controls dock (always visible in both Normal and Theater modes)
         (elapsed-lbl (ui-lbl "--:--" :font :mono-small :color-role :accent))
         (duration-lbl (ui-lbl "--:--" :font :mono-small :color-role :muted))
         (seek-bar (make-instance 'tube-seek-bar
                                  :on-seek (lambda (sec)
                                             (when (player-alive-p (tube-player app))
                                               (player-seek (tube-player app) sec :relative-p nil)
                                               (%sync-transport-bar app :force t)))))
         (transport-title (ui-lbl "IDLE | Enter:Play embedded, T:Theater, p:Pop Out, f:Full, a:LispAmp"
                                  :font :mono-small :color-role :muted))
         (seek-strip (ui-status-bar elapsed-lbl seek-bar duration-lbl transport-title))
         (play-btn (ui-btn "Play"
                           (lambda ()
                             (if (player-alive-p (tube-player app))
                                 (progn (player-play-pause (tube-player app)) (%sync-transport-bar app :force t))
                                 (tube-play-selected app)))
                           :hint "Play / Pause (Space)"))
         (speed-btn (make-instance 'ui-cycle-button
                                   :options '((1.0f0 . "1.0x") (1.25f0 . "1.25x") (1.5f0 . "1.5x") (2.0f0 . "2.0x"))
                                   :value 1.0f0
                                   :hint "Cycle playback speed"
                                   :on-change (lambda (node val)
                                                (declare (ignore node))
                                                (player-set-speed (tube-player app) val)
                                                (%sync-transport-bar app :force t))))
         (mute-btn (ui-btn "Mute"
                           (lambda ()
                             (player-toggle-mute (tube-player app))
                             (%sync-transport-bar app :force t))
                           :hint "Mute / Unmute audio (v)"))
         (vol-bar (make-instance 'tube-volume-bar
                                 :on-volume (lambda (pct)
                                              (player-set-volume (tube-player app) pct)
                                              (%sync-transport-bar app :force t))))
         (vol-lbl (ui-lbl "100%" :font :mono-small :color-role :accent))
         (bar-theater-btn (ui-btn "Theater" (lambda () (tube-toggle-theater app))
                                  :hint "Toggle Theater mode (T)"))
         (bar-popout-btn (ui-btn "Pop Out" (lambda () (tube-toggle-popout app))
                                 :hint "Pop video out or dock back in (p)"))
         (bar-full-btn (ui-btn "Full" (lambda () (tube-toggle-fullscreen app))
                               :hint "Toggle fullscreen video (f)"))
         (transport-time (ui-lbl "1.00x" :font :mono-small :color-role :muted :visible-p nil))
         (cc-btn (ui-btn "CC" (lambda () (tube-toggle-captions app))
                         :hint "Toggle captions (Shift+C; fetches clean WebVTT on demand)"))
         (cc-style-btn (ui-btn "CC+" (lambda () (tube-toggle-sub-style-bar app))
                               :hint "Configure caption size, color, background & position (Shift+S)"))
         (sub-size-lbl (ui-lbl (format nil "~Dpt" (truncate (or (setting-value :generix-tube-sub-size) 44)))
                               :font :mono-small :color-role :accent))
         (sub-color-btn (ui-btn "Color: White" (lambda () (%tube-cycle-sub-color app))
                                :hint "Cycle caption text color"))
         (sub-bg-btn (ui-btn "Bg: Box 70%" (lambda () (%tube-cycle-sub-bg app))
                             :hint "Cycle caption background box / outline style"))
         (sub-pos-btn (ui-btn "Pos: Bottom" (lambda () (%tube-cycle-sub-pos app))
                              :hint "Cycle caption vertical position"))
         (sub-auto-btn (ui-btn "Auto: OFF" (lambda () (%tube-toggle-sub-auto app))
                               :hint "Auto-enable captions whenever a new video starts"))
         (sub-style-bar (ui-row :gap 4 :padding 2 :visible-p nil
                                (ui-lbl "CAPTIONS:" :font :mono-small :color-role :muted)
                                (ui-btn "A-" (lambda () (%tube-adjust-sub-size app -4))
                                        :hint "Decrease caption font size")
                                sub-size-lbl
                                (ui-btn "A+" (lambda () (%tube-adjust-sub-size app 4))
                                        :hint "Increase caption font size")
                                sub-color-btn
                                sub-bg-btn
                                sub-pos-btn
                                sub-auto-btn
                                (ui-btn "Hide" (lambda () (tube-toggle-sub-style-bar app))
                                        :hint "Hide caption style bar")))
         (transport-strip (ui-status-bar
                           (ui-btn "Prev" (lambda () (tube-play-prev app)) :hint "Restart / Previous video (<)")
                           (ui-btn "-10s" (lambda ()
                                            (player-seek (tube-player app) -10.0 :relative-p t)
                                            (%sync-transport-bar app :force t))
                                   :hint "Rewind 10 seconds (Left / [)")
                           play-btn
                           (ui-btn "+10s" (lambda ()
                                            (player-seek (tube-player app) 10.0 :relative-p t)
                                            (%sync-transport-bar app :force t))
                                   :hint "Skip forward 10 seconds (Right / ])")
                           (ui-btn "Next" (lambda () (tube-play-next app)) :hint "Next video (>)")
                           (ui-btn "Stop"
                                   (lambda ()
                                     (%sync-current-progress-to-server app)
                                     (%stop-player-cleanly app))
                                   :hint "Stop playback (x)")
                           speed-btn
                           cc-btn
                           cc-style-btn
                           mute-btn
                           (ui-btn "-" (lambda () (%adjust-volume app -10.0f0)) :hint "Volume -10% (-)")
                           vol-bar
                           (ui-btn "+" (lambda () (%adjust-volume app 10.0f0)) :hint "Volume +10% (+)")
                           vol-lbl
                           bar-theater-btn
                           bar-popout-btn
                           bar-full-btn
                           (ui-btn "LispAmp" (lambda () (tube-handoff-selected-to-lispamp app))
                                   :hint "Send audio to LispAmp (a)")))
         (footer-msg (ui-lbl "Ready" :font :mono-small :color-role :muted :weight 1))
         (footer-bar (ui-status-bar
                      footer-msg
                      (ui-lbl "Spc:Play Left/Right:+-10s -/+:Vol v:Mute T:Theater p:Pop f:Full C:CC S:SubStyle a:Amp"
                              :font :mono-small :color-role :muted)))
         (root-col (ui-col :gap 2 :padding 2 :weight 1
                           header nav-row split theater-thumb sub-style-bar seek-strip transport-strip footer-bar)))
    (setf (w-header app) header
          (w-nav-row app) nav-row
          (w-split app) split
          (w-theater-thumb app) theater-thumb
          (w-led app) led
          (w-status-badge app) status-badge
          (w-premium-badge app) premium-badge
          (w-quality-btn app) quality-btn
          (w-nav-bar app) nav-bar
          (w-search-input app) search-input
          (w-list-box app) list-box
          (w-list-scroll app) list-scroll
          (w-thumb app) thumb
          (w-detail-title app) detail-title
          (w-detail-meta app) detail-meta
          (w-theater-btn app) theater-btn
          (w-popout-btn app) popout-btn
          (w-full-btn app) full-btn
          (w-bar-theater-btn app) bar-theater-btn
          (w-bar-popout-btn app) bar-popout-btn
          (w-bar-full-btn app) bar-full-btn
          (w-detail-tabs app) detail-tabs
          (w-detail-box app) detail-box
          (w-detail-scroll app) detail-scroll
          (w-seek-bar app) seek-bar
          (w-elapsed-lbl app) elapsed-lbl
          (w-duration-lbl app) duration-lbl
          (w-vol-bar app) vol-bar
          (w-vol-lbl app) vol-lbl
          (w-mute-btn app) mute-btn
          (w-transport-title app) transport-title
          (w-transport-time app) transport-time
          (w-play-btn app) play-btn
          (w-speed-btn app) speed-btn
          (w-cc-btn app) cc-btn
          (w-cc-style-btn app) cc-style-btn
          (w-sub-style-bar app) sub-style-bar
          (w-sub-size-lbl app) sub-size-lbl
          (w-sub-color-btn app) sub-color-btn
          (w-sub-bg-btn app) sub-bg-btn
          (w-sub-pos-btn app) sub-pos-btn
          (w-sub-auto-btn app) sub-auto-btn
          (w-footer-msg app) footer-msg)
    (%sync-sub-style-ui app)
    root-col))

(defmethod initialize-instance :after ((app generix-tube-app) &key)
  (ui-attach (ui-app-root app) (%build-tube-ui app))
  (pushnew app *tube-apps* :test #'eq)
  (%rebuild-list-pane app)
  (%sync-detail-header app)
  (%rebuild-detail-content app)
  (%sync-transport-bar app :force t)
  (when (tube-auto-fetch-p app)
    (%submit-tube-job app :status (lambda () (tube-fetch-status)))
    (tube-select-tab app (tube-active-tab app))))

(defmethod win:app-window-closing ((app generix-tube-app) window)
  (let ((entry (and window (win:window-entry window))))
    (when entry
      (wm:surface-entry-detach-foreign-surface entry)))
  (setf (tube-closed-p app) t
        *tube-apps* (remove app *tube-apps* :test #'eq))
  (when (player-alive-p (tube-player app))
    (%sync-current-progress-to-server app))
  (ignore-errors (player-shutdown (tube-player app)))
  (call-next-method))

(defmethod win:app-handle-key ((app generix-tube-app) window engine kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root)))
    (when (= state 1)
      ;; When typing in the search/URL input
      (when (eq focused (w-search-input app))
        (cond
          ((= ks #xff0d) (%submit-search-or-url app) (ui-focus root nil) (return-from win:app-handle-key t))
          ((= ks #xff1b) (ui-focus root nil) (return-from win:app-handle-key t))
          (t (return-from win:app-handle-key (call-next-method)))))
      ;; Navigation & transport hotkeys when no text input is focused
      (unless (logtest mods #x4c) ; ignore Ctrl/Alt/Super chords
        (case ks
          (#xff1b (when (tube-theater-mode-p app)                                                              ; Esc exits Theater
                    (tube-toggle-theater app)
                    (return-from win:app-handle-key t)))
          ((#x6a #xff54) (%select-index app (1+ (tube-selected-index app))) (return-from win:app-handle-key t)) ; j / Down
          ((#x6b #xff52) (%select-index app (1- (tube-selected-index app))) (return-from win:app-handle-key t)) ; k / Up
          (#xff0d (tube-play-selected app) (return-from win:app-handle-key t))                                  ; Enter
          (#x54 (tube-toggle-theater app) (return-from win:app-handle-key t))                                   ; T (Theater)
          (#x70 (tube-toggle-popout app) (return-from win:app-handle-key t))                                    ; p
          (#x66 (tube-toggle-fullscreen app) (return-from win:app-handle-key t))                                ; f
          (#x61 (tube-handoff-selected-to-lispamp app) (return-from win:app-handle-key t))                      ; a
          (#x76 (player-toggle-mute (tube-player app))                                                          ; v (Mute)
                (%sync-transport-bar app :force t)
                (return-from win:app-handle-key t))
          ((#x2d #x5f) (%adjust-volume app -10.0f0) (return-from win:app-handle-key t))                         ; - / _
          ((#x3d #x2b) (%adjust-volume app 10.0f0) (return-from win:app-handle-key t))                          ; = / +
          (#x43 (tube-toggle-captions app) (return-from win:app-handle-key t))                                  ; C (Captions)
          (#x53 (tube-toggle-sub-style-bar app) (return-from win:app-handle-key t))                             ; S (Caption Style)
          (#x3c (tube-play-prev app) (return-from win:app-handle-key t))                                        ; <
          (#x3e (tube-play-next app) (return-from win:app-handle-key t))                                        ; >
          (#x71 (%toggle-queue-selected app) (return-from win:app-handle-key t))                                ; q
          (#x77 (%toggle-watched-selected app) (return-from win:app-handle-key t))                              ; w
          (#x73 (tube-clip-selected-to-shelf app) (return-from win:app-handle-key t))                           ; s
          (#x69 (tube-select-detail-tab app :info) (return-from win:app-handle-key t))                          ; i
          (#x63 (tube-select-detail-tab app :chapters) (return-from win:app-handle-key t))                      ; c
          (#x74 (tube-select-detail-tab app :transcript) (return-from win:app-handle-key t))                    ; t
          (#x6e (tube-select-detail-tab app :related) (return-from win:app-handle-key t))                       ; n
          (#x6d (tube-select-detail-tab app :comments) (return-from win:app-handle-key t))                      ; m
          (#x2f (ui-focus root (w-search-input app)) (return-from win:app-handle-key t))                         ; /
          (#x31 (tube-select-tab app :recommended) (return-from win:app-handle-key t))                          ; 1
          (#x32 (tube-select-tab app :feed) (return-from win:app-handle-key t))                                 ; 2
          (#x33 (tube-select-tab app :search) (return-from win:app-handle-key t))                               ; 3
          (#x34 (tube-select-tab app :queue) (return-from win:app-handle-key t))                                ; 4
          (#x35 (tube-select-tab app :watch-later) (return-from win:app-handle-key t))                          ; 5
          (#x36 (tube-select-tab app :history) (return-from win:app-handle-key t))                              ; 6
          (#x37 (tube-select-tab app :subs) (return-from win:app-handle-key t))                                 ; 7
          (#x20 (when (player-alive-p (tube-player app))                                                        ; Space
                  (player-play-pause (tube-player app))
                  (%sync-transport-bar app :force t)
                  (return-from win:app-handle-key t)))
          ((#x5b #xff51) (when (player-alive-p (tube-player app))                                               ; [ / Left
                           (player-seek (tube-player app) (if (logtest mods 1) -30.0 -10.0) :relative-p t)
                           (%sync-transport-bar app :force t)
                           (return-from win:app-handle-key t)))
          ((#x5d #xff53) (when (player-alive-p (tube-player app))                                               ; ] / Right
                           (player-seek (tube-player app) (if (logtest mods 1) 30.0 10.0) :relative-p t)
                           (%sync-transport-bar app :force t)
                           (return-from win:app-handle-key t)))
          (#x78 (when (player-alive-p (tube-player app))                                                        ; x
                  (%sync-current-progress-to-server app)
                  (%stop-player-cleanly app)
                  (return-from win:app-handle-key t)))
          (#x72 (tube-select-tab app (tube-active-tab app)) (return-from win:app-handle-key t))))))             ; r
  (call-next-method))

;;; ---------------------------------------------------------------------------
;;; 7. Desktop Registration, Commands, Meta-Run & Tier 2 Live Package Metadata
;;; ---------------------------------------------------------------------------

(define-application generix-tube (:title "Generix Tube | YouTube Client")
  "LAN-backed YouTube browser, embedded mpv IPC player, and 1-key LispAmp audio handoff."
  (make-instance 'generix-tube-app))

(define-command open-generix-tube ((object presentation-object)) ()
  "Open the Generix Tube YouTube browser and player."
  (declare (ignore object))
  (%register-tube-lispamp-source)
  (session:open-session-tool 'generix-tube))

(define-command generix-tube-open-url ((url presentation-object)) ()
  "Open a YouTube URL or video ID directly in Generix Tube."
  (let* ((win (session:open-session-tool 'generix-tube))
         (app (and win (win:native-window-app win)))
         (target (if (stringp url) url (princ-to-string url))))
    (when (and app (typep app 'generix-tube-app) (plusp (length target)))
      (when (w-search-input app)
        (setf (ui-value (w-search-input app)) target))
      (%submit-search-or-url app))
    win))

(defun %tube-meta-run-candidates ()
  (let ((items nil)
        (seen (make-hash-table :test 'equal)))
    (dolist (pair (list (cons *tube-cached-queue* "[YT-Q]")
                        (cons *tube-cached-feed* "[YT]")))
      (dolist (v (car pair))
        (unless (gethash (tube-video-id v) seen)
          (setf (gethash (tube-video-id v) seen) t)
          (let ((target-url (tube-video-url v)))
            (push (make-instance
                   'pal:palette-item
                   :kind :tube-video
                   :provider-id :generix-tube
                   :category :media
                   :badge (cdr pair)
                   :label (format nil "~A | ~A (~A)"
                                  (tube-video-title v)
                                  (tube-video-channel-title v)
                                  (tube-format-duration (tube-video-duration-sec v)))
                   :detail target-url
                   :object v
                   :action-fn (lambda () (invoke-command 'generix-tube-open-url target-url)))
                  items)))))
    (nreverse items)))

(defun %register-tube-lispamp-source ()
  (let* ((pkg (find-package :generix.lispamp))
         (fn (and pkg (find-symbol "REGISTER-AUDIO-SOURCE" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors
        (funcall fn
                 :generix-tube
                 (lambda () (tube-lispamp-source))
                 :description "Control Generix Tube video and audio playback.")))))

(defun tube-register-integrations ()
  "Register Generix Tube's Tier 1 embedded-surface claimer, LispAmp source, 0-B session poller, and Meta-Run fuzzy provider."
  (wm:register-embedded-surface-claimer :generix-tube '%tube-claim-embedded-surface)
  (%register-tube-lispamp-source)
  (session:register-session-poller :generix-tube '%poll-tube-session)
  (when (fboundp 'pal:register-meta-run-provider)
    (ignore-errors
      (pal:register-meta-run-provider
       :generix-tube
       :category :media
       :category-label "Generix Tube"
       :prefix "yt "
       :badge "[YT]"
       :priority 52
       :documentation "Generix Tube cached subscriptions feed and playback queue."
       :collector (lambda (query)
                    (declare (ignore query))
                    (%tube-meta-run-candidates)))))
  t)

(tube-register-integrations)

(pushnew '("generix-tube" . "generix/generix-tube") generix.packages:*builtin-package-systems*
         :key #'car :test #'string=)

(defun generix-tube-package-version ()
  "Return the SemVer string of the Generix Tube Tier 2 live package."
  "0.5.0")

(defun generix-tube-package-self-check ()
  "Run offline invariants for Generix Tube inside an isolated worker subprocess."
  (assert (equal "1:02:05" (tube-format-duration 3725)))
  (assert (equal "42.1K views" (tube-format-views 42100)))
  (let* ((sample-stream
           (make-tube-resolved-stream
            :video-id "dQw4w9WgXcQ"
            :title "Modular Synth Patch"
            :channel-title "Synth Lab"
            :duration-sec 600
            :used-cookies-p t
            :premium-available-p t
            :presets (list (cons :1080p (list :kind "split" :format-id "616+251"
                                              :video-url "https://example.invalid/v"
                                              :audio-url "https://example.invalid/a"
                                              :format-note "1080p Premium" :is-premium t))
                           (cons :audio-only (list :kind "audio" :format-id "251"
                                                   :url "https://example.invalid/a"
                                                   :acodec "opus" :abr 160)))
            :chapters (list (make-tube-chapter :title "Intro" :start-sec 0.0f0 :end-sec 60.0f0))))
         (player (make-instance 'mock-video-player-backend))
         (app (make-instance 'generix-tube-app :player player :auto-fetch-p nil)))
    (unwind-protect
         (progn
           (assert (player-start-video player sample-stream :preset :1080p :start-sec 42.0))
           (assert (player-alive-p player))
           (assert (player-playing-p player))
           (assert (= 42.0f0 (player-position-sec player)))
           (player-seek player 18.0 :relative-p t)
           (assert (= 60.0f0 (player-position-sec player)))
           (player-set-volume player 75.0)
           (assert (= 75.0f0 (player-volume player)))
           (assert (player-toggle-mute player))
           (assert (not (player-toggle-mute player)))
           ;; Verify Theater, Pop-Out & Fullscreen toggles
           (assert (tube-toggle-theater app))
           (assert (tube-theater-mode-p app))
           (assert (not (tube-toggle-theater app)))
           (assert (tube-toggle-popout app))
           (assert (tube-video-popped-out-p app))
           (assert (tube-toggle-fullscreen app))
           (assert (tube-video-fullscreen-p app))
           (assert (not (tube-toggle-popout app)))
           (assert (not (tube-video-fullscreen-p app)))
           ;; Verify live LispAmp video deck source controls
           (let* ((src (tube-lispamp-source))
                  (tr (lamp:deck-poll-state src))
                  (acts (lamp:deck-video-actions src)))
             (assert tr)
             (assert (equal "Modular Synth Patch" (lamp:track-title tr)))
             (assert (find :theater acts :key (lambda (a) (getf a :id))))
             (assert (find :rew10 acts :key (lambda (a) (getf a :id))))
             (assert (find :fwd10 acts :key (lambda (a) (getf a :id)))))
           ;; Verify 1-key LispAmp handoff backend implements audio-deck-protocol
           (multiple-value-bind (lback err)
               (tube-handoff-to-lispamp sample-stream :start-sec 60.0 :mock-p t :open-deck-p nil)
             (assert (null err))
             (assert (typep lback 'lamp:audio-source))
             (let ((tr (lamp:deck-poll-state lback)))
               (assert (equal "Modular Synth Patch" (lamp:track-title tr)))
               (assert (= 60.0f0 (lamp:track-position-sec tr))))
             (lamp:deck-stop lback))
           ;; Verify headless UI layout & render (normal + theater mode)
           (let ((canvas (make-rgba-canvas 1100 680)))
             (ui-layout (ui-app-root app) 0 0 1100 680)
             (ui-render (ui-app-root app) canvas *active-theme* (ui-app-root app))
             (tube-toggle-theater app)
             (ui-layout (ui-app-root app) 0 0 1100 680)
             (ui-render (ui-app-root app) canvas *active-theme* (ui-app-root app))
             (tube-toggle-theater app)))
      (setf (tube-closed-p app) t
            *tube-apps* (remove app *tube-apps* :test #'eq))))
  (list :ok t :app :generix-tube :version (generix-tube-package-version)))
