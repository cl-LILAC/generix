;;;; Compositor-Native Screenshot Region Overlay test suite.
;;;; Verifies Print / Super+Shift+S / Super+Print / Shift+Print keybinds,
;;;; frozen framebuffer region drag, immediate image/png Wayland clipboard copy,
;;;; clamped floating Motif mini-action pill, Save / Annotate in Studio /
;;;; Switchyard / Agent actions, Escape / Enter / outside-click dismissal,
;;;; 0 B idle allocation over 4096 session steps, and captures
;;;; build/screenshot-overlay-preview.png for visual inspection.
;;;;
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-screenshot-overlay.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.screenshot-overlay-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.image #:generix.test-helpers)
  (:shadowing-import-from #:generix.image #:write-rgba-png)
  (:local-nicknames (#:so #:generix.screenshot-overlay)
                    (#:is #:generix.image-studio)
                    (#:ag #:generix.agentic)))
(in-package #:generix.screenshot-overlay-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (s &optional (count 5))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun send-key (s keysym &optional (mods 0))
  (let ((b (session-backend s)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (pump s 3)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump s 2)))

(defun send-motion (s x y)
  (hal-inject-pointer-motion (session-backend s) x y)
  (pump s 2))

(defun send-button (s button state &optional (mods 0))
  (hal-inject-pointer-button (session-backend s) button state mods)
  (pump s 3))

(defun drag-region (s x0 y0 x1 y1)
  (send-motion s x0 y0)
  (send-button s 272 1)
  (send-motion s (floor (+ x0 x1) 2) (floor (+ y0 y1) 2))
  (send-motion s x1 y1)
  (send-button s 272 0))

(defun click-at (s x y &optional (button 272))
  (send-motion s x y)
  (send-button s button 1)
  (send-button s button 0))

(defun studio-windows (s)
  (remove-if-not (lambda (w) (typep (native-window-app w) 'is:screenshot-studio-app))
                 (session-native-windows s)))

(defun capture-output-png (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 6) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (generix.test-helpers:write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defclass clipboard-fixture ()
  ((result :initform :reject :accessor clip-result)
   (last-png :initform nil :accessor clip-bytes)))

(defmethod backend-clipboard-set-data ((backend clipboard-fixture) mime bytes)
  (assert (string= mime "image/png"))
  (setf (clip-bytes backend) bytes)
  (ecase (clip-result backend)
    (:reject -1) (:short (1- (length bytes))) (:error (error "Unavailable"))
    (:accept (length bytes))))

(defun clipboard-failure-tests (engine dir)
  (let* ((backend (make-instance 'clipboard-fixture))
         (*active-session* (make-instance 'desktop-session :backend backend :engine engine))
         (pixels (make-array (* 4 800 180) :element-type '(unsigned-byte 8) :initial-element 137))
         (is:*screenshot-capture-fn* (lambda (s) (declare (ignore s)) (values pixels 800 180)))
         (ov (so:make-screenshot-overlay-state))
         (copies 0))
    (so:screenshot-overlay-open ov *active-session* backend nil :output-w 800 :output-h 180)
    (so:screenshot-overlay-handle-pointer-button ov 30 10 272 1 :backend backend)
    (so:screenshot-overlay-handle-pointer-button ov 160 100 272 0 :backend backend)
    (let* ((sel (so:screenshot-overlay-selection ov))
           (png (so:selection-png-bytes sel))
           (shot (so:selection-screenshot sel)))
      (flet ((click-copy (result)
               (setf (clip-result backend) result)
               (multiple-value-bind (x y w h) (so:screenshot-overlay-pill-button-rect ov :copied)
                 (so:screenshot-overlay-handle-pointer-button
                  ov (+ x (floor w 2)) (+ y (floor h 2)) 272 1 :backend backend
                  :on-copy (lambda (selected) (assert (eq sel selected)) (incf copies)))))
             (badge () (sixth (assoc :copied (so:screenshot-overlay-pill-buttons ov)))))
        (check "Failed drag copy keeps the exact PNG for saving and offers a retry"
          (and (not (so:selection-copied-p sel)) (search "Retry" (badge))
               (eq png (clip-bytes backend)) (= 130 (image-width (decode-png-octets png)))
               (equalp png (generix.image::read-file-octets
                            (so:save-selection-png sel :path (merge-pathnames "rejected.png" dir))))))
        (click-copy :accept)
        (check "The badge updates its hit target and calls the copy hook on success"
          (and (so:selection-copied-p sel) (search "Copied" (badge)) (= 1 copies)))
        (dolist (failure '(:short :error :reject))
          (click-copy failure)
          (check "Short, signalled and negative results clear any prior success without losing bytes"
            (and (not (so:selection-copied-p sel)) (search "Retry" (badge))
                 (eq png (clip-bytes backend)) (= 1 copies))))
        (dolist (result '(:reject :short :error :accept))
          (setf (clip-result backend) result)
          (multiple-value-bind (bytes copied) (is:copy-screenshot-png-to-clipboard shot)
            (check "Studio returns encoded bytes and a separate delivery result"
              (and (equalp png bytes) (eq copied (eq result :accept))))))))
    (setf (clip-result backend) :reject)
    (dolist (cmd '(screenshot-full-screen screenshot-active-window))
      (generix.notifications:dismiss-notification :all)
      (let* ((sel (invoke-command cmd nil))
             (toast (first (generix.notifications:list-notifications))))
        (check "Direct capture shows a failure toast with working save/annotate action"
          (and (not (so:selection-copied-p sel)) (so:selection-png-bytes sel)
               (search "failed" (generix.notifications:notification-summary toast))
               (functionp (generix.notifications::notification-action-fn toast))))))
    (generix.notifications:dismiss-notification :all)))

(defun check-foreign-clipboard (session png dir)
  ;; Run against this private headless display. Use a file so a pipe buffer
  ;; cannot block the compositor while the reader drains a full-size PNG.
  (let ((display (backend-display-name (session-backend session))))
    (when (and display (probe-file "/usr/bin/wl-paste"))
      (let* ((file (merge-pathnames "wayland.png" dir))
             (process (sb-ext:run-program
                       "/usr/bin/timeout" '("5" "/usr/bin/wl-paste" "-n" "--type" "image/png")
                       :environment (list (format nil "WAYLAND_DISPLAY=~A" display)
                                          (format nil "XDG_RUNTIME_DIR=~A" (uiop:getenv "XDG_RUNTIME_DIR")))
                       :output file :if-output-exists :supersede :error *error-output* :wait nil)))
        ;; wl-paste maps a temporary surface to acquire the selection.
        ;; Give that client keyboard focus on our otherwise native-only display.
        (loop while (sb-ext:process-alive-p process)
              do (pump session 1)
                 (let ((win (find :foreign (engine-list-active-surfaces (session-engine session))
                                  :key #'surface-entry-kind)))
                   (when (and win (/= (engine-focused-surface-id (session-engine session)) (surface-entry-id win)))
                     (invoke-command 'focus-window win))))
        (sb-ext:process-wait process)
        (check "A separate Wayland client receives the complete PNG byte for byte"
          (and (zerop (sb-ext:process-exit-code process))
               (equalp png (generix.image::read-file-octets file))))))))

(defun save-burst-tests (dir)
  (let ((is:*screenshots-dir* (merge-pathnames "burst/" dir)))
    (labels ((pixel (i) (make-array 4 :element-type '(unsigned-byte 8) :initial-element i))
             (shot (i) (so:build-screenshot-object (pixel i) 1 1))
             (save (image) (so:save-selection-png (so:make-screenshot-selection :screenshot image)))
             (saved-p (file i) (equalp (pixel i) (image-rgba (load-image-file file)))))
      (let ((files (loop for i from 1 to 6 collect (if (oddp i) (save (shot i))
                                                       (is:save-screenshot-png (shot i))))))
        (check "Successive default saves from the overlay and Studio keep all versions"
          (and (= 6 (length (remove-duplicates files :test #'equal)))
               (loop for file in files for i from 1 always (saved-p file i))))
        (check "An explicit path still replaces the requested screenshot"
          (and (equal (first files) (is:save-screenshot-png (shot 9) :path (first files)))
               (saved-p (first files) 9))))
      (let ((files (loop for i from 11 to 13 collect (save (make-generix-image 1 1 (pixel i))))))
        (check "The plain image path also preserves each version"
          (loop for file in files for i from 11 always (saved-p file i)))))))

(defun run-overlay-suite (s dir)
  (save-burst-tests dir)
  (check "Clip both edges before rounding a partially off-screen fractional-scale rectangle"
    (equal '(0 3 11 11) (multiple-value-list (so:screenshot-pixel-rect -3 2 10 7 80 60 120 90))))
  (clipboard-failure-tests (session-engine s) dir)
  (let* ((is:*screenshots-dir* (merge-pathnames "shots/" dir))
         (published nil)
         (is:*switchyard-publish-fn*
           (lambda (path title)
             (setf published (list path title))
             "overlay-shot-slug"))
         (ov (session-screenshot-overlay s))
         (backend (session-backend s)))
    ;; Seed a rich desktop (Listener + Inspector visible) so the frozen backdrop looks real
    (session-sync-workspace s :force t)
    (dotimes (i 6) (engine-tick (session-engine s)) (sleep 0.02))
    (pump s 4)

    ;; 1. Print (#xff61) enters overlay mode WITHOUT opening Screenshot Studio; Esc cancels cleanly
    (let ((studio-before (length (studio-windows s))))
      (backend-clipboard-set backend "pre-existing-text")
      (send-key s #xFF61 0)
      (check "Print (#xff61) enters interactive screenshot overlay without opening Screenshot Studio"
        (and (so:screenshot-overlay-active-p ov)
             (eq :ready (so:screenshot-overlay-phase ov))
             (= studio-before (length (studio-windows s)))))
      (send-key s #xFF1B 0)
      (check "Escape cancels overlay cleanly in :ready phase with zero side effects"
        (and (not (so:screenshot-overlay-active-p ov))
             (null (so:screenshot-overlay-selection ov))
             (null (backend-clipboard-get-data backend "image/png"))
             (string= "pre-existing-text" (backend-clipboard-get backend)))))

    ;; 2. Super+Shift+S enters overlay mode; Escape cancels mid-drag with zero side effects
    (send-key s #x73 #x41)
    (check "Super+Shift+S enters interactive screenshot overlay"
      (and (so:screenshot-overlay-active-p ov)
           (eq :ready (so:screenshot-overlay-phase ov))))
    (send-motion s 220 130)
    (send-button s 272 1)
    (send-motion s 620 410)
    (multiple-value-bind (sx sy sw sh) (so:screenshot-overlay-selection-rect ov)
      (check "Dragging updates live selection geometry in :selecting phase"
        (and (eq :selecting (so:screenshot-overlay-phase ov))
             (= sx 220) (= sy 130) (= sw 400) (= sh 280))))
    (send-key s #xFF1B 0)
    (send-button s 272 0)
    (check "Escape mid-drag cancels cleanly with zero clipboard/file side effects"
      (and (not (so:screenshot-overlay-active-p ov))
           (null (backend-clipboard-get-data backend "image/png"))))

    ;; 3. Drag-select -> immediate image/png clipboard copy + clamped floating mini-action pill
    ;;    + live visual preview capture to build/screenshot-overlay-preview.png
    (send-key s #xFF61 0)
    (drag-region s 240 120 840 480)
    (let* ((sel (so:screenshot-overlay-selection ov))
           (clip-png (backend-clipboard-get-data backend "image/png"))
           (dec (and clip-png (decode-png-octets clip-png))))
      (check "Releasing drag immediately transitions to :pill and copies valid image/png to Wayland clipboard"
        (and (eq :pill (so:screenshot-overlay-phase ov))
             (typep sel 'so:screenshot-selection)
             (so:selection-copied-p sel)
             (typep (so:selection-screenshot sel) 'is:generix-screenshot)
             clip-png (plusp (length clip-png))
             (null (backend-clipboard-get backend))
             dec (= 600 (image-width dec)) (= 360 (image-height dec))))

      ;; Presentation & agentic context packet check
      (multiple-value-bind (ptype label) (present-object sel)
        (let ((pkt (ag:serialize-for-agent sel :detail-level :standard)))
          (check "screenshot-selection is a first-class presentation with serialize-for-agent"
            (and (eq ptype 'so:screenshot-selection)
                 (stringp label) (plusp (length label))
                 (typep pkt 'ag:agent-context-packet)
                 (eq :screenshot-selection (ag:packet-kind pkt))))))

      ;; Verify pill bounds & all 5 button rects are clamped cleanly inside 1400x800 screen
      (multiple-value-bind (px py pw ph) (so:screenshot-overlay-pill-rect ov)
        (check "Floating mini-action pill has accurate bounds clamped inside screen"
          (and px py (plusp pw) (plusp ph)
               (>= px 0) (>= py 0)
               (<= (+ px pw) 1400) (<= (+ py ph) 800)
               (= 5 (length (so:screenshot-overlay-pill-buttons ov)))))
        ;; Hover [Annotate in Studio] for a crisp visual preview screenshot!
        (multiple-value-bind (ax ay aw ah) (so:screenshot-overlay-pill-button-rect ov :annotate)
          (check "All 5 pill buttons expose valid hit rectangles"
            (and ax ay (plusp aw) (plusp ah)
                 (so:screenshot-overlay-pill-button-rect ov :copied)
                 (so:screenshot-overlay-pill-button-rect ov :save)
                 (so:screenshot-overlay-pill-button-rect ov :switchyard)
                 (so:screenshot-overlay-pill-button-rect ov :agent)))
          (send-motion s (+ ax (floor aw 2)) (+ ay (floor ah 2)))))

      ;; Capture live visual preview of the region overlay + dimmed scrim + reticles + floating pill!
      (capture-output-png s "build/screenshot-overlay-preview.png")

      ;; 4. Click [Save] -> writes a valid re-decodable PNG and dismisses overlay
      (multiple-value-bind (bx by bw bh) (so:screenshot-overlay-pill-button-rect ov :save)
        (click-at s (+ bx (floor bw 2)) (+ by (floor bh 2))))
      (let* ((saved (so:selection-saved-path sel))
             (re (and saved (probe-file saved) (load-image-file saved))))
        (check "Clicking [Save] writes a valid re-decodable PNG and dismisses overlay"
          (and (not (so:screenshot-overlay-active-p ov))
               saved (probe-file saved)
               re (= 600 (image-width re)) (= 360 (image-height re))))))

    ;; 5. Click [Annotate in Studio] -> opens Screenshot Studio preloaded with that EXACT capture
    (send-key s #x73 #x41)
    (drag-region s 300 160 740 440)
    (let* ((sel (so:screenshot-overlay-selection ov))
           (exact-shot (so:selection-screenshot sel))
           (before-count (length (studio-windows s))))
      (multiple-value-bind (bx by bw bh) (so:screenshot-overlay-pill-button-rect ov :annotate)
        (click-at s (+ bx (floor bw 2)) (+ by (floor bh 2))))
      (pump s 4)
      (let* ((studios (studio-windows s))
             (win (first studios))
             (sapp (and win (native-window-app win))))
        (check "Clicking [Annotate in Studio] opens Screenshot Studio with that exact capture"
          (and (not (so:screenshot-overlay-active-p ov))
               (= (1+ before-count) (length studios))
               sapp
               (eq exact-shot (is::studio-current-shot sapp))
               (= 440 (image-width (is::studio-current-shot sapp)))
               (= 280 (image-height (is::studio-current-shot sapp)))))))

    ;; 6. Click [Switchyard] -> dispatches publish helper cleanly
    (send-key s #xFF61 0)
    (drag-region s 100 100 320 260)
    (multiple-value-bind (bx by bw bh) (so:screenshot-overlay-pill-button-rect ov :switchyard)
      (click-at s (+ bx (floor bw 2)) (+ by (floor bh 2))))
    (check "Clicking [Switchyard] publishes saved PNG via publish helper and dismisses overlay"
      (and (not (so:screenshot-overlay-active-p ov))
           published (probe-file (first published))))

    ;; 7. Click [Agent] -> dispatches to present-to-agent cleanly
    (let ((dispatched nil))
      (ag:register-agent-target
       :overlay-test-agent :name "Overlay Test Agent" :harness :local
       :transport-fn (lambda (target record)
                       (declare (ignore target))
                       (setf dispatched (ag:dispatch-packet record))
                       (values t "received")))
      (let ((ag:*agent-target* (ag:find-agent-target :overlay-test-agent)))
        (send-key s #xFF61 0)
        (drag-region s 140 140 340 280)
        (multiple-value-bind (bx by bw bh) (so:screenshot-overlay-pill-button-rect ov :agent)
          (click-at s (+ bx (floor bw 2)) (+ by (floor bh 2)))))
      (ag:unregister-agent-target :overlay-test-agent)
      (check "Clicking [Agent] dispatches screenshot context packet via present-to-agent"
        (and (not (so:screenshot-overlay-active-p ov))
             (typep dispatched 'ag:agent-context-packet)
             (eq :generix-screenshot (ag:packet-kind dispatched)))))

    ;; 8. Enter and outside-click dismiss cleanly from :pill
    (send-key s #xFF61 0)
    (drag-region s 160 120 460 320)
    (send-key s #xFF0D 0)
    (check "Pressing Enter dismisses :pill overlay cleanly"
      (not (so:screenshot-overlay-active-p ov)))

    (send-key s #xFF61 0)
    (drag-region s 400 200 700 420)
    (click-at s 20 20)
    (check "Clicking outside selection & pill dismisses overlay cleanly"
      (not (so:screenshot-overlay-active-p ov)))

    ;; 9. Super+Print (active window direct) & Shift+Print (full screen direct)
    (let* ((eng (session-engine s))
           (foc (find (engine-focused-surface-id eng)
                      (engine-list-active-surfaces eng)
                      :key #'surface-entry-id)))
      (generix.notifications:dismiss-notification :all)
      (send-key s #xFF61 #x40)
      (let* ((png (backend-clipboard-get-data backend "image/png"))
             (dec (and png (decode-png-octets png))))
        (check "Super+Print captures active window directly to Wayland clipboard + toast"
          (and (not (so:screenshot-overlay-active-p ov))
               dec
               (if foc
                   (and (= (surface-entry-width foc) (image-width dec))
                        (= (surface-entry-height foc) (image-height dec)))
                   (and (= 1400 (image-width dec)) (= 800 (image-height dec))))
               (generix.notifications:notifications-present-p)))))

    (generix.notifications:dismiss-notification :all)
    (send-key s #xFF61 #x01)
    (let* ((png (backend-clipboard-get-data backend "image/png"))
           (dec (and png (decode-png-octets png))))
      (check "Shift+Print captures full screen directly to Wayland clipboard + toast"
        (and (not (so:screenshot-overlay-active-p ov))
             dec (= 1400 (image-width dec)) (= 800 (image-height dec))
             (generix.notifications:notifications-present-p)))
      (check-foreign-clipboard s png dir)
      (check "Rejected oversize text leaves the PNG intact, accepted text replaces it"
        (and (not (copy-clipboard-text backend (make-string 65536 :initial-element #\x)))
             (equalp png (backend-clipboard-get-data backend "image/png"))
             (copy-clipboard-text backend "new selection")
             (null (backend-clipboard-get-data backend "image/png"))
             (equal "new selection" (backend-clipboard-get backend)))))

    ;; 10. Strict 0 B idle allocation gate over 4096 session-step calls
    (generix.notifications:dismiss-notification :all)
    (sb-ext:gc :full t)
    (pump s 12)
    (dotimes (i 60) (session-step s :timeout-ms 0))
    (let ((bytes-before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (check "4096 idle session-step calls allocate 0 B"
          (zerop bytes))))))

(ensure-directories-exist "build/")
(with-checks ("Compositor-Native Screenshot Region Overlay")
  (with-temp-dir (dir "screenshot-overlay-" :in "build/")
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p t :launch-inspector-p t)))
      (unwind-protect (run-overlay-suite s dir) (destroy-desktop-session s)))))
(format t "~&Screenshot Overlay checks passed.~%")
