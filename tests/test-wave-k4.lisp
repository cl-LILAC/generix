;;;; Wave K4: End-to-End Session Integration Tests
;;;; Covers:
;;;;   1. BSP split tree commands (Super+x flip, Super+v axis, Super+Alt+r rotate, Super+[/]/= resize/equalize)
;;;;   2. Meta-Run strict modal focus lock (sloppy-focus immunity, WM chord lock, outside-click dismiss, Shift+Enter pull)
;;;;   3. Super-Workbench "Editor" rail label, 6-chapter Handbook via ASDF, and docstring audit on new Wave K exports
;;;;   4. Mission Control / Exposé Overview (Super+w, top-left hot corner 120ms dwell, Tier 1 live thumbnail emission,
;;;;      click-to-focus, [+ New] Activity creation, drag-to-Activity, Esc dismiss)
;;;;   5. 4,096 idle session-step cycles with hot corner armed & Wave K active = 0 B GC!

(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.k4-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows
        #:generix.apps #:generix.ui #:generix.session #:generix.palette #:generix.overview
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench) (#:mo #:generix.motion)))
(in-package #:generix.k4-test)

(defvar *library* (or (probe-file "build/libgenerix_hal.so") (truename "build/libhal_wlroots.so")))
(defmacro check (name form) `(run-check ,name ,form))

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 10)))

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (pump session 2)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 2)))

(defun move-pointer (session x y)
  (hal-inject-pointer-motion (session-backend session) (float x 1.0f0) (float y 1.0f0))
  (pump session 2))

(defun click-at (session x y &optional (button 272))
  (move-pointer session x y)
  (hal-inject-pointer-button (session-backend session) button 1 0)
  (pump session 2)
  (hal-inject-pointer-button (session-backend session) button 0 0)
  (pump session 2))

(defun find-node (root pred)
  (or (when (funcall pred root) root)
      (loop for child in (ui-active-children root) thereis (find-node child pred))))

(defun check-bsp-session-commands (s)
  (let* ((eng (session-engine s))
         (w1 (launch-application 'presentation-listener eng :activity :dev))
         (w2 (launch-application 'object-inspector eng :activity :dev))
         (w3 (launch-application 'document-examiner eng :activity :dev)))
    (push w1 (session-native-windows s))
    (push w2 (session-native-windows s))
    (push w3 (session-native-windows s))
    (engine-set-layout-mode eng :bsp)
    (let* ((e1 (window-entry w1))
           (e2 (window-entry w2))
           (e3 (window-entry w3)))
      (invoke-command 'focus-window e1)
      (pump s 4)
      (flet ((side-counts ()
               (let* ((mid (floor (engine-output-width eng) 2))
                      (xs (list (surface-entry-x e1) (surface-entry-x e2) (surface-entry-x e3)))
                      (left-n (count-if (lambda (x) (< x mid)) xs))
                      (right-n (count-if (lambda (x) (>= x mid)) xs)))
                 (values left-n right-n))))
        (multiple-value-bind (l0 r0) (side-counts)
          (check "3 BSP windows start split asymmetrically (2 on one side, 1 on the other)"
                 (and (= (+ l0 r0) 3) (not (= l0 r0))))
          ;; Super+x flips the root split: 2-left/1-right <-> 1-left/2-right!
          (send-key s #x78 #x40)
          (multiple-value-bind (l1 r1) (side-counts)
            (check "Super+x (bsp-flip-split) swaps 2-left/1-right <-> 1-left/2-right"
                   (and (= l1 r0) (= r1 l0))))))
      ;; Super+v toggles parent split axis
      (let ((y-before (list (surface-entry-y e1) (surface-entry-y e2) (surface-entry-y e3)))
            (x-before (list (surface-entry-x e1) (surface-entry-x e2) (surface-entry-x e3))))
        (send-key s #x76 #x40)
        (let ((y-after (list (surface-entry-y e1) (surface-entry-y e2) (surface-entry-y e3)))
              (x-after (list (surface-entry-x e1) (surface-entry-x e2) (surface-entry-x e3))))
          (check "Super+v (bsp-toggle-split-axis) changes tile layout geometry"
                 (or (not (equal x-before x-after)) (not (equal y-before y-after))))))
      ;; Super+Alt+r rotates tree
      (let ((geom-before (list (surface-entry-x e1) (surface-entry-y e1)
                               (surface-entry-width e1) (surface-entry-height e1))))
        (send-key s #x72 #x48)
        (let ((geom-after (list (surface-entry-x e1) (surface-entry-y e1)
                                (surface-entry-width e1) (surface-entry-height e1))))
          (check "Super+Alt+r (bsp-rotate-tree) rotates the BSP split tree"
                 (not (equal geom-before geom-after)))))
      ;; Super+] grows, Super+= equalizes
      (let ((w-before (surface-entry-width e1))
            (h-before (surface-entry-height e1)))
        (send-key s #x5D #x40)
        (send-key s #x5D #x40)
        (let ((changed-p (or (/= w-before (surface-entry-width e1))
                             (/= h-before (surface-entry-height e1)))))
          (send-key s #x3D #x40)
          (check "Super+] resizes parent split and Super+= equalizes back"
                 (and changed-p
                      (= w-before (surface-entry-width e1))
                      (= h-before (surface-entry-height e1)))))))
    ;; Clean up extra windows
    (dolist (w (list w1 w2 w3))
      (when (native-window-live-p w)
        (invoke-command 'close-window (window-entry w))))
    (pump s 2)))

(defun check-metarun-modal-and-pull (s)
  (let* ((eng (session-engine s))
         (dev-win (launch-application 'presentation-listener eng :activity :dev))
         (web-win (launch-application 'document-examiner eng :activity :web)))
    (push dev-win (session-native-windows s))
    (push web-win (session-native-windows s))
    (let ((dev-e (window-entry dev-win))
          (web-e (window-entry web-win))
          (old-policy (setting-value :focus-policy)))
      (unwind-protect
           (progn
             (engine-set-activity eng :dev)
             (invoke-command 'focus-window dev-e)
             (setf (setting-value :focus-policy) :sloppy)
             (pump s 3)
             ;; Open Meta-Run via Super+Space
             (send-key s #x20 #x40)
             (let ((mr (meta-run-window)))
               (check "Super+Space opens Meta-Run and locks focus onto it"
                      (and mr (= (engine-focused-surface-id eng) (surface-entry-id (window-entry mr)))))
               ;; Move pointer over dev-win outside Meta-Run under :SLOPPY focus policy
               (move-pointer s (+ (surface-entry-x dev-e) 10) (+ (surface-entry-y dev-e) 10))
               (check "Sloppy focus cannot steal focus away from open Meta-Run"
                      (and (meta-run-window)
                           (= (engine-focused-surface-id eng) (surface-entry-id (window-entry mr)))))
               ;; Press Super+2 while Meta-Run is open: must stay on :dev and keep Meta-Run focused!
               (send-key s #x32 #x40)
               (check "Global WM chords (Super+2) cannot switch Activities behind open Meta-Run"
                      (and (eq (engine-active-activity eng) :dev)
                           (meta-run-window)
                           (= (engine-focused-surface-id eng) (surface-entry-id (window-entry mr)))))
               ;; Click outside Meta-Run -> immediately dismisses Meta-Run cleanly
               (click-at s 8 8)
               (check "Clicking outside Meta-Run immediately dismisses it"
                      (null (meta-run-window))))
             ;; Shift+Enter pulls window from :web to :dev!
             (send-key s #x20 #x40)
             (let* ((mr (meta-run-window))
                    (app (and mr (native-window-app mr))))
               (check "Re-opened Meta-Run for Shift+Enter window pull test" (not (null app)))
               (when app
                 (generix.palette::edit-query app "#Document Examiner")
                 (pump s 2)
                 ;; Shift+Enter (mods = #x01)
                 (send-key s #xFF0D #x01)
                 (check "Shift+Enter pulled :WEB window onto :DEV without switching Activities"
                        (and (null (meta-run-window))
                             (eq (engine-active-activity eng) :dev)
                             (eq (surface-entry-activity web-e) :dev)
                             (= (engine-focused-surface-id eng) (surface-entry-id web-e)))))))
        (setf (setting-value :focus-policy) old-policy)
        (when (meta-run-window)
          (meta-run-close-if-open (native-window-app (meta-run-window))))
        (dolist (w (list dev-win web-win))
          (when (native-window-live-p w)
            (invoke-command 'close-window (window-entry w))))
        (pump s 2)))))

(defun check-workbench-and-docstrings (s)
  (let ((wb-win (invoke-command 'open-workbench nil)))
    (pump s 4)
    (let* ((app (native-window-app wb-win))
           (root (ui-app-root app)))
      (check "Super-Workbench rail renames Code tab to \"Editor\" while keeping :CODE mode"
             (and (eq (wb:workbench-mode app) :code)
                  (not (null (find-node root (lambda (n)
                                               (and (typep n 'wb::rail-button)
                                                    (equal "Editor" (ui-label-text n)))))))
                  (null (find-node root (lambda (n)
                                          (and (typep n 'wb::rail-button)
                                               (equal "Code" (ui-label-text n))))))))
      (wb:open-workbench-handbook :quickstart)
      (pump s 2)
      (check "ASDF-loaded Handbook opens in Docs mode with 6 built-in chapters"
             (and (eq (wb:workbench-mode app) :docs)
                  (= 6 (length wb::*handbook-chapters*)))))
    (invoke-command 'close-window (window-entry wb-win))
    (pump s 2))
  (let* ((ov-missing (wb:audit-exported-docstrings 'generix.overview))
         (k4-syms '(session-overview toggle-mission-control
                    bsp-flip-split bsp-flip-parent-split bsp-toggle-split-axis
                    bsp-rotate-tree bsp-resize-split-grow bsp-resize-split-shrink bsp-equalize))
         (k4-missing (remove-if (lambda (sym)
                                  (let ((doc (or (documentation sym 'function)
                                                 (and (find-command sym)
                                                      (command-documentation (find-command sym))))))
                                    (and (stringp doc) (plusp (length doc)))))
                                k4-syms)))
    (check "All exported symbols in GENERIX.OVERVIEW and new K4 session commands have docstrings"
           (and (null ov-missing) (null k4-missing)))))

(defun check-mission-control-e2e (s)
  (let* ((eng (session-engine s))
         (ov (session-overview s))
         (fake-ms 10000)
         (mo:*motion-now-fn* (lambda () fake-ms))
         (*overview-now-fn* (lambda () fake-ms))
         (w1 (launch-application 'presentation-listener eng :activity :dev))
         (w2 (launch-application 'object-inspector eng :activity :dev)))
    (push w1 (session-native-windows s))
    (push w2 (session-native-windows s))
    (let ((e1 (window-entry w1))
          (e2 (window-entry w2)))
      (engine-set-activity eng :dev)
      (invoke-command 'focus-window e1)
      (pump s 4)
      ;; 1) Super+w opens Mission Control and installs *overview-emit-fn*
      (send-key s #x77 #x40)
      (incf fake-ms 300)
      (pump s 4)
      (check "Super+w opens Mission Control, renders chrome texture, and installs Tier 1 emitter"
             (and (overview-active-p ov)
                  (overview-visible-p ov)
                  (not (null generix.tier1:*overview-emit-fn*))
                  (= 2 (overview-window-count ov))))
      ;; 2) Esc closes Mission Control and clears Tier 1 emitter after close animation
      (send-key s #xFF1B 0)
      (incf fake-ms 250)
      (pump s 4)
      (check "Esc closes Mission Control and restores desktop emitter cleanly"
             (and (not (overview-active-p ov))
                  (not (overview-visible-p ov))
                  (null generix.tier1:*overview-emit-fn*)))
      ;; 3) Top-left hot corner 120ms dwell opens Mission Control!
      (move-pointer s 300 300) ;; move away first so corner is armed
      (incf fake-ms 50)
      (pump s 2)
      (let ((generix.settings:*auto-save-config-p* nil))
        (unwind-protect
             (progn
               (setf (setting-value :hot-corner-mission-control) nil)
               (move-pointer s 2 2)
               (check "A disabled corner does not shorten the idle wait"
                      (not (generix.session::%hot-corner-dwelling-p s))))
          (setf (setting-value :hot-corner-mission-control) t)
          (move-pointer s 300 300)))
      (move-pointer s 2 2) ;; enter top-left 5x5 corner
      (check "Waiting for an armed hot corner shortens the idle wait"
             (generix.session::%hot-corner-dwelling-p s))
      (incf fake-ms 60)
      (pump s 2)
      (check "Top-left corner does not trigger before 120ms dwell"
             (not (overview-active-p ov)))
      (incf fake-ms 80)
      (pump s 3)
      (check "Top-left corner triggers Mission Control after >= 120ms dwell"
             (and (overview-active-p ov) (overview-visible-p ov)))
      (check "A triggered corner stays disarmed until the pointer leaves the rearm area"
             (and (not (overview-hot-corner-pending-p ov 2 2))
                  (null (overview-check-hot-corner ov 32 32 fake-ms))
                  (not (generix.overview::ov-corner-armed-p ov))))
      (incf fake-ms 300)
      (pump s 3)
      ;; 4) Click second window card -> focuses that window & closes Mission Control!
      (let* ((idx (loop for i below (overview-window-count ov)
                        when (= (overview-window-card-id (overview-window-card ov i))
                                (surface-entry-id e2))
                          return i))
             (card (overview-window-card ov idx)))
        (multiple-value-bind (tx ty tw th) (overview-window-card-target card)
          (click-at s (+ tx (floor tw 2)) (+ ty (floor th 2))))
        (incf fake-ms 250)
        (pump s 4)
        (check "Clicking a window miniature in Mission Control focuses it and closes Overview"
               (and (not (overview-visible-p ov))
                    (= (engine-focused-surface-id eng) (surface-entry-id e2)))))
      ;; 5) Re-open via Super+w, drag e2 onto :web Activity card -> moves e2 to :web!
      (move-pointer s 400 300)
      (send-key s #x77 #x40)
      (incf fake-ms 300)
      (pump s 4)
      (let* ((w-idx (loop for i below (overview-window-count ov)
                          when (= (overview-window-card-id (overview-window-card ov i))
                                  (surface-entry-id e2))
                            return i))
             (wcard (overview-window-card ov w-idx))
             (a-idx (loop for i below (overview-activity-count ov)
                          when (eq (overview-activity-card-activity (overview-activity-card ov i)) :web)
                            return i))
             (acard (overview-activity-card ov a-idx)))
        (multiple-value-bind (wx wy ww wh) (overview-window-card-target wcard)
          (multiple-value-bind (ax ay aw ah) (overview-activity-card-rect acard)
            (let ((sx (+ wx (floor ww 2))) (sy (+ wy (floor wh 2)))
                  (dx (+ ax (floor aw 2))) (dy (+ ay (floor ah 2))))
              (move-pointer s sx sy)
              (hal-inject-pointer-button (session-backend s) 272 1 0)
              (pump s 2)
              (move-pointer s (+ sx 20) sy)
              (move-pointer s dx dy)
              (hal-inject-pointer-button (session-backend s) 272 0 0)
              (pump s 3))))
        (check "Dragging a window miniature onto the :WEB Activity card moves it to :WEB"
               (eq (surface-entry-activity e2) :web)))
      ;; 6) Click [+ New] Activity card -> creates a new Activity!
      (let* ((count-before (length (engine-activities eng)))
             (new-card (overview-activity-card ov (overview-activity-count ov))))
        (multiple-value-bind (nx ny nw nh) (overview-activity-card-rect new-card)
          (click-at s (+ nx (floor nw 2)) (+ ny (floor nh 2))))
        (pump s 3)
        (check "Clicking [+ New] in Mission Control creates a new Activity"
               (= (length (engine-activities eng)) (1+ count-before))))
      ;; Close Mission Control
      (send-key s #xFF1B 0)
      (incf fake-ms 250)
      (pump s 4))
    ;; Cleanup windows
    (dolist (w (list w1 w2))
      (when (native-window-live-p w)
        (invoke-command 'close-window (window-entry w))))
    (pump s 2)))

(defun check-idle-gc-budget (s)
  (generix.notifications:dismiss-notification :all)
  (move-pointer s 400 300) ;; real moved pointer outside hot corner -> exercises hot-corner check every step!
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (sb-ext:gc :full t)
  (sleep 0.05)
  (dotimes (i 4) (session-step s :timeout-ms 0))
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "4,096 idle session steps with Wave K hot-corner active allocated ~D B" bytes)
             (zerop bytes)))))

(with-checks ("Wave K4: Session Integration")
  (let ((s (make-workspace-session :library *library* :headless-p t :nested-p nil
                                   :width 1280 :height 720
                                   :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (pump s 4)
           (check-bsp-session-commands s)
           (check-metarun-modal-and-pull s)
           (check-workbench-and-docstrings s)
           (check-mission-control-e2e s)
           (check-idle-gc-budget s))
      (destroy-desktop-session s))))
