;;;; Tier B Part 1: Full Linux Wayland Protocol Suite, Lazy XWayland & Multi-Output Verification
;;;; Connects /usr/bin/wayland-info directly to our live headless wlroots 0.20 compositor
;;;; and verifies every daily-driver Wayland global on the wire + lazy XWayland + multi-output Tier 1.

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.dogfood-b1-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.session))

(in-package #:generix.dogfood-b1-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (label cond)
  (if cond
      (progn (incf *passed*) (format t "  [PASS] ~A~%" label))
      (progn (incf *failed*) (format t "  [FAIL] ~A (returned ~S)~%" label cond))))

(defun query-wayland-globals (disp)
  (with-output-to-string (s)
    (sb-ext:run-program "/usr/bin/env"
                        (list (format nil "WAYLAND_DISPLAY=~A" disp)
                              "/usr/bin/wayland-info")
                        :wait t :output s :error nil)))

(defun run-dogfood-b1-tests ()
  (format t "~%=== Tier B Part 1: Wayland Protocols, XWayland & Multi-Output Suite ===~%")

  (check "display-backend 100% compliant (incl. backend-xwayland-display)"
         (protocol-compliance-report 'display-backend 'c-hal-backend))

  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p nil))
         (eng (session-engine session))
         (backend (session-backend session)))
    (unwind-protect
         (progn
           (dotimes (i 4) (session-step session :timeout-ms 10) (sleep 0.015))
           (let* ((disp (backend-display-name backend))
                  (xdisp (backend-xwayland-display backend))
                  (globals (query-wayland-globals disp))
                  (outs (engine-list-outputs eng)))
             (format t "  [INFO] WAYLAND_DISPLAY=~A  XWayland DISPLAY=~S  outputs=~D~%"
                     disp xdisp (length outs))
             ;; 1) Verify every daily-driver Wayland global on the real wire!
             (dolist (spec '(("wp_cursor_shape_manager_v1"          "cursor-shape-v1")
                             ("zwp_primary_selection_device_manager_v1" "primary-selection-v1")
                             ("xdg_activation_v1"                   "xdg-activation-v1")
                             ("wp_fractional_scale_manager_v1"      "fractional-scale-v1")
                             ("wp_viewporter"                       "viewporter")
                             ("zwlr_screencopy_manager_v1"          "wlr-screencopy-v1")
                             ("ext_idle_notifier_v1"                "ext-idle-notify-v1")
                             ("zwp_idle_inhibit_manager_v1"         "idle-inhibit-v1")
                             ("zwp_pointer_gestures_v1"             "pointer-gestures-v1")
                             ("zwlr_output_manager_v1"              "wlr-output-management-v1")
                             ("ext_session_lock_manager_v1"         "ext-session-lock-v1")))
               (check (format nil "Wayland wire advertises ~A (~A)" (second spec) (first spec))
                      (not (null (search (first spec) globals)))))

             ;; 2) Lazy XWayland display socket allocated cleanly (e.g. ":0" or ":1")
             (check "Lazy XWayland display name exposed (starts with ':')"
                    (and (stringp xdisp) (> (length xdisp) 1) (char= (char xdisp 0) #\:)))

             ;; 3) Multi-output Tier 1 registry populated cleanly
             (check "Tier 1 multi-output registry tracks active headless output (1280x720)"
                    (and (= (length outs) 1)
                         (= (output-entry-width (first outs)) 1280)
                         (= (output-entry-height (first outs)) 720)))

             ;; 4) Steady-state 60 frames with all protocols active = 0 B GC!
             (dotimes (i 3) (engine-tick eng :force-commit t))
             (let ((tot-gc 0))
               (dotimes (i 60)
                 (incf tot-gc (engine-tick eng :force-commit t)))
               (check "60 steady-state frames with full Tier B protocol stack = 0 B GC"
                      (zerop tot-gc)))))
      (destroy-desktop-session session)))

  (format t "~%=== Tier B Part 1 Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-dogfood-b1-tests)
