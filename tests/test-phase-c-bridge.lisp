;;;; tests/test-phase-c-bridge.lisp — Phase C Out-of-Process Rootless Wayland/X11 Bridge Verification
;;;;
;;;; Verifies the complete WSLg/Sommelier-style architecture on build/libhal_kms.so:
;;;;   1. build/libhal_kms.so STILL links ZERO libwayland / libwlroots libraries!
;;;;   2. Exported Phase C symbols carry non-empty docstrings
;;;;   3. Full headless Generix desktop + Tier 0 GPU-UI (:tier0-shared) + Phase A.2 materials
;;;;      on build/libhal_kms.so with build/generix-wl-bridge launched out-of-process
;;;;   4. Real libwayland-client xdg-shell GUI app connects to generix-wl-bridge, tiles in BSP
;;;;      beside Super-Workbench, receives Generix configure (w, h), renders live pixels into
;;;;      libhal_kms.so's GLES compositor (visually captured to build/phase-c-tiled-wayland.png)
;;;;   5. Live end-to-end input forwarding: pointer click inside bridged Wayland window reaches
;;;;      the Wayland client and triggers a visible emerald-green repaint (captured to
;;;;      build/phase-c-clicked-wayland.png); keyboard events forward cleanly to focused client
;;;;   6. Fault-isolation crash test: SIGKILL (-9) on generix-wl-bridge while client is mapped
;;;;      leaves SBCL + libhal_kms.so 100% alive, unmaps foreign surface cleanly, reflows BSP
;;;;   7. Clean reconnect: start-wl-bridge launches a fresh bridge on the same live KMS session,
;;;;      maps a fresh Wayland client, and closes it cleanly via backend-close-surface
;;;;   8. Strict 0 B idle allocation & 0 redundant commits across 4,096 session-step iterations

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-phase-c
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme
        #:generix.settings #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:gpu #:generix.gpu-ui)))
(in-package #:generix.test-phase-c)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (cond fmt &rest args)
  (if cond
      (progn (incf *pass*) (format t "  [PASS] ~?~%" fmt args))
      (progn (incf *fail*) (format t "  [FAIL] ~?~%" fmt args))))

(defun pump (session &optional (n 6) (ms 10))
  (dotimes (i n)
    (session-step session :timeout-ms ms)))

(defun run-shell-stdout (program args)
  (with-output-to-string (s)
    (sb-ext:run-program program args :search t :output s :error nil)))

(defun find-foreign-entry (eng &optional title-substr)
  (loop for e across (generix.tier1::engine-surfaces eng)
        when (and e (surface-entry-active-p e)
                  (null (surface-entry-peer e))
                  (or (null title-substr)
                      (search title-substr (or (surface-entry-title e) ""))))
          return e))

(defun spawn-x11-client (x11-display)
  (sb-ext:run-program "/usr/bin/env"
                      (list (format nil "DISPLAY=~A" x11-display)
                            "build/x11-bridge-client")
                      :wait nil :input nil :output :stream :error :output))

(defun parse-int-tokens (line prefix)
  (when (and (>= (length line) (length prefix))
             (string= prefix line :end2 (length prefix)))
    (let ((pos (length prefix))
          (vals nil))
      (loop
        (multiple-value-bind (v next)
            (parse-integer line :start pos :junk-allowed t)
          (unless v (return (nreverse vals)))
          (push v vals)
          (setf pos next))))))

(defun drain-stream-lines (stream)
  (let ((lines nil))
    (when stream
      (loop while (listen stream)
            for line = (read-line stream nil nil)
            while line
            do (push line lines)))
    (nreverse lines)))

(defun spawn-wl-client (wayland-display &optional (title "Phase C Bridged Wayland Client") extra-args)
  (sb-ext:run-program "/usr/bin/env"
                      (append (list (format nil "WAYLAND_DISPLAY=~A" wayland-display)
                                    "build/wl-bridge-client" title)
                              extra-args)
                      :wait nil :input nil :output :stream :error nil))

(defun stop-proc (proc)
  (when proc
    (ignore-errors
      (when (sb-ext:process-alive-p proc)
        (sb-ext:process-kill proc 9))
      (sb-ext:process-wait proc nil)
      (sb-ext:process-close proc))))

(defun sample-region-rgb (session x y)
  (let* ((be (session-backend session))
         (eng (session-engine session)))
    (multiple-value-bind (buf w h) (backend-capture-rgba be (engine-output-id eng))
      (when (and buf (>= x 0) (< x w) (>= y 0) (< y h))
        (let ((off (* 4 (+ x (* y w)))))
          (values (aref buf off) (aref buf (+ off 1)) (aref buf (+ off 2))))))))

(format t "~&=== Generix Phase C Out-of-Process Wayland/X11 Bridge Tests ===~%")

;; 1. Verify libhal_kms.so STILL has ZERO Wayland / wlroots linkage!
(let* ((ldd-out (run-shell-stdout "ldd" '("build/libhal_kms.so")))
       (has-wl (or (search "wayland" ldd-out :test #'char-equal)
                   (search "wlroots" ldd-out :test #'char-equal))))
  (check (and (plusp (length ldd-out)) (not has-wl))
         "build/libhal_kms.so STILL links ZERO libwayland / libwlroots libraries"))

;; 2. Docstrings for new Phase C exported symbols
(dolist (sym '(generix.hal:backend-bridge-socket
               generix.session:start-wl-bridge
               generix.session:stop-wl-bridge
               generix.session:wl-bridge-running-p
               generix.session:toggle-wl-bridge))
  (let ((doc (documentation sym 'function)))
    (check (and (stringp doc) (plusp (length doc)))
           "Exported symbol ~A carries a non-empty docstring" sym)))

;; 3. Boot live headless libhal_kms.so session + GPU-UI + out-of-process generix-wl-bridge
(ensure-directories-exist "build/")
(with-temp-dir (home "phase-c-test-" :in "build/")
  (let* ((wb:*notes-dir* (merge-pathnames "notes/" home))
         (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
         (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
         (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
         (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
         (wb::*workbench-pins-loaded-path* :unloaded)
         (wb:*switchyard-notes-provider* nil)
         (generix.switchyard-app::*next-poll* most-positive-fixnum)
         (generix.ai-quota::*next-check* most-positive-fixnum))
    (ensure-directories-exist wb:*notes-dir*)
    (ensure-directories-exist wb:*notes-outbox-dir*)
    (let ((session (make-workspace-session :backend :kms
                                           :nested-p nil
                                           :headless-p t
                                           :width 1280 :height 800
                                           :launch-listener-p nil
                                           :launch-inspector-p nil))
          (client-proc nil)
          (client2-proc nil))
      (unwind-protect
           (let* ((be (session-backend session))
                  (eng (session-engine session)))
             (check (plusp (length (backend-bridge-socket be)))
                    "libhal_kms.so exposes Unix SEQPACKET bridge socket (~A)"
                    (backend-bridge-socket be))

             ;; Open Super-Workbench and enable Tier 0 GPU-UI + Phase A.2 materials
             (let ((wb-win (invoke-command 'open-workbench nil)))
               (pump session 6 8)
               (switch-theme :litho-stone)
               (setf (setting-value :gpu-ui) t
                     generix.gpu-ui:*gpu-ui-enabled-p* t
                     (setting-value :gpu-ui-materials) :rich
                     (native-window-dirty-p wb-win) t)
               (pump session 8 8)
               (check (eq :tier0-shared (generix.windows::%native-window-gpu-mode wb-win))
                      "Workbench running in Tier 0 GPU-UI :TIER0-SHARED on libhal_kms.so (mode=~S avail=~S)"
                      (generix.windows::%native-window-gpu-mode wb-win)
                      (generix.gpu-ui:gpu-ui-tier0-available-p be))

               ;; Start out-of-process generix-wl-bridge
               (let ((wl-disp (start-wl-bridge :session session :xwayland-p nil)))
                 (check (and (wl-bridge-running-p session)
                             (stringp wl-disp)
                             (>= (length wl-disp) 8)
                             (string= "wayland-" wl-disp :end2 8))
                        "Out-of-process generix-wl-bridge started cleanly (WAYLAND_DISPLAY=~S)" wl-disp)
                 (check (string= wl-disp (or (sb-ext:posix-getenv "WAYLAND_DISPLAY") ""))
                        "start-wl-bridge exports WAYLAND_DISPLAY into SBCL process env (~S)"
                        (sb-ext:posix-getenv "WAYLAND_DISPLAY"))

                 ;; 4. Launch real libwayland-client GUI app against generix-wl-bridge
                 (setf client-proc (spawn-wl-client wl-disp "Phase C Bridged Wayland Client"))
                 (let ((fe nil))
                   (loop repeat 40
                         do (session-step session :timeout-ms 15)
                            (setf fe (find-foreign-entry eng))
                         until fe)
                   (check (not (null fe))
                          "Real Wayland client mapped cleanly across bridge into Generix BSP")
                   (when fe
                     (check (string= "generix.phase-c-client" (surface-entry-app-id fe))
                            "Bridged surface app_id preserved (~S)" (surface-entry-app-id fe))
                     (check (string= "Phase C Bridged Wayland Client" (surface-entry-title fe))
                            "Bridged surface title preserved (~S)" (surface-entry-title fe))

                     ;; Let BSP configure + client repaint + window springs settle
                     (loop repeat 40 do (session-step session :timeout-ms 12))
                     (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                       (check (some (lambda (l) (search "EVENT:CONFIGURED" l)) lines)
                              "Real Wayland client received Generix BSP configure (lines=~S)" lines)
                       (check (some (lambda (l) (search "EVENT:GLOBAL wp_fractional_scale_manager_v1" l)) lines)
                              "Bridge advertises wp_fractional_scale_manager_v1")
                       (check (some (lambda (l) (search "EVENT:GLOBAL zwp_primary_selection_device_manager_v1" l)) lines)
                              "Bridge advertises zwp_primary_selection_device_manager_v1")
                       (check (some (lambda (l) (search "EVENT:GLOBAL wp_cursor_shape_manager_v1" l)) lines)
                              "Bridge advertises wp_cursor_shape_manager_v1")
                       (check (some (lambda (l) (search "EVENT:GLOBAL zxdg_output_manager_v1" l)) lines)
                              "Bridge advertises zxdg_output_manager_v1"))

                     ;; Capture visual PNG of Super-Workbench (GPU-UI) tiled beside real Wayland client!
                     (capture-session-png session "build/phase-c-tiled-wayland.png")

                     ;; Verify foreign surface center badge rendered gold (#xE8B44C) before click!
                     (let* ((fx (round (+ (surface-entry-x fe) (* 0.5f0 (surface-entry-width fe)))))
                            (fy (round (+ (surface-entry-y fe) (* 0.5f0 (surface-entry-height fe))))))
                       (multiple-value-bind (r0 g0 b0) (sample-region-rgb session fx fy)
                         (check (and r0 (> r0 180) (> g0 140) (< b0 110))
                                "Bridged Wayland surface center badge rendered warm gold RGB=(~D,~D,~D)"
                                r0 g0 b0))

                       ;; 5. End-to-end input round-trip: pointer motion + click inside foreign window!
                       (hal-inject-pointer-motion be (float fx 1.0f0) (float fy 1.0f0))
                       (pump session 4 10)
                       (hal-inject-pointer-button be 272 1 0)
                       (pump session 4 10)
                       (hal-inject-pointer-button be 272 0 0)
                       (pump session 12 15)

                       (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                         (check (some (lambda (l) (search "EVENT:POINTER_BUTTON 272 1" l)) lines)
                                "Pointer click forwarded end-to-end across bridge to Wayland client"))

                       ;; Capture post-click PNG & verify badge flipped to bright emerald green (#x4EE896)!
                       (capture-session-png session "build/phase-c-clicked-wayland.png")
                       (multiple-value-bind (r1 g1 b1) (sample-region-rgb session fx fy)
                         (check (and g1 (< r1 110) (> g1 190) (> b1 120))
                                "Wayland client repainted live emerald badge after click RGB=(~D,~D,~D)"
                                r1 g1 b1))

                       ;; 5a2. End-to-end scroll wheel (v120), touchpad finger scroll + axis_stop,
                       ;;      and paired button release when dragging outside the window!
                       (let ((inject-axis (sb-sys:find-dynamic-foreign-symbol-address "hal_kms_inject_pointer_axis")))
                         (check (not (null inject-axis))
                                "libhal_kms.so exports hal_kms_inject_pointer_axis for scroll verification")
                         (when inject-axis
                           (flet ((send-axis (src disc dx dy)
                                    (sb-alien:alien-funcall
                                     (sb-alien:sap-alien (sb-sys:int-sap inject-axis)
                                                         (function sb-alien:void
                                                                   sb-sys:system-area-pointer
                                                                   (sb-alien:unsigned 32)
                                                                   (sb-alien:signed 32)
                                                                   sb-alien:single-float
                                                                   sb-alien:single-float))
                                     (generix.hal:c-hal-backend-ctx be)
                                     src disc (float dx 1.0f0) (float dy 1.0f0))))
                             ;; Wheel detent (v120 = 120, source = 0 | KMS_AXIS_FLAG_V120)
                             (send-axis (logior 0 (ash 1 8)) 120 0.0f0 15.0f0)
                             (pump session 8 12)
                             (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                               (check (and (some (lambda (l) (search "EVENT:POINTER_AXIS 0 15.0" l)) lines)
                                           (some (lambda (l) (search "EVENT:POINTER_AXIS_DISCRETE 0 1" l)) lines))
                                      "Mouse wheel scroll (v120) forwarded end-to-end to Wayland client (lines=~S)" lines))
                             ;; Touchpad finger scroll + axis_stop (source = 1, then 1 | KMS_AXIS_FLAG_STOP_V)
                             (send-axis 1 0 0.0f0 8.5f0)
                             (send-axis (logior 1 (ash 1 9)) 0 0.0f0 0.0f0)
                             (pump session 8 12)
                             (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                               (check (and (some (lambda (l) (search "EVENT:POINTER_AXIS 0 8.5" l)) lines)
                                           (some (lambda (l) (search "EVENT:POINTER_AXIS_STOP 0" l)) lines))
                                      "Touchpad finger scroll + axis_stop forwarded end-to-end (lines=~S)" lines)))))

                       ;; Press inside foreign window, drag OUTSIDE (x=10, y=10), release -> must still pair release!
                       (hal-inject-pointer-motion be (float fx 1.0f0) (float fy 1.0f0))
                       (pump session 3 10)
                       (hal-inject-pointer-button be 272 1 0)
                       (pump session 3 10)
                       (hal-inject-pointer-motion be 10.0f0 10.0f0)
                       (pump session 3 10)
                       (hal-inject-pointer-button be 272 0 0)
                       (pump session 8 12)
                       (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                         (check (and (some (lambda (l) (search "EVENT:POINTER_BUTTON 272 1" l)) lines)
                                     (some (lambda (l) (search "EVENT:POINTER_BUTTON 272 0" l)) lines))
                                "Button press->drag-outside->release stays paired cleanly (lines=~S)" lines))
                       ;; Move back inside so subsequent tests have pointer over foreign window
                       (hal-inject-pointer-motion be (float fx 1.0f0) (float fy 1.0f0))
                       (pump session 3 10)

                       ;; Keyboard forwarding check
                       (backend-focus-surface be 1 (surface-entry-id fe))
                       (pump session 3 10)
                       (hal-inject-key be 30 #x61 0 1) ; evdev KEY_A pressed
                       (hal-inject-key be 30 #x61 0 0) ; evdev KEY_A released
                       (pump session 8 12)
                       (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                         (check (some (lambda (l) (search "EVENT:KEY 30 1" l)) lines)
                                "Keyboard event forwarded end-to-end across bridge to Wayland client"))

                       ;; 5b. Live XKB repeat + XWayland scale + Binary MIME clipboard (image/png) forwarding!
                       (check (and (zerop (backend-set-xwayland-scale be 1))
                                   (= 1 (backend-get-xwayland-scale be)))
                              "XWayland scale policy round-trip + bridge forward works")
                       (backend-set-keyboard-repeat be 48 190)
                       (pump session 6 10)
                       (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                         (check (some (lambda (l) (search "EVENT:REPEAT_INFO 48 190" l)) lines)
                                "Live keyboard repeat rate/delay forwarded across bridge (lines=~S)" lines))

                       (let ((png-hdr (make-array 8 :element-type '(unsigned-byte 8)
                                                    :initial-contents '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A))))
                         (backend-clipboard-set-data be "image/png" png-hdr)
                         (pump session 8 12)
                         (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                           (check (some (lambda (l) (search "EVENT:CLIP_BYTES 8 89504e47" l)) lines)
                                  "Binary MIME clipboard (image/png) forwarded via memfd SCM_RIGHTS (lines=~S)" lines)))

                       ;; 5b2. External clipboard watch/take history (Wayland client -> bridge -> KMS)!
                       (let ((ext-buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
                         (check (backend-watch-external-clipboard be t)
                                "KMS backend-watch-external-clipboard enables cleanly")
                         (check (zerop (backend-take-external-clipboard be ext-buf))
                                "KMS external clipboard history starts empty")
                         (hal-inject-key be 46 #x63 0 1) ; KEY_C: client publishes "bridge-external-clip-ok"
                         (hal-inject-key be 46 #x63 0 0)
                         (pump session 10 15)
                         (let* ((n (backend-take-external-clipboard be ext-buf))
                                (ext-txt (when (> n 0)
                                           (sb-ext:octets-to-string ext-buf :end n :external-format :utf-8))))
                           (check (string= "bridge-external-clip-ok" (or ext-txt ""))
                                  "External Wayland client clipboard captured via backend-take-external-clipboard (~S)"
                                  ext-txt))
                         (check (zerop (backend-take-external-clipboard be ext-buf))
                                "External clipboard entry consumed cleanly on take")
                         (backend-watch-external-clipboard be nil))

                       ;; 5c. Wayland xdg_popup context menu compositing + priority hit-testing!
                       ;; Right-click (BTN_RIGHT = 273) on bridged window to open 180x110 popup at +(40,40)
                       (hal-inject-pointer-motion be (float fx 1.0f0) (float fy 1.0f0))
                       (pump session 3 10)
                       (hal-inject-pointer-button be 273 1 0)
                       (pump session 3 10)
                       (hal-inject-pointer-button be 273 0 0)
                       (pump session 14 15)
                       (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                         (check (some (lambda (l) (search "EVENT:POPUP_MAPPED" l)) lines)
                                "Right-click opened real Wayland xdg_popup context menu (lines=~S)" lines))
                       (capture-session-png session "build/phase-c-xdg-popup.png")

                       ;; Verify popup center (parent + (40+90, 40+55) = +(130, 95)) rendered bright cyan (#x30E8E8)
                       (let* ((px (round (+ (surface-entry-x fe) 130.0f0)))
                              (py (round (+ (surface-entry-y fe) 95.0f0))))
                         (multiple-value-bind (pr pg pb) (sample-region-rgb session px py)
                           (check (and pr (< pr 90) (> pg 190) (> pb 190))
                                  "xdg_popup composited above tiled window with crisp cyan center RGB=(~D,~D,~D)"
                                  pr pg pb))
                         ;; Move pointer into popup & left-click -> hit-test reaches popup FIRST and dismisses it!
                         (hal-inject-pointer-motion be (float px 1.0f0) (float py 1.0f0))
                         (pump session 4 10)
                         (hal-inject-pointer-button be 272 1 0)
                         (pump session 3 10)
                         (hal-inject-pointer-button be 272 0 0)
                         (pump session 12 12)
                         (let ((lines (drain-stream-lines (sb-ext:process-output client-proc))))
                           (check (and (some (lambda (l) (search "EVENT:POPUP_CLICKED" l)) lines)
                                       (some (lambda (l) (search "EVENT:POPUP_UNMAPPED" l)) lines))
                                  "Pointer hit-test reached xdg_popup above window & dismissed it cleanly (lines=~S)"
                                  lines))))))

                 ;; 6. FAULT-ISOLATION CRASH TEST: SIGKILL (-9) generix-wl-bridge mid-session!
                 (let ((bproc (generix.session::%session-wl-bridge-process session)))
                   (check (and bproc (sb-ext:process-alive-p bproc))
                          "Bridge process alive before SIGKILL fault injection")
                   (sb-ext:process-kill bproc 9)
                   (sb-ext:process-wait bproc nil)
                   (loop repeat 25
                         do (session-step session :timeout-ms 10)
                         until (null (find-foreign-entry eng)))
                   (check (null (find-foreign-entry eng))
                          "SIGKILL on generix-wl-bridge cleanly unmapped foreign surface without killing Generix!")
                   (check (and (session-running-p session)
                               (native-window-live-p wb-win)
                               (zerop (session-fault-count session)))
                          "Generix desktop + Super-Workbench survived bridge SIGKILL with 0 faults")
                   (stop-proc client-proc)
                   (setf client-proc nil))

                 ;; 7. Clean bridge restart & reconnect on the SAME live libhal_kms.so session!
                 ;; Also test CSD geometry cropping (26px shadow margin) + child wl_subsurface compositing + pointer routing!
                 (let ((wl-disp2 (start-wl-bridge :session session :xwayland-p nil)))
                   (check (and (wl-bridge-running-p session) (stringp wl-disp2))
                          "Fresh generix-wl-bridge reconnected cleanly to same live KMS session (~S)" wl-disp2)
                   (setf client2-proc (spawn-wl-client wl-disp2 "CSD Subsurface Client" '("--csd-subsurface")))
                   (let ((fe2 nil))
                     (loop repeat 40
                           do (session-step session :timeout-ms 15)
                              (setf fe2 (find-foreign-entry eng))
                           until fe2)
                     (check (not (null fe2))
                            "Second Wayland client (CSD + wl_subsurface) mapped cleanly after bridge restart")
                     (when fe2
                       (loop repeat 35 do (session-step session :timeout-ms 12))
                       ;; Verify vivid orange subsurface (#xFF7820) composited at +(40+60, 40+40) = +(100, 80)
                       ;; inside the cropped window (26px CSD transparent shadow stripped!)
                       (let* ((sx (round (+ (surface-entry-x fe2) 100.0f0)))
                              (sy (round (+ (surface-entry-y fe2) 80.0f0))))
                         (multiple-value-bind (sr sg sb) (sample-region-rgb session sx sy)
                           (check (and sr (> sr 210) (> sg 90) (< sg 155) (< sb 70))
                                  "CSD geometry cropped & child wl_subsurface composited vivid orange RGB=(~D,~D,~D)"
                                  sr sg sb))
                         ;; Click directly on the child wl_subsurface -> verify wlr_surface_surface_at hit!
                         (hal-inject-pointer-motion be (float sx 1.0f0) (float sy 1.0f0))
                         (pump session 4 10)
                         (hal-inject-pointer-button be 272 1 0)
                         (pump session 3 10)
                         (hal-inject-pointer-button be 272 0 0)
                         (pump session 10 12)
                         (let ((lines (drain-stream-lines (sb-ext:process-output client2-proc))))
                           (check (some (lambda (l) (search "EVENT:SUBSURFACE_CLICKED" l)) lines)
                                  "Pointer routed with CSD offset into child wl_subsurface (lines=~S)" lines)))
                       ;; Clean close via backend-close-surface -> xdg_toplevel_send_close
                       (backend-close-surface be (surface-entry-id fe2))
                       (loop repeat 30
                             do (session-step session :timeout-ms 15)
                             until (null (find-foreign-entry eng)))
                       (let ((lines (drain-stream-lines (sb-ext:process-output client2-proc))))
                         (check (and (null (find-foreign-entry eng))
                                     (some (lambda (l) (search "EVENT:CLOSED" l)) lines))
                                "backend-close-surface cleanly closed bridged Wayland client")))
                     (stop-proc client2-proc)
                     (setf client2-proc nil)))

                 ;; 8. Strict 0 B steady-state idle gate WITH live bridge connected!
                 (generix.motion:motion-clear-all)
                 (generix.notifications:dismiss-notification :all)
                 (generix.litho-overlays:dismiss-hover-peek)
                 (generix.litho-overlays:hide-ui-tooltip)
                 (setf (generix.session::next-widget-poll session) most-positive-fixnum
                       generix.ai-quota::*next-check* most-positive-fixnum)
                 (loop repeat 80
                       while (engine-window-springs-active-p eng)
                       do (session-step session :timeout-ms 8))
                 (dotimes (i 16) (session-step session :timeout-ms 0))
                 (sleep 0.1)
                 (dotimes (i 4) (session-step session :timeout-ms 0))
                 (sb-ext:gc :full t)
                 (let ((fp (session-front-panel session)))
                   (when fp
                     (setf (generix.front-panel::lambda-pulse-until fp) 0)
                     (generix.front-panel::update-lambda-led fp)))
                 (dotimes (i 2) (session-step session :timeout-ms 0))
                 ;; Read the commit counter before the byte baseline: that call allocates
                 ;; (784 B the first time), and it is the test's own cost, not the idle
                 ;; loop's. SETTLED-HEAP-BYTES makes both readings exact.
                 (let* ((c0 (backend-commit-count be))
                        (b0 (settled-heap-bytes)))
                   (dotimes (i 4096) (session-step session :timeout-ms 0))
                   (let* ((consed (- (settled-heap-bytes) b0))
                          (commits (- (backend-commit-count be) c0)))
                     (check (zerop consed)
                            "Strict 0 B idle gate across 4,096 steps WITH live bridge (consed=~D B)" consed)
                     (check (zerop commits)
                            "Zero redundant frame commits while idle WITH live bridge (commits=~D)" commits)))

                 (stop-wl-bridge session)
                 (check (not (wl-bridge-running-p session))
                        "stop-wl-bridge shuts down out-of-process bridge cleanly")

                 ;; 9. Live XWayland rootless parity test (overlapping Steam Main + Properties,
                 ;;    authoritative X11 root coordinates, background configure non-focus-steal,
                 ;;    override-redirect popup + set_geometry, and 2.0x HiDPI :native scaling!)
                 (when (and (probe-file "build/x11-bridge-client")
                            (or (probe-file "/usr/bin/Xwayland")
                                (probe-file "/usr/sbin/Xwayland")))
                   (let ((x11-proc nil))
                     (unwind-protect
                          (progn
                            (backend-set-xwayland-scale be 0)
                            (start-wl-bridge :session session :xwayland-p t)
                            (let ((xdisp (or (sb-ext:posix-getenv "DISPLAY") "")))
                              (check (and (wl-bridge-running-p session)
                                          (plusp (length xdisp))
                                          (char= #\: (char xdisp 0)))
                                     "Out-of-process bridge launched with XWayland enabled (DISPLAY=~S)" xdisp)
                              (when (plusp (length xdisp))
                                (setf x11-proc (spawn-x11-client xdisp))
                                (let ((win-a nil) (win-b nil))
                                  (loop repeat 120
                                        do (session-step session :timeout-ms 20)
                                           (setf win-a (find-foreign-entry eng "Steam Main")
                                                 win-b (find-foreign-entry eng "Steam Properties"))
                                        until (and win-a win-b))
                                  (check (and (not (null win-a)) (not (null win-b)))
                                         "Live XWayland mapped both Steam Main and transient Steam Properties (win-a=~A win-b=~A all=~S x11=~S)"
                                         (and win-a (surface-entry-title win-a))
                                         (and win-b (surface-entry-title win-b))
                                         (loop for e across (generix.tier1::engine-surfaces eng)
                                               when (and e (surface-entry-active-p e) (null (surface-entry-peer e)))
                                                 collect (list (surface-entry-app-id e) (surface-entry-title e)
                                                               (surface-entry-x e) (surface-entry-y e)
                                                               (surface-entry-width e) (surface-entry-height e)))
                                         (when (not (and win-a win-b))
                                           (drain-stream-lines (sb-ext:process-output x11-proc))))
                                  (when (and win-a win-b)
                                    ;; Let BSP + floating transient layout, X11 positions, and springs settle
                                    (loop repeat 60 do (session-step session :timeout-ms 15))
                                    (let* ((ix (generix.tier1::engine-foreign-inset-x eng))
                                           (itop (generix.tier1::engine-foreign-inset-top eng))
                                           (ibot (generix.tier1::engine-foreign-inset-bottom eng))
                                           (lines (drain-stream-lines (sb-ext:process-output x11-proc)))
                                           (last-a (find-if (lambda (l) (search "EVENT:WIN_A_GEOM " l)) lines :from-end t))
                                           (last-b (find-if (lambda (l) (search "EVENT:WIN_B_GEOM " l)) lines :from-end t))
                                           (ga (and last-a (parse-int-tokens last-a "EVENT:WIN_A_GEOM ")))
                                           (gb (and last-b (parse-int-tokens last-b "EVENT:WIN_B_GEOM ")))
                                           (ax (round (+ (surface-entry-x win-a) ix)))
                                           (ay (round (+ (surface-entry-y win-a) itop)))
                                           (bx (round (+ (surface-entry-x win-b) ix)))
                                           (by (round (+ (surface-entry-y win-b) itop))))
                                      (check (and ga gb
                                                  (<= (abs (- (first ga) ax)) 4)
                                                  (<= (abs (- (second ga) ay)) 4)
                                                  (<= (abs (- (first gb) bx)) 4)
                                                  (<= (abs (- (second gb) by)) 4))
                                             "XWayland windows receive authoritative desktop root coords A=~S(~D,~D) B=~S(~D,~D)"
                                             ga ax ay gb bx by)

                                      ;; Focus Properties, then send a background configure on Steam Main -> must NOT steal focus!
                                      (backend-focus-surface be 1 (surface-entry-id win-b))
                                      (pump session 8 15)
                                      (drain-stream-lines (sb-ext:process-output x11-proc))
                                      (backend-configure-surface be (surface-entry-id win-a)
                                                                 (max 32 (round (- (surface-entry-width win-a) (* 2 ix))))
                                                                 (max 32 (round (- (surface-entry-height win-a) itop ibot)))
                                                                 1)
                                      (pump session 10 15)
                                      (let ((lines (drain-stream-lines (sb-ext:process-output x11-proc))))
                                        (check (not (some (lambda (l) (search "EVENT:WIN_A_FOCUS_IN" l)) lines))
                                               "Background XWayland configure on Steam Main does NOT steal X11 focus (lines=~S)" lines))

                                      ;; Click exact content center of overlapping Steam Properties -> must hit B (NOT A!) at exact local center!
                                      (let* ((bcx (float (+ (surface-entry-x win-b) ix) 1.0f0))
                                             (bcy (float (+ (surface-entry-y win-b) itop) 1.0f0))
                                             (bcw (float (max 32 (- (surface-entry-width win-b) (* 2 ix))) 1.0f0))
                                             (bch (float (max 32 (- (surface-entry-height win-b) itop ibot)) 1.0f0))
                                             (cx (round (+ bcx (* 0.5f0 bcw))))
                                             (cy (round (+ bcy (* 0.5f0 bch)))))
                                        (hal-inject-pointer-motion be (float cx 1.0f0) (float cy 1.0f0))
                                        (pump session 5 12)
                                        (hal-inject-pointer-button be 272 1 0)
                                        (pump session 4 12)
                                        (hal-inject-pointer-button be 272 0 0)
                                        (pump session 12 15)
                                        (let* ((lines (drain-stream-lines (sb-ext:process-output x11-proc)))
                                               (click-b (find-if (lambda (l) (search "EVENT:WIN_B_CLICK 1 " l)) lines :from-end t))
                                               (click-a (find-if (lambda (l) (search "EVENT:WIN_A_CLICK " l)) lines))
                                               (toks (and click-b (parse-int-tokens click-b "EVENT:WIN_B_CLICK "))))
                                          (check (and (not (null click-b)) (null click-a)
                                                      (<= (abs (- (second toks) (round (* 0.5f0 bcw)))) 4)
                                                      (<= (abs (- (third toks) (round (* 0.5f0 bch)))) 4))
                                                 "Click on overlapping Steam Properties hit B (not A) at exact center (toks=~S expect=(~D,~D))"
                                                 toks (round (* 0.5f0 bcw)) (round (* 0.5f0 bch))))

                                        ;; Right-click Properties -> opens override-redirect X11 popup moved to content+(40,40), click it!
                                        (hal-inject-pointer-button be 273 1 0)
                                        (pump session 4 12)
                                        (hal-inject-pointer-button be 273 0 0)
                                        (pump session 16 15)
                                        (let ((lines (drain-stream-lines (sb-ext:process-output x11-proc))))
                                          (check (some (lambda (l) (search "EVENT:POPUP_MAPPED " l)) lines)
                                                 "Right-click spawned & moved XWayland override-redirect popup (lines=~S)" lines))
                                        (let ((px (+ bcx 40.0f0 80.0f0))
                                              (py (+ bcy 40.0f0 45.0f0)))
                                          (hal-inject-pointer-motion be px py)
                                          (pump session 5 12)
                                          (hal-inject-pointer-button be 272 1 0)
                                          (pump session 4 12)
                                          (hal-inject-pointer-button be 272 0 0)
                                          (pump session 14 15)
                                          (let ((lines (drain-stream-lines (sb-ext:process-output x11-proc))))
                                            (check (and (some (lambda (l) (search "EVENT:POPUP_CLICK 1 " l)) lines)
                                                        (some (lambda (l) (search "EVENT:POPUP_UNMAPPED" l)) lines))
                                                   "Click landed on moved XWayland override-redirect popup & dismissed it (lines=~S)" lines))))

                                      ;; Switch output to 2560x1600 @ 2.0x HiDPI (logical 1280x800) + :native XWayland scaling!
                                      (let ((out-id (engine-output-id eng))
                                            (prev-xw-mode (setting-value :xwayland-scaling)))
                                        (setf (setting-value :xwayland-scaling :by :test) :native)
                                        (backend-apply-output-config
                                         be (list (list :id out-id :enabled t :x 0 :y 0
                                                        :width 2560 :height 1600 :refresh-mhz 60000
                                                        :scale 2.0f0 :transform 0)))
                                        (loop repeat 45 do (session-step session :timeout-ms 15))
                                        (drain-stream-lines (sb-ext:process-output x11-proc))
                                        (let* ((bcx2 (float (+ (surface-entry-x win-b) ix) 1.0f0))
                                               (bcy2 (float (+ (surface-entry-y win-b) itop) 1.0f0))
                                               (bcw2 (float (max 32 (- (surface-entry-width win-b) (* 2 ix))) 1.0f0))
                                               (bch2 (float (max 32 (- (surface-entry-height win-b) itop ibot)) 1.0f0))
                                               (cx2 (+ bcx2 (* 0.5f0 bcw2)))
                                               (cy2 (+ bcy2 (* 0.5f0 bch2))))
                                          (hal-inject-pointer-motion be cx2 cy2)
                                          (pump session 6 12)
                                          (hal-inject-pointer-button be 272 1 0)
                                          (pump session 4 12)
                                          (hal-inject-pointer-button be 272 0 0)
                                          (pump session 14 15)
                                          (let* ((lines (drain-stream-lines (sb-ext:process-output x11-proc)))
                                                 (click-b (find-if (lambda (l) (search "EVENT:WIN_B_CLICK 1 " l)) lines :from-end t))
                                                 (toks (and click-b (parse-int-tokens click-b "EVENT:WIN_B_CLICK ")))
                                                 (exp-x (round (* 2.0f0 (* 0.5f0 bcw2))))
                                                 (exp-y (round (* 2.0f0 (* 0.5f0 bch2)))))
                                            (check (and (not (null click-b))
                                                        (<= (abs (- (second toks) exp-x)) 8)
                                                        (<= (abs (- (third toks) exp-y)) 8))
                                                   "2.0x HiDPI :native XWayland click lands at 2x scaled local center (toks=~S expect=(~D,~D))"
                                                   toks exp-x exp-y)))
                                        ;; Restore 1.0x output scale and previous :xwayland-scaling setting
                                        (setf (setting-value :xwayland-scaling :by :test) prev-xw-mode)
                                        (backend-apply-output-config
                                         be (list (list :id out-id :enabled t :x 0 :y 0
                                                        :width 1280 :height 800 :refresh-mhz 60000
                                                        :scale 1.0f0 :transform 0)))
                                        (pump session 10 10)))))))
                       (stop-proc x11-proc)
                       (stop-wl-bridge session))))))))
        (stop-proc client-proc)
        (stop-proc client2-proc)
        (destroy-desktop-session session)
        (gpu:gpu-ui-shutdown)))))

(format t "~&=== Phase C Bridge Results: ~D passed, ~D failed ===~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
