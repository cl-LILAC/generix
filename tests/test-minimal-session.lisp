;;;; Generix --minimal thin WM session + cadrlet cockpit integration tests.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-minimal-session.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.minimal-session-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.session #:generix.test-helpers))
(in-package #:generix.minimal-session-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun register-mock-foreign-surface (eng sid app-id title activity)
  "Register a synthetic active foreign surface in ENG for headless compositor tests."
  (let* ((idx (engine-surface-count eng))
         (e (engine-surface-at eng idx)))
    (setf (surface-entry-id e) sid
          (surface-entry-kind e) :foreign
          (surface-entry-active-p e) t
          (surface-entry-floating-p e) nil
          (surface-entry-app-id e) app-id
          (surface-entry-title e) title
          (surface-entry-activity e) activity
          (surface-entry-output-id e) (engine-output-id eng)
          (surface-entry-x e) 0
          (surface-entry-y e) 0
          (surface-entry-width e) (engine-output-width eng)
          (surface-entry-height e) (engine-output-height eng)
          (surface-entry-chrome-texture-id e) +hal-handle-null+
          (engine-surface-count eng) (1+ idx)
          (engine-focused-surface-id eng) sid)
    (engine-reconfigure-surfaces eng)
    (engine-mark-dirty eng)
    e))

(defun remove-mock-foreign-surface (eng sid)
  (engine-unregister-window eng sid))

(defun pump (session &optional (n 6))
  (dotimes (i n)
    (session-step session :timeout-ms 0)))

(defun run-minimal-session-tests ()
  ;; 1. Exported symbol docstrings & keymap binding
  (check "New exported minimal-session symbols all carry docstrings"
    (and (stringp (documentation 'generix.theme:*minimal-session-p* 'variable))
         (stringp (documentation #'session-minimal-p 'function))
         (stringp (documentation #'session-cadrlet-app-id 'function))
         (stringp (documentation '*cadrlet-launch-command* 'variable))
         (stringp (documentation #'cadrlet-command-argv 'function))
         (stringp (documentation #'focus-or-spawn-cadrlet 'function))))

  (check "Super+c (#x40 #x63) is bound to FOCUS-OR-SPAWN-CADRLET in global WM keymap"
    (eq 'focus-or-spawn-cadrlet (lookup-key *global-keymap* #x40 #x63)))

  (let ((*cadrlet-launch-command* '("/usr/bin/foot" "-a" "cadrlet" "-F" "/usr/local/bin/cadrlet")))
    (check "cadrlet-command-argv honors *cadrlet-launch-command* override"
      (equal '("/usr/bin/foot" "-a" "cadrlet" "-F" "/usr/local/bin/cadrlet")
             (cadrlet-command-argv))))

  (let ((*cadrlet-launch-command* nil))
    (let ((argv (cadrlet-command-argv :app-id "cadrlet")))
      (check "cadrlet-command-argv builds foot -a cadrlet -F command"
        (and (listp argv)
             (>= (length argv) 4)
             (string= "-a" (second argv))
             (string= "cadrlet" (third argv))
             (string= "-F" (fourth argv))))))

  ;; 2. Headless minimal workspace session lifecycle & invariants
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so"
                                   :nested-p nil :headless-p t
                                   :width 1280 :height 720
                                   :launch-listener-p t
                                   :launch-inspector-p t
                                   :minimal-p t)))
    (unwind-protect
         (let ((eng (session-engine s))
               (home-act (first (engine-activities (session-engine s))))
               (second-act (second (engine-activities (session-engine s)))))
           (check "Minimal session sets flags, flat chrome finish, 0 gap, 0 foreign insets, and skips auto-launched native apps"
             (and (session-minimal-p s)
                  generix.theme:*minimal-session-p*
                  (eq :flat-motif (theme-chrome-finish))
                  (null (session-native-windows s))
                  (= 0.0f0 (engine-window-gap eng))
                  (= 0 (engine-foreign-inset-x eng))
                  (= 0 (engine-foreign-inset-top eng))
                  (= 0 (engine-foreign-inset-bottom eng))
                  (= +hal-handle-null+ (engine-backdrop-texture eng))
                  (= +hal-handle-null+ (engine-front-panel-texture eng))
                  (= +hal-handle-null+ (engine-subpanel-texture eng))))

           (check "Minimal session disables Litho hover-peek, dwelling, and backdrop shader ticks"
             (and (not (generix.litho-overlays:hover-peek-enabled-p))
                  (not (generix.litho-overlays:litho-overlays-dwelling-p))
                  (not (generix.litho-overlays:sync-litho-overlays s))
                  (not (generix.session::poll-backdrop-shader s))))

           ;; On empty Activity 1 before cadrlet maps, conditional top strip is shown
           (pump s 4)
           (check "Conditional top strip is visible when no cadrlet surface is mapped yet"
             (/= +hal-handle-null+ (engine-top-bar-texture eng)))

           ;; Map cadrlet solo on Activity 1 -> top strip hides and work area is full-bleed
           (register-mock-foreign-surface eng 1001 "cadrlet" "cadrlet" home-act)
           (pump s 4)
           (multiple-value-bind (wx wy ww wh)
               (generix.tier1::output-work-area eng (engine-panel-output eng))
             (declare (ignore wx))
             (check "Solo cadrlet on Activity 1 hides Generix top strip and claims full-bleed 1280x720 work area"
               (and (= +hal-handle-null+ (engine-top-bar-texture eng))
                    (= +hal-handle-null+ (engine-backdrop-texture eng))
                    (= +hal-handle-null+ (engine-front-panel-texture eng))
                    (= 0 wy) (= 1280 ww) (= 720 wh))))

           ;; Strict 0 B steady-state idle allocation gate with solo cadrlet (0 bars)
           (generix.notifications:dismiss-notification :all)
           (sb-ext:gc :full t)
           (pump s 8)
           (dotimes (i 60) (session-step s :timeout-ms 0))
           (let ((commits-before (engine-frame-count eng))
                 (bytes-before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before))
                   (commits (- (engine-frame-count eng) commits-before)))
               (format t "~&Minimal solo-cadrlet 4096 idle steps: ~D B, ~D commits~%" bytes commits)
               (check "Minimal solo-cadrlet 4096 idle steps allocate 0 B with 0 commits"
                 (and (zerop bytes) (zerop commits)))))

           ;; Tile a second foreign window alongside cadrlet -> top strip reappears
           (register-mock-foreign-surface eng 1002 "foot" "glish" home-act)
           (pump s 4)
           (multiple-value-bind (wx wy ww wh)
               (generix.tier1::output-work-area eng (engine-panel-output eng))
             (declare (ignore wx ww))
             (check "Tiling a companion foot window alongside cadrlet reveals the 24px top strip"
               (and (/= +hal-handle-null+ (engine-top-bar-texture eng))
                    (= 24 wy) (= 696 wh))))

           ;; Strict 0 B idle gate with conditional top strip visible
           (generix.notifications:dismiss-notification :all)
           (sb-ext:gc :full t)
           (pump s 8)
           (dotimes (i 60) (session-step s :timeout-ms 0))
           (let ((commits-before (engine-frame-count eng))
                 (bytes-before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before))
                   (commits (- (engine-frame-count eng) commits-before)))
               (format t "~&Minimal foreign-strip 4096 idle steps: ~D B, ~D commits~%" bytes commits)
               (check "Minimal foreign-strip 4096 idle steps allocate 0 B with 0 commits"
                 (and (zerop bytes) (zerop commits)))))

           ;; Close companion window -> solo cadrlet hides top strip again
           (remove-mock-foreign-surface eng 1002)
           (pump s 4)
           (check "Closing companion window returns cadrlet to solo full-bleed (top strip hidden)"
             (= +hal-handle-null+ (engine-top-bar-texture eng)))

           ;; Switch to Activity 2 -> top strip appears; Super+c focuses cadrlet back on Activity 1
           (engine-set-activity eng second-act)
           (pump s 4)
           (check "Switching to Activity 2 reveals the conditional top strip"
             (and (eq second-act (engine-active-activity eng))
                  (/= +hal-handle-null+ (engine-top-bar-texture eng))))

           (let ((spawned nil))
             (let ((generix.session::*cadrlet-spawn-fn*
                     (lambda (sess argv)
                       (declare (ignore sess))
                       (push argv spawned))))
               (let ((res (focus-or-spawn-cadrlet nil)))
                 (pump s 4)
                 (check "Super+c (focus-or-spawn-cadrlet) focuses existing cadrlet on Activity 1 without respawning"
                   (and (eq :focused res)
                        (null spawned)
                        (eq home-act (engine-active-activity eng))
                        (= 1001 (engine-focused-surface-id eng))
                        (= +hal-handle-null+ (engine-top-bar-texture eng)))))

               ;; Close cadrlet, switch to Activity 2, press Super+c -> switches to Activity 1 and respawns
               (remove-mock-foreign-surface eng 1001)
               (engine-set-activity eng second-act)
               (pump s 4)
               (let ((res (focus-or-spawn-cadrlet nil)))
                 (check "Super+c respawns cadrlet on Activity 1 when no cadrlet surface is live"
                   (and (eq :spawned res)
                        (= 1 (length spawned))
                        (eq home-act (engine-active-activity eng))
                        (string= "cadrlet" (third (first spawned))))))))

           ;; On-demand native app inherits flat chrome and skips hover-triggered full repaints
           (let ((lwin (launch-application 'generix.apps:presentation-listener eng :activity home-act)))
             (push lwin (session-native-windows s))
             (pump s 4)
             (setf (native-window-dirty-p lwin) nil)
             (window-handle-hover lwin eng 40 40)
             (window-handle-hover lwin eng 180 120)
             (check "On-demand native app in --minimal skips hover-triggered full-window repaints"
               (not (native-window-dirty-p lwin)))))
      (destroy-desktop-session s)))

  (check "destroy-desktop-session clears *minimal-session-p* cleanly"
    (null generix.theme:*minimal-session-p*)))

(ensure-directories-exist "build/")
(with-checks ("Generix Minimal Session")
  (run-minimal-session-tests))
(format t "~&Generix Minimal Session checks passed.~%")
