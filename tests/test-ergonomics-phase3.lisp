;;;; Phase 3 Ergonomics Wave test suite:
;;;;   1. GENERIX-USER (:gx) ergonomic desktop scripting facade (~26 verbs, docstrings,
;;;;      package nickname :GX, REPL smoke tests for windows, activities, apps, UI,
;;;;      presentations, clipboard, customization, blueprints, session state)
;;;;   2. Contextual Keymap Cheat-Sheet overlay (Super+/ toggle, live read from *keymaps*,
;;;;      active-window left column + :global-wm right column, instant type-to-filter,
;;;;      scrolling, Esc / outside-click / Activity / lock auto-dismiss, Super+? preserved)
;;;;   3. Dark + Light + Motif headless wlroots captures + 0 B idle allocation gate

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ergonomics-phase3-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.ui #:generix.apps #:generix.keymap-overlay
        #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ag #:generix.agentic)))
(in-package #:generix.ergonomics-phase3-tests)

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 10)))

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 3)))

(defun type-text (session str)
  (loop for ch across str do
    (send-key session (char-code ch) 0)))

(defun click-at (session x y &optional (button 272) (mods 0))
  (hal-inject-pointer-motion (session-backend session) (float x 1f0) (float y 1f0))
  (pump session 2)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend session) button state mods)
    (pump session 2)))

(defun test-exports-and-docstrings ()
  (let* ((gx-pkg (find-package :gx))
         (gu-pkg (find-package :generix-user))
         (gx-missing (wb:audit-exported-docstrings '(:generix-user)))
         (ko-missing (wb:audit-exported-docstrings '(:generix.keymap-overlay)))
         (p3-ses-syms '(session-keymap-overlay open-keymap-overlay close-keymap-overlay toggle-keymap-cheatsheet))
         (ses-missing (remove-if-not (lambda (r) (member (second r) p3-ses-syms))
                                     (wb:audit-exported-docstrings '(:generix.session)))))
    (when (or gx-missing ko-missing ses-missing)
      (format t "~&Missing docstrings: gx=~S ko=~S ses=~S~%" gx-missing ko-missing ses-missing))
    (run-check ":GX nickname resolves to GENERIX-USER and shadows INSPECT without touching CL:INSPECT"
      (and gx-pkg (eq gx-pkg gu-pkg)
           (not (eq 'gx:inspect 'cl:inspect))
           (fboundp 'cl:inspect)
           (fboundp 'gx:inspect)))
    (run-check "All 26 :GX exports, all :GENERIX.KEYMAP-OVERLAY exports, and Phase 3 session exports pass audit-exported-docstrings"
      (and (null gx-missing) (null ko-missing) (null ses-missing)))
    (run-check "KEYMAP-OVERLAY-STATE and KEYMAP-BINDING-ROW are CLOS standard-objects"
      (and (typep (make-keymap-overlay-state) 'standard-object)
           (typep (make-instance 'keymap-binding-row) 'standard-object)))))

(defun test-gx-and-keymap-overlay ()
  (with-temp-dir (dir "ergonomics-p3")
    (let* ((s (make-workspace-session :library "build/libhal_wlroots.so"
                                      :nested-p nil :headless-p t
                                      :width 1280 :height 720 :refresh-hz 60
                                      :launch-listener-p nil :launch-inspector-p nil))
           (eng (session-engine s))
           (orig-theme (theme-name (active-theme)))
           (orig-gap (gx:get-setting :window-gap))
           (snap-path (merge-pathnames "session.sexp" dir))
           (bp-hook-ran nil))
      (unwind-protect
           (progn
             (set-active-theme :litho-charcoal)
             (pump s 4)

             ;; 1. :gx Apps, Windows, Activities, Floating, Shadow Realm
             (let* ((ed-win (gx:open-app :editor))
                    (sh-win (gx:open-app :shell)))
               (pump s 4)
               (run-check "gx:open-app launches Editor and Shell; gx:windows & gx:focused-window reflect live state"
                 (and ed-win sh-win
                      (native-window-live-p ed-win)
                      (native-window-live-p sh-win)
                      (>= (length (gx:windows)) 2)
                      (eq (window-entry sh-win) (gx:focused-window))))

               (gx:focus-window "Editor")
               (pump s 2)
               (run-check "gx:focus-window matches by title substring and focuses Lisp Editor"
                 (eq (window-entry ed-win) (gx:focused-window)))

               (gx:float-window ed-win t :x 60 :y 50 :width 640 :height 420)
               (pump s 2)
               (let ((is-floating (surface-entry-floating-p (window-entry ed-win))))
                 (gx:float-window ed-win nil)
                 (pump s 2)
                 (run-check "gx:float-window sets and clears floating mode with explicit geometry"
                   (and is-floating (not (surface-entry-floating-p (window-entry ed-win))))))

               (gx:park-window sh-win)
               (pump s 2)
               (let ((parked-p (surface-parked-p (window-entry sh-win)))
                     (hidden-from-active (not (member (window-entry sh-win) (gx:windows))))
                     (shown-with-parked (member (window-entry sh-win) (gx:windows :include-parked t))))
                 (gx:recall-window (window-entry sh-win))
                 (pump s 2)
                 (run-check "gx:park-window and gx:recall-window move windows to/from the Shadow Realm"
                   (and parked-p hidden-from-active shown-with-parked
                        (not (surface-parked-p (window-entry sh-win))))))

               ;; Activities
               (let ((acts (gx:activities))
                     (before-act (gx:current-activity)))
                 (gx:switch-activity :web)
                 (pump s 2)
                 (let ((on-web (gx:current-activity)))
                   (gx:switch-activity before-act)
                   (pump s 2)
                   (run-check "gx:activities, gx:current-activity, and gx:switch-activity work live"
                     (and (plusp (length acts))
                          (eq :web on-web)
                          (eq before-act (gx:current-activity))))))

               ;; 2. :gx UI, Notifications, Clipboard, Settings, Presentations
               (gx:set-theme :litho-stone)
               (let ((light-ok (eq :litho-stone (theme-name (active-theme)))))
                 (gx:set-theme :litho-charcoal)
                 (run-check "gx:set-theme switches active desktop theme live" light-ok))

               (gx:notify "Phase 3" "Hello from :gx")
               (let ((notified-p (some (lambda (n) (string= "Phase 3" (generix.notifications:notification-summary n)))
                                       (generix.notifications:list-notifications))))
                 (generix.notifications:dismiss-notification :all)
                 (run-check "gx:notify posts desktop notification toast" notified-p))

               (gx:clip "generix-user-clipboard-test")
               (run-check "gx:clip and gx:paste round-trip text through Wayland clipboard"
                 (string= "generix-user-clipboard-test" (gx:paste)))

               (gx:set-setting :window-gap 16)
               (let ((updated-gap (gx:get-setting :window-gap)))
                 (gx:set-setting :window-gap orig-gap)
                 (run-check "gx:set-setting and gx:get-setting update live typed settings"
                   (= 16 updated-gap)))

               (let ((sample (list :gx-live-obj 123)))
                 (gx:inspect sample)
                 (pump s 2)
                 (gx:splice sample "Sample Obj")
                 (pump s 2)
                 (run-check "gx:inspect and gx:splice wire live objects into Object Inspector and Listener"
                   (and (session-inspector-win s)
                        (eq sample (inspector-app-target (native-window-app (session-inspector-win s))))
                        (session-listener-win s)
                        (search "(%obj" (listener-app-input-buffer (native-window-app (session-listener-win s)))))))
               (when (session-inspector-win s)
                 (invoke-command 'close-window (window-entry (session-inspector-win s))))
               (when (session-listener-win s)
                 (invoke-command 'close-window (window-entry (session-listener-win s))))
               (pump s 3)

               ;; 3. :gx Activity Blueprints & Session State Save/Restore
               (gx:define-activity-blueprint :p3-studio
                 :activity :p3-work
                 :layout :tabbed
                 :apps '(:settings)
                 :post-hook (lambda () (setf bp-hook-ran t))
                 :documentation "Phase 3 smoke blueprint.")
               (gx:apply-blueprint :p3-studio)
               (pump s 3)
               (run-check "gx:define-activity-blueprint and gx:apply-blueprint create/switch activity, set layout, launch app, and run post-hook"
                 (and (eq :p3-work (gx:current-activity))
                      (eq :tabbed (engine-layout-mode eng))
                      bp-hook-ran
                      (session-settings-win s)))
               (gx:switch-activity :dev)
               (pump s 2)

               (gx:save-session-state :path snap-path)
               (run-check "gx:save-session-state writes session.sexp and gx:restore-session-state restores cleanly"
                 (and (probe-file snap-path)
                      (eq s (gx:restore-session-state :path snap-path))))
               (pump s 3)

               ;; 4. Live :gx:bind-key + Super+/ Contextual Keymap Cheat-Sheet Overlay
               ;; Focus Editor so left column shows live Editor/SLIME keymaps!
               (gx:focus-window "Editor")
               (pump s 3)
               (gx:bind-key "Super+Shift+F10" 'open-meta-run :gx-rebind)
               (run-check "gx:bind-key string chord updates *global-keymap* live"
                 (equal '(open-meta-run :gx-rebind t)
                        (multiple-value-list (lookup-key :global-wm #x41 #xFFC7))))

               ;; Super+? still triggers Visual Probe (NOT cheat-sheet)
               (send-key s #x3F #x41)
               (let ((probe-armed *inspection-mode-p*)
                     (ov-closed (not (keymap-overlay-open-p (session-keymap-overlay s)))))
                 (send-key s #xFF1B 0)
                 (run-check "Super+? continues to arm Visual Probe without opening Keymap Cheat-Sheet"
                   (and probe-armed ov-closed (not *inspection-mode-p*))))

               ;; Super+/ opens Contextual Keymap Cheat-Sheet!
               (send-key s #x2F #x40)
               (pump s 4)
               (let ((ov (session-keymap-overlay s)))
                 (run-check "Super+/ opens Contextual Keymap Cheat-Sheet with Editor left column and live :global-wm right column (incl. gx:bind-key)"
                   (and (keymap-overlay-open-p ov)
                        (search "Editor" (keymap-overlay-context-title ov))
                        (plusp (length (keymap-overlay-left-rows ov)))
                        (plusp (length (keymap-overlay-right-rows ov)))
                        (some (lambda (r) (search "F10" (keymap-row-chord r) :test #'char-equal))
                              (keymap-overlay-right-rows ov))))

                 ;; Visual captures: Dark Litho, Light Litho, Motif Indigo
                 (run-check "Captured dark Litho screenshot of Super+/ Keymap Cheat-Sheet"
                   (capture-session-png s "build/p3-keymap-overlay-dark.png"))
                 (set-active-theme :litho-stone)
                 (setf (keymap-overlay-dirty-p ov) t)
                 (pump s 4)
                 (run-check "Captured light Litho screenshot of Super+/ Keymap Cheat-Sheet"
                   (capture-session-png s "build/p3-keymap-overlay-light.png"))
                 (set-active-theme :motif-indigo)
                 (setf (keymap-overlay-dirty-p ov) t)
                 (pump s 4)
                 (run-check "Captured Motif screenshot of Super+/ Keymap Cheat-Sheet"
                   (capture-session-png s "build/p3-keymap-overlay-motif.png"))
                 (set-active-theme :litho-charcoal)
                 (setf (keymap-overlay-dirty-p ov) t)
                 (pump s 3)

                 ;; Instant type-to-filter narrows both columns; BackSpace & Ctrl+U edit/clear filter
                 (let ((all-right (length (keymap-overlay-filtered-right ov))))
                   (type-text s "meta-run")
                   (let ((filtered-right (keymap-overlay-filtered-right ov)))
                     (send-key s #xFF08 0) ;; BackSpace -> "meta-ru"
                     (let ((after-bs (keymap-overlay-filter ov)))
                       (send-key s #x75 #x04) ;; Ctrl+U -> ""
                       (run-check "Instant type-to-filter narrows columns live; BackSpace and Ctrl+U edit/clear filter"
                         (and (plusp (length filtered-right))
                              (< (length filtered-right) all-right)
                              (some (lambda (r) (search "open-meta-run" (keymap-row-command r) :test #'char-equal))
                                    filtered-right)
                              (every (lambda (r)
                                       (or (search "meta-run" (keymap-row-chord r) :test #'char-equal)
                                           (search "meta-run" (keymap-row-command r) :test #'char-equal)
                                           (search "meta-run" (keymap-row-doc r) :test #'char-equal)))
                                     filtered-right)
                              (string= "meta-ru" after-bs)
                              (string= "" (keymap-overlay-filter ov))
                              (= all-right (length (keymap-overlay-filtered-right ov))))))))

                 ;; Scrolling + Super+/ toggle-close + Esc dismiss + outside-click dismiss
                 (send-key s #xFF54 0) ;; Down
                 (let ((scrolled-pos (keymap-overlay-scroll-offset ov)))
                   (send-key s #x2F #x40) ;; Super+/ toggles closed
                   (let ((closed-by-toggle (not (keymap-overlay-open-p ov))))
                     (send-key s #x2F #x40) ;; Reopen
                     (let ((reopened (keymap-overlay-open-p ov)))
                       (send-key s #xFF1B 0) ;; Esc dismisses
                       (let ((closed-by-esc (not (keymap-overlay-open-p ov))))
                         (send-key s #x2F #x40) ;; Reopen
                         (click-at s 50 50 272 0) ;; Outside click dismisses (outside top-left hot corner)
                         (run-check "Keymap Cheat-Sheet supports scrolling, Super+/ toggle, Esc dismiss, and outside-click dismiss"
                           (and (= 1 scrolled-pos) closed-by-toggle reopened closed-by-esc
                                (not (keymap-overlay-open-p ov)))))))))

               ;; 5. Strict 0 B steady-state idle allocation gate (4,096 ticks, open AND closed)
               (dolist (w (copy-list (session-native-windows s)))
                 (when (native-window-live-p w)
                   (invoke-command 'close-window (window-entry w))))
               (generix.notifications:dismiss-notification :all)
               (open-keymap-overlay s)
               (dotimes (i 64) (session-step s :timeout-ms 0))
               (setf (generix.session::next-widget-poll s)
                     (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
               (sb-ext:gc :full t)
               (let ((before-open (settled-heap-bytes)))
                 (dotimes (i 4096) (session-step s :timeout-ms 0))
                 (let ((bytes-open (- (settled-heap-bytes) before-open)))
                   (close-keymap-overlay s)
                   (dotimes (i 64) (session-step s :timeout-ms 0))
                   (setf (generix.session::next-widget-poll s)
                         (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
                   (sb-ext:gc :full t)
                   (let ((before-closed (settled-heap-bytes)))
                     (dotimes (i 4096) (session-step s :timeout-ms 0))
                     (let ((bytes-closed (- (settled-heap-bytes) before-closed)))
                       (format t "~&  4096 idle ticks (keymap-overlay open=~D B, closed=~D B)~%"
                               bytes-open bytes-closed)
                       (run-check "0 B steady-state idle allocation across 4,096 ticks (both open and closed)"
                         (and (zerop bytes-open) (zerop bytes-closed)))))))))
        ;; Restore global state cleanly
        (unbind-key :global-wm #x41 #xFFC7)
        (gx:set-setting :window-gap orig-gap)
        (set-active-theme orig-theme)
        (close-keymap-overlay s)
        (destroy-desktop-session s)))))

(ensure-directories-exist "build/")
(with-checks ("Generix Ergonomics Wave — Phase 3")
  (test-exports-and-docstrings)
  (test-gx-and-keymap-overlay))
(format t "~&Ergonomics Phase 3 checks passed.~%")
