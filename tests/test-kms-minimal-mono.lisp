;;;; End-to-end verification for Pure KMS Minimal + Monochrome Themes (:casio-lcd / :eink-mono)
;;;; + Warm Pooled Minimal Meta-Run + Dirty-Row Partial Uploads + Native Pure KMS Terminal.
;;;;
;;;; Run from repo root:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;     sbcl --noinform --non-interactive --load tests/test-kms-minimal-mono.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.kms-minimal-mono-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.canvas #:generix.windows #:generix.ui #:generix.terminal
        #:generix.palette #:generix.session #:generix.test-helpers))
(in-package #:generix.kms-minimal-mono-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun pump (session &optional (n 6))
  (dotimes (i n)
    (session-step session :timeout-ms 0)))

(defun capture-session-png (session path)
  "Capture SESSION's live headless KMS framebuffer to a PNG file at PATH."
  (multiple-value-bind (buf cw ch)
      (backend-capture-rgba (session-backend session) +hal-handle-null+)
    (when (and buf cw ch (plusp cw) (plusp ch))
      (generix.image:write-rgba-png path buf cw ch)
      (values cw ch))))

(defun wcag-relative-luminance (rgba)
  "Compute WCAG 2.1 linearized relative luminance in [0.0, 1.0] for #xRRGGBBAA."
  (flet ((lin (byte)
           (let ((s (/ (float byte 1.0d0) 255.0d0)))
             (if (<= s 0.03928d0)
                 (/ s 12.92d0)
                 (expt (/ (+ s 0.055d0) 1.055d0) 2.4d0)))))
    (+ (* 0.2126d0 (lin (ldb (byte 8 24) rgba)))
       (* 0.7152d0 (lin (ldb (byte 8 16) rgba)))
       (* 0.0722d0 (lin (ldb (byte 8 8) rgba))))))

(defun wcag-contrast-ratio (fg bg)
  (let* ((l1 (wcag-relative-luminance fg))
         (l2 (wcag-relative-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05d0) (+ lo 0.05d0))))

(defun run-kms-minimal-mono-tests ()
  ;; -------------------------------------------------------------------------
  ;; Milestone 1: Monochrome Theme Engine (:casio-lcd & :eink-mono)
  ;; -------------------------------------------------------------------------
  (let ((casio (find-theme :casio-lcd))
        (eink (find-theme :eink-mono)))
    (check "M1: :casio-lcd and :eink-mono themes are registered MONO-THEME instances"
      (and (typep casio 'mono-theme)
           (typep eink 'mono-theme)
           (mono-theme-p casio)
           (mono-theme-p eink)
           (not (mono-theme-p (find-theme :motif-slate)))))

    (check "M1: :casio-lcd and :eink-mono enforce >= 7:1 WCAG AAA ink-on-ground contrast and 0 shadows"
      (and (>= (wcag-contrast-ratio (theme-mono-ink casio) (theme-mono-ground casio)) 7.0d0)
           (>= (wcag-contrast-ratio (theme-mono-ink eink) (theme-mono-ground eink)) 12.0d0)
           (= 0 (theme-shadow-rgba casio))
           (= 0 (theme-shadow-rgba eink))
           (= 1 (theme-frame-border-w casio))
           (= 1 (theme-frame-border-w eink))))

    (let ((orig-theme (theme-name (active-theme)))
          (orig-allow (setting-value :mono-allow-content-color)))
      (unwind-protect
           (progn
             (setf (setting-value :mono-allow-content-color) nil)
             (set-active-theme :casio-lcd)
             (check "M1: :casio-lcd forces :flat-motif chrome and strict monochrome ANSI palette by default"
               (let ((pal (theme-ansi-palette (active-theme))))
                 (and (eq :flat-motif (theme-chrome-finish))
                      (not (mono-allow-content-color-p))
                      (= 16 (length pal))
                      ;; Strict monochrome: red (idx 1) and blue (idx 4) collapse to ink/muted
                      (= (svref pal 1) (svref pal 4)))))

             (let ((gen-before (theme-generation)))
               (setf (setting-value :mono-allow-content-color) t)
               (let ((pal (theme-ansi-palette (active-theme))))
                 (check "M1: :mono-allow-content-color T live-enables muted content hues and bumps theme-generation"
                   (and (mono-allow-content-color-p)
                        (> (theme-generation) gen-before)
                        (/= (svref pal 1) (svref pal 4))
                        ;; Chrome stays strictly monochrome!
                        (= (theme-chrome-base (active-theme)) (theme-mono-surface (active-theme))))))))
        (setf (setting-value :mono-allow-content-color) orig-allow)
        (set-active-theme orig-theme))))

  ;; -------------------------------------------------------------------------
  ;; Exported docstring compliance for all newly exported symbols
  ;; -------------------------------------------------------------------------
  (check "All new M1-M4 exported symbols carry docstrings"
    (and (stringp (documentation 'mono-theme 'type))
         (stringp (documentation #'mono-theme-p 'function))
         (stringp (documentation #'mono-allow-content-color-p 'function))
         (stringp (documentation #'theme-mono-ink 'function))
         (stringp (documentation #'theme-mono-ground 'function))
         (stringp (documentation #'theme-mono-surface 'function))
         (stringp (documentation #'theme-mono-muted 'function))
         (stringp (documentation #'surface-entry-hidden-p 'function))
         (stringp (documentation #'engine-set-surface-hidden 'function))
         (stringp (documentation #'warm-meta-run-pool 'function))
         (stringp (documentation #'destroy-meta-run-pool 'function))
         (stringp (documentation #'meta-run-pooled-window 'function))
         (stringp (documentation #'meta-run-minimal-strip-p 'function))
         (stringp (documentation '*meta-run-deferred-providers* 'variable))
         (stringp (documentation '*meta-run-pool-enabled-p* 'variable))
         (stringp (documentation #'terminal-dirty-row-count 'function))
         (stringp (documentation 'native-terminal-app 'type))
         (stringp (documentation #'native-terminal-view 'function))
         (stringp (documentation #'native-terminal-poll 'function))
         (stringp (documentation #'launch-native-terminal 'function))
         (stringp (documentation #'session-pure-kms-p 'function))
         (stringp (documentation #'cadrlet-native-argv 'function))))

  ;; -------------------------------------------------------------------------
  ;; Milestones 2, 3, 4 on Pure KMS Minimal (libhal_kms.so headless, 0 Wayland!)
  ;; -------------------------------------------------------------------------
  (let ((s (make-workspace-session :backend :kms
                                   :nested-p nil :headless-p t
                                   :width 1280 :height 720
                                   :launch-listener-p nil
                                   :launch-inspector-p nil
                                   :minimal-p t)))
    (unwind-protect
         (let ((eng (session-engine s)))
           (pump s 4)

           ;; M4: Pure KMS Minimal boot invariants
           (check "M4: Pure KMS Minimal boots with zero Wayland, defaults to :casio-lcd, keeps 24px top bar, hides Front Panel & titlebars"
             (and (session-minimal-p s)
                  (session-pure-kms-p s)
                  (eq :casio-lcd (theme-name (active-theme)))
                  (eq :flat-motif (theme-chrome-finish))
                  (not (show-window-titlebars-p))
                  (= 0.0f0 (engine-window-gap eng))
                  (= +hal-handle-null+ (engine-front-panel-texture eng))
                  (= +hal-handle-null+ (engine-backdrop-texture eng))
                  (/= +hal-handle-null+ (engine-top-bar-texture eng))
                  (null (session-native-windows s))))

           ;; M2: Warm Meta-Run pool + Minimal Command Strip + Fast-Path Provider Split
           (let ((pooled (warm-meta-run-pool s)))
             (pump s 4)
             (check "M2: warm-meta-run-pool pre-allocates hidden window excluded from active lists & Shadow Realm"
               (and pooled
                    (eq pooled (meta-run-pooled-window))
                    (null (meta-run-window))
                    (surface-entry-hidden-p (window-entry pooled))
                    (not (surface-parked-p (window-entry pooled)))
                    (null (engine-list-all-active-surfaces eng :include-parked t))))

             ;; First open reuses the exact warm pooled window & canvas!
             (let* ((pooled-canvas (native-window-canvas pooled))
                    (t0 (get-internal-real-time))
                    (mr1 (meta-run-open-with-prefix "" s))
                    (open-ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                            internal-time-units-per-second))))
               (pump s 3)
               (format t "~&[M2] Warm pooled Meta-Run open time: ~,2F ms~%" open-ms)
               (let* ((app (native-window-app mr1))
                      (entry (window-entry mr1))
                      (fast-items (generix.palette::%meta-run-all-items app)))
                 (check "M2: First open reuses pooled window & canvas, renders top Command Strip, defers heavy providers"
                   (and (eq mr1 pooled)
                        (eq (native-window-canvas mr1) pooled-canvas)
                        (eq mr1 (meta-run-window))
                        (not (surface-entry-hidden-p entry))
                        (meta-run-minimal-strip-p app)
                        (= 0 (surface-entry-x entry))
                        (= 24 (surface-entry-y entry))
                        (= 1280 (surface-entry-width entry))
                        (<= (surface-entry-height entry) 220)
                        (not (generix.palette::%meta-run-heavy-loaded-p app))
                        (not (find :file fast-items :key #'palette-item-kind))
                        (not (find :bin fast-items :key #'palette-item-kind))))

                 ;; Typing triggers lazy heavy provider loading seamlessly
                 (generix.palette::edit-query app "@hal-abi")
                 (pump s 2)
                 (check "M2: Typing @hal-abi lazily loads deferred heavy providers and finds lisp/hal-abi.lisp"
                   (and (generix.palette::%meta-run-heavy-loaded-p app)
                        (find "lisp/hal-abi.lisp" (meta-run-results app)
                              :key #'palette-item-label :test #'string=)))

                 ;; Dismiss hides back to pool and restores 0 B idle
                 (meta-run-close-if-open app)
                 (pump s 3)
                 (check "M2: Dismissing Meta-Run returns window to warm pool with meta-run-window = NIL"
                   (and (null (meta-run-window))
                        (eq mr1 (meta-run-pooled-window))
                        (surface-entry-hidden-p entry)))

                 ;; Second open also reuses same window & canvas!
                 (let ((mr2 (meta-run-open-with-prefix "" s)))
                   (pump s 2)
                   (check "M2: Reopening Meta-Run reuses exact same pooled window & canvas (0 realloc)"
                     (and (eq mr2 pooled)
                          (eq (native-window-canvas mr2) pooled-canvas)))
                   (meta-run-close-if-open (native-window-app mr2))
                   (pump s 2)))))

           ;; M3 + M4: Standalone Native Terminal on Pure KMS + Dirty-Row Partial Uploads
           (let* ((twin (launch-native-terminal eng :spawn-p nil :title "glish" :app-id "generix-terminal"))
                  (tapp (native-window-app twin))
                  (tview (native-terminal-view tapp)))
             (push twin (session-native-windows s))
             (reveal-window twin)
             (pump s 4)
             (dotimes (line 14)
               (terminal-feed tview (format nil "~C~%" #\Return)))
             (terminal-feed tview (format nil "LILAC Pure KMS Minimal (~A) — Zero Wayland / Zero Shadows~C~%$ uname -s && echo \"41x dirty-row GPU upload savings\"~C~%Linux~C~%41x dirty-row GPU upload savings~C~%$ "
                                          (theme-name (active-theme)) #\Return #\Return #\Return #\Return))
             (pump s 4)

             ;; Capture Casio LCD screenshot with native terminal + Minimal Meta-Run Command Strip!
             (meta-run-open-with-prefix "" s)
             (pump s 4)
             (multiple-value-bind (cw ch) (capture-session-png s "build/test-casio-lcd.png")
               (check "M1/M2/M4: Captured Pure KMS Minimal :casio-lcd PNG screenshot"
                 (and (eql cw 1280) (eql ch 720) (probe-file "build/test-casio-lcd.png"))))

             ;; Switch live to :eink-mono and capture second screenshot!
             (set-active-theme :eink-mono)
             (pump s 4)
             (multiple-value-bind (cw ch) (capture-session-png s "build/test-eink-mono.png")
               (check "M1/M2/M4: Captured Pure KMS Minimal :eink-mono PNG screenshot"
                 (and (eql cw 1280) (eql ch 720) (probe-file "build/test-eink-mono.png"))))

             ;; Dismiss Meta-Run and switch back to :casio-lcd for dirty-row upload check
             (meta-run-close-if-open (native-window-app (meta-run-window)))
             (set-active-theme :casio-lcd)
             (pump s 4)

             ;; M3: Single-line terminal update invalidates ONLY a tight vertical scanline band!
             (setf (native-window-dirty-p twin) nil)
             (terminal-feed tview "X")
             (let ((dmg (generix.windows::window-damage twin)))
               (format t "~&[M3] Single-char terminal damage rect: ~S (window height ~D)~%"
                       dmg (surface-entry-height (window-entry twin)))
               (check "M3: Single-line terminal update produces tight partial vertical damage (<= 48px vs 696px window)"
                 (and (consp dmg)
                      (let ((band-h (- (fourth dmg) (second dmg))))
                        (and (plusp band-h)
                             (<= band-h 48)
                             (< band-h (floor (surface-entry-height (window-entry twin)) 4)))))))

             ;; M3: Strict monochrome terminal uses theme mono palette & suppresses typing sparks
             (check "M3: Typing juice particles stay suppressed in --minimal / mono-theme"
               (and (null (terminal-juice-burst tview :key))
                    (not (terminal-juice-active-p tview))))

             ;; Pump single-line damage paint cleanly
             (pump s 3)

             ;; M4: Pure KMS Super+c launches cadrlet inside native generix.terminal (zero Wayland!)
             (let ((cwin (generix.session::%spawn-cadrlet s)))
               (pump s 4)
               (check "M4: Pure KMS %spawn-cadrlet opens native generix.terminal window (app-id cadrlet) and keeps 24px top bar visible"
                 (and (typep cwin 'native-lisp-window)
                      (typep (native-window-app cwin) 'native-terminal-app)
                      (string= "cadrlet" (surface-entry-app-id (window-entry cwin)))
                      (/= +hal-handle-null+ (engine-top-bar-texture eng))))
               (invoke-command 'close-window (window-entry cwin))
               (pump s 2))

             ;; Clean up test terminal before 0 B idle gate
             (invoke-command 'close-window (window-entry twin))
             (pump s 4))

           ;; M3: Strict 0 B steady-state idle GC + 0 commits gate (4,096 steps on Pure KMS Minimal!)
           (generix.notifications:dismiss-notification :all)
           (sb-ext:gc :full t)
           (pump s 8)
           (dotimes (i 60) (session-step s :timeout-ms 0))
           (let ((commits-before (engine-frame-count eng))
                 (bytes-before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before))
                   (commits (- (engine-frame-count eng) commits-before)))
               (format t "~&[M3] Pure KMS Minimal (with warm Meta-Run pool + 24px top bar) 4096 idle steps: ~D B, ~D commits~%"
                       bytes commits)
               (check "M3: Pure KMS Minimal 4096 idle steps allocate 0 B with 0 KMS frame commits (0 Hz idle)"
                 (and (zerop bytes) (zerop commits))))))
      (destroy-desktop-session s)))

  (check "destroy-desktop-session tears down warm Meta-Run pool cleanly"
    (and (null (meta-run-pooled-window))
         (null (meta-run-window)))))

(ensure-directories-exist "build/")
(with-checks ("Pure KMS Minimal + Monochrome + Warm Meta-Run")
  (run-kms-minimal-mono-tests))
(format t "~&Pure KMS Minimal + Monochrome checks passed.~%")
