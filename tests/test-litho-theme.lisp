;;;; Chroma Lithograph UI Pass — Comprehensive Suite & Headless wlroots Captures
;;;; Run: HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-litho-theme.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.litho-theme-test
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme #:generix.ui
        #:generix.windows #:generix.hal #:generix.tier1 #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)))
(in-package #:generix.litho-theme-test)

(defmacro check (name form) `(run-check ,name ,form))

(defun %srgb-linear (byte)
  (let ((c (/ (float byte 1.0d0) 255.0d0)))
    (if (<= c 0.03928d0)
        (/ c 12.92d0)
        (expt (/ (+ c 0.055d0) 1.055d0) 2.4d0))))

(defun wcag-luminance (rgba)
  (+ (* 0.2126d0 (%srgb-linear (ldb (byte 8 24) rgba)))
     (* 0.7152d0 (%srgb-linear (ldb (byte 8 16) rgba)))
     (* 0.0722d0 (%srgb-linear (ldb (byte 8 8) rgba)))))

(defun wcag-contrast-ratio (fg bg)
  (let* ((l1 (wcag-luminance fg))
         (l2 (wcag-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05d0) (+ lo 0.05d0))))

(defun contrast-ratio (fg bg)
  (let* ((l1 (rgba-relative-luminance fg))
         (l2 (rgba-relative-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05d0) (+ lo 0.05d0))))

(defun pixel-at (canvas x y)
  (let* ((w (canvas-width canvas))
         (sap (canvas-sap canvas))
         (off (* 4 (+ x (* y w))))
         (b (sb-sys:sap-ref-8 sap off))
         (g (sb-sys:sap-ref-8 sap (+ off 1)))
         (r (sb-sys:sap-ref-8 sap (+ off 2)))
         (a (sb-sys:sap-ref-8 sap (+ off 3))))
    (logior (ash r 24) (ash g 16) (ash b 8) a)))

(defun run-session-checks (capture-p)
  (with-temp-dir (home "litho-theme-home-" :in "build/")
    (let* ((wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb::*workbench-pins-loaded-path* :unloaded)
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* nil))
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (let* ((sess (make-workspace-session
                    :library (if capture-p "build/libhal_wlroots.so" "build/libhal_mock.so")
                    :headless-p t :nested-p nil :width 1280 :height 800
                    :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (flet ((pump (&optional (n 4))
                      (dotimes (i n) (session-step sess :timeout-ms (if capture-p 16 0)))))
               (pump 4)
               (let* ((win (invoke-command 'open-workbench nil))
                      (app (native-window-app win)))
                 (pump 6)
                 ;; Check Workbench Settings registers all 3 Litho theme buttons
                 (wb:select-mode app :settings)
                 (pump 4)
                 (check "Workbench Settings registers :litho-stone / :litho-botanical / :litho-charcoal"
                        (every (lambda (id) (not (null (ui-find-node (ui-app-root app) id))))
                               '(:set-theme-litho-stone :set-theme-litho-botanical :set-theme-litho-charcoal)))
                 (when capture-p
                   ;; Capture Settings view in :litho-stone
                   (switch-theme :litho-stone)
                   (pump 6)
                   (capture-session-png sess "build/litho-stone-settings.png")
                   (check "Captured Settings view in :litho-stone"
                          (probe-file "build/litho-stone-settings.png"))
                   ;; Switch to REPL + Inspector Drawer + Desktop Toast + Wholine for all 3 colorways
                   (wb:select-mode app :repl)
                   (wb:open-workbench-inspector (find-theme :litho-stone))
                   (generix.notifications:push-notification
                    :app-name "side2"
                    :summary "gbc-main finished"
                    :body "301/301 checks PASS, 0 B idle GC."
                    :urgency :normal)
                   (generix.front-panel:front-panel-set-mouse-doc
                    (session-front-panel sess)
                    "#<WORKBENCH-STUDIO :LITHO>"
                    "Focus / Interact"
                    "Splice into Listener"
                    "Inspect / Actions")
                   (dolist (spec '((:litho-stone "build/litho-stone-demo.png")
                                   (:litho-botanical "build/litho-botanical-demo.png")
                                   (:litho-charcoal "build/litho-charcoal-demo.png")))
                     (destructuring-bind (tid path) spec
                       (switch-theme tid)
                       (pump 6)
                       (multiple-value-bind (written w h) (capture-session-png sess path)
                         (check (format nil "wlroots capture ~A (~Dx~D)" tid w h)
                                (and (probe-file written) (= w 1280) (= h 800)))))))
                 ;; Pass 3 & Pass 4 Signature Genera Juice & Polish checks:
                 ;; (a0) Default Wholine-free 40px Litho Plinth + live toggle to 64px
                 (switch-theme :litho-stone)
                 (generix.notifications:dismiss-notification :all)
                 (pump 4)
                 (check "default :litho-show-wholine is NIL -> 40px sleek Litho Plinth"
                        (and (null (setting-value :litho-show-wholine))
                             (= 40 (generix.front-panel:front-panel-target-height (active-theme)))))
                 (setf (setting-value :litho-show-wholine) t)
                 (pump 4)
                 (check "enabling :litho-show-wholine switches Plinth to 64px"
                        (= 64 (generix.front-panel:front-panel-target-height (active-theme))))
                 (setf (setting-value :litho-show-wholine) nil)
                 (pump 4)

                 ;; (a1) Presentation Hover Peek is gated behind X-Ray by default (:xray-only)
                 (check "default :hover-peek-mode is :xray-only"
                        (eq :xray-only (setting-value :hover-peek-mode)))
                 (generix.litho-overlays:set-xray-mode nil)
                 (generix.litho-overlays:dismiss-hover-peek)
                 (let ((t0 100000))
                   (generix.litho-overlays:note-pointer-hover
                    (find-theme :litho-stone) 'presentation-object
                    "#<LITHO-THEME :LITHO-STONE>"
                    "Inspect" "Splice" "Actions" 420 260 t0)
                   (generix.litho-overlays:sync-litho-overlays sess (+ t0 400))
                   (check "Object Hover Peek stays quiet outside X-Ray mode"
                          (not (generix.litho-overlays:hover-peek-visible-p)))
                   ;; Turning on X-Ray unlocks live object Hover Peek
                   (generix.litho-overlays:set-xray-mode t)
                   (generix.litho-overlays:note-pointer-hover
                    (find-theme :litho-stone) 'presentation-object
                    "#<LITHO-THEME :LITHO-STONE>"
                    "Inspect" "Splice" "Actions" 420 260 (+ t0 500))
                   (generix.litho-overlays:sync-litho-overlays sess (+ t0 600))
                   (check "Hover Peek stays hidden before dwell threshold in X-Ray"
                          (not (generix.litho-overlays:hover-peek-visible-p)))
                   (generix.litho-overlays:sync-litho-overlays sess (+ t0 850))
                   (check "Hover Peek activates after dwell threshold in X-Ray"
                          (generix.litho-overlays:hover-peek-visible-p))
                   (let* ((r (generix.litho-overlays:hover-peek-rect))
                          (px (aref r 0)) (py (aref r 1))
                          (pw (aref r 2)) (ph (aref r 3)))
                     (check "Hover Peek card is clamped inside 1280x800 above 40px Plinth"
                            (and (>= px 0) (>= py 0) (> pw 100) (> ph 60)
                                 (<= (+ px pw) 1280) (<= (+ py ph) (- 800 40)))))
                   (when capture-p
                     (pump 2)
                     (capture-session-png sess "build/litho-hover-peek-demo.png")
                     (check "wlroots capture X-Ray + Hover Peek card"
                            (probe-file "build/litho-hover-peek-demo.png")))
                   (generix.litho-overlays:dismiss-hover-peek)
                   (generix.litho-overlays:set-xray-mode nil)
                   (generix.litho-overlays:sync-litho-overlays sess (+ t0 900))
                   (check "Hover Peek dismisses immediately"
                          (not (generix.litho-overlays:hover-peek-visible-p))))

                 ;; (a2) First-class generix.ui Toolkit Tooltip works outside X-Ray mode
                 (let ((t1 200000))
                   (generix.ui:show-tooltip
                    '(:title "Semantic Marginalia"
                      :body "Live context cards & presentation chips for the active mode."
                      :shortcut "Ctrl+Alt+M"
                      :accent :cobalt)
                    420 240)
                   (generix.litho-overlays:sync-litho-overlays sess t1)
                   (check "First-class generix.ui:show-tooltip displays outside X-Ray mode"
                          (generix.litho-overlays:tooltip-visible-p))
                   (when capture-p
                     (pump 2)
                     (capture-session-png sess "build/litho-toolkit-tooltip-demo.png")
                     (check "wlroots capture Toolkit Tooltip card"
                            (probe-file "build/litho-toolkit-tooltip-demo.png")))
                   (generix.ui:hide-tooltip)
                   (generix.litho-overlays:sync-litho-overlays sess (+ t1 50))
                   (check "generix.ui:hide-tooltip dismisses toolkit tooltip immediately"
                          (not (generix.litho-overlays:tooltip-visible-p))))

                 ;; (a3) Pass 4 Unified Chroma Lithograph App Icon Set
                 (check "All key built-in app icons resolve as 32x32 canvases"
                        (every (lambda (id)
                                 (let ((ic (generix.icons:find-icon id)))
                                   (and ic (= 32 (generix.icons:icon-width ic)
                                                 (generix.icons:icon-height ic)))))
                               '(:gbc-studio :lispamp :docs-examiner :lispcalc :calendar
                                 :hardware-rack :nyxt-bridge :process-inspector
                                 :screenshot-studio :image-viewer :meta-run :agent-bus)))

                 ;; (b) Structural X-Ray Overlay (Super+Shift+X)
                 (generix.litho-overlays:set-xray-mode t)
                 (pump 4)
                 (check "X-Ray overlay activates and installs *litho-overlay-emit-fn*"
                        (and (generix.litho-overlays:xray-mode-p)
                             (not (null generix.tier1:*litho-overlay-emit-fn*))))
                 (when capture-p
                   (capture-session-png sess "build/litho-xray-demo.png")
                   (check "wlroots capture X-Ray blueprint overlay"
                          (probe-file "build/litho-xray-demo.png")))
                 (generix.litho-overlays:set-xray-mode nil)
                 (pump 4)
                 (check "X-Ray overlay turns off cleanly"
                        (not (generix.litho-overlays:xray-mode-p)))

                 ;; (c) Anchored Bottom Command Matrix (Alt+X) + Live Target Lighting
                 (generix.palette:meta-run-open-with-prefix ">focus-window")
                 (pump 6)
                 (let* ((eng (session-engine sess))
                        (mr-win (find-if (lambda (e)
                                           (search "Meta-Run" (or (generix.tier1:surface-entry-title e) "")
                                                   :test #'char-equal))
                                         (generix.tier1:engine-list-all-active-surfaces eng))))
                   (check "Command Matrix anchors in bottom half above Plinth under Litho"
                          (and mr-win (> (generix.tier1:surface-entry-y mr-win) 360)))
                   (check "Command Matrix lights matching desktop targets live"
                          (> (generix.tier1:target-light-count) 0))
                   (when capture-p
                     (capture-session-png sess "build/litho-command-matrix-demo.png")
                     (check "wlroots capture Anchored Command Matrix + Target Lighting"
                            (probe-file "build/litho-command-matrix-demo.png"))))
                 (let ((mw (generix.palette:meta-run-window)))
                   (when mw (generix.palette:meta-run-close-if-open (generix.windows:native-window-app mw))))
                 (pump 4)
                 (check "Dismissing Command Matrix clears all Target Lighting rects"
                        (zerop (generix.tier1:target-light-count)))

                 ;; (d) Live Semantic Marginalia Drawer in Super-Workbench
                 (wb:toggle-semantic-marginalia app)
                 (pump 4)
                 (check "Semantic Marginalia drawer opens cleanly in Workbench"
                        (wb::%marginalia-drawer-active-p app))
                 (when capture-p
                   (capture-session-png sess "build/litho-marginalia-demo.png")
                   (check "wlroots capture Live Semantic Marginalia drawer"
                          (probe-file "build/litho-marginalia-demo.png")))

                 ;; (e) Global :show-window-titlebars NIL (borderless mode) + BSP shade space reclamation
                 (switch-theme :litho-stone)
                 (let* ((eng (session-engine sess))
                        (extra-win (generix.protocol:invoke-command 'generix.session::open-listener nil)))
                   (unwind-protect
                        (progn
                          (generix.tier1:engine-set-layout-mode eng :bsp)
                          (pump 4)
                          (setf (generix.protocol:setting-value :show-window-titlebars :by :test) nil)
                          (pump 4)
                          (let ((th (active-theme)))
                            (multiple-value-bind (cx cy cw ch) (frame-content-geometry th 600 400)
                              (declare (ignore cx cw ch))
                              (check "Borderless Litho mode reclaims top titlebar height (cy = fw = 2)"
                                     (and (not (generix.theme:show-window-titlebars-p))
                                          (= cy (theme-frame-border-w th))
                                          (= 2 (generix.tier1:engine-foreign-inset-top eng)))))
                            (when capture-p
                              (capture-session-png sess "build/litho-borderless-demo.png")
                              (check "wlroots capture Borderless Litho desktop"
                                     (probe-file "build/litho-borderless-demo.png"))))
                          ;; Restore titlebars and verify BSP shade space reclamation visually
                          (setf (generix.protocol:setting-value :show-window-titlebars :by :test) t)
                          (pump 4)
                          (check "Re-enabling :show-window-titlebars restores titlebar insets"
                                 (and (generix.theme:show-window-titlebars-p)
                                      (= 31 (generix.tier1:engine-foreign-inset-top eng))))
                          (let* ((tiled (remove-if #'generix.tier1:surface-entry-floating-p
                                                   (generix.tier1:engine-list-active-surfaces eng))))
                            (check "BSP workspace has >= 2 tiled windows for shade reclamation check"
                                   (>= (length tiled) 2))
                            (let* ((w-a (first tiled))
                                   (w-b (second tiled))
                                   (orig-a (list (generix.tier1:surface-entry-x w-a)
                                                 (generix.tier1:surface-entry-y w-a)
                                                 (generix.tier1:surface-entry-width w-a)
                                                 (generix.tier1:surface-entry-height w-a)))
                                   (orig-b (list (generix.tier1:surface-entry-x w-b)
                                                 (generix.tier1:surface-entry-y w-b)
                                                 (generix.tier1:surface-entry-width w-b)
                                                 (generix.tier1:surface-entry-height w-b)))
                                   (orig-area-b (* (third orig-b) (fourth orig-b))))
                              (generix.protocol:invoke-command 'generix.session::toggle-shade-window w-a)
                              (pump 4)
                              (let ((new-area-b (* (generix.tier1:surface-entry-width w-b)
                                                   (generix.tier1:surface-entry-height w-b))))
                                (check "Shading a tiled BSP window lets sibling reclaim freed space"
                                       (and (generix.tier1:surface-shaded-p w-a)
                                            (> new-area-b orig-area-b))))
                              (when capture-p
                                (capture-session-png sess "build/litho-bsp-shaded-demo.png")
                                (check "wlroots capture BSP shaded space reclamation"
                                       (probe-file "build/litho-bsp-shaded-demo.png")))
                              (generix.protocol:invoke-command 'generix.session::toggle-shade-window w-a)
                              (pump 4)
                              (check "Unshading restores exact original BSP window rectangles"
                                     (and (not (generix.tier1:surface-shaded-p w-a))
                                          (equal orig-a (list (generix.tier1:surface-entry-x w-a)
                                                              (generix.tier1:surface-entry-y w-a)
                                                              (generix.tier1:surface-entry-width w-a)
                                                              (generix.tier1:surface-entry-height w-a)))
                                          (equal orig-b (list (generix.tier1:surface-entry-x w-b)
                                                              (generix.tier1:surface-entry-y w-b)
                                                              (generix.tier1:surface-entry-width w-b)
                                                              (generix.tier1:surface-entry-height w-b))))))))
                     (setf (generix.protocol:setting-value :show-window-titlebars :by :test) t)
                     (when extra-win
                       (generix.protocol:invoke-command 'generix.session::close-window
                                                        (generix.windows:window-entry extra-win)))
                     (pump 4)))

                 ;; Verify toast dismissal clears *toast-hit-boxes* & 0 B steady-state idle under :litho-stone
                 (switch-theme :litho-stone)
                 (generix.notifications:push-notification :summary "transient" :body "dismiss me")
                 (pump 4)
                 (generix.notifications:dismiss-notification :all)
                 (pump 12)
                 (check "toast dismissal clears *toast-hit-boxes*"
                        (null generix.notifications::*toast-hit-boxes*))
                 (setf (generix.session::next-widget-poll sess)
                       (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
                 (sb-ext:gc :full t)
                 (when (fboundp 'sb-impl::run-pending-finalizers)
                   (funcall 'sb-impl::run-pending-finalizers))
                 (sb-ext:gc :full t)
                 (let ((before (sb-ext:get-bytes-consed)))
                   (dotimes (i 512) (session-step sess :timeout-ms 0))
                   (let ((delta (- (sb-ext:get-bytes-consed) before)))
                     (check (format nil "0 B steady-state idle consing under :litho-stone (got ~D B)" delta)
                            (zerop delta))))
                 ;; Restore default theme cleanly
                 (switch-theme :motif-crimson)))
          (ignore-errors (destroy-desktop-session sess)))))))

(with-checks ("Chroma Lithograph Theme & UI Pass")
  (format t "~%=== Generix Chroma Lithograph Theme & UI Tests ===~%")
  (ensure-fonts-loaded)

  ;; 1. Theme registration, setting membership, and Motif default preservation
  (let ((choices (rest (setting-value-type (find-setting :active-theme)))))
    (check "default :active-theme stays :motif-crimson for backwards compat"
           (eq (setting-default-value (find-setting :active-theme)) :motif-crimson))
    (dolist (tid '(:litho-stone :litho-botanical :litho-charcoal))
      (check (format nil "~A is registered in :active-theme choices" tid)
             (not (null (member tid choices))))
      (check (format nil "~A resolves to a LITHO-THEME instance" tid)
             (let ((th (find-theme tid)))
               (and th (litho-theme-p th) (typep th 'litho-theme))))))

  ;; 2. Palette contrast & token integrity across all 3 Litho themes
  (dolist (tid '(:litho-stone :litho-botanical :litho-charcoal))
    (let* ((th (find-theme tid))
           (chrome-bg (bevel-ramp-base (theme-chrome-ramp th)))
           (active-bg (bevel-ramp-base (theme-active-ramp th)))
           (well-bg (theme-well-base th)))
      (check (format nil "~A well semantic contrast >= 3.0" tid)
             (every (lambda (role)
                      (>= (contrast-ratio (theme-semantic-fg th role :surface :well) well-bg) 3.0d0))
                    '(nil :ok :warn :err :accent :muted)))
      (check (format nil "~A chrome semantic contrast >= 3.0" tid)
             (every (lambda (role)
                      (>= (contrast-ratio (theme-semantic-fg th role :surface :chrome) chrome-bg) 3.0d0))
                    '(nil :ok :warn :err :accent :muted)))
      (check (format nil "~A active title flag WCAG contrast >= 4.5" tid)
             (>= (wcag-contrast-ratio (bevel-ramp-fg (theme-active-ramp th)) active-bg) 4.5d0))
      (check (format nil "~A inactive title flag WCAG contrast >= 4.5" tid)
             (>= (wcag-contrast-ratio (theme-inactive-flag-fg th) (theme-inactive-flag-bg th)) 4.5d0))
      (check (format nil "~A disabled label WCAG contrast on surface-0 >= 3.0" tid)
             (>= (wcag-contrast-ratio (theme-disabled-fg th) (theme-surface-0 th)) 3.0d0))
      (check (format nil "~A Genera Wholine WCAG contrast >= 10.0" tid)
             (>= (wcag-contrast-ratio (theme-wholine-fg th) (theme-wholine-bg th)) 10.0d0))
      (check (format nil "~A presentation accents are distinct RGBA32 values" tid)
             (let ((f (theme-presentation-accent th :file))
                   (a (theme-presentation-accent th :agent))
                   (c (theme-presentation-accent th :command))
                   (x (theme-presentation-accent th :activity))
                   (fn (theme-presentation-accent th :function)))
               (and (plusp f) (plusp a) (plusp c) (plusp x) (plusp fn)
                    (/= f a) (/= c fn))))))

  ;; 3. Canvas primitives: canvas-fill-hard-shadow & canvas-fill-stipple-rect
  (let ((c (make-rgba-canvas 64 64)))
    (unwind-protect
         (progn
           (canvas-clear c #xFFFFFFFF)
           (canvas-fill-hard-shadow c 10 10 20 20 :offset-x 4 :offset-y 4 :rgba #x161614FF)
           (check "canvas-fill-hard-shadow paints right & bottom L-strips only, not interior"
                  (and (= (pixel-at c 15 15) #xFFFFFFFF)
                       (= (pixel-at c 32 15) #x161614FF)
                       (= (pixel-at c 15 32) #x161614FF)
                       (= (pixel-at c 32 32) #x161614FF)
                       (= (pixel-at c 5 5) #xFFFFFFFF)))
           (canvas-fill-stipple-rect c 0 0 24 12 #xEFEADDFF #x161614FF :step 6 :stripe-w 2)
           (check "canvas-fill-stipple-rect draws alternating vertical print stripes"
                  (and (= (pixel-at c 0 4) #x161614FF)
                       (= (pixel-at c 1 4) #x161614FF)
                       (= (pixel-at c 3 4) #xEFEADDFF)
                       (= (pixel-at c 6 4) #x161614FF))))
      (destroy-rgba-canvas c)))

  ;; 4. Window frame geometry contract & distinct active vs inactive Title Flags
  (let* ((th (find-theme :litho-stone))
         (c1 (make-rgba-canvas 320 180))
         (c2 (make-rgba-canvas 320 180)))
    (unwind-protect
         (multiple-value-bind (cx cy cw ch mr tr fr cl)
             (draw-window-frame th c1 320 180 "Super-Workbench" :focused-p t :badge "SIDE2")
           (draw-window-frame th c2 320 180 "Super-Workbench" :focused-p nil)
           (check "litho draw-window-frame returns valid content bounds & 4 gadget rects"
                  (and (> cx 0) (> cy 20) (> cw 200) (> ch 100)
                       (= (length mr) 4) (= (length tr) 4) (= (length fr) 4) (= (length cl) 4)
                       (< (first mr) (first tr))
                       (< (first fr) (first cl))))
           (check "litho focused vs inactive title flag fills differ"
                  (/= (pixel-at c1 (+ (first tr) 4) (+ (second tr) 4))
                      (pixel-at c2 (+ (first tr) 4) (+ (second tr) 4)))))
      (destroy-rgba-canvas c1)
      (destroy-rgba-canvas c2)))

  ;; 5. Widget render sanity & 0 B idle render gate under :litho-stone
  (let* ((th (find-theme :litho-stone))
         (prev (active-theme))
         (c (make-rgba-canvas 420 260)))
    (unwind-protect
         (progn
           (set-active-theme th)
           (let* ((btn-ok (make-instance 'ui-button :label "Apply" :active-fn (lambda () t)))
                  (btn-dis (make-instance 'ui-button :label "Disabled" :enabled-p nil))
                  (chip (make-instance 'ui-presentation-chip :label "theme.lisp" :ptype :file))
                  (inp (make-instance 'ui-text-input :text "@lisp/theme.lisp"))
                  (tbl (make-instance 'ui-table :headers '("Slot" "Value")
                                      :rows '(("NAME" "LITHO-STONE") ("GC" "0 B"))))
                  (root (make-instance 'ui-root
                                       :children (list (make-instance 'ui-vstack :gap 6 :padding 8
                                                                      :children (list btn-ok btn-dis chip inp tbl))))))
             (ui-measure root 420 260)
             (ui-layout root 0 0 420 260)
             (ui-focus root inp)
             (ui-render root c th root)
             (check "litho widget tree paints non-empty pixels"
                    (> (distinct-octet-count
                        (let ((buf (make-array (* 4 64 64) :element-type '(unsigned-byte 8))))
                          (dotimes (i (length buf) buf)
                            (setf (aref buf i) (sb-sys:sap-ref-8 (canvas-sap c) i)))))
                       3))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (dotimes (i 128) (ui-render root c th root))
               (let ((delta (- (sb-ext:get-bytes-consed) before)))
                 (check (format nil "0 B widget render loop under :litho-stone (got ~D B)" delta)
                        (zerop delta))))))
      (set-active-theme prev)
      (destroy-rgba-canvas c)))

  ;; 5b. Selection text color inversion regression under :litho-stone and :litho-botanical
  ;;     Active selection fills with dark ink (carbon black / deep pine), so highlighted
  ;;     characters in Workbench Notes/Code (ui-code-view) must invert to bevel-ramp-fg.
  (let ((prev (active-theme))
        (c (make-rgba-canvas 420 120)))
    (unwind-protect
         (dolist (tid '(:litho-stone :litho-botanical))
           (let* ((th (find-theme tid))
                  (ar (theme-active-ramp th))
                  (sel-bg (bevel-ramp-base ar))
                  (sel-fg (bevel-ramp-fg ar))
                  (sample "PRE SELECTED TEXT POST")
                  (buf (generix.editor:make-editor-buffer :name "note.md" :text sample :syntax :markdown))
                  (view (make-instance 'wb::ui-code-view :buffer buf :app nil))
                  (root (make-instance 'ui-root :children (list view))))
             (check (format nil "~A selection active-ramp fg/bg WCAG contrast >= 4.5" tid)
                    (>= (wcag-contrast-ratio sel-fg sel-bg) 4.5d0))
             (set-active-theme th)
             (setf (generix.editor:buffer-mark buf) (cons 0 4)
                   (generix.editor:buffer-cursor-line buf) 0
                   (generix.editor:buffer-cursor-col buf) 17)
             (canvas-clear c #x000000FF)
             (ui-measure root 420 120)
             (ui-layout root 0 0 420 120)
             (ui-render root c th root)
             (let* ((font (wb::code-font view))
                    (gutter (wb::code-gutter view))
                    (row-h (wb::code-row-height view))
                    (text-x (+ (ui-draw-x view root) (wb::code-prose-margin view) gutter))
                    (sy (+ (ui-draw-y view root) 3))
                    (pre-w (canvas-measure-text c (subseq sample 0 4) :font font))
                    (sel-end-w (canvas-measure-text c (subseq sample 0 17) :font font))
                    (full-w (canvas-measure-text c sample :font font))
                    (sel-x0 (min 420 (+ text-x pre-w)))
                    (sel-x1 (min 420 (+ text-x sel-end-w)))
                    (full-x1 (min 420 (+ text-x full-w)))
                    (y1 (min 120 (+ sy row-h)))
                    (pre-dark-ink-pixels 0)
                    (dark-bg-pixels 0)
                    (bright-fg-pixels 0)
                    (post-dark-ink-pixels 0))
               (loop for py from sy below y1 do
                 (loop for px from text-x below (max text-x (- sel-x0 1))
                       for pix = (pixel-at c px py) do
                         (when (<= (wcag-luminance pix) 0.25d0) (incf pre-dark-ink-pixels)))
                 (loop for px from sel-x0 below sel-x1
                       for pix = (pixel-at c px py) do
                         (when (= pix sel-bg) (incf dark-bg-pixels))
                         (when (>= (wcag-luminance pix) 0.50d0) (incf bright-fg-pixels)))
                 (loop for px from (min 420 (+ sel-x1 2)) below full-x1
                       for pix = (pixel-at c px py) do
                         (when (<= (wcag-luminance pix) 0.25d0) (incf post-dark-ink-pixels))))
               (check (format nil "~A ui-code-view highlighted text inverts to bright ink on dark selection (pre=~D bg=~D bright-fg=~D post=~D)"
                              tid pre-dark-ink-pixels dark-bg-pixels bright-fg-pixels post-dark-ink-pixels)
                      (and (> pre-dark-ink-pixels 10)
                           (> dark-bg-pixels 100)
                           (> bright-fg-pixels 20)
                           (> post-dark-ink-pixels 10))))))
      (set-active-theme prev)
      (destroy-rgba-canvas c)))

  ;; 6. Nyxt Bridge theme parity across all 3 Litho themes
  (dolist (tid '(:litho-stone :litho-botanical :litho-charcoal))
    (let ((form (generix.nyxt-bridge:nyxt-theme-form tid)))
      (check (format nil "Nyxt bridge generates valid theme form for ~A" tid)
             (and (stringp form) (plusp (length form))
                  (search "background-color" form)))))

  ;; 6b. Live hot-reload upgrade regression: ordinary DEFUN -> DEFGENERIC
  ;; Simulates reloading lisp/theme.lisp into a pre-Litho running Generix image
  ;; where %recompute-theme-derived was an ordinary compiled function.
  (let ((prev-theme (active-theme))
        (reload-err nil))
    (unwind-protect
         (progn
           (fmakunbound 'generix.theme::%recompute-theme-derived)
           (setf (fdefinition 'generix.theme::%recompute-theme-derived)
                 (lambda (theme) theme))
           (check "pre-reload %recompute-theme-derived is ordinary function"
                  (not (typep (fdefinition 'generix.theme::%recompute-theme-derived)
                              'generic-function)))
           (handler-case
               (handler-bind ((warning #'muffle-warning))
                 (load (asdf:system-relative-pathname :generix "lisp/theme.lisp")))
             (error (c) (setf reload-err c)))
           (check (format nil "hot-reloading theme.lisp over ordinary defun succeeds (~A)" reload-err)
                  (null reload-err))
           (check "post-reload %recompute-theme-derived is generic-function"
                  (typep (fdefinition 'generix.theme::%recompute-theme-derived)
                         'generic-function))
           (check "post-reload all 3 Litho themes remain registered"
                  (every #'find-theme '(:litho-stone :litho-botanical :litho-charcoal))))
      (when prev-theme
        (ignore-errors (set-active-theme (theme-name prev-theme))))))

  ;; 7. Live Session (mock or headless wlroots capture) + Workbench Settings + 0 B idle gate
  (let ((capture-p (equal "1" (sb-ext:posix-getenv "GENERIX_LITHO_CAPTURE"))))
    (run-session-checks capture-p)))
