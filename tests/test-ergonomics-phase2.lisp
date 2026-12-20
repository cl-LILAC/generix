;;;; Phase 2 Ergonomics Wave test suite:
;;;;   1. Universal Right-Click Presentation Action Menu on ui-presentation-chip
;;;;      (typed 1-arg commands, separator, universal section, keyboard + mouse nav,
;;;;      auto-dismiss on outside click / Esc / Activity switch / lock-session)
;;;;   2. Right-click isolation on non-chip widgets (ui-text-input, ui-slider, ui-button,
;;;;      ui-cycle-button) + Super+Right direct inspect preserved + Front Panel mouse-doc
;;;;   3. Meta-Run Click-to-Supply Arguments (Context-First Enter, Tab & "Pick target on screen…"
;;;;      Target-Pick Mode illuminating native ui-presentation-chips across windows, click-to-supply, Esc cancel)
;;;;   4. Dark + Light + Motif headless wlroots screenshot captures + docstrings + 0 B idle gate

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ergonomics-phase2-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.ui #:generix.apps #:generix.palette
        #:generix.presentation-menu #:generix.front-panel #:generix.session
        #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ag #:generix.agentic)))
(in-package #:generix.ergonomics-phase2-tests)

;;; ---------------------------------------------------------------------------
;;; Test Domain Presentation Type, Typed Commands & Demo Native App
;;; ---------------------------------------------------------------------------

(define-presentation-type p2-artifact (presentation-object)
  "Test presentation type representing a build artifact for Phase 2 tests.")

(defclass p2-artifact-obj ()
  ((name :initarg :name :reader p2-artifact-name)
   (tag  :initarg :tag  :initform "v1" :reader p2-artifact-tag))
  (:documentation "Test CLOS presentation object for Phase 2."))

(defmethod present-object ((obj p2-artifact-obj))
  (values 'p2-artifact (format nil "Artifact ~A (~A)" (p2-artifact-name obj) (p2-artifact-tag obj))))

(defvar *p2-command-log* nil)

(define-command p2-deploy-artifact ((art p2-artifact))
    (:keybinding "Super+D")
  "Deploy the target P2-ARTIFACT."
  (push (list :deploy art) *p2-command-log*)
  art)

(define-command p2-verify-artifact ((art p2-artifact))
    (:keybinding nil)
  "Verify checksums on the target P2-ARTIFACT."
  (push (list :verify art) *p2-command-log*)
  art)

(defclass p2-demo-app (ui-window-app)
  ((chip-a    :accessor demo-chip-a)
   (chip-b    :accessor demo-chip-b)
   (text-in   :accessor demo-text-in)
   (slider    :accessor demo-slider)
   (plain-btn :accessor demo-plain-btn)
   (cycle-btn :accessor demo-cycle-btn)
   (btn-clicks :initform 0 :accessor demo-btn-clicks))
  (:documentation "Demo native window holding both ui-presentation-chips and ordinary non-chip widgets."))

(defun make-p2-demo-app (title art-a art-b)
  (let* ((app (make-instance 'p2-demo-app :title title))
         (ca (make-instance 'ui-presentation-chip
                            :label (format nil "~A [~A]" (p2-artifact-name art-a) (p2-artifact-tag art-a))
                            :object art-a :ptype 'p2-artifact))
         (cb (make-instance 'ui-presentation-chip
                            :label (format nil "~A [~A]" (p2-artifact-name art-b) (p2-artifact-tag art-b))
                            :object art-b :ptype 'p2-artifact))
         (ti (make-instance 'ui-text-input :value "Editable text"))
         (sl (make-instance 'ui-slider :value 50))
         (pb (make-instance 'ui-button :label "Plain Button"
                            :on-click (lambda () (incf (demo-btn-clicks app)))))
         (cy (make-instance 'ui-cycle-button :options '(:alpha :beta :gamma) :value :beta)))
    (setf (demo-chip-a app) ca
          (demo-chip-b app) cb
          (demo-text-in app) ti
          (demo-slider app) sl
          (demo-plain-btn app) pb
          (demo-cycle-btn app) cy)
    (ui-attach (ui-app-root app)
      (make-instance 'ui-vstack :padding 12 :gap 8 :children
        (list (make-instance 'ui-label :text title :font :ui-bold)
              ca cb ti sl pb cy)))
    app))

(defun pump (session &optional (n 4))
  (dotimes (i n)
    (session-step session :timeout-ms 10)))

(defun node-screen-center (win node)
  (let* ((entry (window-entry win))
         (root (ui-app-root (native-window-app win))))
    (values (+ (surface-entry-x entry) (ui-draw-x node root) (max 4 (floor (ui-w node) 2)))
            (+ (surface-entry-y entry) (ui-draw-y node root) (max 4 (floor (ui-h node) 2))))))

(defun move-pointer (session x y)
  (hal-inject-pointer-motion (session-backend session) (float x 1f0) (float y 1f0))
  (pump session 3))

(defun click-at (session x y &optional (button 272) (mods 0))
  (move-pointer session x y)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend session) button state mods)
    (pump session 3)))

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 3)))

;;; ---------------------------------------------------------------------------
;;; 1. Unit & Docstring Tests
;;; ---------------------------------------------------------------------------

(defun test-unit-and-docstrings ()
  (let* ((pm-missing (wb:audit-exported-docstrings '(:generix.presentation-menu)))
         (p2-palette-syms '(target-pick-candidate target-pick-candidate-x target-pick-candidate-y
                            target-pick-candidate-w target-pick-candidate-h target-pick-candidate-object
                            target-pick-candidate-ptype target-pick-candidate-label
                            target-pick-state target-pick-active-p target-pick-command
                            target-pick-ptype target-pick-candidates target-pick-hovered
                            collect-matching-presentation-targets meta-run-target-pick-state
                            meta-run-target-pick-active-p meta-run-enter-target-pick
                            meta-run-cancel-target-pick meta-run-target-pick-hit-test
                            meta-run-target-pick-handle-pointer-motion meta-run-target-pick-handle-button
                            meta-run-target-pick-handle-key))
         (p2-session-syms '(session-presentation-menu open-presentation-menu close-presentation-menu))
         (pal-missing (remove-if-not (lambda (r) (member (second r) p2-palette-syms))
                                     (wb:audit-exported-docstrings '(:generix.palette))))
         (ses-missing (remove-if-not (lambda (r) (member (second r) p2-session-syms))
                                     (wb:audit-exported-docstrings '(:generix.session)))))
    (when (or pm-missing pal-missing ses-missing)
      (format t "~&Missing docstrings: pm=~S pal=~S ses=~S~%" pm-missing pal-missing ses-missing))
    (run-check "All :generix.presentation-menu exports and Phase 2 exports pass audit-exported-docstrings"
      (and (null pm-missing) (null pal-missing) (null ses-missing))))

  (let* ((st (make-presentation-menu-state))
         (art (make-instance 'p2-artifact-obj :name "kernel-image" :tag "r42")))
    (run-check "PRESENTATION-MENU-STATE and TARGET-PICK-STATE are CLOS standard-objects"
      (and (typep st 'standard-object)
           (typep (meta-run-target-pick-state) 'standard-object)))
    (run-check "Applicable commands for P2-ARTIFACT include typed 1-arg commands and exclude dummy-arg 0-arg commands"
      (let ((names (mapcar #'command-name (presentation-menu-applicable-commands 'p2-artifact))))
        (and (member 'p2-deploy-artifact names)
             (member 'p2-verify-artifact names)
             (not (member 'lock-session names))
             (not (member 'toggle-mission-control names)))))
    ;; Keyboard nav j/k/arrows + Esc + screen clamping
    (presentation-menu-open-at st 1250 700 art 'p2-artifact :screen-w 1280 :screen-h 720)
    (multiple-value-bind (mx my mw mh) (presentation-menu-bounds st)
      (run-check "Menu clamps inside output bounds near bottom-right corner"
        (and (presentation-menu-open-p st)
             (<= (+ mx mw) 1280)
             (<= (+ my mh) 720))))
    (let ((ids (map 'list #'presentation-menu-item-id (presentation-menu-items st))))
      (run-check "Menu structure has header, typed commands, separator, and universal actions (Inspect/Splice/Copy/Stage)"
        (and (eq :header (first ids))
             (member 'p2-deploy-artifact ids)
             (member 'p2-verify-artifact ids)
             (member :separator ids)
             (member :inspect ids)
             (member :splice ids)
             (member :copy ids)
             (member :stage ids)
             (< (position 'p2-deploy-artifact ids) (position :separator ids))
             (< (position :separator ids) (position :inspect ids)))))
    ;; j moves down from none to first command, j again to second, k back to first, Esc closes
    (presentation-menu-handle-key st #x6a 0)
    (let ((first-sel (presentation-menu-item-id (presentation-menu-selected-item st))))
      (presentation-menu-handle-key st #x6a 0)
      (let ((second-sel (presentation-menu-item-id (presentation-menu-selected-item st))))
        (presentation-menu-handle-key st #x6b 0)
        (let ((back-sel (presentation-menu-item-id (presentation-menu-selected-item st))))
          (presentation-menu-handle-key st #xff1b 0)
          (run-check "Keyboard navigation (j/k/Esc) steps selectable rows and closes cleanly"
            (and (eq first-sel 'p2-deploy-artifact)
                 (eq second-sel 'p2-verify-artifact)
                 (eq back-sel 'p2-deploy-artifact)
                 (not (presentation-menu-open-p st)))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Full Headless Compositor Integration + Visual Captures + 0 B Idle Gate
;;; ---------------------------------------------------------------------------

(defun test-compositor-phase2 ()
  (let* ((s (make-workspace-session :library "build/libhal_wlroots.so"
                                    :nested-p nil :headless-p t
                                    :width 1280 :height 720 :refresh-hz 60
                                    :initial-layout :master-stack
                                    :launch-listener-p t :launch-inspector-p t))
         (eng (session-engine s))
         (hal (session-backend s))
         (orig-theme (theme-name (active-theme)))
         (art1 (make-instance 'p2-artifact-obj :name "generix-core" :tag "v2.1"))
         (art2 (make-instance 'p2-artifact-obj :name "wlroots-shim" :tag "v0.20"))
         (art3 (make-instance 'p2-artifact-obj :name "cadr-font" :tag "v1.4"))
         (art4 (make-instance 'p2-artifact-obj :name "litho-theme" :tag "v4.0")))
    (unwind-protect
         (let* ((app1 (make-p2-demo-app "Artifacts Deck A" art1 art2))
                (app2 (make-p2-demo-app "Artifacts Deck B" art3 art4))
                (win1 (make-native-lisp-window eng app1 :app-id "p2-demo-a"))
                (win2 (make-native-lisp-window eng app2 :app-id "p2-demo-b")))
           (push win1 (session-native-windows s))
           (push win2 (session-native-windows s))
           ;; Close Listener & Inspector initially so Deck A & Deck B tile side-by-side cleanly for captures
           (when (session-listener-win s)
             (invoke-command 'close-window (window-entry (session-listener-win s))))
           (when (session-inspector-win s)
             (invoke-command 'close-window (window-entry (session-inspector-win s))))
           (engine-reconfigure-surfaces eng)
           (set-active-theme :litho-charcoal)
           (pump s 6)

           ;; A. Front Panel Mouse-Documentation Strip single source of truth
           (multiple-value-bind (cx cy) (node-screen-center win1 (demo-chip-a app1))
             (move-pointer s cx cy)
             (let ((fp (session-front-panel s)))
               (run-check "Front Panel mouse-doc advertises 'Actions menu' for right-click on ui-presentation-chip"
                 (string= "Actions menu" (front-panel-mouse-doc-right fp)))))

           (multiple-value-bind (bx by) (node-screen-center win1 (demo-plain-btn app1))
             (move-pointer s bx by)
             (let ((fp (session-front-panel s)))
               (run-check "Front Panel mouse-doc keeps 'Super+Right: inspect' on ordinary non-chip widgets"
                 (string= "Super+Right: inspect" (front-panel-mouse-doc-right fp)))))

           ;; B. Right-click isolation on non-chip widgets
           (multiple-value-bind (tx ty) (node-screen-center win1 (demo-text-in app1))
             (click-at s tx ty 273 0))
           (let ((after-text (presentation-menu-open-p (session-presentation-menu s))))
             (multiple-value-bind (sx sy) (node-screen-center win1 (demo-slider app1))
               (click-at s sx sy 273 0))
             (let ((after-slider (presentation-menu-open-p (session-presentation-menu s))))
               (multiple-value-bind (bx by) (node-screen-center win1 (demo-plain-btn app1))
                 (click-at s bx by 273 0))
               (let ((after-btn (presentation-menu-open-p (session-presentation-menu s))))
                 ;; ui-cycle-button right-click keeps native reverse-cycle (:beta -> :alpha) and never opens menu
                 (multiple-value-bind (cyx cyy) (node-screen-center win1 (demo-cycle-btn app1))
                   (click-at s cyx cyy 273 0))
                 (run-check "Right-click on ui-text-input, ui-slider, ui-button, and ui-cycle-button never opens Action Menu (cycle preserves native right-click)"
                   (and (not after-text) (not after-slider) (not after-btn)
                        (not (presentation-menu-open-p (session-presentation-menu s)))
                        (eq :alpha (ui-value (demo-cycle-btn app1))))))))

           ;; C. Right-click on ui-presentation-chip opens Presentation Action Menu + Visual Captures (Dark, Light, Motif)
           (multiple-value-bind (cx cy) (node-screen-center win1 (demo-chip-a app1))
             (click-at s cx cy 273 0)
             (let ((menu (session-presentation-menu s)))
               (run-check "Right-click on ui-presentation-chip opens compositor Presentation Action Menu for live object"
                 (and (presentation-menu-open-p menu)
                      (eq art1 (presentation-menu-object menu))
                      (eq 'p2-artifact (presentation-menu-ptype menu))))
               ;; Highlight first typed command for crisp visual capture
               (send-key s #x6a 0)
               (pump s 4)
               (run-check "Captured dark Litho screenshot of Presentation Action Menu"
                 (capture-session-png s "build/p2-action-menu-dark.png"))
               ;; Light Litho theme capture
               (set-active-theme :litho-stone)
               (setf (presentation-menu-dirty-p menu) t)
               (pump s 4)
               (run-check "Captured light Litho screenshot of Presentation Action Menu"
                 (capture-session-png s "build/p2-action-menu-light.png"))
               ;; Motif Classic theme capture
               (set-active-theme :motif-indigo)
               (setf (presentation-menu-dirty-p menu) t)
               (pump s 4)
               (run-check "Captured Motif screenshot of Presentation Action Menu"
                 (capture-session-png s "build/p2-action-menu-motif.png"))
               (set-active-theme :litho-charcoal)
               (setf (presentation-menu-dirty-p menu) t)
               (pump s 4)

               ;; Press Enter on highlighted typed command (p2-deploy-artifact) -> executes on art1 & closes menu
               (setf *p2-command-log* nil)
               (send-key s #xff0d 0)
               (pump s 3)
               (run-check "Pressing Enter in Presentation Action Menu invokes typed command on live CLOS object and closes menu"
                 (and (not (presentation-menu-open-p menu))
                      (equal (list (list :deploy art1)) *p2-command-log*)))

               ;; Re-open and click universal actions: Copy, Stage for Agent, Splice into REPL, Inspect
               (click-at s cx cy 273 0)
               (multiple-value-bind (ix iy iw ih) (presentation-menu-item-rect menu :copy)
                 (click-at s (+ ix (floor iw 2)) (+ iy (floor ih 2)) 272 0))
               (run-check "Clicking 'Copy' copies presentation text to Wayland clipboard and closes menu"
                 (and (not (presentation-menu-open-p menu))
                      (search "generix-core" (or (backend-clipboard-get hal) ""))))

               (ag:unstage-agent-object)
               (click-at s cx cy 273 0)
               (multiple-value-bind (ix iy iw ih) (presentation-menu-item-rect menu :stage)
                 (click-at s (+ ix (floor iw 2)) (+ iy (floor ih 2)) 272 0))
               (run-check "Clicking 'Stage for Agent' stages live CLOS object via generix.agentic:stage-for-agent"
                 (and (not (presentation-menu-open-p menu))
                      (eq art1 (ag:staged-agent-object))))

               (click-at s cx cy 273 0)
               (multiple-value-bind (ix iy iw ih) (presentation-menu-item-rect menu :splice)
                 (click-at s (+ ix (floor iw 2)) (+ iy (floor ih 2)) 272 0))
               (let* ((lwin (session-listener-win s))
                      (lapp (and lwin (native-window-app lwin))))
                 (run-check "Clicking 'Splice into REPL' splices live CLOS object into Listener"
                   (and lapp (search "(%obj" (listener-app-input-buffer lapp)))))
               (when (session-listener-win s)
                 (invoke-command 'close-window (window-entry (session-listener-win s))))
               (pump s 3)

               (click-at s cx cy 273 0)
               (multiple-value-bind (ix iy iw ih) (presentation-menu-item-rect menu :inspect)
                 (click-at s (+ ix (floor iw 2)) (+ iy (floor ih 2)) 272 0))
               (let* ((iwin (session-inspector-win s))
                      (iapp (and iwin (native-window-app iwin))))
                 (run-check "Clicking 'Inspect' opens Object Inspector on live CLOS object"
                   (and iapp (eq art1 (inspector-app-target iapp)))))

               ;; Super+Right direct inspect still works without opening Presentation Action Menu
               (multiple-value-bind (c2x c2y) (node-screen-center win1 (demo-chip-b app1))
                 (click-at s c2x c2y 273 #x40)
                 (let ((iapp (native-window-app (session-inspector-win s))))
                   (run-check "Super+Right directly inspects chip without opening Presentation Action Menu"
                     (and (not (presentation-menu-open-p menu))
                          (eq art2 (inspector-app-target iapp))))))
               (when (session-inspector-win s)
                 (invoke-command 'close-window (window-entry (session-inspector-win s))))
               (pump s 3)

               ;; Auto-dismiss checks: outside click, Activity switch, lock-session
               (click-at s cx cy 273 0)
               (click-at s 10 10 272 0)
               (let ((dismissed-outside (not (presentation-menu-open-p menu))))
                 (click-at s cx cy 273 0)
                 (invoke-command 'switch-activity :web)
                 (let ((dismissed-activity (not (presentation-menu-open-p menu))))
                   (invoke-command 'switch-activity :dev)
                   (pump s 3)
                   (click-at s cx cy 273 0)
                   (invoke-command 'lock-session nil)
                   (let ((dismissed-lock (not (presentation-menu-open-p menu))))
                     (invoke-command 'unlock-session nil)
                     (pump s 3)
                     (run-check "Presentation Action Menu auto-dismisses on outside click, Activity switch, and session lock"
                       (and dismissed-outside dismissed-activity dismissed-lock)))))))

           ;; D. Meta-Run Context-First Fast Path + Target-Pick Mode (lighting ui-presentation-chips across windows!)
           ;; 1) Context-First Enter: open Meta-Run with art1 as context object, select >p2-deploy-artifact, press Enter
           (setf *p2-command-log* nil)
           (let* ((mr-win (meta-run-open-with-prefix ">p2-deploy-artifact" s))
                  (mr-app (native-window-app mr-win)))
             (meta-run-refresh-candidates mr-app eng :query ">p2-deploy-artifact" :context-object art1)
             (pump s 3)
             (let ((lit-preview (meta-run-lit-target-count mr-app))
                   (labels (mapcar #'palette-item-label (meta-run-results mr-app))))
               (run-check "Meta-Run lights all 4 matching ui-presentation-chips across both native windows and offers 'Pick target on screen…'"
                 (and (= 4 lit-preview)
                      (string= "p2-deploy-artifact" (first labels))
                      (string= "Pick target on screen…" (second labels)))))
             (send-key s #xff0d 0)
             (pump s 3)
             (run-check "Context-first Enter invokes typed command immediately on compatible context object"
               (and (null (meta-run-window))
                    (equal (list (list :deploy art1)) *p2-command-log*))))

           ;; 2) Target-Pick Mode via Tab: open Meta-Run on >p2-verify-artifact, press Tab -> enters Target-Pick Mode
           (setf *p2-command-log* nil)
           (let ((mr-win (meta-run-open-with-prefix ">p2-verify-artifact" s)))
             (declare (ignore mr-win))
             (pump s 3)
             (send-key s #xff09 0) ;; Tab
             (pump s 3)
             (run-check "Pressing Tab on highlighted typed command dismisses Meta-Run and enters Target-Pick Mode with 4 lit chips"
               (and (null (meta-run-window))
                    (meta-run-target-pick-active-p)
                    (eq 'p2-verify-artifact (target-pick-command (meta-run-target-pick-state)))
                    (= 4 (length (target-pick-candidates (meta-run-target-pick-state))))
                    (= 4 (generix.tier1:target-light-count))))
             ;; Capture dark & light screenshots of Target-Pick Mode lighting chips across both native windows!
             (run-check "Captured dark Litho screenshot of Meta-Run Target-Pick Mode"
               (capture-session-png s "build/p2-target-pick-dark.png"))
             (set-active-theme :litho-stone)
             (pump s 4)
             (run-check "Captured light Litho screenshot of Meta-Run Target-Pick Mode"
               (capture-session-png s "build/p2-target-pick-light.png"))
             (set-active-theme :litho-charcoal)
             (pump s 3)

             ;; Click art4 chip in Window B -> supplies live CLOS art4 directly to p2-verify-artifact & clears lights!
             (multiple-value-bind (c4x c4y) (node-screen-center win2 (demo-chip-b app2))
               (click-at s c4x c4y 272 0))
             (run-check "Clicking lit chip in Window B supplies live CLOS object to command and clears Target-Pick Mode & lights"
               (and (not (meta-run-target-pick-active-p))
                    (zerop (generix.tier1:target-light-count))
                    (equal (list (list :verify art4)) *p2-command-log*))))

           ;; 3) Target-Pick Mode via selecting "Pick target on screen…" + Esc cancel
           (let ((mr-win (meta-run-open-with-prefix ">p2-deploy-artifact" s)))
             (declare (ignore mr-win))
             (pump s 3)
             (send-key s #xff54 0) ;; Down -> highlights "Pick target on screen…"
             (send-key s #xff0d 0) ;; Enter -> enters Target-Pick Mode
             (pump s 3)
             (let ((entered-p (and (meta-run-target-pick-active-p)
                                   (= 4 (generix.tier1:target-light-count)))))
               (send-key s #xff1b 0) ;; Esc -> cancels cleanly
               (pump s 3)
               (run-check "Selecting 'Pick target on screen…' enters Target-Pick Mode and Esc cancels cleanly with 0 lit targets"
                 (and entered-p
                      (not (meta-run-target-pick-active-p))
                      (zerop (generix.tier1:target-light-count))))))

           ;; E. Strict 0 B steady-state idle allocation gate (4,096 ticks)
           (generix.notifications:dismiss-notification :all)
           (dotimes (i 64) (session-step s :timeout-ms 0))
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (format t "~&  4096 idle ticks after Phase 2 interactions: ~D B~%" bytes)
               (run-check "0 B steady-state idle allocation across 4,096 ticks after Phase 2"
                 (zerop bytes)))))
      (meta-run-cancel-target-pick eng)
      (close-presentation-menu s)
      (set-active-theme orig-theme)
      (destroy-desktop-session s))))

(ensure-directories-exist "build/")
(with-checks ("Generix Ergonomics Wave — Phase 2")
  (test-unit-and-docstrings)
  (test-compositor-phase2))
(format t "~&Ergonomics Phase 2 checks passed.~%")
