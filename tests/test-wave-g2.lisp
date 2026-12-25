;;;; Wave G2: the Meta-Run dialog and the Desktop Context Menu.
;;;; Run from the repository root after building the wlroots, font and PTY libraries.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
;; The Desktop Context Menu joins generix.asd at integration. Until then, load it here.
(unless (find-package '#:generix.desktop-menu)
  (load (merge-pathnames "../lisp/desktop-menu.lisp" *load-truename*)))

(defpackage #:generix.g2-test
  (:use #:cl #:generix.ui #:generix.protocol #:generix.hal #:generix.windows #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.session #:generix.palette
        #:generix.desktop-menu #:generix.test-helpers)
  (:local-nicknames (#:p #:generix.palette) (#:n #:generix.nyxt-bridge)))
(in-package #:generix.g2-test)

(defvar *library* (or (probe-file "build/libgenerix_hal.so") (truename "build/libhal_wlroots.so")))
(defmacro check (name form) `(run-check ,name ,form))

(defconstant +ctrl+ #x04)
(defconstant +alt+ #x08)

;;; ---------------------------------------------------------------------------
;;; Readline editing and query parsing: pure functions
;;; ---------------------------------------------------------------------------

(defun edit (text cursor keysym mods &optional (kill ""))
  (multiple-value-list (readline-edit text cursor keysym mods kill)))

(defun check-readline ()
  (let ((line "run foo-bar baz"))
    (check "Ctrl+A and Ctrl+E move to the start and the end of the line"
           (and (equal (list line 0 "") (edit line 7 #x61 +ctrl+))
                (equal (list line 15 "") (edit line 7 #x65 +ctrl+))))
    (check "Ctrl+Left and Alt+B jump back one word; Ctrl+Right and Alt+F jump forward"
           (and (= 12 (second (edit line 15 #xff51 +ctrl+)))
                (= 8 (second (edit line 12 #x62 +alt+)))
                (= 4 (second (edit line 8 #xff51 +ctrl+)))
                (= 3 (second (edit line 0 #xff53 +ctrl+)))
                (= 7 (second (edit line 3 #x66 +alt+)))
                (= 11 (second (edit line 7 #xff53 +ctrl+)))))
    (check "A move returns the same line object, so nothing is filtered again"
           (eq line (first (edit line 15 #xff51 +ctrl+))))
    (check "Ctrl+W kills back to the previous blank and remembers the text"
           (equal '("run foo-bar " 12 "baz") (edit line 15 #x77 +ctrl+)))
    (check "Ctrl+W takes a hyphenated word whole; Alt+Backspace stops at the hyphen"
           (and (equal '("run  baz" 4 "foo-bar") (edit line 11 #x77 +ctrl+))
                (equal '("run foo- baz" 8 "bar") (edit line 11 #xff08 +alt+))))
    (check "Ctrl+U kills to the start and Ctrl+K kills to the end"
           (and (equal '("foo-bar baz" 0 "run ") (edit line 4 #x75 +ctrl+))
                (equal '("run " 4 "foo-bar baz") (edit line 4 #x6b +ctrl+))))
    (check "Ctrl+Y yanks the killed text back at the cursor"
           (equal '("run baz foo-bar " 8 "baz ") (edit "run foo-bar " 4 #x79 +ctrl+ "baz ")))
    (check "Ctrl+D and Ctrl+H delete one character without touching the kill buffer"
           (and (equal '("run oo-bar baz" 4 "k") (edit line 4 #x64 +ctrl+ "k"))
                (equal '("runfoo-bar baz" 3 "k") (edit line 4 #x68 +ctrl+ "k"))))
    (check "Plain keys, Super chords and unknown chords are left to the text field"
           (and (null (readline-edit line 4 #x61 0))
                (null (readline-edit line 4 #x61 #x40))
                (null (readline-edit line 4 #x7a +ctrl+))))
    (check "Killing at the edge of the line changes nothing"
           (and (eq line (first (edit line 0 #x75 +ctrl+)))
                (eq line (first (edit line 15 #x6b +ctrl+)))))))

(defun check-parsing ()
  (check "Each of the six prefixes names its category and leaves the term"
         (loop for (query category term)
                 in '(("!fire fox" :apps "fire fox") (">quit" :cmds "quit") ("@tier1" :files "tier1")
                      ("#shell" :wins "shell") ("%lisp" :nyxt "lisp") ("? theme " :docs "theme")
                      ("plain" :all "plain") ("  !x" :apps "x") ("" :all ""))
               always (equal (list category term) (multiple-value-list (meta-run-parse-query query)))))
  (check "Chips run All, Apps, Cmds, Wins, Files, Web, Docs"
         (equal '("All" "Apps" "Cmds" "Wins" "Files" "Web" "Docs")
                (mapcar #'second *meta-run-categories*)))
  (check "Every candidate kind has one of the seven badges"
         (equal '("[APP]" "[APP]" "[APP]" "[CMD]" "[WIN]" "[WIN]" "[FILE]" "[NYXT]" "[NYXT]"
                  "[DOC]" "[DOC]" "[DOC]" "[SET]")
                (mapcar #'candidate-badge
                        '(:app :desk :bin :cmd :win :buf :file :nyxt-tab :nyxt-bookmark
                          :doc :proto :keymap :setting))))
  (check "The seven badges have seven colours"
         (= 7 (length (remove-duplicates
                       (mapcar (lambda (kind) (p::candidate-badge-color kind (active-theme)))
                               '(:app :cmd :win :file :nyxt-tab :doc :setting)))))))

(defun item (kind label &optional (detail ""))
  (make-instance 'palette-item :kind kind :label label :detail detail))

(defun check-ranking ()
  (let* ((items (list (item :bin "lispfmt") (item :file "lisp/tier1.lisp") (item :cmd "open-lisp-shell")
                      (item :app "Lisp Shell" "Generix LISP-SHELL") (item :win "lisp - notes")
                      (item :nyxt-tab "Common Lisp HyperSpec" "https://lisp.example/")
                      (item :setting "setting :lisp-indent") (item :doc "doc LISP_GUIDE")
                      (item :bin "grep") (item :desk "Text Editor" "Edit lisp and text files")))
         (blended (p::%rank-candidates items "lisp" :bonus :blend :strict-detail t))
         (kinds (mapcar #'palette-item-kind blended)))
    (check "One unprefixed query ranks matches from every category together"
           (and (= 9 (length blended)) (not (member "grep" blended :key #'palette-item-label :test #'equal))
                (subsetp '(:bin :file :cmd :app :win :nyxt-tab :setting :doc :desk) kinds)))
    (check "A label that starts with the query outranks one that only contains it"
           (< (position "Lisp Shell" blended :key #'palette-item-label :test #'equal)
              (position "open-lisp-shell" blended :key #'palette-item-label :test #'equal)))
    (check "Among equal matches a native application comes before a PATH executable"
           (< (position :app kinds) (position :bin kinds)))
    (check "A kind filter admits only its own candidates"
           (equal '(:file) (mapcar #'palette-item-kind
                                   (p::%rank-candidates items "lisp" :kinds '(:file) :bonus :blend))))
    (check "A command line with arguments still finds its program"
           (equal '("grep") (mapcar #'palette-item-label
                                    (p::%rank-candidates items "grep -rn lisp" :bonus :blend
                                                                                  :strict-detail t))))
    (check "The result limit is honoured"
           (= 3 (length (p::%rank-candidates items "" :bonus :blend :limit 3))))
    (check "The case-blind matcher scores as the downcasing one did"
           (equal '(1000 800 598 230 nil 100)
                  (list (p::%fuzzy-score "LISP" "lisp") (p::%fuzzy-score "li" "Lisp")
                        (p::%fuzzy-score "SP" "lisp") (p::%fuzzy-score "lsp" "lisp")
                        (p::%fuzzy-score "xyz" "lisp") (p::%fuzzy-score "" "lisp"))))))

;;; ---------------------------------------------------------------------------
;;; Desktop Context Menu: the model alone, with no session
;;; ---------------------------------------------------------------------------

(defun hover (state id)
  "Move the pointer onto the row of the item ID. Returns what the motion returned."
  (multiple-value-bind (x y) (desktop-menu-item-rect state id)
    (desktop-menu-handle-pointer-motion state (+ x 6) (+ y 6))))

(defun click (state id &optional (button 272))
  (multiple-value-bind (x y) (desktop-menu-item-rect state id)
    (desktop-menu-handle-button state (+ x 6) (+ y 6) button t)))

(defun inside-p (state depth left top right bottom)
  (multiple-value-bind (x y w h) (desktop-menu-panel-rect state depth)
    (and x (<= left x) (<= top y) (<= (+ x w) right) (<= (+ y h) bottom))))

(defun selected-id (state)
  (let ((item (desktop-menu-selected-item state)))
    (and item (desktop-menu-item-id item))))

(defun check-menu-tree ()
  (desktop-menu-reset-defaults)
  (check "Stock menu: Meta-Run, Super-Workbench, Terminal, four submenus, separator, Reload, Quit"
         (equal '(:meta-run :workbench :terminal :applications :layout :workspaces :theme
                  :separator :reload :quit)
                (mapcar #'desktop-menu-item-id *desktop-menu*)))
  (check "Applications lists the native desks (retired Agent Desk absent)"
         (equal '("File Browser" "Calendar & Agenda" "Weather" "Generix Relay" "Handbook" "Folio" "IRC"
                  "LLM Studio" "Diffusion Studio" "Side2 Mission Control" "Browser Desk"
                  "Display Arranger" "Screensaver" "Solitaire" "Mahjong Solitaire" "The Garden"
                  "LispCalc" "LispAmp" "Hardware Rack" "MicroBench"
                  "Generix Epoch" "Service Manager" "Passwords" "Process Inspector" "Settings Studio")
                (mapcar #'desktop-menu-item-label
                        (desktop-menu-item-children (find-desktop-menu-item :applications)))))
  (check "Each game resolves to its own launcher and icon"
         (loop for (id command) in '((:solitaire generix.solitaire:open-solitaire)
                                     (:mahjong generix.mahjong:open-mahjong)
                                     (:garden generix.garden:open-garden))
               for item = (find-desktop-menu-item id)
               always (and item (eq id (desktop-menu-item-icon item))
                           (eq command (generix.desktop-menu::resolve-command
                                        (desktop-menu-item-command item))))))
  (check "Layout offers BSP, Tabbed and Floating"
         (equal '(:bsp :tabbed :floating)
                (mapcar #'desktop-menu-item-argument
                        (desktop-menu-item-children (find-desktop-menu-item :layout)))))
  (check "Every stock leaf names a registered command"
         (labels ((leaves (items)
                    (loop for item in items
                          append (case (desktop-menu-item-kind item)
                                   (:action (list item))
                                   (:submenu (let ((children (desktop-menu-item-children item)))
                                               (and (listp children) (leaves children))))))))
           (every (lambda (item) (generix.desktop-menu::resolve-command (desktop-menu-item-command item)))
                  (leaves *desktop-menu*))))
  (check "Theme lists every registered theme and marks the active one"
         (let ((items (desktop-menu-theme-items nil)))
           (and (= (length items) (length (list-themes)))
                (equal (list (theme-name (active-theme)))
                       (loop for item in items
                             when (desktop-menu-item-checked item)
                               collect (desktop-menu-item-argument item)))))))

(defun check-menu-popup ()
  (desktop-menu-reset-defaults)
  (let ((state (make-desktop-menu-state)) (ran nil))
    (check "A new menu is closed, has no bounds and ignores input"
           (and (not (desktop-menu-open-p state)) (null (desktop-menu-bounds state))
                (null (desktop-menu-handle-pointer-motion state 10 10))
                (null (desktop-menu-handle-button state 10 10 272 t))
                (null (desktop-menu-handle-key state #xff54 0))))
    (desktop-menu-open-at state 300 200 1280 720)
    (check "Opening puts the root panel's corner at the pointer"
           (and (desktop-menu-open-p state) (= 1 (desktop-menu-depth state))
                (equal '(300 200) (subseq (multiple-value-list (desktop-menu-panel-rect state 0)) 0 2))
                (desktop-menu-dirty-p state)))
    (check "Hovering a leaf highlights it and opens no submenu"
           (and (hover state :terminal) (eq :terminal (selected-id state))
                (= 1 (desktop-menu-depth state))))
    (check "Motion that changes nothing asks for no redraw"
           (null (hover state :terminal)))
    (check "Hovering Applications opens its submenu to the right of the root"
           (and (hover state :applications) (= 2 (desktop-menu-depth state))
                (multiple-value-bind (x y w) (desktop-menu-panel-rect state 0)
                  (declare (ignore y))
                  (multiple-value-bind (sx) (desktop-menu-panel-rect state 1)
                    (< (+ x (floor w 2)) sx (+ x w))))))
    (check "The bounds cover the root and its submenu"
           (multiple-value-bind (x y w h) (desktop-menu-bounds state)
             (multiple-value-bind (sx sy sw sh) (desktop-menu-panel-rect state 1)
               (and (= x 300) (<= y (min 200 sy)) (= (+ x w) (+ sx sw)) (>= (+ y h) (+ sy sh))))))
    (check "Moving into the submenu highlights its row and keeps the cascade"
           (and (hover state :display-arranger) (eq :display-arranger (selected-id state))
                (= 2 (desktop-menu-depth state))))
    (check "Moving to another submenu swaps the cascade"
           (and (hover state :layout) (= 2 (desktop-menu-depth state))
                (desktop-menu-item-rect state :layout-tabbed)
                (null (desktop-menu-item-rect state :display-arranger))))
    (check "Moving to a leaf of the root closes the submenu"
           (and (hover state :reload) (= 1 (desktop-menu-depth state))))
    (check "A separator cannot be highlighted"
           (progn (hover state :separator) (null (selected-id state))))
    (check "A press off the menu dismisses it"
           (and (eq :dismissed (desktop-menu-handle-button state 5 5 272 t))
                (not (desktop-menu-open-p state))))

    ;; Edges
    (desktop-menu-open-at state 1275 715 1280 720)
    (check "Near the bottom right corner the root opens up and to the left of the pointer"
           (multiple-value-bind (x y w h) (desktop-menu-panel-rect state 0)
             (and (= (+ x w) 1275) (= (+ y h) 715))))
    (hover state :theme)
    (check "Its submenu flips to the left of the root and stays on the output"
           (multiple-value-bind (x) (desktop-menu-panel-rect state 0)
             (multiple-value-bind (sx sy sw) (desktop-menu-panel-rect state 1)
               (declare (ignore sy))
               (and (< sx x) (<= x (+ sx sw)) (inside-p state 1 0 0 1280 720)))))
    (desktop-menu-open-at state 2000 -50 640 480 :screen-x 1280 :screen-y 0)
    (check "A point off a second output is brought inside that output"
           (inside-p state 0 1280 0 1920 480))
    (desktop-menu-open-at state 2 2 200 120)
    (check "An output smaller than the menu pins the menu to its top left corner"
           (equal '(0 0) (subseq (multiple-value-list (desktop-menu-panel-rect state 0)) 0 2)))

    ;; Keyboard
    (desktop-menu-open-at state 300 200 1280 720)
    (check "Down selects the first row and Up from it wraps to the last"
           (and (eq :consumed (desktop-menu-handle-key state #xff54 0)) (eq :meta-run (selected-id state))
                (eq :consumed (desktop-menu-handle-key state #xff52 0)) (eq :quit (selected-id state))))
    (check "Up skips the separator"
           (progn (desktop-menu-handle-key state #xff52 0) (desktop-menu-handle-key state #xff52 0)
                  (eq :theme (selected-id state))))
    (check "Right enters the submenu and highlights its first row"
           (and (eq :consumed (desktop-menu-handle-key state #xff53 0)) (= 2 (desktop-menu-depth state))
                (equal (list :theme (theme-name (first (list-themes)))) (selected-id state))))
    (check "Left leaves the submenu and keeps the menu open"
           (and (eq :consumed (desktop-menu-handle-key state #xff51 0)) (= 1 (desktop-menu-depth state))
                (desktop-menu-open-p state) (eq :theme (selected-id state))))
    (check "Return enters a submenu too, and Escape leaves it"
           (and (eq :consumed (desktop-menu-handle-key state #xff0d 0)) (= 2 (desktop-menu-depth state))
                (eq :consumed (desktop-menu-handle-key state #xff1b 0)) (= 1 (desktop-menu-depth state))))
    (check "A Super chord is not the menu's to handle"
           (and (null (desktop-menu-handle-key state #x20 #x40)) (desktop-menu-open-p state)))
    (check "Escape at the root closes the menu"
           (and (eq :dismissed (desktop-menu-handle-key state #xff1b 0))
                (not (desktop-menu-open-p state))))

    ;; Live editing and actions
    (define-desktop-menu-item :g2-probe :label "G2 Probe" :shortcut "Super+G" :after :terminal
      :action (lambda (engine) (push (list :probe engine) ran)))
    (check "A defined item takes its place in the live tree"
           (equal '(:terminal :g2-probe :applications)
                  (subseq (mapcar #'desktop-menu-item-id *desktop-menu*) 2 5)))
    (desktop-menu-open-at state 300 200 1280 720 :engine :the-engine)
    (check "A left click runs the leaf with the engine, exactly once, and closes the menu"
           (and (eq :consumed (click state :g2-probe)) (equal '((:probe :the-engine)) ran)
                (not (desktop-menu-open-p state))))
    (check "The release that follows finds the menu closed"
           (null (desktop-menu-handle-button state 310 280 272 nil)))
    (define-desktop-menu-item :g2-probe :label "G2 Renamed")
    (check "Redefining an item changes it where it stands and keeps what was left out"
           (let ((item (find-desktop-menu-item :g2-probe)))
             (and (equal "G2 Renamed" (desktop-menu-item-label item))
                  (equal "Super+G" (desktop-menu-item-shortcut item))
                  (eq item (fourth *desktop-menu*)))))
    (define-desktop-menu-item :g2-nested :label "G2 Nested" :parent :layout :before :layout-tabbed
      :action (lambda (engine) (declare (ignore engine)) (push :nested ran)))
    (desktop-menu-open-at state 300 200 1280 720)
    (hover state :layout)
    (check "An item placed in a submenu is run from the keyboard with Return"
           (progn (desktop-menu-handle-key state #xff54 0)   ; BSP, the submenu's first row
                  (desktop-menu-handle-key state #xff54 0)   ; down to the new item
                  (and (eq :g2-nested (selected-id state))
                       (eq :consumed (desktop-menu-handle-key state #xff0d 0))
                       (eq :nested (first ran)) (not (desktop-menu-open-p state)))))
    (define-desktop-menu-item :g2-broken :label "G2 Broken" :command "NO-SUCH-COMMAND-G2")
    (desktop-menu-open-at state 300 200 1280 720)
    (check "An item whose command is not registered is greyed out and inert"
           (and (null (hover state :g2-broken)) (null (selected-id state))
                (eq :consumed (click state :g2-broken)) (desktop-menu-open-p state)))
    (check "Right and middle presses on the menu are swallowed without running anything"
           (let ((before (length ran)))
             (and (eq :consumed (click state :g2-probe 273)) (eq :consumed (click state :g2-probe 274))
                  (= before (length ran)) (desktop-menu-open-p state))))
    (remove-desktop-menu-item :g2-probe)
    (check "A removed item is gone the next time the menu opens"
           (progn (desktop-menu-open-at state 300 200 1280 720)
                  (and (null (desktop-menu-item-rect state :g2-probe))
                       (desktop-menu-item-rect state :terminal))))
    (setf *desktop-menu* (list (make-desktop-menu-item :id :only :label "Only" :action #'identity)))
    (desktop-menu-open-at state 300 200 1280 720)
    (check "Replacing the whole tree is honoured"
           (and (desktop-menu-item-rect state :only) (null (desktop-menu-item-rect state :terminal))))
    (desktop-menu-reset-defaults)
    (desktop-menu-open-at state 300 200 1280 720)
    (check "Reset restores the stock tree"
           (and (= 10 (length *desktop-menu*)) (null (find-desktop-menu-item :g2-nested))
                (desktop-menu-item-rect state :quit)))
    (desktop-menu-close state)))

(defun pixel (canvas x y)
  (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y (canvas-width canvas))))))

(defun consed (thunk)
  (sb-ext:gc :full t)
  (let ((before (settled-heap-bytes)))
    (funcall thunk)
    (- (settled-heap-bytes) before)))

(defun check-menu-idle (state canvas theme)
  (let ((bytes (consed (lambda ()
                         (dotimes (i 20000)
                           (desktop-menu-open-p state)
                           (desktop-menu-bounds state)
                           (desktop-menu-handle-pointer-motion state (mod i 1280) (mod i 720))
                           (desktop-menu-handle-button state (mod i 1280) 40 272 (evenp i))
                           (desktop-menu-handle-key state #xff54 0)
                           (desktop-menu-render state canvas theme)
                           (desktop-menu-close state))))))
    (check (format nil "20,000 rounds of input and painting on a closed menu allocated ~D B" bytes)
           (zerop bytes)))
  (desktop-menu-open-at state 300 200 1280 720)
  (hover state :applications)
  (multiple-value-bind (x y) (desktop-menu-item-rect state :applications)
    (let ((bytes (consed (lambda ()
                           (dotimes (i 20000)
                             (desktop-menu-handle-pointer-motion state (+ x 6 (mod i 3)) (+ y 6))
                             (desktop-menu-open-p state)
                             (desktop-menu-bounds state))))))
      (check (format nil "20,000 motions over one row of an open menu allocated ~D B" bytes)
             (zerop bytes))))
  (desktop-menu-close state))

(defun check-menu-render ()
  (desktop-menu-reset-defaults)
  (let ((state (make-desktop-menu-state)) (theme (active-theme)))
    (desktop-menu-open-at state 300 120 1280 900)
    (hover state :applications)
    (multiple-value-bind (x y w h) (desktop-menu-bounds state)
      (let ((canvas (make-rgba-canvas w h)))
        (unwind-protect
             (progn
               (canvas-clear canvas #x12345678)
               (check "Rendering paints the panels and marks the menu clean"
                      (and (desktop-menu-render state canvas theme) (not (desktop-menu-dirty-p state))))
               (multiple-value-bind (rx ry rw rh) (desktop-menu-panel-rect state 0)
                 (multiple-value-bind (sx sy sw) (desktop-menu-panel-rect state 1)
                   ;; The submenu overlaps the root's right edge, so sample the bottom edge
                   ;; at the left, where nothing lies over it.
                   (check "The root panel has a raised bevel: light top left, dark bottom"
                          (let ((face (pixel canvas (- (+ rx rw) x 12) (- (+ ry rh) y 12)))
                                (top (pixel canvas (- rx x) (- ry y)))
                                (bottom (pixel canvas (+ (- rx x) 12) (- (+ ry rh) y 1))))
                            (and (/= top face) (/= bottom face) (/= top bottom))))
                   (check "The submenu's left bevel lies over the root's right edge"
                          (= (pixel canvas (- sx x) (- (+ sy 20) y)) (pixel canvas (- rx x) (- ry y))))
                   (check "The armed Applications row is drawn in the active colours"
                          (multiple-value-bind (ix iy iw) (desktop-menu-item-rect state :applications)
                            (multiple-value-bind (tx ty) (desktop-menu-item-rect state :terminal)
                              (/= (pixel canvas (- (+ ix iw) x 30) (- (+ iy 3) y))
                                  (pixel canvas (- (+ tx iw) x 30) (- (+ ty 3) y))))))
                   (check "The submenu panel is painted beside the root"
                          (not (member (pixel canvas (- (+ sx (floor sw 2)) x) (- (+ sy 4) y))
                                       '(0 #x12345678))))
                   ;; Above the submenu, to the right of the root, there is no panel.
                   (check "Where no panel lies the canvas is cleared to transparent"
                          (and (> sy (+ ry 2))
                               (zerop (pixel canvas (- (+ sx sw) x 2) (- (+ ry 1) y))))))))
          (destroy-rgba-canvas canvas))))
    (let ((canvas (make-rgba-canvas 64 64)))
      (unwind-protect
           (progn
             (desktop-menu-close state)
             (canvas-clear canvas #x123456FF)
             (check "A closed menu paints nothing"
                    (let ((before (pixel canvas 10 10)))
                      (and (/= 0 before) (null (desktop-menu-render state canvas theme))
                           (= before (pixel canvas 10 10)))))
             (check-menu-idle state canvas theme))
        (destroy-rgba-canvas canvas)))))

;;; ---------------------------------------------------------------------------
;;; A headless session: Meta-Run as a window, and the menu against a live engine
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 10)))

(defun key (s sym &optional (mods 0))
  (hal-inject-key (session-backend s) 0 sym mods 1)
  (hal-inject-key (session-backend s) 0 sym mods 0)
  (pump s))

(defun type-text (s text)
  (loop for ch across text do (key s (char-code ch))))

(defun find-widget (root predicate)
  (or (when (funcall predicate root) root)
      (loop for child in (ui-active-children root) thereis (find-widget child predicate))))

(defun click-widget (s win node)
  (let* ((entry (window-entry win)) (root (ui-app-root (native-window-app win)))
         (x (+ (surface-entry-x entry) (ui-draw-x node root) 5))
         (y (+ (surface-entry-y entry) (ui-draw-y node root) 7)))
    (hal-inject-pointer-motion (session-backend s) (float x 1f0) (float y 1f0))
    (pump s 2)
    (assert (eq node (generix.ui::window-node-at win x y)))
    (dolist (state '(1 0))
      (hal-inject-pointer-button (session-backend s) 272 state 0)
      (pump s 4))))

(defun result-kinds (app)
  (remove-duplicates (mapcar #'palette-item-kind (meta-run-results app))))

(defun result-labels (app)
  (mapcar #'palette-item-label (meta-run-results app)))

(defun all-kinds (app)
  (remove-duplicates (mapcar #'palette-item-kind (p::%meta-run-all-items app))))

(defun field-of (app) (p::chooser-field app))
(defun cursor-of (app) (generix.ui::text-cursor (field-of app)))

(defun set-query (s app text)
  (p::edit-query app text)
  (pump s 1))

(defun seed-home ()
  "Give the test HOME one file at its top and one a directory down, and a hidden one."
  (let ((home (user-homedir-pathname)))
    (dolist (spec '("g2-notes.md" "Documents/g2-plan.txt" ".g2-secret.txt" "Documents/g2-photo.png"))
      (let ((path (merge-pathnames spec home)))
        (ensure-directories-exist path)
        (with-open-file (out path :direction :output :if-exists :supersede)
          (write-line "wave g2" out))))
    (refresh-home-files)))

(defvar *transport-calls* 0)
(defun counting-transport (endpoint operation source)
  (declare (ignore endpoint operation source))
  (incf *transport-calls*)
  "(\"ok\")")

(defun open-meta-run* (s &optional prefix)
  (let ((win (invoke-command 'open-meta-run prefix)))
    (pump s)
    win))

(defun check-meta-run-window (s)
  (let* ((eng (session-engine s)) (win (open-meta-run* s)) (app (and win (native-window-app win)))
         (entry (and win (window-entry win))))
    (check "OPEN-META-RUN opens the floating, focused Meta-Run dialog"
           (and (typep app 'meta-run-app) (eq win (meta-run-window))
                (surface-entry-floating-p entry)
                (= (engine-focused-surface-id eng) (surface-entry-id entry))
                (equal "Meta-Run" (app-title app))))
    (check "The dialog keeps a retained tree: chips, query field, candidate rows"
           (and (= 7 (length (p::%meta-run-chips app)))
                (every (lambda (type) (find-widget (ui-app-root app) (lambda (node) (typep node type))))
                       '(ui-vstack ui-hstack ui-scroll-view ui-text-input ui-button ui-label))
                (typep (field-of app) 'p::meta-run-field)
                (eq (field-of app) (ui-focused-node (ui-app-root app)))))
    (check "Candidates come from every source but Nyxt, which is not connected"
           (and (subsetp '(:app :cmd :win :file :doc :proto :setting :keymap :bin) (all-kinds app))
                (not (intersection '(:nyxt-tab :nyxt-bookmark :bookmark) (all-kinds app)))))
    (check "The older dialogs are not offered inside Meta-Run"
           (not (intersection (list (find-application 'command-palette) (find-application 'run-launcher)
                                    (find-application 'meta-run))
                              (mapcar #'palette-item-object (p::%meta-run-all-items app)))))
    (check "With no query the list is capped and starts with native applications"
           (and (= *meta-run-result-limit* (length (meta-run-results app)))
                (eq :app (palette-item-kind (first (meta-run-results app))))))

    ;; Blended search
    (type-text s "theme")
    (check "Typing without a prefix blends commands, files and settings at once"
           (and (equal "theme" (meta-run-query app)) (eq :all (meta-run-category app))
                (subsetp '(:cmd :file :setting) (result-kinds app))
                (equal "Theme Switcher" (first (result-labels app)))
                (find "lisp/theme.lisp" (result-labels app) :test #'equal)
                (find ":ACTIVE-THEME" (result-labels app) :test #'equal)))
    (set-query s app "tier1")
    (check "The same box finds a project file by name"
           (and (eq :file (palette-item-kind (first (meta-run-results app))))
                (equal "lisp/tier1.lisp" (first (result-labels app)))))

    ;; The six prefixes
    (flet ((only (query kinds)
             (set-query s app query)
             (and (meta-run-results app) (subsetp (result-kinds app) kinds))))
      (check "! narrows to applications and PATH executables"
             (and (only "!" '(:app :desk :bin)) (eq :apps (meta-run-category app))
                  (only "!sbcl" '(:app :desk :bin))
                  (equal "sbcl" (first (result-labels app)))))
      (check "> narrows to Generix commands"
             (and (only ">" '(:cmd)) (eq :cmds (meta-run-category app))
                  (only ">toggle-fullscreen" '(:cmd))
                  (equal "toggle-fullscreen" (first (result-labels app)))))
      (check "@ narrows to project and home files"
             (and (only "@" '(:file)) (eq :files (meta-run-category app))
                  (only "@g2-plan" '(:file))
                  (equal "~/Documents/g2-plan.txt" (first (result-labels app)))
                  (only "@g2-notes" '(:file))
                  (equal "~/g2-notes.md" (first (result-labels app)))
                  (only "@tier1" '(:file))
                  (equal "lisp/tier1.lisp" (first (result-labels app)))))
      (check "Hidden and binary home files are not offered"
             (progn (set-query s app "@g2")
                    (notany (lambda (label) (or (search "secret" label) (search "photo" label)))
                            (result-labels app))))
      (check "# narrows to open windows and buffers, without the dialog itself"
             (and (only "#" '(:win :buf)) (eq :wins (meta-run-category app))
                  (find "Settings" (result-labels app) :test #'search)
                  (notany (lambda (item) (eq entry (palette-item-object item))) (meta-run-results app))))
      (check "? narrows to docs, protocols, settings and keymaps"
             (and (only "?" '(:doc :proto :setting :keymap)) (eq :docs (meta-run-category app))
                  (only "?glossary" '(:doc))
                  (equal "UI_GLOSSARY" (first (result-labels app)))))
      (check "% names the Nyxt category, which is empty while disconnected"
             (progn (set-query s app "%")
                    (and (eq :nyxt (meta-run-category app)) (null (meta-run-results app))))))

    ;; Category chips
    (set-query s app "term")
    (check "Tab walks the chips in order and keeps the search term"
           (equal '((:apps "!term") (:cmds ">term") (:wins "#term") (:files "@term") (:nyxt "%term")
                    (:docs "?term") (:all "term"))
                  (loop repeat 7 do (key s #xff09)
                        collect (list (meta-run-category app) (meta-run-query app)))))
    (check "Shift+Tab walks them backwards"
           (equal '(:docs :nyxt :files)
                  (list (progn (key s #xff09 1) (meta-run-category app))
                        (progn (key s #xfe20 1) (meta-run-category app))
                        (progn (key s #xfe20 0) (meta-run-category app)))))
    (check "The field shows the rewritten query with the cursor at its end"
           (and (equal "@term" (ui-value (field-of app))) (= 5 (cursor-of app))))
    (flet ((chip (category)
             (find category (p::%meta-run-chips app) :key #'p::chip-category)))
      (click-widget s win (chip :cmds))
      (check "Clicking the Cmds chip filters to commands and leaves typing in the field"
             (and (eq :cmds (meta-run-category app)) (equal ">term" (meta-run-query app))
                  (eq (field-of app) (ui-focused-node (ui-app-root app)))
                  (subsetp (result-kinds app) '(:cmd))))
      (type-text s "i")
      (check "Typing after a chip click extends the search term"
             (equal ">termi" (meta-run-query app)))
      (click-widget s win (chip :cmds))
      (check "Clicking the active chip again returns to All"
             (and (eq :all (meta-run-category app)) (equal "termi" (meta-run-query app))))
      (click-widget s win (chip :docs))
      (click-widget s win (chip :all))
      (check "The All chip clears a filter set by another chip"
             (and (eq :all (meta-run-category app)) (equal "termi" (meta-run-query app)))))

    ;; Readline chords typed into the live dialog
    (set-query s app "")
    (type-text s "run foo-bar baz")
    (key s #x77 +ctrl+)
    (check "Ctrl+W kills the last word of the query and refilters"
           (and (equal "run foo-bar " (meta-run-query app)) (equal "run foo-bar " (ui-value (field-of app)))
                (= 12 (cursor-of app))))
    (key s #x61 +ctrl+)
    (check "Ctrl+A moves to the start without changing the query"
           (and (zerop (cursor-of app)) (equal "run foo-bar " (meta-run-query app))))
    (type-text s "!")
    (check "Typing at the start inserts there: the prefix now selects Apps"
           (and (equal "!run foo-bar " (meta-run-query app)) (= 1 (cursor-of app))
                (eq :apps (meta-run-category app))))
    (key s #xff53 +ctrl+)
    (check "Ctrl+Right jumps over a word" (= 4 (cursor-of app)))
    (key s #x66 +alt+)
    (check "Alt+F jumps over the next" (= 8 (cursor-of app)))
    (key s #xff51 +ctrl+)
    (check "Ctrl+Left jumps back" (= 5 (cursor-of app)))
    (key s #x6b +ctrl+)
    (check "Ctrl+K kills to the end of the line"
           (and (equal "!run " (meta-run-query app)) (= 5 (cursor-of app))))
    (key s #x79 +ctrl+)
    (key s #xff08 +alt+)
    (check "Ctrl+Y yanks the kill back and Alt+Backspace kills the word before the cursor"
           (equal "!run foo-" (meta-run-query app)))
    (key s #x65 +ctrl+) (key s #x62 +alt+) (key s #x65 +ctrl+)
    (check "Alt+B and Ctrl+E move back a word and to the end" (= 9 (cursor-of app)))
    (key s #xff50) (key s #xff53) (key s #xffff)
    (check "Home, Right and Delete still edit as before"
           (and (equal "!un foo-" (meta-run-query app)) (= 1 (cursor-of app))))
    (key s #xff57) (key s #xff51) (key s #x75 +ctrl+)
    (check "End, Left and Ctrl+U: kill to the start, keeping what follows the cursor"
           (and (equal "-" (meta-run-query app)) (zerop (cursor-of app))
                (eq :all (meta-run-category app))))
    (let ((uploads (ui-upload-count (ui-app-root app))))
      (key s #x65 +ctrl+)
      (check "Moving the cursor repaints the dialog, so the cursor is seen to move"
             (and (= 1 (cursor-of app)) (> (ui-upload-count (ui-app-root app)) uploads))))

    ;; Selection keys
    (set-query s app ">")
    (key s #xff54) (key s #xff54) (key s #x6e +ctrl+)
    (check "Down and Ctrl+N move the highlight" (= 3 (meta-run-selected-index app)))
    (key s #xff52) (key s #x70 +ctrl+)
    (check "Up and Ctrl+P move it back" (= 1 (meta-run-selected-index app)))
    (key s #xff56)
    (check "Page Down moves it eight rows" (= 9 (meta-run-selected-index app)))

    ;; Running
    (set-query s app ">no-such-command-g2")
    (key s #xff0d)
    (check "Return with nothing to run outside All and Apps leaves the dialog open"
           (and (null (meta-run-results app)) (eq win (meta-run-window))))
    (set-query s app "settings")
    (let ((chosen (first (meta-run-results app))) (ran 0))
      (setf (palette-item-action-fn chosen) (lambda () (incf ran)))
      (key s #xff0d)
      (check "Return runs the highlighted candidate once and closes the dialog"
             (and (= ran 1) (null (meta-run-window))
                  (or (not (surface-entry-active-p entry))
                      (surface-entry-hidden-p entry)))))))

(defun check-meta-run-opening (s)
  (let ((eng (session-engine s)))
    (let* ((win (meta-run-open-with-prefix "!")) (app (native-window-app win)))
      (pump s)
      (check "META-RUN-OPEN-WITH-PREFIX opens on the named category"
             (and (eq :apps (meta-run-category app)) (equal "!" (meta-run-query app))
                  (subsetp (result-kinds app) '(:app :desk :bin))))
      (check "Asked for another prefix, the open dialog is retargeted, not replaced"
             (and (eq win (open-meta-run* s ">")) (eq :cmds (meta-run-category app))
                  (eq win (meta-run-window))))
      (check "Asked for the category it shows, the dialog is dismissed"
             (and (null (open-meta-run* s #\>)) (null (meta-run-window)))))
    (let ((win (open-meta-run* s)))
      (check "OPEN-META-RUN with no prefix toggles: open, then closed"
             (and win (null (open-meta-run* s)) (null (meta-run-window)))))
    ;; Raw commands. Nothing is spawned: the spawner is replaced for the test.
    (let ((spawned nil) (original #'p::%spawn-raw-command))
      (unwind-protect
           (progn
             (setf (fdefinition 'p::%spawn-raw-command)
                   (lambda (command display xdisplay) (declare (ignore display xdisplay))
                     (push command spawned) command))
             (let* ((win (open-meta-run* s)) (app (native-window-app win)))
               (set-query s app "sbcl --version")
               (check "A program name with arguments matches the program"
                      (equal "sbcl" (first (result-labels app))))
               (key s #xff0d)
               (check "Return then runs the whole typed command line, not the bare program"
                      (and (equal '("sbcl --version") spawned) (null (meta-run-window)))))
             (let* ((win (open-meta-run* s "!")) (app (native-window-app win)))
               (set-query s app "!sbcl")
               (key s #xff0d 1)
               (check "Shift+Return runs the typed text even when a candidate matches"
                      (and (equal "sbcl" (first spawned)) (= 2 (length spawned))
                           (null (meta-run-window)))))
             (let* ((win (open-meta-run* s "@")) (app (native-window-app win)))
               (set-query s app "@rm -rf g2-nothing")
               (key s #xff0d 1)
               (check "Outside All and Apps a query is never run as a command"
                      (and (= 2 (length spawned)) (eq win (meta-run-window))))
               (key s #xff1b)
               (check "Escape closes the dialog" (null (meta-run-window)))))
        (setf (fdefinition 'p::%spawn-raw-command) original)))
    ;; A real candidate, end to end.
    (let* ((win (open-meta-run* s)) (app (native-window-app win)))
      (declare (ignorable app))
      (type-text s "@hal-abi")
      (key s #xff0d)
      (check "Return on a file opens it in the editor"
             (let ((editor (session-editor-win s)))
               (and (null (meta-run-window)) (native-window-live-p editor)
                    (equal "hal-abi.lisp"
                           (generix.editor:buffer-name
                            (generix.editor:editor-current-buffer (native-window-app editor))))))))
    (check "The two former dialogs still open under their old names"
           (let ((palette (open-command-palette)))
             (pump s)
             (prog1 (and (typep (native-window-app palette) 'command-palette-app)
                         (eq palette (session-palette-win s)))
               (let ((launcher (open-run-launcher)))
                 (pump s)
                 (assert (typep (native-window-app launcher) 'run-launcher-app))
                 (invoke-command 'close-window (window-entry launcher))
                 (pump s)))))
    (let ((launcher (invoke-command 'open-launcher nil)))
      (pump s)
      (let ((win (open-meta-run* s)))
        (check "Opening Meta-Run dismisses an open Run Launcher: choosers never stack"
               (and win (not (native-window-live-p launcher))
                    (not (native-window-live-p (session-launcher-win s)))))
        (check "Meta-Run lists the editor's buffers under #, by name and by the word buffer"
               (let ((app (native-window-app win)))
                 (set-query s app "#hal-abi")
                 (and (find-if (lambda (item) (and (eq :buf (palette-item-kind item))
                                                   (equal "hal-abi.lisp" (palette-item-label item))))
                               (meta-run-results app))
                      (progn (set-query s app "#buffer")
                             (member :buf (result-kinds app))))))
        (key s #xff1b)))
    (check "Focus returned to a window of the workspace"
           (/= (engine-focused-surface-id eng) +hal-handle-null+))))

(defun check-nyxt-passivity (s)
  (let ((transport n:*nyxt-transport*) (status n::*status*) (buffers n::*buffers*)
        (bookmarks n::*bookmarks*))
    (unwind-protect
         (progn
           (setf n:*nyxt-transport* 'counting-transport *transport-calls* 0
                 n::*status* :disconnected n::*buffers* nil n::*bookmarks* nil)
           (let* ((win (open-meta-run* s "%")) (app (native-window-app win)))
             (set-query s app "%lisp")
             (dotimes (i 3) (key s #xff09))
             (sleep 0.15) (pump s)
             (check "Disconnected: opening, typing and filtering never reach for Nyxt"
                    (and (zerop *transport-calls*) (not (n:nyxt-busy-p))
                         (not (intersection '(:nyxt-tab :nyxt-bookmark) (all-kinds app)))))
             (key s #xff1b))
           ;; Opening the chooser on a warm cache must present these exact objects.
           (let ((tab (make-instance 'n:nyxt-buffer :id "g2-tab"))
                 (bookmark (make-instance 'n:nyxt-bookmark :id "g2-bookmark")))
             (setf (n:nyxt-title tab) "Common Lisp HyperSpec" (n:nyxt-url tab) "https://example.invalid/clhs"
                   (n:nyxt-mode tab) "web" (n:nyxt-excerpt tab) ""
                   (n:nyxt-title bookmark) "Lisp Machines" (n:nyxt-url bookmark) "https://example.invalid/lispm"
                   (n:nyxt-mode bookmark) "" (n:nyxt-excerpt bookmark) ""
                   n::*status* :connected n::*buffers* (list tab) n::*bookmarks* (list bookmark))
             (let* ((win (open-meta-run* s "%")) (app (native-window-app win)))
               (check "Connected: % lists the cached tabs and bookmarks under the NYXT badge"
                      (and (equal '(:nyxt-tab :nyxt-bookmark)
                                  (mapcar #'palette-item-kind (meta-run-results app)))
                           (equal (list tab bookmark) (mapcar #'palette-item-object (meta-run-results app)))
                           (every (lambda (item) (equal "[NYXT]" (candidate-badge (palette-item-kind item))))
                                  (meta-run-results app))))
               (set-query s app "hyperspec")
               (check "An unprefixed query finds a Nyxt tab among everything else"
                      (find tab (meta-run-results app) :key #'palette-item-object))
               (sleep 0.15) (pump s)
               (check "Connected: listing reads the cache and still sends Nyxt nothing"
                      (and (zerop *transport-calls*) (not (n:nyxt-busy-p))))
               (key s #xff1b))))
      (setf n:*nyxt-transport* transport n::*status* status n::*buffers* buffers
            n::*bookmarks* bookmarks))))

(defun check-menu-with-engine (s)
  (desktop-menu-reset-defaults)
  (let* ((eng (session-engine s)) (state (make-desktop-menu-state))
         (activities (engine-activities eng)) (active (engine-active-activity eng))
         (other (find active activities :test-not #'eq)))
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (hover state :workspaces)
    (check "Workspaces lists the engine's Activities, then Rename and Next"
           (and (every (lambda (key) (desktop-menu-item-rect state (list :workspace key))) activities)
                (desktop-menu-item-rect state :workspace-rename)
                (desktop-menu-item-rect state :workspace-next)))
    (check "Choosing a workspace switches the Activity and closes the menu"
           (and other (eq :consumed (click state (list :workspace other)))
                (eq other (engine-active-activity eng)) (not (desktop-menu-open-p state))))
    (pump s)
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (hover state :workspaces)
    (check "Next Workspace moves on from the Activity now active"
           (let ((expected (or (second (member other activities)) (first activities))))
             (and (eq :consumed (click state :workspace-next))
                  (eq expected (engine-active-activity eng)))))
    (invoke-command 'switch-activity active) (pump s)
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (hover state :layout)
    (check "Layout > Floating changes the Activity's Layout Mode"
           (and (eq :consumed (click state :layout-floating)) (eq :floating (engine-layout-mode eng))))
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (hover state :layout)
    (check "Layout > BSP changes it back"
           (and (eq :consumed (click state :layout-bsp)) (eq :bsp (engine-layout-mode eng))))
    (pump s)
    (let ((original (theme-name (active-theme)))
          (target (find (active-theme) (list-themes) :test-not #'eq)))
      (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
      (hover state :theme)
      (check "Theme switches the desktop theme"
             (and (eq :consumed (click state (list :theme (theme-name target))))
                  (eq target (active-theme))))
      (invoke-command (generix.desktop-menu::resolve-command "SWITCH-THEME") original)
      (pump s))
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (check "The first item, Meta-Run..., opens the Meta-Run dialog"
           (and (eq :consumed (click state :meta-run)) (meta-run-window)))
    (pump s)
    (key s #xff1b)
    (desktop-menu-open-at state 200 150 (engine-output-width eng) (engine-output-height eng) :engine eng)
    (check "Quit Generix... opens the Quit Confirmation Dialog and leaves the session running"
           (and (eq :consumed (click state :quit)) (generix.session::quit-confirmation-p s)
                (generix.session::session-running-p s)))
    (pump s)
    (key s #xff1b)
    (check "Escape cancels the quit" (not (generix.session::quit-confirmation-p s)))))

(defun check-meta-run-idle (s)
  (let* ((win (open-meta-run* s)) (app (native-window-app win)) (root (ui-app-root app))
         (next-poll (generix.session::next-widget-poll s)))
    (type-text s "lisp")
    (key s #x61 +ctrl+)
    (generix.notifications:dismiss-notification :all)
    (flet ((measure (where &optional dialog)
             (pump s)
             ;; As in test-settings, finish finalizers and warm up after GC.
             ;; Counts are process-wide, even for a dialog with no repaints.
             (sb-ext:gc :full t)
             (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
             (dotimes (i 64) (session-step s :timeout-ms 0))
             (let ((uploads (when dialog (ui-upload-count dialog)))
                   (paints (when dialog (ui-paint-count dialog)))
                   (before (settled-heap-bytes)))
               (dotimes (i 4096) (session-step s :timeout-ms 0))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (check (format nil "4,096 idle session steps ~A allocated ~D B" where bytes)
                        (zerop bytes)))
               (when dialog
                 (check "An idle Meta-Run is neither repainted nor uploaded again"
                        (and (= uploads (ui-upload-count dialog))
                             (= paints (ui-paint-count dialog))))))))
      ;; A scheduled bar update (e.g. the clock changing minute) is real
      ;; desktop work, outside the two idle samples.
      (unwind-protect
           (progn
             (setf (generix.session::next-widget-poll s) most-positive-fixnum)
             (measure "with Meta-Run open" root)
             (key s #xff1b)
             (measure "after closing Meta-Run"))
        (setf (generix.session::next-widget-poll s) next-poll)))))

(with-checks ("Wave G2")
  (check-readline)
  (check-parsing)
  (check-ranking)
  (check-menu-tree)
  (check-menu-popup)
  (check-menu-render)
  (seed-home)
  (check "meta-run-app is APPLICATION-PROTOCOL compliant and registered"
         (and (protocol-compliance-report 'application-protocol 'meta-run-app)
              (find-application 'meta-run) (find-command 'open-meta-run)))
  ;; Nothing in this suite may reach a real browser: requests are counted, not sent.
  (setf n:*nyxt-transport* 'counting-transport
        n:*nyxt-socket-path* (namestring (merge-pathnames "g2-no-nyxt.socket" (user-homedir-pathname))))
  (let ((s (make-workspace-session :library *library* :headless-p t :nested-p nil :width 1280 :height 720
                                   :launch-inspector-p nil :launch-listener-p nil)))
    (unwind-protect
         (progn
           (pump s)
           (invoke-command 'open-settings nil)
           (pump s)
           (check-meta-run-window s)
           (check-meta-run-opening s)
           (check-nyxt-passivity s)
           (check-menu-with-engine s)
           (check-meta-run-idle s))
      (destroy-desktop-session s))))
