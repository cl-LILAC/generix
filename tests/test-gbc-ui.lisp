;;;; Standalone CHROMA Studio UI tests (mock backend, zero-alloc idle gate,
;;;; interactive pointer/keyboard checks, and optional 1280x800 demo PNG capture).
;;;;
;;;;   HOME=/tmp/generix-test-gbc-ui sbcl --noinform --non-interactive \
;;;;     --load tests/test-gbc-ui.lisp
;;;;
;;;;   GENERIX_GBC_CAPTURE=1 HOME=/tmp/generix-test-gbc-ui sbcl --noinform \
;;;;     --non-interactive --load tests/test-gbc-ui.lisp

(require :sb-posix)
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-gbc-ui/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1))

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/gbc-studio")
(asdf:load-system "generix/file-browser")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-ui-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:fb #:generix.fb-backend)))
(in-package #:generix.gbc-ui-tests)

(defun check (label ok &optional detail)
  (record-check label ok detail))

;;; ---------------------------------------------------------------------------
;;; Headless Session & Input Helpers
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (n 4))
  (loop repeat n do (session-step s :timeout-ms 8)))

(defun inject-motion (s x y)
  (let ((b (session-backend s)))
    (if (typep b 'fb:lisp-framebuffer-backend)
        (fb:fb-inject-pointer-motion b (float x 1f0) (float y 1f0))
        (hal-inject-pointer-motion b (float x 1f0) (float y 1f0)))))

(defun inject-button (s state &optional (code 272) (mods 0))
  (let ((b (session-backend s)))
    (if (typep b 'fb:lisp-framebuffer-backend)
        (fb:fb-inject-pointer-button b code state mods)
        (hal-inject-pointer-button b code state mods))))

(defun inject-key (s keycode keysym modifiers state)
  (let ((b (session-backend s)))
    (if (typep b 'fb:lisp-framebuffer-backend)
        (fb:fb-inject-key b keycode keysym modifiers state)
        (hal-inject-key b keycode keysym modifiers state))))

(defun point-at (s win node local-x local-y)
  (let ((root (ui-app-root (native-window-app win)))
        (entry (window-entry win)))
    (inject-motion s
                   (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) local-x)
                   (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) local-y))
    (pump s 2)))

(defun click-node (s win node &optional (local-x 8) (local-y 8))
  (pump s 2)
  (point-at s win node local-x local-y)
  (inject-button s 1)
  (pump s 2)
  (inject-button s 0)
  (pump s 2))

(defun click-id (s win app id)
  (let ((node (gbc::%studio-widget app id)))
    (assert node () "CHROMA Studio widget ~S not found" id)
    (click-node s win node 8 8)))

(defun call-with-gbc-session (capture fn)
  (let ((wlroots (probe-file "build/libhal_wlroots.so"))
        (mock-so (probe-file "build/libhal_mock.so")))
    (cond
      ((and capture wlroots)
       (let ((s (make-workspace-session :library "build/libhal_wlroots.so"
                                        :nested-p nil :headless-p t
                                        :width 1280 :height 800
                                        :launch-listener-p nil :launch-inspector-p nil)))
         (unwind-protect (funcall fn s) (destroy-desktop-session s))))
      ((and (not capture) mock-so)
       (let ((s (make-workspace-session :library "build/libhal_mock.so"
                                        :nested-p nil :headless-p t
                                        :width 1280 :height 800
                                        :launch-listener-p nil :launch-inspector-p nil)))
         (unwind-protect (funcall fn s) (destroy-desktop-session s))))
      (t
       ;; Pure-Lisp framebuffer backend fallback (requires zero C .so builds)
       (let* ((names '(load-hal-library make-c-hal-backend destroy-c-hal-backend))
              (old (mapcar #'symbol-function names))
              (factory (lambda (&key (width 1280) (height 800) (refresh-hz 60) &allow-other-keys)
                         (let ((b (fb:make-lisp-framebuffer-backend
                                   :width width :height height :refresh-hz refresh-hz)))
                           (backend-start b)
                           b))))
         (unwind-protect
              (progn
                (setf (symbol-function 'load-hal-library) #'identity
                      (symbol-function 'make-c-hal-backend) factory
                      (symbol-function 'destroy-c-hal-backend) #'backend-stop)
                (let ((s (make-workspace-session :headless-p t :nested-p nil
                                                 :width 1280 :height 800
                                                 :launch-listener-p nil :launch-inspector-p nil)))
                  (unwind-protect (funcall fn s) (destroy-desktop-session s))))
           (mapc (lambda (sym orig) (setf (symbol-function sym) orig)) names old)))))))

;;; ---------------------------------------------------------------------------
;;; 1. Presentations, Inspector & Application Registration Tests
;;; ---------------------------------------------------------------------------

(defun bank-display-tests ()
  (flet ((address-line (obj)
           (let ((body (make-instance 'generix.apps::item-list)))
             (inspect-object obj body)
             (second (generix.apps::list-model body)))))
    (dolist (case '((-1 "$4120"    "ANY" "$4120 target")
                    (0  "00:$4120" "00"  "$4120 (bank 0) target")
                    (10 "0A:$4120" "0A"  "$4120 (bank 10) target")))
      (destructuring-bind (bank addr bank-label agent-text) case
        (let* ((sym (make-instance 'gbc:gbc-symbol :name "target" :bank bank :address #x4120))
               (bp (make-instance 'gbc:gbc-breakpoint :address #x4120 :bank bank :length 3))
               (m (gbc:make-mock-gbc-machine)))
          (check (format nil "Symbol chip and printer preserve address with bank ~D" bank)
                 (and (equal (nth-value 1 (present-object sym)) (format nil "#<SYM target ~A>" addr))
                      (search (format nil "target ~A>" addr) (princ-to-string sym))))
          (check (format nil "Inspector preserves address, kind and length with bank ~D" bank)
                 (and (equal (address-line sym) (format nil "Address ~A   Kind label" addr))
                      (equal (address-line bp) (format nil "Address $4120   Bank ~A   Length 3" bank-label))))
          (gbc:gbc-add-breakpoint m #x4120 :bank bank :symbol-name "target")
          (check (format nil "Agent retains breakpoint name with bank ~D" bank)
                 (search agent-text (gbc::%format-breakpoints-lines m)))))))
  (dolist (id '(-1 0 3))
    (let ((ev (gbc::make-gbc-stop-event :reason :frame :bp-id id :pc #x1234
                                        :addr #xC001 :bank 2 :cycles-run 57)))
      (check (format nil "Stop fields stay aligned with breakpoint ID ~D" id)
             (equal (gbc::%format-stop-event-text ev)
                    (format nil "frame~A @ PC=$1234 addr=$C001 bank=2 cycles=57"
                            (if (minusp id) "" (format nil " (bp #~D)" id))))))))

(defun symbol-filter-tests (app)
  (let* ((m (gbc:studio-machine app))
         (old-table (gbc:gbc-symbol-table m))
         (old-query (gbc::%studio-symbol-filter app))
         (widget (gbc::%studio-widget app :symbol-table)))
    (flet ((first-name (query)
             (gbc::%studio-apply-symbol-filter app query)
             (second (first (ui-rows widget)))))
      (unwind-protect
           (progn
             (setf (gbc:gbc-symbol-table m) nil)
             (check "Absent symbols prompt for an address"
                    (search "no symbols loaded" (first-name "missing")))
             (setf (gbc:gbc-symbol-table m) (gbc:make-symbol-table))
             (check "Loaded empty table has its own message"
                    (search "empty symbol table" (first-name "missing")))
             (setf (gbc:gbc-symbol-table m)
                   (gbc:make-symbol-table (list (make-instance 'gbc:gbc-symbol :name "target"))))
             (check "A filter miss leaves the loaded symbol available"
                    (and (search "no matches" (first-name "missing"))
                         (equal "target" (first-name "")))))
        (setf (gbc:gbc-symbol-table m) old-table)
        (gbc::%studio-apply-symbol-filter app old-query)))))

(defun presentation-tests ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (cpu (gbc:gbc-snapshot-cpu m))
         (sp (first (gbc:gbc-oam-entries m)))
         (tile (make-instance 'gbc:gbc-vram-tile :bank 0 :index 1 :address #x8010
                              :pixels (make-array 16 :element-type '(unsigned-byte 8) :initial-element #xAA)))
         (pal (first (multiple-value-list (gbc:gbc-palettes m))))
         (pal0 (first pal))
         (bp (gbc:gbc-add-breakpoint m #x0100 :symbol-name "main"))
         (sym (make-instance 'gbc:gbc-symbol :name "update_player" :bank 1 :address #x4120))
         (stop (gbc:gbc-step-instruction m))
         (items (list (cons 'gbc:gbc-machine m)
                      (cons 'gbc:gbc-cpu-state cpu)
                      (cons 'gbc:gbc-oam-sprite sp)
                      (cons 'gbc:gbc-vram-tile tile)
                      (cons 'gbc:gbc-palette pal0)
                      (cons 'gbc:gbc-breakpoint bp)
                      (cons 'gbc:gbc-symbol sym)
                      (cons 'gbc:gbc-stop-event stop))))
    (dolist (pair items)
      (destructuring-bind (expected-type . obj) pair
        (multiple-value-bind (ptype label) (present-object obj)
          (check (format nil "present-object works for ~A" expected-type)
                 (and (eq ptype expected-type)
                      (stringp label) (plusp (length label))
                      (presentation-subtypep ptype 'presentation-object))))
        (let ((body (make-instance 'generix.apps::item-list)))
          (inspect-object obj body)
          (check (format nil "inspect-object populates rows for ~A" expected-type)
                 (plusp (length (ui-children body)))))))
    (let* ((descriptor (find-application 'gbc:gbc-studio))
           (item (generix.palette::native-launch-item descriptor nil))
           (launch (generix.palette::native-launch-item descriptor nil :command-palette-p t)))
      (check "Both Studio commands describe the same registered app"
             (and (equal "CHROMA Studio" (application-title descriptor))
                  (every (lambda (id)
                           (search "CHROMA Studio" (command-documentation (find-command id))))
                         '(gbc:open-gbc-studio gbc:open-chroma))))
      (check "Meta-Run and the command palette display CHROMA Studio and retain its application ID"
             (and (equal "CHROMA Studio" (generix.palette:palette-item-label item))
                  (equal "launch CHROMA Studio" (generix.palette:palette-item-label launch))
                  (eq descriptor (generix.palette:palette-item-object item))
                  (eq descriptor (generix.palette:palette-item-object launch)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Full Headless Desktop UI, Hit-Test, Joypad, Slots & 0-B Idle Tests
;;; ---------------------------------------------------------------------------

(defun file-browser-rom-tests (s win app rom-b)
  (let* ((eng (session-engine s))
         (surface (window-entry win))
         (id (surface-entry-id surface))
         (home (surface-entry-activity surface))
         (away (find-if (lambda (a) (not (eq a home))) (engine-activities eng)))
         (original (gbc:studio-rom-path app))
         (entry (generix.file-browser:intern-fs-entry rom-b))
         (path (namestring (generix.file-browser:entry-path entry)))
         (gbc:*gbc-studio-recent-roms* nil))
    (check "File Browser recognizes the synthetic .gb ROM"
           (generix.file-browser::rom-file-entry-p entry))
    (invoke-command 'switch-activity away)
    (check "Studio is on a different Activity" (not (eq home (engine-active-activity eng))))
    ;; Exercise the fresh-window fallback without opening an :auto backend.
    (let ((windows (session-native-windows s))
          (launcher (symbol-function 'gbc:launch-gbc-studio-with-rom)))
      (unwind-protect
           (progn
             (setf (session-native-windows s) (remove win windows)
                   (symbol-function 'gbc:launch-gbc-studio-with-rom)
                   (lambda (requested &rest options)
                     (declare (ignore options))
                     (values :fresh requested)))
             (multiple-value-bind (result requested) (generix.file-browser::open-rom-entry entry)
               (check "Studio outside this session is untouched and a fresh launch receives the ROM"
                      (and (eq result :fresh) (equal requested (generix.file-browser:entry-path entry))
                           (eq away (engine-active-activity eng))
                           (equal original (gbc:studio-rom-path app))
                           (null gbc:*gbc-studio-recent-roms*)))))
        (setf (symbol-function 'gbc:launch-gbc-studio-with-rom) launcher
              (session-native-windows s) windows)))
    (let ((ext (surface-entry-ext surface)))
      (unwind-protect
           (progn
             (setf (surface-entry-ext surface) (list* :shade-height 24 ext))
             (check "Shaded Studio stays on its Activity without replacing the game"
                    (and (null (generix.file-browser::open-rom-entry entry))
                         (eq away (engine-active-activity eng))
                         (equal original (gbc:studio-rom-path app))
                         (null gbc:*gbc-studio-recent-roms*))))
        (setf (surface-entry-ext surface) ext)))
    ;; Private command callbacks model an Activity hook closing a window
    ;; and a focus hook detaching it from the current session.
    (let ((generix.protocol::*commands* (make-hash-table :test #'eq))
          (windows (session-native-windows s))
          (old-focus (engine-focused-surface-id eng))
          (focused nil))
      (flet ((stub (name fn)
               (setf (gethash name generix.protocol::*commands*)
                     (make-instance 'command-descriptor :name (gensym) :function fn)))
             (unchanged-p ()
               (and (equal original (gbc:studio-rom-path app))
                    (null gbc:*gbc-studio-recent-roms*))))
        (unwind-protect
             (progn
               (stub 'switch-activity (lambda (activity)
                                        (setf (engine-active-activity eng) activity
                                              (surface-entry-id surface) (1+ id))))
               (stub 'focus-window (lambda (target)
                                     (setf focused target
                                           (engine-focused-surface-id eng) id
                                           (session-native-windows s) (remove win windows))))
               (check "Recycled Studio id during switch cancels focus and ROM load"
                      (and (null (generix.file-browser::open-rom-entry entry))
                           (not focused) (unchanged-p)))
               (setf (surface-entry-id surface) id)
               (check "Session detachment during focus cancels ROM load"
                      (and (null (generix.file-browser::open-rom-entry entry))
                           (eq focused surface) (unchanged-p))))
          (setf (session-native-windows s) windows
                (surface-entry-id surface) id
                (engine-focused-surface-id eng) old-focus
                (engine-active-activity eng) away))))
    (check "File Browser reveals the original Activity and focuses Studio before loading"
           (and (eq win (generix.file-browser::open-rom-entry entry))
                (eq home (engine-active-activity eng))
                (= id (engine-focused-surface-id eng))
                (equal path (gbc:studio-rom-path app))))
    (let ((*active-session* nil))
      (check "A standalone caller still receives its active Studio app"
             (eq app (generix.file-browser::open-rom-entry entry))))))

(defun studio-desktop-tests (s capture)
  (multiple-value-bind (win app) (gbc:launch-gbc-studio-with-rom nil :backend :mock)
    (let* ((m (gbc:studio-machine app))
           (root (ui-app-root app))
           (screen (gbc::%studio-widget app :screen))
           (tabs (gbc::%studio-widget app :inspector-tabs)))
      (pump s 6)
      (symbol-filter-tests app)
      (check "CHROMA Studio window opens with mock machine and laid-out widgets"
             (and (typep app 'gbc:gbc-studio-app)
                  (typep m 'gbc:mock-gbc-machine)
                  (eq app gbc:*active-gbc-studio*)
                  (member app gbc:*gbc-studios*)
                  (typep screen 'gbc:ui-gbc-screen)
                  (plusp (ui-w screen)) (plusp (ui-h screen))
                  (plusp (ui-w tabs)) (plusp (ui-h tabs))))

      (let ((title (gbc:gbc-rom-title m)))
        (unwind-protect
             (progn
               (setf (gbc:gbc-rom-title m) "")
               (check "An untitled cartridge leaves the Studio header at its launcher title"
                      (equal (application-title (find-application 'gbc:gbc-studio)) (app-title app))))
          (setf (gbc:gbc-rom-title m) title)))

      ;; Always-Split IDE Deck: switch between :lab (7 tabs), :make (6 tabs), and :hack (4 tabs) cleanly
      (check "CHROMA Studio Always-Split IDE Deck starts on :lab and switches cleanly across :make, :hack, and back"
             (and (eq :lab (gbc:studio-deck app))
                  (equal (format nil "CHROMA Studio — ~A" (gbc:gbc-rom-title m)) (app-title app))
                  (equal "CHROMA" (ui-label-text (gbc::%studio-widget app :btn-picker-chroma)))
                  (eq :make (gbc:gbc-studio-select-deck app :make))
                  (ui-visible-p (gbc::%studio-widget app :maker-tabs))
                  (not (ui-visible-p (gbc::%studio-widget app :inspector-tabs)))
                  (not (ui-visible-p (gbc::%studio-widget app :hack-tabs)))
                  (eq :hack (gbc:gbc-studio-select-deck app :hack))
                  (ui-visible-p (gbc::%studio-widget app :hack-tabs))
                  (not (ui-visible-p (gbc::%studio-widget app :maker-tabs)))
                  (eq :lab (gbc:gbc-studio-select-deck app :lab))
                  (ui-visible-p (gbc::%studio-widget app :inspector-tabs))
                  (not (ui-visible-p (gbc::%studio-widget app :maker-tabs)))
                  (not (ui-visible-p (gbc::%studio-widget app :hack-tabs)))))

      ;; All 5 tabs render and switch cleanly
      (dolist (tab '(:cpu :vram :oam :memory :breaks))
        (gbc:gbc-studio-select-tab app tab)
        (pump s 3)
        (check (format nil "Tab ~S activates and lays out cleanly" tab)
               (and (eq tab (gbc:studio-active-tab app))
                    (= (position tab gbc::*studio-tabs*) (ui-selected-index tabs)))))

      ;; VRAM tab: tileset click & palette click
      (gbc:gbc-studio-select-tab app :vram)
      (pump s 3)
      (let ((tileset (gbc::%studio-widget app :tileset))
            (palettes (gbc::%studio-widget app :palettes)))
        (check "VRAM tileset and palettes widgets have non-zero bounds"
               (and (typep tileset 'gbc:ui-gbc-tileset)
                    (typep palettes 'gbc:ui-gbc-palettes)
                    (plusp (ui-w tileset)) (plusp (ui-h tileset))
                    (plusp (ui-w palettes)) (plusp (ui-h palettes))))
        (multiple-value-bind (bx by bw bh sc) (gbc::%tileset-blit-rect tileset)
          (declare (ignore bw bh))
          (click-node s win tileset (+ bx (* 10 sc)) (+ by (* 10 sc)))
          (check "Clicking ui-gbc-tileset selects a live gbc-vram-tile presentation"
                 (typep (gbc:studio-selected-object app) 'gbc:gbc-vram-tile)))
        (multiple-value-bind (rx ry rw rh) (gbc::%palette-row-rect palettes :bg 2)
          (click-node s win palettes (+ rx (floor rw 2)) (+ ry (floor rh 2)))
          (check "Clicking a palette row selects that live gbc-palette presentation"
                 (and (typep (gbc:studio-selected-object app) 'gbc:gbc-palette)
                      (eq :bg (gbc:palette-kind (gbc:studio-selected-object app)))
                      (= 2 (gbc:palette-index (gbc:studio-selected-object app)))))))

      ;; OAM tab: 40 rows and clicking a row selects that sprite
      (gbc:gbc-studio-select-tab app :oam)
      (pump s 3)
      (let ((oam-table (gbc::%studio-widget app :oam-table)))
        (check "OAM table lists all 40 hardware sprites"
               (= 40 (length (ui-rows oam-table))))
        (let ((row1 (second (ui-children oam-table))))
          (when row1 (generix.ui::activate row1))
          (pump s 2)
          (check "Activating OAM row #1 selects gbc-oam-sprite #1"
                 (and (typep (gbc:studio-selected-object app) 'gbc:gbc-oam-sprite)
                      (= 1 (gbc:sprite-index (gbc:studio-selected-object app)))))))

      ;; Memory tab: quick jump buttons work
      (gbc:gbc-studio-select-tab app :memory)
      (pump s 3)
      (click-id s win app :btn-mem-wram)
      (check "WRAM jump button moves hex viewer to $C000"
             (= #xC000 (gbc::%studio-memory-base app)))
      (click-id s win app :btn-mem-oam)
      (check "OAM jump button moves hex viewer to $FE00"
             (= #xFE00 (gbc::%studio-memory-base app)))

      ;; Return to CPU tab for execution, joypad, screen-click & save-slot tests
      (gbc:gbc-studio-select-tab app :cpu)
      (pump s 3)

      ;; Step frame & step instruction
      (let ((f0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
            (pc0 (gbc:cpu-pc (gbc:gbc-snapshot-cpu m))))
        (gbc:gbc-studio-step-frame app)
        (pump s 2)
        (check "gbc-studio-step-frame advances frame counter"
               (= (1+ f0) (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
        (gbc:gbc-studio-step-instruction app)
        (pump s 2)
        (check "gbc-studio-step-instruction advances PC"
               (= (logand (1+ pc0) #xFFFF) (gbc:cpu-pc (gbc:gbc-snapshot-cpu m)))))

      ;; Toggle run & tick
      (check "gbc-studio-toggle-run enables running state"
             (and (gbc:gbc-studio-toggle-run app) (gbc:gbc-running-p m)))
      (let ((f-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
        (gbc:gbc-studio-tick 1)
        (check "gbc-studio-tick advances a running studio"
               (> (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)) f-before)))
      (check "gbc-studio-toggle-run pauses running state"
             (and (not (gbc:gbc-studio-toggle-run app)) (not (gbc:gbc-running-p m))))

      ;; Joypad keyboard presses & releases + debugger shortcuts
      (ui-focus root screen)
      (pump s 2)
      (inject-key s 0 #xFF53 0 1) ; Right press
      (inject-key s 0 #x7A 0 1)   ; 'z' (A) press
      (inject-key s 0 #xFF0D 0 1) ; Return (Start) press
      (pump s 3)
      (check "Joypad key presses set Right + A + Start bits"
             (= (gbc:gbc-key-mask m)
                (logior gbc:+gbc-key-right+ gbc:+gbc-key-a+ gbc:+gbc-key-start+)))
      (inject-key s 0 #xFF53 0 0) ; Right release
      (inject-key s 0 #x7A 0 0)   ; A release
      (inject-key s 0 #xFF0D 0 0) ; Start release
      (pump s 3)
      (check "Joypad key releases clear all bits back to 0"
             (zerop (gbc:gbc-key-mask m)))

      ;; F9 shortcut toggles breakpoint at PC
      (let ((pc-now (gbc:cpu-pc (gbc:gbc-snapshot-cpu m))))
        (inject-key s 0 #xFFC6 0 1) ; F9 press
        (pump s 3)
        (check "F9 adds an execution breakpoint at current PC"
               (not (null (find pc-now (gbc:gbc-list-breakpoints m) :key #'gbc:bp-address))))
        (inject-key s 0 #xFFC6 0 1) ; F9 toggle off
        (pump s 3)
        (check "F9 toggles the breakpoint at current PC off"
               (null (find pc-now (gbc:gbc-list-breakpoints m) :key #'gbc:bp-address))))

      ;; Screen pointer click hit-testing: seeded sprite #0 vs empty background tile
      (multiple-value-bind (bx by bw bh sc) (gbc::%screen-blit-rect screen)
        (declare (ignore bw bh))
        ;; Seeded sprite #0 is at raw (X=40, Y=48) -> screen (32..39, 32..39)
        (click-node s win screen (+ bx (* 35 sc) (floor sc 2)) (+ by (* 35 sc) (floor sc 2)))
        (check "Clicking seeded sprite #0 on ui-gbc-screen selects gbc-oam-sprite #0"
               (and (typep (gbc:studio-selected-object app) 'gbc:gbc-oam-sprite)
                    (= 0 (gbc:sprite-index (gbc:studio-selected-object app)))))
        ;; Direct hit-test checks for sprites #1..#3
        (check "gbc-studio-hit-test-screen hits seeded sprites #1, #2, #3"
               (and (= 1 (gbc:sprite-index (gbc:gbc-studio-hit-test-screen app 50 35)))
                    (= 2 (gbc:sprite-index (gbc:gbc-studio-hit-test-screen app 82 66)))
                    (= 3 (gbc:sprite-index (gbc:gbc-studio-hit-test-screen app 115 86)))))
        ;; Empty BG pixel at (10, 10)
        (click-node s win screen (+ bx (* 10 sc) (floor sc 2)) (+ by (* 10 sc) (floor sc 2)))
        (check "Clicking background on ui-gbc-screen selects a live gbc-vram-tile"
               (and (typep (gbc:studio-selected-object app) 'gbc:gbc-vram-tile)
                    (search "VRAM-TILE" (ui-label-text (gbc::%studio-widget app :selection-chip))))))

      ;; Save / Load Slot 0 via toolbar buttons
      (gbc:gbc-studio-reset app)
      (loop repeat 5 do (gbc:gbc-studio-step-frame app))
      (click-id s win app :btn-save0)
      (loop repeat 4 do (gbc:gbc-studio-step-frame app))
      (check "Machine advanced past saved slot frame"
             (= 9 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
      (click-id s win app :btn-load0)
      (check "LOAD 0 button restores saved frame count from slot-0"
             (= 5 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))

      ;; ROM File Picker UI, Header Summary, Recent MRU, Ctrl+O/Escape & File Browser handoff
      (with-temp-dir (rom-dir "gbc-picker-" :in "build/")
        (let* ((sub-dir (merge-pathnames "homebrew/" rom-dir))
               (rom-a (merge-pathnames "glitter.gbc" rom-dir))
               (sym-a (merge-pathnames "glitter.sym" rom-dir))
               (rom-b (merge-pathnames "subgame.gb" sub-dir))
               (txt-c (merge-pathnames "readme.txt" rom-dir)))
          (ensure-directories-exist sub-dir)
          ;; Create valid 32 KiB test ROMs with CGB/DMG headers + valid checksums
          (flet ((write-fake-rom (path title cgb-byte mbc-byte)
                   (let ((buf (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0)))
                     (loop for ch across title for i from #x134 do (setf (aref buf i) (char-code ch)))
                     (setf (aref buf #x143) cgb-byte
                           (aref buf #x147) mbc-byte
                           (aref buf #x148) 0 ; 32 KiB
                           (aref buf #x149) 0)
                     (let ((csum 0))
                       (loop for i from #x134 to #x14C
                             do (setf csum (logand (- csum (aref buf i) 1) #xFF)))
                       (setf (aref buf #x14D) csum))
                     (with-open-file (out path :direction :output :if-exists :supersede
                                               :element-type '(unsigned-byte 8))
                       (write-sequence buf out)))))
            (write-fake-rom rom-a "GLITTERSMASH" #xC0 #x19)
            (write-fake-rom rom-b "SUBGAME" #x00 #x01)
            (with-open-file (out sym-a :direction :output :if-exists :supersede)
              (format out "00:0150 MainLoop~%"))
            (with-open-file (out txt-c :direction :output :if-exists :supersede)
              (format out "not a rom~%")))

          ;; Header parser check
          (let ((hdr (gbc:gbc-read-rom-header-summary rom-a)))
            (check "gbc-read-rom-header-summary decodes CGB title, MBC5, size, and checksum"
                   (and hdr
                        (string= "GLITTERSMASH" (getf hdr :title))
                        (eq :cgb-only (getf hdr :cgb-mode))
                        (string= "MBC5" (getf hdr :mbc))
                        (= 32 (getf hdr :rom-kib))
                        (getf hdr :header-ok-p))))

          ;; Click OPEN toolbar button -> opens picker and hides main split
          (click-id s win app :btn-open)
          (check "OPEN button toggles ROM picker open and swaps out :main-split"
                 (and (gbc:gbc-studio-picker-open-p app)
                      (ui-visible-p (gbc::%studio-widget app :rom-picker-panel))
                      (not (ui-visible-p (gbc::%studio-widget app :main-split)))))

          ;; Navigate into temp dir: sees subdirectory + glitter.gbc (not readme.txt) + +sym badge
          (gbc:gbc-studio-picker-navigate app rom-dir)
          (pump s 2)
          (let ((entries (gbc:gbc-studio-picker-entries app)))
            (check "ROM picker lists folders and .gbc files, filters out .txt, and detects +sym"
                   (and (find "homebrew/" entries :key (lambda (e) (getf e :name)) :test #'string=)
                        (let ((ge (find "glitter.gbc" entries :key (lambda (e) (getf e :name)) :test #'string=)))
                          (and ge (string= "+sym" (getf ge :sym-note))))
                        (not (find "readme.txt" entries :key (lambda (e) (getf e :name)) :test #'string=)))))

          ;; Live filter narrows entries cleanly
          (let ((flt (gbc::%studio-widget app :picker-filter-input)))
            (setf (ui-value flt) "glit")
            (check "Live picker filter narrows entries to matching ROMs"
                   (and (= 1 (count-if (lambda (e) (eq (getf e :kind) :file))
                                       (gbc:gbc-studio-picker-entries app)))
                        (find "glitter.gbc" (gbc:gbc-studio-picker-entries app)
                              :key (lambda (e) (getf e :name)) :test #'string=)))
            (setf (ui-value flt) ""))

          ;; Clicking folder navigates into homebrew/ and finds subgame.gb
          (let ((dir-entry (find "homebrew/" (gbc:gbc-studio-picker-entries app)
                                 :key (lambda (e) (getf e :name)) :test #'string=)))
            (gbc:gbc-studio-picker-select app dir-entry)
            (check "Selecting a folder entry enters it and lists subgame.gb"
                   (not (null (find "subgame.gb" (gbc:gbc-studio-picker-entries app)
                                    :key (lambda (e) (getf e :name)) :test #'string=)))))

          ;; Navigate back up and select glitter.gbc once (preview), then activate to load + close
          (gbc:gbc-studio-picker-navigate app rom-dir)
          (let ((rom-entry (find "glitter.gbc" (gbc:gbc-studio-picker-entries app)
                                 :key (lambda (e) (getf e :name)) :test #'string=)))
            (gbc:gbc-studio-picker-select app rom-entry)
            (check "Single-selecting a ROM keeps picker open and previews cartridge header in status"
                   (and (gbc:gbc-studio-picker-open-p app)
                        (search "GLITTERSMASH" (ui-label-text (gbc::%studio-widget app :picker-status)))))
            ;; Second click on same ROM activates & loads it + auto-discovers glitter.sym!
            (gbc:gbc-studio-picker-select app rom-entry)
            (pump s 2)
            (check "Second click loads ROM, auto-loads .sym, records recent ROM, and closes picker"
                   (and (not (gbc:gbc-studio-picker-open-p app))
                        (ui-visible-p (gbc::%studio-widget app :main-split))
                        (not (ui-visible-p (gbc::%studio-widget app :rom-picker-panel)))
                        (search "glitter.gbc" (or (gbc:studio-rom-path app) ""))
                        (gbc:gbc-symbol-table m)
                        (member (namestring (pathname rom-a)) gbc:*gbc-studio-recent-roms*
                                :test #'string=))))

          ;; Ctrl+O opens picker and Escape closes it cleanly
          (inject-key s 24 #x6F 4 1) (pump s 2) ; Ctrl+O press
          (inject-key s 24 #x6F 4 0) (pump s 2)
          (check "Ctrl+O opens ROM picker"
                 (gbc:gbc-studio-picker-open-p app))
          (inject-key s 1 #xFF1B 0 1) (pump s 2) ; Escape press
          (inject-key s 1 #xFF1B 0 0) (pump s 2)
          (check "Escape closes ROM picker cleanly"
                 (not (gbc:gbc-studio-picker-open-p app)))

          (file-browser-rom-tests s win app rom-b)))

      ;; Play Mode (:play), Blinkenlights Mode (:blinkenlights), 60 Hz hook & 0-byte ROM badge
      (let* ((split (gbc::%studio-widget app :main-split))
             (screen (gbc::%studio-widget app :screen))
             (debug-w (ui-w screen)))
        ;; Cycle :debug -> :play via toolbar MODE button
        (click-id s win app :btn-mode)
        (pump s 2)
        (check "MODE button switches to :play, collapses split, hides debug chrome, and expands LCD"
               (and (eq :play (gbc:studio-view-mode app))
                    (split-collapsed-p split)
                    (not (ui-visible-p (gbc::%studio-widget app :inspector-tabs)))
                    (not (ui-visible-p (gbc::%studio-widget app :cpu-strip-1)))
                    (> (ui-w screen) (+ debug-w 200))))
        ;; Cycle :play -> :blinkenlights via toolbar MODE button
        (click-id s win app :btn-mode)
        (pump s 2)
        (let ((bv (gbc::%studio-widget app :blinken-view)))
          (gbc:gbc-step-frame m)
          (gbc:gbc-write-u8 m #xC005 #x42)
          (gbc::%studio-bump-revision app)
          (gbc::%studio-sync app)
          (pump s 2)
          (check "Blinkenlights mode reveals live front panel and tracks mutating WRAM/register heat"
                 (and (eq :blinkenlights (gbc:studio-view-mode app))
                      (not (split-collapsed-p split))
                      (ui-visible-p (gbc::%studio-widget app :blinken-panel))
                      (not (ui-visible-p (gbc::%studio-widget app :inspector-tabs)))
                      (> (ui-w bv) 300)
                      (> (ui-h bv) 200)
                      (plusp (gbc::%blinken-wram-writes bv))
                      (plusp (aref (gbc::%blinken-heat-wram bv) 5)))))
        ;; F11 toggles into :play and back to :blinkenlights; Ctrl+1 returns to :debug
        (inject-key s 87 #xFFC8 0 1) (pump s 2)
        (inject-key s 87 #xFFC8 0 0) (pump s 2)
        (check "F11 toggles into :play mode from :blinkenlights"
               (eq :play (gbc:studio-view-mode app)))
        (inject-key s 87 #xFFC8 0 1) (pump s 2)
        (inject-key s 87 #xFFC8 0 0) (pump s 2)
        (check "F11 returns to previous non-play mode (:blinkenlights)"
               (eq :blinkenlights (gbc:studio-view-mode app)))
        (inject-key s 10 #x31 4 1) (pump s 2)
        (inject-key s 10 #x31 4 0) (pump s 2)
        (check "Ctrl+1 returns cleanly to :debug mode"
               (and (eq :debug (gbc:studio-view-mode app))
                    (ui-visible-p (gbc::%studio-widget app :inspector-tabs))
                    (ui-visible-p (gbc::%studio-widget app :cpu-strip-1))))
        ;; High-rate 60 Hz session hook is active ONLY while a studio is running
        (setf (gbc:gbc-running-p m) nil)
        (let ((paused-hr (session-high-rate-active-p s)))
          (setf (gbc:gbc-running-p m) t)
          (let ((running-hr (session-high-rate-active-p s)))
            (setf (gbc:gbc-running-p m) nil)
            (check "High-rate 60 Hz session hook is NIL when paused and T while running"
                   (and (not paused-hr) running-hr))))
        ;; Audio mute button + Ctrl+M shortcut
        (click-id s win app :btn-mute)
        (let ((m1 (gbc:gbc-audio-muted-p m)))
          (inject-key s 50 #x6D 4 1) (pump s 2) ; Ctrl+M unmutes
          (inject-key s 50 #x6D 4 0) (pump s 2)
          (check "SFX/MUTE toolbar button and Ctrl+M toggle machine audio mute state"
                 (and m1 (not (gbc:gbc-audio-muted-p m))))))

      ;; 0-byte placeholder ROM badge in picker
      (with-temp-dir (stub-dir "gbc-stub-" :in "build/")
        (let ((stub-rom (merge-pathnames "shedded.gbc" stub-dir)))
          (with-open-file (out stub-rom :direction :output :if-exists :supersede
                                        :element-type '(unsigned-byte 8)))
          (gbc:gbc-studio-open-rom-picker app :directory stub-dir)
          (let ((entry (find "shedded.gbc" (gbc:gbc-studio-picker-entries app)
                             :key (lambda (e) (getf e :name)) :test #'string=)))
            (check "ROM picker flags 0-byte placeholder ROMs as EMPTY / STUB"
                   (and entry
                        (search "EMPTY" (getf entry :size))
                        (string= "STUB" (getf entry :sym-note)))))
          (gbc:gbc-studio-close-rom-picker app)))

      ;; Restore seeded mock state before optional capture & idle gate
      (gbc:gbc-studio-reset app)
      (loop repeat 5 do (gbc:gbc-studio-step-frame app))

      ;; Optional 1280x800 Demo PNG Capture
      (when capture
        (gbc:gbc-add-breakpoint m #x0102 :symbol-name "loop_body")
        (gbc::%studio-bump-revision app)
        (gbc:gbc-studio-select-tab app :cpu)
        ;; Highlight seeded sprite #2 on the LCD for the screenshot
        (gbc:gbc-studio-hit-test-screen app 82 66 :select t)
        (gbc::%studio-sync app :force t)
        (session-sync-workspace s :force t)
        (loop repeat 5 do
          (engine-tick (session-engine s))
          (sleep 0.02))
        (multiple-value-bind (path w h) (capture-session-png s "build/gbc-studio-demo.png")
          (check (format nil "Captured ~A (~Dx~D)" path w h)
                 (and (probe-file path) (= w 1280) (= h 800)))))

      ;; 4096-frame 0-B idle allocation gate
      (setf (gbc:gbc-running-p m) nil)
      (generix.notifications:dismiss-notification :all)
      (setf (generix.session::next-widget-poll s) most-positive-fixnum)
      (let ((quota-pkg (find-package :generix.ai-quota)))
        (when quota-pkg
          (let ((sym (find-symbol "*NEXT-CHECK*" quota-pkg)))
            (when (and sym (boundp sym))
              (setf (symbol-value sym) most-positive-fixnum)))))
      (pump s 12)
      (loop repeat 80 do (session-step s :timeout-ms 0))
      (dotimes (i 64) (gbc:gbc-studio-tick i))
      (sb-ext:gc :full t)
      (sb-impl::run-pending-finalizers)
      (sb-ext:gc :full t)
      (sleep 0.05)
      (let ((paints (ui-paint-count root))
            (layouts (ui-layout-count root))
            (tick-start (sb-ext:get-bytes-consed)))
        (dotimes (i 4096) (gbc:gbc-studio-tick i))
        (let ((tick-bytes (- (sb-ext:get-bytes-consed) tick-start)))
          (check (format nil "4096 idle gbc-studio-tick calls allocated ~D B" tick-bytes)
                 (zerop tick-bytes)))
        ;; Warm one more step after record-check output so any stream/GC state settles
        (loop repeat 16 do (session-step s :timeout-ms 0))
        (let ((sess-start (sb-ext:get-bytes-consed)))
          (loop repeat 4096 do (session-step s :timeout-ms 0))
          (let ((sess-bytes (- (sb-ext:get-bytes-consed) sess-start)))
            (when (plusp sess-bytes)
              (let ((c0 (sb-ext:get-bytes-consed)))
                (session-step s :timeout-ms 0)
                (format *error-output* "~&[diag] 1 step=~D B, pollers=~S~%"
                        (- (sb-ext:get-bytes-consed) c0)
                        (mapcar #'car generix.session::*session-step-pollers*))))
            (check (format nil "4096 idle session-step frames with CHROMA Studio open allocated ~D B" sess-bytes)
                   (zerop sess-bytes))))
        (check "Idle frames neither repaint nor re-lay out CHROMA Studio"
               (and (= paints (ui-paint-count root))
                    (= layouts (ui-layout-count root)))))

      ;; Window close detaches studio cleanly
      (invoke-command 'close-window (window-entry win))
      (pump s 3)
      (check "Closing CHROMA Studio window removes it from *gbc-studios*"
             (not (member app gbc:*gbc-studios*))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(defun studio-link-tests (s)
  (when (gbc:sameboy-available-p)
    (multiple-value-bind (win app) (gbc:launch-gbc-studio-with-rom nil :backend :sameboy)
      (let* ((m (gbc:studio-machine app))
             (rom (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0)))
        (replace rom #(24 254) :start1 #x100)
        (gbc:gbc-load-rom-octets m rom)
        (gbc:gbc-studio-select-tab app :link)
        (pump s 5)
        (click-id s win app :link-pair)
        (check "LINK creates two isolated machines" (and (gbc::%cable m)
               (not (eq m (gbc::cable-a (gbc::%cable m))))))
        (click-id s win app :link-15)
        (click-id s win app :link-b-start)
        (check "LINK pad advances a bounded tap" (= 20 (gbc::cable-elapsed (gbc::%cable m))))
        (click-id s win app :link-plug)
        (check "LINK can unplug without resetting" (not (gbc::cable-connected (gbc::%cable m))))
        (click-id s win app :link-close)
        (check "LINK closes both copies" (null (gbc::%cable m)))
        (invoke-command 'close-window (window-entry win))
        (pump s 3)))))

(ensure-directories-exist "build/")
(with-checks ("CHROMA Studio UI")
  (presentation-tests)
  (bank-display-tests)
  (let ((capture (let ((v (uiop:getenv "GENERIX_GBC_CAPTURE")))
                   (and v (plusp (length v)) (not (string= v "0"))))))
    (call-with-gbc-session capture
      (lambda (s) (studio-desktop-tests s capture) (studio-link-tests s)))))
(format t "~&CHROMA Studio UI checks passed.~%")
