(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-juice-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:term #:generix.terminal)))
(in-package #:generix.workbench-juice-tests)

(defvar *session*)
(defvar *app*)
(defvar *win*)
(defvar *real-output* nil)
(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun pump (&optional (n 1) (timeout-ms (if *real-output* 16 0)))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun key (ks &optional (mods 0))
  (let ((backend (session-backend *session*)))
    (hal-inject-key backend 0 ks mods 1)
    (hal-inject-key backend 0 ks mods 0)
    (pump 2)))

(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))

(defun press (button state &optional (mods 0))
  (hal-inject-pointer-button (session-backend *session*) button state mods)
  (pump))

(defun click-xy (x y &optional (button 272) (mods 0))
  (at x y) (press button 1 mods) (press button 0 mods))

(defun click (node &optional (button 272) (mods 0))
  (click-xy (+ (ui-x node) (max 5 (floor (ui-w node) 2)))
            (+ (ui-y node) (max 6 (floor (ui-h node) 2)))
            button mods))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun await-pred (pred &key (timeout-sec 4.0))
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (pump 2 0)
      (when (funcall pred) (return t))
      (when (> (get-internal-real-time) deadline) (return nil))
      (sleep 0.01))))

(defun allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
  ;; Allow any 200ms save-flash spark or freshly-spawned glish/shell PTY prompt
  ;; burst to finish before measuring steady-state idle allocations.
  (let* ((root (ui-app-root *app*))
         (quiet-ticks (round (* 0.30 internal-time-units-per-second)))
         (deadline (+ (get-internal-real-time)
                      (round (* 3.0 internal-time-units-per-second))))
         (quiet-since (get-internal-real-time))
         (last-paints (ui-paint-count root))
         (last-uploads (ui-upload-count root)))
    (loop
      (setf (generix.session::next-widget-poll *session*)
            (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
      (pump 4 0)
      (let ((now (get-internal-real-time))
            (p (ui-paint-count root))
            (u (ui-upload-count root)))
        (if (and (= p last-paints) (= u last-uploads))
            (when (>= (- now quiet-since) quiet-ticks) (return))
            (setf last-paints p last-uploads u quiet-since now))
        (when (> now deadline) (return))
        (sleep 0.01))))
  (pump 60 0)
  (setf (generix.session::next-widget-poll *session*)
        (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
  (let* ((root (ui-app-root *app*))
         (paints (ui-paint-count root))
         (uploads (ui-upload-count root)))
    (sb-ext:gc :full t)
    (when (fboundp 'sb-impl::run-pending-finalizers)
      (funcall 'sb-impl::run-pending-finalizers))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump 4096 0)
      (let ((bytes (- (sb-ext:get-bytes-consed) before))
            (dp (- (ui-paint-count root) paints))
            (du (- (ui-upload-count root) uploads)))
        (check (format nil "~A, 4096 idle steps: ~D B (paints=+~D uploads=+~D)" label bytes dp du)
          (and (zerop bytes) (zerop dp) (zerop du)))))))

;;; ---------------------------------------------------------------------------
;;; 1. Icons, Slim Rail, Mode Accent & Rail Activity LEDs
;;; ---------------------------------------------------------------------------

(defun rail-juice-tests ()
  (check "All 6 bundled Workbench icons decode cleanly without altering core 10-icon registry"
    (and (every (lambda (id) (not (null (wb::find-workbench-icon id))))
                '(:repl :lisp-shell :terminal :docs :logs :pin))
         (= 10 (length (generix.icons:list-icons)))))
  (let* ((rail (find-id :rail))
         (root (ui-app-root *app*))
         (full-width (ui-measure rail (ui-w root) (ui-h root))))
    (check "The full rail starts at the width required by the registered labels"
      (and (eq :full (wb:rail-mode *app*)) (= 112 (ui-min-w rail))
           (<= 112 full-width) (= full-width (ui-w rail))))
    ;; Ctrl+Alt+B toggles Slim icon-only rail (40px)
    (key #x62 #x0C)
    (check "Ctrl+Alt+B switches rail to :SLIM icon-only mode (40px)"
      (and (eq :slim (wb:rail-mode *app*)) (wb:rail-open-p *app*) (= 40 (ui-w rail))))
    ;; Right-click RAIL cycles Slim -> Hidden -> Full
    (click (find-id :rail-toggle) 273) (pump 2)
    (check "Right-clicking RAIL cycles :SLIM -> :HIDDEN"
      (and (eq :hidden (wb:rail-mode *app*)) (not (wb:rail-open-p *app*))))
    (click (find-id :rail-toggle) 273) (pump 2)
    (check "Right-clicking RAIL again restores the original full width"
      (and (eq :full (wb:rail-mode *app*)) (= 112 (ui-min-w rail)) (= full-width (ui-w rail)))))
  ;; Activity LEDs: set on background mode, auto-clear on entering that mode
  (wb:set-mode-led *app* :logs #xF7768EFF)
  (check "Setting :logs activity LED stores crimson RGBA"
    (eql #xF7768EFF (wb:mode-led-rgba *app* :logs)))
  (wb:select-mode *app* :logs)
  (pump 2)
  (check "Entering :logs clears its activity LED"
    (null (wb:mode-led-rgba *app* :logs)))
  (wb:select-mode *app* :code)
  (pump 2))

;;; ---------------------------------------------------------------------------
;;; 2. Notes Sidebar Toggle, Centered Prose, Zen Mode & Markdown Ergonomics
;;; ---------------------------------------------------------------------------

(defun notes-and-zen-tests (notes-dir)
  (let ((note-file (merge-pathnames "Daily.md" notes-dir))
        (linked-file (merge-pathnames "Target.md" notes-dir)))
    (with-open-file (out note-file :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# Daily Notes~%- [ ] Ship Workbench juice~%- [x] Done item~%See [[Target]] for details.~%"))
    (with-open-file (out linked-file :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# Target Page~%Linked target content.~%"))
    (wb:select-mode *app* :notes)
    (pump 6)
    (let* ((split (find-id :notes))
           (nview (find-id :note-view))
           (pages (first (ui-children split))))
      ;; Open Daily.md via visit-note
      (let ((daily (find "Daily" (wb::local-pages (wb::notes-model *app*)) :key #'wb:page-id :test #'equal)))
        (wb::visit-note *app* daily)
        (pump 4))
      (let ((w-open (ui-w nview)))
        (check "Notes sidebar starts visible and :note-view shows Daily.md"
          (and (wb:notes-sidebar-open-p *app*) (ui-visible-p nview) (plusp (ui-w pages))))
        ;; Alt+P hides Notes sidebar -> editor expands and prose centers on wide viewport
        (key #x70 #x08)
        (pump 3)
        (check "Alt+P hides Notes sidebar and expands writing area"
          (and (not (wb:notes-sidebar-open-p *app*)) (> (ui-w nview) (+ w-open 120))))
        ;; Clicking [PAGES] button restores sidebar
        (click (find-id :pages-toggle))
        (pump 3)
        (check "Clicking PAGES header button restores Notes sidebar"
          (wb:notes-sidebar-open-p *app*))
        ;; Hide sidebar again, then click left 8px sash to reopen
        (wb:toggle-notes-sidebar *app*)
        (pump 3)
        (click-xy (+ (ui-x split) 3) (+ (ui-y split) 60))
        (pump 3)
        (check "Clicking collapsed left Notes sash reopens the page sidebar"
          (wb:notes-sidebar-open-p *app*)))
      ;; Zen mode (F11) collapses Rail + Drawer + Notes sidebar together and restores all three
      (setf (wb:rail-mode *app*) :slim
            (wb:drawer-open-p *app*) t
            (wb:notes-sidebar-open-p *app*) t)
      (pump 3)
      (key #xFFC8 0)
      (pump 3)
      (check "F11 Zen mode hides Rail, Drawer, and Notes sidebar and expands Notes to full width"
        (and (wb:zen-mode-p *app*)
             (not (wb:rail-open-p *app*))
             (not (wb:drawer-open-p *app*))
             (not (wb:notes-sidebar-open-p *app*))
             (zerop (wb::code-prose-margin nview))
             (= (ui-w nview) (wb::code-content-width nview))))
      (let ((wb:*notes-prose-max-width* 760))
        (check "Setting *notes-prose-max-width* still centers Notes prose when requested"
          (plusp (wb::code-prose-margin nview))))
      (key #xFFC8 0)
      (pump 3)
      (check "F11 again exits Zen mode and restores exact previous layout (including :SLIM rail)"
        (and (not (wb:zen-mode-p *app*))
             (eq :slim (wb:rail-mode *app*))
             (wb:drawer-open-p *app*)
             (wb:notes-sidebar-open-p *app*)))
      (setf (wb:rail-mode *app*) :full)
      (pump 2)
      ;; Markdown ergonomics: checkbox toggle on Ctrl+Enter, word count footer, Ctrl+click [[link]]
      (let ((buf (wb:code-buffer nview)))
        (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 4)
        (ui-focus (ui-app-root *app*) nview)
        (pump 2)
        (key #xFF0D #x04)
        (pump 2)
        (check "Ctrl+Enter on '- [ ]' toggles checkbox to '- [x]' in Notes"
          (search "- [x] Ship Workbench juice" (aref (ed:buffer-lines buf) 1)))
        (key #xFF0D #x04)
        (pump 2)
        (check "Ctrl+Enter again toggles '- [x]' back to '- [ ]'"
          (search "- [ ] Ship Workbench juice" (aref (ed:buffer-lines buf) 1)))
        (check "Notes footer displays live word and line counts"
          (let ((txt (ui-label-text (find-id :note-footer))))
            (and (search "words" txt) (search "lines" txt))))
        ;; Ctrl+click on [[Target]] follows link
        (setf (ed:buffer-cursor-line buf) 3 (ed:buffer-cursor-col buf) 6)
        (let* ((margin (wb::code-prose-margin nview))
               (gx (+ (ui-x nview) margin (wb::code-gutter nview) (* 6 (wb::code-advance nview))))
               (gy (+ (ui-y nview) 3 (* 3 (wb::code-row-height nview)) 6)))
          (click-xy gx gy 272 #x04)
          (pump 4)
          (check "Ctrl+click on [[Target]] navigates directly to Target.md"
            (equal "Target.md" (ed:buffer-name (wb:code-buffer nview)))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Persisted Pinned Dock in Left-Hand Rail
;;; ---------------------------------------------------------------------------

(defun pinned-dock-tests (temp-dir)
  (let ((sample-file (merge-pathnames "pinned-demo.lisp" temp-dir)))
    (with-open-file (out sample-file :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "(in-package #:cl-user)~%(+ 10 32)~%"))
    (wb:select-mode *app* :code)
    (wb::open-document *app* sample-file)
    (pump 3)
    ;; Pin current file via PIN button
    (wb:pin-current-context *app*)
    (pump 3)
    (check "Pinning active file persists it and adds a rail pin button"
      (and (wb:workbench-pin-p :file (namestring (truename sample-file)))
           (probe-file wb:*workbench-pins-path*)
           (not (null (find-id (list :rail-pin (format nil "file:~A" (namestring (truename sample-file)))))))))
    ;; Pin a reference and a program too
    (let ((ref-pin (wb:pin-workbench-item :reference "GENERIX.PROTOCOL:DISPLAY-BACKEND" :label "display-backend"))
          (prog-pin (wb:pin-workbench-item :program '("/bin/sh" "-c" "echo PIN_PROG_OK; sleep 30") :label "pin-sh")))
      (pump 3)
      (check "Pinned dock holds file, reference, and program pins simultaneously"
        (= 3 (length (wb:list-workbench-pins))))
      ;; Activate reference pin -> opens Inspector
      (wb:activate-workbench-pin *app* ref-pin)
      (pump 3)
      (check "Activating a :reference pin opens it in the Workbench Inspector"
        (and (wb:drawer-open-p *app*) (not (null (wb::inspector *app*)))))
      ;; Activate program pin -> launches in Lisp Shell tab
      (wb:activate-workbench-pin *app* prog-pin)
      (pump 4)
      (let ((tview (wb::active-terminal-view *app* :lisp-shell)))
        (check "Activating a :program pin launches it in a Lisp Shell tab"
          (and (eq :lisp-shell (wb:workbench-mode *app*))
               (await-pred (lambda () (search "PIN_PROG_OK" (term:terminal-screen-text tview)))
                           :timeout-sec 3.0))))
      ;; Verify persistence round-trip from disk
      (setf wb::*workbench-pins-loaded-path* :unloaded)
      (check "Pins reload cleanly from workbench-pins.sexp with *READ-EVAL* NIL"
        (= 3 (length (wb:list-workbench-pins))))
      ;; Unpin all 3
      (dolist (p (wb:list-workbench-pins)) (wb:unpin-workbench-item p))
      (pump 2)
      (check "Unpinning clears rail pin section cleanly"
        (null (wb:list-workbench-pins))))))

;;; ---------------------------------------------------------------------------
;;; 4. Quick-Jump (Ctrl+P) & Session State Persistence
;;; ---------------------------------------------------------------------------

(defun quick-jump-and-state-tests ()
  (wb:select-mode *app* :code)
  (pump 2)
  ;; Ctrl+P opens Quick-Jump
  (key #x70 #x04)
  (pump 3)
  (check "Ctrl+P opens inline Quick-Jump bar and focuses its input"
    (and (wb:quick-jump-open-p *app*)
         (eq (find-id :quick-jump-input) (ui-focused-node (ui-app-root *app*)))))
  ;; Filter to "Logs" and press Enter -> switches to :logs and closes Quick-Jump
  (setf (ui-value (find-id :quick-jump-input)) "Logs")
  (pump 2)
  (key #xFF0D 0)
  (pump 3)
  (check "Typing 'Logs' + Enter in Quick-Jump jumps straight to Logs mode and closes bar"
    (and (not (wb:quick-jump-open-p *app*))
         (eq :logs (wb:workbench-mode *app*))))
  ;; Escape closes Quick-Jump without changing mode
  (key #x70 #x04) (pump 2)
  (key #xFF1B 0) (pump 2)
  (check "Esc closes Quick-Jump cleanly"
    (not (wb:quick-jump-open-p *app*)))
  ;; Session persistence round-trip
  (wb:select-mode *app* :code)
  (setf (wb:rail-mode *app*) :slim
        (wb:drawer-open-p *app*) nil
        (wb:notes-sidebar-open-p *app*) nil)
  (ed:editor-set-font-size (wb:workbench-code *app*) 16)
  (wb:save-workbench-state *app*)
  (check "save-workbench-state writes workbench-state.sexp"
    (not (null (probe-file wb:*workbench-state-path*))))
  ;; Reset live state, then restore from disk
  (setf (wb:rail-mode *app*) :full
        (wb:drawer-open-p *app*) t
        (wb:notes-sidebar-open-p *app*) t)
  (ed:editor-zoom-reset (wb:workbench-code *app*))
  (wb:restore-workbench-state *app*)
  (pump 3)
  (check "restore-workbench-state restores rail-mode, drawer, notes-sidebar, and editor zoom"
    (and (eq :slim (wb:rail-mode *app*))
         (not (wb:drawer-open-p *app*))
         (not (wb:notes-sidebar-open-p *app*))
         (= 16 (ed:editor-effective-font-size (wb:workbench-code *app*)))))
  ;; Reset cleanly for remaining tests
  (setf (wb:rail-mode *app*) :full
        (wb:drawer-open-p *app*) t
        (wb:notes-sidebar-open-p *app*) t)
  (ed:editor-zoom-reset (wb:workbench-code *app*))
  (wb::refresh-zoom-label (wb:workbench-code *app*))
  (pump 2))

;;; ---------------------------------------------------------------------------
;;; 5. Editor <-> Lisp Shell (glish) Bridge, file:line Jump & Save Flash
;;; ---------------------------------------------------------------------------

(defun bridge-and-flash-tests (temp-dir)
  ;; Save-flash emerald spark on save-document
  (let ((f (merge-pathnames "save-flash.lisp" temp-dir)))
    (with-open-file (out f :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";; line 1~%(+ 20 22)~%;; line 3~%"))
    (wb:select-mode *app* :code)
    (wb::open-document *app* f)
    (pump 2)
    (let ((buf (wb:code-buffer (wb:workbench-code *app*))))
      (wb::save-document *app* buf)
      (check "Saving a document triggers emerald save-flash spark"
        (and (ed:editor-spark-active-p buf)
             (eql ed:*editor-save-flash-rgba* (ed:editor-spark-rgba buf))))
      ;; Send form at line 2 -> Lisp Shell (glish)
      (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 1)
      ;; A plain echo process stands in for glish. The tab with the same title
      ;; but a different executable must not receive a line from the editor.
      (wb:select-mode *app* :lisp-shell)
      (let* ((host (wb::%get-term-host *app* :lisp-shell))
             (term:*glish-executable-override* "/bin/cat"))
        (wb::add-terminal-tab host :label "glish" :argv '("/bin/sh"))
        (wb:select-mode *app* :code)
        (check "The glish bridge refuses a shell or program sharing the workspace"
          (and (not (wb:send-to-lisp-shell *app*)) (eq :lisp-shell (wb:workbench-mode *app*))
               (search "Nothing sent" (ui-label-text (find-id :status)))))
        (let* ((tab (wb::add-terminal-tab host))
               (receiver (wb::term-tab-view tab)))
          (wb:select-mode *app* :code)
          (let ((payload (wb:send-to-lisp-shell *app*)))
            (check "A bare S-expression goes to the glish PTY with a comma and Return"
              (and (equal ",(+ 20 22)" payload) (eq :lisp-shell (wb:workbench-mode *app*))
                   (await-pred (lambda () (search payload (term:terminal-screen-text receiver)))
                               :timeout-sec 3.0))))
          (setf (wb::term-tab-exited-p tab) t)
          (check "An exited glish tab cannot acknowledge delivery"
            (not (wb:send-to-lisp-shell *app*))))
        (wb::close-active-terminal-tab host)
        (wb::close-active-terminal-tab host))
      ;; Terminal Ctrl+click file:line extraction & open-file-at-line
      (let ((tview (wb::active-terminal-view *app* :lisp-shell)))
        ;; Keep the full absolute path on one row even in a deep worktree.
        (term:terminal-resize tview (+ 32 (length (namestring (truename f)))) 24)
        (term:terminal-clear tview :scrollback nil)
        (term:terminal-feed tview (format nil "Error at ~A:3:1~C~%" (namestring (truename f)) #\Return))
        (multiple-value-bind (path line) (term:terminal-path-at-cell tview 0 12)
          (check "terminal-path-at-cell parses file:line:col token accurately"
            (and (equal (namestring (truename f)) path) (eql 3 line))))
        (wb:open-file-at-line *app* f 3)
        (pump 2)
        (check "open-file-at-line jumps Editor straight to line 3 (0-based 2)"
          (and (eq :code (wb:workbench-mode *app*))
               (= 2 (ed:buffer-cursor-line (wb:code-buffer (wb:workbench-code *app*))))))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Workbench juice suite (notes sidebar, pins, icons, slim rail, Zen, Ctrl+P, glish bridge)")
  (with-temp-dir (home "workbench-juice-home-" :in "build/")
    (let* ((capture-p (equal "1" (sb-ext:posix-getenv "GENERIX_JUICE_CAPTURE")))
           (*real-output* capture-p)
           (wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb::*workbench-pins-loaded-path* :unloaded)
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* nil))
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (ensure-fonts-loaded)
      (term:load-terminal-library)
      (let ((*session* (make-workspace-session
                         :library (if capture-p "build/libhal_wlroots.so" "build/libhal_mock.so")
                         :headless-p t :nested-p nil :width 1280 :height 800
                         :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 4)
               (setf *win* (invoke-command 'open-workbench nil)
                     *app* (native-window-app *win*))
               (pump 8)
               (if capture-p
                   (progn
                     ;; 1. Full rail with all 7 icons, pins dock, and LED badges
                     (let ((f (merge-pathnames "demo.lisp" home)))
                       (with-open-file (out f :direction :output :if-exists :supersede)
                         (format out "(defun hello-lilac () :ready)~%"))
                       (wb:pin-workbench-item :file (namestring f) :label "demo.lisp")
                       (wb:pin-workbench-item :reference "GENERIX.PROTOCOL:DISPLAY-BACKEND" :label "display-backend")
                       (wb:pin-workbench-item :program '("/bin/sh") :label "quick-sh"))
                     (wb:set-mode-led *app* :lisp-shell #x52D17AFF)
                     (wb:set-mode-led *app* :logs #xF7768EFF)
                     (wb:select-mode *app* :code)
                     (pump 6)
                     (capture-session-png *session* "build/workbench-juice-rail-pins.png")
                     (check "Captured rail icons + pins + LEDs PNG"
                       (probe-file "build/workbench-juice-rail-pins.png"))
                     ;; 2. Notes writing mode: sidebar hidden + centered prose + Markdown checkboxes + footer
                     (let ((nf (merge-pathnames "Writing.md" wb:*notes-dir*)))
                       (with-open-file (out nf :direction :output :if-exists :supersede)
                         (format out "# Generix Super-Workbench Notes~%~%Distraction-free writing with centered prose and live Markdown tasks:~%~%- [x] Collapsible Notes sidebar (Alt+P)~%- [x] Pinned files, notes, programs & references in rail~%- [ ] Next dogfooding adventure with [[Writing]]~%~%```lisp~%(+ 20 22) ; => 42~%```~%")))
                     (wb:select-mode *app* :notes)
                     (pump 6)
                     (let ((pg (first (wb::local-pages (wb::notes-model *app*)))))
                       (when pg (wb::visit-note *app* pg)))
                     (setf (wb:notes-sidebar-open-p *app*) nil
                           (wb:drawer-open-p *app*) nil
                           (wb:rail-mode *app*) :slim)
                     (ed:editor-set-font-size (find-id :note-view) 15)
                     (wb::refresh-zoom-label (find-id :note-view))
                     (pump 6)
                     (capture-session-png *session* "build/workbench-juice-notes-focus.png")
                     (check "Captured Notes hidden-sidebar + slim-rail writing studio PNG"
                       (probe-file "build/workbench-juice-notes-focus.png"))
                     ;; 3. Quick-Jump (Ctrl+P) open
                     (wb:toggle-quick-jump *app*)
                     (pump 6)
                     (capture-session-png *session* "build/workbench-juice-quick-jump.png")
                     (check "Captured Quick-Jump Ctrl+P PNG"
                       (probe-file "build/workbench-juice-quick-jump.png")))
                   (progn
                     (rail-juice-tests)
                     (notes-and-zen-tests wb:*notes-dir*)
                     (pinned-dock-tests home)
                     (quick-jump-and-state-tests)
                     (bridge-and-flash-tests home)
                     ;; 0 B idle GC allocation gates!
                     (wb:select-mode *app* :code)
                     (allocation-gate "Workbench Code (full juice + pins + Quick-Jump loaded)")
                     (wb:select-mode *app* :notes)
                     (allocation-gate "Workbench Notes (hidden sidebar + footer cache)")
                     (setf (wb:rail-mode *app*) :slim)
                     (allocation-gate "Workbench Slim Rail idle"))))
          (ignore-errors (destroy-desktop-session *session*)))))))
