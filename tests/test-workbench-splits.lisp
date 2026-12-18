(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-splits-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:s2 #:generix.side2)
                    (#:mc #:generix.side2-ui)))
(in-package #:generix.workbench-splits-tests)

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

(defun click (node &optional (button 272) (mods 0))
  (at (+ (ui-x node) (max 5 (floor (ui-w node) 2)))
      (+ (ui-y node) (max 6 (floor (ui-h node) 2))))
  (press button 1 mods)
  (press button 0 mods))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container)
           (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun all-nodes (&optional (node (ui-app-root *app*)))
  (cons node (when (typep node 'ui-container)
               (loop for kid in (ui-children node) append (all-nodes kid)))))

(defun has-placeholder-p (container)
  (some (lambda (n) (typep n 'wb::split-placeholder)) (ui-children container)))

(defun allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
  (let* ((root (ui-app-root *app*))
         (quiet-ticks (round (* 0.25 internal-time-units-per-second)))
         (deadline (+ (get-internal-real-time)
                      (round (* 2.5 internal-time-units-per-second))))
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
;;; 1. Default Single-Pane Invariants
;;; ---------------------------------------------------------------------------

(defun single-pane-invariant-tests ()
  (let* ((center (find-id :center))
         (inner (find-id :inner))
         (drawer (find-id :right))
         (ws (find-id :workspace-split))
         (sec (find-id :split-secondary))
         (tab-views (remove-if-not (lambda (n)
                                     (and (typep n 'ui-tab-view)
                                          (not (typep n 'wb::deck))))
                                   (all-nodes))))
    (check "Single-pane startup: split closed, :center intact, no split-placeholders"
      (and (not (wb:workbench-split-open-p *app*))
           (null (wb:workbench-split-mode *app*))
           (eq :primary (wb:workbench-focused-split *app*))
           (eq :code (wb:workbench-mode *app*))
           (typep center 'wb::mode-deck)
           (typep ws 'wb::workspace-split)
           (generix.ui::split-collapsed-p ws)
           (null (ui-children sec))
           (not (has-placeholder-p center))))
    (check "Single-pane startup: :right drawer remains the ONLY non-deck ui-tab-view"
      (equal (list drawer) tab-views))
    ;; Closing drawer gives :center exact (- (ui-w :inner) 8) width (0 extra px from collapsed workspace-split)
    (setf (wb:drawer-open-p *app*) nil)
    (pump 3)
    (check "Single-pane geometry: collapsed workspace-split consumes 0 px (:center w = :inner w - 8)"
      (= (ui-w center) (- (ui-w inner) 8)))
    (setf (wb:drawer-open-p *app*) t)
    (pump 3)))

;;; ---------------------------------------------------------------------------
;;; 2. Split Open (:right & :below), Focus, Swap, Select-Mode & Close
;;; ---------------------------------------------------------------------------

(defun split-lifecycle-tests ()
  (let* ((center (find-id :center))
         (primary (find-id :split-primary))
         (secondary (find-id :split-secondary))
         (orig-count (length (ui-children center)))
         (orig-children (copy-list (ui-children center))))
    ;; Opening the current primary mode alone refuses gracefully
    (check "workbench-split-open rejects splitting primary mode alongside itself when closed"
      (and (null (wb:workbench-split-open *app* :code :direction :right))
           (not (wb:workbench-split-open-p *app*))))

    ;; Open :notes to the right
    (check "workbench-split-open :notes :direction :right mounts both panes side-by-side"
      (and (wb:workbench-split-open *app* :notes :direction :right)
           (progn (pump 4) t)
           (wb:workbench-split-open-p *app*)
           (eq :code (wb:workbench-mode *app*))
           (eq :notes (wb:workbench-split-mode *app*))
           (eq :right (wb:workbench-split-direction *app*))
           (eq :secondary (wb:workbench-focused-split *app*))
           (= orig-count (length (ui-children center)))
           (has-placeholder-p center)
           (= 1 (length (ui-children secondary)))
           (ui-visible-p (first (ui-children secondary)))
           (> (ui-w primary) 120)
           (> (ui-w secondary) 120)
           (> (ui-h primary) 120)
           (> (ui-h secondary) 120)
           (< (ui-x primary) (ui-x secondary))
           (= (ui-y primary) (ui-y secondary))))

    ;; Switch direction to :below (stacked top/bottom)
    (check "workbench-split-open :notes :direction :below stacks primary above secondary"
      (and (wb:workbench-split-open *app* :notes :direction :below)
           (progn (pump 4) t)
           (eq :below (wb:workbench-split-direction *app*))
           (> (ui-w primary) 200)
           (> (ui-w secondary) 200)
           (> (ui-h primary) 100)
           (> (ui-h secondary) 100)
           (= (ui-x primary) (ui-x secondary))
           (< (ui-y primary) (ui-y secondary))))

    ;; Return to :right and test focus toggling + pointer click focus
    (wb:workbench-split-open *app* :notes :direction :right)
    (pump 3)
    (check "workbench-split-focus-other toggles between :secondary and :primary"
      (and (eq :secondary (wb:workbench-focused-split *app*))
           (eq :primary (wb:workbench-split-focus-other *app*))
           (eq :primary (wb:workbench-focused-split *app*))
           (eq (wb:workbench-code *app*) (ui-focused-node (ui-app-root *app*)))
           (eq :secondary (wb:workbench-split-focus-other *app*))
           (eq :secondary (wb:workbench-focused-split *app*))))

    ;; Clicking inside primary frame moves focused split to :primary
    (click primary)
    (pump 2)
    (check "Clicking inside primary split frame updates focused-split to :primary"
      (eq :primary (wb:workbench-focused-split *app*)))
    (click secondary)
    (pump 2)
    (check "Clicking inside secondary split frame updates focused-split to :secondary"
      (eq :secondary (wb:workbench-focused-split *app*)))

    ;; Swap primary <-> secondary
    (check "workbench-split-swap exchanges primary (:code) and secondary (:notes)"
      (and (wb:workbench-split-swap *app*)
           (progn (pump 3) t)
           (wb:workbench-split-open-p *app*)
           (eq :notes (wb:workbench-mode *app*))
           (eq :code (wb:workbench-split-mode *app*))
           (eq :right (wb:workbench-split-direction *app*))
           (= orig-count (length (ui-children center)))))

    ;; select-mode on the currently secondary mode (:code) swaps it back to primary cleanly
    (wb:select-mode *app* :code)
    (pump 3)
    (check "select-mode on secondary mode swaps it into primary while preserving split"
      (and (wb:workbench-split-open-p *app*)
           (eq :code (wb:workbench-mode *app*))
           (eq :notes (wb:workbench-split-mode *app*))
           (eq :primary (wb:workbench-focused-split *app*))))

    ;; select-mode on an unrelated mode (:docs) switches primary while keeping :notes in secondary
    (wb:select-mode *app* :docs)
    (pump 3)
    (check "select-mode on a third mode (:docs) updates primary while preserving secondary (:notes)"
      (and (wb:workbench-split-open-p *app*)
           (eq :docs (wb:workbench-mode *app*))
           (eq :notes (wb:workbench-split-mode *app*))))

    ;; Switching secondary pane to :code replaces :notes cleanly
    (wb:workbench-split-set-secondary *app* :code)
    (pump 3)
    (check "workbench-split-set-secondary replaces secondary pane without leaking placeholders"
      (and (wb:workbench-split-open-p *app*)
           (eq :docs (wb:workbench-mode *app*))
           (eq :code (wb:workbench-split-mode *app*))
           (= 1 (count-if (lambda (n) (typep n 'wb::split-placeholder)) (ui-children center)))))

    ;; Dynamic mode registration & removal while split is open
    (unwind-protect
         (progn
           (wb:define-workbench-mode :temp-split-ext :label "TempExt" :order 95
             :body-builder (lambda (app) (declare (ignore app))
                             (make-instance 'ui-label :text "Temporary Extension")))
           (pump 3)
           (check "refresh-workbench-extensions preserves an open split when a new mode registers"
             (and (wb:workbench-split-open-p *app*)
                  (eq :docs (wb:workbench-mode *app*))
                  (eq :code (wb:workbench-split-mode *app*))
                  (= 1 (length (ui-children secondary))))))
      (wb:remove-workbench-mode :temp-split-ext)
      (pump 3))

    ;; Close with :keep :primary
    (wb:workbench-split-close *app* :keep :primary)
    (pump 3)
    (check "workbench-split-close :keep :primary keeps :docs and restores :center children identically"
      (and (not (wb:workbench-split-open-p *app*))
           (eq :docs (wb:workbench-mode *app*))
           (null (wb:workbench-split-mode *app*))
           (null (ui-children secondary))
           (not (has-placeholder-p center))
           (equal orig-children (ui-children center))))

    ;; Close with :keep :secondary
    (wb:select-mode *app* :code)
    (wb:workbench-split-open *app* :notes :direction :right)
    (pump 3)
    (wb:workbench-split-focus-other *app*) ; focus :primary
    (wb:workbench-split-close *app* :keep :secondary)
    (pump 3)
    (check "workbench-split-close :keep :secondary promotes :notes to primary and clears placeholders"
      (and (not (wb:workbench-split-open-p *app*))
           (eq :notes (wb:workbench-mode *app*))
           (not (has-placeholder-p center))
           (equal orig-children (ui-children center))))

    ;; Close with :keep :focused (while :secondary is focused)
    (wb:select-mode *app* :code)
    (wb:workbench-split-open *app* :docs :direction :right)
    (pump 3)
    (wb:workbench-split-close *app* :keep :focused)
    (pump 3)
    (check "workbench-split-close :keep :focused keeps the focused secondary mode (:docs)"
      (and (not (wb:workbench-split-open-p *app*))
           (eq :docs (wb:workbench-mode *app*))
           (not (has-placeholder-p center))
           (equal orig-children (ui-children center))))

    (wb:select-mode *app* :code)
    (pump 2)))

;;; ---------------------------------------------------------------------------
;;; 3. Command Palette (> mode) & Side2 Custom Terminal Name Discovery
;;; ---------------------------------------------------------------------------

(defun command-palette-and-side2-tests ()
  (wb:select-mode *app* :code)
  (pump 2)
  (let* ((cmds (wb::%collect-command-candidates *app*))
         (labels (mapcar #'wb::jump-item-label cmds)))
    (check "Command Palette (> mode) includes Split Right/Below, Focus/Swap/Close, and Side2 rename"
      (and (member "Split Right: Notes" labels :test #'string=)
           (member "Split Below: Notes" labels :test #'string=)
           (member "Split Right: Docs" labels :test #'string=)
           (member "Focus Other Split" labels :test #'string=)
           (member "Swap Split Panes" labels :test #'string=)
           (member "Close Split" labels :test #'string=)
           (member "Side2: Rename Space / Tab / Terminal…" labels :test #'string=))))

  ;; Execute "> Split Right: Notes" interactively via Command Palette
  (wb:open-command-palette *app*)
  (pump 2)
  (setf (ui-value (find-id :quick-jump-input)) "> Split Right: Notes")
  (pump 2)
  (key #xFF0D 0)
  (pump 4)
  (check "Executing '> Split Right: Notes' in Command Palette opens Notes split right"
    (and (not (wb:quick-jump-open-p *app*))
         (wb:workbench-split-open-p *app*)
         (eq :code (wb:workbench-mode *app*))
         (eq :notes (wb:workbench-split-mode *app*))
         (eq :right (wb:workbench-split-direction *app*))))

  ;; Execute "> Close Split" via Command Palette
  (wb:open-command-palette *app*)
  (pump 2)
  (setf (ui-value (find-id :quick-jump-input)) "> Close Split")
  (pump 2)
  (key #xFF0D 0)
  (pump 3)
  (check "Executing '> Close Split' in Command Palette closes the split cleanly"
    (not (wb:workbench-split-open-p *app*)))

  ;; Verify Side2 custom terminal name discovery (works both before and after side2-polish merge)
  (let ((orig-endpoints s2::*endpoints*)
        (orig-gen s2::*model-generation*)
        (custom-sym (intern "SIDE2-TERMINAL-CUSTOM-NAME" :generix.side2-ui))
        (had-custom-fn nil)
        (orig-custom-fn nil))
    (setf had-custom-fn (fboundp custom-sym)
          orig-custom-fn (and had-custom-fn (fdefinition custom-sym)))
    (unwind-protect
         (let* ((ep (make-instance 's2:side2-cl-endpoint :name "workstation" :socket-path "/tmp/mock-s2-splits.sock"))
                (daemon (make-instance 's2:side2-daemon :id 88 :endpoint ep))
                (term (s2::%intern daemon 's2:side2-terminal 74))
                (agent (s2::%intern daemon 's2:side2-agent 74)))
           (setf (s2:endpoint-state ep) :connected
                 (s2:endpoint-daemon ep) daemon
                 (s2:side2-terminal-cols term) 120
                 (s2:side2-terminal-rows term) 40
                 (s2:side2-terminal-alive-p term) t
                 (s2:side2-agent-state agent) :working
                 (s2:side2-agent-harness agent) "agy"
                 (s2:side2-agent-detail agent) "Building splits"
                 (s2:side2-daemon-terminals daemon) (list term)
                 (s2:side2-daemon-agents daemon) (list agent)
                 s2::*endpoints* (list ep))
           (setf (fdefinition custom-sym)
                 (lambda (tm) (when (eq tm term) "Backend Builder")))
           (s2::%touch)
           (pump 2)
           (let* ((cands (wb::%collect-jump-candidates *app*))
                  (s2-term (find "S2-TERM" cands :key #'wb::jump-item-kind :test #'string=))
                  (s2-agent (find "S2-AGENT" cands :key #'wb::jump-item-kind :test #'string=)))
             (check "Quick-Jump uses Side2 custom terminal name as label and keeps original harness/id searchable"
               (and s2-term s2-agent
                    (string= "Backend Builder" (wb::jump-item-label s2-term))
                    (search "agy #74" (wb::jump-item-detail s2-term))
                    (string= "Backend Builder" (wb::jump-item-label s2-agent))
                    (search "agy #74" (wb::jump-item-detail s2-agent))
                    (wb::%score-jump-item "Backend Builder" s2-term)
                    (wb::%score-jump-item "agy #74" s2-term)))))
      (if had-custom-fn
          (setf (fdefinition custom-sym) orig-custom-fn)
          (fmakunbound custom-sym))
      (setf s2::*endpoints* orig-endpoints
            s2::*model-generation* orig-gen)
      (s2::%touch)
      (pump 2))))

;;; ---------------------------------------------------------------------------
;;; 4. Keyboard Shortcuts (Ctrl+Alt+V / O / X / W)
;;; ---------------------------------------------------------------------------

(defun keyboard-shortcut-tests ()
  (wb:select-mode *app* :code)
  (pump 2)
  ;; Ctrl+Alt+V opens Quick Split Right
  (key #x76 #x0c)
  (pump 3)
  (check "Ctrl+Alt+V opens a quick side-by-side split"
    (and (wb:workbench-split-open-p *app*)
         (eq :code (wb:workbench-mode *app*))
         (eq :right (wb:workbench-split-direction *app*))))
  (let ((sec-mode (wb:workbench-split-mode *app*)))
    ;; Ctrl+Alt+O toggles focus between :secondary and :primary
    (key #x6f #x0c)
    (pump 2)
    (check "Ctrl+Alt+O focuses the other split pane (:primary)"
      (eq :primary (wb:workbench-focused-split *app*)))
    (key #x6f #x0c)
    (pump 2)
    (check "Ctrl+Alt+O again focuses :secondary"
      (eq :secondary (wb:workbench-focused-split *app*)))
    ;; Ctrl+Alt+X swaps primary and secondary
    (key #x78 #x0c)
    (pump 3)
    (check "Ctrl+Alt+X swaps primary and secondary split panes"
      (and (eq sec-mode (wb:workbench-mode *app*))
           (eq :code (wb:workbench-split-mode *app*))))
    ;; Ctrl+Alt+W closes the split
    (key #x77 #x0c)
    (pump 3)
    (check "Ctrl+Alt+W closes the active workspace split"
      (and (not (wb:workbench-split-open-p *app*))
           (null (wb:workbench-split-mode *app*))))))

;;; ---------------------------------------------------------------------------
;;; 5. Optional Headless wlroots Visual Capture (Side2 + Notes Split)
;;; ---------------------------------------------------------------------------

(defun capture-split-screenshots (capture-dir)
  (let* ((dir (uiop:ensure-directory-pathname capture-dir))
         (had-side2 (wb:find-workbench-mode :side2))
         (orig-endpoints s2::*endpoints*)
         (orig-gen s2::*model-generation*)
         (nf (merge-pathnames "SplitNotes.md" wb:*notes-dir*)))
    (ensure-directories-exist dir)
    (with-open-file (out nf :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# Side2 + Notes Split~%~%Zero-clutter workspace split rendered side by side:~%~%- [x] Primary pane: Side2 Mission Control~%- [x] Secondary pane: Notes Markdown editor~%- [ ] Ctrl+Alt+O focus · Ctrl+Alt+X swap · Ctrl+Alt+W close~%"))
    (unwind-protect
         (progn
           ;; Populate a mock Side2 daemon so Side2 has rich visible content
           (let* ((ep (make-instance 's2:side2-cl-endpoint :name "steam-machine" :socket-path "/tmp/mock-s2-cap.sock"))
                  (daemon (make-instance 's2:side2-daemon :id 1 :endpoint ep))
                  (space (s2::%intern daemon 's2:side2-space 1))
                  (tab (s2::%intern daemon 's2:side2-tab 10))
                  (term (s2::%intern daemon 's2:side2-terminal 74))
                  (agent (s2::%intern daemon 's2:side2-agent 74)))
             (setf (s2:endpoint-state ep) :connected
                   (s2:endpoint-daemon ep) daemon
                   (s2:side2-space-name space) "generix"
                   (s2:side2-space-cwd space) "/home/swatson/Repos/lilac/generix"
                   (s2:side2-tab-space tab) space
                   (s2:side2-tab-title tab) "splits-worker"
                   (s2:side2-space-tabs space) (list tab)
                   (s2:side2-terminal-cols term) 100
                   (s2:side2-terminal-rows term) 32
                   (s2:side2-terminal-alive-p term) t
                   (s2:side2-agent-state agent) :working
                   (s2:side2-agent-harness agent) "agy"
                   (s2:side2-agent-detail agent) "Implementing zero-clutter Workbench splits"
                   (s2:side2-daemon-spaces daemon) (list space)
                   (s2:side2-daemon-terminals daemon) (list term)
                   (s2:side2-daemon-agents daemon) (list agent)
                   s2::*endpoints* (list ep))
             (s2::%touch))
           (unless had-side2
             (wb:define-workbench-mode :side2 :label "Side2" :order 55 :icon :side2
               :body-builder (lambda (app)
                               (declare (ignore app))
                               (mc:make-side2-workbench-view))))
           (setf (wb:drawer-open-p *app*) nil)
           (wb:select-mode *app* :side2)
           (wb:workbench-split-open *app* :notes :direction :right)
           (pump 8)
           (let ((pg (and (wb::notes-model *app*)
                          (first (wb::local-pages (wb::notes-model *app*))))))
             (when pg (wb::visit-note *app* pg)))
           (setf (wb:notes-sidebar-open-p *app*) nil)
           (pump 8)
           (let ((p1 (namestring (merge-pathnames "workbench-splits-side2-notes.png" dir))))
             (capture-session-png *session* p1)
             (check "Captured headless wlroots Side2 + Notes split PNG"
               (probe-file p1)))
           ;; Also capture Editor + Notes :below split
           (wb:select-mode *app* :code)
           (wb:workbench-split-open *app* :notes :direction :below)
           (pump 8)
           (let ((p2 (namestring (merge-pathnames "workbench-splits-editor-notes-below.png" dir))))
             (capture-session-png *session* p2)
             (check "Captured headless wlroots Editor + Notes (:below) split PNG"
               (probe-file p2)))
           (wb:workbench-split-close *app* :keep :primary)
           (setf (wb:drawer-open-p *app*) t)
           (pump 4))
      (unless had-side2
        (wb:remove-workbench-mode :side2))
      (setf s2::*endpoints* orig-endpoints
            s2::*model-generation* orig-gen)
      (s2::%touch)
      (pump 3))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Workbench Splits Suite (zero-clutter splits, palette, shortcuts, 0 B idle)")
  (with-temp-dir (home "workbench-splits-home-" :in "build/")
    (let* ((capture-dir-env (sb-ext:posix-getenv "GENERIX_CAPTURE_DIR"))
           (capture-flag (equal "1" (sb-ext:posix-getenv "GENERIX_SPLITS_CAPTURE")))
           (capture-dir (cond
                          ((and capture-dir-env (plusp (length capture-dir-env))) capture-dir-env)
                          (capture-flag "build/")
                          (t nil)))
           (capture-p (and capture-dir (probe-file "build/libhal_wlroots.so") t))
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
                   (capture-split-screenshots capture-dir)
                   (progn
                     (single-pane-invariant-tests)
                     (split-lifecycle-tests)
                     (command-palette-and-side2-tests)
                     (keyboard-shortcut-tests)
                     ;; Strict 0 B idle allocation gate while a split is open!
                     (wb:select-mode *app* :code)
                     (wb:workbench-split-open *app* :docs :direction :right)
                     (pump 6)
                     (allocation-gate "Workbench idle with Code | Docs split open")
                     (wb:workbench-split-close *app* :keep :primary)
                     (pump 4)
                     (allocation-gate "Workbench idle after closing split"))))
          (ignore-errors (destroy-desktop-session *session*)))))))
