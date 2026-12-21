(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-settings-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.theme #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:term #:generix.terminal)))
(in-package #:generix.workbench-settings-tests)

(defvar *session*)
(defvar *real-output* nil)
(defvar *app*)
(defvar *win*)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun pump (&optional (n 1) (timeout-ms nil))
  (let ((ms (or timeout-ms (if *real-output* 16 0))))
    (dotimes (i n) (session-step *session* :timeout-ms ms))))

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

(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))

(defun click (node &optional (button 272))
  (at (+ (ui-x node) 5) (+ (ui-y node) 6))
  (press button 1)
  (press button 0))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container)
           (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun all-nodes (&optional (node (ui-app-root *app*)))
  (cons node (and (typep node 'ui-container) (mapcan #'all-nodes (copy-list (ui-children node))))))

(defun allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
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
;;; Settings Tab Tests
;;; ---------------------------------------------------------------------------

(defun theme-choice-tests ()
  (let* ((crimson (find-theme :motif-crimson))
         (indigo (find-theme :motif-indigo))
         (*themes* (make-hash-table :test #'eq))
         (generix.theme::*theme-generation* 0))
    (setf (gethash :motif-indigo *themes*) indigo
          (gethash :motif-crimson *themes*) crimson)
    (define-theme :test-custom
      :active-base #x335599FF :chrome-base #x8899AAFF
      :backdrop-base #x334455FF :well-base #x112233FF)
    (check "Theme buttons omit unregistered presets and a registered but disallowed theme"
      (and (find-theme :test-custom)
           (equal (wb::%theme-setting-choices) '(:motif-crimson :motif-indigo))))
    (let ((generix.protocol::*settings* (make-hash-table :test #'eq)))
      (define-setting :active-theme (member :test-custom :missing :motif-indigo :motif-crimson)
        :motif-indigo "Private theme choices")
      (check "An allowed custom theme follows declaration order"
        (equal (wb::%theme-setting-choices) '(:test-custom :motif-indigo :motif-crimson))))))

(defun settings-navigation-tests ()
  (check "Settings mode is registered in the mode rail with :settings icon"
    (and (find-id :rail-settings)
         (eq :settings (ui-button-icon (find-id :rail-settings)))))
  (check "Settings tab adds no extra ui-tab-view (only context drawer remains)"
    (equal (list (find-id :right))
           (remove-if-not (lambda (n) (and (typep n 'ui-tab-view) (not (typep n 'wb::deck)))) (all-nodes))))
  ;; Ctrl+, opens Settings
  (key #x2c #x04)
  (check "Ctrl+, switches directly to :settings mode"
    (eq :settings (wb:workbench-mode *app*)))
  ;; Ctrl+1 back to Code, then Ctrl+7 back to Settings
  (key #x31 #x04)
  (check "Ctrl+1 returns to :code mode" (eq :code (wb:workbench-mode *app*)))
  (key #x37 #x04)
  (check "Ctrl+7 opens :settings mode" (eq :settings (wb:workbench-mode *app*)))
  ;; Category filtering hides/shows cards cleanly
  (click (find-id :set-cat-fonts)) (pump 2)
  (check "Clicking Fonts category shows only Fonts card"
    (and (ui-visible-p (find-id :settings-sec-fonts))
         (not (ui-visible-p (find-id :settings-sec-layout)))
         (not (ui-visible-p (find-id :settings-sec-theme)))))
  (click (find-id :set-cat-all)) (pump 2)
  (check "Clicking All category restores all 5 Settings cards"
    (every (lambda (id) (ui-visible-p (find-id id)))
           '(:settings-sec-fonts :settings-sec-layout :settings-sec-editor
             :settings-sec-shells :settings-sec-theme))))

(defun font-sizing-tests ()
  ;; Quick Scale Preset: Large 18px
  (click (find-id :set-scale-18)) (pump 2)
  (check "Large 18 preset resizes UI, Code, Notes, REPL, and glish to 18px"
    (and (= 18 *ui-font-size*)
         (= 18 (setting-value :ui-font-size))
         (= 18 (ed:editor-effective-font-size (wb:workbench-code *app*)))
         (= 18 (ed:editor-effective-font-size (find-id :note-view)))
         (= 18 generix.shell:*shell-font-size*)
         (= 18 wb:*lisp-shell-default-font-size*)
         (= 29 (generix.ui::ui-control-height))))
  ;; Master Scale A- decrements all by 1px -> 17px
  (click (find-id :set-scale-dec)) (pump 2)
  (check "Master Scale A- decrements all Workbench font sizes to 17px"
    (and (= 17 *ui-font-size*)
         (= 17 (ed:editor-effective-font-size (wb:workbench-code *app*)))
         (= 17 (ed:editor-effective-font-size (find-id :note-view)))
         (= 17 generix.shell:*shell-font-size*)
         (= 17 wb:*lisp-shell-default-font-size*)))
  ;; Individual per-element font steppers work independently
  (wb:workbench-set-font-size *app* :ui 14)
  (wb:workbench-set-font-size *app* :code 16)
  (wb:workbench-set-font-size *app* :notes 19)
  (wb:workbench-set-font-size *app* :repl 15)
  (wb:workbench-set-font-size *app* :lisp-shell 17)
  (pump 2)
  (check "Per-element font sizing sets independent sizes and updates readouts"
    (and (= 14 *ui-font-size*)
         (= 16 (ed:editor-effective-font-size (wb:workbench-code *app*)))
         (= 19 (ed:editor-effective-font-size (find-id :note-view)))
         (= 15 generix.shell:*shell-font-size*)
         (= 17 wb:*lisp-shell-default-font-size*)
         (equal "14px" (ui-label-text (find-id :set-font-ui-val)))
         (equal "16px" (ui-label-text (find-id :set-font-code-val)))
         (equal "19px" (ui-label-text (find-id :set-font-notes-val)))
         (equal "15px" (ui-label-text (find-id :set-font-repl-val)))
         (equal "17px" (ui-label-text (find-id :set-font-glish-val)))
         (equal "16px" (ui-label-text (find-id :code-zoom-reset)))
         (equal "19px" (ui-label-text (find-id :note-zoom-reset)))))
  ;; Non-default font cursor hit-test & HiDPI scale alignment
  (let* ((cv (wb:workbench-code *app*))
         (sample "The quick brown fox (defun foo-bar 42)")
         (sfp (round (* 1.5d0 generix.canvas:+canvas-scale-fp-one+))))
    (setf (wb::code-last-scale-fp cv) sfp)
    (let* ((px15 (generix.canvas:measure-text-at-scale (subseq sample 0 15) sfp :font (wb::code-font cv)))
           (col15 (wb::%code-col-for-x cv sample 0 (length sample) px15))
           (inp (make-instance 'ui-text-input :value sample)))
      (setf (generix.ui::input-last-scale-fp inp) sfp)
      (check "Non-default 16px editor & scaled ui-text-input cursor positions round-trip exactly at 1.5x HiDPI"
        (and (= 15 col15)
             (= (generix.ui::text-index-at-x inp (generix.ui::text-position-x inp 15)) 15))))
    (setf (wb::code-last-scale-fp cv) generix.canvas:+canvas-scale-fp-one+))
  ;; UI font family toggle
  (click (find-id :set-uifont-mono)) (pump 2)
  (check "UI Font Family toggles to :mono"
    (and (eq :mono (setting-value :ui-font-mode)) *ui-font-use-mono-p*))
  (click (find-id :set-uifont-sans)) (pump 2)
  (check "UI Font Family toggles back to :sans"
    (and (eq :sans (setting-value :ui-font-mode)) (not *ui-font-use-mono-p*))))

(defun element-controls-and-persistence-tests ()
  ;; Layout controls
  (wb::%set-settings-category *app* :layout)
  (pump 2)
  (check "Show REPL in rail defaults to NIL and keeps :rail-repl hidden"
    (and (not (wb:workbench-show-repl-in-rail-p))
         (not (ui-visible-p (find-id :rail-repl)))))
  (click (find-id :set-repl-rail-show)) (pump 2)
  (check "Clicking Show REPL in rail immediately reveals :rail-repl and updates setting"
    (and (wb:workbench-show-repl-in-rail-p)
         (ui-visible-p (find-id :rail-repl))))
  (click (find-id :set-rail-slim)) (pump 2)
  (click (find-id :set-prose-920)) (pump 2)
  (check "Layout controls switch rail to :slim and Notes prose width to 920px"
    (and (eq :slim (wb:rail-mode *app*)) (eql 920 wb:*notes-prose-max-width*)))
  ;; Editor & Notes controls
  (wb::%set-settings-category *app* :editor)
  (pump 2)
  (click (find-id :set-wrap-off)) (pump 2)
  (click (find-id :set-target-live)) (pump 2)
  (click (find-id :set-sparks-off)) (pump 2)
  (click (find-id :set-idle-sync-inc)) (pump 2)
  (check "Editor & Notes controls toggle wrap, eval target, sparks, and sync interval"
    (and (not (ed:editor-line-wrap-p))
         (eq :live (wb::run-target *app*))
         (not wb:*workbench-sparks-enabled-p*)
         (= 15000 wb:*notes-idle-sync-ms*)))
  ;; Shells & Logs controls
  (wb::%set-settings-category *app* :shells)
  (pump 2)
  (click (find-id :set-log-tail-inc)) (pump 2)
  (click (find-id :set-log-rows-inc)) (pump 2)
  (check "Shells & Logs controls adjust tail poll interval and max log rows"
    (and (= 1250 wb::*logs-tail-interval-ms*)
         (= 500 wb::*logs-max-rows*)))
  ;; Theme, Motion & Sound controls
  (wb::%set-settings-category *app* :theme)
  (pump 2)
  (click (find-id :set-theme-indigo)) (pump 2)
  (click (find-id :set-motion-snappy)) (pump 2)
  (click (find-id :set-sounds-off)) (pump 2)
  (check "Theme, Motion & Sound controls apply live desktop settings"
    (and (eq :motif-indigo (setting-value :active-theme))
         (eq :motif-indigo (theme-name (active-theme)))
         (eq :snappy (setting-value :ui-motion-profile))
         (null (setting-value :ui-sounds))))
  ;; Save -> Reset Defaults -> Restore roundtrip!
  (wb::%set-settings-category *app* :all)
  (pump 2)
  (click (find-id :settings-save)) (pump 2)
  (check "SAVE writes workbench-state.sexp v2 with all font & element preferences"
    (probe-file wb:*workbench-state-path*))
  (click (find-id :settings-reset)) (pump 2)
  (check "RESET DEFAULTS restores 13px across all Workbench fonts and full-width Notes"
    (and (= 13 *ui-font-size*)
         (= 13 (ed:editor-effective-font-size (wb:workbench-code *app*)))
         (= 13 (ed:editor-effective-font-size (find-id :note-view)))
         (= 13 generix.shell:*shell-font-size*)
         (= 13 wb:*lisp-shell-default-font-size*)
         (= 24 (generix.ui::ui-control-height))
         (eq :full (wb:rail-mode *app*))
         (not (wb:workbench-show-repl-in-rail-p))
         (not (ui-visible-p (find-id :rail-repl)))
         (null wb:*notes-prose-max-width*)
         (ed:editor-line-wrap-p)
         (eq :sandbox (wb::run-target *app*))
         wb:*workbench-sparks-enabled-p*
         (= 10000 wb:*notes-idle-sync-ms*)
         (= 1000 wb::*logs-tail-interval-ms*)
         (= 400 wb::*logs-max-rows*)))
  (wb:restore-workbench-state *app*)
  (pump 2)
  (check "restore-workbench-state restores all custom font sizes and element preferences"
    (and (= 14 *ui-font-size*)
         (= 16 (ed:editor-effective-font-size (wb:workbench-code *app*)))
         (= 19 (ed:editor-effective-font-size (find-id :note-view)))
         (= 15 generix.shell:*shell-font-size*)
         (= 17 wb:*lisp-shell-default-font-size*)
         (eq :slim (wb:rail-mode *app*))
         (wb:workbench-show-repl-in-rail-p)
         (ui-visible-p (find-id :rail-repl))
         (eql 920 wb:*notes-prose-max-width*)
         (not wb:*workbench-sparks-enabled-p*)
         (= 15000 wb:*notes-idle-sync-ms*)
         (= 1250 wb::*logs-tail-interval-ms*)
         (= 500 wb::*logs-max-rows*)))
  ;; Clean reset back to 13px + Crimson for idle gate
  (wb:workbench-reset-settings *app*)
  (generix.theme:switch-theme :motif-crimson)
  (setf (setting-value :ui-motion-profile :by :workbench) :spring
        (setting-value :ui-sounds :by :workbench) t)
  (pump 4))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Workbench Settings tab suite (fonts, scaling, layout, editor, notes, shells, logs, theme)")
  (with-temp-dir (home "workbench-settings-home-" :in "build/")
    (let* ((capture-p (equal "1" (sb-ext:posix-getenv "GENERIX_SETTINGS_CAPTURE")))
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
                     ;; 1. Default 13px Settings tab showing Typography, Preview & Layout
                     (wb:select-mode *app* :settings)
                     (pump 6)
                     (capture-session-png *session* "build/workbench-settings-tab.png")
                     (check "Captured Workbench Settings tab PNG (13px)"
                       (probe-file "build/workbench-settings-tab.png"))
                     ;; 2. Scaled to Comfort 16px across all elements (UI + Code + Notes + REPL + Term)
                     (wb:workbench-apply-font-scale *app* 16)
                     (pump 6)
                     (capture-session-png *session* "build/workbench-settings-large-fonts.png")
                     (check "Captured Workbench Settings tab PNG (16px scaled)"
                       (probe-file "build/workbench-settings-large-fonts.png"))
                     (wb:workbench-reset-settings *app*))
                   (progn
                     (theme-choice-tests)
                     (settings-navigation-tests)
                     (font-sizing-tests)
                     (element-controls-and-persistence-tests)
                     (wb:select-mode *app* :settings)
                     (allocation-gate "Workbench Settings tab idle"))))
          (ignore-errors (wb:workbench-reset-settings *app*))
          (ignore-errors (destroy-desktop-session *session*)))))))
