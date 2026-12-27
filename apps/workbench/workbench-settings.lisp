(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Super-Workbench Settings Tab (:settings mode, Ctrl+8 / Ctrl+,)
;;;
;;; Unified Motif/Genera control panel for every Super-Workbench element:
;;;   1. Typography & Font Sizes (Master scale + presets + per-element sizes + live preview)
;;;   2. Layout & Chrome (Rail mode, Drawer, Notes sidebar, Notes prose width, Zen)
;;;   3. Editor & Notes (Line wrap, Eval target, Sparks, Notes dir, Switchyard sync)
;;;   4. Shells, Terminal & Logs (glish path, lilac-logd socket, tail rate, max rows)
;;;   5. Theme, Motion & Sound (Motif ramp, Chrome finish, Motion profile, UI sounds)
;;;
;;; Zero allocations at idle: all rows are retained nodes refreshed only when
;;; entering :settings or when a control is clicked.
;;; ---------------------------------------------------------------------------

(defstruct settings-state
  app
  (category :all)         ; :all | :fonts | :layout | :editor | :shells | :theme
  scroll                  ; ui-scroll-view
  sections                ; alist ((:fonts . card) (:layout . card) ...)
  preview                 ; font-preview-card
  summary-badge           ; ui-badge in header bar
  ;; Dynamic value labels / inputs refreshed on change
  ui-size-lbl
  code-size-lbl
  notes-size-lbl
  repl-size-lbl
  lisp-shell-size-lbl
  terminal-size-lbl
  side2-size-lbl
  mcp-status-lbl
  prose-lbl
  idle-sync-lbl
  max-sync-lbl
  log-tail-lbl
  log-rows-lbl
  notes-dir-input
  glish-path-input
  logd-socket-input
  backdrop-shader-btn)

(defvar *settings-states* (make-hash-table :test #'eq :weakness :key))
(defun %get-settings-state (app) (gethash app *settings-states*))

;;; ---------------------------------------------------------------------------
;;; Public Font & Settings Control API
;;; ---------------------------------------------------------------------------

(defun %side2-ui-call (name &rest args)
  (let* ((pkg (find-package :generix.side2-ui))
         (sym (and pkg (find-symbol name pkg))))
    (when (and sym (fboundp sym))
      (apply sym args))))

(defun %current-element-font-size (app element)
  (ecase element
    (:ui generix.canvas:*ui-font-size*)
    (:code (ed:editor-effective-font-size (workbench-code app)))
    (:notes (let ((nv (widget app :note-view)))
              (if nv (ed:editor-effective-font-size nv)
                  (ed:editor-effective-font-size (workbench-code app)))))
    (:repl generix.shell:*shell-font-size*)
    (:lisp-shell (let ((v (active-terminal-view app :lisp-shell)))
                   (if v (term:terminal-font-size v) *lisp-shell-default-font-size*)))
    (:terminal (let ((v (active-terminal-view app :lisp-shell)))
                 (if v (term:terminal-font-size v) *lisp-shell-default-font-size*)))
    (:side2 (let ((sz (%side2-ui-call "SIDE2-TERMINAL-FONT-SIZE")))
              (if (integerp sz) sz 13)))))

(defun %invalidate-workbench-layout (app)
  (when (and app (ui-app-root app))
    (ui-invalidate (ui-app-root app) :layout t))
  (let ((sess (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)))
    (when (and sess (fboundp 'generix.session::invalidate-ui-layouts))
      (ignore-errors
        (generix.session::invalidate-ui-layouts sess)
        (generix.session::%mark-all-native-dirty sess)))))

(defun workbench-set-font-size (app element px)
  "Set the pixel font size for ELEMENT (:ui, :code, :notes, :repl, :lisp-shell, or :terminal) live."
  (let ((result
          (ecase element
            (:ui
             (let ((clamped (max 9 (min 22 (round px)))))
               (setf (setting-value :ui-font-size :by :workbench) clamped)
               (generix.canvas:set-ui-font-size clamped)
               clamped))
            (:code
             (let ((clamped (ed:editor-set-font-size (workbench-code app) px)))
               (setf (setting-value :editor-font-size :by :workbench) clamped)
               (refresh-zoom-label (workbench-code app))
               clamped))
            (:notes
             (let ((nv (widget app :note-view)))
               (if nv
                   (prog1 (ed:editor-set-font-size nv px)
                     (refresh-zoom-label nv))
                   (max 9 (min 28 (round px))))))
            (:repl
             (let ((clamped (generix.shell:shell-set-font-size px)))
               (when (shell-model app)
                 (ui-invalidate (generix.shell::shell-rows (shell-model app)) :layout t))
               clamped))
            ((:lisp-shell :terminal)
             (set-terminal-host-font-size app :lisp-shell px))
            (:side2
             (let ((clamped (if (eq px :auto) :auto (max 9 (min 28 (round px))))))
               (%side2-ui-call "SET-SIDE2-TERMINAL-FONT-SIZE" clamped)
               (if (integerp clamped) clamped 13))))))
    (%invalidate-workbench-layout app)
    (%refresh-settings-ui app)
    result))

(defun workbench-apply-font-scale (app px-or-delta &key relative-p)
  "Apply a uniform pixel size (or +/- relative step when RELATIVE-P) across all Workbench font elements."
  (dolist (el '(:ui :code :notes :repl :lisp-shell :side2))
    (let ((target (if relative-p
                      (+ (%current-element-font-size app el) px-or-delta)
                      px-or-delta)))
      (workbench-set-font-size app el target)))
  (status app (format nil "All Workbench fonts ~:[set to ~Dpx~;adjusted ~@Dpx~]"
                      relative-p px-or-delta))
  t)

(defun workbench-reset-settings (app)
  "Restore all Super-Workbench fonts and element preferences to crisp defaults."
  (workbench-apply-font-scale app 13)
  (%side2-ui-call "SET-SIDE2-TERMINAL-FONT-SIZE" :auto)
  (setf (setting-value :ui-font-mode :by :workbench) :sans
        (setting-value :editor-line-wrap :by :workbench) t
        (rail-mode app) :full
        (drawer-open-p app) t
        (notes-sidebar-open-p app) t
        (run-target app) :sandbox
        *notes-prose-max-width* nil
        *workbench-sparks-enabled-p* t
        *notes-idle-sync-ms* 10000
        *notes-max-sync-ms* 600000
        *logs-tail-interval-ms* 1000
        *logs-max-rows* 400
        term:*glish-executable-override* nil
        *logd-socket-path* nil)
  (%safe-set-setting-value :terminal-typing-juice :subtle)
  (%safe-set-setting-value :workbench-show-repl-in-rail nil)
  (sync-repl-rail-visibility app)
  (update-header app)
  (%invalidate-workbench-layout app)
  (%refresh-settings-ui app)
  (status app "Restored default Workbench settings (13px)")
  t)

;;; ---------------------------------------------------------------------------
;;; Custom Motif Section Card & Live Font Preview Widget
;;; ---------------------------------------------------------------------------

(defclass settings-section-card (ui-vstack)
  ((title  :initarg :title  :initform "" :reader card-title)
   (accent :initarg :accent :initform #xBB9AF7FF :reader card-accent))
  (:default-initargs :padding 8 :gap 4))

(defmethod ui-render ((card settings-section-card) canvas theme root)
  (let ((x (ui-draw-x card root)) (y (ui-draw-y card root))
        (w (ui-w card)) (h (ui-h card)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h (theme-chrome-base theme))
          (canvas-stroke-rect canvas x y w h 1 (theme-hairline theme))
          (when (> h 3)
            (canvas-fill-rect canvas x y w 3 (theme-signal-accent theme))))
        (let ((r (theme-chrome-ramp theme)))
          (generix.jewel:jewel-bevel canvas x y w h
                                     (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                     :bevel 2 :accent-top-rgba (card-accent card)))))
  (call-next-method))

(defclass font-preview-card (ui-node)
  ((app :initarg :app :reader preview-app))
  (:default-initargs :min-w 260 :min-h 84))

(defmethod ui-measure ((node font-preview-card) w h)
  (declare (ignore w h))
  (let* ((app (preview-app node))
         (ui-h (+ 6 generix.canvas:*ui-font-size*))
         (ed-h (+ 6 (%current-element-font-size app :code)))
         (nt-h (+ 6 (%current-element-font-size app :notes))))
    (values 320 (max 76 (+ 20 ui-h ed-h nt-h)))))

(defmethod ui-render ((node font-preview-card) canvas theme root)
  (let* ((app (preview-app node))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node))
         (ui-px generix.canvas:*ui-font-size*)
         (ed-px (%current-element-font-size app :code))
         (nt-px (%current-element-font-size app :notes))
         (rp-px (%current-element-font-size app :repl))
         (ls-px (%current-element-font-size app :lisp-shell)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h (theme-well-base theme))
          (canvas-stroke-rect canvas x y w h 1 (theme-hairline theme)))
        (let ((r (theme-chrome-ramp theme)))
          (canvas-fill-bevel-rect canvas x y w h (theme-well-base theme)
                                  (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 2 :sunken-p t)))
    (with-widget-clip (canvas (+ x 6) (+ y 4) (max 0 (- w 12)) (max 0 (- h 8)))
      (let* ((cy (+ y 8))
             (ui-line (format nil "UI Chrome (~Dpx, ~A) · Buttons, Rail, Headers & Tables"
                              ui-px (if generix.canvas:*ui-font-use-mono-p* "Mono" "Sans")))
             (ed-line (format nil "(defun lilac-workbench () :crisp)  ; Code ~Dpx" ed-px))
             (nt-line (format nil "# Notes ~Dpx  |  REPL ~Dpx  |  glish ~Dpx"
                              nt-px rp-px ls-px)))
        (canvas-draw-text canvas ui-line (+ x 8) cy (theme-well-fg theme) :font :ui-bold)
        (incf cy (+ 8 ui-px))
        (canvas-draw-text canvas ed-line (+ x 8) cy (theme-syn-def theme)
                          :font (if (= ed-px 13) :mono (cons :mono ed-px)))
        (incf cy (+ 8 ed-px))
        (canvas-draw-text canvas nt-line (+ x 8) cy (theme-syn-str theme)
                          :font (if (= nt-px 13) :mono (cons :mono nt-px)))))))

;;; ---------------------------------------------------------------------------
;;; Refresh & Category Filtering (0 B when idle; called only on user action)
;;; ---------------------------------------------------------------------------

(defun %refresh-settings-ui (app)
  (let ((st (%get-settings-state app)))
    (when st
      (let ((ui-px (%current-element-font-size app :ui))
            (ed-px (%current-element-font-size app :code))
            (nt-px (%current-element-font-size app :notes))
            (rp-px (%current-element-font-size app :repl))
            (ls-px (%current-element-font-size app :lisp-shell)))
        (setf (ui-label-text (settings-state-ui-size-lbl st)) (format nil "~Dpx" ui-px)
              (ui-label-text (settings-state-code-size-lbl st)) (format nil "~Dpx" ed-px)
              (ui-label-text (settings-state-notes-size-lbl st)) (format nil "~Dpx" nt-px)
              (ui-label-text (settings-state-repl-size-lbl st)) (format nil "~Dpx" rp-px)
              (ui-label-text (settings-state-lisp-shell-size-lbl st)) (format nil "~Dpx" ls-px)
              (ui-label-text (settings-state-prose-lbl st))
              (if *notes-prose-max-width* (format nil "~Dpx" *notes-prose-max-width*) "Full")
              (ui-label-text (settings-state-idle-sync-lbl st))
              (format nil "~Ds" (max 1 (round *notes-idle-sync-ms* 1000)))
              (ui-label-text (settings-state-max-sync-lbl st))
              (format nil "~Dm" (max 1 (round *notes-max-sync-ms* 60000)))
              (ui-label-text (settings-state-log-tail-lbl st))
              (format nil "~Dms" *logs-tail-interval-ms*)
              (ui-label-text (settings-state-log-rows-lbl st))
              (format nil "~D rows" *logs-max-rows*))
        (when (settings-state-side2-size-lbl st)
          (let ((s2 (%side2-ui-call "SIDE2-TERMINAL-FONT-SIZE")))
            (setf (ui-label-text (settings-state-side2-size-lbl st))
                  (if (integerp s2) (format nil "~Dpx" s2) "AUTO"))))
        (when (settings-state-mcp-status-lbl st)
          (let ((running (and (fboundp 'workbench-mcp-running-p) (workbench-mcp-running-p)))
                (lbl (settings-state-mcp-status-lbl st)))
            (setf (ui-badge-color-role lbl) (if running :ok :muted)
                  (ui-label-text lbl) (if running "RUNNING" "STOPPED"))))
        (when (settings-state-summary-badge st)
          (setf (ui-label-text (settings-state-summary-badge st))
                (format nil "UI ~D · Ed ~D · Note ~D · REPL ~D · glish ~D"
                        ui-px ed-px nt-px rp-px ls-px)))
        (when (settings-state-notes-dir-input st)
          (let ((nd (namestring *notes-dir*)))
            (unless (equal nd (ui-value (settings-state-notes-dir-input st)))
              (setf (ui-value (settings-state-notes-dir-input st)) nd))))
        (when (settings-state-glish-path-input st)
          (let ((gp (or term:*glish-executable-override* (term:find-glish-executable) "")))
            (unless (equal gp (ui-value (settings-state-glish-path-input st)))
              (setf (ui-value (settings-state-glish-path-input st)) gp))))
        (when (settings-state-logd-socket-input st)
          (let ((sp (effective-logd-socket-path)))
            (unless (equal sp (ui-value (settings-state-logd-socket-input st)))
              (setf (ui-value (settings-state-logd-socket-input st)) sp))))
        (when (settings-state-backdrop-shader-btn st)
          (let ((lbl (%backdrop-shader-display-label)))
            (unless (equal lbl (ui-label-text (settings-state-backdrop-shader-btn st)))
              (setf (ui-label-text (settings-state-backdrop-shader-btn st)) lbl))))
        (let ((cat (settings-state-category st)))
          (dolist (pair (settings-state-sections st))
            (setf (ui-visible-p (cdr pair))
                  (or (eq cat :all) (eq cat (car pair))))))
        (when (settings-state-preview st)
          (ui-invalidate (settings-state-preview st) :layout t))
        (ui-invalidate (ui-app-root app) :layout t)))))

(defun %set-settings-category (app cat)
  (let ((st (%get-settings-state app)))
    (when st
      (setf (settings-state-category st) cat)
      (when (settings-state-scroll st)
        (setf (ui-scroll-y (settings-state-scroll st)) 0))
      (%refresh-settings-ui app)
      (generix.jewel:jewel-sound :click))))

;;; ---------------------------------------------------------------------------
;;; Row & Section Builders
;;; ---------------------------------------------------------------------------

(defun %setting-row (title &rest controls)
  (make-instance 'ui-hstack :padding 0 :gap 6 :children
    (cons (make-instance 'ui-label :text title :min-w 176) controls)))

(defun %section-heading (title subtitle)
  (make-instance 'ui-hstack :padding 0 :gap 8 :children
    (list (make-instance 'ui-label :text title :font :ui-bold)
          (make-instance 'ui-label :text subtitle :font :ui-small :color-role :muted :weight 1))))

(defun %font-stepper-row (app element title id-prefix min-px max-px)
  (let* ((val-lbl (control app 'ui-badge (intern (format nil "~A-VAL" id-prefix) :keyword)
                           :text (format nil "~Dpx" (%current-element-font-size app element))
                           :min-w 54 :font :ui))
         (dec-btn (control app 'ui-button (intern (format nil "~A-DEC" id-prefix) :keyword)
                           :label "-" :min-w 28
                           :hint (format nil "Decrease ~A font size (min ~Dpx)" title min-px)
                           :on-click (lambda ()
                                       (workbench-set-font-size app element
                                                                (1- (%current-element-font-size app element)))
                                       (generix.jewel:jewel-sound :click))))
         (inc-btn (control app 'ui-button (intern (format nil "~A-INC" id-prefix) :keyword)
                           :label "+" :min-w 28
                           :hint (format nil "Increase ~A font size (max ~Dpx)" title max-px)
                           :on-click (lambda ()
                                       (workbench-set-font-size app element
                                                                (1+ (%current-element-font-size app element)))
                                       (generix.jewel:jewel-sound :click))))
         (rst-btn (control app 'ui-button (intern (format nil "~A-RST" id-prefix) :keyword)
                           :label "13px" :min-w 44
                           :hint (format nil "Reset ~A font size to 13px" title)
                           :on-click (lambda ()
                                       (workbench-set-font-size app element 13)
                                       (generix.jewel:jewel-sound :click)))))
    (values (%setting-row title dec-btn val-lbl inc-btn rst-btn
                          (make-instance 'ui-label :text (format nil "(~D-~Dpx)" min-px max-px)
                                         :font :ui-small :color-role :muted))
            val-lbl)))

(defun %safe-setting-value (name &optional default)
  "Read setting NAME when registered, otherwise return DEFAULT (0 B allocation)."
  (if (find-setting name)
      (setting-value name)
      default))

(defun %safe-set-setting-value (name value)
  "Update setting NAME from :WORKBENCH when registered."
  (when (find-setting name)
    (setf (setting-value name :by :workbench) value)))

(defun %mark-front-panel-dirty ()
  (let ((sess (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)))
    (when (and sess (fboundp 'generix.session:session-front-panel))
      (let ((fp (generix.session:session-front-panel sess)))
        (when fp
          (setf (generix.front-panel:front-panel-dirty-p fp) t))))))

(defun %attach-node-tooltip (node text)
  "Attach TOOLTIP text to NODE when GENERIX.UI provides the UI-NODE-TOOLTIP accessor."
  (when (and node text)
    (let* ((pkg (find-package :generix.ui))
           (sym (and pkg (find-symbol "UI-NODE-TOOLTIP" pkg)))
           (setter (and sym (list 'setf sym))))
      (when (and setter (fboundp setter))
        (funcall (fdefinition setter) text node))))
  node)

(defun %choice-btn (app id label active-fn on-click &optional hint tooltip)
  (let ((btn (control app 'ui-button id :label label :hint (or hint label)
                      :active-fn active-fn
                      :on-click (lambda ()
                                  (funcall on-click)
                                  (%invalidate-workbench-layout app)
                                  (%refresh-settings-ui app)
                                  (generix.jewel:jewel-sound :click)))))
    (when tooltip
      (%attach-node-tooltip btn tooltip))
    btn))

(defparameter *theme-display-specs*
  '((:motif-crimson   :set-theme-crimson         "Crimson")
    (:motif-indigo    :set-theme-indigo          "Indigo")
    (:motif-obsidian  :set-theme-obsidian        "Obsidian")
    (:motif-broica    :set-theme-broica          "Broica")
    (:motif-parchment :set-theme-parchment       "Parchment")
    (:litho-stone     :set-theme-litho-stone     "Litho Stone")
    (:litho-botanical :set-theme-litho-botanical "Litho Botanical")
    (:litho-charcoal  :set-theme-litho-charcoal  "Litho Charcoal")
    (:genera-beos     :set-theme-genera          "Genera BeOS")
    (:amiga-wb3       :set-theme-amiga           "Amiga WB3"))
  "Stable widget IDs and readable display labels for bundled Generix themes.")

(defun %theme-setting-choices ()
  "Return registered themes accepted by :ACTIVE-THEME, in declared order when available."
  (let ((desc (find-setting :active-theme)))
    (when desc
      (let ((type (setting-value-type desc)))
        (if (and (consp type) (eq (car type) 'member))
            (remove-if-not #'generix.theme:find-theme (cdr type))
            (loop for theme in (generix.theme:list-themes)
                  for key = (generix.theme:theme-name theme)
                  when (typep key type) collect key))))))

(defun %theme-button-spec (theme-key)
  "Return (VALUES WIDGET-ID READABLE-LABEL) for THEME-KEY."
  (let ((entry (assoc theme-key *theme-display-specs* :test #'eq)))
    (if entry
        (values (second entry) (third entry))
        (values (intern (format nil "SET-THEME-~A" (symbol-name theme-key)) :keyword)
                (substitute #\Space #\- (string-capitalize (symbol-name theme-key)))))))

(defun %theme-litho-key-p (theme-key)
  (let ((th (generix.theme:find-theme theme-key)))
    (or (and th (litho-theme-p th))
        (uiop:string-prefix-p "LITHO-" (symbol-name theme-key)))))

(defun %theme-motif-key-p (theme-key)
  (uiop:string-prefix-p "MOTIF-" (symbol-name theme-key)))

(defun %make-theme-choice-button (app theme-key)
  (multiple-value-bind (id label) (%theme-button-spec theme-key)
    (let* ((key theme-key)
           (th (generix.theme:find-theme key))
           (doc (and th (generix.theme:theme-documentation th)))
           (hint (if (and (stringp doc) (plusp (length doc))) doc label)))
      (%choice-btn app id label
                   (lambda () (eq (setting-value :active-theme) key))
                   ;; A retained button can outlive the declaration that allowed it.
                   (lambda ()
                     (if (member key (%theme-setting-choices))
                         (generix.theme:switch-theme key)
                         (status app (format nil "Theme ~A is no longer available." label))))
                   hint))))

(defun %backdrop-shader-display-label ()
  "Return a concise label for the currently active :BACKDROP-SHADER setting."
  (let* ((key (%safe-setting-value :backdrop-shader nil))
         (sh (and key (gx.shader:find-shader key))))
    (cond
      (sh (gx.shader:shader-title sh))
      (key (substitute #\Space #\- (string-capitalize (symbol-name key))))
      (t "Classic (Off)"))))

(defun %build-theme-choice-rows (app)
  "Group selectable themes by family, preserving order within each row."
  (let ((motif nil) (litho nil) (other nil))
    (dolist (key (%theme-setting-choices))
      (cond ((%theme-motif-key-p key) (push key motif))
            ((%theme-litho-key-p key) (push key litho))
            (t (push key other))))
    (remove nil
            (list (when motif
                    (apply #'%setting-row "Motif Themes"
                           (mapcar (lambda (k) (%make-theme-choice-button app k)) (nreverse motif))))
                  (when litho
                    (apply #'%setting-row "Chroma Lithograph"
                           (mapcar (lambda (k) (%make-theme-choice-button app k)) (nreverse litho))))
                  (when other
                    (apply #'%setting-row "Classic & Custom"
                           (mapcar (lambda (k) (%make-theme-choice-button app k)) (nreverse other))))))))

(defun %save-all-settings (app)
  (save-workbench-state app)
  (let ((pkg (find-package :generix.settings)))
    (when pkg
      (let ((fn (find-symbol "AUTO-SAVE-USER-CONFIG" pkg)))
        (when (and fn (fboundp fn))
          (ignore-errors (funcall fn))))))
  (generix.jewel:jewel-sound :click)
  (status app "Saved Workbench settings"))

(defun build-settings-workspace (app)
  (let ((st (make-settings-state :app app)))
    (setf (gethash app *settings-states*) st)
    (multiple-value-bind (ui-row ui-lbl) (%font-stepper-row app :ui "UI & Chrome" "SET-FONT-UI" 9 22)
      (multiple-value-bind (ed-row ed-lbl) (%font-stepper-row app :code "Code Editor" "SET-FONT-CODE" 9 28)
        (multiple-value-bind (nt-row nt-lbl) (%font-stepper-row app :notes "Notes Editor" "SET-FONT-NOTES" 9 28)
          (multiple-value-bind (rp-row rp-lbl) (%font-stepper-row app :repl "REPL Transcript" "SET-FONT-REPL" 9 28)
            (multiple-value-bind (ls-row ls-lbl) (%font-stepper-row app :lisp-shell "glish" "SET-FONT-GLISH" 9 28)
              (multiple-value-bind (s2-row s2-lbl) (%font-stepper-row app :side2 "Side2 Terminal" "SET-FONT-SIDE2" 9 28)
                (let* ((preview (control app 'font-preview-card :settings-font-preview :app app))
                       ;; 1. Typography & Font Sizes section
                       (fonts-card
                         (make-instance 'settings-section-card :id :settings-sec-fonts
                           :title "Typography & Font Sizes" :accent #xBB9AF7FF
                           :children
                           (list (%section-heading "TYPOGRAPHY & FONT SIZES"
                                                   "Live pixel sizing across every Workbench pane & UI chrome")
                                 preview
                                 (%setting-row "Quick Scale Presets"
                                   (button "Compact 11" (lambda () (workbench-apply-font-scale app 11))
                                           :id :set-scale-11 :hint "Set all Workbench fonts to 11px")
                                   (button "Standard 13" (lambda () (workbench-apply-font-scale app 13))
                                           :id :set-scale-13 :hint "Set all Workbench fonts to 13px")
                                   (button "Comfort 15" (lambda () (workbench-apply-font-scale app 15))
                                           :id :set-scale-15 :hint "Set all Workbench fonts to 15px")
                                   (button "Large 18" (lambda () (workbench-apply-font-scale app 18))
                                           :id :set-scale-18 :hint "Set all Workbench fonts to 18px (great for HiDPI)"))
                                 (%setting-row "Master Font Scale"
                                   (button "A-  Smaller" (lambda () (workbench-apply-font-scale app -1 :relative-p t))
                                           :id :set-scale-dec :hint "Decrease all Workbench fonts by 1px")
                                   (button "Reset 13px" (lambda () (workbench-apply-font-scale app 13))
                                           :id :set-scale-reset :hint "Reset all Workbench fonts to 13px")
                                   (button "A+  Larger" (lambda () (workbench-apply-font-scale app 1 :relative-p t))
                                           :id :set-scale-inc :hint "Increase all Workbench fonts by 1px"))
                                 ui-row ed-row nt-row rp-row ls-row s2-row
                                 (%setting-row "UI Font Family"
                                   (%choice-btn app :set-uifont-sans "Sans UI"
                                                (lambda () (eq (setting-value :ui-font-mode) :sans))
                                                (lambda () (setf (setting-value :ui-font-mode :by :workbench) :sans))
                                                "Proportional Sans UI + Monospace code")
                                   (%choice-btn app :set-uifont-mono "Mono UI"
                                                (lambda () (eq (setting-value :ui-font-mode) :mono))
                                                (lambda () (setf (setting-value :ui-font-mode :by :workbench) :mono))
                                                "Uniform monospace everywhere")))))
                       ;; 2. Layout & Chrome section
                       (prose-lbl (control app 'ui-badge :set-prose-val :text "760px" :min-w 58 :font :ui))
                       (layout-card
                         (make-instance 'settings-section-card :id :settings-sec-layout
                           :title "Layout & Chrome" :accent #x7AA2F7FF
                           :children
                           (list (%section-heading "LAYOUT & CHROME"
                                                   "Mode rail, context drawer, Notes sidebar & prose column")
                                 (%setting-row "Mode Rail"
                                   (%choice-btn app :set-rail-full "Full (112px)"
                                                (lambda () (eq (rail-mode app) :full))
                                                (lambda () (setf (rail-mode app) :full)))
                                   (%choice-btn app :set-rail-slim "Slim (40px)"
                                                (lambda () (eq (rail-mode app) :slim))
                                                (lambda () (setf (rail-mode app) :slim)))
                                   (%choice-btn app :set-rail-hidden "Hidden"
                                                (lambda () (eq (rail-mode app) :hidden))
                                                (lambda () (setf (rail-mode app) :hidden))))
                                 (%setting-row "Show REPL in rail"
                                   (%choice-btn app :set-repl-rail-hide "Hidden"
                                                (lambda () (not (workbench-show-repl-in-rail-p)))
                                                (lambda ()
                                                  (%safe-set-setting-value :workbench-show-repl-in-rail nil)
                                                  (sync-repl-rail-visibility app))
                                                "Hide legacy :repl from the mode rail (still reachable via open-workbench-shell and Ctrl+2)")
                                   (%choice-btn app :set-repl-rail-show "Show"
                                                (lambda () (workbench-show-repl-in-rail-p))
                                                (lambda ()
                                                  (%safe-set-setting-value :workbench-show-repl-in-rail t)
                                                  (sync-repl-rail-visibility app))
                                                "Always show the legacy :repl mode button in the Workbench mode rail"))
                                 (%setting-row "Context Drawer"
                                   (%choice-btn app :set-drawer-open "Open"
                                                (lambda () (drawer-open-p app))
                                                (lambda () (setf (drawer-open-p app) t)))
                                   (%choice-btn app :set-drawer-closed "Hidden"
                                                (lambda () (not (drawer-open-p app)))
                                                (lambda () (setf (drawer-open-p app) nil))))
                                 (%setting-row "Notes Page Sidebar"
                                   (%choice-btn app :set-notes-sb-open "Open"
                                                (lambda () (notes-sidebar-open-p app))
                                                (lambda () (setf (notes-sidebar-open-p app) t)))
                                   (%choice-btn app :set-notes-sb-closed "Hidden"
                                                (lambda () (not (notes-sidebar-open-p app)))
                                                (lambda () (setf (notes-sidebar-open-p app) nil))))
                                 (%setting-row "Notes Prose Width"
                                   prose-lbl
                                   (%choice-btn app :set-prose-640 "640px"
                                                (lambda () (eql *notes-prose-max-width* 640))
                                                (lambda () (setf *notes-prose-max-width* 640)))
                                   (%choice-btn app :set-prose-760 "760px"
                                                (lambda () (eql *notes-prose-max-width* 760))
                                                (lambda () (setf *notes-prose-max-width* 760)))
                                   (%choice-btn app :set-prose-920 "920px"
                                                (lambda () (eql *notes-prose-max-width* 920))
                                                (lambda () (setf *notes-prose-max-width* 920)))
                                   (%choice-btn app :set-prose-full "Full"
                                                (lambda () (null *notes-prose-max-width*))
                                                (lambda () (setf *notes-prose-max-width* nil))))
                                 (%setting-row "Zen Focus Mode"
                                   (%choice-btn app :set-zen-btn "Toggle Zen (F11)"
                                                (lambda () (zen-mode-p app))
                                                (lambda () (toggle-zen-mode app)))))))
                       ;; 3. Editor & Notes section
                       (notes-dir-in (control app 'ui-text-input :set-notes-dir-input
                                              :value (namestring *notes-dir*) :weight 1))
                       (idle-sync-lbl (control app 'ui-badge :set-idle-sync-val :text "10s" :min-w 54 :font :ui))
                       (max-sync-lbl (control app 'ui-badge :set-max-sync-val :text "10m" :min-w 54 :font :ui))
                       (editor-card
                         (make-instance 'settings-section-card :id :settings-sec-editor
                           :title "Editor & Notes" :accent #xE5B567FF
                           :children
                           (list (%section-heading "EDITOR & NOTES"
                                                   "Editing ergonomics, evaluation target & Switchyard sync")
                                 (%setting-row "Soft Line Wrap"
                                   (%choice-btn app :set-wrap-on "ON"
                                                (lambda () (ed:editor-line-wrap-p))
                                                (lambda () (setf (setting-value :editor-line-wrap :by :workbench) t)))
                                   (%choice-btn app :set-wrap-off "OFF"
                                                (lambda () (not (ed:editor-line-wrap-p)))
                                                (lambda () (setf (setting-value :editor-line-wrap :by :workbench) nil))))
                                 (%setting-row "Default Eval Target"
                                   (%choice-btn app :set-target-sandbox "SANDBOX"
                                                (lambda () (eq (run-target app) :sandbox))
                                                (lambda () (setf (run-target app) :sandbox) (update-header app)))
                                   (%choice-btn app :set-target-live "LIVE IMAGE"
                                                (lambda () (eq (run-target app) :live))
                                                (lambda () (setf (run-target app) :live) (update-header app))))
                                 (%setting-row "Save Flash & Sparks"
                                   (%choice-btn app :set-sparks-on "ON"
                                                (lambda () (not (null *workbench-sparks-enabled-p*)))
                                                (lambda () (setf *workbench-sparks-enabled-p* t)))
                                   (%choice-btn app :set-sparks-off "OFF"
                                                (lambda () (null *workbench-sparks-enabled-p*))
                                                (lambda () (setf *workbench-sparks-enabled-p* nil))))
                                 (%setting-row "Notes Directory"
                                   notes-dir-in
                                   (button "APPLY"
                                           (lambda ()
                                             (let ((txt (string-trim '(#\Space #\Tab) (ui-value notes-dir-in))))
                                               (when (plusp (length txt))
                                                 (setf *notes-dir* (uiop:ensure-directory-pathname txt))
                                                 (status app (format nil "Notes dir: ~A" *notes-dir*)))))
                                           :id :set-notes-dir-apply))
                                 (%setting-row "Notes Idle Sync Delay"
                                   (button "-" (lambda ()
                                                 (setf *notes-idle-sync-ms* (max 2000 (- *notes-idle-sync-ms* 5000)))
                                                 (%refresh-settings-ui app))
                                           :id :set-idle-sync-dec :min-w 28)
                                   idle-sync-lbl
                                   (button "+" (lambda ()
                                                 (setf *notes-idle-sync-ms* (min 60000 (+ *notes-idle-sync-ms* 5000)))
                                                 (%refresh-settings-ui app))
                                           :id :set-idle-sync-inc :min-w 28))
                                 (%setting-row "Notes Max Sync Ceiling"
                                   (button "-" (lambda ()
                                                 (setf *notes-max-sync-ms* (max 60000 (- *notes-max-sync-ms* 60000)))
                                                 (%refresh-settings-ui app))
                                           :id :set-max-sync-dec :min-w 28)
                                   max-sync-lbl
                                   (button "+" (lambda ()
                                                 (setf *notes-max-sync-ms* (min 1800000 (+ *notes-max-sync-ms* 60000)))
                                                 (%refresh-settings-ui app))
                                           :id :set-max-sync-inc :min-w 28)))))
                       ;; 4. Shells, Terminal & Logs section
                       (glish-in (control app 'ui-text-input :set-glish-input
                                          :value (or term:*glish-executable-override* (term:find-glish-executable) "")
                                          :weight 1))
                       (logd-in (control app 'ui-text-input :set-logd-input
                                         :value (effective-logd-socket-path) :weight 1))
                       (log-tail-lbl (control app 'ui-badge :set-log-tail-val :text "1000ms" :min-w 68 :font :ui))
                       (log-rows-lbl (control app 'ui-badge :set-log-rows-val :text "400 rows" :min-w 76 :font :ui))
                       (mcp-lbl (control app 'ui-badge :set-mcp-status :text "STOPPED" :min-w 76 :font :ui))
                       (shells-card
                         (make-instance 'settings-section-card :id :settings-sec-shells
                           :title "glish & Logs" :accent #x52D17AFF
                           :children
                           (list (%section-heading "GLISH & LOGS"
                                                   "glish binary & lilac-logd structured log viewer")
                                 (%setting-row "glish Executable"
                                   glish-in
                                   (button "APPLY"
                                           (lambda ()
                                             (let ((txt (string-trim '(#\Space #\Tab) (ui-value glish-in))))
                                               (setf term:*glish-executable-override*
                                                     (if (plusp (length txt)) txt nil))
                                               (%refresh-settings-ui app)
                                               (status app (format nil "glish: ~A"
                                                                   (or term:*glish-executable-override* "auto")))))
                                           :id :set-glish-apply)
                                   (button "AUTO"
                                           (lambda ()
                                             (setf term:*glish-executable-override* nil)
                                             (%refresh-settings-ui app)
                                             (status app "glish reset to auto-detect"))
                                           :id :set-glish-auto))
                                 (%setting-row "Typing Juice"
                                   (%choice-btn app :set-term-juice-off "Off"
                                                (lambda () (eq :off (%safe-setting-value :terminal-typing-juice :subtle)))
                                                (lambda () (%safe-set-setting-value :terminal-typing-juice :off))
                                                "Disable keypress particles and status pulses in glish/terminal views")
                                   (%choice-btn app :set-term-juice-subtle "Subtle"
                                                (lambda () (eq :subtle (%safe-setting-value :terminal-typing-juice :subtle)))
                                                (lambda () (%safe-set-setting-value :terminal-typing-juice :subtle))
                                                "Crisp, subtle keypress sparks, Tab shimmer, and exit micro-pulse (0 B idle)")
                                   (%choice-btn app :set-term-juice-arcade "Arcade"
                                                (lambda () (eq :arcade (%safe-setting-value :terminal-typing-juice :subtle)))
                                                (lambda () (%safe-set-setting-value :terminal-typing-juice :arcade))
                                                "Richer particle bursts, caret comet echo, and command shockwaves (0 B idle)"))
                                 (%setting-row "lilac-logd Socket"
                                   logd-in
                                   (button "APPLY"
                                           (lambda ()
                                             (let ((txt (string-trim '(#\Space #\Tab) (ui-value logd-in))))
                                               (setf *logd-socket-path* (if (plusp (length txt)) txt nil))
                                               (%refresh-settings-ui app)
                                               (status app (format nil "logd socket: ~A" (effective-logd-socket-path)))))
                                           :id :set-logd-apply)
                                   (button "DEFAULT"
                                           (lambda ()
                                             (setf *logd-socket-path* nil)
                                             (%refresh-settings-ui app)
                                             (status app "logd socket reset to default"))
                                           :id :set-logd-default))
                                 (%setting-row "Log Tail Poll Rate"
                                   (button "-" (lambda ()
                                                 (setf *logs-tail-interval-ms* (max 250 (- *logs-tail-interval-ms* 250)))
                                                 (%refresh-settings-ui app))
                                           :id :set-log-tail-dec :min-w 28)
                                   log-tail-lbl
                                   (button "+" (lambda ()
                                                 (setf *logs-tail-interval-ms* (min 5000 (+ *logs-tail-interval-ms* 250)))
                                                 (%refresh-settings-ui app))
                                           :id :set-log-tail-inc :min-w 28))
                                 (%setting-row "Max Retained Log Rows"
                                   (button "-" (lambda ()
                                                 (setf *logs-max-rows* (max 100 (- *logs-max-rows* 100)))
                                                 (%refresh-settings-ui app))
                                           :id :set-log-rows-dec :min-w 28)
                                   log-rows-lbl
                                   (button "+" (lambda ()
                                                 (setf *logs-max-rows* (min 2000 (+ *logs-max-rows* 100)))
                                                 (%refresh-settings-ui app))
                                           :id :set-log-rows-inc :min-w 28))
                                 (%setting-row "Generix MCP Server"
                                   mcp-lbl
                                   (button "START"
                                           (lambda ()
                                             (when (fboundp 'start-workbench-mcp-server)
                                               (let ((message
                                                       (handler-case
                                                           (progn
                                                             (funcall 'start-workbench-mcp-server :app app)
                                                             (format nil "Generix MCP: ~A"
                                                                     (funcall 'workbench-mcp-socket-path)))
                                                         (error (e) (format nil "MCP start failed: ~A" e)))))
                                                 (%refresh-settings-ui app)
                                                 (status app message))))
                                           :id :set-mcp-start)
                                   (button "STOP"
                                           (lambda ()
                                             (when (fboundp 'stop-workbench-mcp-server)
                                               (ignore-errors (funcall 'stop-workbench-mcp-server))
                                               (%refresh-settings-ui app)
                                               (status app "Generix MCP stopped")))
                                           :id :set-mcp-stop)))))
                       ;; 5. Theme, Motion & Sound section
                       (backdrop-shader-btn
                         (control app 'ui-button :set-backdrop-shader-cycle
                                  :label (%backdrop-shader-display-label)
                                  :min-w 156
                                  :hint "Cycle CL -> GLSL procedural desktop backdrop shaders (or Classic canvas)"
                                  :on-click (lambda ()
                                              (invoke-command 'generix.session:cycle-backdrop-shader nil)
                                              (%refresh-settings-ui app)
                                              (generix.jewel:jewel-sound :click))))
                       (theme-card
                         (make-instance 'settings-section-card :id :settings-sec-theme
                           :title "Theme, Motion & Sound" :accent #xD94E5EFF
                           :children
                           (append
                            (list (%section-heading "THEME, MOTION & SOUND"
                                                    "Live desktop themes, Chroma Lithograph, chrome finish, springs & audio"))
                            (%build-theme-choice-rows app)
                            (list
                             (%setting-row "Shader Backdrop"
                               backdrop-shader-btn
                               (button "PLAYGROUND"
                                       (lambda () (open-shader-playground app))
                                       :id :set-backdrop-shader-open
                                       :hint "Open the live CL -> GLSL Shader Playground (Ctrl+8)"))
                             (%setting-row "GPU Shader UI"
                               (%choice-btn app :set-gpu-ui-off "CPU Canvas"
                                            (lambda () (not (%safe-setting-value :gpu-ui nil)))
                                            (lambda () (%safe-set-setting-value :gpu-ui nil))
                                            "Classic CPU RGBA-CANVAS software renderer (default)"
                                            "Render native windows and desktop chrome via the classic CPU RGBA-CANVAS path.")
                               (%choice-btn app :set-gpu-ui-on "GPU Shader (Exp.)"
                                            (lambda () (not (null (%safe-setting-value :gpu-ui nil))))
                                            (lambda () (%safe-set-setting-value :gpu-ui t))
                                            "Experimental 1-draw-call glisp GPU shader UI pipeline (shared Tier 0 GLES context)"
                                            "Render native Generix windows and desktop chrome overlays via the experimental 1-draw-call glisp GPU shader UI pipeline."))
                             (%setting-row "GPU Materials"
                               (%choice-btn app :set-gpu-mat-off "Off"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-materials :rich) :off))
                                            (lambda () (%safe-set-setting-value :gpu-ui-materials :off))
                                            "Disable procedural GPU surface materials for flat parity"
                                            "Disable procedural GPU surface materials (flat GPU shader parity with CPU canvas).")
                               (%choice-btn app :set-gpu-mat-subtle "Subtle"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-materials :rich) :subtle))
                                            (lambda () (%safe-set-setting-value :gpu-ui-materials :subtle))
                                            "Quiet archival cotton-paper grain and gentle brushed metal sheen"
                                            "Restrained procedural GPU surface grain, brushed sheen, and gentle pointer catch-light.")
                               (%choice-btn app :set-gpu-mat-rich "Rich"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-materials :rich) :rich))
                                            (lambda () (%safe-set-setting-value :gpu-ui-materials :rich))
                                            "Tactile paper weave & grazing light (Litho), brushed anodized metal + pointer catch-light (Motif)"
                                            "Clearly tactile procedural GPU surface materials: laid cotton paper + pointer grazing light in Lithograph, brushed anodized metal + specular catch-light in Motif, and smooth ambient drop shadows.")
                               (%choice-btn app :set-gpu-mat-insane "Insane"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-materials :rich) :insane))
                                            (lambda () (%safe-set-setting-value :gpu-ui-materials :insane))
                                            "Demoscene showcase: liquid-metal prismatic Fresnel sheen, foil-stamped paper, and CRT/LCD scanline bloom"
                                            "Full demoscene GPU shader UI showcase: iridescent Fresnel pointer catch-light & CNC brushed titanium in Motif, foil-stamped tactile paper & pearlescent gallery spotlight in Lithograph, and phosphor scanline backlight bloom on monochrome themes."))
                             (%setting-row "Pointer Highlight"
                               (%choice-btn app :set-gpu-ptr-auto "Auto"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-pointer-style :auto) :auto))
                                            (lambda () (%safe-set-setting-value :gpu-ui-pointer-style :auto))
                                            "Match active GPU Materials tier automatically")
                               (%choice-btn app :set-gpu-ptr-off "Off"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-pointer-style :auto) :off))
                                            (lambda () (%safe-set-setting-value :gpu-ui-pointer-style :off))
                                            "Disable pointer catch-light completely while keeping surface materials")
                               (%choice-btn app :set-gpu-ptr-white "White"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-pointer-style :auto) :white))
                                            (lambda () (%safe-set-setting-value :gpu-ui-pointer-style :white))
                                            "Crisp neutral white specular catch-light")
                               (%choice-btn app :set-gpu-ptr-warm "Warm"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-pointer-style :auto) :warm))
                                            (lambda () (%safe-set-setting-value :gpu-ui-pointer-style :warm))
                                            "Warm gallery studio spotlight")
                               (%choice-btn app :set-gpu-ptr-prismatic "Prismatic"
                                            (lambda () (eq (%safe-setting-value :gpu-ui-pointer-style :auto) :prismatic))
                                            (lambda () (%safe-set-setting-value :gpu-ui-pointer-style :prismatic))
                                            "Iridescent Fresnel holographic pointer halo")
                               (button "Ø-"
                                       (lambda ()
                                         (%safe-set-setting-value :gpu-ui-pointer-diameter
                                                                  (max 60 (- (%safe-setting-value :gpu-ui-pointer-diameter 320) 40)))
                                         (%refresh-settings-ui app))
                                       :id :set-gpu-ptr-diam-dec :hint "Decrease pointer highlight diameter by 40 px")
                               (button "Ø+"
                                       (lambda ()
                                         (%safe-set-setting-value :gpu-ui-pointer-diameter
                                                                  (min 720 (+ (%safe-setting-value :gpu-ui-pointer-diameter 320) 40)))
                                         (%refresh-settings-ui app))
                                       :id :set-gpu-ptr-diam-inc :hint "Increase pointer highlight diameter by 40 px")
                               (button "Int-"
                                       (lambda ()
                                         (%safe-set-setting-value :gpu-ui-pointer-intensity
                                                                  (max 0 (- (%safe-setting-value :gpu-ui-pointer-intensity 100) 20)))
                                         (%refresh-settings-ui app))
                                       :id :set-gpu-ptr-int-dec :hint "Decrease pointer highlight intensity by 20%")
                               (button "Int+"
                                       (lambda ()
                                         (%safe-set-setting-value :gpu-ui-pointer-intensity
                                                                  (min 200 (+ (%safe-setting-value :gpu-ui-pointer-intensity 100) 20)))
                                         (%refresh-settings-ui app))
                                       :id :set-gpu-ptr-int-inc :hint "Increase pointer highlight intensity by 20%"))
                             (%setting-row "Display Emulation"
                               (%choice-btn app :set-disp-off "Off"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :off))
                                            (lambda () (generix.display-emulation:apply-display-preset :off :by :workbench))
                                            "Bypass whole-output display post-process (0 FBO overhead)")
                               (%choice-btn app :set-disp-pvm "Sony PVM"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :sony-pvm))
                                            (lambda () (generix.display-emulation:apply-display-preset :sony-pvm :by :workbench))
                                            "CRT Aperture Grille scanlines, halation, and persistence")
                               (%choice-btn app :set-disp-casio "Casio LCD"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :casio-lcd))
                                            (lambda () (generix.display-emulation:apply-display-preset :casio-lcd :by :workbench))
                                            "Reflective olive-sage passive LCD pixel grid & drop shadow")
                               (%choice-btn app :set-disp-amber "Amber"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :amber-plasma))
                                            (lambda () (generix.display-emulation:apply-display-preset :amber-plasma :by :workbench))
                                            "Monochrome amber gas-plasma dot matrix")
                               (%choice-btn app :set-disp-vfd "VFD"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :vfd-cyan))
                                            (lambda () (generix.display-emulation:apply-display-preset :vfd-cyan :by :workbench))
                                            "Vacuum fluorescent cyan dot matrix")
                               (%choice-btn app :set-disp-eink "E-Ink"
                                            (lambda () (eq (%safe-setting-value :display-emulation :off) :eink-carta))
                                            (lambda () (generix.display-emulation:apply-display-preset :eink-carta :by :workbench))
                                            "Matte micro-capsule reflective paper matrix"))
                             (%setting-row "Display Quality"
                               (%choice-btn app :set-disp-qual-light "Light"
                                            (lambda () (eq (%safe-setting-value :display-quality :rich) :light))
                                            (lambda () (%safe-set-setting-value :display-quality :light))
                                            "Single-pass GLES 2.0 (MNT Reform safe)")
                               (%choice-btn app :set-disp-qual-rich "Rich"
                                            (lambda () (eq (%safe-setting-value :display-quality :rich) :rich))
                                            (lambda () (%safe-set-setting-value :display-quality :rich))
                                            "1-pass curvature, convergence & bloom")
                               (%choice-btn app :set-disp-qual-ultra "Ultra"
                                            (lambda () (eq (%safe-setting-value :display-quality :rich) :ultra))
                                            (lambda () (%safe-set-setting-value :display-quality :ultra))
                                            "Multi-pass half-res halation + bounded temporal persistence")
                               (button "DISPLAY LAB..."
                                       (lambda () (generix.protocol:invoke-command 'generix.display-lab:open-display-lab))
                                       :id :set-display-lab-open
                                       :hint "Open the live Display Lab shader tuner (all 10 presets, A/B split, fine sliders)"))
                             (%setting-row "Window Titlebars"
                               (%choice-btn app :set-window-titlebars-show "Show"
                                            (lambda () (not (null (%safe-setting-value :show-window-titlebars t))))
                                            (lambda () (%safe-set-setting-value :show-window-titlebars t))
                                            "Show top window titlebars and decorator buttons on all windows"
                                            "Show window management titlebars and decorator buttons at the top of every window.")
                               (%choice-btn app :set-window-titlebars-hide "Hide"
                                            (lambda () (not (%safe-setting-value :show-window-titlebars t)))
                                            (lambda () (%safe-set-setting-value :show-window-titlebars nil))
                                            "Hide window titlebars globally for a borderless tiled workspace"
                                            "Hide top window titlebars globally across all windows while keeping crisp outer frames (shaded windows retain their strip)."))
                             (%setting-row "Bottom Wholine"
                               (%choice-btn app :set-litho-wholine-off "Off (40px)"
                                            (lambda () (not (%safe-setting-value :litho-show-wholine nil)))
                                            (lambda ()
                                              (%safe-set-setting-value :litho-show-wholine nil)
                                              (%mark-front-panel-dirty))
                                            "Sleek 40px single-row Litho Plinth without the bottom Wholine strip"
                                            "Sleek 40px single-row Litho Plinth without the bottom Genera Wholine strip.")
                               (%choice-btn app :set-litho-wholine-on "On (64px)"
                                            (lambda () (not (null (%safe-setting-value :litho-show-wholine nil))))
                                            (lambda ()
                                              (%safe-set-setting-value :litho-show-wholine t)
                                              (%mark-front-panel-dirty))
                                            "Show the 24px dark-ink Genera Wholine beneath the 40px Litho Plinth"
                                            "Show the 24px dark-ink Genera Wholine strip beneath the 40px Litho Plinth."))
                             (%setting-row "Object Hover Peek"
                               (%choice-btn app :set-hover-peek-xray "X-Ray Only"
                                            (lambda () (eq (%safe-setting-value :hover-peek-mode :xray-only) :xray-only))
                                            (lambda () (%safe-set-setting-value :hover-peek-mode :xray-only))
                                            "Show Hover Peek only while Structural X-Ray (Super+Shift+X) is active"
                                            "Show the presentation Hover Peek inspector card only while X-Ray mode (Super+Shift+X) is active.")
                               (%choice-btn app :set-hover-peek-always "Always"
                                            (lambda () (eq (%safe-setting-value :hover-peek-mode :xray-only) :always))
                                            (lambda () (%safe-set-setting-value :hover-peek-mode :always))
                                            "Show Hover Peek on pointer dwell over any live desktop object"
                                            "Show the presentation Hover Peek card after dwelling over any live desktop object.")
                               (%choice-btn app :set-hover-peek-off "Off"
                                            (lambda () (eq (%safe-setting-value :hover-peek-mode :xray-only) :off))
                                            (lambda () (%safe-set-setting-value :hover-peek-mode :off))
                                            "Disable the floating presentation Hover Peek card"
                                            "Disable the floating presentation Hover Peek card completely."))
                             (%setting-row "Chrome Finish"
                               (%choice-btn app :set-finish-jewel "Jewel"
                                            (lambda () (eq (setting-value :ui-chrome-finish) :jewel-hybrid))
                                            (lambda () (setf (setting-value :ui-chrome-finish :by :workbench) :jewel-hybrid)))
                               (%choice-btn app :set-finish-sgi "SGI"
                                            (lambda () (eq (setting-value :ui-chrome-finish) :sgi-machined))
                                            (lambda () (setf (setting-value :ui-chrome-finish :by :workbench) :sgi-machined)))
                               (%choice-btn app :set-finish-flat "Flat"
                                            (lambda () (eq (setting-value :ui-chrome-finish) :flat-motif))
                                            (lambda () (setf (setting-value :ui-chrome-finish :by :workbench) :flat-motif))))
                             (%setting-row "Motion Profile"
                               (%choice-btn app :set-motion-spring "Spring"
                                            (lambda () (eq (setting-value :ui-motion-profile) :spring))
                                            (lambda () (setf (setting-value :ui-motion-profile :by :workbench) :spring)))
                               (%choice-btn app :set-motion-snappy "Snappy"
                                            (lambda () (eq (setting-value :ui-motion-profile) :snappy))
                                            (lambda () (setf (setting-value :ui-motion-profile :by :workbench) :snappy)))
                               (%choice-btn app :set-motion-smooth "Smooth"
                                            (lambda () (eq (setting-value :ui-motion-profile) :smooth))
                                            (lambda () (setf (setting-value :ui-motion-profile :by :workbench) :smooth)))
                               (%choice-btn app :set-motion-instant "Instant"
                                            (lambda () (eq (setting-value :ui-motion-profile) :instant))
                                            (lambda () (setf (setting-value :ui-motion-profile :by :workbench) :instant))))
                             (%setting-row "Tactile UI Sounds"
                               (%choice-btn app :set-sounds-on "ON"
                                            (lambda () (not (null (setting-value :ui-sounds))))
                                            (lambda () (setf (setting-value :ui-sounds :by :workbench) t)))
                               (%choice-btn app :set-sounds-off "OFF"
                                            (lambda () (null (setting-value :ui-sounds)))
                                            (lambda () (setf (setting-value :ui-sounds :by :workbench) nil))))))))
                       ;; Category filter strip (uses ui-button :active-fn, never ui-tab-view)
                       (cat-bar
                         (make-instance 'ui-hstack :padding 2 :gap 4 :children
                           (list (control app 'ui-button :set-cat-all :label "All"
                                          :hint "Show all Super-Workbench setting sections"
                                          :active-fn (lambda () (eq (settings-state-category st) :all))
                                          :on-click (lambda () (%set-settings-category app :all)))
                                 (control app 'ui-button :set-cat-fonts :label "Fonts"
                                          :hint "Show Typography & Font Sizes section"
                                          :active-fn (lambda () (eq (settings-state-category st) :fonts))
                                          :on-click (lambda () (%set-settings-category app :fonts)))
                                 (control app 'ui-button :set-cat-layout :label "Layout"
                                          :hint "Show Layout & Chrome section"
                                          :active-fn (lambda () (eq (settings-state-category st) :layout))
                                          :on-click (lambda () (%set-settings-category app :layout)))
                                 (control app 'ui-button :set-cat-editor :label "Editor & Notes"
                                          :hint "Show Editor & Notes section"
                                          :active-fn (lambda () (eq (settings-state-category st) :editor))
                                          :on-click (lambda () (%set-settings-category app :editor)))
                                 (control app 'ui-button :set-cat-shells :label "glish & Logs"
                                          :hint "Show glish & Logs section"
                                          :active-fn (lambda () (eq (settings-state-category st) :shells))
                                          :on-click (lambda () (%set-settings-category app :shells)))
                                 (control app 'ui-button :set-cat-theme :label "Theme"
                                          :hint "Show Theme, Motion & Sound section"
                                          :active-fn (lambda () (eq (settings-state-category st) :theme))
                                          :on-click (lambda () (%set-settings-category app :theme))))))
                       (cards-stack
                         (make-instance 'ui-vstack :padding 6 :gap 8
                           :children (list fonts-card layout-card editor-card shells-card theme-card)))
                       (scroll (control app 'ui-scroll-view :settings-scroll :weight 1
                                        :children (list cards-stack))))
                  (setf (settings-state-scroll st) scroll
                        (settings-state-preview st) preview
                        (settings-state-sections st)
                        (list (cons :fonts fonts-card)
                              (cons :layout layout-card)
                              (cons :editor editor-card)
                              (cons :shells shells-card)
                              (cons :theme theme-card))
                        (settings-state-ui-size-lbl st) ui-lbl
                        (settings-state-code-size-lbl st) ed-lbl
                        (settings-state-notes-size-lbl st) nt-lbl
                        (settings-state-repl-size-lbl st) rp-lbl
                        (settings-state-lisp-shell-size-lbl st) ls-lbl
                        (settings-state-side2-size-lbl st) s2-lbl
                        (settings-state-mcp-status-lbl st) mcp-lbl
                        (settings-state-prose-lbl st) prose-lbl
                        (settings-state-idle-sync-lbl st) idle-sync-lbl
                        (settings-state-max-sync-lbl st) max-sync-lbl
                        (settings-state-log-tail-lbl st) log-tail-lbl
                        (settings-state-log-rows-lbl st) log-rows-lbl
                        (settings-state-notes-dir-input st) notes-dir-in
                        (settings-state-glish-path-input st) glish-in
                        (settings-state-logd-socket-input st) logd-in
                        (settings-state-backdrop-shader-btn st) backdrop-shader-btn)
                  (%refresh-settings-ui app)
                  (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1
                    :children (list cat-bar scroll)))))))))))

(defun build-settings-header (app)
  (let* ((summary (control app 'ui-badge :settings-font-summary
                           :text "UI 13 · Ed 13 · Note 13 · REPL 13 · glish 13" :min-w 230 :font :ui))
         (st (%get-settings-state app)))
    (when st (setf (settings-state-summary-badge st) summary))
    (make-instance 'ui-hstack :padding 0 :gap 4
      :children (list (button "SAVE" (lambda () (%save-all-settings app))
                              :id :settings-save :primary t
                              :hint "Save Workbench layout, fonts & desktop settings")
                      (button "RESET DEFAULTS" (lambda () (workbench-reset-settings app))
                              :id :settings-reset
                              :hint "Reset all Workbench fonts & preferences to defaults")
                      summary))))

(defun enter-settings-workspace (app)
  (let ((st (%get-settings-state app)))
    (when (and st (widget app :settings-font-summary))
      (setf (settings-state-summary-badge st) (widget app :settings-font-summary))))
  (%refresh-settings-ui app))

(define-command open-workbench-settings ((target presentation-object)) ()
  "Open the Super-Workbench Settings tab (fonts, layout, editor, notes, shells, logs & theme)."
  (open-mode target :settings))

(let ((*registering-builtins* t))
  (define-workbench-mode :settings
    :label "Settings"
    :order 80
    :key-chord "Ctrl+7"
    :icon :settings
    :description "Ctrl+7 / Ctrl+, · Fonts, layout, editor, notes, glish, logs & theme"
    :body-builder #'build-settings-workspace
    :header-builder #'build-settings-header
    :on-enter #'enter-settings-workspace))
