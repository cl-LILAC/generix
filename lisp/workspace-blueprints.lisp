;;;; Declarative Activity Blueprints — repeatable Lisp recipes for Activities,
;;;; multi-monitor layouts, native Generix apps (with initial files/modes/bounds),
;;;; and opt-in foreign Wayland apps launched via BUILD-DESKTOP-ENV-ARGS.
;;;;
;;;; Runnable from ~/.config/generix/config.lisp, REPL (gx:apply-blueprint),
;;;; or Meta-Run (>apply-blueprint / [BP] provider). CLOS-only; 0 B when idle.

(defpackage #:generix.workspace-blueprints
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows
        #:generix.palette #:generix.session)
  (:export
   #:activity-blueprint
   #:activity-blueprint-descriptor
   #:blueprint-name
   #:blueprint-activity
   #:blueprint-outputs
   #:blueprint-layout
   #:blueprint-apps
   #:blueprint-post-hook
   #:blueprint-documentation
   #:blueprint-source-location
   #:*activity-blueprints*
   #:*blueprint-foreign-launcher-fn*
   #:register-activity-blueprint
   #:define-activity-blueprint
   #:find-activity-blueprint
   #:list-activity-blueprints
   #:remove-activity-blueprint
   #:apply-activity-blueprint
   #:apply-blueprint))

(in-package #:generix.workspace-blueprints)

;;; ---------------------------------------------------------------------------
;;; Presentation Type, CLOS Descriptor & Live Registry
;;; ---------------------------------------------------------------------------

(define-presentation-type activity-blueprint (presentation-object)
  "A declarative Activity Blueprint recipe registered via DEFINE-ACTIVITY-BLUEPRINT.")

(defclass activity-blueprint-descriptor ()
  ((name            :initarg :name            :reader blueprint-name)
   (activity        :initarg :activity        :initform nil :reader blueprint-activity)
   (outputs         :initarg :outputs         :initform nil :reader blueprint-outputs)
   (layout          :initarg :layout          :initform nil :reader blueprint-layout)
   (apps            :initarg :apps            :initform nil :reader blueprint-apps)
   (post-hook       :initarg :post-hook       :initform nil :reader blueprint-post-hook)
   (documentation   :initarg :documentation   :initform ""  :reader blueprint-documentation)
   (source-location :initarg :source-location :initform nil :reader blueprint-source-location))
  (:documentation "CLOS descriptor for a declarative Generix Activity Blueprint."))

(dolist (pair '((blueprint-name . "Return the registered symbol or keyword name of an ACTIVITY-BLUEPRINT-DESCRIPTOR.")
                (blueprint-activity . "Return the target Activity keyword of an ACTIVITY-BLUEPRINT-DESCRIPTOR.")
                (blueprint-outputs . "Return the optional per-output layout/placement spec list of a blueprint.")
                (blueprint-layout . "Return the optional default tiling layout keyword of a blueprint.")
                (blueprint-apps . "Return the list of native and/or foreign app launch specs of a blueprint.")
                (blueprint-post-hook . "Return the optional nullary post-hook function or symbol of a blueprint.")
                (blueprint-documentation . "Return the documentation string of an ACTIVITY-BLUEPRINT-DESCRIPTOR.")
                (blueprint-source-location . "Return the source pathname where a blueprint was defined, or NIL.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defmethod present-object ((bp activity-blueprint-descriptor))
  (values 'activity-blueprint
          (format nil "#<BLUEPRINT ~A (~S)>" (blueprint-name bp) (blueprint-activity bp))))

(defvar *activity-blueprints* (make-hash-table :test #'equal)
  "Live registry of ACTIVITY-BLUEPRINT-DESCRIPTOR objects keyed by uppercased blueprint name.")

(defvar *blueprint-foreign-launcher-fn* nil
  "Optional override (FN EXEC-ARGV ENV-ARGS &KEY OUTPUT-ID ACTIVITY FLOATING) used instead of
SB-EXT:RUN-PROGRAM when launching opt-in foreign Wayland apps from a blueprint (e.g. for testing).")

(defun %blueprint-key (name)
  (string-upcase (string (if (typep name 'activity-blueprint-descriptor)
                             (blueprint-name name)
                             name))))

(defun register-activity-blueprint (name &key activity outputs layout apps post-hook
                                         (documentation "") source-location)
  "Register or replace declarative Activity Blueprint NAME in *ACTIVITY-BLUEPRINTS*.
Returns the registered ACTIVITY-BLUEPRINT-DESCRIPTOR."
  (unless (and name (or (symbolp name) (stringp name)))
    (error "Blueprint NAME must be a non-NIL symbol or string, got ~S" name))
  (let* ((resolved-activity
           (or activity
               (if (keywordp name) name (intern (string-upcase (string name)) :keyword))))
         (desc (make-instance 'activity-blueprint-descriptor
                              :name name
                              :activity resolved-activity
                              :outputs outputs
                              :layout layout
                              :apps apps
                              :post-hook post-hook
                              :documentation (or documentation "")
                              :source-location source-location)))
    (setf (gethash (%blueprint-key name) *activity-blueprints*) desc)
    desc))

(defmacro define-activity-blueprint (name &key activity outputs layout apps post-hook (documentation ""))
  "Define a declarative Activity Blueprint named NAME (unevaluated).
ACTIVITY names the target Activity keyword (created if absent).
OUTPUTS is an optional list of (OUTPUT-REF LAYOUT-MODE) overrides.
LAYOUT is an optional tiling layout mode (:BSP, :TABBED, :FLOATING, :MASTER-STACK, :MONOCLE).
APPS is a list of native app specs (e.g. :EDITOR, (:EDITOR :FILES (\"path\") :FLOATING (x y w h)),
(:SHELL :CWD \"/dir\"), (:WORKBENCH :MODE :NOTES :DRAWER T)) or opt-in foreign Wayland app specs
(e.g. (:FOREIGN \"alacritty\" :ARGS (\"-e\" \"htop\") :OUTPUT 1)).
POST-HOOK is an optional nullary function or live-redefinable symbol run after applying the blueprint."
  `(register-activity-blueprint ',name
                                :activity ,activity
                                :outputs ,outputs
                                :layout ,layout
                                :apps ,apps
                                :post-hook ,post-hook
                                :documentation ,documentation
                                :source-location ',(or *compile-file-truename* *load-truename*)))

(defun find-activity-blueprint (name)
  "Return the ACTIVITY-BLUEPRINT-DESCRIPTOR registered under NAME, or NIL."
  (when name
    (if (typep name 'activity-blueprint-descriptor)
        name
        (gethash (%blueprint-key name) *activity-blueprints*))))

(defun list-activity-blueprints ()
  "Return all registered ACTIVITY-BLUEPRINT-DESCRIPTORs sorted deterministically by name."
  (sort (loop for bp being the hash-values of *activity-blueprints* collect bp)
        #'string-lessp :key (lambda (bp) (string (blueprint-name bp)))))

(defun remove-activity-blueprint (name)
  "Remove the Activity Blueprint registered under NAME. Returns the removed descriptor, or NIL."
  (let ((existing (find-activity-blueprint name)))
    (when existing
      (remhash (%blueprint-key name) *activity-blueprints*)
      existing)))

;;; ---------------------------------------------------------------------------
;;; Output, Native App, and Opt-In Foreign App Execution
;;; ---------------------------------------------------------------------------

(defun %resolve-output-id (eng output-ref)
  "Resolve OUTPUT-REF (output ID, :PRIMARY, :SECONDARY, or 1-based index) to an output ID, or NIL."
  (when (and eng output-ref)
    (let ((outputs (engine-list-outputs eng)))
      (cond
        ((eq output-ref :primary)
         (let ((o (or (engine-panel-output eng) (first outputs))))
           (when o (output-entry-id o))))
        ((eq output-ref :secondary)
         (let ((o (second outputs)))
           (when o (output-entry-id o))))
        ((and (integerp output-ref) (engine-find-output eng output-ref))
         output-ref)
        ((and (integerp output-ref) (<= 1 output-ref (length outputs)))
         (output-entry-id (nth (1- output-ref) outputs)))
        (t nil)))))

(defun %apply-output-specs (eng output-specs)
  (dolist (spec output-specs)
    (when (and (consp spec) (>= (length spec) 2))
      (let ((oid (%resolve-output-id eng (first spec)))
            (layout (second spec)))
        (when (and oid layout)
          (engine-set-output-layout-mode eng oid layout))))))

(defun %apply-native-app-options (win eng activity options)
  "Apply Activity, output, floating geometry, and app-specific initial state (files/cwd/mode/drawer)."
  (when (and win (native-window-live-p win))
    (let* ((entry (window-entry win))
           (sid (surface-entry-id entry))
           (app (native-window-app win))
           (output-ref (getf options :output))
           (floating (getf options :floating))
           (x (getf options :x))
           (y (getf options :y))
           (width (getf options :width))
           (height (getf options :height))
           (files (or (getf options :files)
                      (let ((p (getf options :path))) (when p (list p)))))
           (cwd (getf options :cwd))
           (mode (getf options :mode))
           (drawer (getf options :drawer)))
      (when (and activity (not (eq (surface-entry-activity entry) activity)))
        (engine-move-surface-to-activity eng sid activity))
      (when output-ref
        (let ((oid (%resolve-output-id eng output-ref)))
          (when oid
            (engine-move-to-output eng entry (engine-find-output eng oid)))))
      (cond
        ((and (consp floating) (= 4 (length floating)))
         (destructuring-bind (fx fy fw fh) floating
           (engine-set-floating eng sid t :x fx :y fy :width fw :height fh)))
        ((eq floating t)
         (apply #'engine-set-floating eng sid t
                (append (when x (list :x x)) (when y (list :y y))
                        (when width (list :width width)) (when height (list :height height)))))
        ((and (member :floating options) (null floating))
         (engine-set-floating eng sid nil)))
      ;; App-specific initialization
      (typecase app
        (generix.editor:lisp-editor-app
         (dolist (path files)
           (when (uiop:file-exists-p path)
             (generix.editor:editor-open-file app path))))
        (generix.shell:lisp-shell-app
         (when (and (stringp cwd) (uiop:directory-exists-p cwd))
           (setf (generix.shell:shell-app-cwd app) cwd)))
        (generix.workbench:workbench-app
         (dolist (path files)
           (when (uiop:file-exists-p path)
             (generix.workbench::open-document app path)))
         (when mode
           (generix.workbench:select-mode app mode))
         (when (member :drawer options)
           (unless (eq (not (null drawer)) (generix.workbench:drawer-open-p app))
             (generix.workbench:toggle-drawer app))))))))

(defun %launch-foreign-spec (session eng activity spec)
  "Launch an opt-in foreign Wayland app spec (:FOREIGN CMD &KEY ARGS OUTPUT FLOATING)
using BUILD-DESKTOP-ENV-ARGS."
  (let* ((cmd (second spec))
         (options (cddr spec))
         (extra-args (getf options :args))
         (output-id (%resolve-output-id eng (getf options :output)))
         (floating (getf options :floating))
         (exec-argv (cond
                      ((consp cmd) cmd)
                      ((stringp cmd) (cons cmd (if (listp extra-args) extra-args nil)))
                      (t (error "Blueprint :FOREIGN spec requires a command string or argv list, got ~S" cmd))))
         (disp (ignore-errors (backend-display-name (session-backend session))))
         (xdisp (ignore-errors (backend-xwayland-display (session-backend session))))
         (env-args (build-desktop-env-args disp xdisp exec-argv)))
    (if (or (functionp *blueprint-foreign-launcher-fn*)
            (and (symbolp *blueprint-foreign-launcher-fn*)
                 *blueprint-foreign-launcher-fn*
                 (fboundp *blueprint-foreign-launcher-fn*)))
        (funcall *blueprint-foreign-launcher-fn* exec-argv env-args
                 :output-id output-id :activity activity :floating floating)
        (ignore-errors
          (sb-ext:run-program "/usr/bin/env" env-args :wait nil :output nil :error nil)))))

(defun %apply-single-app-spec (session eng activity spec)
  (cond
    ((and (consp spec) (eq (first spec) :foreign))
     (%launch-foreign-spec session eng activity spec))
    ((and (consp spec) (eq (first spec) :app))
     (let ((win (gx:open-app (second spec) :session session)))
       (%apply-native-app-options win eng activity (cddr spec))
       win))
    ((consp spec)
     (let ((win (gx:open-app (first spec) :session session)))
       (%apply-native-app-options win eng activity (rest spec))
       win))
    ((or (symbolp spec) (stringp spec))
     (let ((win (gx:open-app spec :session session)))
       (%apply-native-app-options win eng activity nil)
       win))
    (t nil)))

(defun apply-activity-blueprint (name &key (session *active-session*))
  "Apply the declarative Activity Blueprint NAME to SESSION:
creates/switches to its Activity, configures per-output and default layouts, launches
declared native apps (with files/cwd/mode/geometry) and opt-in foreign Wayland apps
(via BUILD-DESKTOP-ENV-ARGS), and invokes any POST-HOOK. Returns the applied descriptor."
  (let* ((*active-session* (or session *active-session*))
         (bp (or (find-activity-blueprint name)
                 (error "Unknown Activity Blueprint: ~S" name)))
         (eng (and *active-session* (session-engine *active-session*))))
    (unless eng
      (error "Cannot apply Activity Blueprint ~S without an active desktop session." (blueprint-name bp)))
    (let ((act (blueprint-activity bp)))
      (when act
        (unless (engine-find-activity eng act)
          (create-activity act :session *active-session*))
        (invoke-command 'switch-activity act))
      (when (blueprint-layout bp)
        (engine-set-layout-mode eng (blueprint-layout bp)))
      (when (blueprint-outputs bp)
        (%apply-output-specs eng (blueprint-outputs bp)))
      (dolist (spec (blueprint-apps bp))
        (%apply-single-app-spec *active-session* eng act spec))
      (let ((hook (blueprint-post-hook bp)))
        (cond
          ((functionp hook) (funcall hook))
          ((and (symbolp hook) hook (fboundp hook)) (funcall (fdefinition hook)))))
      bp)))

;;; ---------------------------------------------------------------------------
;;; Meta-Run Integration (>apply-blueprint Command + Open Meta-Run Provider)
;;; ---------------------------------------------------------------------------

(define-command apply-blueprint ((blueprint activity-blueprint))
    (:keybinding nil)
  "Apply a declarative Activity Blueprint to the active desktop session."
  (let ((target (or blueprint (first (list-activity-blueprints)))))
    (when target
      (apply-activity-blueprint target))))

(defun %collect-blueprint-meta-run-items (engine &key editor-app)
  (declare (ignore engine editor-app))
  (loop for bp in (list-activity-blueprints)
        collect (let ((desc bp))
                  (make-instance 'palette-item
                                 :kind :cmd
                                 :badge "[BP]"
                                 :label (format nil "apply-blueprint ~(~A~)" (blueprint-name desc))
                                 :detail (if (plusp (length (blueprint-documentation desc)))
                                             (blueprint-documentation desc)
                                             (format nil "Activity ~S (~D apps)"
                                                     (blueprint-activity desc)
                                                     (length (blueprint-apps desc))))
                                 :object desc
                                 :action-fn (lambda () (apply-activity-blueprint desc))))))

(define-meta-run-provider :activity-blueprints
  :category :cmds
  :badge "[BP]"
  :priority 55
  :collector '%collect-blueprint-meta-run-items
  :documentation "Declarative Activity Blueprints runnable directly from Meta-Run (>apply-blueprint).")

;;; Wire GENERIX-USER (:gx) facade blueprint hooks directly to this module.
(setf generix-user::*register-blueprint-hook* 'register-activity-blueprint
      generix-user::*apply-blueprint-hook* 'apply-activity-blueprint)
