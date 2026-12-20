;;;; External plugins run as trusted Lisp in the desktop image. Load/unload on
;;;; the UI thread, just like a live Workbench or desktop menu redefinition.
(defpackage #:generix.plugins
  (:use #:cl #:generix.protocol)
  (:local-nicknames (#:wb #:generix.workbench))
  (:export #:generix-plugin #:define-generix-plugin #:find-generix-plugin #:list-generix-plugins
           #:unload-generix-plugin #:load-generix-plugin-file #:load-generix-plugin-system
           #:discover-generix-plugins #:load-generix-plugins #:reload-generix-plugins
           #:plugin-name #:plugin-version #:plugin-author #:plugin-description #:plugin-path
           #:plugin-status #:plugin-error #:*plugin-search-paths* #:*loaded-plugins*))
(in-package #:generix.plugins)

(define-setting :plugin-search-paths (or list simple-vector)
  #("~/.config/generix/plugins/" "~/Repos/personal-generix-config/")
  "Directories containing trusted external Generix plugins. ~/ is relative to the current user's home.")
(defvar *plugin-search-paths* (setting-value :plugin-search-paths)
  "Vector of directory paths scanned by DISCOVER-GENERIX-PLUGINS.")
(defun search-paths-changed (name paths)
  ;; Vectors print as self-evaluating forms in config.lisp.
  (setf *plugin-search-paths* (coerce paths 'simple-vector)
        (generix.protocol::%setting-value (find-setting name)) *plugin-search-paths*))
(register-setting-observer :plugin-search-paths 'search-paths-changed)

(defclass generix-plugin ()
  ((name :initarg :name :reader plugin-name)
   (version :initform nil :accessor plugin-version)
   (author :initform nil :accessor plugin-author)
   (description :initform nil :accessor plugin-description)
   (path :initform nil :accessor plugin-path)
   (status :initform :new :accessor plugin-status)
   (error :initform nil :accessor plugin-error)
   (on-unload :initform nil :accessor unload-hook)
   (items :initform nil :accessor plugin-items)
   (restores :initform (make-hash-table :test #'equal) :accessor plugin-restores))
  (:documentation "Descriptor and ownership ledger for a loaded external Generix plugin."))

(dolist (pair '((plugin-name . "Return the registered name of a GENERIX-PLUGIN.")
                (plugin-version . "Return the optional version string of a GENERIX-PLUGIN.")
                (plugin-author . "Return the optional author string of a GENERIX-PLUGIN.")
                (plugin-description . "Return the optional description string of a GENERIX-PLUGIN.")
                (plugin-path . "Return the source pathname from which a GENERIX-PLUGIN was loaded, or NIL.")
                (plugin-status . "Return the lifecycle status keyword (:NEW, :LOADING, :LOADED, :UNLOADED, :FAILED) of a GENERIX-PLUGIN.")
                (plugin-error . "Return the last recorded error string for a GENERIX-PLUGIN, or NIL.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defmethod present-object ((plugin generix-plugin))
  (values 'presentation-object (format nil "~A (~A)" (plugin-name plugin) (plugin-status plugin))))

(defvar *loaded-plugins* (make-hash-table :test #'equal)
  "Hash table of currently tracked GENERIX-PLUGIN instances keyed by uppercased plugin name.")
;; The loader may be installed before the optional Workbench application.
(defvar wb::*extension-error-handler* nil)
(defvar *source-path* nil)
(defvar *source-plugins* nil)
(defvar *load-before-registrations* nil)

(defun plugin-key (name) (string-upcase (string name)))
(defun find-generix-plugin (name)
  "Return the tracked GENERIX-PLUGIN descriptor for NAME, or NIL."
  (gethash (plugin-key name) *loaded-plugins*))
(defun list-generix-plugins ()
  "Return all tracked GENERIX-PLUGIN descriptors sorted deterministically by name."
  (sort (loop for plugin being the hash-values of *loaded-plugins* collect plugin)
        #'string-lessp :key #'plugin-name))
(defun ensure-plugin (name)
  (or (find-generix-plugin name)
      (setf (gethash (plugin-key name) *loaded-plugins*) (make-instance 'generix-plugin :name name))))
(defun fail-plugin (plugin condition)
  (setf (plugin-status plugin) :failed (plugin-error plugin) (princ-to-string condition))
  plugin)

(defun optional-variable (package name)
  (let ((symbol (and (find-package package) (find-symbol name package))))
    (when (and symbol (boundp symbol)) (symbol-value symbol))))

(defun registrations ()
  "Snapshot identities across all plugin-trackable registries, including static menu children
and named keymap bindings. Never invokes dynamic menu or Meta-Run providers."
  (let ((items nil))
    (labels ((record (kind id object) (push (list kind id object) items))
             (table (kind registry)
               (when registry (maphash (lambda (id value) (record kind id value)) registry)))
             (menu (nodes)
               (dolist (node nodes)
                 (record :menu (uiop:symbol-call :generix.desktop-menu :desktop-menu-item-id node) node)
                 (let ((children (uiop:symbol-call :generix.desktop-menu :desktop-menu-item-children node)))
                   (when (listp children) (menu children))))))
      (table :mode (optional-variable :generix.workbench "*MODE-REGISTRY*"))
      (table :drawer (optional-variable :generix.workbench "*DRAWER-REGISTRY*"))
      (table :notes (optional-variable :generix.workbench "*NOTE-SOURCES*"))
      (table :bar (optional-variable :generix.bar-widgets "*REGISTRY*"))
      (dolist (item (optional-variable :generix.front-panel "*WIDGETS*"))
        (record :panel (uiop:symbol-call :generix.front-panel :instrument-name item) item))
      (menu (optional-variable :generix.desktop-menu "*DESKTOP-MENU*"))
      (table :command (optional-variable :generix.protocol "*COMMANDS*"))
      (table :meta-run-provider (optional-variable :generix.protocol "*META-RUN-PROVIDERS*"))
      (table :application (optional-variable :generix.protocol "*APPLICATIONS*"))
      (let ((keymaps (optional-variable :generix.protocol "*KEYMAPS*")))
        (when keymaps
          (maphash (lambda (km-name km)
                     (maphash (lambda (chord binding)
                                (when (and (consp chord) (consp binding))
                                  (record :keybind (list km-name (car chord) (cdr chord))
                                          (cons (car binding) (cdr binding)))))
                              (keymap-bindings km)))
                   keymaps))))
    items))

(defun forget-registration (item &optional (previous nil previous-p))
  "Remove a plugin-owned registration ITEM, or restore PREVIOUS when supplied."
  (destructuring-bind (kind id object) item
    (declare (ignore object))
    (ecase kind
      (:mode (wb::remove-workbench-mode id))
      (:drawer (wb::remove-workbench-drawer id))
      (:notes (wb::unregister-note-source id))
      (:bar (remhash id (optional-variable :generix.bar-widgets "*REGISTRY*"))
            (uiop:symbol-call :generix.front-panel :bar-definitions-changed))
      (:panel (uiop:symbol-call :generix.front-panel :remove-bar-widget id))
      (:menu (uiop:symbol-call :generix.desktop-menu :remove-desktop-menu-item id))
      (:command
       (let ((tbl (optional-variable :generix.protocol "*COMMANDS*")))
         (when tbl
           (if previous-p
               (progn
                 (setf (gethash id tbl) previous)
                 (when (and (symbolp id) (typep previous 'command-descriptor)
                            (functionp (command-function previous)))
                   (setf (fdefinition id) (command-function previous))))
               (remhash id tbl)))))
      (:meta-run-provider
       (if previous-p
           (generix.protocol::%restore-meta-run-provider id previous)
           (remove-meta-run-provider id)))
      (:keybind
       (destructuring-bind (km-name mods keysym) id
         (let ((km (find-keymap km-name)))
           (when km
             (if previous-p
                 (bind-key km mods keysym (car previous) (cdr previous))
                 (unbind-key km mods keysym))))))
      (:application
       (let ((tbl (optional-variable :generix.protocol "*APPLICATIONS*")))
         (when tbl
           (if previous-p
               (setf (gethash id tbl) previous)
               (remhash id tbl))))))))

(defun record-plugin-item (plugin item baseline)
  "Record ITEM as owned by PLUGIN, saving any pre-existing value from BASELINE for clean restore."
  (unless (member item (plugin-items plugin) :test #'equal)
    (push item (plugin-items plugin))
    (let* ((kind (first item))
           (id (second item))
           (key (list kind id))
           (restores (plugin-restores plugin)))
      (unless (nth-value 1 (gethash key restores))
        (let ((prev (find-if (lambda (row)
                               (and (eq kind (first row))
                                    (equal id (second row))))
                             baseline)))
          (when prev
            (setf (gethash key restores) (third prev))))))))

(defun deactivate (plugin)
  (handler-case (when (unload-hook plugin) (funcall (unload-hook plugin)))
    (error (c) (fail-plugin plugin c)))
  (setf (unload-hook plugin) nil)
  (let ((current (registrations))
        (restores (plugin-restores plugin)))
    (dolist (item (plugin-items plugin))
      (handler-case
          (when (member item current :test #'equal)
            (multiple-value-bind (prev prev-p)
                (gethash (list (first item) (second item)) restores)
              (if prev-p
                  (forget-registration item prev)
                  (forget-registration item))))
        (error (c) (fail-plugin plugin c)))))
  (setf (plugin-items plugin) nil)
  (clrhash (plugin-restores plugin))
  plugin)
(defun unload-generix-plugin (name)
  "Run the old cleanup, then remove registrations still owned by this definition."
  (let ((plugin (find-generix-plugin name)))
    (when plugin
      (setf (plugin-status plugin) :unloaded (plugin-error plugin) nil)
      (deactivate plugin)
      (unless (eq :failed (plugin-status plugin)) (remhash (plugin-key name) *loaded-plugins*))
      plugin)))

(defun install-bar-spec (id &rest options &key builder &allow-other-keys)
  (if builder
      (apply (uiop:find-symbol* :define-bar-widget :generix.front-panel) id options)
      (let ((class (or (getf options :class) (uiop:find-symbol* :bar-widget :generix.bar-widgets)))
            (args (copy-list options)))
        (remf args :class)
        (unless (getf args :label) (setf (getf args :label) (string-capitalize id)))
        (uiop:symbol-call :generix.bar-widgets :register-bar-widget
                          (apply #'make-instance class :id id args)))))

(defun install-command-spec (name &key function fn (documentation "") arg-specs args keybinding)
  (let* ((explicit-fn (or function fn))
         (resolved-fn (or explicit-fn (and (fboundp name) (fdefinition name))
                          (error "Command spec ~S requires :FUNCTION" name)))
         (specs (or arg-specs
                    (mapcar (lambda (a)
                              (if (and (consp a) (keywordp (first a)))
                                  a
                                  (list :var (first a) :type (second a))))
                            args))))
    (when explicit-fn
      (setf (fdefinition name) explicit-fn))
    (generix.protocol::%register-command name documentation specs keybinding resolved-fn
                                         *source-path*)))

(defun install-meta-run-provider-spec (id &rest options)
  (let ((args (copy-list options)))
    (unless (getf args :source-location)
      (setf (getf args :source-location) *source-path*))
    (apply #'register-meta-run-provider id args)))

(defun install-application-spec (name &key title (default-activity :dev) (documentation "")
                                      constructor ctor)
  (let ((fn (or constructor ctor
                (error "Application spec ~S requires :CONSTRUCTOR" name))))
    (generix.protocol::%register-application
     name (or title (string-capitalize (symbol-name name)))
     default-activity documentation fn *source-path*)))

(defun normalize-keybind-spec (spec)
  "Parse a plugin :KEYBINDS spec into (VALUES KM-NAME MODS KEYSYM COMMAND ARG BIND-P)."
  (if (and (consp spec) (eq (first spec) :keymap))
      (destructuring-bind (&key keymap mods keysym (command nil command-p) arg) spec
        (let ((km-name (if (typep keymap 'keymap-descriptor) (keymap-name keymap) keymap))
              (ks (if (characterp keysym) (char-code keysym) keysym)))
          (values km-name mods ks command arg command-p)))
      (destructuring-bind (keymap mods keysym &optional (command nil command-p) arg) spec
        (let ((km-name (if (typep keymap 'keymap-descriptor) (keymap-name keymap) keymap))
              (ks (if (characterp keysym) (char-code keysym) keysym)))
          (values km-name mods ks command arg command-p)))))

(defun declared-items (kind specs)
  ;; A bare ID claims an explicitly registered item. (ID &rest options)
  ;; constructs one using the corresponding public registration interface.
  (if (eq kind :keybind)
      (loop for spec in specs
            collect (multiple-value-bind (km-name mods ks command arg bind-p)
                        (normalize-keybind-spec spec)
                      (when bind-p
                        (bind-key km-name mods ks command arg))
                      (let ((id (list km-name mods ks)))
                        (or (find-if (lambda (row)
                                       (and (eq :keybind (first row)) (equal id (second row))))
                                     (registrations))
                            (error "Missing ~A registration ~S" kind id)))))
      (loop for spec in specs for id = (if (consp spec) (car spec) spec)
            do (when (consp spec)
                 (ecase kind
                   (:mode (apply #'wb::define-workbench-mode spec))
                   (:drawer (apply #'wb::define-workbench-drawer spec))
                   (:bar (apply #'install-bar-spec spec))
                   (:menu (apply (uiop:find-symbol* :ensure-desktop-menu-item :generix.desktop-menu) spec))
                   (:command (apply #'install-command-spec spec))
                   (:meta-run-provider (apply #'install-meta-run-provider-spec spec))
                   (:application (apply #'install-application-spec spec))))
            collect (or (find-if (lambda (row) (and (if (eq kind :bar) (member (first row) '(:bar :panel))
                                                       (eq kind (first row)))
                                                   (equal id (second row)))) (registrations))
                        (error "Missing ~A registration ~S" kind id)))))

(defun register-plugin (name version author description on-load on-unload modes drawers bar-widgets menu-items
                        &key commands meta-run-providers keybinds applications)
  (let ((plugin (ensure-plugin name)))
    (setf (plugin-status plugin) :loading (plugin-error plugin) nil)
    (deactivate plugin)
    (when *source-path* (pushnew plugin *source-plugins*))
    (setf (plugin-path plugin) (or *source-path* *load-truename*)
          (plugin-version plugin) version (plugin-author plugin) author
          (plugin-description plugin) description (unload-hook plugin) on-unload)
    (let* ((before (registrations))
           (baseline (or *load-before-registrations* before))
           (init-error nil)
           (wb::*extension-error-handler* (lambda (error) (fail-plugin plugin error))))
      (handler-case
          (progn
            (when on-load (funcall on-load))
            (loop for kind in '(:mode :drawer :bar :menu :command :meta-run-provider :keybind :application)
                  for specs in (list modes drawers bar-widgets menu-items
                                     commands meta-run-providers keybinds applications)
                  do (dolist (item (declared-items kind specs))
                       (record-plugin-item plugin item baseline))))
        (error (c) (setf init-error c)))
      (dolist (item (set-difference (registrations) before :test #'equal))
        (record-plugin-item plugin item baseline))
      (when init-error
        (deactivate plugin)
        (fail-plugin plugin init-error)))
    (unless (eq (plugin-status plugin) :failed) (setf (plugin-status plugin) :loaded))
    plugin))

(defmacro define-generix-plugin (name &key version author description on-load on-unload modes drawers
                                      bar-widgets menu-items commands meta-run-providers keybinds applications)
  "Define NAME with nullary lifecycle functions. Contribution lists may contain IDs
registered by ON-LOAD or declarative specs for MODES, DRAWERS, BAR-WIDGETS, MENU-ITEMS,
COMMANDS, META-RUN-PROVIDERS, KEYBINDS, and APPLICATIONS. Redefinition runs the old cleanup."
  `(register-plugin ',name ,version ,author ,description ,on-load ,on-unload
                    ,modes ,drawers ,bar-widgets ,menu-items
                    :commands ,commands :meta-run-providers ,meta-run-providers
                    :keybinds ,keybinds :applications ,applications))

(defun directory-path (path)
  (let ((s (namestring (pathname path))))
    (uiop:ensure-directory-pathname
     (if (uiop:string-prefix-p "~/" s) (merge-pathnames (subseq s 2) (user-homedir-pathname)) s))))

(defun discover-generix-plugins (&key (paths *plugin-search-paths*))
  "Discover direct Lisp drop-ins and one level of plugin directories. An ASD
owns its directory's source files. Search-path precedence and file order are deterministic."
  (let ((seen (make-hash-table :test #'equal)) (result nil))
    (labels ((scan (dir root-p)
               (let ((files (or (uiop:directory-files dir "*.asd")
                                (if root-p (uiop:directory-files dir "*.lisp")
                                    (let ((file (probe-file (merge-pathnames "plugin.lisp" dir))))
                                      (when file (list file)))))))
                 (dolist (file (sort files #'string< :key #'namestring))
                   (let ((key (truename file)))
                     (unless (gethash key seen)
                       (setf (gethash key seen) t)
                       (push key result)))))))
      (map nil (lambda (path)
                 (let ((dir (uiop:directory-exists-p (directory-path path))))
                   (when dir
                     (scan dir t)
                     (dolist (sub (sort (uiop:subdirectories dir) #'string< :key #'namestring))
                       (scan sub nil))))) paths))
    (nreverse result)))

(defun plugins-at (path)
  (remove-if-not (lambda (p) (equal path (plugin-path p))) (list-generix-plugins)))

(defun source-descriptor (path)
  (let* ((name (or (pathname-name path) (namestring path))) (other (find-generix-plugin name)))
    (ensure-plugin (if (and other (not (equal (plugin-path other) path))) (namestring path) name))))

(defun load-source (path loader)
  (let* ((*source-path* (merge-pathnames path))
         (*source-plugins* nil))
    (handler-case
        (progn
          (setf *source-path* (truename *source-path*))
          (let ((previous (plugins-at *source-path*)) (owner nil) (failure nil))
            ;; Deactivate before evaluating even the first top-level form: the
            ;; file can register a pane before its DEFINE-GENERIX-PLUGIN form.
            (dolist (p previous)
              (setf (plugin-status p) :loading (plugin-error p) nil)
              (deactivate p)
              (when (eq :failed (plugin-status p)) (return-from load-source p)))
            (let* ((before (registrations))
                   (*load-before-registrations* before)
                   (wb::*extension-error-handler*
                     (lambda (c) (if owner (fail-plugin owner c) (setf failure c)))))
              (handler-case (funcall loader *source-path* (not (null previous)))
                (error (c) (setf failure c)))
              (setf owner (or (first *source-plugins*) (first previous) (source-descriptor *source-path*))
                    (plugin-path owner) *source-path*)
              (unless *source-plugins* (setf (plugin-status owner) :loaded))
              (dolist (item (set-difference (registrations) before :test #'equal))
                (unless (some (lambda (p) (member item (plugin-items p) :test #'equal)) *source-plugins*)
                  (record-plugin-item owner item before))))
            (dolist (p previous)
              (unless (or (eq p owner) (member p *source-plugins*))
                (remhash (plugin-key (plugin-name p)) *loaded-plugins*)))
            (when failure
              (dolist (p (or *source-plugins* (list owner)))
                (deactivate p)
                (fail-plugin p failure)))
            owner))
      (error (c)
        (let ((owner (or (first (plugins-at *source-path*)) (source-descriptor *source-path*))))
          (setf (plugin-path owner) *source-path*)
          (fail-plugin owner c))))))

(defun load-generix-plugin-file (path)
  "Load a single external plugin Lisp source file at PATH with ownership tracking and rollback."
  (load-source path (lambda (file reload) (declare (ignore reload)) (load file))))
(defun load-generix-plugin-system (path &key system force)
  "Load an external ASD and its primary system (or explicit SYSTEM)."
  (load-source path (lambda (file reload)
                      (asdf:load-asd file)
                      (let ((name (or system (pathname-name file))))
                        (asdf:load-system name :force (or force reload (asdf:component-loaded-p (asdf:find-system name))))))))
(defun load-paths (paths force)
  (loop for path in paths collect
        (if (string-equal (pathname-type path) "asd")
            (load-generix-plugin-system path :force force) (load-generix-plugin-file path))))
(defun load-generix-plugins (&key (paths *plugin-search-paths*))
  "Discover and load all external plugins under PATHS."
  (load-paths (discover-generix-plugins :paths paths) nil))
(defun reload-generix-plugins (&key (paths *plugin-search-paths* paths-p))
  "Cleanly unload and reload all discovered and previously loaded external plugins."
  (load-paths (remove-duplicates
               (append (discover-generix-plugins :paths paths)
                       (unless paths-p (remove nil (mapcar #'plugin-path (list-generix-plugins)))))
               :test #'equal :from-end t)
              t))
