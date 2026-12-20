;;;; GENERIX-USER (:gx) — Curated High-Level Common Lisp Desktop Scripting Facade
;;;;
;;;; Provides ~26 ergonomic, well-documented verbs for interactive REPL scripting
;;;; and ~/.config/generix/config.lisp customization. Uses live dynamic dispatch
;;;; through public Generix protocols (hot-reload safe; zero internal :: reach-ins).

(in-package #:generix-user)

;;; ---------------------------------------------------------------------------
;;; Internal Session & Target Resolution Helpers
;;; ---------------------------------------------------------------------------

(defun %session (session)
  (or session generix.session:*active-session*))

(defun %engine (session)
  (let ((s (%session session)))
    (when s (generix.session:session-engine s))))

(defun %resolve-surface (target &key session include-parked)
  "Resolve TARGET (SURFACE-ENTRY, NATIVE-LISP-WINDOW, integer surface ID,
title/app-id substring, or NIL for focused window) to a live SURFACE-ENTRY."
  (let ((eng (%engine session)))
    (when eng
      (cond
        ((null target)
         (focused-window :session session))
        ((typep target 'generix.tier1:surface-entry)
         (when (generix.tier1:surface-entry-active-p target) target))
        ((typep target 'generix.windows:native-lisp-window)
         (when (generix.windows:native-window-live-p target)
           (generix.windows:window-entry target)))
        ((integerp target)
         (find target (generix.tier1:engine-list-all-active-surfaces eng :include-parked include-parked)
               :key #'generix.tier1:surface-entry-id))
        ((or (stringp target) (symbolp target))
         (let* ((needle (if (symbolp target) (symbol-name target) target))
                (all (generix.tier1:engine-list-all-active-surfaces eng :include-parked include-parked)))
           (or (find needle all :key #'generix.tier1:surface-entry-app-id :test #'string-equal)
               (find needle all :key #'generix.tier1:surface-entry-title :test #'string-equal)
               (find-if (lambda (e)
                          (or (search needle (generix.tier1:surface-entry-app-id e) :test #'char-equal)
                              (search needle (generix.tier1:surface-entry-title e) :test #'char-equal)))
                        all))))
        (t nil)))))

;;; ---------------------------------------------------------------------------
;;; 1. Windows & Activities
;;; ---------------------------------------------------------------------------

(defun focused-window (&key session)
  "Return the currently focused SURFACE-ENTRY in SESSION (defaulting to *ACTIVE-SESSION*), or NIL."
  (let ((eng (%engine session)))
    (when eng
      (let ((fid (generix.tier1:engine-focused-surface-id eng)))
        (unless (= fid generix.hal:+hal-handle-null+)
          (find fid (generix.tier1:engine-list-all-active-surfaces eng)
                :key #'generix.tier1:surface-entry-id))))))

(defun windows (&key activity include-parked session)
  "Return live managed desktop windows (SURFACE-ENTRY objects).
When ACTIVITY is given, restrict to that Activity keyword. When INCLUDE-PARKED is true,
also include windows parked in the Shadow Realm."
  (let ((eng (%engine session)))
    (when eng
      (let ((all (generix.tier1:engine-list-all-active-surfaces eng :include-parked include-parked)))
        (if activity
            (let ((act-key (if (typep activity 'generix.tier1:activity-descriptor)
                               (generix.tier1:activity-name activity)
                               activity)))
              (remove-if-not (lambda (e) (eq act-key (generix.tier1:surface-entry-activity e))) all))
            all)))))

(defun activities (&key session)
  "Return the ordered list of live desktop ACTIVITY-DESCRIPTORs."
  (let ((s (%session session)))
    (when s (generix.session:list-activities :session s))))

(defun current-activity (&key session)
  "Return the keyword name of the currently active Genera Activity (e.g. :DEV, :WEB)."
  (let ((eng (%engine session)))
    (when eng (generix.tier1:engine-active-activity eng))))

(defun switch-activity (activity &key session)
  "Switch to Genera Activity ACTIVITY (a keyword like :WEB, an ACTIVITY-DESCRIPTOR, or index 1..4)."
  (let ((generix.session:*active-session* (%session session)))
    (when generix.session:*active-session*
      (generix.protocol:invoke-command 'generix.protocol:switch-activity activity))))

(defun focus-window (target &key session)
  "Focus window TARGET (a SURFACE-ENTRY, NATIVE-LISP-WINDOW, surface ID, or app-id/title substring).
Switches Activity automatically when TARGET lives on another Activity."
  (let ((generix.session:*active-session* (%session session)))
    (let ((entry (%resolve-surface target :session generix.session:*active-session* :include-parked nil)))
      (when entry
        (generix.protocol:invoke-command 'generix.protocol:focus-window entry)
        entry))))

(defun float-window (&optional target (floating-p :toggle) &key x y width height session)
  "Toggle or explicitly set floating mode on TARGET (defaults to focused window).
FLOATING-P may be :TOGGLE (default), T, or NIL. Optional X, Y, WIDTH, HEIGHT set floating bounds."
  (let* ((s (%session session))
         (eng (%engine s))
         (entry (%resolve-surface target :session s)))
    (when (and eng entry)
      (let ((sid (generix.tier1:surface-entry-id entry)))
        (if (eq floating-p :toggle)
            (generix.tier1:engine-toggle-floating eng sid)
            (apply #'generix.tier1:engine-set-floating eng sid (not (null floating-p))
                   (append (when x (list :x x))
                           (when y (list :y y))
                           (when width (list :width width))
                           (when height (list :height height)))))
        entry))))

(defun park-window (&optional target &key session)
  "Park TARGET (defaults to focused window) into the Shadow Realm without closing it."
  (let* ((generix.session:*active-session* (%session session))
         (entry (%resolve-surface target :session generix.session:*active-session*)))
    (when entry
      (generix.protocol:invoke-command 'generix.protocol:park-in-shadow-realm entry)
      entry)))

(defun recall-window (target &key (bring-here t) session)
  "Recall TARGET (a parked or off-activity window matched by entry, ID, app-id, or title substring).
When BRING-HERE is true (default), brings the window to the current Activity."
  (let* ((generix.session:*active-session* (%session session))
         (eng (%engine generix.session:*active-session*))
         (entry (%resolve-surface target :session generix.session:*active-session* :include-parked t)))
    (when (and eng entry)
      (generix.session:reveal-window
       (generix.tier1:surface-entry-id entry)
       :bring-to (when bring-here (generix.tier1:engine-active-activity eng)))
      entry)))

;;; ---------------------------------------------------------------------------
;;; 2. Apps & UI
;;; ---------------------------------------------------------------------------

(defun %resolve-app-descriptor (designator)
  "Resolve DESIGNATOR (symbol, keyword, or string name/alias) to an APPLICATION-DESCRIPTOR."
  (let ((apps (generix.protocol:list-applications)))
    (cond
      ((typep designator 'generix.protocol:application-descriptor) designator)
      ((and (symbolp designator) (generix.protocol:find-application designator)))
      (t
       (let* ((raw (string-upcase (if (symbolp designator) (symbol-name designator) (princ-to-string designator))))
              (aliased (or (cdr (assoc raw '(("EDITOR" . "LISP-EDITOR")
                                             ("SHELL" . "LISP-SHELL")
                                             ("WORKBENCH" . "LISP-WORKBENCH")
                                             ("SETTINGS" . "WM-SETTINGS")
                                             ("LISTENER" . "PRESENTATION-LISTENER")
                                             ("INSPECTOR" . "OBJECT-INSPECTOR")
                                             ("DOCS" . "DOCUMENT-EXAMINER")
                                             ("SWITCHYARD" . "SWITCHYARD-DESK"))
                                       :test #'string=))
                           raw)))
         (or (find aliased apps :key (lambda (a) (symbol-name (generix.protocol:application-name a))) :test #'string=)
             (find raw apps :key (lambda (a) (symbol-name (generix.protocol:application-name a))) :test #'string=)
             (find raw apps :key #'generix.protocol:application-title :test #'string-equal)
             (find-if (lambda (a)
                        (or (search raw (symbol-name (generix.protocol:application-name a)) :test #'char-equal)
                            (search raw (generix.protocol:application-title a) :test #'char-equal)))
                      apps)))))))

(defun open-app (app-designator &key session)
  "Open or focus native Generix application APP-DESIGNATOR (e.g. :EDITOR, :SHELL, :SETTINGS, :WORKBENCH,
or any registered APPLICATION-DESCRIPTOR name). Uses the app's canonical OPEN-* command when available."
  (let* ((generix.session:*active-session* (%session session))
         (eng (%engine generix.session:*active-session*))
         (desc (%resolve-app-descriptor app-designator)))
    (unless desc
      (error "Unknown Generix application: ~S" app-designator))
    (let* ((aname (generix.protocol:application-name desc))
           (sname (symbol-name aname))
           (opener-name (or (cdr (assoc sname
                                        '(("LISP-WORKBENCH" . "OPEN-WORKBENCH")
                                          ("WM-SETTINGS" . "OPEN-SETTINGS")
                                          ("DOCUMENT-EXAMINER" . "LAUNCH-DOCS-WINDOW")
                                          ("LISP-EDITOR" . "OPEN-EDITOR")
                                          ("LISP-SHELL" . "OPEN-SHELL")
                                          ("PRESENTATION-LISTENER" . "OPEN-LISTENER")
                                          ("OBJECT-INSPECTOR" . "OPEN-INSPECTOR")
                                          ("SWITCHYARD-DESK" . "OPEN-SWITCHYARD")
                                          ("META-RUN" . "OPEN-META-RUN"))
                                        :test #'string=))
                            (format nil "OPEN-~A" sname)))
           (cmd (find opener-name (generix.protocol:list-commands)
                      :key (lambda (c) (symbol-name (generix.protocol:command-name c)))
                      :test #'string=)))
      (cond
        ((and cmd generix.session:*active-session*)
         (generix.protocol:invoke-command (generix.protocol:command-name cmd) nil))
        (eng
         (let ((win (generix.windows:launch-application aname eng)))
           (push win (generix.session:session-native-windows generix.session:*active-session*))
           (generix.session:reveal-window win)
           win))
        (t
         (error "Cannot launch application ~S without an active desktop session." aname))))))

(defun notify (summary &optional (body "") &key (app-name "generix") (urgency :normal) (timeout-ms 4500))
  "Post a live desktop notification toast with SUMMARY and optional BODY."
  (generix.notifications:push-notification
   :app-name app-name
   :summary (princ-to-string summary)
   :body (if body (princ-to-string body) "")
   :urgency urgency
   :timeout-ms timeout-ms))

(defun set-theme (theme-name)
  "Switch the active Generix desktop theme live (e.g. :LITHO-CHARCOAL, :LITHO-STONE, :MOTIF-INDIGO)."
  (generix.theme:set-active-theme theme-name))

(defun set-backdrop-shader (shader-name)
  "Set the active procedural desktop backdrop shader by keyword name (or NIL to disable)."
  (generix.session:set-backdrop-shader shader-name))

(defun reload-desktop (&key session)
  "Live-reload Generix source definitions while preserving open windows and desktop state."
  (let ((generix.session:*active-session* (%session session)))
    (generix.protocol:invoke-command 'generix.session:reload-generix nil)))

;;; ---------------------------------------------------------------------------
;;; 3. Presentations & REPL
;;; ---------------------------------------------------------------------------

(defun inspect (object &key session)
  "Inspect live CLOS OBJECT in the Generix Object Inspector when a desktop session is active,
or fall back to CL:INSPECT outside a desktop session. Returns OBJECT."
  (let ((generix.session:*active-session* (%session session)))
    (if generix.session:*active-session*
        (progn
          (generix.protocol:invoke-command 'generix.protocol:inspect-anything object)
          object)
        (cl:inspect object))))

(defun splice (object &optional label &key session)
  "Splice live CLOS OBJECT into the Presentation Listener REPL input buffer and return OBJECT."
  (let ((generix.session:*active-session* (%session session)))
    (when generix.session:*active-session*
      (let ((lwin (generix.protocol:invoke-command 'generix.protocol:open-listener nil)))
        (when (and lwin (generix.windows:native-window-live-p lwin))
          (let ((lbl (or label
                         (nth-value 1 (generix.protocol:present-object object))
                         (princ-to-string object))))
            (generix.apps:listener-app-splice-object
             (generix.windows:native-window-app lwin) object lbl)
            (setf (generix.windows:native-window-dirty-p lwin) t)))))
    object))

(defun clip (text &key session)
  "Copy TEXT (a string or printable object) to the active desktop Wayland clipboard."
  (let ((s (%session session))
        (str (if (stringp text) text (princ-to-string text))))
    (when s
      (generix.hal:copy-clipboard-text (generix.session:session-backend s) str))))

(defun paste (&key session)
  "Return the current text string from the active desktop Wayland clipboard, or NIL."
  (let ((s (%session session)))
    (when s
      (generix.hal:backend-clipboard-get (generix.session:session-backend s)))))

(defun present-to-agent (object &key target session)
  "Send live CLOS OBJECT as a bounded context packet to the default agent (or TARGET)
when GENERIX/AGENTIC is loaded."
  (let* ((generix.session:*active-session* (%session session))
         (pkg (find-package :generix.agentic))
         (sym (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
    (unless (and sym (fboundp sym))
      (error "GENERIX/AGENTIC is not loaded in this image."))
    (if target
        (funcall (fdefinition sym) object :target target)
        (funcall (fdefinition sym) object))))

;;; ---------------------------------------------------------------------------
;;; 4. Customization & Activity Blueprints
;;; ---------------------------------------------------------------------------

(defun %parse-chord-string (chord)
  "Parse a human key chord string like \"Super+Shift+k\" or \"Ctrl+Space\" into (VALUES MODS KEYSYM)."
  (let ((parts '())
        (len (length chord))
        (start 0))
    (loop for i from 0 to len do
      (when (or (= i len)
                (and (char= (char chord i) #\+)
                     ;; Keep trailing "+" as the literal plus key (e.g. "Super++")
                     (not (= i (1- len)))))
        (let ((seg (string-trim '(#\Space #\Tab) (subseq chord start i))))
          (when (plusp (length seg))
            (push seg parts)))
        (setf start (1+ i))))
    (setf parts (nreverse parts))
    (when (null parts)
      (error "Empty key chord string: ~S" chord))
    (let* ((key-token (car (last parts)))
           (mod-tokens (butlast parts))
           (mods 0))
      (dolist (m mod-tokens)
        (cond
          ((or (string-equal m "super") (string-equal m "mod4") (string-equal m "win") (string-equal m "s"))
           (setf mods (logior mods #x40)))
          ((or (string-equal m "ctrl") (string-equal m "control") (string-equal m "c"))
           (setf mods (logior mods #x04)))
          ((or (string-equal m "alt") (string-equal m "meta") (string-equal m "mod1") (string-equal m "m"))
           (setf mods (logior mods #x08)))
          ((string-equal m "shift")
           (setf mods (logior mods #x01)))
          (t (error "Unknown modifier ~S in chord ~S" m chord))))
      (let ((ks (cond
                  ((string-equal key-token "space") #x20)
                  ((or (string-equal key-token "return") (string-equal key-token "enter")) #xFF0D)
                  ((string-equal key-token "tab") #xFF09)
                  ((or (string-equal key-token "esc") (string-equal key-token "escape")) #xFF1B)
                  ((string-equal key-token "backspace") #xFF08)
                  ((or (string-equal key-token "del") (string-equal key-token "delete")) #xFFFF)
                  ((string-equal key-token "home") #xFF50)
                  ((string-equal key-token "left") #xFF51)
                  ((string-equal key-token "up") #xFF52)
                  ((string-equal key-token "right") #xFF53)
                  ((string-equal key-token "down") #xFF54)
                  ((or (string-equal key-token "pgup") (string-equal key-token "pageup")) #xFF55)
                  ((or (string-equal key-token "pgdn") (string-equal key-token "pagedown")) #xFF56)
                  ((string-equal key-token "end") #xFF57)
                  ((string-equal key-token "print") #xFF61)
                  ((string-equal key-token "slash") #x2F)
                  ((string-equal key-token "plus") #x2B)
                  ((string-equal key-token "minus") #x2D)
                  ((and (>= (length key-token) 2)
                        (char-equal (char key-token 0) #\F)
                        (every #'digit-char-p (subseq key-token 1)))
                   (let ((n (parse-integer (subseq key-token 1))))
                     (unless (<= 1 n 12)
                       (error "Unsupported function key ~S in chord ~S" key-token chord))
                     (+ #xFFBD n)))
                  ((= (length key-token) 1)
                   (char-code (char key-token 0)))
                  (t (error "Unknown key ~S in chord ~S" key-token chord)))))
        (values mods ks)))))

(defun bind-key (chord-or-mods command-or-keysym &rest rest)
  "Bind a key chord live on a named keymap (default :GLOBAL-WM).
Accepts either a chord string form:
  (gx:bind-key \"Super+Shift+k\" 'my-command [arg] [:keymap :global-wm])
or a raw numeric modifier + keysym/character form:
  (gx:bind-key #x40 #\\k 'my-command [arg] [:keymap :global-wm])
Immediately updates GENERIX.PROTOCOL:*KEYMAPS* so Super+/ reflects the change."
  (if (stringp chord-or-mods)
      (let* ((has-km-at-0 (and (>= (length rest) 2) (eq (first rest) :keymap)))
             (arg (unless has-km-at-0 (first rest)))
             (tail (if has-km-at-0 rest (cdr rest)))
             (km (if (and (>= (length tail) 2) (eq (first tail) :keymap))
                     (second tail)
                     :global-wm)))
        (multiple-value-bind (mods ks) (%parse-chord-string chord-or-mods)
          (generix.protocol:bind-key km mods ks command-or-keysym arg)))
      (let* ((cmd (first rest))
             (after-cmd (cdr rest))
             (has-km-at-0 (and (>= (length after-cmd) 2) (eq (first after-cmd) :keymap)))
             (arg (unless has-km-at-0 (first after-cmd)))
             (tail (if has-km-at-0 after-cmd (cdr after-cmd)))
             (km (if (and (>= (length tail) 2) (eq (first tail) :keymap))
                     (second tail)
                     :global-wm)))
        (generix.protocol:bind-key km chord-or-mods command-or-keysym cmd arg))))

(defun get-setting (name)
  "Return the current live value of typed Generix setting NAME (e.g. :WINDOW-GAP, :FOCUS-POLICY)."
  (generix.protocol:setting-value name))

(defun set-setting (name value)
  "Update live typed Generix setting NAME to VALUE, notifying observers and persisting if enabled."
  (setf (generix.protocol:setting-value name) value))

;;; Declarative Activity Blueprints (live CLOS registry, extensible by Phase 4 workspace-blueprints)

(defclass activity-blueprint ()
  ((name          :initarg :name          :reader %blueprint-name)
   (activity      :initarg :activity      :initform nil :reader %blueprint-activity)
   (outputs       :initarg :outputs       :initform nil :reader %blueprint-outputs)
   (layout        :initarg :layout        :initform nil :reader %blueprint-layout)
   (apps          :initarg :apps          :initform nil :reader %blueprint-apps)
   (post-hook     :initarg :post-hook     :initform nil :reader %blueprint-post-hook)
   (documentation :initarg :documentation :initform ""  :reader %blueprint-documentation))
  (:documentation "CLOS descriptor for a declarative Generix Activity Blueprint."))

(defvar *activity-blueprints* (make-hash-table :test #'equal)
  "Registry of named Activity Blueprints defined via GX:DEFINE-ACTIVITY-BLUEPRINT.")

(defvar *register-blueprint-hook* nil
  "Optional Phase 4 hook (FN NAME &KEY ACTIVITY OUTPUTS LAYOUT APPS POST-HOOK DOCUMENTATION).")

(defvar *apply-blueprint-hook* nil
  "Optional Phase 4 hook (FN NAME &KEY SESSION) invoked by GX:APPLY-BLUEPRINT when installed.")

(defun %register-blueprint (name &key activity outputs layout apps post-hook (documentation ""))
  (if (or (functionp *register-blueprint-hook*)
          (and (symbolp *register-blueprint-hook*) *register-blueprint-hook* (fboundp *register-blueprint-hook*)))
      (funcall *register-blueprint-hook* name
               :activity activity :outputs outputs :layout layout
               :apps apps :post-hook post-hook :documentation documentation)
      (let ((bp (make-instance 'activity-blueprint
                               :name name
                               :activity (or activity (if (keywordp name) name (intern (symbol-name name) :keyword)))
                               :outputs outputs
                               :layout layout
                               :apps apps
                               :post-hook post-hook
                               :documentation (or documentation ""))))
        (setf (gethash (string-upcase (string name)) *activity-blueprints*) bp)
        bp)))

(defmacro define-activity-blueprint (name &key activity outputs layout apps post-hook (documentation ""))
  "Define a declarative Activity Blueprint named NAME (unevaluated) specifying target ACTIVITY,
optional OUTPUTS, tiling LAYOUT, native/foreign APPS, optional POST-HOOK, and DOCUMENTATION."
  `(%register-blueprint ',name
                        :activity ,activity
                        :outputs ,outputs
                        :layout ,layout
                        :apps ,apps
                        :post-hook ,post-hook
                        :documentation ,documentation))

(defun apply-blueprint (name &key session)
  "Apply the declarative Activity Blueprint registered under NAME to SESSION (default *ACTIVE-SESSION*)."
  (let ((generix.session:*active-session* (%session session)))
    (when (or (functionp *apply-blueprint-hook*)
              (and (symbolp *apply-blueprint-hook*) *apply-blueprint-hook* (fboundp *apply-blueprint-hook*)))
      (return-from apply-blueprint
        (funcall *apply-blueprint-hook* name :session generix.session:*active-session*)))
    (let ((bp (gethash (string-upcase (string name)) *activity-blueprints*))
          (eng (%engine generix.session:*active-session*)))
      (unless bp
        (error "Unknown Activity Blueprint: ~S" name))
      (unless eng
        (error "Cannot apply blueprint ~S without an active desktop session." name))
      (let ((act (%blueprint-activity bp)))
        (when act
          (unless (generix.tier1:engine-find-activity eng act)
            (generix.session:create-activity act :session generix.session:*active-session*))
          (switch-activity act :session generix.session:*active-session*))
        (when (%blueprint-layout bp)
          (generix.tier1:engine-set-layout-mode eng (%blueprint-layout bp)))
        (dolist (app-spec (%blueprint-apps bp))
          (let ((app-name (if (consp app-spec) (first app-spec) app-spec)))
            (when (or (symbolp app-name) (stringp app-name))
              (open-app app-name :session generix.session:*active-session*))))
        (let ((hook (%blueprint-post-hook bp)))
          (when (or (functionp hook) (and (symbolp hook) hook (fboundp hook)))
            (funcall hook)))
        bp))))

(defun save-session-state (&key path session)
  "Atomically save native desktop session state (activities, layouts, open native windows,
editor buffers, shell cwds) to PATH (default ~/.local/state/generix/session.sexp)."
  (let ((s (%session session)))
    (if path
        (generix.session:save-workspace-session :session s :path path)
        (generix.session:save-workspace-session :session s))))

(defun restore-session-state (&key path session)
  "Safely restore native desktop session state from PATH using *READ-EVAL* NIL."
  (let ((s (%session session)))
    (if path
        (generix.session:restore-workspace-session :session s :path path)
        (generix.session:restore-workspace-session :session s))))
