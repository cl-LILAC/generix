(in-package #:generix.protocol)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect)
  (require :sb-posix))

;;; ---------------------------------------------------------------------------
;;; Central Live Registry (Documentation & Discovery as a First-Class Pillar)
;;; ---------------------------------------------------------------------------

(defvar *protocols* (make-hash-table :test #'eq))
(defvar *commands* (make-hash-table :test #'eq))
(defvar *presentation-types* (make-hash-table :test #'eq))
(defvar *settings* (make-hash-table :test #'eq))
(defvar *applications* (make-hash-table :test #'eq))
(defvar *keymaps* (make-hash-table :test #'eq))

(defvar *command-aliases* (make-hash-table :test #'eq))
(defvar *setting-aliases* (make-hash-table :test #'eq))

(defvar *keymap-generation* 0
  "Fixnum revision of the live keymaps, defaults, command aliases and shortcut preferences.")
(defvar *where-is-cache* (make-hash-table :test #'eq))

(defun %keymaps-changed ()
  (clrhash *where-is-cache*)
  (setf *keymap-generation* (if (= *keymap-generation* most-positive-fixnum)
                               0 (1+ *keymap-generation*))))

(defun %resolve-name (name aliases)
  (loop for next = (gethash name aliases)
        while next do (setf name next)
        finally (return name)))

(defun %register-alias (old new aliases registry)
  (check-type old (and symbol (not null)))
  (check-type new (and symbol (not null)))
  (let ((target (%resolve-name new aliases)))
    (when (or (eq old target) (gethash old registry))
      (error "Alias ~S would create a cycle or hide an existing definition." old))
    (unless (gethash target registry)
      (error "Unknown alias target: ~S" new)))
  (setf (gethash old aliases) new)
  (when (eq aliases *command-aliases*) (%keymaps-changed))
  old)

(defmacro define-command-alias (old new)
  "Accept OLD as a non-enumerated name for the existing command NEW."
  `(%register-alias ',old ',new *command-aliases* *commands*))

(defmacro define-setting-alias (old new)
  "Accept OLD as a non-enumerated name for the existing setting NEW."
  `(%register-alias ',old ',new *setting-aliases* *settings*))

(defclass protocol-descriptor ()
  ((name :initarg :name :reader protocol-name)
   (documentation :initarg :documentation :reader protocol-documentation)
   (operations :initarg :operations :reader protocol-operations)
   (source-location :initarg :source-location :reader protocol-source-location)))

(defclass command-descriptor ()
  ((name :initarg :name :reader command-name)
   (documentation :initarg :documentation :reader command-documentation)
   (arg-specs :initarg :arg-specs :reader command-arg-specs)
   (keybinding-hint :initarg :keybinding-hint :initform nil :reader command-keybinding-hint)
   (function :initarg :function :reader command-function)
   (source-location :initarg :source-location :reader command-source-location)))

(defclass presentation-type-descriptor ()
  ((name :initarg :name :reader presentation-type-name)
   (supertype :initarg :supertype :initform t :reader presentation-type-supertype)
   (documentation :initarg :documentation :reader presentation-type-documentation)
   (source-location :initarg :source-location :reader presentation-type-source-location)))

(defclass setting-descriptor ()
  ((name :initarg :name :reader setting-name)
   (value-type :initarg :value-type :reader setting-value-type)
   (default-value :initarg :default-value :reader setting-default-value)
   (value :initarg :value :accessor %setting-value)
   (documentation :initarg :documentation :reader setting-documentation)
   (modified-by :initarg :modified-by :initform :default :accessor %setting-modified-by)
   (observers :initform nil :accessor %setting-observers)
   (source-location :initarg :source-location :reader setting-source-location)))

(defun setting-modified-by (desc)
  (%setting-modified-by desc))

(defclass application-descriptor ()
  ((name :initarg :name :reader application-name)
   (title :initarg :title :reader application-title)
   (default-activity :initarg :default-activity :initform :dev :reader application-default-activity)
   (documentation :initarg :documentation :reader application-documentation)
   (constructor :initarg :constructor :reader application-constructor)
   (source-location :initarg :source-location :reader application-source-location)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun current-source-pathname ()
    (or *compile-file-truename* *load-truename*)))

(defun %register-protocol (name doc operations source-path)
  (setf (gethash name *protocols*)
        (make-instance 'protocol-descriptor
                       :name name
                       :documentation doc
                       :operations operations
                       :source-location source-path)))

(defmacro define-protocol (name docstring &body clauses)
  "Define a formal, introspectable protocol consisting of generic functions."
  (check-type name symbol)
  (check-type docstring string)
  (let ((defgenerics '())
        (op-meta '()))
    (dolist (clause clauses)
      (destructuring-bind (kind gf-name lambda-list &optional gf-doc) clause
        (unless (eq kind :generic)
          (error "Unknown DEFINE-PROTOCOL clause kind: ~S" kind))
        (push `(defgeneric ,gf-name ,lambda-list
                 ,@(when gf-doc `((:documentation ,gf-doc))))
              defgenerics)
        (push (list :name gf-name :lambda-list lambda-list :documentation gf-doc)
              op-meta)))
    `(progn
       ,@(nreverse defgenerics)
       (%register-protocol ',name ,docstring ',(nreverse op-meta)
                           ',(current-source-pathname))
       ',name)))

(defun find-protocol (name)
  (gethash name *protocols*))

(defun list-protocols ()
  (loop for desc being the hash-values of *protocols* collect desc))

(defun protocol-compliance-report (protocol-name class-name)
  "Return (VALUES COMPLIANT-P MISSING-OPERATIONS) for CLASS-NAME against PROTOCOL-NAME."
  (let ((proto (or (find-protocol protocol-name)
                   (error "Unknown protocol: ~S" protocol-name)))
        (cls (find-class class-name))
        (missing '()))
    (dolist (op (protocol-operations proto))
      (let* ((gf-name (getf op :name))
             (gf (and (fboundp gf-name) (fdefinition gf-name)))
             (methods (and gf (sb-mop:generic-function-methods gf)))
             (matched-p
               (some (lambda (m)
                       (let ((specs (sb-mop:method-specializers m)))
                         (and specs
                              (typep (first specs) 'class)
                              (subtypep cls (first specs)))))
                     methods)))
        (unless matched-p
          (push gf-name missing))))
    (values (null missing) (nreverse missing))))

;;; ---------------------------------------------------------------------------
;;; Presentation Types & Typed Commands
;;; ---------------------------------------------------------------------------

(defun %register-presentation-type (name supertype doc source-path)
  (setf (gethash name *presentation-types*)
        (make-instance 'presentation-type-descriptor
                       :name name
                       :supertype supertype
                       :documentation doc
                       :source-location source-path)))

(defmacro define-presentation-type (name (&optional (supertype t)) docstring)
  "Register a named presentation type in the live discovery hierarchy."
  (check-type name symbol)
  (check-type docstring string)
  `(progn
     (%register-presentation-type ',name ',supertype ,docstring
                                  ',(current-source-pathname))
     ',name))

(defun find-presentation-type (name)
  (gethash name *presentation-types*))

(defun list-presentation-types ()
  (loop for desc being the hash-values of *presentation-types* collect desc))

(defun presentation-subtypep (sub super)
  "Return T if presentation type SUB is identical to or inherits from SUPER."
  (cond
    ((eq super t) t)
    ((eq sub super) t)
    (t
     (let ((desc (find-presentation-type sub)))
       (when (and desc (not (eq (presentation-type-supertype desc) sub)))
         (presentation-subtypep (presentation-type-supertype desc) super))))))

(defun %register-command (name doc arg-specs keybinding-hint fn source-path)
  (let ((previous (gethash name *commands*)))
    (when (or (remhash name *command-aliases*)
              (not (equal keybinding-hint (and previous (command-keybinding-hint previous)))))
      (%keymaps-changed)))
  (setf (gethash name *commands*)
        (make-instance 'command-descriptor
                       :name name
                       :documentation doc
                       :arg-specs arg-specs
                       :keybinding-hint keybinding-hint
                       :function fn
                       :source-location source-path)))

(defmacro define-command (name (&rest typed-args) (&key keybinding) docstring &body body)
  "Define a typed, self-documenting desktop command.
TYPED-ARGS is a list of (VAR PRESENTATION-TYPE)."
  (check-type name symbol)
  (check-type docstring string)
  (let ((arg-vars (mapcar #'first typed-args))
        (arg-specs (mapcar (lambda (spec)
                             (list :var (first spec) :type (second spec)))
                           typed-args)))
    `(progn
       (defun ,name ,arg-vars
         ,docstring
         ,@body)
       (%register-command ',name ,docstring ',arg-specs ,keybinding #',name
                          ',(current-source-pathname))
       ',name)))

(defun find-command (name)
  (gethash (%resolve-name name *command-aliases*) *commands*))

(defun list-commands ()
  (loop for desc being the hash-values of *commands* collect desc))

(defun find-commands-for-type (presentation-type)
  "Return all commands whose first argument accepts PRESENTATION-TYPE."
  (loop for desc being the hash-values of *commands*
        for first-arg = (first (command-arg-specs desc))
        when (and first-arg
                  (presentation-subtypep presentation-type (getf first-arg :type)))
          collect desc))

(defun invoke-command (name &rest args)
  "Invoke command NAME, resolving its symbol's FDEFINITION dynamically so live
(DEFUN ...) redefinitions take effect immediately without re-registering."
  (let* ((desc (or (find-command name)
                   (error "Unknown command: ~S" name)))
         (fn (if (fboundp (command-name desc))
                 (fdefinition (command-name desc))
                 (command-function desc))))
    (apply fn args)))

;;; ---------------------------------------------------------------------------
;;; Live Typed Settings (Self-Documenting & Observable)
;;; ---------------------------------------------------------------------------

(defun %register-setting (name value-type default-value doc source-path)
  (remhash name *setting-aliases*)
  (let ((existing (gethash name *settings*)))
    (if existing
        (setf (slot-value existing 'value-type) value-type
              (slot-value existing 'default-value) default-value
              (slot-value existing 'documentation) doc
              (slot-value existing 'source-location) source-path)
        (setf (gethash name *settings*)
              (make-instance 'setting-descriptor
                             :name name
                             :value-type value-type
                             :default-value default-value
                             :value default-value
                             :documentation doc
                             :modified-by :default
                             :source-location source-path)))))

(defmacro define-setting (name value-type default-value docstring)
  "Register a typed, observable desktop setting in the live registry."
  (check-type name symbol)
  (check-type docstring string)
  `(progn
     (%register-setting ',name ',value-type ,default-value ,docstring
                        ',(current-source-pathname))
     ',name))

(defun find-setting (name)
  (gethash (%resolve-name name *setting-aliases*) *settings*))

(defun list-settings ()
  (loop for desc being the hash-values of *settings* collect desc))

(defun setting-value (name)
  (let ((desc (or (find-setting name)
                  (error "Unknown setting: ~S" name))))
    (%setting-value desc)))

(defvar *setting-change-hook* nil
  "Optional global callback (FN NAME NEW-VAL BY) invoked after (SETF SETTING-VALUE) for auto-persistence.")

(defun %observer-fn (entry)
  (if (consp entry) (cdr entry) entry))

(defun %observer-key (entry)
  (if (consp entry) (car entry) entry))

(defun (setf setting-value) (new-val name &key (by :user))
  (let ((desc (or (find-setting name)
                  (error "Unknown setting: ~S" name))))
    (unless (typep new-val (setting-value-type desc))
      (error "Setting ~S expects type ~S, got ~S"
             name (setting-value-type desc) new-val))
    (setf (%setting-value desc) new-val
          (%setting-modified-by desc) by)
    (dolist (obs (%setting-observers desc))
      (ignore-errors (funcall (%observer-fn obs) (setting-name desc) new-val)))
    (when (and (functionp *setting-change-hook*)
               (not (member by '(:config :default))))
      (ignore-errors (funcall *setting-change-hook* (setting-name desc) new-val by)))
    new-val))

(defun register-setting-observer (name fn &key key)
  "Register observer FN for setting NAME, deduplicating by KEY (when supplied),
by symbol identity, by named-function symbol, or by EQL function identity."
  (let* ((desc (or (find-setting name)
                   (error "Unknown setting: ~S" name)))
         (eff-key (or key
                      (when (symbolp fn) fn)
                      (when (functionp fn)
                        (multiple-value-bind (lam closure-p fn-name)
                            (function-lambda-expression fn)
                          (declare (ignore lam closure-p))
                          (when (and fn-name (symbolp fn-name))
                            fn-name)))
                      fn))
         (obs (%setting-observers desc))
         (existing (find eff-key obs :key #'%observer-key :test #'equal)))
    (cond
      (existing
       (if (consp existing)
           (setf (cdr existing) fn)
           (setf (%setting-observers desc)
                 (cons (if (eq eff-key fn) fn (cons eff-key fn))
                       (remove existing obs :test #'eq :count 1)))))
      (t
       (push (if (or key (not (eq eff-key fn)))
                 (cons eff-key fn)
                 fn)
             (%setting-observers desc))))
    fn))

;;; ---------------------------------------------------------------------------
;;; Self-Registering Native Applications (DEFINE-APPLICATION)
;;; ---------------------------------------------------------------------------

(defun %register-application (name title default-activity doc ctor source-path)
  (setf (gethash name *applications*)
        (make-instance 'application-descriptor
                       :name name
                       :title title
                       :default-activity default-activity
                       :documentation doc
                       :constructor ctor
                       :source-location source-path)))

(defmacro define-application (name (&key title (default-activity :dev)) docstring &body constructor-body)
  "Register a native Common Lisp desktop application in the live registry.
CONSTRUCTOR-BODY should return an application object implementing APPLICATION-PROTOCOL."
  (check-type name symbol)
  (check-type docstring string)
  (let ((resolved-title (or title (string-capitalize (symbol-name name)))))
    `(progn
       (%register-application ',name ,resolved-title ,default-activity ,docstring
                              (lambda () ,@constructor-body)
                              ',(current-source-pathname))
       ',name)))

(defun find-application (name)
  (gethash name *applications*))

(defun list-applications ()
  (loop for desc being the hash-values of *applications* collect desc))

;;; ---------------------------------------------------------------------------
;;; Live Introspectable Keymaps (DEFINE-KEYMAP, BIND-KEY, LOOKUP-KEY)
;;; ---------------------------------------------------------------------------

(defclass keymap-descriptor ()
  ((name :initarg :name :reader keymap-name)
   (documentation :initarg :documentation :reader keymap-documentation)
   (bindings :initform (make-hash-table :test #'equal) :reader keymap-bindings)
   (overrides :initform (make-hash-table :test #'equal) :reader %keymap-overrides)
   (fast-bindings :initform (make-hash-table :test #'eql) :accessor %keymap-fast-bindings)
   (default-bindings :initform (make-hash-table :test #'equal) :reader keymap-default-bindings)
   (source-location :initarg :source-location :reader keymap-source-location)))

(declaim (inline %pack-key-chord))
(defun %pack-key-chord (mods keysym)
  "Pack (MODS, KEYSYM) into a single fixnum for 0-cons EQL lookup, or NIL if non-standard."
  (cond
    ((and (typep mods 'fixnum) (typep keysym 'fixnum)
          (<= 0 (the fixnum mods) #xFFFFFFF)
          (<= 0 (the fixnum keysym) #xFFFFFFFF))
     (logior (ash (the (unsigned-byte 28) mods) 32)
             (the (unsigned-byte 32) keysym)))
    ((and (eq mods :any) (typep keysym 'fixnum)
          (<= 0 (the fixnum keysym) #xFFFFFFFF))
     (lognot (the (unsigned-byte 32) keysym)))
    (t nil)))

(defun %rebuild-fast-bindings (km)
  (let* ((tbl (keymap-bindings km))
         (fast (make-hash-table :test #'eql :size (max 16 (hash-table-count tbl)))))
    (maphash (lambda (k v)
               (when (consp k)
                 (let ((pk (%pack-key-chord (car k) (cdr k))))
                   (when pk (setf (gethash pk fast) v)))))
             tbl)
    (setf (slot-value km 'fast-bindings) fast)
    fast))

(defmethod update-instance-for-redefined-class :after ((km keymap-descriptor) added discarded plist &rest initargs)
  (declare (ignore added discarded plist initargs))
  (%rebuild-fast-bindings km))

(defun %register-keymap (name doc source-path)
  (let ((existing (gethash name *keymaps*)))
    (if existing
        (progn
          (setf (slot-value existing 'documentation) doc
                (slot-value existing 'source-location) source-path)
          existing)
        (setf (gethash name *keymaps*)
              (make-instance 'keymap-descriptor
                             :name name
                             :documentation doc
                             :source-location source-path)))))

(defun find-keymap (name)
  (gethash name *keymaps*))

(defun list-keymaps ()
  (loop for desc being the hash-values of *keymaps* collect desc))

(defun bind-key (keymap mods keysym command &optional arg)
  "Bind (MODS, KEYSYM) in KEYMAP to COMMAND with optional ARG.
MODS is an integer modifier bitmask (or :ANY). KEYSYM is an XKB keysym integer or character."
  (let ((km (if (typep keymap 'keymap-descriptor)
                keymap
                (or (find-keymap keymap)
                    (error "Unknown keymap: ~S" keymap))))
        (ks (if (characterp keysym) (char-code keysym) keysym)))
    (let ((val (cons command arg))
          (key (cons mods ks)))
      (setf (gethash key (%keymap-overrides km)) t
            (gethash key (keymap-bindings km)) val)
      (let ((pk (%pack-key-chord mods ks)))
        (when pk
          (let ((fast (if (slot-boundp km 'fast-bindings)
                          (%keymap-fast-bindings km)
                          (%rebuild-fast-bindings km))))
            (setf (gethash pk fast) val)))))
    (%keymaps-changed)
    km))

(defun bind-prefix (keymap mods keysym sub-keymap)
  "Bind (MODS, KEYSYM) in KEYMAP as a prefix chord dispatching into SUB-KEYMAP (symbol or descriptor)."
  (bind-key keymap mods keysym :prefix sub-keymap))

(defun unbind-key (keymap mods keysym)
  "Remove the binding for (MODS, KEYSYM) from KEYMAP. Returns T if a binding was removed."
  (let ((km (if (typep keymap 'keymap-descriptor)
                keymap
                (find-keymap keymap)))
        (ks (if (characterp keysym) (char-code keysym) keysym)))
    (when km
      (let ((pk (%pack-key-chord mods ks)))
        (when (and pk (slot-boundp km 'fast-bindings))
          (remhash pk (%keymap-fast-bindings km))))
      (let ((key (cons mods ks)))
        (setf (gethash key (%keymap-overrides km)) t)
        (prog1 (remhash key (keymap-bindings km))
          (%keymaps-changed))))))

(defvar *media-command-fn* nil
  "Optional global media dispatch hook (ACTION) receiving :play-pause, :pause, :stop, :next, or :prev.")

(defvar *now-playing-provider* nil
  "Optional nullary provider returning NIL or (:title str :artist str :playing-p bool :levels #(6 floats) :track obj).")

(defvar *now-playing-open-fn* nil
  "Optional nullary hook invoked to open or focus the active media deck (e.g. LispAmp).")

(defun format-key-chord (mods keysym)
  "Format (MODS, KEYSYM) into a human-readable key chord string such as \"Super+Shift+Space\"."
  (let ((parts '()))
    (when (integerp mods)
      (when (logtest mods #x40) (push "Super" parts))
      (when (logtest mods #x04) (push "Ctrl" parts))
      (when (logtest mods #x08) (push "Alt" parts))
      (when (logtest mods #x01) (push "Shift" parts)))
    (let ((key-name
            (case keysym
              (#x20   "Space")
              (#xFF08 "BackSpace")
              (#xFF09 "Tab")
              (#xFF0D "Return")
              (#xFF1B "Esc")
              (#xFF61 "Print")
              (#xFF50 "Home")
              (#xFF51 "Left")
              (#xFF52 "Up")
              (#xFF53 "Right")
              (#xFF54 "Down")
              (#xFF55 "PgUp")
              (#xFF56 "PgDn")
              (#xFF57 "End")
              (#xFFFF "Del")
              (#xFFBE "F1")
              (#xFFBF "F2")
              (#xFFC0 "F3")
              (#xFFC1 "F4")
              (#xFFC2 "F5")
              (#xFFC3 "F6")
              (#xFFC4 "F7")
              (#xFFC5 "F8")
              (#xFFC6 "F9")
              (#xFFC7 "F10")
              (#xFFC8 "F11")
              (#xFFC9 "F12")
              (#x1008FF11 "XF86AudioLowerVolume")
              (#x1008FF12 "XF86AudioMute")
              (#x1008FF13 "XF86AudioRaiseVolume")
              (#x1008FF14 "XF86AudioPlay")
              (#x1008FF15 "XF86AudioStop")
              (#x1008FF16 "XF86AudioPrev")
              (#x1008FF17 "XF86AudioNext")
              (#x1008FF31 "XF86AudioPause")
              (otherwise
               (if (and (integerp keysym) (>= keysym #x21) (<= keysym #x7E))
                   (string (code-char keysym))
                   (format nil "0x~X" keysym))))))
      (push key-name parts)
      (format nil "~{~A~^+~}" (nreverse parts)))))

(defun %ordered-keymaps ()
  (let* ((global (find-keymap :global-wm))
         (maps (sort (remove global (list-keymaps)) #'string<
                     :key (lambda (km)
                            (let ((name (keymap-name km)))
                              (format nil "~A::~A"
                                      (when (symbol-package name)
                                        (package-name (symbol-package name)))
                                      (symbol-name name)))))))
    (if global (cons global maps) maps)))

(defun %chord-before-p (a b)
  (let ((ma (second a)) (mb (second b)))
    (cond ((eql ma mb) (< (third a) (third b)))
          ((eq ma :any) nil)
          ((eq mb :any) t)
          (t (< ma mb)))))

(defun %where-is-rows (command arg supplied-p keymaps defaults-p)
  (let* ((descriptor (gethash command *commands*))
         (hint (and descriptor (command-keybinding-hint descriptor)))
         (primary (when (stringp hint) (substitute #\+ #\- hint)))
         (preferred nil) (others nil))
    (dolist (map keymaps)
      (let ((km (if (typep map 'keymap-descriptor) map (find-keymap map))))
        (when km
          (let ((matches nil) (fallback nil))
            (maphash
             (lambda (key binding)
               (when (eq command (%resolve-name (car binding) *command-aliases*))
                 (let ((row (list (keymap-name km) (car key) (cdr key))))
                   (cond ((equal arg (cdr binding)) (push row matches))
                         ((not supplied-p) (push row fallback))))))
             (if defaults-p (keymap-default-bindings km) (keymap-bindings km)))
            ;; Only rank exact matches, within this map. A declaration never
            ;; creates a binding or promotes a different command argument.
            (setf matches (sort matches #'%chord-before-p))
            (when (and primary (cdr matches))
              (let ((row (find primary matches :test #'string-equal
                               :key (lambda (r) (format-key-chord (second r) (third r))))))
                (when row (setf matches (cons row (delete row matches :test #'eq))))))
            (setf preferred (nconc preferred matches)
                  others (nconc others (sort fallback #'%chord-before-p)))))))
    (nconc preferred others)))

(defstruct where-is-result arg supplied-p maps defaults-p rows chord)

(defun %where-is (command arg supplied-p maps defaults-p)
  ;; Avoid allocating a composite key on every render, including for misses.
  (let ((name (%resolve-name command *command-aliases*)))
    (dolist (entry (gethash name *where-is-cache*))
      (when (and (eq supplied-p (where-is-result-supplied-p entry))
                 (eq defaults-p (where-is-result-defaults-p entry))
                 (equal arg (where-is-result-arg entry))
                 (equal maps (where-is-result-maps entry)))
        (return-from %where-is entry)))
    (let* ((rows (%where-is-rows name arg supplied-p
                                 (if (eq maps :all) (%ordered-keymaps) maps) defaults-p))
           (first (car rows))
           (entry (make-where-is-result
                   :arg arg :supplied-p supplied-p :maps maps :defaults-p defaults-p
                   :rows rows :chord (when first (format-key-chord (second first) (third first))))))
      (push entry (gethash name *where-is-cache*))
      entry)))

(defun where-is (command &key (arg nil supplied-p) (keymaps :all) defaults-p)
  "Return shared read-only (KEYMAP-NAME MODS KEYSYM) rows for COMMAND.
Explicit ARG restricts results to EQUAL arguments. Omission prefers NIL then
includes all other arguments. KEYMAPS lists names or descriptors in priority
order (default :ALL, global WM first). Within each map prefer the declared
chord if it matches COMMAND and ARG. Remaining rows sort by modifiers (:ANY
last), then keysym. DEFAULTS-P ignores live overrides."
  (where-is-result-rows (%where-is command arg supplied-p keymaps defaults-p)))

(defun where-is-chord (command &key (arg nil supplied-p) (keymaps :all) defaults-p)
  "Return the cached read-only chord string of the first WHERE-IS row, or NIL."
  (where-is-result-chord (%where-is command arg supplied-p keymaps defaults-p)))

(defun lookup-key (keymap mods keysym)
  "Look up (MODS, KEYSYM) in KEYMAP. Checks exact (MODS . KEYSYM) first, then (:ANY . KEYSYM).
Returns (VALUES COMMAND ARG FOUND-P). Prefix chords return (VALUES :PREFIX SUB-KEYMAP T)."
  (let ((km (if (typep keymap 'keymap-descriptor)
                keymap
                (find-keymap keymap))))
    (when km
      (let ((pk (%pack-key-chord mods keysym)))
        (if pk
            (let ((fast (if (slot-boundp km 'fast-bindings)
                            (%keymap-fast-bindings km)
                            (%rebuild-fast-bindings km))))
              (multiple-value-bind (entry hit) (gethash pk fast)
                (if hit
                    (values (%resolve-name (car entry) *command-aliases*) (cdr entry) t)
                    (let ((any-pk (%pack-key-chord :any keysym)))
                      (if any-pk
                          (multiple-value-bind (any-entry any-hit) (gethash any-pk fast)
                            (if any-hit
                                (values (%resolve-name (car any-entry) *command-aliases*) (cdr any-entry) t)
                                (values nil nil nil)))
                          (values nil nil nil))))))
            (let ((tbl (keymap-bindings km)))
              (multiple-value-bind (entry hit) (gethash (cons mods keysym) tbl)
                (if hit
                    (values (%resolve-name (car entry) *command-aliases*) (cdr entry) t)
                    (multiple-value-bind (any-entry any-hit) (gethash (cons :any keysym) tbl)
                      (if any-hit
                          (values (%resolve-name (car any-entry) *command-aliases*) (cdr any-entry) t)
                          (values nil nil nil)))))))))))

(defun %install-defaults (km defaults)
  ;; Infer edits on instances created before the overrides slot existed.
  ;; An explicit unbind remains an override even if a default disappears
  ;; for a generation and is then restored.
  (let ((live (keymap-bindings km))
        (previous (keymap-default-bindings km))
        (overrides (%keymap-overrides km)))
    (maphash (lambda (key value)
               (unless (gethash key overrides)
                 (if (equal value (gethash key live))
                     (remhash key live)
                     (setf (gethash key overrides) t))))
             previous)
    (clrhash previous)
    (maphash (lambda (key value)
               (setf (gethash key previous) value)
               (unless (or (gethash key overrides) (gethash key live))
                 (setf (gethash key live) (cons (car value) (cdr value)))))
             defaults)
    (%rebuild-fast-bindings km)
    (%keymaps-changed)
    km))

(defmacro define-keymap (name docstring &body bindings)
  "Replace the named keymap defaults, retaining live edits. Entries are (MODS KEYSYM COMMAND &OPTIONAL ARG).
Use :PREFIX as COMMAND with a sub-keymap name as ARG for multi-key prefix chords."
  (check-type name symbol)
  (check-type docstring string)
  (let ((defaults (gensym "DEFAULTS")))
    `(let ((,defaults (make-hash-table :test #'equal)))
       ,@(loop for binding in bindings collect
               (destructuring-bind (mods keysym cmd &optional arg) binding
                 `(setf (gethash (cons ,mods (let ((ks ,keysym))
                                                (if (characterp ks) (char-code ks) ks)))
                                 ,defaults)
                        (cons ',cmd ,arg))))
       (%install-defaults (%register-keymap ',name ,docstring ',(current-source-pathname))
                          ,defaults))))

;;; ---------------------------------------------------------------------------
;;; Open CLOS Presentation & Inspection Generics (No Closed CONDs!)
;;; ---------------------------------------------------------------------------

(defgeneric present-object (object)
  (:documentation "Return (VALUES PRESENTATION-TYPE LABEL) for OBJECT, or (VALUES NIL NIL).
Specialize this generic on any class to make it a live clickable presentation."))

(defmethod present-object (object)
  (declare (ignore object))
  (values nil nil))

(defmethod present-object ((obj setting-descriptor))
  (values 'desktop-setting
          (format nil "#<SETTING ~S=~S>" (setting-name obj) (setting-value (setting-name obj)))))

(defmethod present-object ((obj protocol-descriptor))
  (values 'desktop-protocol
          (format nil "#<PROTOCOL ~A>" (protocol-name obj))))

(defmethod present-object ((obj application-descriptor))
  (values 'desktop-application
          (format nil "#<APP ~A>" (application-name obj))))

(defmethod present-object ((obj command-descriptor))
  (values 'desktop-command
          (format nil "#<COMMAND ~A>" (command-name obj))))

(defmethod present-object ((obj keymap-descriptor))
  (values 'presentation-object
          (format nil "#<KEYMAP ~A (~D bindings)>"
                  (keymap-name obj) (hash-table-count (keymap-bindings obj)))))

(defgeneric inspect-object (object pane)
  (:documentation "Render an interactive live inspection view of OBJECT into PANE.
Specialize this generic on any custom class to extend the Object Inspector live."))

;;; Base presentation types for the desktop
(define-presentation-type presentation-object (t)
  "Root presentation type for all inspectable desktop objects.")

(define-presentation-type desktop-window (presentation-object)
  "A managed native or foreign desktop window/surface.")

(define-presentation-type desktop-activity (presentation-object)
  "A named Genera-style Activity / workspace grouping windows.")

(define-presentation-type desktop-application (presentation-object)
  "A registered native Common Lisp desktop application.")

(define-presentation-type desktop-output (presentation-object)
  "A physical monitor or nested host output.")

(define-presentation-type desktop-setting (presentation-object)
  "A live typed desktop configuration setting.")

(define-presentation-type desktop-protocol (presentation-object)
  "A formal CLOS protocol registered via DEFINE-PROTOCOL.")

(define-presentation-type desktop-command (presentation-object)
  "A typed interactive command registered via DEFINE-COMMAND.")

(define-presentation-type worker-handle (presentation-object)
  "An isolated out-of-core SBCL worker image (Layer 2 isolation).")

(define-presentation-type worker-result (presentation-object)
  "A proxy presentation returned by an out-of-core SBCL worker image.")

;;; Core Desktop Settings
(define-setting :window-gap (integer 0 64) 12
  "Pixel gap between tiled windows and screen edges.")

(define-setting :focus-policy (member :click-to-focus :sloppy) :click-to-focus
  "How pointer interaction selects active Wayland surface keyboard focus.")

(define-setting :hud-height (integer 160 420) 240
  "Height in pixels of the bottom Presentation Listener & Inspector HUD.")

(define-setting :default-layout (member :master-stack :tiled :tabbed :monocle :floating) :master-stack
  "Active tiling layout mode for the workspace (:MASTER-STACK, :TILED, :TABBED, :MONOCLE, or :FLOATING).")

(define-setting :auto-float-dialogs boolean t
  "Automatically float transient Wayland child dialogs (file pickers, popups).")

(define-setting :terminal-command string "alacritty"
  "External Wayland terminal emulator binary (empty = auto-detect from $TERMINAL or $PATH).")

;;; ---------------------------------------------------------------------------
;;; Distro-Agnostic Executable & Terminal Resolution
;;; ---------------------------------------------------------------------------

(defparameter *candidate-terminals*
  '("alacritty" "foot" "kitty" "ghostty" "wezterm"
    "ptyxis" "konsole" "gnome-terminal" "xfce4-terminal" "xterm")
  "Ordered fallback list of terminal emulators searched on $PATH.")

(defun %executable-file-p (path-str)
  (and (stringp path-str)
       (> (length path-str) 0)
       (ignore-errors
         (let ((st (sb-posix:stat path-str)))
           (and (sb-posix:s-isreg (sb-posix:stat-mode st))
                (zerop (sb-posix:access path-str sb-posix:x-ok)))))))

(defun %split-colon-path (str)
  (let ((parts '())
        (start 0)
        (len (length str)))
    (loop for i from 0 to len do
      (when (or (= i len) (char= (char str i) #\:))
        (let ((seg (subseq str start i)))
          (when (> (length seg) 0)
            (push seg parts)))
        (setf start (1+ i))))
    (nreverse parts)))

(defun find-executable-in-path (name)
  "Return the full path to executable NAME on $PATH (or NAME itself if it contains #\\/), or NIL."
  (when (and (stringp name) (> (length name) 0))
    (if (find #\/ name)
        (when (%executable-file-p name) name)
        (let ((path-str (or (sb-ext:posix-getenv "PATH")
                            "/usr/local/bin:/usr/bin:/bin")))
          (dolist (dir (%split-colon-path path-str))
            (let* ((sep (if (char= (char dir (1- (length dir))) #\/) "" "/"))
                   (cand (concatenate 'string dir sep name)))
              (when (%executable-file-p cand)
                (return-from find-executable-in-path cand))))
          nil))))

(defun resolve-terminal-command ()
  "Resolve the external terminal emulator from :TERMINAL-COMMAND, $TERMINAL, or $PATH."
  (let ((configured (string-trim '(#\Space #\Tab #\Newline)
                                 (or (setting-value :terminal-command) ""))))
    (when (> (length configured) 0)
      (return-from resolve-terminal-command configured)))
  (let ((env-term (string-trim '(#\Space #\Tab #\Newline)
                               (or (sb-ext:posix-getenv "TERMINAL") ""))))
    (when (and (> (length env-term) 0) (find-executable-in-path env-term))
      (return-from resolve-terminal-command env-term)))
  (dolist (cand *candidate-terminals*)
    (when (find-executable-in-path cand)
      (return-from resolve-terminal-command cand)))
  nil)

(defun %basename-downcase (path-str)
  (let ((slash (position #\/ path-str :from-end t)))
    (string-downcase (if slash (subseq path-str (1+ slash)) path-str))))

(defun terminal-command-argv (&optional cmd-str)
  "Return an argv list to spawn the resolved external terminal (optionally running CMD-STR), or NIL."
  (let ((term (resolve-terminal-command)))
    (when term
      (if (and (stringp cmd-str) (> (length cmd-str) 0))
          (let ((base (%basename-downcase term)))
            (cond
              ((string= base "wezterm")
               (list term "start" "--" "/bin/sh" "-c" cmd-str))
              ((or (string= base "ptyxis") (string= base "gnome-terminal"))
               (list term "--" "/bin/sh" "-c" cmd-str))
              (t
               (list term "-e" "/bin/sh" "-c" cmd-str))))
          (list term)))))

