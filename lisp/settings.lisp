(in-package #:generix.settings)

;;; ---------------------------------------------------------------------------
;;; 1. Lisp-Native User Config Export & Load (~/.config/generix/config.lisp)
;;; ---------------------------------------------------------------------------

(define-setting :front-panel-auto-hide boolean nil
  "Reclaim the dock's work area. Touch the bottom edge or hold Super to reveal it.")
(define-setting :swipe-threshold (integer 8 1024) 80
  "Minimum accumulated touchpad swipe distance on the dominant axis.")
(define-setting :default-layout (member :bsp :tabbed :floating) :bsp
  "Tiling policy for the workspace.")
(define-setting :hover-peek-mode (member :xray-only :always :off) :xray-only
  "When to show automatic live object-inspection Hover Peek cards (:xray-only, :always, or :off).")
(define-setting :litho-show-wholine boolean nil
  "Show the 24px Genera mouse-documentation Wholine under the Litho Plinth (NIL = sleek 40px Plinth).")
(define-setting :show-window-titlebars boolean t
  "Show window titlebars and decorator bars at the top of windows (NIL hides titlebars globally).")
(define-setting :backdrop-shader (or null keyword) nil
  "Active CL->GLSL procedural desktop backdrop shader keyword (e.g. :litho-archival, :motif-woven-sheen, :aurora-wave, :cadr-blueprint), or NIL for classic canvas backdrop.")

;; Normalize legacy values at the public SETF place before validation. The
;; registry, its observers and the Studio all see the canonical three choices.
(defsetf setting-value (name &rest options) (value)
  `(funcall #'(setf setting-value)
            (if (eq ,name :default-layout) (generix.tier1:normalize-layout-mode ,value) ,value)
            ,name ,@options))

(let ((value (setting-value :default-layout)))
  (unless (eq value (generix.tier1:normalize-layout-mode value))
    (setf (setting-value :default-layout :by (setting-modified-by (find-setting :default-layout))) value)))

(defvar *auto-save-config-p* nil
  "When true, automatically persist live changes alongside existing user Lisp.")

(defvar *suppress-config-autosave* nil
  "Bound dynamically to T while loading user config to avoid redundant save loops.")

(defun settings-default-config-path ()
  (merge-pathnames ".config/generix/config.lisp" (user-homedir-pathname)))

(defun %sorted-keymap-entries (km)
  "Return a deterministic list of ((MODS . KEYSYM) . (CMD . ARG)) sorted by command name."
  (let ((entries '()))
    (when km
      (maphash (lambda (k v) (push (cons k v) entries)) (keymap-bindings km)))
    (sort entries #'string<
          :key (lambda (pair)
                 (format nil "~A|~A"
                         (symbol-name (cadr pair))
                         (format-key-chord (caar pair) (cdar pair)))))))

(defun %sorted-keymap-table (tbl)
  (let ((entries '()))
    (when tbl
      (maphash (lambda (k v) (push (cons k v) entries)) tbl))
    (sort entries #'string<
          :key (lambda (pair)
                 (format nil "~A|~A"
                         (symbol-name (cadr pair))
                         (format-key-chord (caar pair) (cdar pair)))))))

(defun %config-sibling (path suffix type)
  (make-pathname :name (concatenate 'string (pathname-name path) suffix)
                 :type type :defaults path))

(defun %file-text (path)
  (when (probe-file path) (uiop:read-file-string path)))

(defun %write-config (path &optional (expected nil automatic))
  (let ((pn (merge-pathnames path)))
    (ensure-directories-exist pn)
    (uiop:with-temporary-file (:stream out :pathname tmp :direction :output
                               :directory (uiop:pathname-directory-pathname pn))
      (format out ";;; Generix settings snapshot. Once loaded, edits are saved separately.~%~%")
      (format out "(in-package #:generix.session)~%~%")
      (format out ";;; --- Live Desktop Settings ---~%")
      (dolist (s (sort (copy-list (list-settings)) #'string< :key (lambda (d) (symbol-name (setting-name d)))))
        (let ((sname (setting-name s)))
          (format out "(setf (setting-value ~S :by :config) ~S)~%"
                  sname (setting-value sname))))
      (let* ((session (and (boundp 'generix.session:*active-session*) generix.session:*active-session*))
             (eng (and session (generix.session:session-engine session))))
        (when eng
          (format out "(when *active-session* (generix.tier1::apply-activity-config (session-engine *active-session*) '~S))~%"
                  (generix.tier1::activity-config-records eng))))
      (format out "~%;;; --- Active Workspace Layout ---~%")
      (format out "(when (and (boundp '*active-session*) *active-session*)~%")
      (format out "  (let ((eng (session-engine *active-session*)))~%")
      (format out "    (when eng~%")
      (format out "      (invoke-command 'switch-layout-mode ~S))))~%"
              (let ((sess-pkg (find-package :generix.session)))
                (or (when sess-pkg
                      (let* ((sym (find-symbol "*ACTIVE-SESSION*" sess-pkg))
                             (sess (and sym (boundp sym) (symbol-value sym)))
                             (efn (find-symbol "SESSION-ENGINE" sess-pkg))
                             (eng (and sess efn (fboundp efn) (funcall efn sess))))
                        (when eng (engine-layout-mode eng))))
                    (setting-value :default-layout)
                    :bsp)))
      (format out "~%;;; --- Global WM Keymap Overrides (:global-wm delta vs defaults) ---~%")
      (let ((km (find-keymap :global-wm)))
        (when km
          (let ((cur (keymap-bindings km))
                (defs (keymap-default-bindings km)))
            ;; 1) Unbinds: chords present in defaults but removed by the user
            (dolist (pair (%sorted-keymap-table defs))
              (let ((k (car pair)))
                (unless (nth-value 1 (gethash k cur))
                  (let* ((mods (car k))
                         (ks (cdr k))
                         (chord (format-key-chord mods ks)))
                    (format out "(unbind-key :global-wm ~A #x~X) ; removed ~A~%"
                            (if (integerp mods) (format nil "#x~X" mods) (prin1-to-string mods))
                            ks chord)))))
            ;; 2) Added or modified chords vs defaults
            (dolist (pair (%sorted-keymap-entries km))
              (let* ((k (car pair))
                     (v (cdr pair))
                     (def-v (gethash k defs)))
                (unless (and def-v (equal v def-v))
                  (let* ((mods (car k))
                         (ks (cdr k))
                         (cmd (car v))
                         (*package* (find-package :generix.session))
                         (arg (cdr v))
                         (chord (format-key-chord mods ks)))
                    (format out "(bind-key :global-wm ~A #x~X '~S ~S) ; ~A~%"
                            (if (integerp mods) (format nil "#x~X" mods) (prin1-to-string mods))
                            ks
                            cmd
                            arg
                            chord))))))))
      (close out)
      (let ((text (when automatic (uiop:read-file-string tmp))))
        (when (and automatic (not (equal expected (%file-text pn))))
          (error "~A changed during save" pn))
        (uiop:rename-file-overwriting-target tmp pn)
        (values pn text)))))

(defun export-user-config (&optional (path (%config-sibling (settings-default-config-path) "-export" "lisp")))
  "Export a standalone Lisp snapshot to PATH, defaulting to config-export.lisp.
Replaces the destination. Global keybindings are deltas against the defaults."
  (values (%write-config path)))

(defvar *incomplete-config-paths* (make-hash-table :test #'equal)
  "Paths protected against automatic export until a clean reload, including across hot reloads.")

(defvar *config-baselines* (make-hash-table :test #'equal)
  "Live settings after evaluating each source file, before applying Studio edits.")
(defvar *fresh-config-text* (make-hash-table :test #'equal)
  "Exact snapshots created for missing configurations in this session only.")
(defvar *loaded-settings-text* (make-hash-table :test #'equal)
  "Last read or written generated data, to detect concurrent edits.")

(defun %settings-file (path)
  (%config-sibling path ".settings" "sexp"))

(defun %config-engine ()
  (and (boundp 'generix.session:*active-session*) generix.session:*active-session*
       (generix.session:session-engine generix.session:*active-session*)))

(defun %config-values ()
  (let ((values (make-hash-table :test #'equal))
        (engine (%config-engine))
        (wm (find-keymap :global-wm)))
    (dolist (setting (list-settings))
      (let ((name (setting-name setting)))
        (setf (gethash (list :setting name) values) (setting-value name))))
    (when engine
      (setf (gethash '(:activities) values) (generix.tier1::activity-config-records engine)
            (gethash '(:layout) values) (engine-layout-mode engine)))
    (when wm
      (maphash (lambda (key binding)
                 (setf (gethash (list :key (car key) (cdr key)) values) binding))
               (keymap-bindings wm)))
    values))

(defun %same-config-value (a b)
  (or (equal a b)
      (and (simple-vector-p a) (simple-vector-p b) (= (length a) (length b))
           (every #'%same-config-value a b))))

(defun %config-delta (baseline)
  ;; Missing bindings have value NIL, including brand new and removed chords.
  (let ((live (%config-values)))
    (maphash (lambda (key value)
               (declare (ignore value))
               (when (and (eq (first key) :key) (not (gethash key live)))
                 (setf (gethash key live) nil)))
             baseline)
    (loop for key being the hash-keys of live using (hash-value value)
          for old = (gethash key baseline)
          unless (%same-config-value old value) collect (list key old value))))

(defun %apply-config-change (key value)
  (ecase (first key)
    (:setting (setf (setting-value (second key) :by :config) value))
    (:key (destructuring-bind (kind mods ks) key
            (declare (ignore kind))
            (if value
                (bind-key :global-wm mods ks (car value) (cdr value))
                (unbind-key :global-wm mods ks))))
    (:activities (generix.tier1::apply-activity-config (%config-engine) value))
    (:layout (invoke-command 'generix.session:switch-layout-mode value))))

(defun %read-settings-data (text)
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
      ;; Accept ordinary vectors, characters and pathnames, never #S, #. or cycles.
      (make-dispatch-macro-character #\#)
      (dolist (c '(#\( #\P #\\))
        (set-dispatch-macro-character #\# c (get-dispatch-macro-character #\# c nil)))
      (with-input-from-string (in text)
        (destructuring-bind (tag version rows) (read in)
          (unless (and (eq tag :generix-settings) (eql version 1)
                       (eq in (read in nil in)))
            (error "Unexpected settings data"))
          (dolist (row rows)
            (destructuring-bind (key old new) row
              (unless
                  (ecase (first key)
                    (:setting
                     (let ((d (find-setting (second key))))
                       (and d (= 2 (length key)) (typep new (setting-value-type d)))))
                    (:key (and (= 3 (length key)) (typep (second key) '(or integer (eql :any)))
                               (integerp (third key))
                               (every (lambda (v) (or (null v) (and (consp v) (symbolp (car v)))))
                                      (list old new))))
                    (:layout (and (equal key '(:layout)) (member new '(:bsp :tabbed :floating))))
                    (:activities (and (equal key '(:activities)) (listp new)
                                      (every (lambda (v) (and (= 3 (length v)) (keywordp (second v)))) new))))
                (error "Invalid settings data for ~S" key))))
          rows)))))

(defun %load-settings-data (pn)
  (let* ((baseline (%config-values))
         (path (%settings-file pn))
         (text (%file-text path)))
    (when text
      (loop for (key old new) in (%read-settings-data text)
            for live = (gethash key baseline)
            do (cond ((%same-config-value live old) (%apply-config-change key new))
                     ;; A hot reload may see the previously applied edit.
                     ((%same-config-value live new) (setf (gethash key baseline) old))
                     (t (format *error-output*
                                "~&[generix] ~A changed in source, skipping saved edit.~%" key)))))
    (setf (gethash pn *config-baselines*) baseline
          (gethash path *loaded-settings-text*) text)
    (remhash pn *fresh-config-text*)))

(defun %save-settings-data (pn baseline)
  (let ((path (%settings-file pn)))
    (uiop:with-temporary-file (:stream out :pathname tmp :direction :output
                               :directory (uiop:pathname-directory-pathname path))
      (with-standard-io-syntax
        (write (list :generix-settings 1 (%config-delta baseline)) :stream out)
        (terpri out))
      (close out)
      (unless (equal (%file-text path) (gethash path *loaded-settings-text*))
        (error "~A changed on disk, reload before saving" path))
      (let ((text (uiop:read-file-string tmp)))
        (%read-settings-data text)
        (uiop:rename-file-overwriting-target tmp path)
        (setf (gethash path *loaded-settings-text*) text)))
    path))

(defun auto-save-user-config (&optional (path (settings-default-config-path)))
  "Save Studio changes as conditional data beside a successfully loaded PATH.
A fresh install writes a Lisp snapshot until the first load or external edit.
Never infer permission to overwrite a file from a generated header."
  (let ((pn (merge-pathnames path)))
    (when (and *auto-save-config-p* (not *suppress-config-autosave*)
               (not (gethash pn *incomplete-config-paths*)))
      (handler-case
          (let ((baseline (gethash pn *config-baselines*))
                (fresh (gethash pn *fresh-config-text*)))
            (cond ((and (not (probe-file (%settings-file pn)))
                        (if fresh (equal fresh (%file-text pn))
                            (and (null baseline) (not (probe-file pn)))))
                   (setf (gethash pn *fresh-config-text*) (nth-value 1 (%write-config pn fresh))
                         (gethash pn *config-baselines*) (%config-values))
                   pn)
                  (baseline (%save-settings-data pn baseline))
                  (t (error "Load ~A before saving changes" pn))))
        (error (c) (format *error-output* "~&[generix] Cannot autosave: ~A~%" c) nil)))))

(setf *setting-change-hook*
      (lambda (name new-val by)
        (declare (ignore name new-val by))
        (auto-save-user-config)))

(defun load-user-config (&optional (path (settings-default-config-path)))
  "Evaluate trusted Lisp source once per form, then restore saved Studio edits.
A saved edit applies only while its original setting or binding still matches.
Return T for a complete load, NIL for a missing or incomplete file, and
the number of errors as a second value. Earlier side effects remain in
place. Automatic saves to an incomplete file require a successful reload."
  (let ((pn (merge-pathnames path))
        (*suppress-config-autosave* t)
        (*package* (or (find-package :generix.session) (find-package :cl-user)))
        (*readtable* *readtable*)
        (errors 0)
        (index 1))
    (flet ((report-error (phase condition)
             (incf errors)
             (format *error-output*
                     "~&[generix] Warning loading ~A (~A, form ~D): ~A~%  Autosave disabled for this file until a clean reload.~%"
                     pn phase index condition)))
      ;; Protect before opening so an I/O error or nonlocal exit also fails safe.
      (let ((protected (gethash pn *incomplete-config-paths*)))
        (setf (gethash pn *incomplete-config-paths*) t)
        (handler-case
            (with-open-file (input pn :if-does-not-exist nil)
              (unless input
                (when protected
                  (error "Previously incomplete configuration is missing"))
                (remhash pn *incomplete-config-paths*)
                (return-from load-user-config (values nil 0)))
              (let ((*load-pathname* pn)
                    (*load-truename* (truename input))
                    (eof (gensym)))
                ;; Interleave READ and EVAL so IN-PACKAGE and reader changes
                ;; apply to subsequent forms. Never guess where to resume READ.
                (loop
                  (let ((form (read input nil eof)))
                    (when (eq form eof) (return))
                    (handler-case (eval form)
                      (error (c) (report-error "evaluating" c)))
                    (incf index)))))
          (error (c) (report-error "reading" c))))
      (when (zerop errors)
        (handler-case (%load-settings-data pn)
          (error (c) (report-error (format nil "reading ~A" (%settings-file pn)) c))))
      (when (zerop errors)
        (remhash pn *incomplete-config-paths*))
      (values (zerop errors) errors))))

;;; ---------------------------------------------------------------------------
;;; 2. WM Settings & Keybinding Studio Application (WM-SETTINGS-APP)
;;; ---------------------------------------------------------------------------

(defun %modifier-keysym-p (ks)
  "Return T for bare XKB modifier keysyms (Shift, Control, Caps, Alt, Super, Hyper)."
  (and (integerp ks) (>= ks #xFFE1) (<= ks #xFFEE)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(settings-pending-power-action)))

(defclass wm-settings-app (ui-window-app)
  ((tab            :initform :keybinds  :accessor settings-app-tab)         ;; :keybinds | :settings
   (keymap-name    :initform :global-wm :accessor settings-app-keymap-name)
   (filter         :initform ""         :accessor settings-app-filter)
   (capturing-p    :initform nil        :accessor settings-capturing-p)
   (capture-target :initform nil        :accessor settings-capture-target)  ;; (KM-NAME OLD-MODS OLD-KS CMD ARG)
   (pending-power  :initform nil        :accessor settings-pending-power-action
                   :documentation "Currently armed 2-step power action (:SUSPEND/:HIBERNATE/:REBOOT/:POWEROFF/:LOGOUT) awaiting confirmation, or NIL.")
   (status         :initform "Click [REBIND] to capture a new chord live, or switch to [SETTINGS]."
                   :accessor settings-app-status)
   (tabs :initform nil :accessor studio-tabs)
   (input :accessor studio-filter)
   (capture-prompt :accessor studio-capture-prompt)
   (keymap-bar :accessor studio-keymap-bar)
   (key-scroll :accessor studio-key-scroll)
   (settings-scroll :accessor studio-settings-scroll)
   (settings-rows :initform nil :accessor studio-settings-rows)
   (ip-widgets :initform nil :accessor studio-ip-widgets)
   (ip-cache :initform nil :accessor studio-ip-cache)
   (status-label :accessor studio-status-label)
   (keymap-snapshot :initform nil :accessor studio-keymaps)
   (binding-snapshot :initform nil :accessor studio-bindings)
   (binding-map :initform nil :accessor studio-binding-map)
   (rows-dirty :initform t :accessor studio-rows-dirty-p))
  (:documentation "Interactive WM Settings & Keybinding Studio with press-to-rebind capture, Input & Power controls, and Lisp config export."))

(setf (documentation 'settings-pending-power-action 'function)
      "Return the pending 2-step session power action keyword armed in Settings Studio, or NIL.")

(defmethod app-title ((app wm-settings-app))
  (if (eq (settings-app-tab app) :keybinds)
      (format nil "Settings & Keybinds :: ~S" (settings-app-keymap-name app))
      "Settings & Keybinds :: Live Settings"))

(defun %filtered-keymap-entries (app entries)
  (let ((q (string-downcase (string-trim '(#\Space) (settings-app-filter app)))))
    (if (zerop (length q))
        entries
        (remove-if-not
         (lambda (pair)
           (let* ((chord (string-downcase (format-key-chord (caar pair) (cdar pair))))
                  (cmd (string-downcase (symbol-name (cadr pair))))
                  (cdesc (find-command (cadr pair)))
                  (doc (if cdesc (string-downcase (command-documentation cdesc)) "")))
             (or (search q chord) (search q cmd) (search q doc))))
         entries))))

(defun %complete-rebind-capture (app new-mods new-ks)
  (destructuring-bind (km-name old-mods old-ks cmd arg) (settings-capture-target app)
    (let ((clean-mods (logand new-mods #x4D))
          (old-str (format-key-chord old-mods old-ks)))
      (let ((new-str (format-key-chord clean-mods new-ks)))
        (unbind-key km-name old-mods old-ks)
        (bind-key km-name clean-mods new-ks cmd arg)
        (auto-save-user-config)
        (setf (settings-capturing-p app) nil
              (settings-capture-target app) nil
              (settings-app-status app)
              (format nil "REBOUND ~A in ~S: ~A -> ~A (live & saved!)"
                      cmd km-name old-str new-str))))))

(defun %ordered-keymaps ()
  (let* ((all (list-keymaps))
         (g (find :global-wm all :key #'keymap-name)))
    (if g
        (cons g (sort (remove g all) #'string< :key (lambda (k) (symbol-name (keymap-name k)))))
        (sort (copy-list all) #'string< :key (lambda (k) (symbol-name (keymap-name k)))))))

(defun %short-keymap-label (kname)
  (let ((s (symbol-name kname)))
    (cond
      ((string= s "GLOBAL-WM") "GLOBAL-WM")
      ((and (>= (length s) 7) (string= (subseq s 0 7) "EDITOR-"))
       (concatenate 'string "ED:" (subseq s 7)))
      (t s))))

;;; Keep the exported model accessors usable from the Listener as well as from
;;; widgets. The equality checks also break the two-way notification cycle.
(defclass studio-tab-view (ui-tab-view)
  ((app :initarg :app :reader studio-app)))
(defclass studio-filter-input (ui-text-input)
  ((app :initarg :app :reader studio-app)))

(defmethod (setf ui-selected-index) :after (index (tabs studio-tab-view))
  (let ((app (studio-app tabs)) (tab (if (zerop index) :keybinds :settings)))
    (unless (eq tab (settings-app-tab app)) (setf (settings-app-tab app) tab))))

(defmethod (setf settings-app-tab) :after (tab (app wm-settings-app))
  (when (studio-tabs app)
    (let ((index (if (eq tab :keybinds) 0 1)))
      (unless (= index (ui-selected-index (studio-tabs app)))
        (setf (ui-selected-index (studio-tabs app)) index))
      (if (zerop index)
          (progn (setf (ui-scroll-y (studio-key-scroll app)) 0)
                 (ui-focus (ui-app-root app) (studio-filter app)))
          (setf (settings-capturing-p app) nil (settings-capture-target app) nil
                (ui-scroll-y (studio-settings-scroll app)) 0)))))

(defmethod (setf ui-value) :after (text (input studio-filter-input))
  (unless (string= text (settings-app-filter (studio-app input)))
    (setf (settings-app-filter (studio-app input)) text)))

(defun invalidate-binding-rows (app)
  (setf (studio-rows-dirty-p app) t)
  (when (studio-tabs app)
    (setf (ui-scroll-y (studio-key-scroll app)) 0)))

(defmethod (setf settings-app-filter) :after (text (app wm-settings-app))
  (when (studio-tabs app)
    (unless (string= text (ui-value (studio-filter app)))
      (setf (ui-value (studio-filter app)) text)
      ;; The public setter replaces the query; further typing appends to it.
      (ui-handle-key (studio-filter app) 0 #xff57 0 +hal-key-pressed+)))
  (invalidate-binding-rows app))

(defmethod (setf settings-app-keymap-name) :after (name (app wm-settings-app))
  (declare (ignore name))
  (setf (studio-keymaps app) nil)
  (invalidate-binding-rows app))

(defmethod (setf settings-app-status) :after (status (app wm-settings-app))
  (when (studio-tabs app) (setf (ui-label-text (studio-status-label app)) status)))

(defun sync-capture-prompt (app)
  (let* ((prompt (studio-capture-prompt app)) (field-row (ui-parent (studio-filter app)))
         (active (settings-capturing-p app)) (target (settings-capture-target app)))
    (when active
      (setf (ui-label-text prompt)
            (if target
                (destructuring-bind (map mods ks cmd arg) target
                  (declare (ignore map arg))
                  (format nil "New chord for ~A (was ~A).  Esc cancels." cmd (format-key-chord mods ks)))
                "Press a new chord.  Esc cancels.")))
    (setf (ui-visible-p field-row) (not active) (ui-visible-p prompt) active)))

(defmethod (setf settings-capturing-p) :after (active (app wm-settings-app))
  (declare (ignore active))
  (when (studio-tabs app) (sync-capture-prompt app)))

(defmethod (setf settings-capture-target) :after (target (app wm-settings-app))
  (declare (ignore target))
  (when (and (studio-tabs app) (settings-capturing-p app)) (sync-capture-prompt app)))

(defun studio-button (label object action &key id)
  (make-instance 'ui-button :label label :object object :id id
                 :action (lambda (button) (declare (ignore button)) (funcall action))))

(defun binding-row (app map-name pair)
  (destructuring-bind ((mods . ks) cmd . arg) pair
    (let ((chord (format-key-chord mods ks))
          (desc (find-command cmd))
          (label (format nil "~(~A~)~@[ ~S~]" cmd arg)))
      (make-instance 'ui-hstack :padding 0 :gap 3 :children
        (list (make-instance 'ui-label :label chord :min-w 120)
              (studio-button "Rebind" pair
                (lambda ()
                  (setf (settings-capture-target app) (list map-name mods ks cmd arg)
                        (settings-capturing-p app) t
                        (settings-app-status app)
                        (format nil "Press a new chord for ~A (~A), or Escape to cancel." cmd chord)))
                :id :rebind)
              (studio-button "Unbind" pair
                (lambda ()
                  (unbind-key map-name mods ks)
                  (auto-save-user-config)
                  (setf (settings-app-status app)
                        (format nil "Unbound ~A (~A) from ~S" chord cmd map-name)))
                :id :unbind)
              (if desc (make-instance 'ui-presentation-chip :label label :object desc :weight 1)
                  (make-instance 'ui-label :label label)))))))

(defun refresh-bindings (app)
  (let* ((name (settings-app-keymap-name app)) (km (find-keymap name))
         (table (and km (keymap-bindings km))) (snapshot (studio-bindings app)))
    ;; Compare the live map before sorting. A Listener rebind can change a
    ;; command without changing the hash-table count.
    (unless (and (eq km (studio-binding-map app))
                 (= (length snapshot) (if table (hash-table-count table) 0))
                 (every (lambda (pair) (equal (cdr pair) (gethash (car pair) table))) snapshot))
      (setf (studio-binding-map app) km
            (studio-bindings app) (%sorted-keymap-entries km)
            (studio-rows-dirty-p app) t))
    (when (studio-rows-dirty-p app)
      (let ((matches (%filtered-keymap-entries app (studio-bindings app))))
        (ui-rebuild-children (first (ui-children (studio-key-scroll app)))
          (if matches (mapcar (lambda (pair) (binding-row app name pair)) matches)
              (list (make-instance 'ui-label :label "No matching bindings in this keymap.")))))
      (setf (studio-rows-dirty-p app) nil))))

(defun keymap-chip (app km)
  (let ((name (keymap-name km)))
    (make-instance 'ui-presentation-chip :object km :label (%short-keymap-label name)
      :latched (eq name (settings-app-keymap-name app))
      :action (lambda (node)
                (setf (settings-app-keymap-name app) name
                      (settings-app-status app)
                      (format nil "Viewing ~S (~D bindings)" name
                              (hash-table-count (keymap-bindings (ui-object node)))))
                (ui-focus (ui-app-root app) (studio-filter app))))))

(defun refresh-keymaps (app)
  (let ((maps (%ordered-keymaps)))
    (unless (equal maps (studio-keymaps app))
      (setf (studio-keymaps app) maps)
      (ui-rebuild-children (studio-keymap-bar app)
        (loop for group on maps by (lambda (tail) (nthcdr 4 tail))
              collect (make-instance 'ui-hstack :padding 0 :gap 3 :children
                        (loop for km in group repeat 4 collect (keymap-chip app km))))))))

(defparameter *xkb-presets*
  '(("Default" . "") ("Caps to Ctrl" . "ctrl:nocaps") ("Swap Caps/Ctrl" . "ctrl:swapcaps")
    ("Swap Caps/Esc" . "caps:swapescape") ("Caps to Esc" . "caps:escape")))

(defparameter *xkb-layout-presets*
  '(("Default" "" :ip-layout-default)
    ("us" "us" :ip-layout-us)
    ("gb" "gb" :ip-layout-gb)
    ("de" "de" :ip-layout-de)
    ("fr" "fr" :ip-layout-fr)))

(defparameter *xkb-variant-presets*
  '(("Default" "" :ip-variant-default)
    ("colemak" "colemak" :ip-variant-colemak)
    ("dvorak" "dvorak" :ip-variant-dvorak)))

(defparameter *caps-remap-presets*
  '(("Default" "" :ip-caps-default)
    ("Caps -> Ctrl" "ctrl:nocaps" :ip-caps-ctrl)
    ("Swap Caps/Esc" "caps:swapescape" :ip-caps-swapesc)
    ("Caps -> Esc" "caps:escape" :ip-caps-esc)))

(defun %power-action-label (action)
  (case action
    (:lock "Lock Screen")
    (:suspend "Suspend")
    (:hibernate "Hibernate")
    (:reboot "Reboot")
    (:poweroff "Power Off")
    (:logout "Log Out")
    (otherwise (string-capitalize (symbol-name action)))))

(defun %invoke-session-power (action)
  "Invoke GENERIX.SESSION:TRIGGER-SESSION-POWER at runtime (settings loads before session)."
  (let* ((pkg (find-package :generix.session))
         (fn (and pkg (find-symbol "TRIGGER-SESSION-POWER" pkg))))
    (if (and fn (fboundp fn))
        (funcall fn action)
        (values nil "Session power controller unavailable."))))

(defun %safe-setting-value (name default)
  (if (find-setting name)
      (setting-value name)
      default))

(defun %arm-power-action (app action)
  (setf (settings-pending-power-action app) action
        (settings-app-status app)
        (format nil "Confirm ~A below or click Cancel." (%power-action-label action)))
  (%sync-power-confirm-bar app))

(defun %clear-power-action (app &optional cancelled-p)
  (let ((prev (settings-pending-power-action app)))
    (setf (settings-pending-power-action app) nil)
    (when (and cancelled-p prev)
      (setf (settings-app-status app)
            (format nil "Cancelled ~A." (%power-action-label prev))))
    (%sync-power-confirm-bar app)))

(defun %confirm-power-action (app)
  (let ((action (settings-pending-power-action app)))
    (when action
      (setf (settings-pending-power-action app) nil)
      (%sync-power-confirm-bar app)
      (multiple-value-bind (ok msg) (%invoke-session-power action)
        (setf (settings-app-status app)
              (or msg (format nil "~A: ~:[failed~;ok~]" (%power-action-label action) ok)))))))

(defun %sync-power-confirm-bar (app)
  (let ((w (studio-ip-widgets app)))
    (when w
      (let* ((pending (settings-pending-power-action app))
             (bar (getf w :confirm-bar))
             (lbl (getf w :confirm-label))
             (btn (getf w :confirm-btn)))
        (when pending
          (let ((name (%power-action-label pending)))
            (setf (ui-label-text lbl) (format nil "Confirm ~A?" name)
                  (ui-label-text btn) (format nil "Confirm ~A" name))))
        (setf (ui-visible-p bar) (not (null pending)))))))

(defun %build-input-power-panel (app)
  "Construct the dedicated Input & Power control panel for Settings Studio."
  (let* (;; --- Touchpad ---
         (tap-toggle (make-instance 'ui-toggle :id :ip-touchpad-tap :label "Tap-to-Click"
                       :action (lambda (n) (write-studio-setting app :touchpad-tap-to-click (ui-value n)))))
         (nat-toggle (make-instance 'ui-toggle :id :ip-touchpad-natural-scroll :label "Natural Scroll"
                       :action (lambda (n) (write-studio-setting app :touchpad-natural-scroll (ui-value n)))))
         (dwt-toggle (make-instance 'ui-toggle :id :ip-touchpad-dwt :label "Disable While Typing"
                       :action (lambda (n) (write-studio-setting app :touchpad-dwt (ui-value n)))))
         ;; --- Pointer ---
         (speed-slider (make-instance 'ui-slider :id :ip-pointer-accel-speed :min -100 :max 100 :min-w 150
                         :action (lambda (n) (write-studio-setting app :pointer-accel-speed (ui-value n)))))
         (speed-label (make-instance 'ui-label :id :ip-pointer-speed-label :label "0% (0.00)" :min-w 90))
         (accel-adaptive (make-instance 'ui-button :id :ip-accel-adaptive :label "Adaptive"
                           :action (lambda (n) (declare (ignore n))
                                     (write-studio-setting app :pointer-accel-profile :adaptive))))
         (accel-flat (make-instance 'ui-button :id :ip-accel-flat :label "Flat"
                       :action (lambda (n) (declare (ignore n))
                                 (write-studio-setting app :pointer-accel-profile :flat))))
         (left-toggle (make-instance 'ui-toggle :id :ip-pointer-left-handed :label "Left-Handed"
                        :action (lambda (n) (write-studio-setting app :pointer-left-handed (ui-value n)))))
         ;; --- Keyboard ---
         (layout-input (make-instance 'ui-text-input :id :ip-xkb-layout :value "" :min-w 72
                         :action (lambda (n)
                                   (write-studio-setting app :xkb-layout
                                     (string-trim '(#\Space #\Tab) (ui-value n))))))
         (variant-input (make-instance 'ui-text-input :id :ip-xkb-variant :value "" :min-w 96
                          :action (lambda (n)
                                    (write-studio-setting app :xkb-variant
                                      (string-trim '(#\Space #\Tab) (ui-value n))))))
         (layout-btns
           (loop for (lbl val wid) in *xkb-layout-presets*
                 collect (let ((v val))
                           (cons v (make-instance 'ui-button :id wid :label lbl
                                     :action (lambda (n) (declare (ignore n))
                                               (write-studio-setting app :xkb-layout v)))))))
         (variant-btns
           (loop for (lbl val wid) in *xkb-variant-presets*
                 collect (let ((v val))
                           (cons v (make-instance 'ui-button :id wid :label lbl
                                     :action (lambda (n) (declare (ignore n))
                                               (write-studio-setting app :xkb-variant v)))))))
         (caps-btns
           (loop for (lbl val wid) in *caps-remap-presets*
                 collect (let ((v val))
                           (cons v (make-instance 'ui-button :id wid :label lbl
                                     :action (lambda (n) (declare (ignore n))
                                               (write-studio-setting app :xkb-options v)))))))
         (apply-xkb-btn (studio-button "Apply" :ip-xkb-apply
                          (lambda ()
                            (write-studio-setting app :xkb-layout
                              (string-trim '(#\Space #\Tab) (ui-value layout-input)))
                            (write-studio-setting app :xkb-variant
                              (string-trim '(#\Space #\Tab) (ui-value variant-input))))
                          :id :ip-xkb-apply))
         (rate-slider (make-instance 'ui-slider :id :ip-kb-repeat-rate :min 5 :max 120 :min-w 120
                        :action (lambda (n) (write-studio-setting app :keyboard-repeat-rate (ui-value n)))))
         (rate-label (make-instance 'ui-label :id :ip-kb-repeat-rate-label :label "35 Hz" :min-w 56))
         (delay-slider (make-instance 'ui-slider :id :ip-kb-repeat-delay :min 100 :max 1500 :min-w 120
                         :action (lambda (n) (write-studio-setting app :keyboard-repeat-delay (ui-value n)))))
         (delay-label (make-instance 'ui-label :id :ip-kb-repeat-delay-label :label "250 ms" :min-w 64))
         ;; --- Session & Power ---
         (lock-btn (studio-button "Lock Screen (Super+L)" :ip-power-lock
                     (lambda ()
                       (%clear-power-action app nil)
                       (multiple-value-bind (ok msg) (%invoke-session-power :lock)
                         (setf (settings-app-status app)
                               (or msg (if ok "Session locked." "Lock failed.")))))
                     :id :ip-power-lock))
         (suspend-btn (studio-button "Suspend" :ip-power-suspend
                        (lambda () (%arm-power-action app :suspend)) :id :ip-power-suspend))
         (hibernate-btn (studio-button "Hibernate" :ip-power-hibernate
                          (lambda () (%arm-power-action app :hibernate)) :id :ip-power-hibernate))
         (reboot-btn (studio-button "Reboot" :ip-power-reboot
                       (lambda () (%arm-power-action app :reboot)) :id :ip-power-reboot))
         (poweroff-btn (studio-button "Power Off" :ip-power-poweroff
                         (lambda () (%arm-power-action app :poweroff)) :id :ip-power-poweroff))
         (logout-btn (studio-button "Log Out" :ip-power-logout
                       (lambda () (%arm-power-action app :logout)) :id :ip-power-logout))
         (confirm-label (make-instance 'ui-label :id :ip-power-confirm-label :label "Confirm action?"))
         (confirm-btn (make-instance 'ui-button :id :ip-power-confirm :label "Confirm" :primary t
                        :action (lambda (n) (declare (ignore n)) (%confirm-power-action app))))
         (cancel-btn (studio-button "Cancel" :ip-power-cancel
                       (lambda () (%clear-power-action app t)) :id :ip-power-cancel))
         (confirm-bar (make-instance 'ui-hstack :id :ip-power-confirm-bar :padding 2 :gap 6 :visible-p nil
                        :children (list confirm-label confirm-btn cancel-btn)))
         (panel
           (make-instance 'ui-vstack :id :input-power-panel :align :start :padding 4 :gap 4
             :children
             (list
               (make-instance 'ui-label :label "Input & Power" :color-role :accent)
               ;; Touchpad
               (make-instance 'ui-hstack :padding 0 :gap 6
                 :children (list (make-instance 'ui-label :label "Touchpad" :min-w 92 :color-role :muted)
                                 tap-toggle nat-toggle dwt-toggle))
               ;; Pointer
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (list (make-instance 'ui-label :label "Pointer Speed" :min-w 92 :color-role :muted)
                                 (studio-button "-10" :ip-speed-dec
                                   (lambda () (write-studio-setting app :pointer-accel-speed
                                                (max -100 (- (%safe-setting-value :pointer-accel-speed 0) 10)))))
                                 speed-slider
                                 (studio-button "+10" :ip-speed-inc
                                   (lambda () (write-studio-setting app :pointer-accel-speed
                                                (min 100 (+ (%safe-setting-value :pointer-accel-speed 0) 10)))))
                                 speed-label))
               (make-instance 'ui-hstack :padding 0 :gap 6
                 :children (list (make-instance 'ui-label :label "Accel Profile" :min-w 92 :color-role :muted)
                                 accel-adaptive accel-flat left-toggle))
               ;; Keyboard
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (append (list (make-instance 'ui-label :label "KB Layout" :min-w 92 :color-role :muted))
                                   (mapcar #'cdr layout-btns)
                                   (list layout-input apply-xkb-btn)))
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (append (list (make-instance 'ui-label :label "KB Variant" :min-w 92 :color-role :muted))
                                   (mapcar #'cdr variant-btns)
                                   (list variant-input)))
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (cons (make-instance 'ui-label :label "Caps Lock" :min-w 92 :color-role :muted)
                                 (mapcar #'cdr caps-btns)))
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (list (make-instance 'ui-label :label "Repeat Rate" :min-w 92 :color-role :muted)
                                 (studio-button "-5" :ip-rate-dec
                                   (lambda () (write-studio-setting app :keyboard-repeat-rate
                                                (max 5 (- (%safe-setting-value :keyboard-repeat-rate 35) 5)))))
                                 rate-slider
                                 (studio-button "+5" :ip-rate-inc
                                   (lambda () (write-studio-setting app :keyboard-repeat-rate
                                                (min 120 (+ (%safe-setting-value :keyboard-repeat-rate 35) 5)))))
                                 rate-label))
               (make-instance 'ui-hstack :padding 0 :gap 4
                 :children (list (make-instance 'ui-label :label "Repeat Delay" :min-w 92 :color-role :muted)
                                 (studio-button "-50" :ip-delay-dec
                                   (lambda () (write-studio-setting app :keyboard-repeat-delay
                                                (max 100 (- (%safe-setting-value :keyboard-repeat-delay 250) 50)))))
                                 delay-slider
                                 (studio-button "+50" :ip-delay-inc
                                   (lambda () (write-studio-setting app :keyboard-repeat-delay
                                                (min 1500 (+ (%safe-setting-value :keyboard-repeat-delay 250) 50)))))
                                 delay-label))
               ;; Session & Power
               (make-instance 'ui-divider)
               (make-instance 'ui-hstack :padding 0 :gap 6
                 :children (list (make-instance 'ui-label :label "Session & Power" :min-w 92 :color-role :muted)
                                 lock-btn suspend-btn hibernate-btn reboot-btn poweroff-btn logout-btn))
               confirm-bar
               (make-instance 'ui-divider)
               (make-instance 'ui-label :label "All Live Settings" :color-role :accent)))))
    (setf (studio-ip-widgets app)
          (list :tap tap-toggle :nat nat-toggle :dwt dwt-toggle
                :speed speed-slider :speed-label speed-label
                :accel-adaptive accel-adaptive :accel-flat accel-flat :left left-toggle
                :layout-input layout-input :variant-input variant-input
                :layout-btns layout-btns :variant-btns variant-btns :caps-btns caps-btns
                :rate rate-slider :rate-label rate-label
                :delay delay-slider :delay-label delay-label
                :confirm-bar confirm-bar :confirm-label confirm-label :confirm-btn confirm-btn))
    panel))

(defun refresh-input-power-panel (app)
  "Sync Input & Power widgets from the live setting registry without unnecessary allocations."
  (let ((w (studio-ip-widgets app)))
    (when w
      (let ((tap (%safe-setting-value :touchpad-tap-to-click t))
            (nat (%safe-setting-value :touchpad-natural-scroll nil))
            (dwt (%safe-setting-value :touchpad-dwt t))
            (speed (%safe-setting-value :pointer-accel-speed 0))
            (profile (%safe-setting-value :pointer-accel-profile :adaptive))
            (left (%safe-setting-value :pointer-left-handed nil))
            (layout (or (%safe-setting-value :xkb-layout "") ""))
            (variant (or (%safe-setting-value :xkb-variant "") ""))
            (options (or (%safe-setting-value :xkb-options "") ""))
            (rate (%safe-setting-value :keyboard-repeat-rate 35))
            (delay (%safe-setting-value :keyboard-repeat-delay 250))
            (cache (studio-ip-cache app)))
        (unless (and cache
                     (eq tap (svref cache 0)) (eq nat (svref cache 1)) (eq dwt (svref cache 2))
                     (eql speed (svref cache 3)) (eq profile (svref cache 4)) (eq left (svref cache 5))
                     (equal layout (svref cache 6)) (equal variant (svref cache 7)) (equal options (svref cache 8))
                     (eql rate (svref cache 9)) (eql delay (svref cache 10)))
          (unless cache
            (setf cache (make-array 11 :initial-element nil)
                  (studio-ip-cache app) cache))
          (setf (svref cache 0) tap (svref cache 1) nat (svref cache 2) dwt
                (svref cache 3) speed (svref cache 4) profile (svref cache 5) left
                (svref cache 6) layout (svref cache 7) variant (svref cache 8) options
                (svref cache 9) rate (svref cache 10) delay)
          (setf (ui-value (getf w :tap)) tap
                (ui-value (getf w :nat)) nat
                (ui-value (getf w :dwt)) dwt
                (ui-value (getf w :speed)) speed
                (ui-label-text (getf w :speed-label)) (format nil "~@D% (~,2F)" speed (/ (float speed 1.0f0) 100.0f0))
                (ui-button-latched-p (getf w :accel-adaptive)) (eq profile :adaptive)
                (ui-button-latched-p (getf w :accel-flat)) (eq profile :flat)
                (ui-value (getf w :left)) left)
          (unless (equal layout (ui-value (getf w :layout-input)))
            (setf (ui-value (getf w :layout-input)) layout))
          (unless (equal variant (ui-value (getf w :variant-input)))
            (setf (ui-value (getf w :variant-input)) variant))
          (dolist (pair (getf w :layout-btns))
            (setf (ui-button-latched-p (cdr pair)) (string= layout (car pair))))
          (dolist (pair (getf w :variant-btns))
            (setf (ui-button-latched-p (cdr pair)) (string= variant (car pair))))
          (dolist (pair (getf w :caps-btns))
            (setf (ui-button-latched-p (cdr pair)) (string= options (car pair))))
          (setf (ui-value (getf w :rate)) rate
                (ui-label-text (getf w :rate-label)) (format nil "~D Hz" rate)
                (ui-value (getf w :delay)) delay
                (ui-label-text (getf w :delay-label)) (format nil "~D ms" delay)))))))

(defun write-studio-setting (app name value &optional (by :settings-ui))
  (setf (setting-value name :by by) value
        (settings-app-status app) (format nil "~S = ~S" name value)))

(defclass studio-setting-row (ui-vstack)
  ((descriptor :initarg :descriptor :reader row-descriptor)
   (schema :initarg :schema :reader row-schema)
   (control :initform nil :accessor row-control)
   (summary :accessor row-summary))
  (:default-initargs :align :start :gap 1 :padding 2))

(defclass studio-radio-group (ui-radio-group) ())

(defmethod ui-measure ((group studio-radio-group) w h)
  ;; Include the radio indicator and the button's text inset at the active font.
  (multiple-value-bind (width height) (call-next-method)
    (values (+ width (measure-text "<*> " :font :ui)) height)))

(defun setting-controls (app row)
  (let* ((desc (row-descriptor row)) (name (setting-name desc)) (type (setting-value-type desc))
         (commit (lambda (node) (write-studio-setting app name (ui-value node)))))
    (cond
      ((and (consp type) (eq 'integer (first type))
            (integerp (or (second type) 0)) (integerp (or (third type) 1000)))
       (let* ((lo (or (second type) 0)) (hi (or (third type) 1000))
              (step (if (> (- hi lo) 100) 20 4)))
         (list (studio-button (format nil "-~D" step) desc
                 (lambda () (write-studio-setting app name (max lo (- (setting-value name) step)))))
               (setf (row-control row)
                     (make-instance 'ui-slider :id name :object desc :min lo :max hi :min-w 150 :action commit))
               (studio-button (format nil "+~D" step) desc
                 (lambda () (write-studio-setting app name (min hi (+ (setting-value name) step))))))))
      ((or (eq name :xkb-options) (and (consp type) (eq 'member (first type))))
       (list (setf (row-control row)
                   (if (eq name :xkb-options)
                       (make-instance 'studio-radio-group :id name :object desc :options (mapcar #'car *xkb-presets*)
                         :action (lambda (node)
                                   (write-studio-setting app name
                                     (cdr (assoc (ui-value node) *xkb-presets* :test #'equal)))))
                       (make-instance 'studio-radio-group :id name :object desc :options (cdr type) :action commit)))))
      ((eq type 'boolean)
       (list (setf (row-control row)
                   (make-instance 'ui-toggle :id name :object desc :label "Enabled" :action commit)))))))

(defun make-setting-row (app desc)
  (let* ((name (setting-name desc))
         (row (make-instance 'studio-setting-row :descriptor desc
                :schema (list (setting-value-type desc) (setting-documentation desc))))
         (heading (make-instance 'ui-hstack :padding 0 :children
                   (list (make-instance 'ui-presentation-chip :label (symbol-name name) :object desc)
                         (setf (row-summary row) (make-instance 'ui-label)))))
         (buttons (make-instance 'ui-hstack :padding 0 :align :start :children
                    (append (setting-controls app row)
                            (list (studio-button "Reset" desc
                                    (lambda () (write-studio-setting app name (setting-default-value desc) :default)))
                                  (studio-button "Edit source" desc (lambda () (invoke-command 'edit-source desc))))))))
    (ui-rebuild-children row
      (list heading (make-instance 'ui-label :label (setting-documentation desc)) buttons))
    row))

(defun refresh-settings (app)
  (refresh-input-power-panel app)
  (let* ((rows (or (studio-settings-rows app) (first (ui-children (studio-settings-scroll app)))))
         (descs (sort (list-settings) #'string< :key (lambda (d) (symbol-name (setting-name d))))))
    (unless (and (= (length descs) (length (ui-children rows)))
                 (every (lambda (desc row)
                          (and (eq desc (row-descriptor row))
                               (equal (setting-value-type desc) (first (row-schema row)))
                               (equal (setting-documentation desc) (second (row-schema row)))))
                        descs (ui-children rows)))
      (ui-rebuild-children rows (mapcar (lambda (desc) (make-setting-row app desc)) descs)))
    (dolist (row (ui-children rows))
      (let* ((desc (row-descriptor row)) (name (setting-name desc)) (value (setting-value name))
             (summary (format nil "~S   (default ~S, by ~S)" value (setting-default-value desc)
                              (setting-modified-by desc)))
             (selection (if (eq name :xkb-options) (car (rassoc value *xkb-presets* :test #'equal)) value)))
        (unless (equal summary (ui-label-text (row-summary row)))
          (setf (ui-label-text (row-summary row)) summary))
        (when (and (row-control row) (not (equal selection (ui-value (row-control row)))))
          (setf (ui-value (row-control row)) selection))))))

(defun studio-scroll (id &optional content)
  (make-instance 'ui-scroll-view :id id :weight 1
                 :children (list (or content (make-instance 'ui-vstack :padding 1)))))

(defun ensure-studio-widgets (app)
  ;; Lazy installation also upgrades existing instances after class redefinition.
  (unless (studio-tabs app)
    (let* ((filter (make-instance 'studio-filter-input :app app :id :filter :weight 1
                                  :value (settings-app-filter app)))
           (prompt (make-instance 'ui-label :id :capture-prompt :visible-p nil))
           (bar (make-instance 'ui-vstack :padding 0 :gap 2))
           (bindings (studio-scroll :bindings))
           (ip-panel (%build-input-power-panel app))
           (settings-rows (make-instance 'ui-vstack :id :all-settings-rows :padding 0))
           (settings (studio-scroll :settings
                                    (make-instance 'ui-vstack :padding 1 :gap 4
                                      :children (list ip-panel settings-rows))))
           (status (make-instance 'ui-label :label (settings-app-status app)))
           (keys (make-instance 'ui-vstack :padding 0 :children
                    (list bar (make-instance 'ui-hstack :padding 0 :children
                                (list (make-instance 'ui-label :label "Filter") filter)) prompt bindings)))
           (tabs (make-instance 'studio-tab-view :app app :weight 1 :titles '("Keybindings" "Settings")
                                 :selected-index (if (eq (settings-app-tab app) :keybinds) 0 1)
                                 :children (list keys settings)))
           (toolbar (make-instance 'ui-hstack :padding 0 :children
                      (list (studio-button "Input & Power" :ip-jump
                              (lambda ()
                                (setf (settings-app-tab app) :settings
                                      (ui-scroll-y settings) 0
                                      (settings-app-status app) "Input & Power controls active.")))
                            (studio-button "Export config" :export
                              (lambda () (setf (settings-app-status app)
                                         (format nil "Exported config to ~A" (export-user-config)))))
                            (studio-button "Edit config" :edit-cfg
                              (lambda () (let ((path (settings-default-config-path)))
                                           (unless (probe-file path) (export-user-config path))
                                           (invoke-command 'edit-source path))))
                            status))))
      (setf (studio-capture-prompt app) prompt (studio-filter app) filter
            (studio-keymap-bar app) bar (studio-key-scroll app) bindings
            (studio-settings-scroll app) settings (studio-settings-rows app) settings-rows
            (studio-status-label app) status (studio-tabs app) tabs)
      (ui-rebuild-children (ui-app-root app)
        (list (make-instance 'ui-vstack :children (list toolbar tabs))))
      (sync-capture-prompt app)
      (ui-handle-key filter 0 #xff57 0 +hal-key-pressed+)
      (when (eq (settings-app-tab app) :keybinds) (ui-focus (ui-app-root app) filter)))))

(defmethod app-render ((app wm-settings-app) context)
  (ensure-studio-widgets app)
  (if (eq (settings-app-tab app) :keybinds)
      (progn (refresh-keymaps app) (refresh-bindings app))
      (refresh-settings app))
  (call-next-method))

(defmethod app-handle-click ((app wm-settings-app) win engine box)
  ;; Replace the legacy specialization in images upgraded in place.
  (call-next-method))

(defmethod app-handle-key ((app wm-settings-app) win engine kc ks mods state)
  (ensure-studio-widgets app)
  (let ((keys (eq (settings-app-tab app) :keybinds)))
    (cond
      ((settings-capturing-p app)
       (when (= state +hal-key-pressed+)
         (cond ((%modifier-keysym-p ks))
               ((= ks #xff1b)
                (setf (settings-capturing-p app) nil (settings-capture-target app) nil
                      (settings-app-status app) "Rebind cancelled."))
               (t (%complete-rebind-capture app mods ks)))
         (unless (settings-capturing-p app)
           (ui-focus (ui-app-root app) (studio-filter app))))
       t)
      ((and keys (= state +hal-key-pressed+) (= ks #xff1b))
       (setf (settings-app-filter app) "")
       (ui-focus (ui-app-root app) (studio-filter app)) t)
      ((call-next-method))
      ((and (= state +hal-key-pressed+) (member ks '(#xff52 #xff54 #xff55 #xff56)))
       (let ((scroll (if keys (studio-key-scroll app) (studio-settings-scroll app))))
         (if (member ks '(#xff55 #xff56))
             (ui-handle-key scroll kc ks mods state)
             (ui-handle-scroll scroll 0 (if (= ks #xff52) -24 24) 0))))
      ((and keys (= state +hal-key-pressed+) (zerop (logand mods #x4c))
            (or (= ks #xff08) (<= #x20 ks #x7e)))
       (ui-focus (ui-app-root app) (studio-filter app))
       (ui-handle-key (studio-filter app) kc ks mods state)))))

(define-application wm-settings
    (:title "Settings & Keybinds" :default-activity :dev)
  "Interactive WM Settings & Keybinding Studio with press-to-rebind capture and Lisp config export."
  (make-instance 'wm-settings-app))
