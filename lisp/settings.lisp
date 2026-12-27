(in-package #:generix.settings)

;;; ---------------------------------------------------------------------------
;;; 1. Handwritten config.lisp and generated settings.lisp
;;; ---------------------------------------------------------------------------

(define-setting :front-panel-auto-hide boolean nil
  "Reclaim the dock's work area. Touch the bottom edge or hold Super to reveal it.")
(define-setting :swipe-threshold (integer 8 1024) 80
  "Minimum accumulated touchpad swipe distance on the dominant axis.")
(define-setting :hover-peek-mode (member :xray-only :always :off) :xray-only
  "When to show automatic live object-inspection Hover Peek cards (:xray-only, :always, or :off).")
(define-setting :litho-show-wholine boolean nil
  "Show the 24px Genera mouse-documentation Wholine under the Litho Plinth (NIL = sleek 40px Plinth).")
(define-setting :show-window-titlebars boolean t
  "Show window titlebars and decorator bars at the top of windows (NIL hides titlebars globally).")
(define-setting :screensaver-minutes (member 0 1 5 10 15 30 60) 0
  "Start the screensaver after this many idle minutes. Zero disables automatic start.")
(define-setting :backdrop-shader (or null keyword) nil
  "Active CL->GLSL procedural desktop backdrop shader keyword (e.g. :litho-archival, :motif-woven-sheen, :aurora-wave, :cadr-blueprint), or NIL for classic canvas backdrop.")
(define-setting :backdrop-shader-scale (real 0.25 1.0) 1.0f0
  "Render scale multiplier for procedural desktop backdrop shaders (0.25 to 1.0; lower values upscale cleanly on GPU for 4x-16x faster rendering on embedded/HiDPI GPUs).")
(define-setting :shader-precision (member :auto :mediump :highp) :auto
  "GLSL float/int precision qualifier for compiled shaders (:auto chooses :mediump on GLES 2.0 / ARM64 GPUs and :highp on GLES 3.x desktop GPUs).")
(define-setting :gpu-ui boolean nil
  "Render native Generix windows and desktop chrome overlays via the experimental 1-draw-call glisp GPU shader UI pipeline (NIL = classic CPU RGBA-CANVAS).")
(define-setting :gpu-ui-materials (member :insane :rich :subtle :off) :rich
  "Procedural GPU surface materials when :gpu-ui is enabled (:off = flat CPU parity, :subtle = quiet archival texture, :rich = tactile Litho paper / Motif brushed metal + pointer catch-light, :insane = full demoscene liquid-metal / prismatic specular / CRT showcase).")
(define-setting :gpu-ui-pointer-style (member :auto :off :white :warm :prismatic) :auto
  "Decoupled GPU-UI pointer highlight / catch-light style (:auto matches :gpu-ui-materials, :off disables hover spotlight completely, :white/:warm/:prismatic forces that spotlight independently of surface grain).")
(define-setting :gpu-ui-pointer-diameter (integer 60 720) 320
  "GPU-UI pointer highlight / catch-light diameter in physical pixels (60..720 px).")
(define-setting :gpu-ui-pointer-intensity (integer 0 200) 100
  "GPU-UI pointer highlight / catch-light intensity percentage (0..200%; 0 disables pointer spotlight).")
(define-setting :display-emulation (member :off :sony-pvm :trinitron :shadow-mask :casio-lcd :dmg-lcd :thinkpad-dstn :amber-plasma :vfd-cyan :eink-carta) :off
  "Whole-output KMS compositor display emulation preset (:off bypasses post-process FBOs with zero overhead).")
(define-setting :display-quality (member :light :rich :ultra) :rich
  "Display emulation shader quality tier (:light = GLES 2.0 single-pass Reform-safe, :rich = 1-pass curvature/convergence/bloom, :ultra = multi-pass half-res halation FBO + bounded-tail temporal persistence/ghosting).")
(define-setting :display-scanline (integer 0 100) 52
  "Display emulation scanline modulation intensity percentage (0..100%).")
(define-setting :display-mask (integer 0 100) 36
  "Display emulation phosphor mask / LCD pixel grid / dot-matrix / E-Ink grain strength (0..100%).")
(define-setting :display-pitch (real 1.5 6.0) 3.0f0
  "Display emulation cell / phosphor triad pitch in physical pixels (1.5..6.0).")
(define-setting :display-curvature (real 0.0 10.0) 0.0f0
  "CRT barrel curvature percentage (0.0 = flat glass default, up to 10.0% with matched inverse pointer hit-testing).")
(define-setting :display-convergence (integer 0 100) 22
  "CRT RGB phosphor convergence / chromatic fringing percentage (0..100%, :rich/:ultra).")
(define-setting :display-bloom (integer 0 100) 44
  "Display emulation phosphor halation / bloom intensity percentage (0..100%, :rich/:ultra).")
(define-setting :display-persistence (integer 0 92) 52
  "Display emulation temporal phosphor afterglow / passive LCD ghosting percentage (0..92%, :ultra bounded tail -> 0 Hz idle).")
(define-setting :display-vignette (integer 0 100) 26
  "Display emulation corner vignette intensity percentage (0..100%).")
(define-setting :display-tint-amount (integer 0 100) 100
  "Display emulation phosphor / LCD backlight / paper tint blend percentage (0..100%).")
(define-setting :display-ab-split (integer 0 100) 0
  "Live A/B split-screen comparison divider percentage (0 = full emulated, 1..99 = raw left vs emulated right).")
(define-setting :terminal-typing-juice (member :off :subtle :arcade) :subtle
  "Terminal/glish typing particle & caret feedback level (:off, :subtle, or :arcade; 0 B idle when not typing).")
(define-setting :workbench-show-repl-in-rail boolean nil
  "Show the legacy :repl mode button in the Super-Workbench mode rail (NIL hides it by default; :repl stays accessible via open-workbench-shell, Ctrl+2, and wb_ui).")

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
  "When true, auto-save setting and keybinding edits to generix/settings.lisp.")

(defvar *suppress-config-autosave* nil
  "Bound dynamically to T while loading user config to avoid redundant save loops.")

(defun settings-default-config-path ()
  "Return the generated settings file. SETTINGS-STARTUP-PATH is reserved for user code."
  (merge-pathnames "generix/settings.lisp"
                   (or (uiop:getenv-absolute-directory "XDG_CONFIG_HOME")
                       (merge-pathnames ".config/" (user-homedir-pathname)))))

(defun settings-startup-path ()
  "Return the handwritten startup file, also used by pre-split Generix configurations."
  (make-pathname :name "config" :defaults (settings-default-config-path)))

(defvar *incomplete-configs* (make-hash-table :test #'equal)
  "Paths whose last load failed. A partial registry cannot replace their unread forms.")

(defun config-destination (path)
  ;; Rename replaces this directory entry. Resolve the containing directory
  ;; (including . and aliases), keeping the key stable if the file moves away.
  (let* ((pn (merge-pathnames path))
         (dir (ignore-errors (truename (uiop:pathname-directory-pathname pn)))))
    (if dir (make-pathname :directory (pathname-directory dir) :defaults pn) pn)))

(defun config-write-blocked-p (&optional (path (settings-default-config-path)))
  "True if PATH failed to load. Repair or move the file aside and reload that path to resume saving."
  (and (plusp (hash-table-count *incomplete-configs*))
       (gethash (config-destination path) *incomplete-configs*)))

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

(defvar *restoring-activity-layouts* nil
  "A saved Activity list supplies each layout. Changing the default first
would briefly rearrange the current Activity and reset its floating windows.")

(defun call-with-private-config (path writer)
  ;; Autosave can include a passphrase even when changing an unrelated key.
  ;; mkstemp creates the file owner-only before the first byte is written.
  (let ((target (sb-ext:native-namestring (merge-pathnames path))))
    (multiple-value-bind (fd temp)
        (sb-posix:mkstemp (concatenate 'string target ".XXXXXX"))
      (unwind-protect
           (progn
             (with-open-stream (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8))
               (setf fd nil) ; stream now owns the descriptor
               (funcall writer out))
             (sb-posix:rename temp target)
             (setf temp nil))
        (when fd (ignore-errors (sb-posix:close fd)))
        (when temp (ignore-errors (sb-posix:unlink temp)))))))

(defun %core-keybind-symbol-p (sym)
  "Return T when SYM is guaranteed accessible when settings.lisp is read in GENERIX.SESSION."
  (and (symbolp sym)
       (symbol-package sym)
       (or (keywordp sym)
           (eq (symbol-package sym) (find-package :common-lisp))
           (let ((sess-pkg (find-package :generix.session)))
             (and sess-pkg
                  (eq sym (find-symbol (symbol-name sym) sess-pkg)))))))

(defun %keybind-arg-safe-p (arg)
  "Return T when ARG can be read back safely without depending on optional packages."
  (cond
    ((or (null arg) (eq arg t) (numberp arg) (stringp arg) (characterp arg) (keywordp arg)) t)
    ((symbolp arg) (%core-keybind-symbol-p arg))
    ((consp arg) (and (%keybind-arg-safe-p (car arg)) (%keybind-arg-safe-p (cdr arg))))
    (t nil)))

(defun %emit-keybind-override (out mods ks cmd arg chord)
  "Emit one :GLOBAL-WM keybind override form to OUT.
Core GENERIX.SESSION-accessible commands use a direct BIND-KEY form; commands
from plugins or optional app packages use a runtime FIND-PACKAGE/FIND-SYMBOL
guard so settings.lisp loads cleanly even before plugins load or under --minimal."
  (let* ((mods-str (if (integerp mods) (format nil "#x~X" mods) (prin1-to-string mods)))
         (*package* (find-package :generix.session)))
    (when (%keybind-arg-safe-p arg)
      (cond
        ((%core-keybind-symbol-p cmd)
         (format out "(bind-key :global-wm ~A #x~X '~S ~S) ; ~A~%"
                 mods-str ks cmd arg chord))
        ((and (symbolp cmd) (symbol-package cmd))
         (format out "(let ((pkg (find-package ~S))) (when pkg (let ((sym (find-symbol ~S pkg))) (when sym (bind-key :global-wm ~A #x~X sym ~S))))) ; ~A~%"
                 (package-name (symbol-package cmd))
                 (symbol-name cmd)
                 mods-str ks arg chord))
        (t nil)))))

(defun export-user-config (&optional (path (settings-default-config-path)))
  "Atomically write live settings and :GLOBAL-WM keybind overrides as clean Common Lisp to PATH.
Writes ONLY keybind deltas (unbinds/adds/rebinds vs defaults) so future Generix updates that add
new default keybinds are never wiped out by a saved config file.
Refuse to overwrite a file that did not load completely."
  (when (config-write-blocked-p path)
    (error "Repair ~A and reload before saving. The file did not load completely." path))
  (ensure-directories-exist path)
  (call-with-private-config path
    (lambda (out)
      (format out ";;; generix live user configuration (auto-saved by Settings & Keybinding Studio)~%")
      (format out ";;; Replaced by Settings Studio. Put handwritten startup code in config.lisp.~%~%")
      (format out "(in-package #:generix.session)~%~%")
      (format out ";;; --- Live Desktop Settings ---~%")
      (let* ((session (and (boundp 'generix.session:*active-session*) generix.session:*active-session*))
             (engine (and session (generix.session:session-engine session))))
        (dolist (s (sort (copy-list (list-settings)) #'string< :key (lambda (d) (symbol-name (setting-name d)))))
          (let ((name (setting-name s)))
            (if (and engine (eq name :default-layout))
                (format out "(let ((generix.settings::*restoring-activity-layouts* t))~%  (setf (setting-value ~S :by :config) ~S))~%"
                        name (setting-value name))
                (format out "(setf (setting-value ~S :by :config) ~S)~%" name (setting-value name)))))
        (when engine
          (format out "~%;;; --- Activity names and layouts ---~%")
          (format out "(when (and *active-session* (session-engine *active-session*))~%  (generix.tier1::apply-activity-config (session-engine *active-session*) '~S))~%"
                  (generix.tier1::activity-config-records engine))))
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
                         (arg (cdr v))
                         (chord (format-key-chord mods ks)))
                    (%emit-keybind-override out mods ks cmd arg chord))))))))))
  (pathname path))

(defun auto-save-user-config (&optional (path (settings-default-config-path)))
  "Return the saved path, or NIL when inactive, suppressed, or a previous load failed.
I/O errors return NIL and the condition as the second value."
  (when (and *auto-save-config-p* (not *suppress-config-autosave*))
    (unless (config-write-blocked-p path)
      (ignore-errors (export-user-config path)))))

(setf *setting-change-hook*
      (lambda (name new-val by)
        (declare (ignore name new-val by))
        (auto-save-user-config)))

(defun load-user-config (&optional path)
  "Load explicit PATH alone, or startup Lisp and then the saved Settings Studio overrides.
Legacy config.lisp files stay in place. Return true if any file was loaded."
  (let ((*suppress-config-autosave* t)
        (*package* (find-package :generix.session))
        (loaded nil)
        (failure nil))
    (dolist (file (if path (list path)
                      (remove-duplicates (list (settings-startup-path) (settings-default-config-path))
                                         :test #'equal)))
      ;; Record failure per destination. Loading config.lisp, a plugin or
      ;; an arbitrary file cannot release the guard on settings.lisp.
      (let ((key (config-destination file)))
        (handler-case
            (progn
              (when (probe-file file)
                (load file :verbose nil :print nil :external-format :utf-8)
                (setf loaded t))
              (remhash key *incomplete-configs*))
          ((or error sb-c:compiler-error) (e)
            (setf (gethash key *incomplete-configs*) t)
            (push (format nil "~A: ~A" file e) failure)))))
    (when failure (error "~{~A~^ / ~}" (nreverse failure)))
    loaded))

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
   (save-warning :initform nil :accessor studio-save-warning)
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
             (or (search q chord) (search q cmd) (search q doc)
                 (and (stringp (cddr pair)) (search q (cddr pair) :test #'char-equal)))))
         entries))))

(defun %complete-rebind-capture (app new-mods new-ks)
  (destructuring-bind (km-name old-mods old-ks cmd arg) (settings-capture-target app)
    (let ((clean-mods (logand new-mods #x4D))
          (old-str (format-key-chord old-mods old-ks)))
      (let ((new-str (format-key-chord clean-mods new-ks)))
        (unbind-key km-name old-mods old-ks)
        (bind-key km-name clean-mods new-ks cmd arg)
        (let ((saved (and (eq km-name :global-wm) (auto-save-user-config))))
          (setf (settings-capturing-p app) nil
                (settings-capture-target app) nil
                (settings-app-status app)
                (format nil "REBOUND ~A in ~S: ~A -> ~A (~A)"
                        cmd km-name old-str new-str (if saved "saved" "live only"))))))))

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
                  (setf (settings-app-status app)
                        (format nil "Unbound ~A (~A) from ~S (~A)" chord cmd map-name
                                (if (and (eq map-name :global-wm) (auto-save-user-config))
                                    "saved" "live only"))))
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
         (lock-btn (studio-button "Lock Screen" :ip-power-lock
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
        (settings-app-status app) (format nil "~S = ~S" name (setting-display-value name))))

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
      ((eq name :shadow-realm-apps)
       (let ((input (make-instance 'ui-text-input :id name :object desc :value (setting-value name)
                                   :min-w 216 :action commit)))
         (list (setf (row-control row) input)
               (studio-button "Apply" desc (lambda () (funcall commit input)) :id :apply-shadow-apps))))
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
                                    (lambda ()
                                      (when (typep (row-control row) 'ui-text-input)
                                        (setf (ui-value (row-control row)) (setting-default-value desc)))
                                      (write-studio-setting app name (setting-default-value desc) :default)))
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
      (let* ((desc (row-descriptor row)) (name (setting-name desc)) (value (setting-display-value desc))
             (summary (format nil "~S   (default ~S, by ~S)" value (setting-display-value desc :default-p t)
                              (setting-modified-by desc)))
             (selection (if (eq name :xkb-options) (car (rassoc value *xkb-presets* :test #'equal)) value)))
        (let ((changed (not (equal summary (ui-label-text (row-summary row)))))
              (control (row-control row)))
          (when changed (setf (ui-label-text (row-summary row)) summary))
          ;; Keep an in-progress text edit across repaints until Enter or Apply.
          (when (and control (or changed (not (typep control 'ui-text-input)))
                     (not (equal selection (ui-value control))))
            (setf (ui-value control) selection)))))))

(defun studio-scroll (id &optional content)
  (make-instance 'ui-scroll-view :id id :weight 1
                 :children (list (or content (make-instance 'ui-vstack :padding 1)))))

(defun ensure-studio-widgets (app)
  ;; Lazy installation also upgrades existing instances after class redefinition.
  (unless (and (studio-tabs app) (studio-save-warning app))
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
           (warning (make-instance 'ui-wrapped-label :id :save-warning :color-role :warn
                                   :visible-p nil
                                   :text "Live changes only. Repair settings.lisp, then reload to resume saving."))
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
                              (lambda ()
                                (setf (settings-app-status app)
                                      (handler-case
                                          (format nil "Exported config to ~A" (export-user-config))
                                        (error (e)
                                          (if (config-write-blocked-p)
                                              "Export failed. Reload after repair."
                                              (format nil "Export failed: ~A" e)))))))
                            (studio-button "Edit config" :edit-cfg
                              (lambda () (let ((path (settings-startup-path)))
                                           (ensure-directories-exist path)
                                           (with-open-file (out path :direction :output :if-exists nil)
                                             (when out (write-line "(in-package #:generix.session)" out)))
                                           (invoke-command 'edit-source path))))
                            status))))
      (setf (studio-capture-prompt app) prompt (studio-filter app) filter
            (studio-keymap-bar app) bar (studio-key-scroll app) bindings
            (studio-settings-scroll app) settings (studio-settings-rows app) settings-rows
            (studio-save-warning app) warning (studio-status-label app) status (studio-tabs app) tabs)
      (ui-rebuild-children (ui-app-root app)
        (list (make-instance 'ui-vstack :children (list warning toolbar tabs))))
      (sync-capture-prompt app)
      (ui-handle-key filter 0 #xff57 0 +hal-key-pressed+)
      (when (eq (settings-app-tab app) :keybinds) (ui-focus (ui-app-root app) filter)))))

(defmethod app-render ((app wm-settings-app) context)
  (ensure-studio-widgets app)
  (let ((visible (and (plusp (hash-table-count *incomplete-configs*)) (config-write-blocked-p))))
    (unless (eq visible (ui-visible-p (studio-save-warning app)))
      (setf (ui-visible-p (studio-save-warning app)) visible)))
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
