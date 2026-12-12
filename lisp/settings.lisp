(in-package #:generix.settings)

;;; ---------------------------------------------------------------------------
;;; 1. Lisp-Native User Config Export & Load (~/.config/generix/config.lisp)
;;; ---------------------------------------------------------------------------

(defvar *auto-save-config-p* nil
  "When T (enabled in interactive desktop sessions), setting & keybind edits auto-save to ~/.config/generix/config.lisp.")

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

(defun export-user-config (&optional (path (settings-default-config-path)))
  "Atomically write live settings and :GLOBAL-WM keybind overrides as clean Common Lisp to PATH.
Writes ONLY keybind deltas (unbinds/adds/rebinds vs defaults) so future Generix updates that add
new default keybinds are never wiped out by a saved config file."
  (let* ((pn (pathname path))
         (tmp (make-pathname :name (format nil "~A.tmp" (pathname-name pn)) :defaults pn)))
    (ensure-directories-exist pn)
    (with-open-file (out tmp :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format out ";;; generix live user configuration (auto-saved by Settings & Keybinding Studio)~%")
      (format out ";;; Edit directly in Lisp Editor (C-c C-c -> C-c C-p) or via Super+, Settings Studio.~%~%")
      (format out "(in-package #:generix.session)~%~%")
      (format out ";;; --- Live Desktop Settings ---~%")
      (dolist (s (sort (copy-list (list-settings)) #'string< :key (lambda (d) (symbol-name (setting-name d)))))
        (let ((sname (setting-name s)))
          (format out "(setf (setting-value ~S :by :config) ~S)~%"
                  sname (setting-value sname))))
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
                    :master-stack)))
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
                    (format out "(bind-key :global-wm ~A #x~X '~A ~S) ; ~A~%"
                            (if (integerp mods) (format nil "#x~X" mods) (prin1-to-string mods))
                            ks
                            (string-downcase (symbol-name cmd))
                            arg
                            chord)))))))))
    (rename-file tmp pn)
    pn))

(defun auto-save-user-config (&optional (path (settings-default-config-path)))
  "Save user config automatically when interactive auto-save is active and not suppressed."
  (when (and *auto-save-config-p* (not *suppress-config-autosave*))
    (ignore-errors (export-user-config path))))

(setf *setting-change-hook*
      (lambda (name new-val by)
        (declare (ignore name new-val by))
        (auto-save-user-config)))

(defun load-user-config (&optional (path (settings-default-config-path)))
  "Load a saved Common Lisp user configuration file if it exists. Returns T if loaded."
  (let ((pn (pathname path)))
    (when (probe-file pn)
      (let ((*suppress-config-autosave* t)
            (*package* (or (find-package :generix.session) (find-package :cl-user))))
        (load pn :verbose nil :print nil)
        t))))

;;; ---------------------------------------------------------------------------
;;; 2. WM Settings & Keybinding Studio Application (WM-SETTINGS-APP)
;;; ---------------------------------------------------------------------------

(defun %modifier-keysym-p (ks)
  "Return T for bare XKB modifier keysyms (Shift, Control, Caps, Alt, Super, Hyper)."
  (and (integerp ks) (>= ks #xFFE1) (<= ks #xFFEE)))

(defclass wm-settings-app ()
  ((tab            :initform :keybinds  :accessor settings-app-tab)         ;; :keybinds | :settings
   (keymap-name    :initform :global-wm :accessor settings-app-keymap-name)
   (filter         :initform ""         :accessor settings-app-filter)
   (capturing-p    :initform nil        :accessor settings-capturing-p)
   (capture-target :initform nil        :accessor settings-capture-target)  ;; (KM-NAME OLD-MODS OLD-KS CMD ARG)
   (status         :initform "Click [REBIND] to capture a new chord live, or switch to [SETTINGS]."
                   :accessor settings-app-status))
  (:documentation "Interactive WM Settings & Keybinding Studio with press-to-rebind capture and Lisp config export."))

(defmethod app-title ((app wm-settings-app))
  (if (eq (settings-app-tab app) :keybinds)
      (format nil "Settings & Keybinds :: ~S" (settings-app-keymap-name app))
      "Settings & Keybinds :: Live Settings"))

(defun %filtered-keymap-entries (app)
  (let* ((km (find-keymap (settings-app-keymap-name app)))
         (entries (%sorted-keymap-entries km))
         (q (string-downcase (string-trim '(#\Space) (settings-app-filter app)))))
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

;;; ---------------------------------------------------------------------------
;;; 3. APPLICATION-PROTOCOL Methods (Render, Key, Click, Scroll)
;;; ---------------------------------------------------------------------------

(defmethod app-handle-click ((app wm-settings-app) win eng box)
  (declare (ignore app win eng))
  (when (presentation-box-object box)
    (invoke-command 'inspect-anything (presentation-box-object box))))

(defmethod app-handle-key ((app wm-settings-app) win eng kc ks mods st)
  (declare (ignore eng kc))
  (when (= st +hal-key-pressed+)
    (cond
      ;; 1) Live Press-to-Rebind Capture Mode!
      ((settings-capturing-p app)
       (cond
         ((%modifier-keysym-p ks) t) ;; Ignore bare modifier presses while holding Super/Ctrl/Alt/Shift
         ((= ks #xFF1B)              ;; Escape cancels capture
          (setf (settings-capturing-p app) nil
                (settings-capture-target app) nil
                (settings-app-status app) "Rebind cancelled.")
          t)
         (t
          (%complete-rebind-capture app mods ks)
          t)))
      ;; 2) Keyboard scrolling in both [KEYBINDS] and [SETTINGS] tabs
      ((= ks #xFF52) (native-window-scroll-by win -1) t) ;; Up
      ((= ks #xFF54) (native-window-scroll-by win 1) t)  ;; Down
      ((= ks #xFF55) (native-window-scroll-by win -8) t) ;; PageUp
      ((= ks #xFF56) (native-window-scroll-by win 8) t)  ;; PageDown
      ;; 3) Filter input on [KEYBINDS] tab
      ((eq (settings-app-tab app) :keybinds)
       (let ((ctrl-p (logtest mods #x04)))
         (cond
           ((= ks #xFF1B)
            (setf (settings-app-filter app) ""
                  (native-window-scroll-offset win) 0)
            t)
           ((= ks #xFF08)
            (let ((f (settings-app-filter app)))
              (when (> (length f) 0)
                (setf (settings-app-filter app) (subseq f 0 (1- (length f)))
                      (native-window-scroll-offset win) 0)))
            t)
           ((and (>= ks #x20) (<= ks #x7E) (not ctrl-p))
            (setf (settings-app-filter app)
                  (concatenate 'string (settings-app-filter app) (string (code-char ks)))
                  (native-window-scroll-offset win) 0)
            t)
           (t nil))))
      (t nil))))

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

(defun %render-keybinds-tab (app pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (cx0 (pane-ctx-content-x pane))
         (cw (pane-ctx-content-w pane))
         (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
         (cur-km (settings-app-keymap-name app)))
    ;; Keymap selector pills (compact labels so all 8 keymaps fit on one row!)
    (pane-pill-row
     pane
     (mapcar (lambda (km)
               (let* ((kname (keymap-name km))
                      (active-p (eq kname cur-km)))
                 (list (%short-keymap-label kname) km 'presentation-object
                       (if active-p #x7DCFFFFF #x344363FF)
                       (lambda (hh e)
                         (declare (ignore hh e))
                         (setf (settings-app-keymap-name app) kname
                               (native-window-scroll-offset (pane-ctx-window pane)) 0
                               (settings-app-status app)
                               (format nil "Viewing keymap ~S (~D bindings)"
                                       kname (hash-table-count (keymap-bindings km))))))))
             (%ordered-keymaps))
     :font :mono-small)

    ;; Live capture banner OR live filter box
    (if (settings-capturing-p app)
        (destructuring-bind (km-name old-mods old-ks cmd arg) (settings-capture-target app)
          (declare (ignore km-name arg))
          (let ((y (pane-ctx-cursor-y pane)))
            (canvas-fill-bevel-rect c (+ cx0 4) y (- cw 8) 28
                                    (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                                    :bevel 2)
            (canvas-draw-text c
                              (format nil "PRESS NEW KEY CHORD FOR ~A (was ~A) - Esc to cancel"
                                      cmd (format-key-chord old-mods old-ks))
                              (+ cx0 12) (+ y 6) (bevel-ramp-fg ar) :font :ui-bold)
            (incf (pane-ctx-cursor-y pane) 34)))
        (pane-input-box pane "Filter: " (settings-app-filter app) :focused-p t))

    ;; Scrollable bindings table inside Motif chrome
    (let* ((entries (%filtered-keymap-entries app))
           (total (length entries))
           (row-h 25)
           (y-start (pane-ctx-cursor-y pane))
           (limit (- cy-end 28))
           (vis-cap (max 1 (truncate (max row-h (- limit y-start)) row-h)))
           (max-off (max 0 (- total vis-cap)))
           (off (max 0 (min max-off (native-window-scroll-offset (pane-ctx-window pane)))))
           (visible (nthcdr off entries))
           (sb-w 15)
           (row-w (- cw sb-w 12))
           (shown 0))
      (if (null visible)
          (pane-text-line pane "No matching bindings in this keymap.")
          (dolist (pair visible)
            (let ((y (pane-ctx-cursor-y pane)))
              (when (>= y (- limit row-h)) (return))
              (let* ((mods (caar pair))
                     (ks (cdar pair))
                     (cmd (cadr pair))
                     (arg (cddr pair))
                     (chord (format-key-chord mods ks))
                     (cdesc (find-command cmd))
                     (btn-u-w 60)
                     (btn-r-w 64)
                     (row-x (+ cx0 4))
                     (btn-u-x (- (+ row-x row-w) btn-u-w 2))
                     (btn-r-x (- btn-u-x btn-r-w 4))
                     (chord-w (max 114 (+ (measure-text chord :font :mono-small) 12))))
                ;; Recessed chord badge well
                (canvas-fill-bevel-rect c row-x (+ y 1) chord-w 21
                                        (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                        :bevel 1 :sunken-p t)
                (canvas-draw-text c chord (+ row-x 6) (+ y 4) (theme-syn-kw th) :font :mono-small)
                ;; Command label (clickable to inspect command!)
                (let* ((cx (+ row-x chord-w 8))
                       (cmd-str (if arg
                                    (format nil "~A ~S" (string-downcase (symbol-name cmd)) arg)
                                    (string-downcase (symbol-name cmd))))
                       (avail-w (max 40 (- btn-r-x cx 6)))
                       (shown-s (truncate-text cmd-str (max 8 (truncate avail-w 7)))))
                  (canvas-draw-text c shown-s cx (+ y 4) (bevel-ramp-fg cr) :font :mono-small)
                  (when cdesc
                    (pane-record-box pane cx y avail-w 22 cdesc 'desktop-command cmd-str)))
                ;; [REBIND] Motif raised button
                (canvas-fill-bevel-rect c btn-r-x (+ y 1) btn-r-w 21
                                        (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                        :bevel 2)
                (canvas-draw-text c "REBIND" (+ btn-r-x 9) (+ y 5) (bevel-ramp-fg cr) :font :ui-small)
                (pane-record-box pane btn-r-x (+ y 1) btn-r-w 21
                                 pair 'presentation-object (format nil "[REBIND:~A]" cmd)
                                 (lambda (hh e)
                                   (declare (ignore hh e))
                                   (setf (settings-capturing-p app) t
                                         (settings-capture-target app)
                                         (list cur-km mods ks cmd arg)
                                         (settings-app-status app)
                                         (format nil "Capturing new chord for ~A..." cmd))))
                ;; [UNBIND] Motif raised button
                (canvas-fill-bevel-rect c btn-u-x (+ y 1) btn-u-w 21
                                        (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                        :bevel 2)
                (canvas-draw-text c "UNBIND" (+ btn-u-x 8) (+ y 5) (bevel-ramp-fg cr) :font :ui-small)
                (pane-record-box pane btn-u-x (+ y 1) btn-u-w 21
                                 pair 'presentation-object (format nil "[UNBIND:~A]" cmd)
                                 (lambda (hh e)
                                   (declare (ignore hh e))
                                   (unbind-key cur-km mods ks)
                                   (auto-save-user-config)
                                   (setf (settings-app-status app)
                                         (format nil "Unbound ~A (~A) from ~S (saved)" chord cmd cur-km))))
                (incf shown)
                (incf (pane-ctx-cursor-y pane) row-h)))))
      (when (> total 0)
        (pane-draw-scrollbar pane (- (+ cx0 cw) sb-w 4) y-start sb-w (max 36 (- limit y-start))
                             total (max 1 shown) off)))))

(defun %render-settings-tab (app pane)
  (let* ((settings (sort (copy-list (list-settings)) #'string<
                         :key (lambda (s) (symbol-name (setting-name s))))))
    (pane-scroll-list
     pane settings
     (lambda (p s)
       (let* ((sname (setting-name s))
              (val (setting-value sname))
              (vtype (setting-value-type s))
              (def (setting-default-value s)))
         (pane-text-line p (format nil "~S = ~S   (default ~S, by ~S)"
                                   sname val def (setting-modified-by s))
                         :font :ui-bold)
         (pane-text-line p (setting-documentation s) :indent 8 :font :ui-small)
         (let ((controls '()))
           (cond
             ;; Integer range: (INTEGER LO HI)
             ((and (consp vtype) (eq (first vtype) 'integer))
              (let* ((lo (or (second vtype) 0))
                     (hi (or (third vtype) 1000))
                     (step (if (> (- hi lo) 100) 20 4)))
                (push (list (format nil "[-~D]" step) s 'presentation-object #x7DCFFFFF
                            (lambda (hh e)
                              (declare (ignore hh e))
                              (let ((nv (max lo (- (setting-value sname) step))))
                                (setf (setting-value sname :by :settings-ui) nv
                                      (settings-app-status app) (format nil "~S -> ~S" sname nv)))))
                      controls)
                (push (list (format nil "[+~D]" step) s 'presentation-object #x7DCFFFFF
                            (lambda (hh e)
                              (declare (ignore hh e))
                              (let ((nv (min hi (+ (setting-value sname) step))))
                                (setf (setting-value sname :by :settings-ui) nv
                                      (settings-app-status app) (format nil "~S -> ~S" sname nv)))))
                      controls)))
             ;; Enum: (MEMBER A B C)
             ((and (consp vtype) (eq (first vtype) 'member))
              (dolist (choice (cdr vtype))
                (let ((ch choice)
                      (active-p (eql choice val)))
                  (push (list (format nil "[~S]" ch) s 'presentation-object
                              (if active-p #x9ECE6AFF #x344363FF)
                              (lambda (hh e)
                                (declare (ignore hh e))
                                (setf (setting-value sname :by :settings-ui) ch
                                      (settings-app-status app) (format nil "~S -> ~S" sname ch))))
                        controls))))
             ;; Boolean
             ((eq vtype 'boolean)
              (dolist (choice '(t nil))
                (let ((ch choice)
                      (active-p (eq choice val)))
                  (push (list (if ch "[ON (T)]" "[OFF (NIL)]") s 'presentation-object
                              (if active-p #x9ECE6AFF #x344363FF)
                              (lambda (hh e)
                                (declare (ignore hh e))
                                (setf (setting-value sname :by :settings-ui) ch
                                      (settings-app-status app) (format nil "~S -> ~S" sname ch))))
                        controls))))
             ;; XKB Keyboard Options presets (live CapsLock -> L_Ctrl, Swap, Esc)
             ((eq sname :xkb-options)
              (dolist (spec '(("[Default]"        "")
                              ("[Caps -> L_Ctrl]" "ctrl:nocaps")
                              ("[Swap Caps/Ctrl]" "ctrl:swapcaps")
                              ("[Caps -> Esc]"    "caps:escape")))
                (destructuring-bind (lbl opt) spec
                  (let ((o opt)
                        (active-p (string= (or val "") opt)))
                    (push (list lbl s 'presentation-object
                                (if active-p #x9ECE6AFF #x344363FF)
                                (lambda (hh e)
                                  (declare (ignore hh e))
                                  (setf (setting-value sname :by :settings-ui) o
                                        (settings-app-status app)
                                        (format nil "XKB options live -> ~S" o))))
                          controls))))))
           ;; Always offer [RESET] and [EDIT SOURCE]
           (push (list "[RESET]" s 'presentation-object #xE0AF68FF
                       (lambda (hh e)
                         (declare (ignore hh e))
                         (setf (setting-value sname :by :default) def
                               (settings-app-status app) (format nil "Reset ~S -> ~S" sname def))))
                 controls)
           (push (list "[EDIT SOURCE]" s 'presentation-object #xBB9AF7FF
                       (lambda (hh e)
                         (declare (ignore hh e))
                         (invoke-command 'edit-source s)))
                 controls)
           (pane-pill-row p (nreverse controls) :indent 8 :font :mono-small :wrap-p t))
         (pane-divider p)))
     :bottom-margin 32 :min-row-h 62)))

(defmethod app-render ((app wm-settings-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (tab (settings-app-tab app)))
    (pane-header pane (app-title app)
                 :badge (if (settings-capturing-p app) "CAPTURE" (if (eq tab :keybinds) "KEYS" "CONF"))
                 :accent-rgba (if (settings-capturing-p app) #xE0AF68FF #x7DCFFFFF))

    ;; Top tab strip + Lisp config export/edit buttons
    (pane-pill-row
     pane
     (list (list "[KEYBINDS]" :keybinds 'presentation-object
                 (if (eq tab :keybinds) #x7DCFFFFF #x344363FF)
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (setf (settings-app-tab app) :keybinds
                         (native-window-scroll-offset (pane-ctx-window pane)) 0)))
           (list "[SETTINGS]" :settings 'presentation-object
                 (if (eq tab :settings) #x7DCFFFFF #x344363FF)
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (setf (settings-app-tab app) :settings
                         (settings-capturing-p app) nil
                         (native-window-scroll-offset (pane-ctx-window pane)) 0)))
           (list "[EXPORT CONFIG]" :export 'presentation-object #x9ECE6AFF
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (let ((p (export-user-config)))
                     (setf (settings-app-status app) (format nil "Exported Lisp config -> ~A" p)))))
           (list "[EDIT CONFIG]" :edit-cfg 'presentation-object #xBB9AF7FF
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (let ((p (settings-default-config-path)))
                     (unless (probe-file p) (export-user-config p))
                     (invoke-command 'edit-source p))))))
    (pane-divider pane)

    ;; Active tab body
    (if (eq tab :keybinds)
        (%render-keybinds-tab app pane)
        (%render-settings-tab app pane))

    ;; Bottom Motif status groove & bar
    (let* ((cr (theme-chrome-ramp (active-theme)))
           (cx0 (pane-ctx-content-x pane))
           (cw (pane-ctx-content-w pane))
           (fy (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 24)))
      (canvas-draw-groove c (+ cx0 2) fy (- cw 4) :orientation :horizontal
                          :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
      (canvas-draw-text c (truncate-text (settings-app-status app) (max 20 (truncate (- cw 16) 7)))
                        (+ cx0 6) (+ fy 5) (bevel-ramp-fg cr) :font :ui-small))))

(define-application wm-settings
    (:title "Settings & Keybinds" :default-activity :dev)
  "Interactive WM Settings & Keybinding Studio with press-to-rebind capture and Lisp config export."
  (make-instance 'wm-settings-app))
