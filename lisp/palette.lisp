(in-package #:generix.palette)

(defvar generix.session:*active-session*)

;;; ---------------------------------------------------------------------------
;;; 1. Palette Candidate Model & Fuzzy Matcher
;;; ---------------------------------------------------------------------------

(defclass palette-item ()
  ((kind      :initarg :kind      :initform :cmd :accessor palette-item-kind)
   (label     :initarg :label     :initform ""   :accessor palette-item-label)
   (detail    :initarg :detail    :initform ""   :accessor palette-item-detail)
   (object    :initarg :object    :initform nil  :accessor palette-item-object)
   (action-fn :initarg :action-fn :initform nil  :accessor palette-item-action-fn))
  (:documentation "CLOS palette/launcher candidate item (live-migratable across reloads)."))

(defun make-palette-item (&rest initargs)
  (apply #'make-instance 'palette-item initargs))

(defclass desktop-app-entry ()
  ((name       :initarg :name       :initform ""  :accessor desktop-app-name)
   (exec       :initarg :exec       :initform ""  :accessor desktop-app-exec)
   (comment    :initarg :comment    :initform ""  :accessor desktop-app-comment)
   (terminal-p :initarg :terminal-p :initform nil :accessor desktop-app-terminal-p)
   (path       :initarg :path       :initform ""  :accessor desktop-app-path))
  (:documentation "CLOS XDG .desktop application entry (live-migratable across reloads)."))

(defun make-desktop-app-entry (&rest initargs)
  (apply #'make-instance 'desktop-app-entry initargs))

(defvar *desktop-app-cache* nil)
(defvar *desktop-app-scanned-p* nil)

(defun %strip-desktop-field-codes (exec-str)
  "Strip XDG Desktop Entry %f/%F/%u/%U/%i/%c/%k field codes from EXEC-STR."
  (let ((out (make-string-output-stream))
        (len (length exec-str))
        (i 0))
    (loop while (< i len) do
      (let ((ch (char exec-str i)))
        (if (and (char= ch #\%) (< (1+ i) len))
            (let ((nx (char exec-str (1+ i))))
              (if (char= nx #\%)
                  (progn (write-char #\% out) (incf i 2))
                  (incf i 2)))
            (progn (write-char ch out) (incf i)))))
    (string-trim '(#\Space #\Tab) (get-output-stream-string out))))

(defun %parse-desktop-file (path)
  "Parse a freedesktop .desktop file into a DESKTOP-APP-ENTRY, or NIL if hidden/non-app."
  (ignore-errors
    (with-open-file (in path :direction :input :external-format :utf-8)
      (let ((in-entry nil)
            (type-ok nil)
            (hidden nil)
            (name nil)
            (exec nil)
            (comment "")
            (term nil))
        (loop for line = (read-line in nil nil) while line do
          (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
            (cond
              ((or (zerop (length trimmed)) (char= (char trimmed 0) #\#)) nil)
              ((char= (char trimmed 0) #\[)
               (if (string= trimmed "[Desktop Entry]")
                   (setf in-entry t)
                   (when in-entry (return))))
              (in-entry
               (let ((eq-pos (position #\= trimmed)))
                 (when eq-pos
                   (let ((k (subseq trimmed 0 eq-pos))
                         (v (subseq trimmed (1+ eq-pos))))
                     (cond
                       ((string= k "Type") (setf type-ok (string= v "Application")))
                       ((or (string= k "NoDisplay") (string= k "Hidden"))
                        (when (string-equal v "true") (setf hidden t)))
                       ((and (string= k "Name") (null name)) (setf name v))
                       ((and (string= k "Exec") (null exec)) (setf exec (%strip-desktop-field-codes v)))
                       ((and (string= k "Comment") (zerop (length comment))) (setf comment v))
                       ((string= k "Terminal") (setf term (string-equal v "true")))))))))))
        (when (and type-ok (not hidden) name exec (> (length name) 0) (> (length exec) 0))
          (make-desktop-app-entry :name name :exec exec :comment comment
                                  :terminal-p term :path (namestring path)))))))

(defun %xdg-application-dirs ()
  "Return deduplicated XDG application directories (user, system, and Flatpak exports)."
  (let* ((home (user-homedir-pathname))
         (data-home (let ((v (sb-ext:posix-getenv "XDG_DATA_HOME")))
                      (if (and v (> (length v) 0))
                          (pathname (if (char= (char v (1- (length v))) #\/)
                                        v
                                        (concatenate 'string v "/")))
                          (merge-pathnames ".local/share/" home))))
         (data-dirs-raw (or (sb-ext:posix-getenv "XDG_DATA_DIRS")
                            "/usr/local/share:/usr/share"))
         (raw-dirs (list (merge-pathnames "applications/" data-home)
                         (merge-pathnames ".local/share/flatpak/exports/share/applications/" home)
                         #P"/var/lib/flatpak/exports/share/applications/"))
         (seen (make-hash-table :test #'equal))
         (result '()))
    ;; Split XDG_DATA_DIRS on ':'
    (let ((start 0)
          (len (length data-dirs-raw)))
      (loop for i from 0 to len do
        (when (or (= i len) (char= (char data-dirs-raw i) #\:))
          (let ((seg (subseq data-dirs-raw start i)))
            (when (> (length seg) 0)
              (let ((dir (if (char= (char seg (1- (length seg))) #\/)
                             (concatenate 'string seg "applications/")
                             (concatenate 'string seg "/applications/"))))
                (setf raw-dirs (append raw-dirs (list (pathname dir)))))))
          (setf start (1+ i)))))
    (dolist (d raw-dirs)
      (let ((k (namestring d)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push d result))))
    (nreverse result)))

(defun refresh-desktop-apps ()
  "Scan system, user, and Flatpak XDG application directories for launchable .desktop apps."
  (let ((dirs (%xdg-application-dirs))
        (seen (make-hash-table :test #'equalp))
        (entries '()))
    (dolist (dir dirs)
      (dolist (p (ignore-errors (directory (merge-pathnames "*.desktop" dir))))
        (let ((ent (%parse-desktop-file p)))
          (when (and ent (not (gethash (desktop-app-name ent) seen)))
            (setf (gethash (desktop-app-name ent) seen) t)
            (push ent entries)))))
    (setf *desktop-app-cache* (sort entries #'string-lessp :key #'desktop-app-name)
          *desktop-app-scanned-p* t)
    *desktop-app-cache*))

(defun list-desktop-apps ()
  (unless *desktop-app-scanned-p*
    (refresh-desktop-apps))
  *desktop-app-cache*)

(defun launch-desktop-app (entry &optional display-name xdisplay-name)
  "Launch a DESKTOP-APP-ENTRY asynchronously with Generix's Wayland + XWayland environment."
  (let* ((cmd (desktop-app-exec entry))
         (exec-argv (if (desktop-app-terminal-p entry)
                        (or (terminal-command-argv cmd)
                            (list "/bin/sh" "-c" cmd))
                        (list "/bin/sh" "-c" cmd)))
         (env-args (append (when (and (stringp display-name) (> (length display-name) 0))
                             (list (format nil "WAYLAND_DISPLAY=~A" display-name)))
                           (when (and (stringp xdisplay-name) (> (length xdisplay-name) 0))
                             (list (format nil "DISPLAY=~A" xdisplay-name)))
                           (list "XDG_SESSION_TYPE=wayland"
                                 "XDG_CURRENT_DESKTOP=generix"
                                 "MOZ_ENABLE_WAYLAND=1"
                                 "QT_QPA_PLATFORM=wayland"
                                 "WINIT_UNIX_BACKEND=wayland")
                           exec-argv)))
    (ignore-errors
      (sb-ext:run-program "/usr/bin/env" env-args :wait nil :output nil :error nil))
    entry))

(defun %fuzzy-score (query text)
  "Return an integer score if QUERY matches TEXT (prefix > substring > subsequence), or NIL."
  (let ((qlen (length query))
        (tlen (length text)))
    (cond
      ((zerop qlen) 100)
      ((> qlen tlen) nil)
      (t
       (let ((ql (string-downcase query))
             (tl (string-downcase text)))
         (cond
           ((string= ql tl) 1000)
           ((and (<= qlen tlen) (string= ql (subseq tl 0 qlen))) 800)
           ((search ql tl) (- 600 (search ql tl)))
           (t
            ;; Ordered subsequence match
            (let ((qi 0) (score 200) (last-hit -1))
              (loop for ti from 0 below tlen
                    while (< qi qlen) do
                      (when (char= (char tl ti) (char ql qi))
                        (when (= ti (1+ last-hit)) (incf score 15))
                        (setf last-hit ti)
                        (incf qi)))
              (when (= qi qlen) score)))))))))

(defun %collect-project-files ()
  "Collect source files under the :generix repository root for instant fuzzy file opening."
  (let ((root (ignore-errors (asdf:system-source-directory :generix)))
        (files '()))
    (when root
      (dolist (pat '("lisp/*.lisp" "apps/*/*.lisp" "c/*.c" "c/*.cpp" "c/*.h" "tests/*.lisp" "docs/*.md" "scripts/*"
                     "Makefile" "README.md" "generix.asd"))
        (dolist (p (ignore-errors (directory (merge-pathnames pat root))))
          (unless (uiop:directory-pathname-p p)
            (let* ((full (namestring p))
                   (rstr (namestring root))
                   (rel (if (and (>= (length full) (length rstr))
                                 (string= rstr (subseq full 0 (length rstr))))
                            (subseq full (length rstr))
                            (file-namestring p))))
              (push (cons rel p) files))))))
    (sort files #'string< :key #'car)))

;;; ---------------------------------------------------------------------------
;;; 2. Floating Command / File / Symbol / Buffer Palette Application
;;; ---------------------------------------------------------------------------

(eval-when (:load-toplevel :execute)
  ;; ASDF replaces methods with matching specializers. The old concrete methods
  ;; would otherwise shadow the shared chooser and UI-WINDOW-APP after a live upgrade.
  (dolist (name '(command-palette-app run-launcher-app))
    (let ((class (find-class name nil)))
      (when (and class (not (subtypep name 'ui-window-app)))
        (dolist (spec '((app-render t) (app-handle-key t t t t t t)
                        (app-handle-click t t t) (app-handle-scroll t t t t t)))
          (let* ((gf (fdefinition (first spec)))
                 (method (find-method gf nil (cons class (mapcar #'find-class (rest spec))) nil)))
            (when method (remove-method gf method))))))))

(defclass candidate-chooser (ui-window-app)
  ((field :initform (make-instance 'ui-text-input :weight 1) :reader chooser-field)
   (count-label :initform (make-instance 'ui-label) :reader chooser-count-label)
   (rows :initform (make-instance 'ui-vstack :padding 0 :gap 0) :reader chooser-rows)
   (view :initform nil :accessor chooser-view)
   (engine :initform nil :accessor chooser-engine)))

(defclass command-palette-app (candidate-chooser)
  ((query          :initform ""  :accessor palette-query :reader chooser-query)
   (all-items      :initform nil :accessor %palette-all-items)
   (results        :initform nil :accessor palette-results :reader chooser-results)
   (selected-index :initform 0   :accessor palette-selected-index :reader chooser-index)
   (on-close       :initarg :on-close :initform nil :accessor %palette-on-close))
  (:documentation "Floating fuzzy Command, File, Window, Buffer, and Discovery Palette (Super+p / M-x)."))

(defmethod app-title ((app command-palette-app))
  (declare (ignore app))
  "Command Palette")

(defun %refilter-palette (app)
  (let* ((raw (string-trim '(#\Space) (palette-query app)))
         (prefix (when (> (length raw) 0) (char raw 0)))
         (filter-kinds (case prefix
                         (#\> '(:cmd :app))
                         (#\! '(:desk))
                         (#\@ '(:file))
                         (#\# '(:win :buf))
                         (#\? '(:proto :setting :keymap))
                         (otherwise nil)))
         (q (if filter-kinds (string-trim '(#\Space) (subseq raw 1)) raw))
         (scored '()))
    (dolist (it (%palette-all-items app))
      (when (or (null filter-kinds) (member (palette-item-kind it) filter-kinds))
        (let* ((s1 (%fuzzy-score q (palette-item-label it)))
               (s2 (%fuzzy-score q (palette-item-detail it)))
               (best (cond ((and s1 s2) (max s1 (truncate s2 2)))
                           (s1 s1)
                           (s2 (truncate s2 2))
                           (t nil))))
          (when best
            (push (cons best it) scored)))))
    (setf scored (sort scored #'> :key #'car)
          (palette-results app) (mapcar #'cdr scored)
          (palette-selected-index app) 0)))

(defun native-launch-item (descriptor engine &key command-palette-p)
  ;; Prefer the app's opening command: it knows about singleton windows,
  ;; workspace membership, and app-specific initialization.
  (let* ((name (application-name descriptor))
         (opener (or (cdr (assoc (symbol-name name)
                                 '(("LISP-WORKBENCH" . "OPEN-WORKBENCH") ("WM-SETTINGS" . "OPEN-SETTINGS")
                                   ("DOCUMENT-EXAMINER" . "LAUNCH-DOCS-WINDOW") ("LISP-EDITOR" . "OPEN-EDITOR")
                                   ("LISP-SHELL" . "OPEN-SHELL") ("PRESENTATION-LISTENER" . "OPEN-LISTENER")
                                   ("OBJECT-INSPECTOR" . "OPEN-INSPECTOR") ("RUN-LAUNCHER" . "OPEN-LAUNCHER")
                                   ("COMMAND-PALETTE" . "OPEN-PALETTE") ("SWITCHYARD-DESK" . "OPEN-SWITCHYARD"))
                                 :test #'string=))
                     (format nil "OPEN-~A" name)))
         (cmd (find opener (list-commands) :key (lambda (c) (symbol-name (command-name c))) :test #'string=)))
    (make-palette-item
     :kind :app :label (if command-palette-p (format nil "launch ~(~A~)" name) (application-title descriptor))
     :detail (if command-palette-p (application-title descriptor) (format nil "Generix  ~A  ~A" name opener))
     :object descriptor
     :action-fn (lambda ()
                  (if cmd (invoke-command (command-name cmd) nil)
                      (let ((win (launch-application name engine)))
                        (push win (generix.session:session-native-windows generix.session:*active-session*))
                        (invoke-command 'focus-window (window-entry win))
                        win))))))

(defun palette-refresh-candidates (app engine &optional editor-app)
  "Populate live candidates across commands, apps, windows, buffers, files, and registries."
  (let ((items '()))
    ;; 1) Live Commands
    (dolist (cd (list-commands))
      (let ((cname (command-name cd)))
        (push (make-palette-item
               :kind :cmd
               :label (string-downcase (symbol-name cname))
               :detail (format nil "~@[ (~A)~] ~A"
                               (command-keybinding-hint cd)
                               (command-documentation cd))
               :object cd
               :action-fn (lambda () (invoke-command cname nil)))
              items)))
    (dolist (ad (list-applications))
      (unless (eq (application-name ad) 'command-palette)
        (push (native-launch-item ad engine :command-palette-p t) items)))
    ;; 2b) Installed Linux XDG .desktop Applications
    (let ((disp (ignore-errors (backend-display-name (engine-backend engine))))
          (xdisp (ignore-errors (backend-xwayland-display (engine-backend engine)))))
      (dolist (dapp (list-desktop-apps))
        (let ((da dapp))
          (push (make-palette-item
                 :kind :desk
                 :label (desktop-app-name da)
                 :detail (if (> (length (desktop-app-comment da)) 0)
                             (desktop-app-comment da)
                             (desktop-app-exec da))
                 :object da
                 :action-fn (lambda () (launch-desktop-app da disp xdisp)))
                items))))
    ;; 3) Active Windows across all Activities
    (dolist (surf (engine-list-all-active-surfaces engine))
      (unless (string= (surface-entry-app-id surf) "command-palette")
        (let ((s surf))
          (push (make-palette-item
                 :kind :win
                 :label (surface-entry-title s)
                 :detail (format nil "[~S] ~A~A"
                                 (surface-entry-activity s)
                                 (surface-entry-kind s)
                                 (if (surface-entry-floating-p s) " FLOAT" ""))
                 :object s
                 :action-fn (lambda ()
                              (unless (eq (surface-entry-activity s) (engine-active-activity engine))
                                (invoke-command 'switch-activity (surface-entry-activity s)))
                              (invoke-command 'focus-window s)))
                items))))
    ;; 4) Open Editor Buffers
    (when editor-app
      (dolist (buf (editor-buffers editor-app))
        (let ((b buf))
          (push (make-palette-item
                 :kind :buf
                 :label (format nil "buffer ~A" (buffer-name b))
                 :detail (format nil "~A (~S)" (buffer-package-name b) (buffer-sandbox-mode b))
                 :object b
                 :action-fn (lambda ()
                              (invoke-command 'open-editor nil)
                              (setf (editor-current-buffer editor-app) b)))
                items))))
    ;; 4b) Live Nyxt Buffers & Bookmarks (when generix/nyxt-bridge is loaded)
    (let ((pkg (find-package :generix.nyxt-bridge)))
      (when pkg
        (let ((fn (find-symbol "NYXT-PALETTE-CANDIDATES" pkg)))
          (when (and fn (fboundp fn))
            (dolist (cand (ignore-errors (funcall fn)))
              (push cand items))))))
    ;; 5) Project Files
    (dolist (pair (%collect-project-files))
      (let ((rel (car pair))
            (path (cdr pair)))
        (push (make-palette-item
               :kind :file
               :label rel
               :detail "Open in Lisp Editor"
               :object path
               :action-fn (lambda () (invoke-command 'edit-source path)))
              items)))
    ;; 6) Protocols, Settings & Keymaps
    (dolist (p (list-protocols))
      (let ((pr p))
        (push (make-palette-item
               :kind :proto
               :label (format nil "protocol ~A" (string-downcase (symbol-name (protocol-name pr))))
               :detail (format nil "~D generics" (length (protocol-operations pr)))
               :object pr
               :action-fn (lambda () (invoke-command 'inspect-anything pr)))
              items)))
    (dolist (s (list-settings))
      (let ((sd s))
        (push (make-palette-item
               :kind :setting
               :label (format nil "setting ~S" (setting-name sd))
               :detail (format nil "= ~S" (setting-value (setting-name sd)))
               :object sd
               :action-fn (lambda () (invoke-command 'inspect-anything sd)))
              items)))
    (dolist (km (list-keymaps))
      (let ((k km))
        (push (make-palette-item
               :kind :keymap
               :label (format nil "keymap ~S" (keymap-name k))
               :detail (format nil "~D bindings" (hash-table-count (keymap-bindings k)))
               :object k
               :action-fn (lambda () (invoke-command 'inspect-anything k)))
              items)))
    (setf (%palette-all-items app) (nreverse items)
          (palette-query app) ""
          (palette-selected-index app) 0)
    (%refilter-palette app)
    (length (palette-results app))))

(defun palette-execute-selected (app win eng)
  "Execute the currently highlighted palette candidate and close the floating palette."
  (declare (ignore eng))
  (let* ((res (palette-results app))
         (idx (palette-selected-index app))
         (chosen (and res (< idx (length res)) (nth idx res))))
    ;; Close palette first so focus/layout changes apply cleanly to target
    (invoke-command 'close-window (window-entry win))
    (when (and chosen (functionp (palette-item-action-fn chosen)))
      (funcall (palette-item-action-fn chosen)))
    chosen))

(define-application command-palette
    (:title "Command Palette" :default-activity :dev)
  "Floating fuzzy launcher for commands, apps, files, windows, buffers, and live desktop registries."
  (make-instance 'command-palette-app))

;;; ---------------------------------------------------------------------------
;;; 3. Dedicated dmenu-Style Run Launcher (Super+Space / Super+r)
;;; ---------------------------------------------------------------------------

(defvar *path-bin-cache* nil)
(defvar *path-bin-scanned-p* nil)

(defun %split-colon-path (str)
  (let ((res '()) (start 0) (len (length str)))
    (loop for i from 0 to len do
      (when (or (= i len) (char= (char str i) #\:))
        (when (> i start)
          (push (subseq str start i) res))
        (setf start (1+ i))))
    (nreverse res)))

(defun refresh-path-executables ()
  "Scan $PATH directories once and cache sorted unique executable command names (dmenu_run style)."
  (let ((path-str (or (sb-ext:posix-getenv "PATH") "/usr/local/bin:/usr/bin:/bin"))
        (seen (make-hash-table :test #'equal))
        (bins '()))
    (dolist (dir (%split-colon-path path-str))
      (let ((dp (ignore-errors (uiop:ensure-directory-pathname dir))))
        (when dp
          (dolist (p (ignore-errors (directory (merge-pathnames (make-pathname :name :wild :type :wild) dp))))
            (unless (uiop:directory-pathname-p p)
              (let ((name (file-namestring p)))
                (when (and name (> (length name) 0) (not (gethash name seen)))
                  (setf (gethash name seen) t)
                  (push name bins))))))))
    (setf *path-bin-cache* (sort bins #'string<)
          *path-bin-scanned-p* t)
    *path-bin-cache*))

(defun list-path-executables ()
  (unless *path-bin-scanned-p*
    (refresh-path-executables))
  *path-bin-cache*)

(defun %spawn-raw-command (cmd-str display-name xdisplay-name)
  "Launch an arbitrary shell command line asynchronously with Generix's Wayland/XWayland env."
  (let ((env-args (append (when (and (stringp display-name) (> (length display-name) 0))
                            (list (format nil "WAYLAND_DISPLAY=~A" display-name)))
                          (when (and (stringp xdisplay-name) (> (length xdisplay-name) 0))
                            (list (format nil "DISPLAY=~A" xdisplay-name)))
                          (list "XDG_SESSION_TYPE=wayland"
                                "XDG_CURRENT_DESKTOP=generix"
                                "MOZ_ENABLE_WAYLAND=1"
                                "QT_QPA_PLATFORM=wayland"
                                "WINIT_UNIX_BACKEND=wayland"
                                "/bin/sh" "-c" cmd-str))))
    (ignore-errors
      (sb-ext:run-program "/usr/bin/env" env-args :wait nil :output nil :error nil))
    cmd-str))

(defclass run-launcher-app (candidate-chooser)
  ((query          :initform ""  :accessor launcher-query :reader chooser-query)
   (all-items      :initform nil :accessor %launcher-all-items)
   (results        :initform nil :accessor launcher-results :reader chooser-results)
   (selected-index :initform 0   :accessor launcher-selected-index :reader chooser-index)
   (display-name   :initform ""  :accessor %launcher-display-name)
   (xdisplay-name  :initform ""  :accessor %launcher-xdisplay-name))
  (:documentation "Fast dmenu-style application & $PATH executable launcher (Super+Space / Super+r)."))

(defmethod app-title ((app run-launcher-app))
  (declare (ignore app))
  "Run Launcher (dmenu)")

(defun %refilter-launcher (app)
  (let* ((q (string-trim '(#\Space #\Tab) (launcher-query app)))
         (sp (position #\Space q))
         (prog-q (if sp (subseq q 0 sp) q))
         (scored '()))
    (dolist (it (%launcher-all-items app))
      (let* ((kind (palette-item-kind it)) (native (member kind '(:app :cmd)))
             (term (if (eq kind :bin) prog-q q))
             (s1 (%fuzzy-score term (palette-item-label it)))
             (s2 (when (or native (eq kind :desk)) (%fuzzy-score term (palette-item-detail it))))
             ;; An actual multiword application name outranks a binary that
             ;; matched only the first word. Preserve raw commands with arguments.
             (title-match (and sp (search q (palette-item-label it) :test #'char-equal)))
             (bonus (cond ((and title-match (or native (eq kind :desk))) 1100)
                          (native 80) ((eq kind :desk) 40) (t 0)))
             (best (cond ((and s1 s2) (+ bonus (max s1 (truncate s2 2))))
                         (s1 (+ bonus s1))
                         (s2 (+ bonus (truncate s2 2)))
                         (t nil))))
        (when best
          (push (cons best it) scored))))
    (setf scored (sort scored #'> :key #'car)
          (launcher-results app) (mapcar #'cdr (subseq scored 0 (min 60 (length scored))))
          (launcher-selected-index app) 0)))

(defun launcher-refresh-candidates (app engine)
  "Collect native applications, workspace commands, XDG desktop entries and PATH executables."
  (let ((disp (ignore-errors (backend-display-name (engine-backend engine))))
        (xdisp (ignore-errors (backend-xwayland-display (engine-backend engine))))
        (seen-names (make-hash-table :test #'equalp))
        (items '()))
    (setf (%launcher-display-name app) (or disp "")
          (%launcher-xdisplay-name app) (or xdisp ""))
    (dolist (app (list-applications))
      (push (native-launch-item app engine) items))
    (dolist (spec '(("Theme Switcher" "SWITCH-THEME") ("Docs" "LAUNCH-DOCS-WINDOW")
                    ("Files" "OPEN-FILE-BROWSER") ("Processes" "OPEN-PROCESS-INSPECTOR")
                    ("Inspection Mode" "TOGGLE-INSPECTION-MODE")))
      (let ((cmd (find (second spec) (list-commands)
                       :key (lambda (c) (symbol-name (command-name c))) :test #'string=)))
        (when cmd
          (push (make-palette-item :kind :cmd :label (first spec) :detail (command-documentation cmd)
                                   :object cmd :action-fn (lambda () (invoke-command (command-name cmd) nil)))
                items))))
    ;; XDG desktop applications and PATH executables.
    (dolist (dapp (list-desktop-apps))
      (let ((da dapp))
        (setf (gethash (desktop-app-name da) seen-names) t)
        (push (make-palette-item
               :kind :desk
               :label (desktop-app-name da)
               :detail (if (> (length (desktop-app-comment da)) 0)
                           (desktop-app-comment da)
                           (desktop-app-exec da))
               :object da
               :action-fn (lambda () (launch-desktop-app da disp xdisp)))
              items)))
    ;; 2) All executables on $PATH (dmenu_run parity)
    (dolist (bin (list-path-executables))
      (unless (gethash bin seen-names)
        (let ((b bin))
          (push (make-palette-item
                 :kind :bin
                 :label b
                 :detail "Executable on $PATH"
                 :object b
                 :action-fn (lambda () (%spawn-raw-command b disp xdisp)))
                items))))
    (setf (%launcher-all-items app) (nreverse items)
          (launcher-query app) ""
          (launcher-selected-index app) 0)
    (%refilter-launcher app)
    (length (launcher-results app))))

(defun launcher-execute-selected (app win eng &key force-raw-p)
  "Launch highlighted app/binary (or raw typed command if FORCE-RAW-P or arguments present)."
  (let* ((raw (string-trim '(#\Space #\Tab) (launcher-query app)))
         (res (launcher-results app))
         (idx (launcher-selected-index app))
         (chosen (and (not force-raw-p)
                      res (< idx (length res))
                      (or (null (position #\Space raw))
                          (and (member (palette-item-kind (nth idx res)) '(:app :cmd :desk))
                               (search raw (palette-item-label (nth idx res)) :test #'char-equal)))
                      (nth idx res))))
    (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
    (invoke-command 'close-window (window-entry win))
    (cond
      (chosen
       (when (functionp (palette-item-action-fn chosen))
         (funcall (palette-item-action-fn chosen)))
       chosen)
      ((> (length raw) 0)
       (%spawn-raw-command raw (%launcher-display-name app) (%launcher-xdisplay-name app))
       raw)
      (t nil))))

(defclass candidate-viewport (ui-scroll-view) ())

(defmethod ui-measure ((view candidate-viewport) width height)
  ;; The list takes the space remaining below the search field and above the hints.
  (values 42 42))

(defmethod ui-render :before ((view candidate-viewport) canvas theme root)
  (canvas-fill-rect canvas (ui-draw-x view root) (ui-draw-y view root) (ui-w view) (ui-h view)
                    (theme-well-base theme)))

(defclass empty-results-label (ui-label) ())
(defmethod ui-render ((label empty-results-label) canvas theme root)
  (canvas-draw-text canvas (ui-label-text label) (+ 6 (ui-draw-x label root))
                    (+ 4 (ui-draw-y label root)) (theme-well-fg theme) :font :ui))

(defclass candidate-row (ui-presentation-chip)
  ((app :initarg :app :reader row-app)
   (index :initarg :index :reader row-index)))

(defparameter *candidate-height* 25)

(defmethod ui-measure ((row candidate-row) width height)
  (values 0 *candidate-height*))

(defun candidate-badge (kind)
  (case kind
    (:cmd "CMD") (:app "APP") (:desk "DESK") (:win "WIN") (:buf "BUF")
    (:file "FILE") (:proto "PROTO") (:setting "SET") (:keymap "KEYMAP")
    (:bin "BIN") (otherwise "ITEM")))

(defmethod ui-render ((row candidate-row) canvas theme root)
  (let* ((item (ui-object row)) (x (ui-draw-x row root)) (y (ui-draw-y row root))
         (selected (= (row-index row) (chooser-index (row-app row))))
         (active (or selected (eq row (ui-hovered-node root))))
         (ramp (if active (theme-active-ramp theme) (theme-chrome-ramp theme)))
         (fg (if active (bevel-ramp-fg ramp) (theme-well-fg theme)))
         (detail-x (+ x (max 150 (floor (ui-w row) 2)))))
    (canvas-fill-rect canvas x y (ui-w row) (ui-h row)
                      (if active (bevel-ramp-base ramp) (theme-well-base theme)))
    (canvas-draw-text canvas (candidate-badge (palette-item-kind item)) (+ x 8) (+ y 6)
                      (if active fg (theme-syn-kw theme)) :font :mono-small)
    (with-canvas-clip (canvas (+ x 62) y (max 0 (- detail-x x 68)) (ui-h row))
      (canvas-draw-text canvas (palette-item-label item) (+ x 62) (+ y 4) fg :font :ui))
    (canvas-draw-text canvas (palette-item-detail item) detail-x (+ y 5)
                      (if active fg (theme-muted-fg theme)) :font :ui-small)))

(defmethod select-candidate ((app command-palette-app) index)
  (setf (palette-selected-index app) index))
(defmethod select-candidate ((app run-launcher-app) index)
  (setf (launcher-selected-index app) index))

(defmethod execute-candidate ((app command-palette-app) win engine raw-p)
  (declare (ignore raw-p))
  (palette-execute-selected app win engine))
(defmethod execute-candidate ((app run-launcher-app) win engine raw-p)
  (launcher-execute-selected app win engine :force-raw-p raw-p))

(defun activate-candidate (row)
  (let ((app (row-app row)))
    (select-candidate app (row-index row))
    (execute-candidate app (generix.ui::root-window (ui-app-root app)) (chooser-engine app) nil)))

(defun refresh-candidate-rows (app)
  (let ((results (chooser-results app)))
    (setf (ui-label-text (chooser-count-label app)) (format nil "~D matches" (length results))
          (ui-scroll-y (chooser-view app)) 0)
    (ui-rebuild-children
     (chooser-rows app)
     (if results
         (loop for item in results for index from 0
               collect (make-instance 'candidate-row :app app :index index
                                      :object item :ptype 'presentation-object
                                      :label (palette-item-label item) :action #'activate-candidate))
         (list (make-instance 'empty-results-label :text (if (typep app 'run-launcher-app)
                                                  "Enter runs the typed command"
                                                  "No matching candidates")))))))

(defmethod (setf palette-results) :after (items (app command-palette-app))
  (refresh-candidate-rows app))
(defmethod (setf launcher-results) :after (items (app run-launcher-app))
  (refresh-candidate-rows app))

(defun reveal-selection (app index)
  (let* ((view (chooser-view app)) (offset (ui-scroll-y view))
         (height (max *candidate-height* (generix.ui::viewport-height view)))
         (y (* index *candidate-height*)))
    (setf (ui-scroll-y view) (max 0 (min y (max offset (- (+ y *candidate-height*) height)))))))

(defmethod (setf palette-selected-index) :after (index (app command-palette-app))
  (reveal-selection app index))
(defmethod (setf launcher-selected-index) :after (index (app run-launcher-app))
  (reveal-selection app index))

(defun sync-query-field (app text)
  (let ((field (chooser-field app)))
    (unless (eq text (ui-value field))
      (setf (ui-value field) text)
      (generix.ui::text-move field (length text) nil))))

(defmethod (setf palette-query) :after (text (app command-palette-app))
  (sync-query-field app text))
(defmethod (setf launcher-query) :after (text (app run-launcher-app))
  (sync-query-field app text))

(defmethod edit-query ((app command-palette-app) text)
  (setf (palette-query app) text)
  (%refilter-palette app))
(defmethod edit-query ((app run-launcher-app) text)
  (setf (launcher-query app) text)
  (%refilter-launcher app))

(defun initialize-chooser-view (app)
  (let* ((launcher (typep app 'run-launcher-app))
         (field (chooser-field app))
         (view (make-instance 'candidate-viewport :weight 1 :children (list (chooser-rows app)))))
    (setf (chooser-view app) view)
    (ui-attach (ui-app-root app)
      (make-instance 'ui-vstack :padding 8 :gap 5 :children
        (list (make-instance 'ui-hstack :padding 0 :children
                (list (make-instance 'ui-label :text (if launcher "Run" "Search"))
                      field (chooser-count-label app)))
              view
              (make-instance 'ui-label :text
                (if launcher "Tab / arrows   Select     Enter   Launch     Shift+Enter   Run exact     Esc   Close"
                    "> Commands     ! Apps     @ Files     # Windows & buffers     ? Discover")))))
    (sync-query-field app (chooser-query app))
    (refresh-candidate-rows app)
    (reveal-selection app (chooser-index app))
    (ui-focus (ui-app-root app) field)))

(defmethod shared-initialize :after ((app candidate-chooser) slots &key)
  (when (or (eq slots t) (member 'field slots))
    (initialize-chooser-view app)))

(defmethod app-pointer-button :before ((app candidate-chooser) win eng x y button state mods)
  (setf (chooser-engine app) eng))

(defmethod app-handle-scroll ((app candidate-chooser) win eng dx dy discrete)
  (let ((delta (normalize-scroll-steps dy discrete)) (count (length (chooser-results app))))
    (when (and (plusp count) (not (zerop delta)))
      (select-candidate app (max 0 (min (1- count) (+ (chooser-index app) delta))))
      t)))

(defmethod app-handle-click ((app candidate-chooser) win eng box)
  (let ((index (position (presentation-box-object box) (chooser-results app))))
    (when index
      (select-candidate app index)
      (execute-candidate app win eng nil))))

(defmethod app-handle-key ((app candidate-chooser) win eng kc ks mods state)
  (when (= state +hal-key-pressed+)
    (let* ((ctrl (logbitp 2 mods)) (count (length (chooser-results app)))
           (delta (cond ((or (= ks #xff54) (and ctrl (member ks '(#x6e #x6a)))
                             (and (= ks #xff09) (typep app 'run-launcher-app))) 1)
                        ((or (= ks #xff52) (and ctrl (member ks '(#x70 #x6b)))) -1))))
      (cond ((= ks #xff1b)
             (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
             (invoke-command 'close-window (window-entry win)) t)
            ((= ks #xff0d) (execute-candidate app win eng (logbitp 0 mods)) t)
            (delta
             (when (plusp count) (select-candidate app (mod (+ (chooser-index app) delta) count)))
             t)
            (t
             (let* ((field (chooser-field app)) (old (ui-value field))
                    (generix.ui::*input-engine* eng)
                    (handled (ui-handle-key field kc ks mods state)))
               (when handled
                 (ui-focus (ui-app-root app) field)
                 (unless (eq old (ui-value field)) (edit-query app (ui-value field))))
               handled))))))

(defmethod app-repeatable-key-p ((app candidate-chooser) ks mods)
  (or (and (zerop mods) (member ks '(#xff52 #xff54))) (call-next-method)))

(define-application run-launcher
    (:title "Run Launcher (dmenu)" :default-activity :dev)
  "Launch native apps, workspace commands, installed desktop entries and PATH executables."
  (make-instance 'run-launcher-app))
