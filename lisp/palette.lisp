(in-package #:generix.palette)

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
      (dolist (pat '("lisp/*.lisp" "c/*.c" "c/*.h" "tests/*.lisp" "docs/*.md" "scripts/*"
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

(defclass command-palette-app ()
  ((query          :initform ""  :accessor palette-query)
   (all-items      :initform nil :accessor %palette-all-items)
   (results        :initform nil :accessor palette-results)
   (selected-index :initform 0   :accessor palette-selected-index)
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
    ;; 2) Native Applications
    (dolist (ad (list-applications))
      (let ((aname (application-name ad)))
        (unless (eq aname 'command-palette)
          (push (make-palette-item
                 :kind :app
                 :label (format nil "launch ~A" (string-downcase (symbol-name aname)))
                 :detail (application-title ad)
                 :object ad
                 :action-fn (lambda ()
                              (case aname
                                (lisp-editor (invoke-command 'open-editor nil))
                                (lisp-shell  (invoke-command 'open-shell nil))
                                (wm-settings (invoke-command 'open-settings nil))
                                (document-examiner (invoke-command 'launch-docs-window nil))
                                (otherwise (launch-application aname engine)))))
                items))))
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

;;; ---------------------------------------------------------------------------
;;; 3. APPLICATION-PROTOCOL Methods (Render, Key, Click, Scroll)
;;; ---------------------------------------------------------------------------

(defun %kind-badge (kind)
  (case kind
    (:cmd     (values "[CMD]"    #xE0AF68FF))
    (:app     (values "[APP]"    #xBB9AF7FF))
    (:desk    (values "[DESK]"   #xF7768EFF))
    (:win     (values "[WIN]"    #x7DCFFFFF))
    (:buf     (values "[BUF]"    #x7AA2F7FF))
    (:file    (values "[FILE]"   #x9ECE6AFF))
    (:proto   (values "[PROTO]"  #x7AA2F7FF))
    (:setting (values "[SET]"    #x7DCFFFFF))
    (:keymap  (values "[KEYMAP]" #xBB9AF7FF))
    (otherwise (values "[ITEM]"  #x9AA5CEFF))))

(defmethod app-handle-scroll ((app command-palette-app) win eng dx dy discrete)
  (declare (ignore eng dx))
  (let ((delta (normalize-scroll-steps dy discrete))
        (n (length (palette-results app))))
    (when (and (> n 0) (/= delta 0))
      (setf (palette-selected-index app)
            (max 0 (min (1- n) (+ (palette-selected-index app) delta)))
            (native-window-dirty-p win) t)
      t)))

(defmethod app-handle-click ((app command-palette-app) win eng box)
  (let ((idx (position (presentation-box-object box) (palette-results app))))
    (when idx
      (setf (palette-selected-index app) idx)
      (palette-execute-selected app win eng))))

(defmethod app-handle-key ((app command-palette-app) win eng kc ks mods st)
  (declare (ignore kc))
  (when (= st +hal-key-pressed+)
    (let ((ctrl-p (logtest mods #x04))
          (n (length (palette-results app))))
      (cond
        ((= ks #xFF1B) ;; Escape -> close palette
         (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
         (invoke-command 'close-window (window-entry win))
         t)
        ((= ks #xFF0D) ;; Return -> execute selected
         (palette-execute-selected app win eng)
         t)
        ((or (= ks #xFF54) (and ctrl-p (or (= ks #x6E) (= ks #x6A)))) ;; Down / C-n / C-j
         (when (> n 0)
           (setf (palette-selected-index app) (mod (1+ (palette-selected-index app)) n)))
         t)
        ((or (= ks #xFF52) (and ctrl-p (or (= ks #x70) (= ks #x6B)))) ;; Up / C-p / C-k
         (when (> n 0)
           (setf (palette-selected-index app) (mod (1- (palette-selected-index app)) n)))
         t)
        ((= ks #xFF08) ;; BackSpace
         (let ((q (palette-query app)))
           (when (> (length q) 0)
             (setf (palette-query app) (subseq q 0 (1- (length q))))
             (%refilter-palette app)))
         t)
        ((and (>= ks #x20) (<= ks #x7E) (not ctrl-p))
         (setf (palette-query app)
               (concatenate 'string (palette-query app) (string (code-char ks))))
         (%refilter-palette app)
         t)
        (t nil)))))

(defmethod app-render ((app command-palette-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (res (palette-results app))
         (sel (palette-selected-index app))
         (n (length res)))
    (pane-header pane "Command & File Palette"
                 :badge (format nil "~D MATCH" n))
    ;; Search input sunken well
    (pane-input-box pane "M-x / !app >cmd @file #win ?doc: " (palette-query app)
                    :focused-p t)
    ;; Filtered candidates list inside sunken Motif well
    (let* ((cx (pane-ctx-content-x pane))
           (cw (pane-ctx-content-w pane))
           (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
           (well-x (+ cx 4))
           (y0 (pane-ctx-cursor-y pane))
           (well-w (max 80 (- cw 8)))
           (well-h (max 36 (- cy-end y0 24)))
           (row-h 24)
           (vis (max 1 (truncate (- well-h 6) row-h)))
           (scroll (max 0 (min (max 0 (- n vis)) (- sel (truncate vis 2))))))
      (canvas-fill-bevel-rect c well-x y0 well-w well-h
                              (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (if (null res)
          (canvas-draw-text c "No matching commands, files, windows, or symbols."
                            (+ well-x 8) (+ y0 8) (theme-muted-fg th) :font :ui)
          (dotimes (r (min vis (- n scroll)))
            (let* ((idx (+ scroll r))
                   (it (nth idx res))
                   (ry (+ y0 3 (* r row-h)))
                   (sel-p (= idx sel)))
              (multiple-value-bind (badge bcol) (%kind-badge (palette-item-kind it))
                (when sel-p
                  (canvas-fill-bevel-rect c (+ well-x 3) ry (- well-w 6) (- row-h 2)
                                          (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                                          :bevel 1))
                (canvas-draw-text c badge (+ well-x 8) (+ ry 4)
                                  (if sel-p (bevel-ramp-fg ar) bcol) :font :mono-small)
                (let* ((lx (+ well-x 72))
                       (lbl (truncate-text (palette-item-label it) 30))
                       (dx (+ lx (measure-text lbl :font :mono) 12)))
                  (canvas-draw-text c lbl lx (+ ry 4)
                                    (if sel-p (bevel-ramp-fg ar) (theme-well-fg th)) :font :mono)
                  (when (< dx (- (+ well-x well-w) 18))
                    (canvas-draw-text c (truncate-text (palette-item-detail it)
                                                       (max 4 (truncate (- (+ well-x well-w) dx 10) 7)))
                                      dx (+ ry 4)
                                      (if sel-p (bevel-ramp-fg ar) (theme-muted-fg th))
                                      :font :ui-small)))
                (pane-record-box pane (+ well-x 3) ry (- well-w 6) (- row-h 2)
                                 it 'presentation-object (palette-item-label it)))))))
    ;; Footer hint
    (let ((fy (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 20)))
      (canvas-draw-groove c (+ (pane-ctx-content-x pane) 2) fy (- (pane-ctx-content-w pane) 4)
                          :orientation :horizontal :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
      (canvas-draw-text c "Enter: run | Up/Down/C-n/C-p: move | Esc: close | ! app  > cmd  @ file  # win  ? docs"
                        (+ (pane-ctx-content-x pane) 6) (+ fy 4) (bevel-ramp-fg cr) :font :ui-small))))

(define-application command-palette
    (:title "Command Palette" :default-activity :dev)
  "Floating fuzzy launcher for commands, apps, files, windows, buffers, and live desktop registries."
  (make-instance 'command-palette-app))

;;; ---------------------------------------------------------------------------
;;; 4. Dedicated dmenu-Style Run Launcher (Super+Space / Super+r)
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

(defclass run-launcher-app ()
  ((query          :initform ""  :accessor launcher-query)
   (all-items      :initform nil :accessor %launcher-all-items)
   (results        :initform nil :accessor launcher-results)
   (selected-index :initform 0   :accessor launcher-selected-index)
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
      (let* ((s1 (%fuzzy-score prog-q (palette-item-label it)))
             (s2 (when (eq (palette-item-kind it) :desk)
                   (%fuzzy-score prog-q (palette-item-detail it))))
             (bonus (if (eq (palette-item-kind it) :desk) 40 0))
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
  "Populate dmenu candidates from installed XDG .desktop apps + $PATH executables."
  (let ((disp (ignore-errors (backend-display-name (engine-backend engine))))
        (xdisp (ignore-errors (backend-xwayland-display (engine-backend engine))))
        (seen-names (make-hash-table :test #'equalp))
        (items '()))
    (setf (%launcher-display-name app) (or disp "")
          (%launcher-xdisplay-name app) (or xdisp ""))
    ;; 1) Installed XDG .desktop applications first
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
                      (null (position #\Space raw))
                      res (< idx (length res)) (nth idx res))))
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

(defmethod app-handle-scroll ((app run-launcher-app) win eng dx dy discrete)
  (declare (ignore eng dx))
  (let ((delta (normalize-scroll-steps dy discrete))
        (n (length (launcher-results app))))
    (when (and (> n 0) (/= delta 0))
      (setf (launcher-selected-index app)
            (max 0 (min (1- n) (+ (launcher-selected-index app) delta)))
            (native-window-dirty-p win) t)
      t)))

(defmethod app-handle-click ((app run-launcher-app) win eng box)
  (let ((idx (position (presentation-box-object box) (launcher-results app))))
    (when idx
      (setf (launcher-selected-index app) idx)
      (launcher-execute-selected app win eng))))

(defmethod app-handle-key ((app run-launcher-app) win eng kc ks mods st)
  (declare (ignore kc))
  (when (= st +hal-key-pressed+)
    (let ((ctrl-p (logtest mods #x04))
          (shift-p (logtest mods #x01))
          (n (length (launcher-results app))))
      (cond
        ((= ks #xFF1B) ;; Escape -> close launcher cleanly
         (backend-set-input-grab (engine-backend eng) +hal-grab-none+)
         (invoke-command 'close-window (window-entry win))
         t)
        ((= ks #xFF0D) ;; Return -> launch selected (Shift+Return forces raw typed command)
         (launcher-execute-selected app win eng :force-raw-p shift-p)
         t)
        ((or (= ks #xFF09) (= ks #xFF54) (and ctrl-p (or (= ks #x6E) (= ks #x6A)))) ;; Tab/Down/C-n
         (when (> n 0)
           (setf (launcher-selected-index app) (mod (1+ (launcher-selected-index app)) n)))
         t)
        ((or (= ks #xFF52) (and ctrl-p (or (= ks #x70) (= ks #x6B)))) ;; Up/C-p
         (when (> n 0)
           (setf (launcher-selected-index app) (mod (1- (launcher-selected-index app)) n)))
         t)
        ((= ks #xFF08) ;; BackSpace
         (let ((q (launcher-query app)))
           (when (> (length q) 0)
             (setf (launcher-query app) (subseq q 0 (1- (length q))))
             (%refilter-launcher app)))
         t)
        ((and (>= ks #x20) (<= ks #x7E) (not ctrl-p))
         (setf (launcher-query app)
               (concatenate 'string (launcher-query app) (string (code-char ks))))
         (%refilter-launcher app)
         t)
        (t nil)))))

(defmethod app-render ((app run-launcher-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (res (launcher-results app))
         (sel (launcher-selected-index app))
         (n (length res)))
    (pane-header pane "Run Launcher (dmenu)"
                 :badge (format nil "~D APPS" n))
    (pane-input-box pane "RUN: " (launcher-query app) :focused-p t)
    (let* ((cx (pane-ctx-content-x pane))
           (cw (pane-ctx-content-w pane))
           (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
           (well-x (+ cx 4))
           (y0 (pane-ctx-cursor-y pane))
           (well-w (max 80 (- cw 8)))
           (well-h (max 36 (- cy-end y0 24)))
           (row-h 24)
           (vis (max 1 (truncate (- well-h 6) row-h)))
           (scroll (max 0 (min (max 0 (- n vis)) (- sel (truncate vis 2))))))
      (canvas-fill-bevel-rect c well-x y0 well-w well-h
                              (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (if (null res)
          (canvas-draw-text c (format nil "Press Return to run raw command: ~A" (launcher-query app))
                            (+ well-x 8) (+ y0 8) (theme-syn-kw th) :font :mono)
          (dotimes (r (min vis (- n scroll)))
            (let* ((idx (+ scroll r))
                   (it (nth idx res))
                   (ry (+ y0 3 (* r row-h)))
                   (sel-p (= idx sel))
                   (desk-p (eq (palette-item-kind it) :desk))
                   (badge (if desk-p "[APP]" "[BIN]"))
                   (bcol (if desk-p #xF7768EFF #x9ECE6AFF)))
              (when sel-p
                (canvas-fill-bevel-rect c (+ well-x 3) ry (- well-w 6) (- row-h 2)
                                        (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                                        :bevel 1))
              (canvas-draw-text c badge (+ well-x 8) (+ ry 4)
                                (if sel-p (bevel-ramp-fg ar) bcol) :font :mono-small)
              (let* ((lx (+ well-x 60))
                     (lbl (truncate-text (palette-item-label it) 32))
                     (dx (+ lx (measure-text lbl :font :mono) 12)))
                (canvas-draw-text c lbl lx (+ ry 4)
                                  (if sel-p (bevel-ramp-fg ar) (theme-well-fg th)) :font :mono)
                (when (< dx (- (+ well-x well-w) 18))
                  (canvas-draw-text c (truncate-text (palette-item-detail it)
                                                     (max 4 (truncate (- (+ well-x well-w) dx 10) 7)))
                                    dx (+ ry 4)
                                    (if sel-p (bevel-ramp-fg ar) (theme-muted-fg th))
                                    :font :ui-small)))
              (pane-record-box pane (+ well-x 3) ry (- well-w 6) (- row-h 2)
                               it 'presentation-object (palette-item-label it))))))
    (let ((fy (- (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)) 20)))
      (canvas-draw-groove c (+ (pane-ctx-content-x pane) 2) fy (- (pane-ctx-content-w pane) 4)
                          :orientation :horizontal :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
      (canvas-draw-text c "Enter: launch | Shift+Enter: run exact command | Tab/Up/Down: select | Esc: close"
                        (+ (pane-ctx-content-x pane) 6) (+ fy 4) (bevel-ramp-fg cr) :font :ui-small))))

(define-application run-launcher
    (:title "Run Launcher (dmenu)" :default-activity :dev)
  "Fast dmenu-style launcher for installed .desktop apps and $PATH executables."
  (make-instance 'run-launcher-app))
