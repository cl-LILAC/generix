;;;; Retained filesystem presentations. All enumeration and preview I/O is local.
(defpackage #:generix.file-browser
  (:use #:cl #:generix.ui #:generix.protocol)
  (:export #:file-browser #:file-browser-app #:open-file-browser #:browse-directory
           #:browser-directory #:browser-entries #:browser-selection #:navigate-directory
           #:refresh-directory #:intern-fs-entry #:entry-path #:entry-name #:entry-kind
           #:entry-size #:entry-permissions #:fs-entry #:fs-directory #:fs-lisp-file
           #:fs-text-file #:fs-image-file #:edit-lisp-file #:shell-at-directory
           #:splice-pathname #:insert-workbench-pathname))
(in-package #:generix.file-browser)

(defclass fs-entry ()
  ((path :initarg :path :reader entry-path)
   (name :initarg :name :reader entry-name)
   (stat :initarg :stat :accessor entry-stat)))
(defclass fs-directory (fs-entry) ())
(defclass fs-text-file (fs-entry) ())
(defclass fs-lisp-file (fs-text-file) ())
(defclass fs-image-file (fs-entry) ())
(define-presentation-type fs-entry (presentation-object) "A filesystem directory entry.")
(define-presentation-type fs-directory (fs-entry) "A directory.")
(define-presentation-type fs-text-file (fs-entry) "A text document.")
(define-presentation-type fs-lisp-file (fs-text-file) "Lisp source.")
(define-presentation-type fs-image-file (fs-entry) "An image file.")

(defvar *entries* (make-hash-table :test 'equal :weakness :value))
(defun entry-class (path mode)
  (let ((ext (pathname-type path)))
    (cond ((sb-posix:s-isdir mode) 'fs-directory)
          ((not (sb-posix:s-isreg mode)) 'fs-entry)
          ((member ext '("lisp" "cl" "asd" "lsp") :test #'equalp) 'fs-lisp-file)
          ((member ext '("png" "jpg" "jpeg" "gif" "webp" "bmp" "svg") :test #'equalp) 'fs-image-file)
          ((or (member ext '("txt" "md" "org" "log" "c" "h" "py" "sh" "json" "csv"
                             "toml" "yaml" "yml" "ini" "conf") :test #'equalp)
               (member (pathname-name path) '("README" "Makefile" "LICENSE") :test #'equalp))
           'fs-text-file)
          (t 'fs-entry))))

(defun intern-fs-entry (path)
  "Intern the absolute native pathname without resolving the final symlink."
  (let* ((input (if (pathnamep path) path (sb-ext:parse-native-namestring path)))
         (absolute (sb-ext:native-namestring (merge-pathnames input (uiop:getcwd))))
         (key (if (string= absolute "/") "/" (string-right-trim "/" absolute)))
         (stat (sb-posix:lstat key))
         (class (entry-class input (sb-posix:stat-mode stat)))
         (existing (gethash key *entries*)))
    (if (and existing (eq (class-name (class-of existing)) class))
        (progn (setf (entry-stat existing) stat) existing)
        (setf (gethash key *entries*)
              (make-instance class :stat stat :name (if (equal key "/") "/" (subseq key (1+ (position #\/ key :from-end t))))
                             :path (let ((p (sb-ext:parse-native-namestring key)))
                                     (if (eq class 'fs-directory) (uiop:ensure-directory-pathname p) p)))))))

(defun entry-size (e) (sb-posix:stat-size (entry-stat e)))
(defun entry-permissions (e) (format nil "~4,'0O" (logand #o7777 (sb-posix:stat-mode (entry-stat e)))))
(defun entry-kind (e)
  (typecase e (fs-directory "Directory") (fs-lisp-file "Lisp") (fs-text-file "Text")
    (fs-image-file "Image")
    (t (let ((m (sb-posix:stat-mode (entry-stat e))))
         (cond ((sb-posix:s-islnk m) "Symlink") ((sb-posix:s-isreg m) "File")
               ((sb-posix:s-isfifo m) "FIFO") ((sb-posix:s-issock m) "Socket") (t "Device"))))))
(defmethod present-object ((e fs-entry)) (values (class-name (class-of e)) (entry-name e)))

(defun entry-details (e)
  (list (sb-ext:native-namestring (entry-path e)) (entry-kind e)
        (format nil "~:D bytes" (entry-size e))
        (format nil "Mode ~A   UID ~D   GID ~D" (entry-permissions e)
                (sb-posix:stat-uid (entry-stat e)) (sb-posix:stat-gid (entry-stat e)))))

(defgeneric entry-commands (entry))
(defmethod entry-commands ((entry fs-entry)) nil)
(defmethod entry-commands ((entry fs-lisp-file)) '(("Edit source" edit-lisp-file)))
(defmethod entry-commands ((entry fs-directory))
  '(("Browse directory" browse-directory) ("Open in Shell" shell-at-directory)))

(defmethod inspect-object ((e fs-entry) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (append (entry-details e)
            (loop for (label command) in (entry-commands e)
                  collect (generix.apps::item label e (class-name (class-of e)) command)))))

(define-command edit-lisp-file ((entry fs-lisp-file)) ()
  "Open this source file in the native Lisp Editor."
  (check-type entry fs-lisp-file)
  (invoke-command 'edit-source (entry-path entry)))

(define-command shell-at-directory ((entry fs-directory)) ()
  "Open the presentation Shell with this working directory."
  (check-type entry fs-directory)
  (let* ((dir (or (uiop:directory-exists-p (entry-path entry))
                  (error 'file-error :pathname (entry-path entry))))
         (win (invoke-command 'open-shell nil)))
    (when win
      (setf (generix.shell:shell-app-cwd (generix.windows:native-window-app win))
            (sb-ext:native-namestring dir)
            (generix.windows:native-window-dirty-p win) t))
    win))

(define-command insert-workbench-pathname ((entry fs-entry)) ()
  "Insert a readable pathname literal at point in the Workbench."
  (let ((win (invoke-command 'open-workbench nil)))
    (when win
      (let* ((app (generix.windows:native-window-app win))
             (view (generix.workbench:workbench-code app))
             (*print-readably* t))
        (generix.editor:buffer-insert-text (generix.workbench:code-buffer view)
                                           (write-to-string (entry-path entry)))
        (generix.workbench::edited view)))
    win))

(define-command splice-pathname ((entry fs-entry)) ()
  "Splice the pathname into the Listener, or into an already open Workbench when used alone."
  (let ((s generix.session:*active-session*))
    (if (and s (generix.windows:native-window-live-p (generix.session:session-workbench-win s))
             (not (generix.windows:native-window-live-p (generix.session:session-listener-win s))))
        (invoke-command 'insert-workbench-pathname entry)
        (let ((win (invoke-command 'open-listener nil)))
          (when win
            (generix.apps:listener-app-splice-object (generix.windows:native-window-app win)
                                                      (entry-path entry) (entry-name entry))
            (setf (generix.windows:native-window-dirty-p win) t))
          win))))

(defun directory-entries (directory)
  (let (entries)
    (sb-ext:map-directory
     (lambda (p)
       (handler-case (push (intern-fs-entry p) entries)
         (sb-posix:syscall-error () nil))) ; entry disappeared between readdir and lstat
     directory :classify-symlinks nil)
    (stable-sort entries (lambda (a b)
                           (if (eq (typep a 'fs-directory) (typep b 'fs-directory))
                               (string-lessp (entry-name a) (entry-name b))
                               (typep a 'fs-directory))))))

(defun preview-text (entry)
  ;; Open without following a replaced link or blocking on a FIFO. Only read
  ;; from a descriptor confirmed to refer to a regular file.
  (let* ((fd (sb-posix:open (sb-ext:native-namestring (entry-path entry))
                            (logior sb-posix:o-rdonly sb-posix:o-nonblock sb-posix:o-nofollow)))
         (bytes (make-array 2048 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (when (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd)))
           (let ((n (sb-sys:with-pinned-objects (bytes)
                      (sb-posix:read fd (sb-sys:vector-sap bytes) (length bytes)))))
             (with-input-from-string
                 (stream (sb-ext:octets-to-string bytes :end n :external-format '(:utf-8 :replacement #\?)))
               (loop repeat 16 for line = (read-line stream nil) while line
                     collect (subseq line 0 (min 120 (length line)))))))
      (sb-posix:close fd))))

(defclass file-presentation-view () ())
(defclass entry-button (file-presentation-view ui-button) ())
(defclass directory-tree (file-presentation-view ui-tree) ())
(defclass file-table (file-presentation-view ui-table) ())
(defmethod ui-measure ((table file-table) w h)
  (declare (ignore h))
  (values (max 300 w) (* 24 (1+ (length (ui-children table))))))
(defmethod ui-handle-pointer :around ((view file-presentation-view) phase x y button mods)
  (when (and (eq phase :press) (= button 274))
    (let* ((node (ui-hit-test (ui-root-of view) x y))
           (e (and node (ui-object node))))
      (when (typep e 'fs-entry)
        (invoke-command 'splice-pathname e)
        (return-from ui-handle-pointer t))))
  (call-next-method))

(defclass file-filter (ui-text-input) ((app :initarg :app :reader filter-app)))
(defclass file-browser-app (ui-window-app)
  ((directory :initarg :directory :initform (uiop:getcwd) :accessor browser-directory)
   (entries :initform nil :accessor browser-entries)
   (selection :initform nil :accessor browser-selection)
   (crumbs :initform (make-instance 'ui-hstack :padding 0) :reader crumbs)
   (tree :initform (make-instance 'directory-tree :id :directories) :reader browser-tree)
   (table :initform (make-instance 'file-table :id :files :headers '("Name" "Kind" "Bytes" "Mode"))
          :reader browser-table)
   (filter :reader browser-filter)
   (preview :initform (make-instance 'ui-vstack :id :preview) :reader preview)
   (status :initform (make-instance 'ui-label :id :status) :reader status-label))
  (:default-initargs :title "File & Object Browser"))

(defun label (s) (make-instance 'ui-label :text s))
(defun button (label fn &optional object)
  (if (typep object 'fs-entry)
      (make-instance 'entry-button :text label :object object :action fn)
      (make-instance 'ui-button :text label :action fn)))
(defun viewport (child)
  (make-instance 'ui-scroll-view :weight 1 :children (list child)))

(declaim (ftype function navigate-directory))
(defun preview-action (app entry label command)
  (button label
          (lambda (node)
            (let ((e (ui-object node)))
              (handler-case
                  (if (eq command 'browse-directory)
                      (navigate-directory app (entry-path e))
                      (invoke-command command e))
                (file-error () (setf (ui-label-text (status-label app)) "File or directory unavailable"))
                (sb-posix:syscall-error (c) (setf (ui-label-text (status-label app)) (princ-to-string c))))))
          entry))

(defun select-entry (app entry)
  (setf (browser-selection app) entry (ui-value (browser-table app)) entry)
  (let ((content
          (when entry
            (append
             (mapcar #'label (cons (entry-name entry) (rest (entry-details entry))))
             (loop for (label command) in (entry-commands entry)
                   collect (preview-action app entry label command))
             (list (button "Inspect" (lambda (n) (invoke-command 'open-inspector nil)
                                            (invoke-command 'inspect-anything (ui-object n))) entry))
             (cond ((typep entry 'fs-text-file)
                    (cons (make-instance 'ui-divider)
                          (mapcar #'label (handler-case (preview-text entry)
                                            (error () '("Preview unavailable"))))))
                   ((string= "Symlink" (entry-kind entry))
                    (list (label (format nil "Target  ~A" (ignore-errors (sb-posix:readlink (entry-path entry))))))))))))
    (ui-rebuild-children (preview app) (or content (list (label "Select an entry to preview."))))))

(defun filter-entries (app)
  (let* ((query (ui-value (browser-filter app)))
         (rows (loop for e in (browser-entries app)
                     when (search query (entry-name e) :test #'char-equal)
                       collect (list e (entry-name e) (entry-kind e) (entry-size e) (entry-permissions e)))))
    (setf (ui-rows (browser-table app)) rows
          (ui-label-text (status-label app)) (format nil "~D of ~D entries" (length rows) (length (browser-entries app))))
    (select-entry app (and (assoc (browser-selection app) rows) (browser-selection app)))))

(defmethod (setf ui-value) :after (text (input file-filter))
  (when (slot-boundp (filter-app input) 'filter) (filter-entries (filter-app input))))

(defun directory-chain (dir)
  (loop for path = dir then parent
        for parent = (uiop:pathname-parent-directory-pathname path)
        collect (intern-fs-entry path) into chain
        until (equal path parent)
        finally (return (nreverse chain))))

(defun navigate-directory (app path)
  (handler-case
      (let* ((dir (truename (uiop:ensure-directory-pathname path)))
             (entries (directory-entries dir)) (chain (directory-chain dir))
             (children (loop for e in entries when (typep e 'fs-directory) collect (list e (entry-name e)))))
        (unless (equal dir (browser-directory app)) (setf (browser-selection app) nil))
        (setf (browser-directory app) dir (browser-entries app) entries)
        (ui-rebuild-children
         (crumbs app) (loop for e in chain collect
                        (button (entry-name e) (lambda (n) (navigate-directory app (entry-path (ui-object n)))) e)))
        (dolist (ancestor (reverse chain))
          (setf children (list (list* ancestor (entry-name ancestor) children))))
        (setf (generix.ui::tree-expanded (browser-tree app)) chain
              (ui-rows (browser-tree app)) children
              (ui-value (browser-tree app)) (car (last chain)))
        (filter-entries app)
        dir)
    (file-error (e) (setf (ui-label-text (status-label app)) (princ-to-string e)) nil)
    (sb-posix:syscall-error (e) (setf (ui-label-text (status-label app)) (princ-to-string e)) nil)))

(defun refresh-directory (app) (navigate-directory app (browser-directory app)))

(defmethod initialize-instance :after ((app file-browser-app) &key)
  (let* ((filter (make-instance 'file-filter :id :filter :app app :weight 1))
         (toolbar (make-instance 'ui-hstack :children
                   (list (label "Filter") filter (button "Refresh" (lambda (n) (declare (ignore n)) (refresh-directory app))))))
         (inner (make-instance 'ui-split-pane :children (list (viewport (browser-table app)) (viewport (preview app)))))
         (outer (make-instance 'ui-split-pane :sash-position 220 :weight 1
                               :children (list (viewport (browser-tree app)) inner))))
    (setf (slot-value app 'filter) filter
          (ui-action (browser-table app)) (lambda (n) (select-entry app (ui-value n)))
          (ui-action (browser-tree app))
          (lambda (n)
            (let ((path (entry-path (ui-value n))))
              (unless (equal path (browser-directory app)) (navigate-directory app path)))))
    (ui-attach (ui-app-root app)
               (make-instance 'ui-vstack :children (list (crumbs app) toolbar (status-label app) outer)))
    (refresh-directory app)))

(define-application file-browser (:title "File & Object Browser" :default-activity :dev)
  "Browse directories, inspect filesystem objects and open Lisp source."
  (make-instance 'file-browser-app))

(define-command open-file-browser ((object presentation-object)) ()
  "Open a File & Object Browser in the current Activity."
  (declare (ignore object))
  (let ((s generix.session:*active-session*))
    (when s
      (let ((win (generix.windows:launch-application 'file-browser (generix.session:session-engine s))))
        (push win (generix.session:session-native-windows s))
        win))))

(define-command browse-directory ((entry fs-directory)) ()
  "Browse this directory in the active desktop."
  (check-type entry fs-directory)
  (let ((win (invoke-command 'open-file-browser nil)))
    (when win (navigate-directory (generix.windows:native-window-app win) (entry-path entry)))
    win))
