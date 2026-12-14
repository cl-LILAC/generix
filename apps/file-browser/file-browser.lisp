;;;; Generix File Browser v2 ("Finder / Dolphin x Dired")
;;;; Places/Bookmarks, breadcrumb navigation, sortable weighted table, Dired
;;;; mark-and-act batch operations, safe Lisp predicate filtering, inline image
;;;; preview via ui-image-viewport, inline mkdir/rename/delete banners, and
;;;; first-class Genera presentations.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :generix.file-browser)
    (let ((dir (or *load-truename* *compile-file-truename*)))
      (when dir (load (merge-pathnames "fs-ops.lisp" dir))))))

(in-package #:generix.file-browser)

;;; ---------------------------------------------------------------------------
;;; Commands on Filesystem Presentations
;;; ---------------------------------------------------------------------------

(defun play-cue (cue)
  (let* ((pkg (find-package :generix.sound))
         (fn (and pkg (find-symbol "PLAY-UI-SOUND" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (funcall fn cue)))))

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

(defun open-image-entry (entry)
  (let* ((pkg (find-package :generix.image-studio))
         (fn (and pkg (find-symbol "VIEW-IMAGE" pkg))))
    (when (and fn (fboundp fn))
      (funcall fn (entry-path entry)))))

(defun rom-file-entry-p (entry)
  "True when ENTRY is a Game Boy / Game Boy Color ROM file (.gb, .gbc, .sgb, .cgb)."
  (and (typep entry 'fs-entry)
       (not (typep entry 'fs-directory))
       (let ((ext (pathname-type (entry-path entry))))
         (and (stringp ext)
              (member ext '("gbc" "gb" "sgb" "cgb") :test #'string-equal)
              t))))

(defun open-rom-entry (entry)
  "Open or load a .gb/.gbc ROM entry in GBC Studio (reusing an open Studio when live)."
  (let* ((pkg (find-package :generix.gbc-studio))
         (launch-fn (and pkg (find-symbol "LAUNCH-GBC-STUDIO-WITH-ROM" pkg)))
         (load-fn (and pkg (find-symbol "GBC-STUDIO-LOAD-ROM" pkg)))
         (active-sym (and pkg (find-symbol "*ACTIVE-GBC-STUDIO*" pkg)))
         (active (and active-sym (boundp active-sym) (symbol-value active-sym)))
         (path (entry-path entry)))
    (cond
      ((and active load-fn (fboundp load-fn))
       (funcall load-fn active path)
       (let ((s generix.session:*active-session*))
         (when s
           (let ((win (find active (generix.session:session-native-windows s)
                            :key #'generix.windows:native-window-app)))
             (when (and win (generix.windows:native-window-live-p win))
               (setf (generix.windows:native-window-dirty-p win) t)
               (invoke-command 'focus-window (generix.windows:window-entry win))
               (return-from open-rom-entry win)))))
       active)
      ((and launch-fn (fboundp launch-fn))
       (funcall launch-fn path))
      (t nil))))

(define-command open-in-gbc-studio ((entry fs-entry)) ()
  "Open this Game Boy / Game Boy Color ROM in GBC Studio."
  (check-type entry fs-entry)
  (open-rom-entry entry))

(defun rom-preview-lines (entry)
  "Build preview labels for a .gb/.gbc ROM file using GBC Studio's header parser when loaded."
  (let* ((pkg (find-package :generix.gbc-studio))
         (fn (and pkg (find-symbol "GBC-READ-ROM-HEADER-SUMMARY" pkg)))
         (hdr (and fn (fboundp fn) (funcall fn (entry-path entry)))))
    (if hdr
        (list (make-instance 'ui-divider)
              (label (format nil "Cartridge: ~A" (getf hdr :title)) :font :ui-bold :color-role :kw)
              (label (format nil "Hardware:  ~A  ·  Mapper: ~A"
                             (string-upcase (symbol-name (getf hdr :cgb-mode)))
                             (getf hdr :mbc))
                     :font :mono-small)
              (label (format nil "ROM: ~D KiB  ·  RAM: ~D KiB  ·  Header: ~:[INVALID~;OK~]"
                             (getf hdr :rom-kib) (getf hdr :ram-kib) (getf hdr :header-ok-p))
                     :font :mono-small))
        (list (make-instance 'ui-divider)
              (label "Game Boy / Game Boy Color ROM (press Enter to open in GBC Studio)"
                     :font :mono-small)))))

(defun copy-path-to-clipboard (path)
  (let ((s generix.session:*active-session*))
    (when (and s path)
      (ignore-errors
        (generix.hal:backend-clipboard-set (generix.session:session-backend s)
                                           (sb-ext:native-namestring path)))
      t)))

(defun send-entry-to-agent (entry status-lbl)
  (when entry
    (let* ((pkg (find-package :generix.agentic))
           (fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
      (if (and fn (fboundp fn))
          (handler-case
              (progn
                (funcall fn entry)
                (play-cue :eval)
                (when status-lbl
                  (setf (ui-label-text status-lbl)
                        (format nil "Sent ~A to Agent Desk" (entry-name entry)))))
            (error (e)
              (when status-lbl (setf (ui-label-text status-lbl) (format nil "Agent send failed: ~A" e)))))
          (when status-lbl
            (setf (ui-label-text status-lbl) "Agentic subsystem not loaded"))))))

;;; ---------------------------------------------------------------------------
;;; Presentation-Aware Widget Subclasses
;;; ---------------------------------------------------------------------------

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

(defclass file-filter (ui-text-input)
  ((app :initarg :app :reader filter-app)))

;;; ---------------------------------------------------------------------------
;;; File Browser v2 Application
;;; ---------------------------------------------------------------------------

(defun default-places ()
  (let* ((home (user-homedir-pathname))
         (candidates (list (cons "Home" home)
                           (cons "Repos" (merge-pathnames #P"Repos/" home))
                           (cons "Generix" (merge-pathnames #P"Repos/lilac/generix/" home))
                           (cons "Pictures" (merge-pathnames #P"Pictures/" home))
                           (cons "Downloads" (merge-pathnames #P"Downloads/" home))
                           (cons "Root /" #P"/"))))
    (loop for (lbl . p) in candidates
          when (uiop:directory-exists-p p)
            collect (cons lbl (ignore-errors (intern-fs-entry (truename p)))))))

(defclass file-browser-app (ui-window-app)
  ((directory :initarg :directory :initform (uiop:getcwd) :accessor browser-directory)
   (entries :initform nil :accessor browser-entries)
   (selection :initform nil :accessor browser-selection)
   (sort-key :initform :name :accessor browser-sort-key)
   (ascending :initform t :accessor browser-ascending-p)
   (show-hidden :initform t :accessor browser-show-hidden-p)
   (marks :initform nil :accessor browser-marks)
   (clipboard :initform nil :accessor browser-clipboard) ; (mode . entries) where mode is :copy or :cut
   (bookmarks :initform nil :accessor browser-bookmarks)
   (history-back :initform nil :accessor history-back)
   (history-fwd :initform nil :accessor history-fwd)
   (crumbs :initform (make-instance 'ui-breadcrumb-bar :weight 1) :reader crumbs)
   (places-table :initform (make-instance 'file-table :id :places :headers '("Places & Bookmarks"))
                 :reader places-table)
   (tree :initform (make-instance 'directory-tree :id :directories) :reader browser-tree)
   (table :reader browser-table)
   (filter :reader browser-filter)
   (dots-btn :reader dots-button)
   (banner :initform (make-instance 'ui-confirm-banner :id :confirm-banner) :reader confirm-banner)
   (preview :initform (make-instance 'ui-vstack :id :preview :gap 4 :padding 4) :reader preview)
   (image-preview-cache :initform nil :accessor image-preview-cache) ; (path . generix-image)
   (status :initform (make-instance 'ui-label :id :status :font :mono-small) :reader status-label))
  (:default-initargs :title "File & Object Browser"))

(defun label (s &key (font :ui) color-role)
  (make-instance 'ui-label :text s :font font :color-role color-role))

(defun button (text fn &optional object &key primary)
  (if (typep object 'fs-entry)
      (make-instance 'entry-button :text text :object object :action fn :primary primary)
      (make-instance 'ui-button :text text :action fn :primary primary)))

(defun viewport (child &key (weight 1) (min-h 80))
  (make-instance 'ui-scroll-view :weight weight :min-h min-h :children (list child)))

(declaim (ftype function navigate-directory filter-entries refresh-directory))

(defun refresh-places (app)
  (let ((rows (loop for (lbl . entry) in (browser-bookmarks app)
                    when entry collect (list entry lbl))))
    (setf (ui-rows (places-table app)) rows)))

(defun pin-current-directory (app)
  (let* ((dir-entry (intern-fs-entry (browser-directory app)))
         (existing (find (entry-path dir-entry) (browser-bookmarks app)
                         :key (lambda (p) (and (cdr p) (entry-path (cdr p)))) :test #'equal)))
    (if existing
        (setf (browser-bookmarks app) (remove existing (browser-bookmarks app))
              (ui-label-text (status-label app)) (format nil "Unpinned ~A" (entry-name dir-entry)))
        (progn
          (setf (browser-bookmarks app)
                (append (browser-bookmarks app) (list (cons (format nil "* ~A" (entry-name dir-entry)) dir-entry)))
                (ui-label-text (status-label app)) (format nil "Pinned ~A to Places" (entry-name dir-entry)))))
    (play-cue :rocker)
    (refresh-places app)))

;;; ---------------------------------------------------------------------------
;;; Dired Marks, Batch Splice, Copy/Move/Mkdir/Rename/Delete
;;; ---------------------------------------------------------------------------

(defun entry-marked-p (app entry)
  (and entry (member entry (browser-marks app) :test #'eq)))

(defun toggle-entry-mark (app &optional (entry (browser-selection app)))
  (when entry
    (if (entry-marked-p app entry)
        (setf (browser-marks app) (remove entry (browser-marks app)))
        (push entry (browser-marks app)))
    (play-cue :click)
    (filter-entries app)))

(defun clear-marks (app)
  (setf (browser-marks app) nil)
  (play-cue :click)
  (filter-entries app))

(defun action-targets (app)
  (or (reverse (browser-marks app))
      (when (browser-selection app) (list (browser-selection app)))))

(defun splice-selected-or-marked (app)
  (let ((marks (reverse (browser-marks app))))
    (cond
      ((> (length marks) 1)
       (let ((s generix.session:*active-session*)
             (paths (mapcar #'entry-path marks)))
         (when s
           (let ((win (invoke-command 'open-listener nil)))
             (when win
               (generix.apps:listener-app-splice-object
                (generix.windows:native-window-app win)
                paths (format nil "~D marked pathnames" (length paths)))
               (setf (generix.windows:native-window-dirty-p win) t)
               (play-cue :eval)
               (setf (ui-label-text (status-label app))
                     (format nil "Spliced ~D marked pathnames into Listener" (length paths))))))))
      ((browser-selection app)
       (invoke-command 'splice-pathname (browser-selection app))
       (play-cue :eval)))))

(defun copy-targets-to-file-clipboard (app &optional (mode :copy))
  (let ((targets (action-targets app)))
    (when targets
      (setf (browser-clipboard app) (cons mode targets))
      (play-cue :click)
      (setf (ui-label-text (status-label app))
            (format nil "~A ~D item~:P (navigate & press p / Paste)"
                    (if (eq mode :cut) "Cut" "Copied") (length targets))))))

(defun paste-from-file-clipboard (app)
  (let ((clip (browser-clipboard app)))
    (unless clip
      (setf (ui-label-text (status-label app)) "File clipboard is empty")
      (return-from paste-from-file-clipboard nil))
    (let ((mode (car clip))
          (items (cdr clip))
          (dest (browser-directory app))
          (done 0))
      (handler-case
          (progn
            (dolist (e items)
              (if (eq mode :cut)
                  (fs-move-entry e dest)
                  (fs-copy-entry e dest))
              (incf done))
            (when (eq mode :cut) (setf (browser-clipboard app) nil))
            (setf (browser-marks app) nil)
            (play-cue :eval)
            (refresh-directory app)
            (setf (ui-label-text (status-label app))
                  (format nil "~A ~D item~:P into ~A"
                          (if (eq mode :cut) "Moved" "Copied") done (file-namestring (string-right-trim "/" (sb-ext:native-namestring dest))))))
        (error (err)
          (setf (ui-label-text (status-label app)) (format nil "Paste failed: ~A" err)))))))

(defun prompt-new-folder (app)
  (banner-open (confirm-banner app) "New folder:" :input-p t :initial-text "" :confirm-label "Create"
               :on-confirm (lambda (name)
                             (handler-case
                                 (let ((created (fs-mkdir (browser-directory app) name)))
                                   (play-cue :eval)
                                   (refresh-directory app)
                                   (select-entry app created)
                                   (setf (ui-label-text (status-label app))
                                         (format nil "Created folder ~A" (entry-name created))))
                               (error (e)
                                 (setf (ui-label-text (status-label app)) (format nil "Mkdir failed: ~A" e)))))))

(defun prompt-rename-selection (app)
  (let ((e (browser-selection app)))
    (when e
      (banner-open (confirm-banner app) "Rename to:" :input-p t :initial-text (entry-name e) :confirm-label "Rename"
                   :on-confirm (lambda (new-name)
                                 (handler-case
                                     (let ((renamed (fs-rename e new-name)))
                                       (play-cue :eval)
                                       (refresh-directory app)
                                       (select-entry app renamed)
                                       (setf (ui-label-text (status-label app))
                                             (format nil "Renamed to ~A" (entry-name renamed))))
                                   (error (err)
                                     (setf (ui-label-text (status-label app)) (format nil "Rename failed: ~A" err)))))))))

(defun prompt-delete-targets (app)
  (let ((targets (action-targets app)))
    (when targets
      (let ((prompt (if (= 1 (length targets))
                        (format nil "Delete ~A permanently?" (entry-name (first targets)))
                        (format nil "Delete ~D marked items permanently?" (length targets)))))
        (banner-open (confirm-banner app) prompt :input-p nil :confirm-label "Delete Now"
                     :on-confirm (lambda (ignored)
                                   (declare (ignore ignored))
                                   (handler-case
                                       (progn
                                         (dolist (e targets) (fs-delete-entry e))
                                         (setf (browser-marks app) nil (browser-selection app) nil)
                                         (play-cue :rocker)
                                         (refresh-directory app)
                                         (setf (ui-label-text (status-label app))
                                               (format nil "Deleted ~D item~:P" (length targets))))
                                     (error (err)
                                       (setf (ui-label-text (status-label app))
                                             (format nil "Delete failed: ~A" err))))))))))

;;; ---------------------------------------------------------------------------
;;; Rich Inline Preview Pane (Images via ui-image-viewport, Text, Directories)
;;; ---------------------------------------------------------------------------

(defun preview-action (app entry text command)
  (button text
          (lambda (node)
            (let ((e (ui-object node)))
              (handler-case
                  (if (eq command 'browse-directory)
                      (navigate-directory app (entry-path e))
                      (invoke-command command e))
                (file-error () (setf (ui-label-text (status-label app)) "File or directory unavailable"))
                (sb-posix:syscall-error (c) (setf (ui-label-text (status-label app)) (princ-to-string c))))))
          entry))

(defun load-preview-image-cached (app entry)
  (let* ((key (sb-ext:native-namestring (entry-path entry)))
         (cached (image-preview-cache app)))
    (if (and cached (equal key (car cached)))
        (cdr cached)
        (let ((img (ignore-errors (generix.image:load-image-file (entry-path entry)))))
          (setf (image-preview-cache app) (cons key img))
          img))))

(defun directory-preview-lines (entry)
  (let ((kids (ignore-errors (directory-entries (entry-path entry))))
        (git (fs-git-branch (entry-path entry))))
    (append
     (when git (list (label (format nil "Git branch: ~A" git) :font :mono-small)))
     (list (label (format nil "Contains ~D entries (~D dirs, ~D files)"
                          (length kids)
                          (count-if (lambda (x) (typep x 'fs-directory)) kids)
                          (count-if-not (lambda (x) (typep x 'fs-directory)) kids))
                  :font :mono-small))
     (when kids
       (cons (make-instance 'ui-divider)
             (loop for k in kids repeat 14
                   collect (label (format nil "~A  ~A" (if (typep k 'fs-directory) "[DIR]" "     ") (entry-name k))
                                  :font :mono-small)))))))

(defun select-entry (app entry)
  (setf (browser-selection app) entry
        (ui-value (browser-table app)) entry)
  (let ((content
          (when entry
            (let* ((header-box
                     (make-instance 'ui-vstack :well-p t :gap 0 :padding 6
                       :children (list (label (entry-name entry) :font :ui-bold :color-role :kw)
                                       (label (format nil "~A  ·  ~A (~:D bytes)"
                                                      (entry-kind entry) (entry-human-size entry) (entry-size entry))
                                              :font :mono-small :color-role :well)
                                       (label (format nil "~A (~A)  ·  UID ~D"
                                                      (entry-rwx-mode entry) (entry-permissions entry)
                                                      (sb-posix:stat-uid (entry-stat entry)))
                                              :font :mono-small :color-role :num))))
                   (cmd-buttons
                     (append
                      (loop for (lbl command) in (entry-commands entry)
                            collect (preview-action app entry lbl command))
                      (when (typep entry 'fs-image-file)
                        (list (button "Image Viewer" (lambda (n) (declare (ignore n)) (open-image-entry entry)) entry :primary t)))
                      (when (rom-file-entry-p entry)
                        (list (button "GBC Studio" (lambda (n) (declare (ignore n)) (open-rom-entry entry)) entry :primary t)))
                      (list (button "Inspect"
                                    (lambda (n)
                                      (invoke-command 'open-inspector nil)
                                      (invoke-command 'inspect-anything (ui-object n)))
                                    entry)
                            (button "Copy Path"
                                    (lambda (n)
                                      (declare (ignore n))
                                      (copy-path-to-clipboard (entry-path entry))
                                      (play-cue :click)
                                      (setf (ui-label-text (status-label app))
                                            (format nil "Copied ~A" (sb-ext:native-namestring (entry-path entry)))))
                                    entry)
                            (button "Agent"
                                    (lambda (n)
                                      (declare (ignore n))
                                      (send-entry-to-agent entry (status-label app)))
                                    entry))))
                   (action-bar (make-instance 'ui-hstack :gap 4 :padding 2 :children cmd-buttons))
                   (body
                     (cond
                       ((typep entry 'fs-image-file)
                        (let ((img (load-preview-image-cached app entry)))
                          (if img
                              (list (label (format nil "Image: ~D x ~D (~A)"
                                                   (generix.image:image-width img)
                                                   (generix.image:image-height img)
                                                   (string-upcase (symbol-name (generix.image:image-format img))))
                                           :font :mono-small)
                                    (make-instance 'ui-image-viewport :image img :fit-p t :loupe-p t
                                                   :min-w 200 :min-h 240 :weight 1))
                              (list (label "Image preview unavailable for this format" :font :mono-small)))))
                       ((rom-file-entry-p entry)
                        (rom-preview-lines entry))
                       ((typep entry 'fs-text-file)
                        (cons (make-instance 'ui-divider)
                              (loop for line in (handler-case (preview-text entry)
                                                  (error () '("Preview unavailable")))
                                    collect (label line :font :mono-small))))
                       ((typep entry 'fs-directory)
                        (directory-preview-lines entry))
                       ((string= "Symlink" (entry-kind entry))
                        (list (label (format nil "Target -> ~A" (or (entry-symlink-target entry) "unknown"))
                                     :font :mono-small))))))
              (append (list header-box action-bar) body)))))
    (ui-rebuild-children (preview app)
                         (or content (list (label "Select an entry to preview." :font :mono-small))))))

(defun open-selected-entry (app)
  (let ((e (browser-selection app)))
    (when e
      (typecase e
        (fs-directory (navigate-directory app (entry-path e)))
        (fs-lisp-file (invoke-command 'edit-lisp-file e))
        (fs-image-file (open-image-entry e))
        (t (cond
             ((rom-file-entry-p e) (open-rom-entry e))
             ((typep e 'fs-text-file) (invoke-command 'edit-source (entry-path e)))
             (t (invoke-command 'open-inspector nil) (invoke-command 'inspect-anything e))))))))

;;; ---------------------------------------------------------------------------
;;; Sorting, Filtering & Navigation
;;; ---------------------------------------------------------------------------

(defun sort-entry-list (entries sort-key ascending)
  (let* ((less (case sort-key
                 ((:name :kind :mode) #'string-lessp)
                 (:size #'<)
                 (t #'string-lessp)))
         (key-fn (case sort-key
                   (:name #'entry-name)
                   (:kind #'entry-kind)
                   (:size #'entry-size)
                   (:mode #'entry-permissions)
                   (t #'entry-name))))
    (stable-sort (copy-list entries)
                 (lambda (a b)
                   ;; Directories always stay grouped first on :name sort
                   (if (and (eq sort-key :name)
                            (not (eq (typep a 'fs-directory) (typep b 'fs-directory))))
                       (typep a 'fs-directory)
                       (let ((ka (funcall key-fn a)) (kb (funcall key-fn b)))
                         (if ascending (funcall less ka kb) (funcall less kb ka))))))))

(defun sort-entries (app key)
  (setf (browser-ascending-p app)
        (if (eq key (browser-sort-key app))
            (not (browser-ascending-p app))
            (not (eq key :size)))
        (browser-sort-key app) key)
  (filter-entries app))

(defun filter-entries (app)
  (let* ((query (ui-value (browser-filter app)))
         (tbl (browser-table app))
         (git (fs-git-branch (browser-directory app))))
    (multiple-value-bind (pred mode-note) (compile-file-filter query)
      (let* ((visible (loop for e in (browser-entries app)
                            when (and (or (browser-show-hidden-p app) (not (entry-hidden-p e)))
                                      (funcall pred e (entry-marked-p app e)))
                              collect e))
             (ordered (sort-entry-list visible (browser-sort-key app) (browser-ascending-p app)))
             (rows (loop for e in ordered
                         for marked = (entry-marked-p app e)
                         collect (list e
                                       (if marked (format nil "[*] ~A" (entry-name e)) (entry-name e))
                                       (entry-kind e)
                                       (entry-human-size e)
                                       (entry-permissions e))))
             (n-marks (length (browser-marks app))))
        (setf (table-sort-key tbl) (browser-sort-key app)
              (table-sort-ascending tbl) (browser-ascending-p app)
              (ui-rows tbl) rows
              (ui-label-text (status-label app))
              (format nil "~D of ~D entries~@[  ·  git:~A~]~@[  ·  ~D marked~]~@[  ·  ~A~]  ·  [/ filter  Enter open  m mark  n mkdir  R rename]"
                      (length rows) (length (browser-entries app))
                      git (when (plusp n-marks) n-marks) mode-note))
        (select-entry app (and (assoc (browser-selection app) rows) (browser-selection app)))))))

(defmethod (setf ui-value) :after (text (input file-filter))
  (declare (ignore text))
  (when (slot-boundp (filter-app input) 'filter)
    (filter-entries (filter-app input))))

(defun directory-chain (dir)
  (loop for path = dir then parent
        for parent = (uiop:pathname-parent-directory-pathname path)
        collect (intern-fs-entry path) into chain
        until (equal path parent)
        finally (return (nreverse chain))))

(defun navigate-directory (app path &key from-history)
  (handler-case
      (let* ((dir (truename (uiop:ensure-directory-pathname path)))
             (prev (browser-directory app))
             (entries (directory-entries dir))
             (chain (directory-chain dir))
             (children (loop for e in entries when (typep e 'fs-directory) collect (list e (entry-name e)))))
        (unless (equal dir prev)
          (unless from-history
            (when prev (push prev (history-back app)))
            (setf (history-fwd app) nil))
          (setf (browser-selection app) nil
                (browser-marks app) nil))
        (setf (browser-directory app) dir
              (browser-entries app) entries)
        (ui-rebuild-children
         (crumbs app) (loop for e in chain collect
                        (button (entry-name e) (lambda (n) (navigate-directory app (entry-path (ui-object n)))) e)))
        (dolist (ancestor (reverse chain))
          (setf children (list (list* ancestor (entry-name ancestor) children))))
        (setf (tree-expanded (browser-tree app)) chain
              (ui-rows (browser-tree app)) children
              (ui-value (browser-tree app)) (car (last chain)))
        (filter-entries app)
        dir)
    (file-error (e) (setf (ui-label-text (status-label app)) (princ-to-string e)) nil)
    (sb-posix:syscall-error (e) (setf (ui-label-text (status-label app)) (princ-to-string e)) nil)))

(defun navigate-back (app)
  (when (history-back app)
    (let ((target (pop (history-back app))))
      (push (browser-directory app) (history-fwd app))
      (play-cue :click)
      (navigate-directory app target :from-history t))))

(defun navigate-forward (app)
  (when (history-fwd app)
    (let ((target (pop (history-fwd app))))
      (push (browser-directory app) (history-back app))
      (play-cue :click)
      (navigate-directory app target :from-history t))))

(defun navigate-up (app)
  (let* ((cur (browser-directory app))
         (parent (uiop:pathname-parent-directory-pathname cur)))
    (unless (equal cur parent)
      (play-cue :click)
      (navigate-directory app parent))))

(defun refresh-directory (app)
  (navigate-directory app (browser-directory app) :from-history t))

(defun toggle-hidden-files (app)
  (let ((on (not (browser-show-hidden-p app))))
    (setf (browser-show-hidden-p app) on
          (ui-label-text (dots-button app)) (if on "Dots ON" "Dots"))
    (play-cue :rocker)
    (filter-entries app)))

;;; ---------------------------------------------------------------------------
;;; UI Construction & Keyboard-First Navigation
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app file-browser-app) &key)
  (let* ((tbl (make-instance 'file-table :id :files
                             :headers '("Name" "Kind" "Size" "Mode")
                             :column-weights '(4 1 1 1)
                             :sort-keys '(:name :kind :size :mode)
                             :sort-key :name :sort-ascending t
                             :on-sort (lambda (k) (sort-entries app k))))
         (filter (make-instance 'file-filter :id :filter :app app :weight 1))
         (dots-b (button "Dots ON" (lambda (n) (declare (ignore n)) (toggle-hidden-files app))))
         (nav-bar (make-instance 'ui-hstack :gap 4 :padding 2
                    :children (list (button "<" (lambda (n) (declare (ignore n)) (navigate-back app)))
                                    (button ">" (lambda (n) (declare (ignore n)) (navigate-forward app)))
                                    (button "Up" (lambda (n) (declare (ignore n)) (navigate-up app)))
                                    (crumbs app)
                                    (button "Pin" (lambda (n) (declare (ignore n)) (pin-current-directory app))))))
         (toolbar (make-instance 'ui-hstack :gap 4 :padding 2
                    :children (list (label "Filter") filter dots-b
                                    (button "Mark" (lambda (n) (declare (ignore n)) (toggle-entry-mark app)))
                                    (button "New Dir" (lambda (n) (declare (ignore n)) (prompt-new-folder app)))
                                    (button "Rename" (lambda (n) (declare (ignore n)) (prompt-rename-selection app)))
                                    (button "Copy" (lambda (n) (declare (ignore n)) (copy-targets-to-file-clipboard app :copy)))
                                    (button "Paste" (lambda (n) (declare (ignore n)) (paste-from-file-clipboard app)))
                                    (button "Delete" (lambda (n) (declare (ignore n)) (prompt-delete-targets app)))
                                    (button "Shell" (lambda (n) (declare (ignore n))
                                                      (let ((dir-e (if (typep (browser-selection app) 'fs-directory)
                                                                       (browser-selection app)
                                                                       (intern-fs-entry (browser-directory app)))))
                                                        (invoke-command 'shell-at-directory dir-e))))
                                    (button "Splice" (lambda (n) (declare (ignore n)) (splice-selected-or-marked app)))
                                    (button "Refresh" (lambda (n) (declare (ignore n)) (refresh-directory app))))))
         (left-pane (make-instance 'ui-vstack :gap 4 :padding 2 :min-w 190
                      :children (list (viewport (places-table app) :weight 1 :min-h 120)
                                      (viewport (browser-tree app) :weight 2 :min-h 140))))
         (inner (make-instance 'ui-split-pane :sash-position 560 :weight 1
                               :children (list (viewport tbl :weight 1)
                                               (viewport (preview app) :weight 1))))
         (outer (make-instance 'ui-split-pane :sash-position 215 :weight 1
                               :children (list left-pane inner))))
    (setf (slot-value app 'table) tbl
          (slot-value app 'filter) filter
          (slot-value app 'dots-btn) dots-b
          (browser-bookmarks app) (default-places)
          (ui-action tbl) (lambda (n) (select-entry app (ui-value n)))
          (ui-action (places-table app))
          (lambda (n)
            (let ((e (ui-value n)))
              (when (typep e 'fs-directory)
                (play-cue :click)
                (navigate-directory app (entry-path e)))))
          (ui-action (browser-tree app))
          (lambda (n)
            (let ((path (entry-path (ui-value n))))
              (unless (equal path (browser-directory app)) (navigate-directory app path)))))
    (refresh-places app)
    (ui-attach (ui-app-root app)
               (make-instance 'ui-vstack :gap 3 :padding 3
                 :children (list nav-bar toolbar (confirm-banner app) (status-label app) outer)))
    (refresh-directory app)))

(defmethod generix.windows:app-handle-key ((app file-browser-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root))
         (in-filter-p (eq focused (browser-filter app))))
    ;; Inline prompt banner handles its own Escape / Enter
    (when (and (ui-visible-p (confirm-banner app)) (eq focused (banner-input (confirm-banner app))))
      (return-from generix.windows:app-handle-key (call-next-method)))
    ;; Filter box Escape / Return handoff
    (when (and (= state 1) in-filter-p (zerop (logand mods #x4c)))
      (cond
        ((= ks #xff1b)
         (if (plusp (length (ui-value focused)))
             (setf (ui-value focused) "")
             (let* ((tbl (browser-table app))
                    (row (or (find (ui-value tbl) (ui-children tbl) :key #'ui-object :test #'eq)
                             (first (ui-children tbl)))))
               (ui-focus root row)))
         (play-cue :click)
         (return-from generix.windows:app-handle-key t))
        ((= ks #xff0d)
         (let* ((tbl (browser-table app))
                (row (or (find (ui-value tbl) (ui-children tbl) :key #'ui-object :test #'eq)
                         (first (ui-children tbl)))))
           (when row
             (select-entry app (ui-object row))
             (ui-focus root row)))
         (play-cue :click)
         (return-from generix.windows:app-handle-key t))))
    (when (typep focused 'ui-text-input)
      (return-from generix.windows:app-handle-key (call-next-method)))
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (case ks
        (#x2f (ui-focus root (browser-filter app)) (play-cue :click)
         (return-from generix.windows:app-handle-key t))
        ((#x6a #xff54) (table-move-selection (browser-table app) 1)
         (return-from generix.windows:app-handle-key t))
        ((#x6b #xff52) (table-move-selection (browser-table app) -1)
         (return-from generix.windows:app-handle-key t))
        ((#xff0d #x6c #xff53) (open-selected-entry app)
         (return-from generix.windows:app-handle-key t))
        ((#xff08 #x68 #xff51) (navigate-up app)
         (return-from generix.windows:app-handle-key t))
        (#x2e (toggle-hidden-files app) (return-from generix.windows:app-handle-key t))
        (#x6d (toggle-entry-mark app) (return-from generix.windows:app-handle-key t))
        (#x55 (clear-marks app) (return-from generix.windows:app-handle-key t))
        (#x6e (prompt-new-folder app) (return-from generix.windows:app-handle-key t))
        (#x52 (prompt-rename-selection app) (return-from generix.windows:app-handle-key t))
        (#x63 (copy-targets-to-file-clipboard app :copy) (return-from generix.windows:app-handle-key t))
        (#x70 (paste-from-file-clipboard app) (return-from generix.windows:app-handle-key t))
        (#x64 (prompt-delete-targets app) (return-from generix.windows:app-handle-key t))
        (#x72 (refresh-directory app) (play-cue :click) (return-from generix.windows:app-handle-key t))
        (#x73 (splice-selected-or-marked app) (return-from generix.windows:app-handle-key t))
        (#x79 (when (browser-selection app)
                (copy-path-to-clipboard (entry-path (browser-selection app)))
                (play-cue :click))
         (return-from generix.windows:app-handle-key t))
        (#x69 (when (browser-selection app)
                (invoke-command 'open-inspector nil)
                (invoke-command 'inspect-anything (browser-selection app)))
         (return-from generix.windows:app-handle-key t)))))
  (call-next-method))

(define-application file-browser (:title "File & Object Browser" :default-activity :dev)
  "Browse directories, preview images/code inline, mark/operate Dired-style, and splice filesystem objects."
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
