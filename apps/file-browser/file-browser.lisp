;;;; Generix File Browser v3 ("Dolphin x Dired x Genera")
;;;; Left: Places/Bookmarks + Directory Tree
;;;; Center: Dolphin-style wrapping Icon Grid (live image thumbnails, procedural
;;;;         Motif folders, lambda Lisp tiles, Dired marks) + List/Details toggle
;;;; Right: Embedded Image Viewer & Pixel Loupe + Embedded Editor preview
;;;;        (syntax highlighting, line numbers, /search, yank, optional inline edit)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :generix.file-browser)
    (let ((dir (or *load-truename* *compile-file-truename*)))
      (when dir (load (merge-pathnames "fs-ops.lisp" dir))))))

(in-package #:generix.file-browser)

;;; ---------------------------------------------------------------------------
;;; Commands on Filesystem Presentations
;;; ---------------------------------------------------------------------------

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

(defun studio-surface-available-p (engine surface)
  ;; Revealing a window does not unshade it or dismiss another fullscreen app.
  (let ((full (generix.tier1::%find-surface-entry
               engine (generix.tier1:engine-fullscreen-surface-id engine))))
    (and (not (generix.tier1:surface-shaded-p surface))
         (or (null full) (eq full surface)
             (not (eq (generix.tier1:surface-entry-activity full)
                      (generix.tier1:surface-entry-activity surface)))
             (/= (generix.tier1:surface-entry-output-id full)
                 (generix.tier1:surface-entry-output-id surface))))))

(defun reveal-studio-window (session win app)
  "The session checks focus and identity. Also require an exposed Studio
before replacing its game, including after Activity and focus callbacks."
  (let* ((engine (generix.session:session-engine session))
         (surface (generix.windows:window-entry win)))
    (and (studio-surface-available-p engine surface)
         (generix.session:reveal-window win)
         (eq app (generix.windows:native-window-app win))
         (studio-surface-available-p engine surface))))

(defun open-rom-entry (entry)
  "Open a .gb/.gbc entry in CHROMA Studio. Reuse a desktop Studio only
after revealing its live window. A lost target during reveal cancels the load."
  (let* ((pkg (find-package :generix.gbc-studio))
         (launch-fn (and pkg (find-symbol "LAUNCH-GBC-STUDIO-WITH-ROM" pkg)))
         (load-fn (and pkg (find-symbol "GBC-STUDIO-LOAD-ROM" pkg)))
         (active-sym (and pkg (find-symbol "*ACTIVE-GBC-STUDIO*" pkg)))
         (active (and active-sym (boundp active-sym) (symbol-value active-sym)))
         (session generix.session:*active-session*)
         (reuse (and active load-fn (fboundp load-fn)))
         (win (and reuse session
                   (find active (generix.session:session-native-windows session)
                         :key #'generix.windows:native-window-app)))
         (path (entry-path entry)))
    (cond
      ((and reuse (null session))
       ;; Standalone callers have an app but no desktop window.
       (funcall load-fn active path)
       active)
      ((generix.windows:native-window-live-p win)
       (when (and (reveal-studio-window session win active)
                  (boundp active-sym)
                  (eq active (symbol-value active-sym)))
         (funcall load-fn active path)
         (setf (generix.windows:native-window-dirty-p win) t)
         win))
      ((and launch-fn (fboundp launch-fn))
       (funcall launch-fn path)))))

(define-command open-in-gbc-studio ((entry fs-entry)) ()
  "Open in CHROMA Studio to play this Game Boy or Game Boy Color ROM."
  (check-type entry fs-entry)
  (open-rom-entry entry))

(defun rom-preview-lines (entry)
  "Build a surface-aware cartridge summary card for a .gb/.gbc ROM entry."
  (let* ((pkg (find-package :generix.gbc-studio))
         (fn (and pkg (find-symbol "GBC-READ-ROM-HEADER-SUMMARY" pkg)))
         (hdr (and fn (fboundp fn) (funcall fn (entry-path entry)))))
    (if hdr
        (list (make-instance 'ui-section-card
                :title (format nil "Cartridge: ~A" (getf hdr :title))
                :subtitle (string-upcase (symbol-name (getf hdr :cgb-mode)))
                :well-body-p t
                :children
                (list (ui-lbl (format nil "Mapper: ~A  ·  ROM: ~D KiB  ·  RAM: ~D KiB"
                                      (getf hdr :mbc) (getf hdr :rom-kib) (getf hdr :ram-kib))
                              :font :mono-small :shrink-p t)
                      (ui-row :padding 0 :gap 6
                              (make-instance 'ui-badge
                                :caption (if (getf hdr :header-ok-p) "HEADER OK" "HEADER INVALID")
                                :surface :pill
                                :color-role (if (getf hdr :header-ok-p) :ok :err)
                                :hint "Game Boy cartridge header checksum")
                              (ui-lbl "Press Enter to open in CHROMA Studio"
                                      :font :mono-small :color-role :muted :shrink-p t :weight 1)))))
        (list (make-instance 'ui-section-card
                :title "Game Boy / GBC ROM"
                :well-body-p t
                :children
                (list (ui-lbl "Press Enter to open in CHROMA Studio"
                              :font :mono-small :color-role :muted :shrink-p t)))))))

(defun copy-path-to-clipboard (path &optional status)
  (let* ((s generix.session:*active-session*)
         (text (and path (ignore-errors (sb-ext:native-namestring path))))
         (copied (generix.hal:copy-clipboard-text (and s (generix.session:session-backend s)) text)))
    (when status
      (setf (ui-label-text status) (if copied (format nil "Copied ~A" text) "Path copy failed")))
    copied))

(defun send-entry-to-agent (entry status-lbl)
  (when entry
    (let* ((pkg (find-package :generix.agentic))
           (fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
      (if (and fn (fboundp fn))
          (handler-case
              (progn
                (funcall fn entry)
                (ui-play-sound :eval)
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
(defclass file-icon-grid (file-presentation-view ui-icon-grid) ())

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
;;; File Browser v3 Application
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
   (view-mode :initarg :view-mode :initform :grid :accessor browser-view-mode) ; :grid (Dolphin) | :list (Details)
   (sort-key :initform :name :accessor browser-sort-key)
   (ascending :initform t :accessor browser-ascending-p)
   (show-hidden :initform t :accessor browser-show-hidden-p)
   (marks :initform nil :accessor browser-marks)
   (clipboard :initform nil :accessor browser-clipboard)
   (bookmarks :initform nil :accessor browser-bookmarks)
   (history-back :initform nil :accessor history-back)
   (history-fwd :initform nil :accessor history-fwd)
   (crumbs :initform (make-instance 'ui-breadcrumb-bar :weight 1) :reader crumbs)
   (places-table :initform (make-instance 'file-table :id :places :headers '("Places & Bookmarks")
                                          :fit-viewport-p t :min-w 160)
                 :reader places-table)
   (tree :initform (make-instance 'directory-tree :id :directories) :reader browser-tree)
   (grid :reader browser-grid)
   (table :reader browser-details-table)
   (grid-scroller :reader grid-scroller)
   (table-scroller :reader table-scroller)
   (view-toggle-btn :reader view-toggle-button)
   (filter :reader browser-filter)
   (dots-btn :reader dots-button)
   (banner :initform (make-instance 'ui-confirm-banner :id :confirm-banner) :reader confirm-banner)
   (preview :initform (make-instance 'ui-vstack :id :preview :gap 4 :padding 4 :min-w 260) :reader preview)
   (preview-editor :initform nil :accessor preview-editor-widget)
   (preview-image-path :initform nil :accessor preview-image-path)
   (preview-image-obj :initform nil :accessor preview-image-obj)
   (thumb-cache :initform (make-hash-table :test 'equal) :reader thumb-cache)
   (thumb-cache-lru :initform (make-hash-table :test 'equal) :reader thumb-cache-lru)
   (thumb-cache-clock :initform 0 :accessor thumb-cache-clock)
   (git-badge-cache :initform (make-hash-table :test 'equal) :reader git-badge-cache)
   (cached-git-branch :initform :unloaded :accessor cached-git-branch)
   (git-badge :initform (make-instance 'ui-badge :id :git-badge :surface :pill :color-role :accent
                                       :visible-p nil :hint "Active Git branch")
              :reader git-badge)
   (marks-badge :initform (make-instance 'ui-badge :id :marks-badge :surface :pill :color-role :warn
                                         :visible-p nil :hint "Dired marked entries")
                :reader marks-badge)
   (status :initform (make-instance 'ui-label :id :status :font :mono-small :weight 1 :shrink-p t)
           :reader status-label))
  (:default-initargs :title "File & Object Browser"))

(defun browser-table (app)
  "Return the active center listing widget (Dolphin Icon Grid or Details Table)."
  (if (eq (browser-view-mode app) :grid)
      (browser-grid app)
      (browser-details-table app)))

(defun entry-btn (text fn entry &key primary hint)
  "Construct a presentation-aware ENTRY-BUTTON bound to filesystem ENTRY."
  (make-instance 'entry-button :text text :object entry :action fn :primary primary :hint hint))

(declaim (ftype function navigate-directory filter-entries refresh-directory select-entry open-selected-entry))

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
    (ui-play-sound :rocker)
    (refresh-places app)))

;;; ---------------------------------------------------------------------------
;;; Cached Pure-Lisp Thumbnails for Dolphin Icon Grid & Preview
;;; ---------------------------------------------------------------------------

(defparameter *thumb-max-dim* 128
  "Maximum width/height in pixels for cached Dolphin grid thumbnails.")
(defparameter *thumb-cache-max-entries* 128
  "Maximum number of downscaled thumbnails retained per File Browser instance.")

(defun downscale-image-thumbnail (img &optional (max-dim *thumb-max-dim*))
  "Return a GENERIX-IMAGE scaled to fit within MAX-DIM x MAX-DIM (preserving aspect ratio).
Returns IMG unchanged when it already fits within MAX-DIM."
  (when img
    (let ((sw (generix.image:image-width img))
          (sh (generix.image:image-height img)))
      (declare (type fixnum sw sh max-dim))
      (if (and (<= sw max-dim) (<= sh max-dim))
          img
          (let* ((scale (min (/ (float max-dim 1.0f0) (float sw 1.0f0))
                             (/ (float max-dim 1.0f0) (float sh 1.0f0))))
                 (tw (max 1 (min max-dim (round (* sw scale)))))
                 (th (max 1 (min max-dim (round (* sh scale)))))
                 (src (the (simple-array (unsigned-byte 8) (*)) (generix.image:image-rgba img)))
                 (dst (make-array (* 4 tw th) :element-type '(unsigned-byte 8))))
            (declare (type fixnum tw th)
                     (type (simple-array (unsigned-byte 8) (*)) src dst))
            (dotimes (ty th)
              (let ((sy (min (1- sh) (floor (* ty sh) th)))
                    (dy-base (* ty tw)))
                (declare (type fixnum sy dy-base))
                (let ((sy-base (* sy sw)))
                  (declare (type fixnum sy-base))
                  (dotimes (tx tw)
                    (let* ((sx (min (1- sw) (floor (* tx sw) tw)))
                           (so (* 4 (+ sx sy-base)))
                           (doff (* 4 (+ tx dy-base))))
                      (declare (type fixnum sx so doff))
                      (setf (aref dst doff) (aref src so)
                            (aref dst (+ doff 1)) (aref src (+ so 1))
                            (aref dst (+ doff 2)) (aref src (+ so 2))
                            (aref dst (+ doff 3)) (aref src (+ so 3))))))))
            (generix.image:make-generix-image tw th dst
              :path (generix.image:image-path img)
              :format (generix.image:image-format img)
              :name (generix.image:image-name img)))))))

(defun %evict-oldest-thumbnail (app)
  (let ((tbl (thumb-cache app))
        (lru (thumb-cache-lru app))
        (victim nil)
        (min-tick most-positive-fixnum))
    (maphash (lambda (k tick)
               (when (< tick min-tick)
                 (setf min-tick tick victim k)))
             lru)
    (when victim
      (remhash victim tbl)
      (remhash victim lru)
      t)))

(defun fast-native-image-p (entry)
  (and (typep entry 'fs-image-file)
       (<= (entry-size entry) (* 4 1024 1024))
       (member (pathname-type (entry-path entry)) '("png" "bmp" "ppm" "pgm") :test #'string-equal)))

(defun load-image-cached (app entry &key allow-external (max-dim *thumb-max-dim*))
  "Load and cache a downscaled thumbnail (<= MAX-DIM x MAX-DIM) with bounded LRU eviction."
  (let* ((key (sb-ext:native-namestring (entry-path entry)))
         (tbl (thumb-cache app))
         (lru (thumb-cache-lru app)))
    (multiple-value-bind (hit found) (gethash key tbl)
      (if found
          (progn
            (setf (gethash key lru) (incf (thumb-cache-clock app)))
            hit)
          (let* ((generix.image:*external-image-decoder-p* allow-external)
                 (raw (ignore-errors (generix.image:load-image-file (entry-path entry))))
                 (thumb (and raw (downscale-image-thumbnail raw max-dim))))
            (loop while (>= (hash-table-count tbl) *thumb-cache-max-entries*)
                  while (%evict-oldest-thumbnail app))
            (setf (gethash key tbl) thumb
                  (gethash key lru) (incf (thumb-cache-clock app)))
            thumb)))))

(defun load-full-preview-image (app entry &key (allow-external t))
  "Load full-resolution image for the embedded Image Viewer preview without retaining it in thumb-cache."
  (let ((key (sb-ext:native-namestring (entry-path entry))))
    (if (and (preview-image-obj app) (equal key (preview-image-path app)))
        (preview-image-obj app)
        (let* ((generix.image:*external-image-decoder-p* allow-external)
               (img (ignore-errors (generix.image:load-image-file (entry-path entry)))))
          (setf (preview-image-path app) key
                (preview-image-obj app) img)
          img))))

(defun entry-tile-kind (e)
  (typecase e
    (fs-directory :directory)
    (fs-lisp-file :lisp)
    (fs-image-file :image)
    (fs-text-file :text)
    (t (if (string= "Symlink" (entry-kind e)) :symlink :file))))

(defun entry-tile-badge (e &optional app)
  (typecase e
    (fs-directory
     (if app
         (let* ((cache (git-badge-cache app))
                (key (sb-ext:native-namestring (entry-path e))))
           (multiple-value-bind (hit found) (gethash key cache)
             (if found
                 hit
                 (setf (gethash key cache)
                       (if (probe-file (merge-pathnames ".git" (entry-path e))) "GIT" "")))))
         (if (probe-file (merge-pathnames ".git" (entry-path e))) "GIT" "")))
    (fs-lisp-file "LISP")
    (fs-image-file (string-upcase (or (pathname-type (entry-path e)) "IMG")))
    (t (let ((ext (pathname-type (entry-path e))))
         (cond ((string= "Symlink" (entry-kind e)) "LNK")
               ((and ext (plusp (length ext)))
                (string-upcase (subseq ext 0 (min 4 (length ext)))))
               (t "FILE"))))))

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
    (ui-play-sound :click)
    (filter-entries app)))

(defun clear-marks (app)
  (setf (browser-marks app) nil)
  (ui-play-sound :click)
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
               (ui-play-sound :eval)
               (setf (ui-label-text (status-label app))
                     (format nil "Spliced ~D marked pathnames into Listener" (length paths))))))))
      ((browser-selection app)
       (invoke-command 'splice-pathname (browser-selection app))
       (ui-play-sound :eval)))))

(defun copy-targets-to-file-clipboard (app &optional (mode :copy))
  (let ((targets (action-targets app)))
    (when targets
      (dolist (entry targets) (generix.shelf:remember-object entry))
      (setf (browser-clipboard app) (cons mode targets))
      (ui-play-sound :click)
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
            (ui-play-sound :eval)
            (refresh-directory app)
            (setf (ui-label-text (status-label app))
                  (format nil "~A ~D item~:P into ~A"
                          (if (eq mode :cut) "Moved" "Copied") done
                          (file-namestring (string-right-trim "/" (sb-ext:native-namestring dest))))))
        (error (err)
          (setf (ui-label-text (status-label app)) (format nil "Paste failed: ~A" err)))))))

(defun prompt-new-folder (app)
  (banner-open (confirm-banner app) "New folder:" :input-p t :initial-text "" :confirm-label "Create"
               :on-confirm (lambda (name)
                             (handler-case
                                 (let ((created (fs-mkdir (browser-directory app) name)))
                                   (ui-play-sound :eval)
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
                                       (ui-play-sound :eval)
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
                                         (ui-play-sound :rocker)
                                         (refresh-directory app)
                                         (setf (ui-label-text (status-label app))
                                               (format nil "Deleted ~D item~:P" (length targets))))
                                     (error (err)
                                       (setf (ui-label-text (status-label app))
                                             (format nil "Delete failed: ~A" err))))))))))

;;; ---------------------------------------------------------------------------
;;; Rich Embedded Previews: Shared Image Viewer Panel + Live Editor Preview
;;; ---------------------------------------------------------------------------

(defun preview-action (app entry text command)
  (entry-btn text
             (lambda (node)
               (let ((e (ui-object node)))
                 (handler-case
                     (progn
                       (generix.shelf:remember-object e)
                       (if (eq command 'browse-directory)
                           (navigate-directory app (entry-path e))
                           (invoke-command command e)))
                   (file-error () (setf (ui-label-text (status-label app)) "File or directory unavailable"))
                   (sb-posix:syscall-error (c) (setf (ui-label-text (status-label app)) (princ-to-string c))))))
             entry
             :hint (format nil "~A ~A" text (entry-name entry))))

(defun build-embedded-image-preview (app entry)
  (let ((img (load-full-preview-image app entry :allow-external t)))
    (if (null img)
        (list (ui-lbl "Image preview unavailable for this format" :font :mono-small :color-role :muted))
        (let* ((pkg (find-package :generix.image-studio))
               (maker (and pkg (find-symbol "MAKE-IMAGE-VIEWER-PANEL" pkg))))
          (if (and maker (fboundp maker))
              (list (funcall maker img
                             :on-pop-out (lambda () (open-image-entry entry))
                             :on-status (lambda (msg) (setf (ui-label-text (status-label app)) msg))))
              (list (make-instance 'ui-image-viewport :image img :fit-p t :loupe-p t
                                   :min-w 200 :min-h 240 :weight 1)))))))

(defun check-preview-save (entry reason path original)
  ;; The entry and its cached size can outlive the file that was selected.
  ;; Recheck the bytes even on a same-size edit or a second save.
  (when reason (error "~A" reason))
  (unless (equal (entry-path entry) (pathname path))
    (error "Open the full document to save to a different path."))
  (multiple-value-bind (current state)
      (preview-file-text entry (length (sb-ext:string-to-octets original :external-format :utf-8)))
    (unless (and (eq state :complete) (equal current original))
      (error "File changed on disk. Copy your edits and reopen the file."))))

(defun build-embedded-editor-preview (app entry)
  (multiple-value-bind (text state)
      (handler-case (preview-file-text entry) (error () nil))
    (if (null text)
        (list (ui-lbl "Preview unavailable" :font :mono-small :color-role :muted))
        (let* ((reason (ecase state
                         (:complete nil)
                         (:truncated "Read-only: first 64 KiB. Open the full file to edit.")
                         (:lossy "Read-only: invalid UTF-8. Check the file encoding.")))
               (syntax (if (typep entry 'fs-lisp-file) :lisp :plain))
               (buf (generix.editor:make-editor-buffer
                     :name (entry-name entry)
                     :pathname (entry-path entry)
                     :text text
                     :save-check (lambda (path original) (check-preview-save entry reason path original))
                     :syntax syntax))
               (ed-view (make-instance 'generix.editor:ui-editor-view
                          :id :preview-editor
                          :buffer buf
                          :read-only-p t
                          :read-only-message (or reason "Read-only preview (click Edit Inline first)")
                          :weight 1
                          :min-h 180
                          :on-save (lambda (b)
                                     (declare (ignore b))
                                     (ui-play-sound :eval)
                                     (setf (ui-label-text (status-label app))
                                           (format nil "Saved ~A" (entry-name entry))))
                          :on-status (lambda (msg)
                                       (setf (ui-label-text (status-label app)) msg))))
               (edit-btn nil)
               (save-btn nil))
          (setf (preview-editor-widget app) ed-view)
          (when reason
            (return-from build-embedded-editor-preview
              (list (make-instance 'ui-wrapped-label :text reason :color-role :warn :font :mono-small)
                    ed-view)))
          (setf save-btn (entry-btn "Save"
                                    (lambda (n)
                                      (declare (ignore n))
                                      (generix.editor:editor-ex-command ed-view "w" nil nil nil))
                                    entry :primary t :hint "Save inline edits to disk")
                (ui-visible-p save-btn) nil
                edit-btn (ui-btn "Edit Inline"
                                 (lambda ()
                                   (let ((ro (not (generix.editor:editor-view-read-only-p ed-view))))
                                     (setf (generix.editor:editor-view-read-only-p ed-view) ro
                                           (ui-label-text edit-btn) (if ro "Edit Inline" "Read-Only")
                                           (ui-visible-p save-btn) (not ro))
                                     (when (not ro)
                                       (ui-focus (ui-root-of ed-view) ed-view))
                                     (ui-play-sound :rocker)
                                     (ui-invalidate (ui-app-root app) :layout t)))
                                 :hint "Toggle inline editing"
                                 :active-fn (lambda () (not (generix.editor:editor-view-read-only-p ed-view)))))
          (list (ui-row :gap 4 :padding 2 :raised-p t
                  (ui-lbl (if (eq syntax :lisp) "Editor Preview (Lisp)" "Editor Preview (Text)")
                          :font :mono-small :color-role :muted :weight 1 :shrink-p t)
                  edit-btn save-btn)
                ed-view)))))

(defun directory-preview-nodes (entry)
  (let* ((kids (ignore-errors (directory-entries (entry-path entry))))
         (git (fs-git-branch (entry-path entry)))
         (lines (append
                 (when git
                   (list (make-instance 'ui-badge :caption (format nil "git:~A" git)
                                        :surface :pill :color-role :accent :hint "Git branch")))
                 (list (ui-lbl (format nil "Contains ~D entries (~D dirs, ~D files)"
                                       (length kids)
                                       (count-if (lambda (x) (typep x 'fs-directory)) kids)
                                       (count-if-not (lambda (x) (typep x 'fs-directory)) kids))
                               :font :mono-small :color-role :muted))
                 (when kids
                   (cons (make-instance 'ui-divider)
                         (loop for k in kids repeat 24
                               collect (ui-lbl (format nil "~A  ~A"
                                                       (if (typep k 'fs-directory) "[DIR]" "     ")
                                                       (entry-name k))
                                               :font :mono-small
                                               :color-role (when (typep k 'fs-directory) :accent))))))))
    (list (ui-scroll (apply #'ui-well :gap 2 :padding 4 lines) :weight 1 :min-h 80))))

(defun preview-selected-entry (app entry)
  ;; Sorting and model refresh also call SELECT-ENTRY. Only user input counts.
  (when entry
    (generix.shelf:remember-object entry :folder (namestring (browser-directory app))))
  (select-entry app entry))

(defun select-entry (app entry)
  (setf (browser-selection app) entry
        (ui-value (browser-grid app)) entry
        (ui-value (browser-details-table app)) entry
        (preview-editor-widget app) nil)
  (let ((content
          (when entry
            (let* ((header-box
                     (ui-well :gap 0 :padding 6
                       (ui-lbl (entry-name entry) :font :ui-bold :color-role :accent :shrink-p t)
                       (ui-lbl (format nil "~A  ·  ~A (~:D bytes)"
                                       (entry-kind entry) (entry-human-size entry) (entry-size entry))
                               :font :mono-small :shrink-p t)
                       (ui-lbl (format nil "~A (~A)  ·  UID ~D"
                                       (entry-rwx-mode entry) (entry-permissions entry)
                                       (sb-posix:stat-uid (entry-stat entry)))
                               :font :mono-small :color-role :num :shrink-p t)))
                   (cmd-buttons
                     (append
                      (loop for (lbl command) in (entry-commands entry)
                            collect (preview-action app entry lbl command))
                      (when (rom-file-entry-p entry)
                        (list (entry-btn "CHROMA Studio" (lambda (n) (declare (ignore n)) (open-rom-entry entry))
                                         entry :primary t :hint "Load ROM in CHROMA Studio")))
                      (list (entry-btn "Inspect"
                                       (lambda (n)
                                         (invoke-command 'open-inspector nil)
                                         (invoke-command 'inspect-anything (ui-object n)))
                                       entry :hint "Open in Object Inspector (i)")
                            (entry-btn "Copy Path"
                                       (lambda (n)
                                         (declare (ignore n))
                                         (generix.shelf:remember-object entry)
                                         (copy-path-to-clipboard (entry-path entry) (status-label app))
                                         (ui-play-sound :click))
                                       entry :hint "Copy full path to clipboard (y)")
                            (entry-btn "Agent"
                                       (lambda (n)
                                         (declare (ignore n))
                                         (send-entry-to-agent entry (status-label app)))
                                       entry :hint "Present entry to Agent Desk"))))
                   (action-bar (make-instance 'ui-hstack :gap 4 :padding 2 :children cmd-buttons))
                   (body
                     (cond
                       ((typep entry 'fs-image-file)
                        (build-embedded-image-preview app entry))
                       ((rom-file-entry-p entry)
                        (rom-preview-lines entry))
                       ((typep entry 'fs-text-file)
                        (build-embedded-editor-preview app entry))
                       ((typep entry 'fs-directory)
                        (directory-preview-nodes entry))
                       ((string= "Symlink" (entry-kind entry))
                        (list (ui-lbl (format nil "Target -> ~A" (or (entry-symlink-target entry) "unknown"))
                                      :font :mono-small :color-role :muted))))))
              (append (list header-box action-bar) body)))))
    (ui-rebuild-children (preview app)
                         (or content (list (ui-lbl "Select an entry to preview." :font :mono-small :color-role :muted))))))

(defun open-selected-entry (app)
  (let ((e (browser-selection app)))
    (when e
      (generix.shelf:remember-object e)
      (typecase e
        (fs-directory (navigate-directory app (entry-path e)))
        (fs-lisp-file (invoke-command 'edit-lisp-file e))
        (fs-image-file (open-image-entry e))
        (t (cond
             ((rom-file-entry-p e) (open-rom-entry e))
             ((typep e 'fs-text-file) (invoke-command 'edit-source (entry-path e)))
             (t (invoke-command 'open-inspector nil) (invoke-command 'inspect-anything e))))))))

;;; ---------------------------------------------------------------------------
;;; Sorting, Filtering, View Mode Toggle & Navigation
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

(defun set-view-mode (app mode)
  "Switch the center listing between :GRID (Dolphin Icon Grid) and :LIST (Details Table)."
  (unless (eq mode (browser-view-mode app))
    (setf (browser-view-mode app) mode
          (ui-visible-p (grid-scroller app)) (eq mode :grid)
          (ui-visible-p (table-scroller app)) (eq mode :list))
    (unless (eq mode (ui-value (view-toggle-button app)))
      (setf (ui-value (view-toggle-button app)) mode))
    (ui-play-sound :rocker)
    (ui-invalidate (ui-app-root app) :layout t))
  mode)

(defun toggle-view-mode (app)
  "Toggle the center listing between :GRID and :LIST view modes."
  (set-view-mode app (if (eq (browser-view-mode app) :grid) :list :grid)))

(defun filter-entries (app)
  (let* ((query (ui-value (browser-filter app)))
         (tbl (browser-details-table app))
         (grid (browser-grid app))
         (git (if (eq (cached-git-branch app) :unloaded)
                  (setf (cached-git-branch app) (fs-git-branch (browser-directory app)))
                  (cached-git-branch app))))
    (multiple-value-bind (pred mode-note) (compile-file-filter query)
      (let* ((visible (loop for e in (browser-entries app)
                            when (and (or (browser-show-hidden-p app) (not (entry-hidden-p e)))
                                      (funcall pred e (entry-marked-p app e)))
                              collect e))
             (ordered (sort-entry-list visible (browser-sort-key app) (browser-ascending-p app)))
             (tbl-rows (loop for e in ordered
                             for marked = (entry-marked-p app e)
                             collect (list e
                                           (if marked (format nil "[*] ~A" (entry-name e)) (entry-name e))
                                           (entry-kind e)
                                           (entry-human-size e)
                                           (entry-permissions e))))
             (grid-rows (loop for e in ordered
                              for marked = (entry-marked-p app e)
                              for thumb = (when (fast-native-image-p e) (load-image-cached app e :allow-external nil))
                              collect (list e (entry-name e) (entry-tile-kind e)
                                            (entry-tile-badge e app) thumb marked)))
             (n-marks (length (browser-marks app))))
        (let ((gbadge (git-badge app))
              (mbadge (marks-badge app)))
          (setf (ui-visible-p gbadge) (not (null git)))
          (when git
            (setf (ui-badge-caption gbadge) (format nil "git:~A" git)))
          (setf (ui-visible-p mbadge) (plusp n-marks))
          (when (plusp n-marks)
            (setf (ui-badge-caption mbadge) (format nil "~D marked" n-marks))))
        (setf (table-sort-key tbl) (browser-sort-key app)
              (table-sort-ascending tbl) (browser-ascending-p app)
              (ui-rows tbl) tbl-rows
              (ui-rows grid) grid-rows
              (ui-label-text (status-label app))
              (format nil "~D of ~D entries~@[  ·  ~A~]  ·  [v grid/list  / filter  Enter open  m mark  n mkdir]"
                      (length ordered) (length (browser-entries app)) mode-note))
        (select-entry app (and (assoc (browser-selection app) tbl-rows) (browser-selection app)))))))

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
                (browser-marks app) nil
                (preview-image-path app) nil
                (preview-image-obj app) nil))
        (clrhash (git-badge-cache app))
        (setf (cached-git-branch app) :unloaded
              (browser-directory app) dir
              (browser-entries app) entries)
        (ui-rebuild-children
         (crumbs app) (loop for e in chain collect
                        (entry-btn (entry-name e)
                                   (lambda (n) (navigate-directory app (entry-path (ui-object n))))
                                   e :hint (format nil "Jump to ~A" (entry-name e)))))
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
      (ui-play-sound :click)
      (navigate-directory app target :from-history t))))

(defun navigate-forward (app)
  (when (history-fwd app)
    (let ((target (pop (history-fwd app))))
      (push (browser-directory app) (history-back app))
      (ui-play-sound :click)
      (navigate-directory app target :from-history t))))

(defun navigate-up (app)
  (let* ((cur (browser-directory app))
         (parent (uiop:pathname-parent-directory-pathname cur)))
    (unless (equal cur parent)
      (ui-play-sound :click)
      (navigate-directory app parent))))

(defun refresh-directory (app)
  (navigate-directory app (browser-directory app) :from-history t))

(defun toggle-hidden-files (app)
  (let ((on (not (browser-show-hidden-p app))))
    (setf (browser-show-hidden-p app) on
          (ui-label-text (dots-button app)) (if on "Dots ON" "Dots"))
    (ui-play-sound :rocker)
    (filter-entries app)))

;;; ---------------------------------------------------------------------------
;;; UI Construction & Keyboard-First Navigation
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((app file-browser-app) &key)
  (let* ((grid (make-instance 'file-icon-grid :id :files-grid
                              :on-activate (lambda (g obj)
                                             (declare (ignore g))
                                             (select-entry app obj)
                                             (open-selected-entry app))))
         (tbl (make-instance 'file-table :id :files
                             :fit-viewport-p t :min-w 300
                             :headers '("Name" "Kind" "Size" "Mode")
                             :column-weights '(4 1 1 1)
                             :sort-keys '(:name :kind :size :mode)
                             :sort-key :name :sort-ascending t
                             :on-sort (lambda (k) (sort-entries app k))))
         (g-scroll (ui-scroll grid :weight 1 :min-h 80))
         (t-scroll (ui-scroll tbl :weight 1 :min-h 80))
         (filter (make-instance 'file-filter :id :filter :app app :weight 1))
         (dots-b (ui-btn "Dots ON" (lambda () (toggle-hidden-files app))
                         :hint "Toggle hidden dotfiles (.)"
                         :active-fn (lambda () (browser-show-hidden-p app))))
         (view-bar (make-instance 'ui-segmented-bar :id :view-mode
                                  :options '((:grid . "Grid") (:list . "List"))
                                  :value (browser-view-mode app)
                                  :hint "Switch Icon Grid / Details List (v)"
                                  :on-change (lambda (bar val)
                                               (declare (ignore bar))
                                               (set-view-mode app val))))
         (nav-bar (ui-toolbar :gap 4 :padding 2
                    (ui-btn "<" (lambda () (navigate-back app)) :hint "Previous directory")
                    (ui-btn ">" (lambda () (navigate-forward app)) :hint "Next directory")
                    (ui-btn "Up" (lambda () (navigate-up app)) :hint "Parent directory (Backspace)")
                    (crumbs app)
                    (ui-btn "Pin" (lambda () (pin-current-directory app)) :hint "Pin or unpin folder in Places")))
         (toolbar (ui-toolbar :gap 4 :padding 2
                    (ui-lbl "Filter") filter view-bar dots-b
                    (ui-btn "Mark" (lambda () (toggle-entry-mark app)) :hint "Toggle Dired mark (m)")
                    (ui-btn "New Dir" (lambda () (prompt-new-folder app)) :hint "Create folder (n)")
                    (ui-btn "Rename" (lambda () (prompt-rename-selection app)) :hint "Rename selection (R)")
                    (ui-btn "Copy" (lambda () (copy-targets-to-file-clipboard app :copy)) :hint "Copy targets (c)")
                    (ui-btn "Paste" (lambda () (paste-from-file-clipboard app)) :hint "Paste file clipboard (p)")
                    (ui-btn "Delete" (lambda () (prompt-delete-targets app)) :hint "Delete targets (d)")
                    (ui-btn "Shell" (lambda ()
                                      (let ((dir-e (if (typep (browser-selection app) 'fs-directory)
                                                       (browser-selection app)
                                                       (intern-fs-entry (browser-directory app)))))
                                        (invoke-command 'shell-at-directory dir-e)))
                            :hint "Open Shell at folder")
                    (ui-btn "Splice" (lambda () (splice-selected-or-marked app)) :hint "Splice path(s) into Listener (s)")
                    (ui-btn "Refresh" (lambda () (refresh-directory app)) :hint "Refresh directory (r)")))
         (status-bar (ui-status-bar :id :status-strip
                       (status-label app) (git-badge app) (marks-badge app)))
         (left-pane (ui-col :gap 4 :padding 2 :min-w 185
                      (ui-scroll (places-table app) :weight 1 :min-h 120)
                      (ui-scroll (browser-tree app) :weight 2 :min-h 140)))
         (center-pane (ui-col :gap 0 :padding 0 :min-w 320 g-scroll t-scroll))
         (inner (make-instance 'ui-split-pane :sash-position 560 :weight 1
                               :children (list center-pane (preview app))))
         (outer (make-instance 'ui-split-pane :sash-position 205 :weight 1
                               :children (list left-pane inner))))
    (setf (slot-value app 'grid) grid
          (slot-value app 'table) tbl
          (slot-value app 'grid-scroller) g-scroll
          (slot-value app 'table-scroller) t-scroll
          (slot-value app 'view-toggle-btn) view-bar
          (slot-value app 'filter) filter
          (slot-value app 'dots-btn) dots-b
          (ui-visible-p g-scroll) (eq (browser-view-mode app) :grid)
          (ui-visible-p t-scroll) (eq (browser-view-mode app) :list)
          (browser-bookmarks app) (default-places)
          (ui-action grid) (lambda (n) (preview-selected-entry app (ui-value n)))
          (ui-action tbl) (lambda (n) (preview-selected-entry app (ui-value n)))
          (ui-action (places-table app))
          (lambda (n)
            (let ((e (ui-value n)))
              (when (typep e 'fs-directory)
                (ui-play-sound :click)
                (navigate-directory app (entry-path e)))))
          (ui-action (browser-tree app))
          (lambda (n)
            (let ((path (entry-path (ui-value n))))
              (unless (equal path (browser-directory app)) (navigate-directory app path)))))
    (refresh-places app)
    (ui-attach (ui-app-root app)
               (ui-col :gap 3 :padding 3 nav-bar toolbar (confirm-banner app) status-bar outer))
    (refresh-directory app)))

(defmethod generix.windows:app-handle-key ((app file-browser-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app))
         (focused (ui-focused-node root))
         (in-filter-p (eq focused (browser-filter app))))
    ;; Inline editor preview & confirm banner handle their own keys when focused!
    (when (and (preview-editor-widget app) (eq focused (preview-editor-widget app)))
      (return-from generix.windows:app-handle-key (call-next-method)))
    (when (and (ui-visible-p (confirm-banner app)) (eq focused (banner-input (confirm-banner app))))
      (return-from generix.windows:app-handle-key (call-next-method)))
    ;; Filter box Escape / Return handoff
    (when (and (= state 1) in-filter-p (zerop (logand mods #x4c)))
      (cond
        ((= ks #xff1b)
         (if (plusp (length (ui-value focused)))
             (setf (ui-value focused) "")
             (let* ((view (browser-table app))
                    (row (or (find (ui-value view) (ui-children view) :key #'ui-object :test #'eq)
                             (first (ui-children view)))))
               (ui-focus root row)))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))
        ((= ks #xff0d)
         (let* ((view (browser-table app))
                (row (or (find (ui-value view) (ui-children view) :key #'ui-object :test #'eq)
                         (first (ui-children view)))))
           (when row
             (preview-selected-entry app (ui-object row))
             (ui-focus root row)))
         (ui-play-sound :click)
         (return-from generix.windows:app-handle-key t))))
    (when (typep focused 'ui-text-input)
      (return-from generix.windows:app-handle-key (call-next-method)))
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (let ((grid-p (eq (browser-view-mode app) :grid)))
        (case ks
          (#x2f (ui-focus root (browser-filter app)) (ui-play-sound :click)
           (return-from generix.windows:app-handle-key t))
          (#x76 (toggle-view-mode app) (return-from generix.windows:app-handle-key t)) ; 'v' -> Grid/List
          ((#x6a #xff54)
           (if grid-p
               (grid-move-selection (browser-grid app) (max 1 (grid-columns (browser-grid app))))
               (table-move-selection (browser-details-table app) 1))
           (return-from generix.windows:app-handle-key t))
          ((#x6b #xff52)
           (if grid-p
               (grid-move-selection (browser-grid app) (- (max 1 (grid-columns (browser-grid app)))))
               (table-move-selection (browser-details-table app) -1))
           (return-from generix.windows:app-handle-key t))
          ((#x6c #xff53)
           (if grid-p
               (grid-move-selection (browser-grid app) 1)
               (open-selected-entry app))
           (return-from generix.windows:app-handle-key t))
          ((#x68 #xff51)
           (if grid-p
               (grid-move-selection (browser-grid app) -1)
               (navigate-up app))
           (return-from generix.windows:app-handle-key t))
          (#xff0d (open-selected-entry app) (return-from generix.windows:app-handle-key t))
          (#xff08 (navigate-up app) (return-from generix.windows:app-handle-key t))
          (#x2e (toggle-hidden-files app) (return-from generix.windows:app-handle-key t))
          (#x6d (toggle-entry-mark app) (return-from generix.windows:app-handle-key t))
          (#x55 (clear-marks app) (return-from generix.windows:app-handle-key t))
          (#x6e (prompt-new-folder app) (return-from generix.windows:app-handle-key t))
          (#x52 (prompt-rename-selection app) (return-from generix.windows:app-handle-key t))
          (#x63 (copy-targets-to-file-clipboard app :copy) (return-from generix.windows:app-handle-key t))
          (#x70 (paste-from-file-clipboard app) (return-from generix.windows:app-handle-key t))
          (#x64 (prompt-delete-targets app) (return-from generix.windows:app-handle-key t))
          (#x72 (refresh-directory app) (ui-play-sound :click) (return-from generix.windows:app-handle-key t))
          (#x73 (splice-selected-or-marked app) (return-from generix.windows:app-handle-key t))
          (#x79 (when (browser-selection app)
                  (generix.shelf:remember-object (browser-selection app))
                  (copy-path-to-clipboard (entry-path (browser-selection app)) (status-label app))
                  (ui-play-sound :click))
           (return-from generix.windows:app-handle-key t))
          (#x69 (when (browser-selection app)
                  (invoke-command 'open-inspector nil)
                  (invoke-command 'inspect-anything (browser-selection app)))
           (return-from generix.windows:app-handle-key t))))))
  (call-next-method))

(define-application file-browser (:title "File & Object Browser" :default-activity :dev)
  "Dolphin-style Icon Grid + Dired file manager with embedded Image Viewer and Editor previews."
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
