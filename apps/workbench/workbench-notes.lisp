;;;; Generix Super-Workbench notebook. Local Markdown pages are files under
;;;; *NOTES-DIR*, the SilverBullet space, and are listed as its folder tree.
;;;; Switchyard notes have their own section of the sidebar. Both are edited in
;;;; the same editor view as Code (see UI-CODE-VIEW in workbench.lisp).
;;;; Switchyard edits are journaled locally until acknowledged. One background
;;;; worker lists, reads and publishes them, so no click or keystroke waits for
;;;; the Switchyard CLI. Providers only exchange data with the UI thread.
(in-package #:generix.workbench)

(defvar *notes-dir* (merge-pathnames "Documents/SilverBulletAiMemory/" (user-homedir-pathname))
  "Root directory for local SilverBullet Markdown pages.")
(defvar *notes-outbox-dir* (merge-pathnames ".local/state/generix/notes-outbox/" (user-homedir-pathname))
  "Private journal of remote edits. Only the UI thread writes or removes entries.")
(defvar *notes-idle-sync-ms* 10000
  "An edited Switchyard note is sent after this many milliseconds without another edit.")
(defvar *notes-max-sync-ms* 600000
  "An edited Switchyard note is sent at the latest this many milliseconds after its first unsent edit.")
(defun notes-clock ()
  (values (floor (get-internal-real-time)
                 (load-time-value (max 1 (floor internal-time-units-per-second 1000))))))
(defvar *notes-clock-fn* 'notes-clock
  "Function of no arguments returning milliseconds on a monotonic clock. Called on the UI thread.")
(defvar *notes-cache-dir* nil
  "Optional override for the revision-keyed local Switchyard note disk cache.")

(defun notes-cache-directory ()
  (uiop:ensure-directory-pathname
   (or *notes-cache-dir*
       (merge-pathnames "generix/switchyard-notes/"
                        (uiop:ensure-directory-pathname
                         (or (uiop:getenvp "XDG_CACHE_HOME")
                             (merge-pathnames ".cache/" (user-homedir-pathname))))))))

(defun note-cache-path (id)
  (when (and (stringp id) (plusp (length id)))
    (let ((safe (map 'string (lambda (c) (if (or (alphanumericp c) (find c "-_")) c #\_)) id)))
      (merge-pathnames (format nil "~A.sexp" safe) (notes-cache-directory)))))

(defun read-cached-note (id expected-revision)
  (let ((path (note-cache-path id)))
    (when (and path expected-revision (probe-file path))
      (ignore-errors
        (let ((form (with-open-file (in path :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil)) (read in nil nil))))))
          (when (and (listp form)
                     (equal id (getf form :id))
                     (equal expected-revision (getf form :revision))
                     (stringp (getf form :content)))
            (values (getf form :content) (getf form :revision))))))))

(defun write-cached-note (id revision content)
  (let ((path (note-cache-path id)))
    (when (and path revision (stringp content))
      (ignore-errors
        (ensure-directories-exist path)
        (uiop:with-temporary-file (:stream out :pathname tmp
                                   :directory (uiop:pathname-directory-pathname path)
                                   :direction :output :prefix ".note-cache-" :external-format :utf-8)
          (with-standard-io-syntax
            (write (list :version 1 :id id :revision revision :content content)
                   :stream out :readably nil :escape t)
            (terpri out))
          (close out)
          (uiop:rename-file-overwriting-target tmp path))))))

(defstruct page
  "A notebook presentation identifying a local document, remote note or artifact."
  kind id title path revision description)
(defmethod present-object ((page page)) (values 'presentation-object (page-title page)))

(defun sy-json (args &optional content)
  (multiple-value-bind (output diagnostic exit)
      (generix.async:run-bounded-command (cons "switchyard" args) :input content :timeout 12)
    (unless (zerop exit)
      (error "Switchyard exited with status ~D. ~A" exit (subseq diagnostic 0 (min 240 (length diagnostic)))))
    (generix.json:parse-json output)))

(defun sy-page (record kind)
  (let ((id (gethash "id" record)))
    (unless (stringp id) (error "Switchyard returned an entry without an ID"))
    (make-page :kind kind :id id :title (or (gethash "title" record) id)
               :revision (gethash "revision" record)
               :description (or (gethash "snippet" record) (gethash "filename" record)))))
(defun switchyard-note-provider (operation &key id title content revision)
  (ecase operation
    (:list
     (loop for (kind args key) in '((:switchyard ("notes" "list") "notes")
                                     (:artifact ("artifact" "list") "artifacts"))
           append (loop for item across (gethash key (sy-json args)) collect (sy-page item kind))))
    (:read
     (let ((record (sy-json (list "notes" "show" id))))
       (values (gethash "content" record) (gethash "revision" record))))
    (:publish
     (let* ((args (if id (append (list "notes" "set" id "-")
                                 (when revision (list "--expected-revision" revision)))
                      (list "notes" "new" (concatenate 'string "--title=" title) "--content" "-")))
            (reply (sy-json args content)))
       (sy-page (or (gethash "note" reply) reply) :switchyard)))))

(defvar *switchyard-notes-provider* 'switchyard-note-provider
  "Function (operation &key id title content revision). :LIST returns PAGE objects,
:READ returns Markdown and revision, :PUBLISH returns the published PAGE. Called on a worker.")

(defun hidden-note-name-p (name)
  "True for a file or folder the notebook leaves alone: dot files and _plug-style folders."
  (or (not (stringp name)) (zerop (length name)) (find (char name 0) "._")))
(defun note-path-under-root-p (path)
  "True when PATH is a Markdown page of this notebook: really below its root,
at any depth, and in no hidden folder."
  (let ((root (probe-file (uiop:ensure-directory-pathname *notes-dir*))) (actual (probe-file path)))
    (let ((relative (and root actual (uiop:subpathp actual root))))
      (and relative (equal (pathname-type actual) "md")
           (notany #'hidden-note-name-p (rest (pathname-directory relative)))))))

(defun local-note-id (path root)
  "Return the native relative stem of a local Markdown page under ROOT."
  (let ((relative (or (uiop:subpathp path root) (error "Page outside this notebook"))))
    (sb-ext:native-namestring (make-pathname :type nil :defaults relative))))

(defun markdown-title (path)
  (with-open-file (s path :external-format :utf-8)
    (loop repeat 100 for line = (read-line s nil nil) while line
          when (uiop:string-prefix-p "# " line) return (string-trim " " (subseq line 2))
          finally (return (pathname-name path)))))
(defun scan-pages ()
  "Every Markdown page of the notebook: its root and all of its folders, as the
SilverBullet space lays them out. Symbolic links and hidden folders are skipped."
  (let ((root (probe-file (uiop:ensure-directory-pathname *notes-dir*))) pages)
    (labels ((visit (dir)
               (sb-ext:map-directory
                (lambda (path)
                  (let ((mode (sb-posix:stat-mode (sb-posix:lstat path))))
                    (cond ((hidden-note-name-p (file-namestring path)))
                          ;; MAP-DIRECTORY hands us a file pathname. Preserve
                          ;; literal punctuation when moving its last component
                          ;; into the directory, including brackets and stars.
                          ((sb-posix:s-isdir mode)
                           (visit (sb-ext:parse-native-namestring
                                   (concatenate 'string (sb-ext:native-namestring path) "/"))))
                          ((and (sb-posix:s-isreg mode) (equal "md" (pathname-type path))
                                (note-path-under-root-p path))
                           (let ((id (local-note-id path root)))
                             (push (make-page :kind :local :id id :path (truename path)
                                              :title (markdown-title path)) pages))))))
                dir :directories :as-files :classify-symlinks nil)))
      (when root (visit root)))
    (sort pages #'string-lessp :key #'page-id)))

;;; The cache of one Switchyard note. CONTENT at REVISION is the server's copy
;;; as last read or accepted. BUFFER, once opened, is the copy being edited:
;;; it differs from the server while its revision differs from SYNCED.
(defclass note-entry ()
  ((page :initarg :page :reader entry-page)
   (content :initarg :content :initform nil :accessor entry-content)
   (revision :initarg :revision :initform nil :accessor entry-revision)
   (buffer :initform nil :accessor entry-buffer)
   (journal :initarg :journal :initform nil :accessor entry-journal)
   (seen :initform 0 :accessor entry-seen)
   (synced :initform 0 :accessor entry-synced)
   (first-dirty-ms :initform nil :accessor entry-first-dirty-ms)
   (last-edit-ms :initform nil :accessor entry-last-edit-ms)
   (sending :initform nil :accessor entry-sending)
   (sent-text :initform nil :accessor entry-sent-text)
   (pending-first-ms :initform nil :accessor entry-pending-first-ms)
   (failures :initform 0 :accessor entry-failures)
   (retry-ms :initform nil :accessor entry-retry-ms)
   (conflict :initform nil :accessor entry-conflict-p)
   ;; Only an explicit review can authorize replacing this exact revision.
   ;; Closing or replaying the notebook always requires another review.
   (reviewing :initform nil :accessor entry-reviewing-p)
   (reviewed-revision :initform nil :accessor entry-reviewed-revision)
   ;; The local edit the user agreed to discard, never a server revision.
   (reload-buffer-revision :initform nil :accessor entry-reload-buffer-revision)
   (fetching :initform nil :accessor entry-fetching-p)
   (wanted :initform nil :accessor entry-wanted-p)
   (last-touch :initform 0 :accessor entry-last-touch)))

(defclass note-job ()
  ((operation :initarg :operation :reader note-job-operation)
   (args :initarg :args :initform nil :reader note-job-args)
   (entry :initarg :entry :initform nil :reader note-job-entry)
   (urgent :initarg :urgent :initform nil :reader note-job-urgent-p)
   ;; Tests bind these per thread; a job carries the values of its request.
   (provider :initform *switchyard-notes-provider* :reader note-job-provider)
   (dir :initform *notes-dir* :reader note-job-dir)))

(defclass notes-state ()
  ((local :initform nil :accessor local-pages)
   (remote :initform nil :accessor remote-pages)
   (buffers :initform (make-hash-table) :reader note-buffers)
   (entries :initform nil :accessor note-entries)
   (open :initform nil :accessor open-entries)
   (lock :initform (sb-thread:make-mutex :name "Workbench notes") :reader note-lock)
   (queue :initform nil :accessor note-queue)
   (inbox :initform nil :accessor note-inbox)
   (worker :initform nil :accessor note-worker)
   (listing :initform nil :accessor notes-listing-p)
   ;; The explicit Reload follows one list job and then its fresh read.
   (reload-job :initform nil :accessor notes-reload-job)
   (offline :initform nil :accessor notes-offline-p)
   (drafts :initform 0 :accessor draft-count)
   (shown-kind :initform nil :accessor shown-kind)
   (shown-detail :initform 0 :accessor shown-detail)
   (content-clock :initform 0 :accessor notes-content-clock)))

(defparameter *notes-content-cache-limit* 64
  "Maximum number of clean, unopened remote note entries that retain ENTRY-CONTENT in RAM.")

(defun touch-note-entry (state entry)
  (when (and state entry)
    (setf (entry-last-touch entry) (incf (notes-content-clock state)))))

(defun trim-note-content-cache (state &optional keep-entry)
  "Drop in-memory ENTRY-CONTENT from oldest clean, unopened remote entries beyond *NOTES-CONTENT-CACHE-LIMIT*."
  (when state
    (let ((clean-cached
            (loop for e in (note-entries state)
                  when (and (not (eq e keep-entry))
                            (entry-content e)
                            (page-id (entry-page e))
                            (null (entry-buffer e))
                            (not (entry-dirty-p e))
                            (not (entry-sending e))
                            (not (entry-wanted-p e)))
                    collect e)))
      (when (> (length clean-cached) *notes-content-cache-limit*)
        (let* ((sorted (sort clean-cached #'< :key #'entry-last-touch))
               (excess (- (length sorted) *notes-content-cache-limit*)))
          (loop for e in sorted repeat excess
                do (setf (entry-content e) nil)))))))

(defmethod buffer-evictable-p :around ((app workbench-app) buffer)
  (let* ((nv (widget app :note-view))
         (state (notes-model app))
         (page (and state (gethash buffer (note-buffers state)))))
    (and (not (and nv (slot-boundp nv 'buffer) (eq buffer (code-buffer nv))))
         (not (and state (find buffer (open-entries state) :key #'entry-buffer)))
         (not (and page (fboundp 'workbench-pin-p)
                   (or (and (page-id page) (funcall 'workbench-pin-p :note (page-id page)))
                       (and (page-title page) (funcall 'workbench-pin-p :note (page-title page))))))
         (call-next-method))))

(defmethod note-buffer-evicted ((app workbench-app) buffer)
  (let ((state (notes-model app)))
    (when state (remhash buffer (note-buffers state)))))

(defun request-note-data (provider operation args)
  (handler-case
      (multiple-value-bind (value revision) (apply provider operation args)
        (ecase operation
          (:list (unless (and (listp value) (every #'page-p value))
                   (error "Expected a list of Switchyard pages")))
          (:read (check-type value string)
                 (check-type revision (and string (not (string 0)))))
          (:publish (check-type value page)
                    (check-type (page-id value) (and string (not (string 0))))
                    (check-type (page-revision value) (and string (not (string 0))))))
        (list :ok value revision))
    (error (e) (list :error (princ-to-string e)))))

;;; One worker at a time takes jobs in order and leaves every reply in the
;;; inbox. The UI thread reads the inbox from SYNC-NOTES. The worker exits when
;;; the queue is empty, so an idle notebook has no thread.
(defun run-note-job (job)
  ;; The UI captured the ID, base revision and text together. Even after
  ;; shutdown a worker only touches the immutable request and its reply.
  (let* ((provider (note-job-provider job)) (op (note-job-operation job))
         (args (note-job-args job)) (id (getf args :id))
         (reply (request-note-data provider op args)))
    (when (and (eq op :publish) id (eq (first reply) :error))
      (destructuring-bind (status text &optional revision)
          (request-note-data provider :read (list :id id))
        (when (eq status :ok)
          (cond ((equal text (getf args :content))
                 ;; The write may have committed before the CLI lost its reply.
                 (return-from run-note-job
                   (list :ok (make-page :kind :switchyard :id id :title (getf args :title)
                                        :revision revision))))
                ((not (equal revision (getf args :revision)))
                 (return-from run-note-job (list :conflict (second reply))))))))
    reply))

(defun note-worker-loop (state)
  (flet ((post (job kind data)
           (sb-thread:with-mutex ((note-lock state))
             (setf (note-inbox state) (nconc (note-inbox state) (list (list job kind data)))))))
    (loop
      (let ((job (sb-thread:with-mutex ((note-lock state))
                   (or (pop (note-queue state))
                       (progn (setf (note-worker state) nil) (return))))))
        (when (eq :list (note-job-operation job))
          ;; Local pages do not wait for the Switchyard listing.
          (post job :inventory (let ((*notes-dir* (note-job-dir job)))
                                 (handler-case (cons :ok (scan-pages))
                                   (error (e) (cons :error (princ-to-string e)))))))
        (post job :reply (run-note-job job))))))

(defun start-note-worker (state)
  (sb-thread:with-mutex ((note-lock state))
    (when (and (note-queue state) (null (note-worker state)))
      (setf (note-worker state)
            (sb-thread:make-thread #'note-worker-loop :arguments (list state) :name "Workbench notes")))))

(defun enqueue-note-job (app operation args &key entry urgent)
  (let ((state (notes-model app))
        (job (make-instance 'note-job :operation operation :args args :entry entry :urgent urgent)))
    (sb-thread:with-mutex ((note-lock state))
      (if urgent
          (push job (note-queue state))
          (setf (note-queue state) (nconc (note-queue state) (list job)))))
    (handler-case (start-note-worker state)
      (error (e) (note-problem app (princ-to-string e))))
    job))

(defun notes-busy-p (app)
  "True while a request is queued, running or waiting to be read by the UI thread."
  (let ((state (notes-model app)))
    (and state (or (note-worker state) (note-queue state) (note-inbox state)) t)))

(defun note-problem (app text)
  (status app text)
  (log-line app (format nil "Notes  ~A" text)))

(defun fuzzy-note-p (query text)
  (loop with start = 0 for c across query
        for pos = (position c text :start start :test #'char-equal)
        always pos do (setf start (1+ pos))))

(defun entry-dirty-p (entry)
  (let ((buffer (entry-buffer entry)))
    (and buffer (/= (ed:buffer-revision buffer) (entry-synced entry)))))

(defun entry-has-local-work-p (entry)
  "Protect unsent edits, including a journal that could replay on restart."
  (or (entry-dirty-p entry) (entry-sending entry) (entry-conflict-p entry)
      (entry-journal entry)
      (and (entry-buffer entry) (ed:buffer-modified-p (entry-buffer entry)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(register-note-source unregister-note-source list-note-sources)))

(defstruct (note-source (:include extension)) list-fn open-fn)
(defvar *note-sources* (make-hash-table))

(defun list-note-sources ()
  "External Notes roots, in the order displayed after the two built-in notebooks."
  (sorted-extensions *note-sources*))

(defun refresh-note-sources ()
  (maphash (lambda (app live)
             (declare (ignore live))
             (when (notes-model app) (update-note-rows app)))
           *live-workbenches*))

(defun register-note-source (id &key label (order 50) list-fn open-fn)
  "Add a collapsible Notes root. LIST-FN takes APP and returns (string-id title)
pairs. OPEN-FN takes APP and the selected string ID. Call on the UI thread."
  (check-type id keyword)
  (when (member id '(:silverbullet :switchyard :artifact :local)) (error "Reserved Notes ID ~S" id))
  (check-type order real)
  (check-type label (or null string))
  (let ((source (make-note-source :id id :label (or label (string-capitalize id)) :order order
                                  :list-fn list-fn :open-fn open-fn :error-handler *extension-error-handler*)))
    (setf (gethash id *note-sources*) source)
    (refresh-note-sources)
    source))
(defun unregister-note-source (id)
  "Remove the named notebook provider and refresh open notebook views."
  (when (remhash id *note-sources*) (refresh-note-sources) t))

(defun external-note-pages (app)
  (loop for source in (list-note-sources) append
        (handler-case
            (loop for (id title) in (funcall (note-source-list-fn source) app)
                  do (check-type id string) (check-type title string)
                  collect (make-page :kind (extension-id source) :id id :title title))
          (error (c) (extension-problem source app c) nil))))

(defun note-tag (state page)
  (case (page-kind page)
    (:local (let* ((id (page-id page)) (slash (position #\/ id)))
              (if slash (subseq id 0 slash) "SilverBullet")))
    (:artifact "Artifact")
    (t (let ((source (gethash (page-kind page) *note-sources*))
             (entry (find page (note-entries state) :key #'entry-page)))
         (cond (source (extension-label source))
               ((null entry) "Switchyard")
               ((entry-sending entry) "syncing")
               ((entry-conflict-p entry) "conflict")
               ((entry-retry-ms entry) "queued")
               ((entry-dirty-p entry) "edited")
               ((null (page-id page)) "draft")
               (t "Switchyard"))))))

;;; The sidebar starts with two built-in sections. "SilverBullet" holds the local
;;; pages under the folders of the notebook directory; "Switchyard Notes" holds
;;; the Switchyard notes and artifacts. A section or a folder is a branch row:
;;; a click folds or unfolds it. A page row shows its title, and on the right
;;; where it lives or how far its sync has come.
;;;
;;; The table's UI-ROWS stay what they were: one row per page that matches the
;;; filter. The tree is how those rows are arranged on screen. While a filter
;;; is typed the matches are listed flat, each tagged with its place.
(defparameter *note-sections* '((:silverbullet . "SilverBullet") (:switchyard . "Switchyard Notes")))
(defclass note-table (ui-table)
  ((app :initarg :app :reader note-host)
   ;; Keys of the folded branches: a section keyword or a folder path such as "Projects/nested/".
   (collapsed :initform nil :accessor collapsed-branches)
   (branches :initform (make-hash-table :test #'equal) :reader branch-rows)
   ;; The row of every page in UI-ROWS, shown or folded away.
   (page-rows :initform nil :accessor page-rows)))
(defun note-view-unsaved-p (view)
  "True when VIEW's current buffer is a dirty/unsynced Switchyard note entry."
  (let* ((state (notes-model (code-app view)))
         (entry (and state (find (code-buffer view) (open-entries state) :key #'entry-buffer))))
    (and entry (entry-dirty-p entry))))

(defclass note-row (generix.ui::data-row)
  ((marked :initform nil :accessor marked-row-p)))

(defun update-row-marker (row entry)
  (let* ((title (page-title (ui-object row)))
         (dirty (and entry (or (entry-dirty-p entry)
                               (and (entry-buffer entry) (ed:buffer-modified-p (entry-buffer entry)))))))
    (when (or (not (eql (marked-row-p row) dirty))
              (and dirty (string= title (ui-label-text row))))
      (setf (marked-row-p row) dirty
            (ui-label-text row) (if dirty (concatenate 'string "● " title) title)))))
(defclass note-branch-row (generix.ui::data-row)
  ((key :initarg :key :reader branch-key)
   (title :initarg :title :reader branch-title)
   (count :initform 0 :accessor branch-count)))
(defmethod ui-measure ((table note-table) w h) (values 120 (* 24 (length (ui-children table)))))
(defmethod ui-pointer-action ((row note-row) (button (eql 272))) (values :select "Open page"))
(defmethod ui-pointer-action ((row note-branch-row) (button (eql 272))) (values :select "Expand or collapse"))

(defun branch-collapsed-p (table key) (and (member key (collapsed-branches table) :test #'equal) t))
(defun branch-row (table key title depth count)
  (let ((row (or (gethash key (branch-rows table))
                 (setf (gethash key (branch-rows table))
                       (make-instance 'note-branch-row :owner table :object key :key key :title title)))))
    (setf (slot-value row 'title) title
          (branch-count row) count
          (slot-value row 'generix.ui::depth) depth
          (ui-label-text row) (format nil "~A ~A" (if (branch-collapsed-p table key) "▸" "▾") title)
          (slot-value row 'generix.ui::cells) (list (ui-label-text row)))
    row))

(defun page-folders (page)
  "The folders that hold a local page, outermost first: \"Projects/nested/Road\" is in (\"Projects\" \"nested\")."
  (butlast (uiop:split-string (page-id page) :separator "/")))
(defun page-branch-keys (page)
  "The branches that must be unfolded for PAGE's row to show."
  (if (eq :local (page-kind page))
      (cons :silverbullet
            (loop for folder in (page-folders page)
                  for key = (format nil "~A/" folder) then (format nil "~A~A/" key folder)
                  collect key))
      (list (if (gethash (page-kind page) *note-sources*) (page-kind page) :switchyard))))

(defun arrange-note-rows (table)
  "Rebuild the rows on screen from the table's page rows: the two sections and
the folder tree, or the flat list of matches while a filter is typed."
  (let* ((app (note-host table)) (field (widget app :note-filter))
         (pages (page-rows table))
         (flat (or (null (notes-model app)) (and field (plusp (length (ui-value field))))))
         (nodes nil))
    (labels ((place (row depth) (setf (slot-value row 'generix.ui::depth) depth) (push row nodes))
             (folder (prefix depth rows)
               ;; ROWS are the pages below PREFIX. Folders first, then this folder's own pages.
               (let ((names nil))
                 (dolist (row rows)
                   (let ((name (nth (1- depth) (page-folders (ui-object row)))))
                     (when name (pushnew name names :test #'equal))))
                 (dolist (name (sort names #'string-lessp))
                   (let* ((key (format nil "~A~A/" prefix name))
                          (inside (remove-if-not
                                   (lambda (row) (equal name (nth (1- depth) (page-folders (ui-object row)))))
                                   rows)))
                     (push (branch-row table key name depth (length inside)) nodes)
                     (unless (branch-collapsed-p table key) (folder key (1+ depth) inside))))
                 (dolist (row rows)
                   (unless (nth (1- depth) (page-folders (ui-object row))) (place row depth)))))
             (section (key rows fill &optional (title (cdr (assoc key *note-sections*))))
               (push (branch-row table key title 0 (length rows)) nodes)
               (unless (branch-collapsed-p table key) (funcall fill rows))))
      (if flat
          (dolist (row pages) (place row 0))
          (flet ((in-section (row) (page-kind (ui-object row)))
                 (flat-rows (rows) (dolist (row rows) (place row 1))))
            (section :silverbullet (remove-if-not (lambda (row) (eq :local (in-section row))) pages)
                     (lambda (rows) (folder "" 1 rows)))
            (section :switchyard (remove-if-not (lambda (row) (member (in-section row) '(:switchyard :artifact))) pages)
                     #'flat-rows)
            (dolist (source (list-note-sources))
              (section (extension-id source)
                       (remove-if-not (lambda (row) (eq (extension-id source) (in-section row))) pages)
                       #'flat-rows (extension-label source))))))
    (ui-rebuild-children table (nreverse nodes))
    (ui-invalidate table :layout t)))

(defmethod (setf ui-rows) :after (rows (table note-table))
  ;; The toolkit has just made one row per page. Keep them all, then show the tree.
  (dolist (row (ui-children table))
    (unless (typep row 'note-row) (change-class row 'note-row))
    (let ((state (notes-model (note-host table))))
      (update-row-marker row (and state (find (ui-object row) (open-entries state) :key #'entry-page)))))
  (setf (page-rows table) (copy-list (ui-children table)))
  (arrange-note-rows table))

(defun toggle-note-branch (table key)
  "Fold or unfold a section or folder of the sidebar."
  (setf (collapsed-branches table)
        (if (branch-collapsed-p table key)
            (remove key (collapsed-branches table) :test #'equal)
            (cons key (collapsed-branches table))))
  (arrange-note-rows table))
(defmethod generix.ui::activate ((row note-branch-row))
  ;; A branch is not a page: it folds, and the selection stays where it was.
  (toggle-note-branch (generix.ui::row-owner row) (branch-key row)))
(defun reveal-note-row (app page)
  "Unfold whatever hides PAGE's row."
  (let* ((table (widget app :note-pages)) (keys (page-branch-keys page)))
    (when (intersection keys (collapsed-branches table) :test #'equal)
      (setf (collapsed-branches table) (set-difference (collapsed-branches table) keys :test #'equal))
      (arrange-note-rows table))))

(defun paint-row-tag (canvas theme row root text selected)
  (let* ((x (ui-draw-x row root)) (y (ui-draw-y row root)) (w (ui-w row))
         (width (measure-text text :font :mono-small))
         (ramp (if selected (theme-active-ramp theme) (theme-chrome-ramp theme))))
    (when (> w (+ width 40 (* 14 (generix.ui::row-depth row))))
      (canvas-fill-rect canvas (- (+ x w) width 12) (+ y 2) (+ width 10) (max 0 (- (ui-h row) 4))
                        (bevel-ramp-base ramp))
      (canvas-draw-text canvas text (- (+ x w) width 7) (+ y 6) (bevel-ramp-fg ramp) :font :mono-small))))

(defmethod ui-render ((row note-row) canvas theme root)
  (let* ((table (generix.ui::row-owner row)) (state (notes-model (note-host table)))
         (page (ui-object row)) (depth (generix.ui::row-depth row)) (indent (* 14 depth))
         (selected (eql (ui-value table) page))
         (x (ui-draw-x row root)) (y (ui-draw-y row root)) (w (ui-w row)))
    (canvas-fill-rect canvas x y (min w indent) (ui-h row) (bevel-ramp-base (theme-chrome-ramp theme)))
    (generix.ui::paint-control canvas theme (+ x indent) y (max 0 (- w indent)) (ui-h row)
                               (ui-label-text row) selected)
    (when (marked-row-p row)
      (canvas-draw-text canvas "●" (+ x indent 6) (+ y (max 1 (floor (- (ui-h row) 15) 2)))
                        (theme-semantic-fg theme :warn :surface (if selected :active :chrome)) :font :ui))
    ;; In the tree a local page already sits under its folder; its tag would repeat it.
    (when (and state (not (and (plusp depth) (eq :local (page-kind page)))))
      (paint-row-tag canvas theme row root (note-tag state page) selected))))

(defmethod ui-render ((row note-branch-row) canvas theme root)
  (let* ((depth (generix.ui::row-depth row)) (indent (* 14 depth)) (ramp (theme-chrome-ramp theme))
         (x (ui-draw-x row root)) (y (ui-draw-y row root)) (w (ui-w row)) (h (ui-h row))
         (hover (eq row (ui-hovered-node root))))
    (canvas-fill-rect canvas x y w h (bevel-ramp-base ramp))
    (when (or hover (zerop depth))
      ;; A section header is a raised bar; a folder lights up under the pointer.
      (canvas-fill-bevel-rect canvas (+ x indent) y (max 0 (- w indent)) h (bevel-ramp-base ramp)
                              (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)))
    (canvas-draw-text canvas (ui-label-text row) (+ x indent 6) (+ y (max 1 (floor (- h 15) 2)))
                      (bevel-ramp-fg ramp) :font (if (zerop depth) :ui-bold :ui))
    (paint-row-tag canvas theme row root (princ-to-string (branch-count row)) nil)))

(defun update-note-rows (app)
  (let* ((state (notes-model app)) (filter (ui-value (widget app :note-filter)))
         (unlisted (loop for entry in (note-entries state)
                         unless (member (entry-page entry) (remote-pages state)) collect (entry-page entry))))
    (setf (ui-rows (widget app :note-pages))
          (loop for page in (append (local-pages state) unlisted (remote-pages state) (external-note-pages app))
                when (or (fuzzy-note-p filter (page-title page)) (fuzzy-note-p filter (or (page-id page) "")))
                  collect (list page (page-title page))))))
(defclass note-filter (ui-text-input) ((app :initarg :app :reader note-host)))
(defmethod (setf ui-value) :after (value (field note-filter))
  (when (notes-model (note-host field)) (update-note-rows (note-host field))))

;;; Sync state. An edit is any change of the buffer's revision, seen on the
;;; next frame. A dirty note is sent *NOTES-IDLE-SYNC-MS* after its last edit,
;;; or *NOTES-MAX-SYNC-MS* after its first unsent edit, whichever comes first.
;;; After a failure only the retry timer applies, doubling up to the maximum.
(defun entry-due-ms (entry)
  (cond ((entry-conflict-p entry) nil)
        ((entry-retry-ms entry))
        (t (min (+ (entry-last-edit-ms entry) *notes-idle-sync-ms*)
                (+ (entry-first-dirty-ms entry) *notes-max-sync-ms*)))))

(defun note-status-kind (state now)
  (let ((sending nil) (conflict nil) (queued 0) (due nil))
    (dolist (entry (open-entries state))
      (cond ((entry-sending entry) (setf sending t))
            ((entry-conflict-p entry) (setf conflict t))
            ((entry-retry-ms entry) (incf queued))
            ((entry-first-dirty-ms entry)
             (let ((at (entry-due-ms entry))) (when (or (null due) (< at due)) (setf due at))))))
    (cond (sending (values :syncing 0))
          (conflict (values :conflict 0))
          ((plusp queued) (values :queued queued))
          (due (values :edited (max 0 (ceiling (- due (or now (funcall *notes-clock-fn*))) 1000))))
          ((or (notes-listing-p state) (notes-reload-job state)) (values :reading 0))
          ((notes-offline-p state) (values :offline 0))
          (t (values :synced 0)))))

(defun sync-badge-face (kind)
  (case kind
    ((:queued :edited) (values "● UNSYNCED" :warn))
    (:syncing (values "● SYNCING…" :accent))
    (:conflict (values "! CONFLICT" :err))
    (:synced (values "✓ SYNCED" :ok))
    (:reading (values nil :accent))
    (:offline (values nil :warn))))

(defun current-note-entry (app)
  (let ((view (widget app :note-view)) (state (notes-model app)))
    (when (and state view (slot-boundp view 'buffer))
      (find (code-buffer view) (open-entries state) :key #'entry-buffer))))

(defun displayed-conflict-p (app entry)
  (and entry (entry-conflict-p entry) (not (entry-sending entry))
       (eq entry (current-note-entry app))
       (or (eq :notes (workbench-mode app)) (eq :notes (workbench-split-mode app)))))

(defun close-reload-prompt (app)
  (let ((banner (widget app :confirm-note-reload)))
    (when (and banner (ui-visible-p banner)) (banner-close banner))))

(defun update-note-resolution (app)
  (let* ((entry (current-note-entry app))
         (bar (widget app :note-conflict))
         (visible (and bar entry (entry-conflict-p entry) (not (entry-sending entry))
                       (not (ui-visible-p (widget app :confirm-note-reload))))))
    (when visible
      (let ((draft (null (page-id (entry-page entry))))
            (reviewed (entry-reviewed-revision entry))
            (busy (entry-fetching-p entry)))
        (setf (ui-label-text (widget app :note-conflict-message))
              (cond (busy "Reading server copy…")
                    (draft "Retrying may create a duplicate.")
                    (reviewed "Keep Mine replaces the server copy.")
                    (t "Server changed. Edits kept locally."))
              (ui-label-text (widget app :resolve-note))
              (cond (draft "RETRY CREATE") (reviewed "KEEP MINE") (t "REVIEW REMOTE"))
              (ui-visible-p (widget app :resolve-note)) (not busy)
              (ui-visible-p (widget app :reload-note)) (not (or busy draft)))))
    (when (and bar (not (eq visible (ui-visible-p bar))))
      (setf (ui-visible-p bar) visible))))

(defun update-note-status (app &optional now)
  "Rewrite the header's sync label only when what it says has changed."
  (let ((state (notes-model app)))
    (multiple-value-bind (kind detail) (note-status-kind state now)
      (unless (and (eq kind (shown-kind state)) (= detail (shown-detail state)))
        (let ((badge (widget app :note-status)))
          (setf (values (ui-badge-caption badge) (ui-badge-color-role badge)) (sync-badge-face kind))
          ;; Drive the :notes rail LED from sync state.
          (case kind
            ((:queued :edited) (set-mode-led app :notes #xF5B942FF))
            (:conflict (set-mode-led app :notes #xF25567FF))
            (:synced (set-mode-led app :notes nil))
            (otherwise nil)))
        (setf (shown-kind state) kind (shown-detail state) detail
              (ui-label-text (widget app :note-status))
              (ecase kind
                (:syncing "Syncing…")
                (:conflict "Conflict — review the marked note")
                (:queued (if (= detail 1) "Offline — queued" (format nil "Offline — ~D queued" detail)))
                (:edited (format nil "Edited — auto-sync in ~Ds" detail))
                (:reading "Reading Switchyard…")
                (:offline "Offline — local pages only")
                (:synced "Synced")))
        (update-note-resolution app)
        (ui-invalidate (widget app :note-pages))))))

(defun note-heading (text fallback)
  (with-input-from-string (in text)
    (loop repeat 100 for line = (read-line in nil nil) while line
          when (uiop:string-prefix-p "# " line) return (string-trim " " (subseq line 2))
          finally (return fallback))))

(defun sync-note-directory (path)
  ;; Persist the rename/unlink as well as the bytes of the file itself.
  (let ((fd (sb-posix:open (uiop:pathname-directory-pathname path) sb-posix:o-rdonly)))
    (unwind-protect (sb-posix:fsync fd) (sb-posix:close fd))))

(defun same-note-owners-p (a b)
  (and (= (sb-posix:stat-uid a) (sb-posix:stat-uid b))
       (= (sb-posix:stat-gid a) (sb-posix:stat-gid b))))

(defun write-note-atomically (path content &key replacing create-only before-rename (sync-dir t))
  (ensure-directories-exist path)
  (multiple-value-bind (fd tmp) (sb-posix:mkstemp (concatenate 'string (sb-ext:native-namestring path) ".XXXXXX"))
    (unwind-protect
         (with-open-stream (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8 :auto-close t))
           (write-string content out)
           (finish-output out)
           ;; A temporary file can have a different group, even in the same
           ;; directory. Never apply the original permissions to that group.
           ;; If we can't retain ownership, leave the old file in place.
           (when replacing
             (unless (same-note-owners-p replacing (sb-posix:fstat fd))
               (sb-posix:fchown fd (sb-posix:stat-uid replacing) (sb-posix:stat-gid replacing)))
             (sb-posix:fchmod fd (logand #o777 (sb-posix:stat-mode replacing))))
           (sb-posix:fsync fd)
           (when before-rename (funcall before-rename))
           ;; A check for absence followed by rename can still replace a
           ;; synchronizer's new file. Link publishes only into a free name.
           (if create-only
               (progn (sb-posix:link tmp path) (sb-posix:unlink tmp))
               (sb-posix:rename tmp path))
           (setf tmp nil)
           (when sync-dir (sync-note-directory path)))
      (when tmp (ignore-errors (sb-posix:unlink tmp)))))
  path)

(defun journal-entry (app entry)
  ;; The four single-line fields are followed by the exact Markdown, including
  ;; any final newlines. Neither the filename nor the reader trusts remote IDs.
  (handler-case
      (let* ((page (entry-page entry)) (text (ed:buffer-text (entry-buffer entry)))
             (id (page-id page)) (revision (entry-revision entry))
             (title (if id (page-title page) (note-heading text (page-title page))))
             (state (cond ((entry-conflict-p entry) "conflict")
                          ((and (null id) (entry-sending entry)) "creating")
                          (t "pending")))
             (existing-journal-p (not (null (entry-journal entry))))
             (path (or (entry-journal entry)
                       (merge-pathnames (format nil "~36R-~36R.note" (sb-posix:getpid) (random (ash 1 96)))
                                        (uiop:ensure-directory-pathname *notes-outbox-dir*)))))
        (dolist (field (list id revision title))
          (when (and field (find #\Newline field)) (error "Invalid multiline note metadata")))
        (setf (entry-journal entry) path)
        ;; Sync parent dir on first creation; subsequent atomic overwrites of the same
        ;; journal file still fsync(fd) + rename without repeating parent-dir fsync.
        (write-note-atomically path (format nil "~A~%~A~%~A~%~A~%~A"
                                            state (or id "") (or revision "") title text)
                               :sync-dir (not existing-journal-p)))
    (error (e) (note-problem app (format nil "Cannot journal note locally. ~A" e)) nil)))

(defun retire-journal (app entry)
  (handler-case
      (let ((path (entry-journal entry)))
        (when (and path (probe-file path))
          (delete-file path)
          (sync-note-directory path))
        (setf (entry-journal entry) nil)
        t)
    (error (e) (note-problem app (format nil "Cannot remove note journal. ~A" e)) nil)))

(defun note-edited (app entry)
  (let ((now (funcall *notes-clock-fn*)))
    (setf (entry-seen entry) (ed:buffer-revision (entry-buffer entry))
          (entry-last-edit-ms entry) now)
    (cond ((entry-sending entry)
           (unless (entry-pending-first-ms entry) (setf (entry-pending-first-ms entry) now)))
          ((null (entry-first-dirty-ms entry)) (setf (entry-first-dirty-ms entry) now)))
    (journal-entry app entry)
    (let ((row (find (entry-page entry) (page-rows (widget app :note-pages)) :key #'ui-object)))
      (when row (update-row-marker row entry)))
    (refresh-note-buffer-label app (entry-buffer entry))
    (when (eq (entry-buffer entry) (code-buffer (widget app :note-view)))
      (ui-invalidate (widget app :note-view)))
    (update-note-status app now)))

(defmethod record-note-edit ((app workbench-app) buffer)
  (let ((entry (find buffer (open-entries (notes-model app)) :key #'entry-buffer)))
    (when (and entry (/= (entry-seen entry) (ed:buffer-revision buffer)))
      (note-edited app entry))))

(defun publish-entry (app entry &key (revision (entry-revision entry)))
  (let* ((buffer (entry-buffer entry)) (text (ed:buffer-text buffer)))
    (when (and (page-id (entry-page entry)) (not (and (stringp revision) (plusp (length revision)))))
      (error "Cannot replace a Switchyard note without an expected revision."))
    (setf (entry-sending entry) (ed:buffer-revision buffer) (entry-sent-text entry) text
          (entry-pending-first-ms entry) nil (entry-retry-ms entry) nil)
    (unless (page-id (entry-page entry)) (journal-entry app entry))
    (enqueue-note-job app :publish
                      (list :id (page-id (entry-page entry))
                            :revision revision
                            :title (note-heading text (page-title (entry-page entry))) :content text)
                      :entry entry :urgent t)))

(defun sync-entry-now (app entry)
  "Send ordinary edits only. Conflicts need a decision on that particular note."
  (unless (= (ed:buffer-revision (entry-buffer entry)) (entry-seen entry)) (note-edited app entry))
  (when (and (entry-first-dirty-ms entry) (not (entry-sending entry)) (not (entry-conflict-p entry)))
    (publish-entry app entry)
    t))

(defun refresh-notes (app)
  (let ((state (notes-model app)))
    (unless (or (notes-listing-p state) (notes-reload-job state))
      (setf (notes-listing-p state) t)
      (enqueue-note-job app :list nil))
    (update-note-status app)))

(defmethod reload-notes ((app workbench-app))
  "Refresh Switchyard without publishing. Capture the displayed note at click time."
  (unless (notes-model app) (return-from reload-notes (open-notes app)))
  (let ((state (notes-model app)))
    (unless (notes-reload-job state)
      (setf (notes-reload-job state)
            (enqueue-note-job app :list nil :entry (current-note-entry app)))
      (status app "Reloading from Switchyard…")
      (update-note-status app))))

(defmethod sync-notes-now ((app workbench-app))
  (unless (notes-model app) (open-notes app))
  (let ((sent (count-if (lambda (entry) (sync-entry-now app entry)) (open-entries (notes-model app)))))
    (refresh-notes app)
    (status app (if (plusp sent) (format nil "Syncing ~D note~:P" sent) "Reading Switchyard"))))

(defun fetch-entry (app entry &key urgent)
  (let ((state (notes-model app)))
    (cond ((not (entry-fetching-p entry))
           (setf (entry-fetching-p entry) t)
           (enqueue-note-job app :read (list :id (page-id (entry-page entry))) :entry entry :urgent urgent))
          (urgent
           ;; Already queued behind other reads: bring it to the front.
           (sb-thread:with-mutex ((note-lock state))
             (let ((job (find entry (note-queue state) :key #'note-job-entry)))
               (when job (setf (note-queue state) (cons job (remove job (note-queue state)))))))))))

(defun resolve-current-note (app)
  "Review the displayed note in a detached Editor buffer before replacing it.
An interrupted create, which has no ID to compare, needs an explicit retry."
  (let ((entry (current-note-entry app)))
    (when (and (displayed-conflict-p app entry) (not (entry-fetching-p entry)))
      (cond ((or (entry-reviewed-revision entry) (not (page-id (entry-page entry))))
             (publish-entry app entry :revision (entry-reviewed-revision entry))
             (status app "Sending this note to Switchyard"))
            (t
             (setf (entry-reviewing-p entry) t)
             (fetch-entry app entry :urgent t)
             (status app "Reading the remote copy for review")))
      (update-note-resolution app))))

(defun confirm-note-reload (app)
  "Ask before discarding edits. A fresh read, never the disk cache, supplies the replacement."
  (let* ((entry (current-note-entry app))
         (banner (widget app :confirm-note-reload))
         (root (ui-app-root app)))
    (when (and (displayed-conflict-p app entry) (page-id (entry-page entry))
               (not (entry-fetching-p entry)))
      (banner-open banner "Discard local edits?" :confirm-label "Reload"
                   :on-cancel (lambda ()
                                (update-note-resolution app)
                                (ui-focus root (widget app :reload-note)))
                   :on-confirm
                   (lambda (text)
                     (declare (ignore text))
                     (when (and (displayed-conflict-p app entry) (not (entry-fetching-p entry)))
                       (setf (entry-reload-buffer-revision entry) (ed:buffer-revision (entry-buffer entry))
                             (entry-reviewed-revision entry) nil)
                       (fetch-entry app entry :urgent t)
                       (ui-focus root (widget app :note-view)))
                     (update-note-resolution app)))
      (update-note-resolution app)
      ;; Escape cancels, Shift+Tab moves from Cancel to Reload.
      (ui-focus root (car (last (ui-children banner)))))))

(defun show-note-review (app entry text revision)
  ;; A late reply must never change the user's newly selected page or mode.
  (when (displayed-conflict-p app entry)
    (select-buffer app (ed:make-editor-buffer
                        :name (format nil "Remote · ~A · ~A" (page-title (entry-page entry)) revision)
                        :text text :syntax :markdown))
    (setf (entry-reviewed-revision entry) revision)
    (status app "Server snapshot. Return to Notes to resolve the conflict.")))

(defmethod note-buffer-p ((app workbench-app) buffer)
  (gethash buffer (note-buffers (notes-model app))))
(defun existing-note-buffer (app page)
  (loop for buffer being the hash-keys of (note-buffers (notes-model app)) using (hash-value old)
        when (and (eq (page-kind page) (page-kind old)) (equal (page-id page) (page-id old))) return buffer))

(defmethod note-shown ((app workbench-app) buffer)
  (let* ((page (gethash buffer (note-buffers (notes-model app))))
         (local (eq :local (page-kind page)))
         (view (widget app :note-view)) (copy (widget app :publish-note)) (table (widget app :note-pages)))
    (unless (ui-visible-p view)
      (setf (ui-visible-p (widget app :note-hint)) nil
            (ui-visible-p (widget app :follow-link)) t
            (ui-visible-p view) t))
    (unless (eq local (ui-visible-p copy)) (setf (ui-visible-p copy) local))
    (close-reload-prompt app)
    (update-note-resolution app)
    (setf (ui-label-text (widget app :note-title))
          (format nil "~A   ·   ~A" (page-title page)
                  (if local (format nil "~A.md" (page-id page)) "Switchyard note"))
          (ui-value table) page)
    (reveal-note-row app page)
    (ui-invalidate table)))

(defun edit-note (app buffer page)
  (setf (gethash buffer (note-buffers (notes-model app))) page)
  (select-buffer app buffer)
  (ui-focus (ui-app-root app) (widget app :note-view)))

(defun open-entry (app entry)
  "Open a cached Switchyard note. No request is made."
  (let ((page (entry-page entry)))
    (unless (entry-buffer entry)
      (let ((buffer (ed:make-editor-buffer :name (page-title page) :text (or (entry-content entry) "")
                                           :syntax :markdown)))
        (setf (entry-buffer entry) buffer
              (entry-seen entry) (ed:buffer-revision buffer)
              (entry-synced entry) (ed:buffer-revision buffer))
        (push entry (open-entries (notes-model app)))))
    (edit-note app (entry-buffer entry) page)))

(defun visit-note (app page)
  (when page
    (let ((state (notes-model app)))
      (dolist (entry (note-entries state)) (setf (entry-wanted-p entry) nil))
      (let ((source (gethash (page-kind page) *note-sources*)))
        (when source
          (return-from visit-note
            (handler-case (funcall (note-source-open-fn source) app (page-id page))
              (error (c) (extension-problem source app c))))))
      (case (page-kind page)
        (:local
         (handler-case
             (edit-note app
                        (or (existing-note-buffer app page)
                            (let ((path (page-path page)))
                              (unless (note-path-under-root-p path) (error "Page moved outside this notebook"))
                              (read-document app (truename path))))
                        page)
           (error (e) (note-problem app (princ-to-string e)))))
        (:artifact (inspect-value app page))
        (t
         (let ((entry (find page (note-entries state) :key #'entry-page)))
           (when (and entry (null (entry-buffer entry)) (null (entry-content entry))
                      (page-id page) (page-revision page))
             (multiple-value-bind (cached-text cached-rev)
                 (read-cached-note (page-id page) (page-revision page))
               (when cached-text
                 (setf (entry-content entry) cached-text
                       (entry-revision entry) cached-rev))))
           (when entry (touch-note-entry state entry))
           (cond ((null entry))
                 ((or (entry-buffer entry) (entry-content entry)) (open-entry app entry))
                 ;; Not read yet: its reply opens it if Notes is still on screen.
                 (t (setf (entry-wanted-p entry) t)
                    (fetch-entry app entry :urgent t)
                    (status app (format nil "Opening ~A…" (page-title page)))))))))))

(defmethod new-note ((app workbench-app))
  (unless (notes-model app) (open-notes app))
  (let* ((state (notes-model app))
         (title (format nil "Untitled note ~D" (incf (draft-count state))))
         ;; Nothing is created on Switchyard until the draft is edited.
         (entry (make-instance 'note-entry :page (make-page :kind :switchyard :title title)
                                           :content (format nil "# ~A~%~%" title))))
    (push entry (note-entries state))
    (update-note-rows app)
    (open-entry app entry)
    (let ((buffer (entry-buffer entry)))
      (setf (ed:buffer-cursor-line buffer) (1- (length (ed:buffer-lines buffer)))
            (ed:buffer-cursor-col buffer) 0))
    (status app "New note. It is created on Switchyard after your first edit")))

(defun publish-note (app)
  "Copy the page on display to Switchyard as a new note."
  (let* ((state (notes-model app)) (buffer (and state (code-buffer (widget app :note-view))))
         (page (and state (gethash buffer (note-buffers state)))))
    (when page
      (enqueue-note-job app :publish (list :id nil :revision nil :title (page-title page)
                                           :content (ed:buffer-text buffer))
                        :urgent t)
      (status app (format nil "Copying ~A to Switchyard" (page-title page))))))

(defun check-note-revision (app entry revision)
  "A listing or late background read can expose a conflict before the next write."
  (when (and revision (entry-dirty-p entry) (not (entry-sending entry)))
    (unless (equal revision (entry-reviewed-revision entry))
      (setf (entry-reviewed-revision entry) nil))
    (unless (or (equal revision (entry-revision entry)) (entry-conflict-p entry))
      (setf (entry-conflict-p entry) t (entry-retry-ms entry) nil)
      (when (displayed-conflict-p app entry)
        (status app "Review or reload the server copy."))
      (journal-entry app entry))))

(defun reconcile-notes (app state pages &optional reload-entry)
  "Fold a fresh listing into the cache, keeping each note's page object and local edits."
  (let ((listed nil))
    (setf (remote-pages state)
          (loop for fresh in pages
                collect (if (eq :switchyard (page-kind fresh))
                            (let* ((entry (or (find (page-id fresh) (note-entries state) :test #'equal
                                                    :key (lambda (entry) (page-id (entry-page entry))))
                                              (car (push (make-instance 'note-entry :page fresh)
                                                         (note-entries state)))))
                                   (page (entry-page entry)))
                              (push entry listed)
                              (unless (eq page fresh)
                                (setf (page-revision page) (page-revision fresh)
                                      (page-description page) (page-description fresh))
                                (unless (entry-has-local-work-p entry) (setf (page-title page) (page-title fresh))))
                              page)
                            fresh)))
    ;; A note deleted on Switchyard leaves the cache unless a buffer holds it.
    (setf (note-entries state)
          (remove-if (lambda (entry) (and (page-id (entry-page entry)) (null (entry-buffer entry))
                                          (not (member entry listed))))
                     (note-entries state)))
    ;; Hydrate from the revision-keyed local disk cache without issuing SSH round-trips.
    ;; Fetch remotely only for notes already open in an unedited buffer whose revision changed;
    ;; unopened notes are fetched on demand when clicked.
    (dolist (entry (reverse listed))
      (let* ((page (entry-page entry))
             (latest (page-revision page)))
        (check-note-revision app entry latest)
        ;; Never install cached text (even briefly) in the explicit Reload target.
        (unless (or (eq entry reload-entry) (entry-has-local-work-p entry))
          (when (and latest (or (null (entry-content entry)) (not (equal latest (entry-revision entry)))))
            (multiple-value-bind (cached-text cached-rev) (read-cached-note (page-id page) latest)
              (cond (cached-text (accept-note-content app entry cached-text cached-rev))
                    ;; Don't serve a previous revision on the next click.
                    ((null (entry-buffer entry)) (setf (entry-content entry) nil)))))
          (when (and (entry-buffer entry)
                     (or (null (entry-content entry))
                         (and latest (not (equal latest (entry-revision entry))))))
            (fetch-entry app entry)))))
    (trim-note-content-cache state)))

(defun reload-listed-note (app state entry)
  (cond ((null entry) (status app "Switchyard list refreshed"))
        ((null (page-id (entry-page entry))) (status app "Kept local draft. List refreshed."))
        ((entry-has-local-work-p entry) (status app "Kept local edits. List refreshed."))
        ((not (member (entry-page entry) (remote-pages state)))
         (status app "Note missing on Switchyard. Kept local copy."))
        ((entry-fetching-p entry) (status app "Already reading this note."))
        (t (setf (notes-reload-job state) (fetch-entry app entry :urgent t)))))

(defun accept-note-content (app entry text revision &key reload-buffer-revision)
  (let ((buffer (entry-buffer entry))
        (state (notes-model app)))
    (cond (reload-buffer-revision
           ;; A late reply cannot discard newer edits or a different page.
           (unless (and (displayed-conflict-p app entry)
                        (= reload-buffer-revision (ed:buffer-revision buffer)))
             (status app "Note changed. Kept local edits.")
             (return-from accept-note-content nil))
           ;; Never report a clean reload if the draft would replay at startup.
           (unless (retire-journal app entry) (return-from accept-note-content nil)))
          ((entry-has-local-work-p entry)
           (check-note-revision app entry revision)
           (setf (entry-wanted-p entry) nil)
           (return-from accept-note-content nil)))
    (setf (entry-content entry) text (entry-revision entry) revision
          (page-revision (entry-page entry)) revision)
    (touch-note-entry state entry)
    (write-cached-note (page-id (entry-page entry)) revision text)
    (cond (buffer
           ;; Preserve the buffer identity and its undo history.
           (unless (equal text (ed:buffer-text buffer))
             (ed:buffer-replace-text buffer text))
           (setf (ed:buffer-modified-p buffer) nil
                 (entry-seen entry) (ed:buffer-revision buffer)
                 (entry-synced entry) (ed:buffer-revision buffer))
           (unless (equal (ed:buffer-name buffer) (page-title (entry-page entry)))
             (setf (ed:buffer-name buffer) (page-title (entry-page entry)))
             (refresh-note-buffer-label app buffer)
             (when (eq entry (current-note-entry app)) (note-shown app buffer)))
           (when reload-buffer-revision
             (setf (entry-conflict-p entry) nil (entry-reviewed-revision entry) nil
                   (entry-first-dirty-ms entry) nil (entry-last-edit-ms entry) nil
                   (entry-failures entry) 0 (entry-retry-ms entry) nil)
             (status app "Reloaded from Switchyard")
             (refresh-note-buffer-label app buffer)
             (update-note-rows app))
           (ui-invalidate (widget app :note-view) :layout t))
          ((and (entry-wanted-p entry) (eq :notes (workbench-mode app)))
           (open-entry app entry)))
    (setf (entry-wanted-p entry) nil)
    (trim-note-content-cache state entry)
    t))

(defun conflict-message-p (text)
  (some (lambda (word) (search word text :test #'char-equal)) '("modified elsewhere" "conflict" "revision" "stale")))

(defun finish-publish (app state entry outcome value)
  (setf (entry-reviewed-revision entry) nil)
  (let ((sent (shiftf (entry-sending entry) nil)) (text (shiftf (entry-sent-text entry) nil))
        (first-pending (shiftf (entry-pending-first-ms entry) nil))
        (buffer (entry-buffer entry)) (page (entry-page entry)) (now (funcall *notes-clock-fn*)))
    (cond ((eq outcome :ok)
           (setf (page-id page) (page-id value)
                 (page-revision page) (page-revision value)
                 (entry-revision entry) (page-revision value)
                 (entry-synced entry) sent (entry-content entry) text
                 (entry-failures entry) 0 (entry-retry-ms entry) nil (entry-conflict-p entry) nil
                 (notes-offline-p state) nil
                 (page-title page) (page-title value) (ed:buffer-name buffer) (page-title value))
           (write-cached-note (page-id page) (page-revision page) text)
           (if (= sent (ed:buffer-revision buffer))
               (setf (entry-first-dirty-ms entry) nil (entry-last-edit-ms entry) nil
                     (ed:buffer-modified-p buffer) nil)
               ;; Typing went on during the request. Those edits start a new wait.
               (setf (entry-first-dirty-ms entry) (or first-pending now)
                     (entry-last-edit-ms entry) (or (entry-last-edit-ms entry) now)))
           (if (entry-dirty-p entry) (journal-entry app entry) (retire-journal app entry))
           (register-buffer app buffer)
           (update-note-rows app)
           (when (eq buffer (code-buffer (widget app :note-view))) (note-shown app buffer)))
          (t
           (let ((conflict (or (eq outcome :conflict) (entry-conflict-p entry)
                               (and (conflict-message-p value) t))))
             (incf (entry-failures entry))
             (setf (entry-conflict-p entry) conflict
                   (entry-retry-ms entry)
                   (unless conflict
                     (+ now (min *notes-max-sync-ms*
                                 (* *notes-idle-sync-ms* (ash 1 (min 10 (1- (entry-failures entry))))))))
                   (notes-offline-p state) (not conflict))
             (journal-entry app entry)
             (note-problem app value))))))

(defun finish-note-job (app state job reply)
  (destructuring-bind (outcome value &optional revision) reply
    (let ((entry (note-job-entry job)) (ok (eq outcome :ok))
          (reload (eq job (notes-reload-job state))))
      (when reload (setf (notes-reload-job state) nil))
      (ecase (note-job-operation job)
        (:list
         (setf (notes-listing-p state) nil)
         ;; A Reload queued behind an older listing supersedes its results.
         (unless (notes-reload-job state)
           (setf (notes-offline-p state) (not ok))
           (if ok
               (progn (reconcile-notes app state value entry)
                      (update-note-rows app)
                      (when reload (reload-listed-note app state entry)))
               (note-problem app value))))
        (:read
         (setf (entry-fetching-p entry) nil)
         (cond (ok (setf (notes-offline-p state) nil)
                   (cond (reload
                          (status app (if (accept-note-content app entry value revision)
                                          "Reloaded from Switchyard" "Note changed. Kept local edits.")))
                         ((shiftf (entry-reviewing-p entry) nil)
                          (show-note-review app entry value revision))
                         (t (accept-note-content app entry value revision
                                                 :reload-buffer-revision
                                                 (shiftf (entry-reload-buffer-revision entry) nil)))))
               (t
                (setf (entry-reviewing-p entry) nil (entry-reload-buffer-revision entry) nil)
                ;; Do not spend a timeout on every other note that was queued to be read ahead.
                (sb-thread:with-mutex ((note-lock state))
                  (setf (note-queue state)
                        (remove-if (lambda (queued)
                                     (when (and (eq :read (note-job-operation queued))
                                                (not (note-job-urgent-p queued)))
                                       (setf (entry-fetching-p (note-job-entry queued)) nil)
                                       t))
                                   (note-queue state))))
                (setf (entry-wanted-p entry) nil (notes-offline-p state) t)
                (note-problem app value))))
        (:publish
         (cond (entry (finish-publish app state entry outcome value))
               (ok
                ;; A copy of a local page. Cache what was sent; nothing is open yet.
                (push (make-instance 'note-entry :page value :revision (page-revision value)
                                                 :content (getf (note-job-args job) :content))
                      (note-entries state))
                (update-note-rows app)
                (status app (format nil "Copied ~A to Switchyard" (page-title value))))
               (t (note-problem app value))))))))

(defmethod sync-notes ((app workbench-app))
  "Runs every frame. A notebook with no reply waiting and no unsent edit allocates nothing."
  (let ((state (notes-model app)) (dirty nil))
    (when (note-inbox state)
      (dolist (item (sb-thread:with-mutex ((note-lock state)) (shiftf (note-inbox state) nil)))
        (destructuring-bind (job kind data) item
          (if (eq kind :reply)
              (finish-note-job app state job data)
              (if (eq :ok (car data))
                  (progn (setf (local-pages state) (cdr data)) (update-note-rows app))
                  (note-problem app (cdr data))))))
      (update-note-resolution app)
      (update-note-status app))
    (dolist (entry (open-entries state))
      (unless (= (ed:buffer-revision (entry-buffer entry)) (entry-seen entry)) (note-edited app entry))
      (when (entry-first-dirty-ms entry) (setf dirty t)))
    (when dirty
      (let ((now (funcall *notes-clock-fn*)))
        (dolist (entry (open-entries state))
          (when (and (entry-first-dirty-ms entry) (not (entry-sending entry)))
            (let ((due (entry-due-ms entry)))
              (when (and due (>= now due)) (publish-entry app entry)))))
        (update-note-status app now)))))

(defun reset-notes-page (app)
  (when (widget app :note-pages)
    (setf (ui-rows (widget app :note-pages)) nil
          (ui-value (widget app :note-pages)) nil)
    ;; A closed notebook shows no sections either.
    (ui-rebuild-children (widget app :note-pages) nil)
    (setf (values (ui-badge-caption (widget app :note-status))
                  (ui-badge-color-role (widget app :note-status)))
          (sync-badge-face :synced))
    (setf (ui-label-text (widget app :note-title)) "Notebook"
          (ui-label-text (widget app :note-status)) "Synced")
    (close-reload-prompt app)
    (dolist (id '(:note-view :follow-link :publish-note :note-conflict))
      (let ((node (widget app id)))
        (when (and node (ui-visible-p node)) (setf (ui-visible-p node) nil))))
    (unless (ui-visible-p (widget app :note-hint)) (setf (ui-visible-p (widget app :note-hint)) t))))

(defun drain-closing-publishes (app state)
  ;; No more read-ahead or list reconciliation while shutting down.
  (dolist (item (sb-thread:with-mutex ((note-lock state)) (shiftf (note-inbox state) nil)))
    (destructuring-bind (job kind reply) item
      (when (and (eq kind :reply) (eq :publish (note-job-operation job)))
        (finish-note-job app state job reply)))))

(defmethod close-notes ((app workbench-app))
  (let ((state (notes-model app)))
    (when state
      (sb-thread:with-mutex ((note-lock state))
        (setf (note-queue state)
              (remove-if-not (lambda (job) (eq :publish (note-job-operation job))) (note-queue state))))
      (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
        ;; A second pass may send edits made during an earlier publish, but
        ;; only after its acknowledgement supplied the new ID and revision.
        (dotimes (pass 2)
          (dolist (entry (open-entries state))
            (when (entry-dirty-p entry)
              (record-note-edit app (entry-buffer entry))
              (when (zerop pass) (journal-entry app entry))
              (unless (or (entry-sending entry) (entry-conflict-p entry)
                          (and (plusp pass) (entry-retry-ms entry)))
                (publish-entry app entry))))
          (let ((worker (sb-thread:with-mutex ((note-lock state)) (note-worker state)))
                (left (- deadline (get-internal-real-time))))
            (when (and worker (plusp left))
              (sb-thread:join-thread worker :timeout (/ left internal-time-units-per-second) :default nil)))
          (drain-closing-publishes app state)
          (when (>= (get-internal-real-time) deadline) (return))))
      (reset-notes-page app)
      (setf (notes-model app) nil))))

(defun atomic-note-save (path content base &key force)
  (unless (note-path-under-root-p path) (error "Page moved outside this notebook"))
  (let ((previous (sb-posix:stat path)))
    (write-note-atomically
     path content :replacing previous
     :before-rename
     (lambda ()
       (unless (note-path-under-root-p path) (error "Page moved outside this notebook"))
       (let ((now (sb-posix:stat path)))
         (unless (and (same-note-owners-p previous now)
                      (= (sb-posix:stat-mode previous) (sb-posix:stat-mode now)))
           (error "Page ownership or permissions changed during save. Review the file."))
         (unless (or force (equal base (file-version now (uiop:read-file-string path :external-format :utf-8))))
           (error "Page changed on disk. Review it first. Ctrl+Shift+S forces replacement.")))))))

(defmethod save-document :around ((app workbench-app) (buffer ed:editor-buffer) &key force)
  (let* ((state (notes-model app)) (page (and state (gethash buffer (note-buffers state)))))
    (cond ((null page) (call-next-method))
          ((eq :local (page-kind page))
           (let ((path (page-path page)) (text (ed:buffer-text buffer)))
             (atomic-note-save path text (gethash buffer (file-versions app)) :force force)
             (setf (gethash buffer (file-versions app)) (file-version (sb-posix:stat path) text)
                   (ed:buffer-modified-p buffer) nil)
             (refresh-note-buffer-label app buffer)
             (ui-invalidate (widget app :note-view))
             path))
          (t
           ;; Ctrl+S on a Switchyard note sends it now instead of waiting for the timer.
           (let ((entry (find buffer (open-entries state) :key #'entry-buffer)))
             (status app (cond ((and entry (sync-entry-now app entry)) "Syncing to Switchyard")
                               ((and entry (entry-sending entry)) "Sync in progress")
                               ((and entry (entry-conflict-p entry)) "Conflict. Review this note before replacing it.")
                               (t "Already synced")))
             (update-note-status app)
             nil)))))

(defun wiki-link-at-point (buffer)
  (let* ((line (aref (ed:buffer-lines buffer) (ed:buffer-cursor-line buffer)))
         (col (ed:buffer-cursor-col buffer)))
    (loop for start = (search "[[" line) then (search "[[" line :start2 (+ end 2))
          while start for end = (search "]]" line :start2 (+ start 2)) while end
          when (<= start col (+ end 2)) return
            (subseq line (+ start 2) (or (position-if (lambda (c) (find c "|#")) line :start (+ start 2) :end end) end)))))
(defmethod follow-note-link ((app workbench-app))
  (let* ((state (notes-model app))
         (id (and state (wiki-link-at-point (code-buffer (widget app :note-view)))))
         (page (and id (find id (local-pages state) :test #'equal :key #'page-id))))
    (if page (visit-note app page) (status app "Place the cursor on a known [[page link]]"))))

;;; Left-collapsible split for Notes: hiding the note-selection sidebar gives
;;; the full workspace width to the Markdown editor (with an 8 px left sash to reopen).
(defmethod notes-sidebar-open-p ((app workbench-app))
  (let ((split (widget app :notes)))
    (if (typep split 'ui-split-pane)
        (not (split-collapsed-p split))
        t)))

(defmethod (setf notes-sidebar-open-p) (open (app workbench-app))
  (let ((split (widget app :notes)) (root (ui-app-root app)))
    (when (typep split 'ui-split-pane)
      (unless (eq (not open) (split-collapsed-p split))
        (setf (split-collapsed-p split) (not open))
        (ui-repair-root root)
        (unless (ui-focused-node root) (focus-workspace app))
        (let ((nv (widget app :note-view)))
          (when nv (ui-invalidate nv :layout t)))
        (ui-invalidate root :layout t)))
    (not (null open))))

(defmethod toggle-notes-sidebar ((app workbench-app))
  (prog1 (setf (notes-sidebar-open-p app) (not (notes-sidebar-open-p app)))
    (generix.jewel:jewel-sound :click)))

(defvar *note-footer-cache* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> cons (buffer . revision) so idle steps allocate 0 B.")

(defmethod refresh-notes-footer ((app workbench-app))
  (let ((nv (widget app :note-view))
        (footer (widget app :note-footer)))
    (when (and nv footer (ui-visible-p nv) (slot-boundp nv 'buffer))
      (let* ((buf (code-buffer nv))
             (rev (ed:buffer-revision buf))
             (cell (gethash app *note-footer-cache*)))
        (unless (and cell (eq (car cell) buf) (eql (cdr cell) rev))
          (if cell
              (setf (car cell) buf (cdr cell) rev)
              (setf (gethash app *note-footer-cache*) (cons buf rev)))
          (setf (ui-label-text footer)
                (format nil "~D words · ~D lines    |    Ctrl+Enter Toggle [ ] · Ctrl+Click [[link]] · Alt+P Pages · F11 Zen"
                        (ed:buffer-word-count buf)
                        (length (ed:buffer-lines buf)))))))))

;;; Both conflict strips have one message followed by up to two actions.
;;; Keep the buttons together below the message when the editor is narrow.
(defclass note-action-strip (ui-hstack) () (:default-initargs :padding 0 :gap 4))
(defclass note-reload-banner (note-action-strip ui-confirm-banner) ())

(defun arrange-note-actions (strip w h &optional layout-p)
  (let* ((message (first (ui-children strip)))
         (buttons (rest (ui-children strip)))
         (actions-width (loop for b in buttons when (ui-visible-p b) sum (+ 4 (ui-measure b w h))))
         (message-width (if (<= (+ (ui-measure message w h) actions-width) w)
                            (- w actions-width) w))
         (height (ui-control-height))
         (x 0) (y 0))
    (dolist (item (ui-children strip))
      (when (ui-visible-p item)
        (let ((width (if (eq item message) message-width (min w (ui-measure item w h)))))
          (when (> (+ x width) w)
            (setf x 0)
            (incf y (+ height 4)))
          (when layout-p
            (ui-layout item (+ (ui-x strip) x) (+ (ui-y strip) y) width height))
          (incf x (+ width 4)))))
    (values 0 (+ y height))))

(defmethod ui-measure ((strip note-action-strip) w h)
  (arrange-note-actions strip w h))
(defmethod ui-layout ((strip note-action-strip) x y w h)
  (declare (ignore x y))
  (arrange-note-actions strip w h t))

(defmethod notes-page ((app workbench-app))
  (let* ((table (control app 'note-table :note-pages :app app
                         :action (lambda (n) (visit-note app (ui-value n)))))
         (view (control app 'ui-code-view :note-view :app app :visible-p nil
                        :unsaved-fn #'note-view-unsaved-p
                        :buffer (ed:make-editor-buffer :name "Notes" :syntax :markdown)))
         (pages (make-instance 'ui-vstack :padding 0 :min-w 160 :children
                  (list (strip (label "Find")
                               (control app 'note-filter :note-filter :app app :weight 1 :value ""))
                        (scroller table))))
         (editor (make-instance 'ui-vstack :padding 0 :min-w 200 :children
                   (list (strip (control app 'ui-label :note-title :weight 1 :text "Notebook")
                                (control app 'ui-button :note-pin :label "PIN"
                                         :hint "Pin or unpin this note in the left rail"
                                         :on-click (lambda () (pin-current-context app)))
                                (control app 'ui-button :note-zoom-out :label "-" :min-w 24
                                         :hint "Ctrl+- · decrease notes font size"
                                         :on-click (lambda () (apply-code-zoom view :out)))
                                (control app 'ui-button :note-zoom-reset :min-w 44
                                         :label (format nil "~Dpx" (ed:editor-effective-font-size view))
                                         :hint "Ctrl+0 · reset notes font size"
                                         :on-click (lambda () (apply-code-zoom view :reset)))
                                (control app 'ui-button :note-zoom-in :label "+" :min-w 24
                                         :hint "Ctrl+= · increase notes font size"
                                         :on-click (lambda () (apply-code-zoom view :in)))
                                (control app 'ui-button :follow-link :label "FOLLOW LINK" :visible-p nil
                                         :hint "Alt+. · open the [[page]] under the cursor"
                                         :on-click (lambda () (follow-note-link app)))
                                (control app 'ui-button :publish-note :label "COPY TO SWITCHYARD" :visible-p nil
                                         :hint "Publish this local page as a new Switchyard note"
                                         :on-click (lambda () (publish-note app))))
                         (control app 'note-action-strip :note-conflict :visible-p nil
                                  :children
                                  (list (control app 'ui-badge :note-conflict-message
                                                 :surface :pill :color-role :err :font :ui-small)
                                        (control app 'ui-button :reload-note :label "RELOAD FROM SERVER"
                                                 :hint "Discard local edits and reload the latest server copy"
                                                 :on-click (lambda () (confirm-note-reload app)))
                                        (control app 'ui-button :resolve-note :label "REVIEW REMOTE"
                                                 :hint "Review in Editor before Keep Mine can replace that revision"
                                                 :on-click (lambda () (resolve-current-note app)))))
                         (control app 'note-reload-banner :confirm-note-reload)
                         (control app 'ui-wrapped-label :note-hint :text "Choose a page on the left, or press NEW NOTE. SilverBullet pages are listed under their folders and Switchyard notes in their own section: click a section or a folder to fold it. The Notes viewport uses the same editing keys as Editor. Switchyard notes are sent in the background: ten seconds after you stop typing, and at least every ten minutes while you keep typing. Ctrl+S saves a local page, or sends a Switchyard note at once.")
                         view
                         (ui-status-bar
                          (control app 'ui-label :note-footer :font :mono-small :color-role :muted
                                   :text "Ctrl+Enter Toggle [ ] · Ctrl+Click [[link]] · Alt+P Pages · F11 Zen"))))))
    (control app 'ui-split-pane :notes :ratio 3/10 :collapse-side :first :click-sash-to-reopen-p t
             :children (list pages editor))))

(defun replay-note (app path)
  (with-open-file (in path :external-format :utf-8)
    (let* ((status (read-line in)) (id (read-line in)) (revision (read-line in))
           (title (read-line in)) (text (uiop:slurp-stream-string in))
           (state (notes-model app)) (now (funcall *notes-clock-fn*)))
      (unless (and (member status '("pending" "conflict" "creating") :test #'equal)
                   (eq (zerop (length id)) (zerop (length revision))))
        (error "Invalid journal header in ~A" path))
      (let* ((base (unless (zerop (length revision)) revision))
             (page (make-page :kind :switchyard :title title :revision base :id (and base id)))
             (buffer (ed:make-editor-buffer :name title :text text :syntax :markdown))
             (entry (make-instance 'note-entry :page page :revision base :journal path)))
        ;; An interrupted create has no server ID. Require explicit sync to
        ;; avoid automatically creating a second copy on an uncertain result.
        (setf (entry-buffer entry) buffer (ed:buffer-modified-p buffer) t
              (entry-seen entry) (ed:buffer-revision buffer) (entry-synced entry) -1
              (entry-conflict-p entry) (not (equal status "pending"))
              (entry-first-dirty-ms entry) now (entry-last-edit-ms entry) now
              (entry-retry-ms entry) (when (equal status "pending") now)
              (gethash buffer (note-buffers state)) page)
        (push entry (note-entries state))
        (push entry (open-entries state))))))

(defun replay-outbox (app)
  (let ((dir (uiop:ensure-directory-pathname *notes-outbox-dir*)))
    (handler-case
        (dolist (path (directory (merge-pathnames "*.note" dir) :resolve-symlinks nil))
          (handler-case
              (when (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:lstat path)))
                (replay-note app path))
            (error (e) (note-problem app (format nil "Cannot restore ~A. ~A" path e)))))
      (error (e) (note-problem app (princ-to-string e))))
    (when (open-entries (notes-model app)) (update-note-rows app))))

(defmethod open-notes ((app workbench-app))
  (unless (notes-model app)
    (setf (notes-model app) (make-instance 'notes-state))
    (replay-outbox app)
    (refresh-notes app))
  (ui-focus (ui-app-root app)
            (if (ui-visible-p (widget app :note-view)) (widget app :note-view) (widget app :note-filter))))

;; Public readers generated by DEFCLASS or DEFSTRUCT.
(setf (documentation 'make-page 'function)
      "Create a notebook listing from its source kind, ID, title and optional revision metadata."
      (documentation 'page-kind 'function)
      "Return the notebook source keyword for this page."
      (documentation 'page-id 'function)
      "Return the source-specific page identifier, or NIL for an unpublished draft."
      (documentation 'page-title 'function)
      "Return the title displayed in the notebook sidebar."
      (documentation 'page-revision 'function)
      "Return the provider's last known revision token for this page."
      (documentation 'page-description 'function)
      "Return the summary supplied by the note provider, if present.")
