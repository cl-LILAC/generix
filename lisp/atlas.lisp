;;;; UI-thread owner of Atlas. A single worker builds a complete replacement.
;;;; The worker never sees a window, live editor buffer, query or action.
(in-package #:generix.atlas)

(define-setting :atlas-handbook-p boolean t
  "Include the installed Handbook in Meta-Run passage searches.")
(define-setting :atlas-notes-p boolean nil
  "Include saved local Markdown pages from the Workbench Notes directory in Atlas.")
(define-setting :atlas-buffers-p boolean t
  "Search open editor buffers in memory, including unsaved changes.")
(define-setting :atlas-side2-p boolean t
  "Search user and assistant messages on connected SIDE2 agent shells in memory.")
(define-setting :atlas-folders simple-vector #()
  "Absolute directory names explicitly included in Atlas by atlas-sources.")

(defvar *index* nil)
(defvar *channel* (async:make-async-channel))
(defvar *revision* 0)
(defvar *building* nil)
(defvar *due* nil)
(defvar *refresh-at* 0)
(defvar *report* nil)
(defvar *last-error* nil)

(defun notice (text)
  (generix.notifications:push-notification :app-name "Atlas" :summary "Local search" :body text))

(defun folders ()
  (loop for path across (setting-value :atlas-folders) when (stringp path) collect path))

(defun index-status ()
  (cond (*building* "Indexing saved text...")
        (*last-error* "Index unavailable. Choose Rebuild to try again.")
        (*index*
         (let ((corpus (index-corpus *index*)))
           (format nil "~D passages, ~D files, ~D skipped~A~A"
                   (length (corpus-rows corpus)) (corpus-files corpus) (corpus-skipped corpus)
                   (if (corpus-limited corpus) " (limit reached)" "")
                   (if (index-memory-only-p *index*) " (memory only)" ""))))
        (t "The first text search builds a local index.")))

(defun start-index (&key force)
  (setf *due* nil)
  (unless *building*
    (let ((book (setting-value :atlas-handbook-p))
          (notes (and (setting-value :atlas-notes-p) wb:*notes-dir*))
          (folders (folders)) (path (cache-path)))
      (async:submit-async-job
       (lambda () (index-corpus-text (collect-sources book notes folders) path :force force))
       :channel *channel* :name "Atlas saved text" :timeout 30)
      (setf *building* *revision*))))

(defun update-dialog ()
  ;; Always resolve the live query again. Do not restore an old query,
  ;; address a closed window or send private matches into a dedicated picker.
  (let* ((win (p:meta-run-window)) (app (and win (win:native-window-app win))))
    (when (and app (member (p:meta-run-category app) '(:all :files :docs :wins)))
      (p::%refilter-meta-run app :preserve-selection (p::atlas-navigated-p app))
      (reconcile-actions)
      (setf (win:native-window-dirty-p win) t))))

(defun poll-index (session)
  (declare (ignore session))
  ;; A fast launcher gesture should not start a disk scan after dismissal.
  (when (and *due* (>= (get-internal-real-time) *due*))
    (setf *due* nil)
    (let ((win (p:meta-run-window)))
      (when (and win (p::atlas-pending-p (win:native-window-app win)))
        (start-index))))
  (when *building*
    (dolist (reply (async:channel-drain *channel*))
      (let ((revision (shiftf *building* nil)))
        (if (/= revision *revision*)
            (start-index :force t)
            (progn
              (setf *refresh-at* (+ (get-internal-real-time) (* 60 internal-time-units-per-second))
                    *last-error* (eq :error (first reply))
                    *index* (unless *last-error* (second reply)))
              (update-dialog)
              (when (or (shiftf *report* nil) *last-error*)
                (notice (index-status)))))))))

(defun change-sources (name value)
  (declare (ignore name value))
  ;; Revoke the old snapshot synchronously, including its activation thunks.
  (incf *revision*)
  (setf *index* nil *last-error* nil *refresh-at* 0)
  (update-dialog))

(defun rebuild ()
  (incf *revision*)
  (setf *report* t)
  (start-index :force t)
  (update-dialog))

;;; Open only an exact, still-current passage. An edit above it may have
;;; moved the destination. Accept a unique relocation, never an ambiguous one.
(defun locate-line (lines row)
  (let ((n (1- (passage-line row))) (text (passage-text row)))
    (cond ((and (< n (length lines)) (equal text (aref lines n))) n)
          (t (let ((first (position text lines :test #'equal)))
               (and first (not (position text lines :test #'equal :start (1+ first))) first))))))

(defun stale-passage ()
  (setf *refresh-at* 0)
  (notice "The passage changed or moved. Search again to refresh."))

(defun open-chapter (row &optional whole)
  (let* ((win (invoke-command 'hb:open-handbook nil))
         (reader (and win (hb::app-panel (win:native-window-app win))))
         (id (document-page (passage-document row)))
         (page (and reader (hb::book reader) (hb::find-page (hb::book reader) id)))
         (line (and page (find (passage-line row) (hb::chapter-lines page) :key #'hb::line-number-of))))
    (if (and line (equal (handbook-text line) (passage-text row)))
        (hb::visit reader :chapter id :line (unless whole (passage-line row))
                   :depth (max (hb::depth-of reader) (hb::line-depth line)))
        (stale-passage))))

(defun open-saved-line (row column &optional whole)
  (let* ((doc (passage-document row)) (path (document-path doc))
         (note-p (eq (document-source doc) :notes))
         (win (wb::surface-workbench)) (app (when win (win:native-window-app win)))
         (revision *revision*))
    (when app
      (wb::start-picker-job
       (lambda () (wb::read-picker-file path (document-root doc)))
       (lambda (reply)
         (when (and (= revision *revision*) (eq app (wb::picker-workbench)))
           (let* ((existing (find path (wb::documents app) :key #'ed:buffer-pathname :test #'equal))
                  (buffer (and (eq :ok (first reply)) (or existing (second reply))))
                  (line (when buffer (locate-line (ed:buffer-lines buffer) row))))
             (cond
               ((or (not line) (and note-p (not (wb::note-path-under-root-p path))))
                (stale-passage))
               (t
                (unless existing
                  (setf (gethash buffer (wb::file-versions app)) (third reply)))
                (when note-p
                  (wb::open-notes app)
                  (setf (gethash buffer (wb::note-buffers (wb::notes-model app)))
                        (wb:make-page :kind :local :path path :id (document-title doc)
                                      :title (document-title doc))))
                (setf (ed:buffer-cursor-line buffer) (if whole 0 line)
                      (ed:buffer-cursor-col buffer) (if whole 0 column))
                (wb::show-picked-buffer app buffer)
                (wb::reveal-cursor (if (eq (wb:workbench-mode app) :notes)
                                       (wb::widget app :note-view) (wb:workbench-code app)))
                (wb::status app (format nil "Atlas   ~A  line ~D" (document-title doc) (1+ line))))))))))))

(defun excerpt (text hit length)
  (if (> (length text) 640)
      (subseq text (max 0 (- hit 64)) (min (length text) (+ hit length 360))) text))

(defun nearby (rows i doc)
  (when (< -1 i (length rows))
    (let ((other (aref rows i)))
      (when (eq doc (passage-document other))
        (let ((text (passage-text other)))
          (if (> (length text) 300) (concatenate 'string (subseq text 0 297) "...") text))))))

(defun passage-result (rows i hit length)
  (let* ((row (aref rows i)) (doc (passage-document row))
         (source (document-source doc)) (text (passage-text row))
         (location (or (document-path doc) (document-page doc)))
         (revision *revision*))
    (flet ((visit (whole)
             (when (= revision *revision*)
               (if (eq source :handbook)
                   (open-chapter row whole)
                   (open-saved-line row hit whole)))))
      (make-instance 'p::passage-item
        :kind (if (eq source :folders) :file :doc)
        :provider-id source :object location :key (list source location (passage-line row))
        :badge (ecase source (:handbook "[BOOK]") (:notes "[NOTE]") (:folders "[TEXT]"))
        :label (format nil "~A  /  line ~D" (document-title doc) (passage-line row))
        :detail (excerpt text hit length)
        :before (nearby rows (1- i) doc) :after (nearby rows (1+ i) doc)
        :current-p (lambda () (= revision *revision*))
        :whole-fn (lambda () (visit t))
        :action-fn (lambda () (visit nil))))))

(defconstant +match-limit+ 48)

(defun index-items (index category term &optional shadowed)
  ;; Take turns across sources so e.g. a common word in the Handbook
  ;; cannot crowd out every match in the user's own notes.
  (let* ((sources (ecase category (:all '(:handbook :notes :folders))
                                  (:docs '(:handbook :notes)) (:files '(:folders))))
         (groups (loop for source in sources
                       collect (cons source (make-array +match-limit+ :fill-pointer 0))))
         (needed (length groups))
         (items nil))
    (block full
      (map-matches index term
        (lambda (rows i hit)
          (let* ((doc (passage-document (aref rows i)))
                 (group (cdr (assoc (document-source doc) groups))))
            (when (and group (< (length group) +match-limit+)
                       (not (and shadowed (gethash (document-path doc) shadowed))))
              (vector-push (cons i hit) group)
              (when (and (= +match-limit+ (length group)) (zerop (decf needed)))
                (return-from full)))))))
    (loop with rows = (corpus-rows (index-corpus index))
          with remaining = +match-limit+
          with matches = (mapcar #'cdr groups)
          for i below (loop for group in matches maximize (length group))
          do (loop for group in matches
                   when (< i (length group))
                     do (let ((pair (aref group i)))
                          (push (passage-result rows (car pair) (cdr pair) (length term)) items))
                        (when (zerop (decf remaining)) (return-from index-items (nreverse items)))))
    (nreverse items)))

(declaim (ftype function live-results))

(defun lookup (app category term)
  (let* ((win (p:meta-run-window)) (live (and win (eq app (win:native-window-app win)))))
    (when (and live (not (eq category :wins)) (not *building*)
               (>= (get-internal-real-time) *refresh-at*))
      (setf *due* (+ (get-internal-real-time) (round (* 3 internal-time-units-per-second) 20))))
    (values (live-results (and live app) category term)
            (and live (not (eq category :wins)) (or *due* *building*) t))))

(defun source-row (label detail action)
  (p::make-palette-item :kind :doc :label label :badge "[ATLAS]" :detail detail :action-fn action))

(defun toggle-row (key label detail)
  (source-row (format nil "~A ~A" (if (setting-value key) "Disable" "Enable") label) detail
              (lambda ()
                (setf (setting-value key) (not (setting-value key)))
                (unless (member key '(:atlas-buffers-p :atlas-side2-p)) (rebuild)))))

(defun folder-row (folder include)
  (source-row (format nil "~A ~A" (if include "Include" "Remove")
                      (car (last (pathname-directory
                                  (uiop:ensure-directory-pathname (sb-ext:parse-native-namestring folder))))))
              folder
              (lambda ()
                (let ((current (folders)))
                  (setf (setting-value :atlas-folders)
                        (coerce (if include (adjoin folder current :test #'equal)
                                    (remove folder current :test #'equal))
                                'simple-vector)))
                (rebuild))))

(define-command atlas-sources ((directory fb:fs-directory)) ()
  "Choose local Meta-Run search sources. Offer the selected folder or the Workbench root."
  (let* ((dir (if (typep directory 'fb:fs-directory) (fb:entry-path directory)
                  (wb:workbench-workspace-root)))
         (name (sb-ext:native-namestring (uiop:ensure-directory-pathname dir)))
         (included (folders))
         (offer (not (or (string= name "/") (member name included :test #'equal))))
         (items (append
                 (list (source-row "Rebuild local index" (index-status) #'rebuild)
                       (toggle-row :atlas-handbook-p "Handbook" "Installed chapters at every reading depth.")
                       (toggle-row :atlas-notes-p "Workbench Notes" "Local Markdown pages only.")
                       (toggle-row :atlas-buffers-p "Open buffers" "In memory, including unsaved changes.")
                       (toggle-row :atlas-side2-p "SIDE2 chats" "Connected agents only, in memory."))
                 (when offer (list (folder-row name t)))
                 (loop for folder in included collect (folder-row folder nil))))
         (win (p:open-meta-run-picker "Atlas  /  Search sources" items)))
    ;; The compact columns can clip long paths. Show the scope of the one
    ;; offered directory in full before the user can enable indexing.
    (when (and win offer)
      (let ((panel (generix.ui:ui-parent (p::%meta-run-header (win:native-window-app win)))))
        (generix.ui:ui-attach panel
          (make-instance 'generix.ui:ui-vstack :well-p t :padding 5
                         :children (list (make-instance 'generix.ui:ui-rich-text
                                           :id :atlas-folder :style :body
                                           :parts (vector "Choosing Include will search "
                                                          (list name :mono) " and its subfolders.")))))))
    win))

(dolist (key '(:atlas-handbook-p :atlas-notes-p :atlas-folders))
  (register-setting-observer key 'change-sources))
(generix.session:register-session-poller :atlas 'poll-index)
(setf p::*atlas-search-function* 'lookup)
