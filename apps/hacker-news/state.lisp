;;;; Generix Hacker News — Persistent local state (~/.local/share/generix/hn-state.sexp)
;;;; and SilverBullet Markdown clipping writer.

(in-package #:generix.hacker-news)

;;; ---------------------------------------------------------------------------
;;; 1. Persistent Local State (Read IDs, Saved Story Snapshots, Comment Deltas)
;;; ---------------------------------------------------------------------------

(defvar *hn-state-path* nil
  "Optional override for the persistent Hacker News state file path.
Defaults to ~/.local/share/generix/hn-state.sexp.")

(defun resolve-hn-state-path ()
  "Return the pathname for persistent Hacker News state."
  (if *hn-state-path*
      (pathname *hn-state-path*)
      (merge-pathnames ".local/share/generix/hn-state.sexp" (user-homedir-pathname))))

(defclass hn-local-state ()
  ((read-ids :initarg :read-ids :initform (make-hash-table :test 'eql)
             :accessor hn-state-read-ids)
   (saved-stories :initarg :saved-stories :initform nil
                  :accessor hn-state-saved-stories)
   (seen-comment-counts :initarg :seen-comment-counts :initform (make-hash-table :test 'eql)
                        :accessor hn-state-seen-comment-counts))
  (:documentation "Local persistent reader state: read story IDs, offline saved story snapshots,
and last-seen comment counts for computing +N new comment deltas."))

(defun make-hn-local-state ()
  "Return an empty reader state without accessing the saved state file."
  (make-instance 'hn-local-state))

(dolist (pair '((hn-state-read-ids . "Hash table of story IDs marked as read.")
                (hn-state-saved-stories . "Offline story snapshots, most recently saved first.")
                (hn-state-seen-comment-counts . "Table mapping story IDs to comment counts at last read.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun %story-to-plist (s)
  (list :id (story-id s)
        :title (story-title s)
        :url (story-url s)
        :domain (story-domain s)
        :by (story-by s)
        :score (story-score s)
        :time (story-time s)
        :descendants (story-descendants s)
        :text (story-text s)
        :kind (story-kind s)
        :feed (story-feed s)))

(defun %plist-to-story (pl)
  (when (and (listp pl) (integerp (getf pl :id)))
    (make-hn-story
     :id (getf pl :id)
     :title (or (getf pl :title) "")
     :url (getf pl :url)
     :domain (getf pl :domain)
     :by (or (getf pl :by) "")
     :score (or (getf pl :score) 0)
     :time (or (getf pl :time) 0)
     :descendants (or (getf pl :descendants) 0)
     :text (or (getf pl :text) "")
     :kind (or (getf pl :kind) :story)
     :feed :saved
     :saved-p t)))

(defun load-hn-state (&optional (path (resolve-hn-state-path)))
  "Load HN-LOCAL-STATE from PATH safely with *READ-EVAL* bound to NIL.
Returns an empty HN-LOCAL-STATE if PATH is missing or unreadable."
  (let ((state (make-hn-local-state)))
    (when (and path (probe-file path))
      (ignore-errors
        (let ((form (with-open-file (in path :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil)
                              (*package* (find-package '#:generix.hacker-news)))
                          (read in nil nil))))))
          (when (and (listp form) (integerp (getf form :version)))
            (dolist (id (getf form :read-ids))
              (when (integerp id)
                (setf (gethash id (hn-state-read-ids state)) t)))
            (dolist (pair (getf form :seen-comment-counts))
              (when (and (consp pair) (integerp (car pair)) (integerp (cdr pair)))
                (setf (gethash (car pair) (hn-state-seen-comment-counts state)) (cdr pair))))
            (let ((saved nil))
              (dolist (pl (getf form :saved-stories))
                (let ((s (%plist-to-story pl)))
                  (when s (push s saved))))
              (setf (hn-state-saved-stories state) (nreverse saved)))))))
    state))

(defun save-hn-state (state &optional (path (resolve-hn-state-path)))
  "Atomically persist HN-LOCAL-STATE to PATH via same-directory temp file + rename."
  (when (and state path)
    (let ((target (pathname path)))
      (ensure-directories-exist target)
      (let ((read-list nil)
            (seen-alist nil)
            (saved-plists (mapcar #'%story-to-plist (hn-state-saved-stories state))))
        (maphash (lambda (id flag)
                   (when (and flag (integerp id)) (push id read-list)))
                 (hn-state-read-ids state))
        (maphash (lambda (id cnt)
                   (when (and (integerp id) (integerp cnt))
                     (push (cons id cnt) seen-alist)))
                 (hn-state-seen-comment-counts state))
        (setf read-list (sort read-list #'<)
              seen-alist (sort seen-alist #'< :key #'car))
        (uiop:with-temporary-file (:stream out :pathname tmp
                                   :directory (uiop:pathname-directory-pathname target)
                                   :direction :output :prefix ".hn-state-"
                                   :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*print-pretty* t)
                  (*print-readably* nil)
                  (*print-escape* t)
                  (*package* (find-package '#:generix.hacker-news)))
              (write (list :version 1
                           :read-ids read-list
                           :seen-comment-counts seen-alist
                           :saved-stories saved-plists)
                     :stream out)
              (terpri out)))
          (finish-output out)
          (close out)
          (uiop:rename-file-overwriting-target tmp target))
        target))))

(defun hn-story-saved-in-state-p (state story-id)
  (and state (not (null (find story-id (hn-state-saved-stories state)
                              :key #'story-id :test #'eql)))))

(defun hn-decorate-story-with-state (state story)
  "Apply local read/saved/seen-comment-count metadata to STORY and compute +N new delta."
  (when (and state story)
    (let* ((id (story-id story))
           (readp (not (null (gethash id (hn-state-read-ids state)))))
           (savedp (hn-story-saved-in-state-p state id))
           (seen (gethash id (hn-state-seen-comment-counts state)))
           (delta (if (and (integerp seen) (integerp (story-descendants story)))
                      (max 0 (- (story-descendants story) seen))
                      0)))
      (setf (story-read-p story) readp
            (story-saved-p story) savedp
            (story-last-seen-comments story) seen
            (story-new-comments-delta story) delta)))
  story)

(defun hn-mark-story-read (state story)
  "Mark STORY read in STATE and record its current comment count as seen."
  (when (and state story)
    (let ((id (story-id story))
          (desc (or (story-descendants story) 0)))
      (setf (gethash id (hn-state-read-ids state)) t
            (gethash id (hn-state-seen-comment-counts state)) desc
            (story-read-p story) t
            (story-last-seen-comments story) desc
            (story-new-comments-delta story) 0)))
  story)

(defun hn-toggle-story-saved (state story)
  "Toggle saved/bookmarked status of STORY in STATE. Returns new saved boolean."
  (when (and state story)
    (let* ((id (story-id story))
           (existing (find id (hn-state-saved-stories state) :key #'story-id :test #'eql)))
      (if existing
          (progn
            (setf (hn-state-saved-stories state)
                  (remove id (hn-state-saved-stories state) :key #'story-id :test #'eql)
                  (story-saved-p story) nil)
            nil)
          (let ((snap (%plist-to-story (%story-to-plist story))))
            (setf (story-read-p snap) (story-read-p story)
                  (story-saved-p snap) t
                  (story-saved-p story) t)
            (push snap (hn-state-saved-stories state))
            t)))))

(defun hn-saved-stories-list (state)
  "Return offline copies of all saved stories decorated with STATE."
  (when state
    (loop for s in (hn-state-saved-stories state)
          for copy = (%plist-to-story (%story-to-plist s))
          when copy
            do (hn-decorate-story-with-state state copy)
            and collect copy)))

;;; ---------------------------------------------------------------------------
;;; 2. SilverBullet Markdown Clipping
;;; ---------------------------------------------------------------------------

(defvar *hn-notes-directory* nil
  "Optional override for Hacker News SilverBullet clippings directory.
When NIL, uses <generix.workbench:*notes-dir*>/Clippings/HN/ or ~/Documents/SilverBulletAiMemory/Clippings/HN/.")

(defvar *hn-open-note-fn* nil
  "Optional hook (PATH STORY) called after clipping a story to SilverBullet Notes.")

(defun resolve-hn-notes-directory ()
  "Return the ensured directory pathname for Hacker News SilverBullet clippings."
  (let* ((wb-pkg (find-package :generix.workbench))
         (wb-sym (and wb-pkg (find-symbol "*NOTES-DIR*" wb-pkg)))
         (wb-dir (and wb-sym (boundp wb-sym) (symbol-value wb-sym)))
         (base (or *hn-notes-directory*
                   (and wb-dir (merge-pathnames "Clippings/HN/"
                                                (uiop:ensure-directory-pathname wb-dir)))
                   (merge-pathnames "Documents/SilverBulletAiMemory/Clippings/HN/"
                                    (user-homedir-pathname)))))
    (uiop:ensure-directory-pathname base)))

(defun %sanitize-silverbullet-text (text)
  "Prevent literal SilverBullet live-Lua opening sequences in clipped prose."
  (let ((s (or text ""))
        (needle (concatenate 'string "$" "{")))
    (if (not (search needle s))
        s
        (with-output-to-string (out)
          (loop with start = 0
                for hit = (search needle s :start2 start)
                while hit do
                  (write-string s out :start start :end hit)
                  (write-string "$ {" out)
                  (setf start (+ hit 2))
                finally (write-string s out :start start))))))

(defun %slugify-title (title &optional (max-len 42))
  (let ((raw (with-output-to-string (out)
               (loop with prev-dash = t
                     for ch across (string-downcase (or title "story")) do
                       (cond
                         ((or (and (char<= #\a ch) (char<= ch #\z))
                              (and (char<= #\0 ch) (char<= ch #\9)))
                          (write-char ch out)
                          (setf prev-dash nil))
                         ((not prev-dash)
                          (write-char #\- out)
                          (setf prev-dash t)))))))
    (let* ((trimmed (string-trim "-" raw))
           (clipped (subseq trimmed 0 (min max-len (length trimmed)))))
      (if (plusp (length clipped)) clipped "story"))))

(defun %hn-thread-matches-p (story comments &optional selected-comment)
  (flet ((belongs-p (c) (eql (story-id story) (comment-story-id c))))
    (and (every #'belongs-p comments)
         (or (null selected-comment) (belongs-p selected-comment)))))

(defun hn-format-story-markdown (story &key comments selected-comment)
  "Format STORY plus optional SELECTED-COMMENT and top COMMENTS as valid SilverBullet Markdown."
  (unless (%hn-thread-matches-p story comments selected-comment)
    (error "Cannot clip comments from another story."))
  (let ((title (%sanitize-silverbullet-text (story-title story)))
        (url (or (story-url story) (hn-story-hn-url story)))
        (hn-url (hn-story-hn-url story))
        (iso-date (hn-format-iso-date)))
    (with-output-to-string (out)
      (format out "---~%")
      (format out "tags: [clipping, hacker-news]~%")
      (format out "hn_id: ~A~%" (story-id story))
      (format out "date: ~A~%" iso-date)
      (format out "source: ~A~%" url)
      (format out "---~%")
      (format out "# ~A~%~%" title)
      (format out "- **Article:** <~A>~%" url)
      (format out "- **HN Thread:** <~A>~%" hn-url)
      (format out "- **Author:** ~A  |  **Score:** ~D pts  |  **Comments:** ~D~%"
              (story-by story) (story-score story) (story-descendants story))
      (when (story-boost-tag story)
        (format out "- **Boost Tag:** `~A`~%" (story-boost-tag story)))
      (when (plusp (length (story-text story)))
        (format out "~%## Post Text~%~%~A~%"
                (%sanitize-silverbullet-text (story-text story))))
      (when selected-comment
        (format out "~%## Highlighted Comment — ~A~:[~; [OP]~]~%~%"
                (comment-by selected-comment) (comment-op-p selected-comment))
        (dolist (line (uiop:split-string (%sanitize-silverbullet-text (comment-text selected-comment))
                                         :separator '(#\Newline)))
          (format out "> ~A~%" line)))
      (let ((excerpt (loop for c in comments
                           when (and (not (eq c selected-comment))
                                     (not (comment-deleted-p c))
                                     (<= (comment-depth c) 1))
                             collect c into picked
                           when (>= (length picked) 5) return picked
                           finally (return picked))))
        (when excerpt
          (format out "~%## Thread Notes~%~%")
          (dolist (c excerpt)
            (format out "### ~A~:[~; [OP]~] (~A)~%~%~A~%~%"
                    (comment-by c) (comment-op-p c) (hn-format-age (comment-time c))
                    (%sanitize-silverbullet-text (comment-text c)))))))))

(defun hn-clip-story-to-notes (story &key comments selected-comment
                                          (directory (resolve-hn-notes-directory)))
  "Write STORY (with optional COMMENTS/SELECTED-COMMENT) atomically to SilverBullet Notes.
Returns (VALUES PATHNAME MARKDOWN)."
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (fname (format nil "hn-~A-~A.md" (story-id story) (%slugify-title (story-title story))))
         (path (merge-pathnames fname dir))
         (md (hn-format-story-markdown story :comments comments :selected-comment selected-comment)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname tmp
                               :directory dir :direction :output :prefix ".hn-clip-"
                               :external-format :utf-8)
      (write-string md out)
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target tmp path))
    (when *hn-open-note-fn*
      (funcall *hn-open-note-fn* path story))
    (values path md)))
