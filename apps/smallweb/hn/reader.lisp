(in-package #:generix.folio-hn)

(declaim (ftype function open-post open-feed show-mode toggle-boost save-post save-comment
                fold-comments clip-preview browser handoff action-post))

(defun node (app id) (f::widget app id))
(defun data (app)
  (or (gethash :hn-store (f::source-data app))
      (setf (gethash :hn-store (f::source-data app)) (load-store))))

(defun update-data (app fn)
  ;; Serialize on the desktop thread. Base each edit on the committed state
  ;; so a second Folio window cannot overwrite a save from the first.
  (let* ((fresh (load-store)) (answer (funcall fn fresh)))
    (setf (gethash :hn-store (f::source-data app)) (commit-store fresh))
    answer))

(defun article-url (story)
  ;; Only validated web links may enter Folio's general-purpose link handler.
  (let ((url (story-url story)))
    (when (and url (f::web-p url) (ignore-errors (f::endpoint url))) url)))

(defun stories (v app)
  (let* ((state (store-state (data app)))
         (posts (case (view-feed v)
                  (:saved (hn-saved-stories-list state))
                  (:replies (mapcar #'reply-story (store-replies (data app))))
                  (t (view-posts v)))))
    (if (eq :replies (view-feed v)) posts
        (progn
          (dolist (s posts)
            (hn-decorate-story-with-state state s)
            (when (and (not (view-list-restricted v)) (article-url s))
              (when (>= (hash-table-count (f::article-index app)) 2048)
                (clrhash (f::article-index app)))
              (pushnew (key (story-id s)) (gethash (story-url s) (f::article-index app)) :test #'equalp)))
          (if (eq :saved (view-feed v)) posts
              (hn-apply-filters posts :boosted-only-p (view-boosted v)))))))

(defun rebuild-list (app)
  (let* ((v (f::source app)) (list (node app :hn-list)))
    (hn-story-list-rebuild-cache list (stories v app) :keep-story-id (view-highlighted v)
      :replies (when (eq (view-feed v) :replies)
                 (mapcar (lambda (r) (car (last (reply-chain r)))) (store-replies (data app)))))
    (let ((selected (hn-story-list-selected list)))
      (setf (view-highlighted v) (when selected (item-id selected))))))

(defun focus-list (app)
  (let ((p (node app :panel)))
    (setf (view-focus (f::source app)) :list (f::sidebar p) :show
          (ui-visible-p (node app :library)) t)
    (ui-invalidate p :layout t)
    (f::focus app :hn-list)))

(defun focus-reader (app)
  (setf (view-focus (f::source app)) :reader)
  (f::reveal-article app)
  (when (node app :tree) (f::focus app :tree)))

(defmethod f::source-focus ((v view) app pane)
  (ecase (if (eq pane :restore) (view-focus v) pane)
    (:list (focus-list app))
    (:reader (focus-reader app))))

(defun selected (v)
  (when (eq (view-mode v) :discussion)
    (find (view-selected v) (view-comments v) :key #'comment-id)))

(defun toolbar (app v)
  (flet ((action (label id fn)
           (ui-btn label (lambda ()
                           (f::safely app
                             (setf (view-focus v) :reader)
                             (funcall fn app))) :id id :weight 1)))
    (list
      (make-instance 'ui-segmented-bar :id :mode :value (view-mode v)
        :options '((:story "Story") (:discussion "Discussion") (:source "Source"))
        :on-change (lambda (n mode) (declare (ignore n)) (show-mode app mode)))
      (ui-toolbar :padding 0
        (action "Save" :save-post #'save-post)
        (action "Clip" :clip-post #'clip-preview)
        (action "Inspect" :inspect-post (lambda (a) (handoff a :inspect)))
        (action "Agent" :agent (lambda (a) (handoff a :agent)))))))

(defmethod f::source-install ((v view) app)
  (setf (gethash :last-hn (f::source-data app)) (f::current app)
        (gethash :selected (f::source-data app)) :hacker-news)
  (flet ((choose (feed) (f::safely app (open-feed app feed)))
         (search-hn (n)
           (let ((q (f::trim (ui-value n))))
             (f::safely app (open-feed app (if (plusp (length q)) :search :top) :query q)))))
    (ui-rebuild-children (node app :source-list)
      (list
        (make-instance 'ui-segmented-bar :id :feeds :value (view-feed v)
          :options '((:top "Top") (:new "New") (:best "Best") (:ask "Ask") (:show "Show") (:jobs "Jobs"))
          :on-change (lambda (n feed) (declare (ignore n)) (choose feed)))
        (ui-row :padding 0
          (make-instance 'ui-text-input :id :search :weight 1 :min-w 32 :value (view-query v)
                         :action #'search-hn :tooltip "Search Hacker News with Enter")
          (ui-btn "Search" (lambda () (search-hn (node app :search))) :id :search-hn))
        (make-instance 'f::reading-scroll :id :source-scroll :auto-hide-p t :weight 1 :shrink-p t
          :well-p t :children
          (list (make-instance 'hn-story-list :id :hn-list :min-w 100
                  :on-select (lambda (story) (f::safely app (open-post app story))))))
        (ui-row :padding 0
          (ui-btn "Boosted" (lambda () (toggle-boost app)) :id :boost :weight 1
                  :active-fn (lambda () (view-boosted v)))
          (ui-btn "Saved" (lambda () (choose :saved)) :id :saved-stories :weight 1
                  :active-fn (lambda () (eq (view-feed v) :saved)))
          (ui-btn "Replies" (lambda () (choose :replies)) :id :saved-replies :weight 1
                  :active-fn (lambda () (eq (view-feed v) :replies)))))))
  (ui-rebuild-children (node app :source-actions) (toolbar app v))
  (setf (f::jump (node app :source-scroll)) (f::location-list-y (f::current app)))
  (rebuild-list app)
  (f::status app (if (view-excerpt v) "Saved reply · parent context" "Hacker News")))

(defmethod f::source-sync ((v view) app)
  (let* ((s (view-story v)) (c (selected v)) (ok (and s (not (f::modal-p app))))
         (store (data app)) (state (store-state store)) (online (not (f::offline-p app))))
    (setf (ui-value (node app :address))
          (if s (hn-story-hn-url s) (format nil "Hacker News  /  ~A" (string-capitalize (view-feed v))))
          (ui-enabled-p (node app :mode)) (not (null ok))
          (ui-enabled-p (node app :feeds)) online
          (ui-enabled-p (node app :search-hn)) online
          (ui-enabled-p (node app :boost)) (not (member (view-feed v) '(:saved :replies)))
          (ui-label-text (node app :save-post))
          (if (and s (hn-story-saved-in-state-p state (story-id s))) "Unsave" "Save"))
    (dolist (id '(:save-post :clip-post :agent :inspect-post))
      (setf (ui-enabled-p (node app id)) (and ok (or (eq id :inspect-post) (not (view-restricted v))))))
    (dolist (id '(:submitter :profile :default-browser :thread-browser :bridge))
      (when (node app id) (setf (ui-enabled-p (node app id)) online)))
    (when (node app :save-comment)
      (setf (ui-enabled-p (node app :save-comment)) (and c (not (view-restricted v)))
            (ui-label-text (node app :save-comment))
            (if (and c (find (comment-id c) (store-replies store) :key #'saved-reply-id))
                "Unsave reply" "Save reply")))))

(defun tree (app v)
  (let ((tree (make-instance 'hn-comment-tree :id :tree :min-w 100
                :on-select (lambda (c)
                             (setf (view-selected v) (comment-id c) (view-focus v) :reader)
                             (f::source-sync v app)))))
    (setf (ctree-all-comments tree) (view-comments v))
    (hn-comment-tree-rebuild tree :keep-comment-id (view-selected v))
    (when (hn-comment-tree-selected tree)
      (setf (view-selected v) (comment-id (hn-comment-tree-selected tree))))
    tree))

(defun article (app s hints)
  (let ((doc (make-instance 'f::document :id (namespaced (story-id s)) :url (hn-story-hn-url s)
               :source "Hacker News" :title (story-title s)
               :date (format nil "~A · ~A · ~D pts" (story-by s) (hn-format-age (story-time s)) (story-score s))
               :blocks (append
                         (if (f::nonempty (story-text s))
                             (loop for p in (f::split (story-text s) #\Newline)
                                   when (f::nonempty p) collect (list :body p))
                             '((:caption "No article text was included with this submission.")))
                         (when (article-url s) (list (list :body (story-url s) (story-url s))))))))
    (f::article-nodes app doc hints)))

(defvar *hn-open-url-fn* nil
  "Optional test/override hook (URL &KEY TARGET) invoked when opening an article or thread URL.")

(defun %launch-default-browser (backend url)
  "Ask the desktop to open URL without waiting for the browser to exit."
  (let* ((xdg (find-executable-in-path "xdg-open"))
         (gio (unless xdg (find-executable-in-path "gio")))
         (argv (cond (xdg (list xdg url))
                     (gio (list gio "open" url)))))
    (when argv
      (sb-ext:run-program
       "/usr/bin/env"
       (generix.palette:build-desktop-env-args
        (and backend (generix.hal:backend-display-name backend))
        (and backend (generix.hal:backend-xwayland-display backend))
        argv)
       :wait nil :input nil :output nil :error nil))))

(defun %open-url-in-browser (url &key (target :article))
  "Hand a web link to the override hook or the default browser in interactive sessions."
  ;; Desktop openers also accept file paths and other protocols. Only pass web links.
  (unless (and (stringp url)
               (or (and (> (length url) 8) (string-equal "https://" url :end2 8))
                   (and (> (length url) 7) (string-equal "http://" url :end2 7)))
               (not (some (lambda (ch) (< (char-code ch) 32)) url)))
    (return-from %open-url-in-browser (values nil "Invalid web URL")))
  (let ((backend (and session:*active-session* (session:session-backend session:*active-session*))))
    (cond
      (*hn-open-url-fn*
       (funcall *hn-open-url-fn* url :target target)
       (values t "Opened URL"))
      ((and generix.settings:*auto-save-config-p*
            (ignore-errors (%launch-default-browser backend url)))
       (values t "Opening in browser"))
      ((generix.hal:copy-clipboard-text backend url)
       (values nil "Browser unavailable — URL copied to clipboard"))
      (t (values nil "Browser unavailable — URL copy failed")))))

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

(defun browser (app &optional thread bridge)
  (let* ((s (action-post app))
         (url (if thread (hn-story-hn-url s) (or (story-url s) (hn-story-hn-url s)))))
    (f::required (not (f::offline-p app)) "Offline · browser disabled")
    (f::required (and (f::web-p url) (f::endpoint url)) "Invalid web URL.")
    (if bridge (f::open-browser app url)
        (multiple-value-bind (ok message)
            (%open-url-in-browser url :target (if thread :thread :article))
          (f::status app message (unless ok :warn))))))

(defmethod f::source-body ((v view) app hinting)
  (let ((s (view-story v)) (comments (view-comments v)))
    (setf (f::hints app) nil)
    (flet ((button (label fn &optional id)
             (ui-btn label (lambda ()
                             (f::safely app
                               (setf (view-focus v) :reader)
                               (funcall fn))) :id id :weight 1)))
      (cond
        ((not s)
         (list (f::text-block "Hacker News" :title)
               (f::text-block (case (view-feed v)
                                (:saved "Saved submissions are available offline. Save individual replies separately.")
                                (:replies "Each saved reply includes the chain of comments leading to it.")
                                (t "Select a story to open its discussion. Use j and k to browse the list and Enter to read.")))))
        ((eq (view-mode v) :story)
         (append (article app s hinting)
                 (list (button "Open in default browser" (lambda () (browser app)) :default-browser))))
        ((eq (view-mode v) :source)
         (list (f::text-block "SUBMISSION" :section)
               (f::text-block (story-title s) (if (f::narrow-p (node app :panel)) :heading :title))
               (f::text-block (hn-story-hn-url s))
               (button "Open HN discussion" (lambda () (browser app t)) :thread-browser)
               (f::text-block "ARTICLE" :section)
               (f::text-block (or (story-url s) "Self-post on Hacker News"))
               (button "Default browser" (lambda () (browser app)) :default-browser)
               (button "Firefox / Nyxt / copy" (lambda () (browser app nil t)) :bridge)))
        (t
         (list
           (f::text-block (format nil "HACKER NEWS    /    ~A" (or (f::nonempty (story-domain s)) "Self-post")) :section)
           (f::text-block (story-title s) (if (f::narrow-p (node app :panel)) :heading :title))
           (f::text-block (format nil "~A   ·   ~A   ·   ~D points   ·   ~D comments"
                                  (story-by s) (hn-format-age (story-time s)) (story-score s)
                                  (story-descendants s)) :caption)
           (ui-toolbar :padding 0
             (button "Submitter" (lambda () (request app :user (story-by s))) :submitter)
             (when comments (button "Profile" (lambda () (request app :commenter (selected v))) :profile))
             (button "Fold all" (lambda () (fold-comments app t)))
             (button "Save reply" (lambda () (save-comment app)) :save-comment))
           (f::text-block
             (cond ((view-excerpt v) "Saved reply and parent context")
                   ((not (view-loaded v)) "Discussion not loaded · Reload to retry")
                   ((< (length comments) (story-descendants s))
                    (format nil "~D of ~D comments loaded" (length comments) (story-descendants s)))
                   ((null comments) "No replies yet")
                   (t "Discussion")) :caption)
           (if comments (tree app v) (f::text-block (story-text s)))))))))

(defun show-mode (app mode)
  (let ((v (f::source app)))
    (setf (getf (view-positions v) (view-mode v)) (f::offset app)
          (view-mode v) mode (ui-value (node app :mode)) mode)
    (f::draw-page app nil (getf (view-positions v) mode 0))
    (focus-reader app)
    (when (and (eq mode :discussion) (not (view-loaded v)) (not (f::active app)) (not (f::offline-p app)))
      (request app :thread (view-story v)))))

(defun open-feed (app feed &key backend (query ""))
  (let* ((old (f::source app))
         (backend (or backend (and (view-p old) (view-backend old)) *hn-backend*
                      (make-instance 'firebase-hn-backend)))
         (local (member feed '(:saved :replies))))
    (f::required (member feed '(:top :best :new :ask :show :jobs :search :saved :replies)) "Unknown HN list.")
    (f::required (<= (length query) 512) "Search is too long.")
    (data app)
    (f::visit app nil :source (make-view :backend backend :feed feed :query query
                                        :boosted (and (view-p old) (not local) (view-boosted old))))
    (focus-list app)
    (unless local
      (if (f::offline-p app)
          (f::status app "Offline · open Saved or Replies")
          (if (eq feed :search) (request app :search query) (request app :feed feed))))))

(defun resume-hn (app)
  (let ((loc (gethash :last-hn (f::source-data app))))
    (cond ((and loc (eq loc (f::current app)))
           (setf (f::rail (node app :panel)) :auto)
           (focus-list app))
          (loc (f::visit app nil :source (f::location-source loc) :restore loc :position (f::location-offset loc)))
          (t (open-feed app (if (f::offline-p app) :saved :top))))))

(defun open-post (app story)
  (let* ((v (f::source app)) (id (item-id story))
         (reply (when (eq (view-feed v) :replies)
                  (f::required (find id (store-replies (data app)) :key #'saved-reply-id)
                               "Saved reply is no longer available.")))
         (s (if reply (reply-story reply) story))
         (local (or reply (eq (view-feed v) :saved) (f::offline-p app))))
    (setf (view-highlighted v) id)
    (when (and (view-story v) (eql (story-id (view-story v)) (story-id s))
               (or (not reply) (eq reply (view-excerpt v)))
               (or (view-loaded v) (and (view-detail-token v) (f::active app))))
      (show-mode app :discussion)
      (return-from open-post))
    (let ((next (make-view :backend (view-backend v) :feed (view-feed v) :query (view-query v)
                           :boosted (view-boosted v) :posts (view-posts v) :highlighted id
                           :list-restricted (view-list-restricted v) :restricted (view-list-restricted v)
                           :story s :mode (if (and local (not reply)) :story :discussion)
                           :excerpt reply :selected (when reply id) :loaded (not (null reply))
                           :comments (when reply (mapcar #'%copy-comment (reply-chain reply)))
                           :focus :reader))
          (y (ui-scroll-y (node app :source-scroll))))
      (f::visit app nil :source next)
      (setf (f::jump (node app :source-scroll)) y)
      (focus-reader app)
      (unless local (request app :thread s)))))

(defmethod f::source-refresh ((v view) app)
  (cond ((view-story v) (request app :thread (view-story v)))
        ((member (view-feed v) '(:saved :replies)) (rebuild-list app))
        ((eq :search (view-feed v)) (request app :search (view-query v)))
        (t (request app :feed (view-feed v)))))

(defmethod f::source-deliver ((v view) app op result)
  (when (and (not (f::closed-p app)) (not (f::offline-p app))
             (eq v (f::source app)) (current-operation-p v op))
    (if (member (operation-kind op) '(:feed :search))
        (setf (view-list-token v) nil) (setf (view-detail-token v) nil))
    (when (eq (f::result-status result) :error)
      (f::status app (f::result-meta result) :warn)
      (return-from f::source-deliver))
    (let ((body (f::result-data result)))
      (etypecase body
        (listing
         (setf (view-posts v) (listing-stories body) (view-list-restricted v) (f::result-no-store result))
         (rebuild-list app)
         (f::status app (format nil "Hacker News · ~D stories" (length (s-list-rows (node app :hn-list))))))
        (discussion
         (let* ((s (discussion-story body)) (comments (discussion-comments body))
                (old (view-comments v)) (y (f::offset app)))
           (f::required (eql (story-id s) (story-id (view-story v))) "Mismatched discussion.")
           (dolist (c comments)
             (let ((previous (find (comment-id c) old :key #'comment-id)))
               (when previous (setf (comment-collapsed-p c) (comment-collapsed-p previous)))))
           (setf (view-story v) s (view-comments v) comments (view-loaded v) t (view-excerpt v) nil
                 (view-restricted v) (or (view-list-restricted v) (f::result-no-store result)))
           (f::draw-page app nil y)
           (if (eq (view-focus v) :reader) (focus-reader app) (focus-list app))
           (f::status app (format nil "Hacker News · ~D replies loaded" (length comments)))
           (unless (view-restricted v)
             (update-data app (lambda (store) (hn-mark-story-read (store-state store) s)))
             (rebuild-list app))))
        (hn-user
         (f::prompt app "Hacker News profile"
           (list (f::text-block (user-id body) :title)
                 (f::text-block (format nil "~D karma" (user-karma body)) :section)
                 (f::text-block (user-about body)))))))))

(defun toggle-boost (app)
  (let ((v (f::source app)))
    (unless (member (view-feed v) '(:saved :replies))
      (setf (view-boosted v) (not (view-boosted v)))
      (rebuild-list app) (focus-list app))))

(defun action-post (app)
  (let ((v (f::source app)))
    (f::required
      (if (eq (view-focus v) :list)
          (let ((item (hn-story-list-selected (node app :hn-list))))
            (if (typep item 'hn-comment)
                (reply-story (find (comment-id item) (store-replies (data app)) :key #'saved-reply-id))
                item))
          (view-story v))
      "Select a story first.")))

(defun shareable (app)
  (let ((v (f::source app)))
    (f::required (not (or (view-restricted v) (view-list-restricted v))) "This response is display-only.")))

(defun save-post (app)
  (shareable app)
  (let* ((s (action-post app))
         (saved (update-data app (lambda (store) (hn-toggle-story-saved (store-state store) s)))))
    (rebuild-list app) (f::sync-controls app)
    (f::status app (if saved "Saved submission · comments separate" "Removed saved submission."))))

(defun save-comment (app)
  (shareable app)
  (let* ((v (f::source app)) (c (f::required (selected v) "Choose a reply."))
         (saved (update-data app (lambda (store) (toggle-reply store (view-story v) (view-comments v) c)))))
    (rebuild-list app) (f::sync-controls app)
    (f::status app (if saved "Saved reply with parent context." "Removed saved reply."))))

(defun target (app)
  (let ((v (f::source app)))
    (or (if (eq :reader (view-focus v)) (selected v)
            (hn-story-list-selected (node app :hn-list)))
        (action-post app))))

(defun handoff (app kind)
  (let ((object (target app)))
    (ecase kind
      (:agent (shareable app) (agent:present-to-agent object :notify nil)
              (f::status app "Sent selection to Agent Desk."))
      (:inspect (%inspect-hn-object object)))))

(defun clip-markdown (story comment)
  ;; Render all remote text through Folio's inert Markdown escaping. Only
  ;; local labels, numeric IDs and HN permalinks become Markdown syntax.
  (when comment (f::required (eql (comment-story-id comment) (story-id story)) "Mismatched reply."))
  (with-output-to-string (out)
    (format out "---~%tags: [clipping, hacker-news]~%hn_id: ~D~%date: ~A~%---~%# "
            (story-id story) (hn-format-iso-date))
    (f::escape-markdown (f::safe-label (story-title story)) out)
    (format out "~%~%<~A>~%~%" (hn-story-hn-url story))
    (when (story-url story)
      (f::escape-markdown (f::safe-label (story-url story)) out)
      (terpri out))
    (flet ((quote-text (by text)
             (terpri out)
             (f::escape-markdown (f::safe-label by) out)
             (terpri out)
             (dolist (line (f::split text #\Newline))
               (write-string "> " out)
               (f::escape-markdown (f::safe-label line) out)
               (terpri out))))
      (quote-text (story-by story) (story-text story))
      (when comment
        (format out "~%## Selected reply~%~%<~A>~%" (hn-story-hn-url (comment-id comment)))
        (quote-text (comment-by comment) (comment-text comment))))))

(defun clip-preview (app)
  (shareable app)
  (let* ((s (action-post app)) (obj (target app)) (c (when (typep obj 'hn-comment) obj))
         (text (clip-markdown s c))
         (path (merge-pathnames (format nil "hn-~D-~8,'0X.md" (story-id s) (random #x100000000))
                                (resolve-hn-notes-directory))))
    (f::stop-request app)
    (f::prompt app "Clippings/HN" (list (f::text-block text :code)) "Write to Notes"
      (lambda ()
        (f::safely app
          (f::atomic-write path text :exclusive t)
          (f::draw-page app nil (f::before-prompt app))
          (when *hn-open-note-fn* (funcall *hn-open-note-fn* path s))
          (f::status app "Clipped to Notes." :ok))))))

(defun fold-comments (app &optional all)
  (let* ((v (f::source app)) (c (selected v)) (tree (node app :tree)))
    (when (and tree c)
      (if all
          (let ((collapse (some (lambda (item) (not (comment-collapsed-p item))) (view-comments v))))
            (dolist (item (view-comments v)) (setf (comment-collapsed-p item) collapse)))
          (setf (comment-collapsed-p c) (not (comment-collapsed-p c))))
      (hn-comment-tree-rebuild tree :keep-comment-id (comment-id c))
      (setf (view-selected v) (comment-id (hn-comment-tree-selected tree)))
      (f::source-sync v app)
      (focus-reader app))))

(defun ensure-visible (scroll y height)
  (let ((top (- y (ui-y scroll))) (limit (- (ui-h scroll) 12)))
    (when (or (< top 0) (> (+ top height) limit))
      (ui-scroll-to scroll :y (+ (ui-scroll-y scroll) top (- (floor limit 3)))))))

(defun move (app delta &optional top-level)
  (let* ((v (f::source app)) (tree (node app :tree)) (list (node app :hn-list)))
    (cond
      ((and tree (or top-level (eq (view-focus v) :reader)))
       (let* ((blocks (ctree-blocks tree))
              (i (loop for i = (+ delta (ctree-selected-index tree)) then (+ i delta)
                       while (< -1 i (length blocks))
                       when (or (not top-level) (zerop (cblk-depth (aref blocks i)))) return i)))
         (when i
           (focus-reader app)
           (hn-comment-tree-select-index tree i :notify t)
           (let ((block (aref blocks i)))
             (ensure-visible (node app :scroll) (+ (ui-y tree) (cblk-y-offset block))
                             (min 120 (cblk-height block)))))))
      (t
       (focus-list app)
       (let ((i (hn-story-list-select-index list (+ (s-list-selected-index list) delta))))
         (when i
           (setf (view-highlighted v) (item-id (hn-story-list-selected list)))
           (ensure-visible (node app :source-scroll) (+ (ui-y list) (* i (row-height))) (row-height))))))))

(defmethod f::source-key ((v view) app ks)
  (let ((list-p (eq :list (view-focus v))))
    (case ks
      (47 (focus-list app) (f::focus app :search))
      ((49 50 51 52 53 54) (open-feed app (nth (- ks 49) '(:top :best :new :ask :show :saved))))
      ((104 #xff51) (focus-list app))
      ((108 #xff53) (focus-reader app))
      (#xff09 (if list-p (focus-reader app) (focus-list app)))
      ((106 #xff54) (move app 1))
      ((107 #xff52) (move app -1))
      ((110 112) (move app (if (= ks 110) 1 -1) t))
      ((#xff0d 32)
       (when (typep (ui-focused-node (ui-app-root app)) 'ui-button)
         (return-from f::source-key nil))
       (if list-p (let ((post (hn-story-list-selected (node app :hn-list))))
                    (when post (open-post app post)))
           (fold-comments app)))
      (122 (unless list-p (fold-comments app)))
      (90 (unless list-p (fold-comments app t)))
      (115 (f::toggle-list app))
      (102 (cond (list-p (toggle-boost app))
                 ((eq :story (view-mode v))
                  (f::draw-page app t (f::offset app))
                  (f::status app (if (f::hints app) "Type a link number and press Enter." "No links on this page.")))))
      (111 (browser app))
      (79 (browser app t))
      (98 (save-post app))
      (99 (clip-preview app))
      (97 (handoff app :agent))
      (105 (handoff app :inspect))
      (114 (if (and list-p (view-story v))
               (open-feed app (view-feed v) :query (view-query v))
               (f::source-refresh v app)))
      (otherwise (return-from f::source-key nil)))
    t))

(defun saved-buttons (app)
  (flet ((open-saved (feed)
           (let ((last (gethash :last-hn (f::source-data app))))
             (f::safely app
               (open-feed app feed :backend (when last (view-backend (f::location-source last))))))))
    (ui-row :padding 0
      (ui-btn "Stories" (lambda () (open-saved :saved)) :weight 1 :id :hn-saved)
      (ui-btn "Replies" (lambda () (open-saved :replies)) :weight 1 :id :hn-replies))))

(f::register-source :hacker-news "Hacker News" #'resume-hn :saved #'saved-buttons)

(defun open-hacker-news (&key backend (feed :top))
  "Open or focus Folio at Hacker News FEED, optionally using BACKEND."
  (let ((w (invoke-command 'f:open-smallweb nil)))
    (when w
      (let* ((app (win:native-window-app w)) (v (f::source app)) (requested (or backend *hn-backend*)))
        (unless (and (view-p v) (eq feed (view-feed v))
                     (or (null requested) (eq requested (view-backend v))))
          (f::safely app (open-feed app feed :backend requested)))))
    w))

(define-command generix.front-panel::open-hacker-news ((object presentation-object)) ()
  "Open Hacker News in Folio."
  (declare (ignore object))
  (open-hacker-news))

(defun check-source ()
  "Exercise a Folio discussion and saved reply without disk or network access."
  (let* ((backend (make-instance 'mock-hn-backend))
         (story (first (hn-fetch-feed backend :top :limit 1)))
         (op (make-operation :kind :thread :backend backend :subject story))
         (thread (f::result-data (f::transaction (make-instance 'adapter) (f::make-request :kind op))))
         (comments (discussion-comments thread))
         (store (make-store)))
    (assert (assoc :hacker-news f::*sources*))
    (toggle-reply store story comments (first comments))
    (assert (eql (comment-id (first comments))
                 (saved-reply-id (first (store-replies (restore-records (records store)))))))))
