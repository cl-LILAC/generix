(in-package #:generix.folio-hn)

(declaim (ftype function open-post open-feed show-mode toggle-boost save-post save-comment
                fold-comments clip-preview browser handoff action-post))

(defun node (app id) (f::widget app id))
(defun store-key (network)
  (ecase network (:hn :hn-store) (:lobsters :lobsters-store) (:lemmy :lemmy-store) (:mastodon :mastodon-store)))

(defun data (app &optional (network (network-id (f::source app))))
  (let ((key (store-key network)))
    (or (gethash key (f::source-data app))
        (setf (gethash key (f::source-data app)) (load-store network)))))

(defun update-data (app fn)
  ;; Serialize on the desktop thread. Base each edit on the committed state
  ;; so a second Folio window cannot overwrite a save from the first.
  (let* ((network (network-id (f::source app)))
         (fresh (load-store network)) (answer (funcall fn fresh)))
    (setf (gethash (store-key network) (f::source-data app)) (commit-store fresh network))
    answer))

(defun article-url (story)
  ;; Only validated web links may enter Folio's general-purpose link handler.
  (let ((url (story-url story)))
    (let ((scheme (and url (ignore-errors (f::endpoint url)))))
      (when (member scheme '("http" "https") :test #'equal)
        (f::cat scheme (subseq url (length scheme)))))))

(defun stories (v app)
  (let* ((state (store-state (data app)))
         (posts (case (view-feed v)
                  (:saved (hn-saved-stories-list state))
                  (:replies (mapcar #'reply-story (store-replies (data app))))
                  (t (view-posts v)))))
    (if (eq :replies (view-feed v)) posts
        (progn
          (dolist (s posts)
            (hn-decorate-story-with-state state s))
          (if (or (not (eq (network-id v) :hn)) (eq :saved (view-feed v))) posts
              (hn-apply-filters posts :boosted-only-p (view-boosted v)))))))

(defun rebuild-list (app)
  (let* ((v (f::source app)) (list (node app :hn-list)) (posts (stories v app)))
    (index-view app v posts)
    (hn-story-list-rebuild-cache list posts :keep-story-id (view-highlighted v)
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
    (find (view-selected v) (view-comments v) :key #'comment-id :test #'equal)))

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

(defun view-page (v)
  (typecase v (mastodon-view (length (mastodon-view-cursors v)))
              (lemmy-view (lemmy-view-page v)) (lobsters-view (lobsters-view-page v)) (t 1)))

(defun page-buttons (app v)
  (let ((page (view-page v)))
    (flet ((go-to (n)
             (f::safely app (open-feed app (view-feed v) :query (view-query v) :page n))))
      (ui-row :padding 0
        (ui-btn "Prev" (lambda () (go-to (1- page))) :id :prev-page :weight 1)
        (ui-lbl (format nil "Page ~D" page) :align :center :weight 1)
        (ui-btn "Next" (lambda () (go-to (1+ page))) :id :next-page :weight 1)))))

(defmethod f::source-install ((v view) app)
  (setf (gethash (last-key (network-id v)) (f::source-data app)) (f::current app)
        (gethash :selected (f::source-data app)) (if (eq (network-id v) :hn) :hacker-news (network-id v)))
  (flet ((choose (feed) (f::safely app (open-feed app feed)))
         (submit (n)
           (let ((q (f::trim (ui-value n))))
             (f::safely app
               (if (lobsters-p v)
                   (open-feed app (if (plusp (length q)) :tag :hottest) :query (string-downcase q))
                   (open-feed app (if (plusp (length q)) :search :top) :query q))))))
    (ui-rebuild-children (node app :source-list)
      (remove nil (append
       (cond ((mastodon-view-p v) (mastodon-controls app v))
             ((lemmy-view-p v) (lemmy-controls app v))
             (t (list
        (make-instance 'ui-segmented-bar :id :feeds :value (view-feed v)
          :options (if (lobsters-p v) '((:hottest "Hottest") (:newest "Newest") (:active "Active"))
                       '((:top "Top") (:new "New") (:best "Best") (:ask "Ask") (:show "Show") (:jobs "Jobs")))
          :on-change (lambda (n feed) (declare (ignore n)) (choose feed)))
        (ui-row :padding 0
          (make-instance 'ui-text-input :id :search :weight 1 :min-w 32 :value (view-query v)
                         :action #'submit :tooltip (if (lobsters-p v) "Enter one Lobsters tag, such as lisp"
                                                       "Search Hacker News with Enter"))
          (ui-btn (if (lobsters-p v) "Tag" "Search") (lambda () (submit (node app :search))) :id :search-hn))
        (when (and (lobsters-p v) (not (member (view-feed v) '(:saved :replies))))
          (page-buttons app v)))))
       (list
        (make-instance 'f::reading-scroll :id :source-scroll :auto-hide-p t :weight 1 :shrink-p t
          :well-p t :children
          (list (make-instance 'hn-story-list :id :hn-list :min-w 100
                  :on-select (lambda (story) (f::safely app (open-post app story))))))
        (ui-row :padding 0
          (when (eq (network-id v) :hn)
            (ui-btn "Boosted" (lambda () (toggle-boost app)) :id :boost :weight 1
                  :active-fn (lambda () (view-boosted v))))
          (ui-btn "Saved" (lambda () (choose :saved)) :id :saved-stories :weight 1
                  :active-fn (lambda () (eq (view-feed v) :saved)))
          (ui-btn "Replies" (lambda () (choose :replies)) :id :saved-replies :weight 1
                  :active-fn (lambda () (eq (view-feed v) :replies)))))))))
  (ui-rebuild-children (node app :source-actions) (toolbar app v))
  (setf (f::jump (node app :source-scroll)) (f::location-list-y (f::current app)))
  (rebuild-list app)
  (f::status app (if (view-excerpt v) "Saved reply · parent context" (network-name v))))

(defmethod f::source-sync ((v view) app)
  (let* ((s (view-story v)) (c (selected v)) (ok (and s (not (hidden-story-p v)) (not (f::modal-p app))))
         (store (data app)) (state (store-state store)) (online (not (f::offline-p app))))
    (setf (ui-value (node app :address))
          (cond (s (permalink s))
                ((and (or (lemmy-view-p v) (mastodon-view-p v)) (f::nonempty (browsing-instance v)))
                 (format nil "~A  /  ~A  /  ~A" (network-name v) (browsing-instance v) (string-capitalize (view-feed v))))
                (t (format nil "~A  /  ~A" (network-name v) (string-capitalize (view-feed v)))))
          (ui-enabled-p (node app :mode)) (not (null ok))
          (ui-enabled-p (node app :feeds)) online
          (ui-enabled-p (node app :search-hn)) online
          (ui-label-text (node app :save-post))
          (if (and s (hn-story-saved-in-state-p state (story-id s))) "Unsave" "Save"))
    (when (or (lemmy-view-p v) (mastodon-view-p v)) (sync-inbox-controls app v))
    (when (lemmy-view-p v) (setf (ui-enabled-p (node app :lemmy-sort)) online))
    (when (mastodon-view-p v) (sync-mastodon-controls app c))
    (when (node app :boost)
      (setf (ui-enabled-p (node app :boost)) (not (member (view-feed v) '(:saved :replies)))))
    (when (node app :prev-page)
      (setf (ui-enabled-p (node app :prev-page)) (and online (> (view-page v) 1))
            (ui-enabled-p (node app :next-page)) (and online (< (view-page v) +last-page+)
              (typecase v (mastodon-view (not (null (mastodon-view-more v))))
                          (lemmy-view (lemmy-view-more v)) (t (view-posts v))))))
    (dolist (id '(:save-post :clip-post :agent :inspect-post))
      (setf (ui-enabled-p (node app id)) (and ok (or (eq id :inspect-post) (not (view-restricted v))))))
    (dolist (id '(:submitter :profile :default-browser :thread-browser :bridge :browse-account))
      (when (node app id) (setf (ui-enabled-p (node app id)) online)))
    (when (node app :save-comment)
      (setf (ui-enabled-p (node app :save-comment)) (and c (not (typep c 'unavailable-parent)) (not (view-restricted v)))
            (ui-label-text (node app :save-comment))
            (if (and c (find (comment-id c) (store-replies store) :key #'saved-reply-id :test #'equal))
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
  (let ((doc (make-instance 'f::document :id (namespaced (story-id s)) :url (permalink s)
               :source (network-name (f::source app)) :title (story-title s)
               :date (format nil "~A~@[ · ~A~] · ~D pts" (story-by s) (f::nonempty (hn-format-age (story-time s))) (story-score s))
               :blocks (append
                         (if (f::nonempty (story-text s))
                             (loop for p in (f::split (story-text s) #\Newline)
                                   when (f::nonempty p) collect (list :body p))
                             '((:caption "No article text was included with this submission.")))
                         (let ((url (article-url s))) (when url (list (list :body url url))))))))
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

(defun open-account-browser (app url)
  (if f::*open-browser* (f::open-browser app url)
      (multiple-value-bind (ok message) (%open-url-in-browser url :target :account)
        (f::status app message (unless ok :warn)))))
(setf f::*account-browser* #'open-account-browser)

(defvar *hn-notes-directory* nil
  "Optional override for Hacker News SilverBullet clippings directory.
When NIL, uses <generix.workbench:*notes-dir*>/Clippings/HN/ or ~/Documents/SilverBulletAiMemory/Clippings/HN/.")

(defvar *hn-open-note-fn* nil
  "Optional hook (PATH STORY) called after clipping a story to SilverBullet Notes.")

(defun resolve-hn-notes-directory ()
  (if *hn-notes-directory*
      (uiop:ensure-directory-pathname *hn-notes-directory*)
      (f::clipping-directory "Clippings/HN/")))

(defun browser (app &optional thread bridge)
  (let* ((s (action-post app))
         (url (if (and (not thread) (story-url s)) (article-url s) (permalink s))))
    (f::required (not (f::offline-p app)) "Offline · browser disabled")
    (f::required (and url (f::web-p url) (f::endpoint url)) "Invalid web URL.")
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
                               (funcall fn))) :id id :weight (if (and (eq :discussion (view-mode v)) (not (hidden-story-p v))) 1 0))))
      (cond
        ((not s)
         (f::article-column
          (list (f::text-block (network-name v) :title)
                (f::text-block (case (view-feed v)
                                 (:saved "Saved submissions are available offline. Save individual replies separately.")
                                 (:replies "Each saved reply includes the chain of comments leading to it.")
                                 (:community
                                  (cond ((equal "" (lemmy-view-instance v))
                                         "Enter a server such as lemmy.world. Type a community such as technology or !technology@lemmy.world and press Go. Choose Local or All to browse without adding anything to Inbox.")
                                        ((view-posts v) "Select a post to read. Add to Inbox keeps this community locally. Refresh with r.")
                                        (t "Public communities only. Folio supports Lemmy 0.19 (API v3).")))
                                 (t "Select a story to open its discussion. Use j and k to browse the list and Enter to read."))))))
        ((hidden-story-p v)
         (f::article-column
          (list (f::text-block (lemmy-header s) :section)
                (f::text-block "Sensitive content" :title)
                (f::text-block "This post or its community is marked NSFW. The story and replies are hidden.")
                (button "Show content"
                  (lambda ()
                    (setf (lemmy-view-revealed v) t)
                    (show-mode app (view-mode v))) :reveal-post))))
        ((eq (view-mode v) :story)
         (f::article-column
          (append (let ((feed (matched-entry app v)))
                    (if feed (f::article-nodes app feed hinting) (article app s hinting)))
                  (list (button "Open in default browser" (lambda () (browser app)) :default-browser)))))
        ((eq (view-mode v) :source)
         (f::article-column
          (remove nil (list (match-control app v)
                (f::text-block (if (lemmy-view-p v) (lemmy-header s) "SUBMISSION") :section)
                (when (lemmy-view-p v) (f::text-block (f::cat "Local copy   " (local-post-url s)) :caption))
                (f::text-block (story-title s) (if (f::narrow-p (node app :panel)) :heading :title))
                (f::text-block (permalink s))
                (button (case (network-id v) (:lemmy "Open original discussion") (:lobsters "Open Lobsters discussion") (t "Open HN discussion")) (lambda () (browser app t)) :thread-browser)
                (f::text-block "ARTICLE" :section)
                (f::text-block (or (story-url s) (f::cat "Self-post on " (network-name v))))
                (button "Default browser" (lambda () (browser app)) :default-browser)
                (button "Firefox / Nyxt / copy" (lambda () (browser app nil t)) :bridge)))))
        (t
         ;; The tree already draws its own inset and indentation guides.
         (ui-col :id :article :padding 0 :gap 0
          (ui-col :padding 10 :gap 10
           (f::text-block (if (lemmy-view-p v) (lemmy-header s)
                             (format nil "~A    /    ~A~@[    ~{#~A~^ ~}~]"
                                 (string-upcase (network-name v)) (or (f::nonempty (story-domain s)) "Self-post")
                                 (when (lobsters-p v) (story-tags s)))) :section)
           (f::text-block (story-title s) (if (f::narrow-p (node app :panel)) :heading :title))
           (f::text-block (format nil "~A~@[   ·   ~A~]   ·   ~D point~:P   ·   ~D comment~:P"
                                  (story-by s) (f::nonempty (hn-format-age (story-time s))) (story-score s)
                                  (story-descendants s)) :caption)
           (ui-toolbar :padding 0
             (when (eq (network-id v) :hn)
               (button "Submitter" (lambda () (request app :user (story-by s))) :submitter))
             (when (and comments (eq (network-id v) :hn)) (button "Profile" (lambda () (request app :commenter (selected v))) :profile))
             (when comments (button "Fold all" (lambda () (fold-comments app t))))
             (button "Save reply" (lambda () (save-comment app)) :save-comment))
           (f::text-block
             (cond ((view-excerpt v) "Saved reply and parent context")
                   ((not (view-loaded v)) "No replies loaded")
                   ((< (reply-count comments) (story-descendants s))
                    (format nil "~D of ~D comments loaded" (reply-count comments) (story-descendants s)))
                   ((null comments) "No replies yet")
                   (t "Discussion")) :caption)
           (when (sensitive-p s)
             (button "Hide content" (lambda () (hide-sensitive app v)) :hide-post))
           (when (member (network-id v) '(:hn :lobsters))
             (button "Reply in browser" (lambda () (browser app t)) :reply-browser))
           (when (and (story-url s) (f::preview-url-p (story-url s)))
             (f::preview-nodes app (story-url s) :supplied (story-preview s)))
           (unless comments (f::text-block (story-text s))))
          (when comments (tree app v))))))))

(defun show-mode (app mode)
  (let ((v (f::source app)))
    (setf (getf (view-positions v) (view-mode v)) (f::offset app)
          (view-mode v) mode (ui-value (node app :mode)) mode)
    (f::draw-page app nil (getf (view-positions v) mode 0))
    (focus-reader app)
    (when (and (view-story v) (not (hidden-story-p v)) (eq mode :discussion) (not (view-loaded v)) (not (f::active app)) (not (f::offline-p app)))
      (request app :thread (view-story v)))))

(defun open-feed (app feed &key backend (query "") (page 1))
  (let* ((old (f::source app))
         (backend (or backend (and (view-p old) (view-backend old)) *hn-backend*
                      (make-instance 'firebase-hn-backend)))
         (lobsters (typep backend 'lobsters-backend))
         (local (member feed '(:saved :replies))))
    (when (typep backend 'mastodon-backend)
      (let* ((last (gethash :last-mastodon (f::source-data app)))
             (v (and last (f::location-source last))))
        (return-from open-feed
          (open-mastodon app backend feed :host (if v (browsing-instance v) "")
                         :query (if v (view-query v) "")
                         :cursors (if (and v (not local)) (mastodon-view-cursors v) '(nil))))))
    (when (typep backend 'lemmy-backend)
      (let* ((last (gethash :last-lemmy (f::source-data app)))
             (v (and last (f::location-source last))))
        (return-from open-feed
          (open-lemmy app backend feed :host (if v (lemmy-view-instance v) "")
                       :query (if v (view-query v) "") :sort (if v (lemmy-view-sort v) :hot) :page page))))
    (unless local
      (if lobsters (lobsters-list-url feed query page)
          (f::required (member feed '(:top :best :new :ask :show :jobs :search)) "Unknown HN list.")))
    (f::required (<= (length query) 512) "Search is too long.")
    (data app (if lobsters :lobsters :hn))
    (f::visit app nil :source
      (if lobsters
          (make-lobsters-view :backend backend :feed feed :query query :page page)
          (make-view :backend backend :feed feed :query query
                     :boosted (and (view-p old) (not local) (view-boosted old)))))
    (focus-list app)
    (unless local
      (if (f::offline-p app)
          (f::status app "Offline · open Saved or Replies")
          (if (eq feed :search) (request app :search query) (request app :feed feed))))))

(defun new-backend (network)
  (ecase network (:hn (or *hn-backend* (make-instance 'firebase-hn-backend)))
                 (:mastodon (make-instance 'mastodon-backend))
                 (:lobsters (make-instance 'lobsters-backend)) (:lemmy (make-instance 'lemmy-backend))))

(defun resume-network (app network)
  (let ((loc (gethash (last-key network) (f::source-data app))))
    (cond ((and loc (eq loc (f::current app)))
           (setf (f::rail (node app :panel)) :auto)
           (focus-list app))
          (loc (f::visit app nil :source (f::location-source loc) :restore loc :position (f::location-offset loc)))
          ((eq network :mastodon) (open-mastodon app (new-backend network) :local :initial t))
          ((eq network :lemmy) (open-lemmy app (new-backend network) :community :initial t))
          (t (open-feed app (cond ((f::offline-p app) :saved) ((eq network :lobsters) :hottest) (t :top))
                        :backend (new-backend network))))))

(defun resume-hn (app) (resume-network app :hn))
(defun resume-lobsters (app) (resume-network app :lobsters))
(defun resume-mastodon (app) (resume-network app :mastodon))
(defun resume-lemmy (app) (resume-network app :lemmy))

(defun open-post (app story &key from)
  (let* ((v (if from (f::location-source from) (f::source app))) (id (item-id story))
         (reply (when (eq (view-feed v) :replies)
                  (f::required (find id (store-replies (data app)) :key #'saved-reply-id :test #'equal)
                               "Saved reply is no longer available.")))
         (s (if reply (reply-story reply) story))
         (local (or reply (eq (view-feed v) :saved) (f::offline-p app))))
    (unless from (setf (view-highlighted v) id))
    (when (and (not from) (view-story v) (equal (story-id (view-story v)) (story-id s))
               (or (not reply) (eq reply (view-excerpt v)))
               (or (view-loaded v) (and (view-detail-token v) (f::active app))))
      (show-mode app :discussion)
      (return-from open-post))
    (let ((next (apply (typecase v (mastodon-view #'make-mastodon-view)
                                    (lemmy-view #'make-lemmy-view) (lobsters-view #'make-lobsters-view)
                                    (t #'make-view))
                           :backend (view-backend v) :feed (view-feed v) :query (view-query v)
                           :boosted (view-boosted v) :posts (view-posts v) :highlighted id
                           :list-restricted (view-list-restricted v) :restricted (view-list-restricted v)
                           :story s :mode (if (and local (not reply) (not (mastodon-view-p v))) :story :discussion)
                           :excerpt reply :selected (when reply id) :loaded (not (null reply))
                           :comments (when reply (mapcar #'%copy-comment (reply-chain reply)))
                           :focus :reader
                           (typecase v
                             (mastodon-view (list :instance (browsing-instance v)
                                                  :more (mastodon-view-more v) :verified (mastodon-view-verified v)
                                                  :cursors (mastodon-view-cursors v)))
                             (lobsters-view (list :page (view-page v)))
                             (lemmy-view (list :instance (lemmy-view-instance v) :sort (lemmy-view-sort v)
                                               :more (lemmy-view-more v) :verified (lemmy-view-verified v)
                                               :page (view-page v))))))
          (y (if from (f::location-list-y from) (ui-scroll-y (node app :source-scroll)))))
      (f::visit app nil :source next)
      (setf (f::jump (node app :source-scroll)) y)
      (focus-reader app)
      (cond ((hidden-story-p next) (f::status app "Hidden until you choose Show content."))
            ((not local) (request app :thread s))
            ((and (or (mastodon-view-p next) (lemmy-view-p next)) (not (view-restricted next)))
             (update-data app (lambda (store) (hn-mark-story-read (store-state store) s)))
             (rebuild-list app))))))

(defmethod f::source-refresh ((v view) app)
  (cond ((hidden-story-p v) (f::status app "Reveal this post before loading replies."))
        ((view-story v) (request app :thread (view-story v)))
        ((member (view-feed v) '(:saved :replies)) (rebuild-list app))
        ((or (mastodon-view-p v) (lemmy-view-p v)) (open-feed app (view-feed v) :page (view-page v)))
        ((eq :search (view-feed v)) (request app :search (view-query v)))
        (t (request app :feed (view-feed v)))))

(defmethod f::source-deliver ((v view) app op result)
  (when (and (not (f::closed-p app)) (not (f::offline-p app))
             (eq v (f::source app)) (current-operation-p v op))
    (if (member (operation-kind op) '(:feed :search))
        (setf (view-list-token v) nil) (setf (view-detail-token v) nil))
    (when (eq (f::result-status result) :error)
      (when (mastodon-view-p v)
        (setf (mastodon-view-message v) (f::result-meta result))
        (f::draw-page app nil (f::offset app))
        (if (eq :reader (view-focus v)) (focus-reader app) (focus-list app)))
      (f::status app (f::result-meta result) :warn)
      (return-from f::source-deliver))
    (let ((body (f::result-data result)))
      (etypecase body
        (listing
         (setf (view-posts v) (listing-stories body) (view-list-restricted v) (f::result-no-store result))
         (when (or (lemmy-listing-p body) (mastodon-listing-p body))
           (if (mastodon-listing-p body)
               (setf (mastodon-view-verified v) t (mastodon-view-more v) (mastodon-listing-more body)
                     (mastodon-view-message v) nil)
               (setf (lemmy-view-verified v) t (lemmy-view-more v) (lemmy-listing-more body)))
           (when (and (not (view-list-restricted v)) (find-community v (communities app (network-id v))))
             (update-communities app v :refresh))
           (f::draw-page app)
           (when (eq (view-focus v) :list) (focus-list app)))
         (rebuild-list app)
         (f::sync-controls app)
         (f::status app (format nil (if (mastodon-view-p v) "~A · ~D post~:P" "~A · ~D stor~:@P")
                                (network-name v) (length (s-list-rows (node app :hn-list))))))
        (discussion
         (let* ((s (discussion-story body)) (comments (discussion-comments body))
                (old (view-comments v)) (y (f::offset app)))
           (f::required (equal (story-id s) (story-id (view-story v))) "Mismatched discussion.")
           (dolist (c comments)
             (let ((previous (find (comment-id c) old :key #'comment-id :test #'equal)))
               (when previous (setf (comment-collapsed-p c) (comment-collapsed-p previous)))))
           (when (mastodon-discussion-p body)
             (unless (equal (content-warning (view-story v)) (content-warning s))
               (setf (mastodon-view-revealed v) nil))
             (setf (mastodon-view-incomplete v) (mastodon-discussion-unavailable body)
                   (mastodon-view-message v) nil))
           (setf (view-story v) s (view-comments v) comments (view-loaded v) (not (hidden-story-p v)) (view-excerpt v) nil
                 (view-restricted v) (or (view-list-restricted v) (f::result-no-store result)))
           (index-view app v nil)
           (f::draw-page app nil y)
           (if (eq (view-focus v) :reader) (focus-reader app) (focus-list app))
           (f::status app (format nil "~A · ~D repl~:@P loaded" (network-name v) (reply-count comments)))
           (unless (or (hidden-story-p v) (view-restricted v))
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
  (let* ((v (f::source app))
         (item (if (eq (view-focus v) :list) (hn-story-list-selected (node app :hn-list)) (view-story v)))
         (s (if (typep item 'hn-comment)
                (reply-story (find (comment-id item) (store-replies (data app)) :key #'saved-reply-id :test #'equal))
                item)))
    (f::required s "Select a story first.")
    (when (sensitive-p s)
      (f::required (and (eq :reader (view-focus v)) (revealed-p v)) "Reveal this post first."))
    s))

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
         (saved (progn
                  (f::required (not (typep c 'unavailable-parent)) "This parent was not loaded.")
                  (update-data app (lambda (store) (toggle-reply store (view-story v) (view-comments v) c))))))
    (rebuild-list app) (f::sync-controls app)
    (f::status app (if saved "Saved reply with parent context." "Removed saved reply."))))

(defun target (app)
  (let ((v (f::source app)))
    (or (if (eq :reader (view-focus v)) (selected v)
            (hn-story-list-selected (node app :hn-list)))
        (action-post app))))

(defun handoff (app kind)
  (action-post app)
  (let ((object (target app)))
    (ecase kind
      (:agent (shareable app) (agent:present-to-agent object :notify nil)
              (f::status app "Sent selection to Agent Desk."))
      (:inspect (f::inspect-presentation object)))))

(defun clip-markdown (story comment)
  ;; Render all remote text through Folio's inert Markdown escaping. Only
  ;; local labels, validated IDs and network permalinks become Markdown syntax.
  (when comment (f::required (equal (comment-story-id comment) (story-id story)) "Mismatched reply."))
  (with-output-to-string (out)
    (format out (typecase story
                  (mastodon-story "---~%tags: [clipping, mastodon]~%mastodon_id: ~A~%date: ~A~%---~%# ")
                  (lemmy-story "---~%tags: [clipping, lemmy]~%lemmy_id: ~A~%date: ~A~%---~%# ")
                  (lobster-story "---~%tags: [clipping, lobsters]~%lobsters_id: ~A~%date: ~A~%---~%# ")
                  (t "---~%tags: [clipping, hacker-news]~%hn_id: ~D~%date: ~A~%---~%# "))
            (story-id story) (hn-format-iso-date))
    (f::escape-markdown (f::safe-label (story-title story)) out)
    (format out "~%~%<~A>~%~%" (permalink story))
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
      (unless (and (typep story 'mastodon-story) (sensitive-p story))
        (quote-text (story-by story) (story-text story)))
      (when comment
        (format out "~%## Selected reply~%~%<~A>~%" (permalink comment))
        (quote-text (comment-by comment) (reply-preview comment))))))

(defun clip-preview (app)
  (shareable app)
  (let* ((s (action-post app)) (obj (target app)) (c (when (typep obj 'hn-comment) obj))
         (text (clip-markdown s c))
         (network (network-id (f::source app)))
         (dir (ecase network (:hn "Clippings/HN") (:lobsters "Clippings/Lobsters") (:lemmy "Clippings/Lemmy")
                              (:mastodon "Clippings/Mastodon")))
         (number (ecase network (:hn (story-id s)) (:lobsters (subseq (story-id s) 2))
                                ((:lemmy :mastodon) (local-number (story-id s)))))
         (path (merge-pathnames (format nil "~(~A~)-~A-~8,'0X.md" network number (random #x100000000))
                                (if (eq network :hn) (resolve-hn-notes-directory)
                                    (f::clipping-directory (f::cat dir "/"))))))
    (f::stop-request app)
    (f::prompt app dir (list (f::text-block text :code)) "Write to Notes"
      (lambda ()
        (f::safely app
          (f::atomic-write path text :exclusive t)
          (f::draw-page app nil (f::before-prompt app))
          (when (and (eq network :hn) *hn-open-note-fn*) (funcall *hn-open-note-fn* path s))
          (f::status app "Clipped to Notes." :ok))))))

(defun fold-comments (app &optional all)
  (let* ((v (f::source app)) (c (selected v)) (tree (node app :tree)))
    (when (and tree c)
      (if all
          (let ((collapse (some (lambda (item) (not (comment-collapsed-p item))) (view-comments v))))
            (dolist (item (view-comments v)) (setf (comment-collapsed-p item) collapse)))
          (setf (comment-collapsed-p c) (not (comment-collapsed-p c))))
      (refresh-folds tree c)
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
      ((49 50 51 52 53 54)
       (let ((feed (nth (- ks 49) (case (network-id v)
                                    (:mastodon '(:local :federated :account :tag :saved :replies))
                                    (:lemmy '(:community :local :all :saved :replies))
                                    (:lobsters '(:hottest :newest :active :saved :replies))
                                    (:hn '(:top :best :new :ask :show :saved))))))
         (when feed
           (cond ((member feed '(:saved :replies)) (open-feed app feed))
                 ((mastodon-view-p v) (browse-mastodon app v feed))
                 ((lemmy-view-p v) (browse-lemmy app v feed))
                 (t (open-feed app feed))))))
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
      (102 (cond (list-p (when (eq (network-id v) :hn) (toggle-boost app)))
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
               (open-feed app (view-feed v) :query (view-query v)
                          :page (view-page v))
               (f::source-refresh v app)))
      (otherwise (return-from f::source-key nil)))
    t))

(defun saved-buttons (app &optional (network :hn))
  (flet ((open-saved (feed)
           (let ((last (gethash (last-key network) (f::source-data app))))
             (f::safely app
               (open-feed app feed :backend
                          (if last (view-backend (f::location-source last)) (new-backend network)))))))
    (ui-row :padding 0
      (ui-btn "Stories" (lambda () (open-saved :saved)) :weight 1
              :id (ecase network (:mastodon :mastodon-saved) (:lemmy :lemmy-saved) (:lobsters :lobsters-saved) (:hn :hn-saved)))
      (ui-btn "Replies" (lambda () (open-saved :replies)) :weight 1
              :id (ecase network (:mastodon :mastodon-replies) (:lemmy :lemmy-replies) (:lobsters :lobsters-replies) (:hn :hn-replies))))))

(f::register-source :mastodon "Mastodon" #'resume-mastodon
                    :saved (lambda (app) (saved-buttons app :mastodon)) :inbox #'mastodon-inbox)
(f::register-source :lemmy "Lemmy" #'resume-lemmy
                    :saved (lambda (app) (saved-buttons app :lemmy)) :inbox #'lemmy-inbox)
(f::register-source :lobsters "Lobsters" #'resume-lobsters :saved (lambda (app) (saved-buttons app :lobsters)))
(f::register-source :hacker-news "Hacker News" #'resume-hn :saved #'saved-buttons)

(defun open-hacker-news (&key backend (feed :top))
  "Open or focus Folio at Hacker News FEED, optionally using BACKEND."
  (let ((w (invoke-command 'f:open-smallweb nil)))
    (when w
      (let* ((app (win:native-window-app w)) (v (f::source app)) (requested (or backend *hn-backend*)))
        (unless (and (view-p v) (eq (network-id v) :hn) (eq feed (view-feed v))
                     (or (null requested) (eq requested (view-backend v))))
          (f::safely app
            (open-feed app feed :backend
              (or requested (when (not (eq (network-id v) :hn)) (make-instance 'firebase-hn-backend))))))))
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
    (assert (assoc :lobsters f::*sources*))
    (assert (assoc :mastodon f::*sources*))
    (let* ((post (mastodon-post (json:parse-json
                   "{\"id\":\"42\",\"visibility\":\"public\",\"account\":{\"acct\":\"fern\"},\"content\":\"<p>Text</p>\",\"url\":\"https://example.org/@fern/42\",\"favourites_count\":1,\"replies_count\":0}")
                   "example.org" :local))
           (saved (unpack-story (pack-story post))))
      (assert (equal "mastodon/example.org/42" (story-id saved)))
      (assert (equal "fern@example.org" (story-by saved))))
    (assert (assoc :lemmy f::*sources*))
    (assert (equal "lemmy/example.org/post/42" (native-id (lemmy-id "example.org" "post" 42))))
    (assert (equal (article-key "HTTPS://Example.org:443/a#b") "https://example.org/a#b"))
    (let ((post (lobsters-story (json:parse-json
                  "{\"short_id\":\"abc123\",\"score\":2,\"title\":\"Test\",\"comment_count\":0,\"tags\":[\"c++\"]}")
                  :hottest)))
      (assert (equal (permalink (unpack-story (pack-story post))) "https://lobste.rs/s/abc123")))
    (toggle-reply store story comments (first comments))
    (assert (eql (comment-id (first comments))
                 (saved-reply-id (first (store-replies (restore-records (records store)))))))))
