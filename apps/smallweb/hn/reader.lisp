(in-package #:generix.folio-hn)

(declaim (ftype function open-post open-feed show-mode toggle-boost save-post save-comment load-more
                fold-comments clip-preview browser handoff action-post choose-feed run-reply-action))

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

(defun local-feed-p (v) (member (view-feed v) '(:saved :replies)))
(defun federated-p (v) (or (lemmy-view-p v) (mastodon-view-p v)))

;;; Listings grow in place. The next part is requested only from the last row or with m.
(defun more-p (v)
  (and (view-more v) (not (local-feed-p v))
       (< (typecase v (mastodon-view (length (mastodon-view-cursors v)))
                      (lemmy-view (lemmy-view-page v)) (lobsters-view (lobsters-view-page v)) (t +last-page+))
          +last-page+)))

(defun sentence (text) (f::cat (string-right-trim " ." text) "."))
(defun list-note (app v count)
  "Say why the list is empty, or how to start. Return NIL when the posts speak for themselves."
  (cond ((view-message v) (f::cat (sentence (view-message v)) " Press r to try again."))
        ((view-list-token v) (when (zerop count) "Loading posts..."))
        ((plusp count) nil)
        ((eq :saved (view-feed v)) "No saved posts. Open a post and press b to keep a copy for reading offline.")
        ((eq :replies (view-feed v)) "No saved replies. Select a reply and press B to keep it with the replies leading to it.")
        ((and (federated-p v) (equal "" (browsing-instance v)))
         (if (lemmy-view-p v)
             "Type a server in the address field to browse it, for example lemmy.world. Or type a community, for example !technology@lemmy.world."
             "Type a server in the address field to browse it, for example mastodon.social. Or type an account, for example @user@server, or a tag such as #lisp. Some servers require login for public timelines."))
        ((f::offline-p app) "Offline. Open Saved posts or Saved replies from the Show menu.")
        ((and (view-boosted v) (view-posts v)) "No boosted stories in this list.")
        (t "No posts here. Press r to check again.")))

(defun refresh-tail (app v)
  "Update what follows the last row: a note, or the button that loads more."
  (let ((tail (node app :list-tail)) (count (length (s-list-rows (node app :hn-list)))))
    (when tail
      (let ((note (list-note app v count)))
        (ui-rebuild-children tail
          (remove nil
            (list (when note
                    (ui-col :id :list-note :padding 14 :gap 0
                      (f::text-block note (if (view-message v) :warning :body))))
                  (when (more-p v)
                    (f::quiet (if (view-list-token v) "Loading..."
                                  (format nil "Load ~D more" (if (mastodon-view-p v) 20 25)))
                              (lambda () (f::safely app (load-more app)))
                              :id :load-more :note "m" :indent 6 :row-p :fill :role :accent))))))
      (setf (ui-label-text (node app :list-info))
            (if (zerop count) ""
                (format nil "~D ~A~@[ from ~A~]" count
                        (if (eq :replies (view-feed v)) (if (= 1 count) "reply" "replies") (if (= 1 count) "post" "posts"))
                        (and (federated-p v) (not (local-feed-p v)) (f::nonempty (browsing-instance v)))))))))

(defun rebuild-list (app)
  (let* ((v (f::source app)) (list (node app :hn-list)) (posts (stories v app)))
    (index-view app v posts)
    (hn-story-list-rebuild-cache list posts :keep-story-id (view-highlighted v)
      :by-author (eq :community (view-feed v))
      :replies (when (eq (view-feed v) :replies)
                 (mapcar (lambda (r) (car (last (reply-chain r)))) (store-replies (data app)))))
    (let ((selected (hn-story-list-selected list)))
      (setf (view-highlighted v) (when selected (item-id selected))))
    (refresh-tail app v)
    (f::refresh-rail app)))

(defmethod f::source-refilter ((v view) app) (rebuild-list app))
(defmethod f::source-stopped ((v view) app)
  (when (or (view-list-token v) (view-detail-token v))
    (setf (view-list-token v) nil (view-detail-token v) nil)
    (when (eq v (f::source app)) (refresh-tail app v))))

(defmethod f::source-open-p ((v view)) (not (null (view-story v))))

(defun focus-list (app)
  "Move to the list. Return to the index when the list is not beside the reader."
  (let ((panel (node app :panel)))
    (setf (view-focus (f::source app)) :list)
    (f::update-panes app)
    (unless (ui-visible-p (node app :library))
      (setf (f::index-p panel) t)
      (f::update-panes app))
    (f::focus app :hn-list)))

(defun focus-reader (app)
  (cond ((null (view-story (f::source app))) (focus-list app))
        (t (setf (view-focus (f::source app)) :reader)
           (f::reveal-article app)
           (when (node app :tree) (f::focus app :tree)))))

(defmethod f::source-focus ((v view) app pane)
  (ecase (if (eq pane :restore) (view-focus v) pane)
    (:list (focus-list app))
    (:reader (focus-reader app))))

(defun selected (v)
  (when (eq (view-mode v) :discussion)
    (find (view-selected v) (view-comments v) :key #'comment-id :test #'equal)))

(defun acting (app fn)
  "Return an action for a control in the reader."
  (lambda () (f::safely app
               (setf (view-focus (f::source app)) :reader)
               (funcall fn))))
(defun page-button (app label fn &optional id)
  (ui-row :padding 0 (ui-btn label (acting app fn) :id id)))

(defun mode-options (v)
  (let ((s (view-story v)))
    (list '(:story "Story")
          (list :discussion (if s (format nil "Discussion ~D" (story-descendants s)) "Discussion"))
          '(:source "Source"))))

(defun reader-actions (app)
  ;; These act on the post. The selected reply has its own actions.
  (flet ((action (label id fn &optional note)
           (f::quiet label (acting app fn) :id id :note note)))
    (list (action "Save" :save-post (lambda () (save-post app)) "b")
          (action "Clip" :clip-post (lambda () (clip-preview app :post)))
          (action "Agent" :agent (lambda () (handoff app :agent :post)))
          (action "Inspect" :inspect-post (lambda () (handoff app :inspect :post)))
          (action "Browser" :open-post (lambda () (browser app)) "o"))))

;;; One table drives the Show menu, its keys and the address line.
(defun feed-options (v)
  (let ((saved (lambda (key) `((:saved "Saved posts" ,(princ-to-string key))
                               (:replies "Saved replies" ,(when (< key 6) (princ-to-string (1+ key))))))))
    (ecase (network-id v)
      (:hn `((:top "Top" "1") (:best "Best" "2") (:new "New" "3") (:ask "Ask" "4") (:show "Show" "5")
             ,@(funcall saved 6) (:jobs "Jobs") ,@(when (eq :search (view-feed v)) '((:search "Search")))))
      (:lobsters `((:hottest "Hottest" "1") (:newest "Newest" "2") (:active "Active" "3") ,@(funcall saved 4)
                   ,@(when (eq :tag (view-feed v)) '((:tag "Tag")))))
      (:lemmy `((:community "Community" "1") (:local "Local" "2") (:all "All" "3") ,@(funcall saved 4)))
      (:mastodon `((:local "Local" "1") (:federated "Federated" "2") (:account "Account" "3") (:tag "Tag" "4")
                   ,@(funcall saved 5))))))

(defun choose-feed (app feed)
  (let ((v (f::source app)))
    (flet ((ask (start hint) (f::ask-address app start hint)))
      (cond ((or (member feed '(:saved :replies)) (not (federated-p v)))
             (if (eq feed (view-feed v)) (focus-list app) (open-feed app feed)))
            ((equal "" (browsing-instance v))
             (ask "" (format nil "Type a ~A server and press Enter." (network-name v))))
            ((and (eq feed :community) (equal "" (view-query v)))
             (ask "!" "Type a community, for example !technology or !technology@lemmy.world."))
            ((and (mastodon-view-p v) (member feed '(:account :tag)))
             (if (eq feed :tag) (ask "#" "Type a tag and press Enter.")
                 (ask "@" "Type an account, for example @user or @user@server.")))
            ((lemmy-view-p v) (browse-lemmy app v feed))
            (t (browse-mastodon app v feed))))))

(defun sort-posts (app v sort)
  (if (or (equal "" (browsing-instance v)) (local-feed-p v))
      (setf (lemmy-view-sort v) sort (ui-value (node app :sort)) sort)
      (browse-lemmy app v (view-feed v) :sort sort)))

(defun list-head (app v)
  (remove nil
    (list (make-instance 'f::choice-button :id :feeds :prefix "Show: " :value (view-feed v) :options (feed-options v)
            :on-choose (lambda (n feed) (declare (ignore n)) (f::safely app (choose-feed app feed))))
          (when (lemmy-view-p v)
            (make-instance 'f::choice-button :id :sort :value (lemmy-view-sort v)
              :options '((:hot "Hot") (:active "Active") (:new "New") (:day "Top today"))
              :on-choose (lambda (n sort) (declare (ignore n)) (f::safely app (sort-posts app v sort)))))
          (when (eq :hn (network-id v))
            (f::quiet "Boosted" (lambda () (toggle-boost app)) :id :boost :note "f"
                      :active-fn (lambda () (view-boosted v)))))))

(defmethod f::source-install ((v view) app)
  (setf (gethash (last-key (network-id v)) (f::source-data app)) (f::current app)
        (gethash :selected (f::source-data app)) (if (eq (network-id v) :hn) :hacker-news (network-id v)))
  (let ((list (make-instance 'hn-story-list :id :hn-list :min-w 100
                :on-select (lambda (story) (f::safely app (open-post app story))))))
    (ui-rebuild-children (node app :source-head) (list-head app v))
    (ui-rebuild-children (node app :source-list)
      (remove nil
        (list (when (federated-p v) (inbox-row app v))
              (make-instance 'f::column-heads :list list
                :source (ecase (network-id v)
                          (:lemmy (if (eq :community (view-feed v)) "Author" "Community"))
                          (:mastodon "Author") ((:hn :lobsters) "Site"))
                :points (if (mastodon-view-p v) "" "Points"))
              (make-instance 'f::list-scroll :id :source-scroll :list list
                :children (list (ui-col :padding 0 :gap 0 list (ui-col :id :list-tail :padding 0 :gap 0))))))))
  (ui-rebuild-children (node app :source-tabs)
    (list (make-instance 'f::reader-tabs :id :mode :value (view-mode v) :options (mode-options v)
            :on-change (lambda (n mode) (declare (ignore n)) (show-mode app mode)))))
  (ui-rebuild-children (node app :source-actions) (reader-actions app))
  (setf (f::jump (node app :source-scroll)) (f::location-list-y (f::current app)))
  (rebuild-list app)
  (f::status app (if (view-excerpt v) "Saved reply with its parent context" (network-name v))))

(defmethod f::source-address ((v view))
  (let* ((q (view-query v)) (host (when (federated-p v) (browsing-instance v)))
         (place (case (view-feed v)
                  (:saved '("Saved")) (:replies '("Replies")) (:search (list "Search" q))
                  (:community (unless (equal "" q) (list (f::cat "!" q))))
                  (:account (list (f::cat "@" q))) (:tag (list (f::cat "#" q)))
                  (t (unless (equal host "") (list (string-capitalize (view-feed v))))))))
    (format nil "~{~A~^ / ~}"
            (append (list (network-name v)) (unless (equal host "") (and host (list host))) place))))

(defun reply-saved-p (app c)
  (find (comment-id c) (store-replies (data app)) :key #'saved-reply-id :test #'equal))
(defun reply-actions (app v c)
  "Return the (key label) actions for the selected reply C. The first ones stay when space is short."
  (when c
    (let ((share (and (not (view-restricted v)) (not (typep c 'unavailable-parent)))))
      (remove nil
        (list (when (reply-warning c) (list :reveal (if (reply-revealed-p c) "Hide" "Show")))
              (when share (list :save (if (reply-saved-p app c) "Unsave" "Save")))
              (when (reply-media-p c)
                (list :media (if (eq c (mastodon-view-media-reply v)) "Hide media" "Media")))
              (when share '(:clip "Clip")) (when share '(:agent "Agent"))
              '(:inspect "Inspect")
              (when (and (eq :hn (network-id v)) (not (comment-deleted-p c)) (not (f::offline-p app)))
                '(:profile "Profile")))))))

(defmethod f::source-sync ((v view) app)
  (let* ((s (view-story v)) (c (selected v)) (tree (node app :tree))
         (ok (and s (not (hidden-story-p v)) (not (f::modal-p app))))
         (state (store-state (data app))) (online (not (f::offline-p app))))
    (flet ((enable (id flag)
             (let ((n (node app id)) (flag (not (null flag))))
               (when (and n (not (eq flag (ui-enabled-p n)))) (setf (ui-enabled-p n) flag)))))
      (let ((tabs (node app :mode)) (options (mode-options v)))
        (unless (equal options (segmented-options tabs))
          (setf (segmented-options tabs) options)
          (ui-invalidate tabs :layout t)))
      (let ((label (if (and s (hn-story-saved-in-state-p state (story-id s))) "Unsave" "Save"))
            (save (node app :save-post)))
        (unless (equal label (ui-label-text save)) (setf (ui-label-text save) label)))
      (when (federated-p v) (sync-inbox-controls app v))
      (when (mastodon-view-p v) (sync-reply-media app v c))
      (when tree (set-tree-actions tree (reply-actions app v c)))
      (enable :mode ok)
      (enable :sort online)
      (enable :load-more (and online (not (view-list-token v))))
      (enable :boost (not (local-feed-p v)))
      (enable :inspect-post ok) (enable :open-post (and ok online))
      (dolist (id '(:save-post :clip-post :agent)) (enable id (and ok (not (view-restricted v)))))
      (dolist (id '(:submitter :default-browser :thread-browser :bridge :browse-account :reply-browser)) (enable id online)))))

(defun tree (app v)
  (let ((tree (make-instance 'hn-comment-tree :id :tree :min-w 100
                :on-select (lambda (c)
                             (setf (view-selected v) (comment-id c) (view-focus v) :reader)
                             (f::source-sync v app))
                :on-action (lambda (key) (f::safely app (run-reply-action app key))))))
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

(defun %try-firefox-bridge-open (url)
  (let* ((pref (default-browser-preference))
         (pkg (and (or (string= pref "firefox") (string= pref ""))
                   (find-package :generix.firefox-bridge)))
         (open-fn (and pkg (find-symbol "FIREFOX-OPEN-URL" pkg))))
    (when (and open-fn (fboundp open-fn))
      (ignore-errors (funcall open-fn url)))))

(defun %launch-default-browser (backend url)
  "Ask Generix's default browser (Firefox by default) to open URL without waiting for it to exit."
  (multiple-value-bind (argv label) (browser-command-argv url)
    (declare (ignore label))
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
            (or (%try-firefox-bridge-open url)
                (ignore-errors (%launch-default-browser backend url))))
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

(defun replies-label (v)
  (let ((total (story-descendants (view-story v))) (count (reply-count (view-comments v))))
    (cond ((view-excerpt v) "Saved reply and parent context")
          ((not (view-loaded v)) (format nil "~D repl~:@P, not loaded" total))
          ((< count total) (format nil "~D of ~D replies loaded" count total))
          (t (format nil "~D repl~:@P" count)))))

(defun discussion-page (app v heading actions body replies)
  "Lay out a post above REPLIES. ACTIONS are (label function id [key]) lists or NIL."
  (let* ((s (view-story v)) (url (story-url s)) (compact (f::narrow-p (node app :panel))))
    (multiple-value-bind (picture summary preview)
        (when (and url (f::preview-url-p url)) (f::heading-preview app url (story-preview s)))
      (let ((row (f::flow
                   (loop for item in (list* (when (and replies (view-comments v))
                                              (list "Fold all" (lambda () (fold-comments app t)) :fold-all "Z"))
                                            (append actions
                                              (list preview
                                                    (when (sensitive-p s)
                                                      (list "Hide content" (lambda () (hide-sensitive app v)) :hide-post)))))
                         when item collect
                           (destructuring-bind (label fn id &optional note) item
                             (f::quiet label (acting app fn) :id id :note note)))
                   :outset 6)))
        ;; The tree draws its own inset and indentation guides.
        (ui-col :id :article :padding 0 :gap 0 :children
          (cons
            (ui-col :padding (if compact 8 10) :gap 6 :children
              (remove nil
                (list
                  (make-instance 'f::post-heading :children
                    (remove nil (list (ui-col :padding 0 :gap 1 :children
                                        (remove nil (append heading (list (when summary (f::text-block summary :caption)) row))))
                                      picture)))
                  (when (view-problem v)
                    (f::text-block (format nil "~A~:[~; Showing the previous copy.~]" (sentence (view-problem v)) (view-loaded v))
                                   :warning))
                  (when (some #'identity body)
                    (make-instance 'f::reading-column :centered nil :children
                      (list (ui-col :padding 0 :gap 8 :children (remove nil body))))))))
            replies))))))

(defmethod f::source-body ((v view) app hinting)
  (let ((s (view-story v)))
    (setf (f::hints app) nil)
    (cond
      ((not s) (f::article-column nil))
      ((hidden-story-p v)
       (f::article-column
        (list (f::text-block (lemmy-header s) :section)
              (f::text-block "Sensitive content" :title)
              (f::text-block "This post or its community is marked NSFW. The story and replies are hidden.")
              (page-button app "Show content"
                (lambda ()
                  (setf (lemmy-view-revealed v) t)
                  (show-mode app (view-mode v))) :reveal-post))))
      ((eq (view-mode v) :story)
       (f::article-column
        (append (let ((feed (matched-entry app v)))
                  (if feed (f::article-nodes app feed hinting) (article app s hinting)))
                (list (page-button app "Open in default browser" (lambda () (browser app)) :default-browser)))))
      ((eq (view-mode v) :source)
       (f::article-column
        (remove nil (list (match-control app v)
              (f::text-block (if (lemmy-view-p v) (lemmy-header s) "SUBMISSION") :section)
              (when (lemmy-view-p v) (f::text-block (f::cat "Local copy   " (local-post-url s)) :caption))
              (f::text-block (story-title s) (if (f::narrow-p (node app :panel)) :heading :title))
              (f::text-block (permalink s))
              (page-button app (case (network-id v) (:lemmy "Open original discussion")
                                 (:lobsters "Open Lobsters discussion") (t "Open HN discussion"))
                           (lambda () (browser app t)) :thread-browser)
              (f::text-block "ARTICLE" :section)
              (f::text-block (or (story-url s) (f::cat "Self-post on " (network-name v))))
              (page-button app "Default browser" (lambda () (browser app)) :default-browser)
              (page-button app "Firefox / Nyxt / copy" (lambda () (browser app nil t)) :bridge)))))
      (t
       (discussion-page app v
         (list (f::text-block
                 (if (lemmy-view-p v)
                     (format nil "!~A   via ~A~:[~;   NSFW~]"
                             (lemmy-community s) (item-server (story-id s)) (sensitive-p s))
                     (format nil "~A~@[   ~{#~A~^ ~}~]" (or (f::nonempty (story-domain s)) "Self-post")
                             (when (lobsters-p v) (story-tags s)))) :section)
               (f::text-block (story-title s) :heading)
               (f::text-block (format nil "~A~@[ · ~A~] · ~D point~:P · ~A" (story-by s)
                                      (f::nonempty (hn-format-age (story-time s))) (story-score s) (replies-label v))
                              :caption))
         (list (when (eq (network-id v) :hn)
                 (list "Submitter" (lambda () (request app :user (story-by s))) :submitter))
               (when (member (network-id v) '(:hn :lobsters))
                 (list "Reply in browser" (lambda () (browser app t)) :reply-browser "O")))
         (loop for p in (f::split (story-text s) #\Newline) when (f::nonempty p) collect (f::text-block p))
         (when (view-comments v) (list (tree app v))))))))

(defun show-mode (app mode)
  (let ((v (f::source app)))
    (setf (getf (view-positions v) (view-mode v)) (f::offset app)
          (view-mode v) mode (ui-value (node app :mode)) mode)
    (f::draw-page app nil (getf (view-positions v) mode 0))
    (focus-reader app)
    (when (and (view-story v) (not (hidden-story-p v)) (eq mode :discussion) (not (view-loaded v)) (not (f::active app)) (not (f::offline-p app)))
      (request app :thread (view-story v)))))

(defun open-feed (app feed &key backend (query ""))
  (let* ((old (f::source app))
         (backend (or backend (and (view-p old) (view-backend old)) *hn-backend*
                      (make-instance 'firebase-hn-backend)))
         (lobsters (typep backend 'lobsters-backend))
         (local (member feed '(:saved :replies))))
    (when (typep backend 'mastodon-backend)
      (let ((v (last-view app :mastodon)))
        (return-from open-feed
          (open-mastodon app backend feed :host (if v (browsing-instance v) "") :query (if v (view-query v) "")))))
    (when (typep backend 'lemmy-backend)
      (let ((v (last-view app :lemmy)))
        (return-from open-feed
          (open-lemmy app backend feed :host (if v (lemmy-view-instance v) "")
                       :query (if v (view-query v) "") :sort (if v (lemmy-view-sort v) :hot)))))
    (unless local
      (if lobsters (lobsters-list-url feed query 1)
          (f::required (member feed '(:top :best :new :ask :show :jobs :search)) "Unknown HN list.")))
    (f::required (<= (length query) 512) "Search is too long.")
    (data app (if lobsters :lobsters :hn))
    (f::visit app nil :source
      (if lobsters
          (make-lobsters-view :backend backend :feed feed :query query)
          (make-view :backend backend :feed feed :query query
                     :boosted (and (view-p old) (not local) (view-boosted old)))))
    (focus-list app)
    (unless local
      (if (f::offline-p app)
          (f::status app "Offline. Open Saved posts or Saved replies.")
          (refresh-listing app)))))

(defun refresh-listing (app)
  "Request the first part of the list again. Keep the current rows until it arrives."
  (let ((v (f::source app)))
    (cond ((local-feed-p v) (rebuild-list app))
          ((and (federated-p v) (equal "" (browsing-instance v)))
           (f::ask-address app "" (format nil "Type a ~A server and press Enter." (network-name v))))
          ((eq :search (view-feed v)) (request app :search (view-query v)))
          (t (request app :feed (view-feed v))))))

(defun load-more (app)
  (let ((v (f::source app)))
    (when (and (more-p v) (not (view-list-token v)))
      (request app :feed (view-feed v) :more t))))

(defun last-view (app network)
  (let ((loc (gethash (last-key network) (f::source-data app)))) (and loc (f::location-source loc))))
(defun new-backend (network)
  (ecase network (:hn (or *hn-backend* (make-instance 'firebase-hn-backend)))
                 (:mastodon (make-instance 'mastodon-backend))
                 (:lobsters (make-instance 'lobsters-backend)) (:lemmy (make-instance 'lemmy-backend))))
(defun network-backend (app network)
  (let ((v (last-view app network))) (if v (view-backend v) (new-backend network))))
(defun last-server (app service)
  (let ((v (last-view app service))) (and v (f::nonempty (browsing-instance v)))))
(setf f::*known-server* #'last-server)

(defun resume-network (app network)
  (let ((loc (gethash (last-key network) (f::source-data app))))
    (cond ((and loc (eq loc (f::current app)))
           (f::close-drawer (node app :panel))
           (f::show-index app))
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
    ;; Consent, positions and pending requests belong to the previous post.
    (let ((next (copy-structure v))
          (y (if from (f::location-list-y from) (ui-scroll-y (node app :source-scroll)))))
      (setf (view-story next) s (view-highlighted next) id (view-excerpt next) reply
            (view-mode next) (if (and local (not reply) (not (mastodon-view-p v))) :story :discussion)
            (view-comments next) (when reply (mapcar #'%copy-comment (reply-chain reply)))
            (view-selected next) (when reply id) (view-loaded next) (not (null reply))
            (view-restricted next) (view-list-restricted v) (view-focus next) :reader
            (view-positions next) (list :more (view-more v) :message (view-message v))
            (view-list-token next) nil (view-detail-token next) nil)
      (typecase next
        (lemmy-view (setf (lemmy-view-revealed next) nil))
        (mastodon-view (setf (mastodon-view-revealed next) nil (mastodon-view-incomplete next) nil
                             (mastodon-view-media-reply next) nil)))
      (f::visit app nil :source next)
      (setf (f::jump (node app :source-scroll)) y)
      (focus-reader app)
      (cond ((hidden-story-p next) (f::status app "Hidden until you choose Show content."))
            ((not local) (request app :thread s))
            ((and (or (mastodon-view-p next) (lemmy-view-p next)) (not (view-restricted next)))
             (update-data app (lambda (store) (hn-mark-story-read (store-state store) s)))
             (rebuild-list app))))))

(defmethod f::source-refresh ((v view) app)
  (cond ((or (null (view-story v)) (eq :list (view-focus v))) (refresh-listing app))
        ((hidden-story-p v) (f::status app "Reveal this post before loading replies."))
        (t (request app :thread (view-story v)))))

(defun deliver-listing (app v subject body restricted)
  "Replace the rows, or append the next part and only then move past it."
  (let* ((more (not (equal subject (listing-subject v))))
         (posts (if more
                    (remove-if (lambda (s) (find (story-id s) (view-posts v) :key #'story-id :test #'equal))
                               (listing-stories body))
                    (listing-stories body))))
    (setf (view-posts v) (if more (append (view-posts v) posts) posts)
          (view-list-restricted v) (or restricted (and more (view-list-restricted v))))
    (typecase v
      (mastodon-view (setf (mastodon-view-cursors v) (fourth subject) (view-more v) (mastodon-listing-more body)
                           (mastodon-view-verified v) t))
      (lemmy-view (setf (lemmy-view-page v) (fifth subject) (view-more v) (lemmy-listing-more body)
                        (lemmy-view-verified v) t))
      (lobsters-view (setf (lobsters-view-page v) (third subject) (view-more v) (not (null posts)))))
    (when (and (federated-p v) (not (view-list-restricted v)) (find-community v (communities app (network-id v))))
      (update-communities app v :refresh))
    (rebuild-list app)
    (f::sync-controls app)
    (f::status app (format nil "~A · ~D post~:P" (network-name v) (length (s-list-rows (node app :hn-list)))))))

(defmethod f::source-deliver ((v view) app op result)
  (when (and (not (f::closed-p app)) (not (f::offline-p app))
             (eq v (f::source app)) (current-operation-p v op))
    (let ((list-p (member (operation-kind op) '(:feed :search))) (text (f::result-meta result)))
      (if list-p (setf (view-list-token v) nil) (setf (view-detail-token v) nil))
      (when (eq (f::result-status result) :error)
        (cond (list-p (setf (view-message v) text) (refresh-tail app v) (f::sync-controls app))
              ((eq :thread (operation-kind op))
               (setf (view-problem v) text)
               (f::draw-page app nil (f::offset app))
               (f::source-focus v app :restore)))
        (f::status app text :warn)
        (return-from f::source-deliver)))
    (let ((body (f::result-data result)))
      (etypecase body
        (listing (deliver-listing app v (operation-subject op) body (f::result-no-store result)))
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
             (setf (mastodon-view-incomplete v) (mastodon-discussion-unavailable body)))
           (setf (view-story v) s (view-comments v) comments (view-loaded v) (not (hidden-story-p v)) (view-excerpt v) nil
                 (view-restricted v) (or (view-list-restricted v) (f::result-no-store result)))
           (index-view app v nil)
           (f::draw-page app nil y)
           (f::source-focus v app :restore)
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

(defun target (app &optional post)
  "Return the selected reply or list item, or with POST the open post itself."
  (let ((v (f::source app)))
    (or (if (eq :reader (view-focus v)) (unless post (selected v))
            (hn-story-list-selected (node app :hn-list)))
        (action-post app))))

(defun run-reply-action (app key)
  (let* ((v (f::source app)) (c (f::required (selected v) "Choose a reply.")))
    (setf (view-focus v) :reader)
    (ecase key
      (:save (save-comment app))
      (:clip (clip-preview app))
      ((:agent :inspect) (handoff app key))
      (:profile (request app :commenter c))
      (:reveal
       (f::required (reply-warning c) "This reply has no content warning.")
       (setf (reply-revealed-p c) (not (reply-revealed-p c)))
       (f::draw-page app nil (f::offset app))
       (focus-reader app))
      (:media
       (f::required (reply-media-p c) "This reply has no media to show.")
       (setf (mastodon-view-media-reply v) (unless (eq c (mastodon-view-media-reply v)) c))
       (f::draw-page app nil (f::offset app))
       (focus-reader app)))))

(defun handoff (app kind &optional post)
  (action-post app)
  (let ((object (target app post)))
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

(defun clip-preview (app &optional post)
  (shareable app)
  (let* ((s (action-post app)) (obj (target app post)) (c (when (typep obj 'hn-comment) obj))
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
           (f::reveal-selection (node app :source-scroll))))))))

(defmethod f::source-key ((v view) app ks)
  (let ((list-p (eq :list (view-focus v))))
    (case ks
      (47 (f::focus app :address) (f::select-address (node app :address)))
      ((49 50 51 52 53 54)
       (let ((option (find (string (code-char ks)) (feed-options v) :key #'third :test #'equal)))
         (when option (choose-feed app (first option)))))
      (104 (f::show-index app))
      (109 (load-more app))
      (66 (run-reply-action app :save))
      (118 (when (reply-warning (selected v)) (run-reply-action app :reveal)))
      (86 (when (reply-media-p (selected v)) (run-reply-action app :media)))
      (80 (when (and (selected v) (eq :hn (network-id v))) (run-reply-action app :profile)))
      (#xff51 (focus-list app))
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
      (114 (f::source-refresh v app))
      (otherwise (return-from f::source-key nil)))
    t))

(defun saved-buttons (app &optional (network :hn))
  (flet ((open-saved (feed)
           (f::safely app (open-feed app feed :backend (network-backend app network)))))
    (ui-row :padding 0
      (ui-btn "Posts" (lambda () (open-saved :saved))
              :id (ecase network (:mastodon :mastodon-saved) (:lemmy :lemmy-saved) (:lobsters :lobsters-saved) (:hn :hn-saved)))
      (ui-btn "Replies" (lambda () (open-saved :replies))
              :id (ecase network (:mastodon :mastodon-replies) (:lemmy :lemmy-replies) (:lobsters :lobsters-replies) (:hn :hn-replies))))))

(f::register-source :mastodon "Mastodon" #'resume-mastodon
                    :saved (lambda (app) (saved-buttons app :mastodon)) :inbox #'mastodon-inbox :places #'mastodon-places)
(f::register-source :lemmy "Lemmy" #'resume-lemmy
                    :saved (lambda (app) (saved-buttons app :lemmy)) :inbox #'lemmy-inbox :places #'lemmy-places)
(f::register-source :lobsters "Lobsters" #'resume-lobsters :saved (lambda (app) (saved-buttons app :lobsters)))
(f::register-source :hacker-news "Hacker News" #'resume-hn :saved #'saved-buttons)

(defun go-address (app text)
  "Open a location line, !community, @account, #tag, server or search words. Return NIL if TEXT is none of these."
  (let* ((v (f::source app)) (parts (mapcar #'f::trim (f::split text #\/)))
         (network (cdr (assoc (first parts) '(("Lemmy" . :lemmy) ("Mastodon" . :mastodon) ("Lobsters" . :lobsters)
                                              ("Hacker News" . :hn) ("HN" . :hn)) :test #'string-equal)))
         (word (if network (or (second parts) "") text)) (sigil (when (plusp (length word)) (char word 0)))
         (here (or network (and v (network-id v)))))
    (labels ((server (network &optional address)
               ;; Stay on the server being browsed. Otherwise use the one named in the address.
               (or (last-server app network)
                   (let ((at (and address (position #\@ address :start 1)))) (and at (string-downcase (subseq address (1+ at)))))
                   ""))
             (lemmy (feed host &optional (query ""))
               (open-lemmy app (network-backend app :lemmy) feed :host (string-downcase host) :query query
                           :sort (let ((old (last-view app :lemmy))) (if old (lemmy-view-sort old) :hot))) t)
             (mastodon (feed host &optional (query ""))
               (open-mastodon app (network-backend app :mastodon) feed :host (string-downcase host) :query query) t)
             (feed (network feed &optional (query ""))
               (open-feed app feed :backend (network-backend app network) :query query) t)
             (named (network name)
               (first (find name (append (feed-options (or (last-view app network) (make-empty network)))
                                         '((:saved "Saved") (:replies "Replies")))
                            :key #'second :test #'string-equal)))
             (make-empty (network)
               (ecase network (:lemmy (make-lemmy-view)) (:mastodon (make-mastodon-view))
                 (:lobsters (make-lobsters-view :backend (new-backend :lobsters))) (:hn (make-view)))))
      (cond
        ((and network (null (rest parts))) (resume-network app network) t)
        ((and network (member here '(:lemmy :mastodon)) (instance-p (string-downcase word)))
         (let* ((place (or (third parts) "Local")) (mark (when (plusp (length place)) (char place 0))))
           (case mark
             (#\! (lemmy :community word place))
             (#\@ (mastodon :account word place))
             (#\# (mastodon :tag word place))
             (t (let ((feed (f::required (named here place) "Unknown list. Try Local.")))
                  (if (eq here :lemmy) (lemmy feed word) (mastodon feed word)))))))
        ((eql sigil #\!) (lemmy :community (server :lemmy word) word))
        ((eql sigil #\@) (mastodon :account (server :mastodon word) word))
        ((eql sigil #\#)
         (if (or (eq here :lobsters) (and (not (eq here :mastodon)) (equal "" (server :mastodon))))
             (feed :lobsters :tag (string-downcase (subseq word 1)))
             (mastodon :tag (server :mastodon) word)))
        ((and network (named here word)) (feed here (named here word)))
        ((null here) nil)
        ((eq here :hn)
         (let ((words (if (and network (string-equal word "Search"))
                          (format nil "~{~A~^/~}" (cddr parts)) (if network (format nil "~{~A~^/~}" (rest parts)) text))))
           (if (equal "" words) (feed :hn :top) (feed :hn :search words))))
        ((eq here :lobsters) (feed :lobsters :tag (string-downcase word)))
        ((instance-p (string-downcase word))
         (if (eq here :lemmy) (lemmy :local word) (mastodon :local word)))
        ((eq here :lemmy) (lemmy :community (server :lemmy word) word))
        (t (mastodon :account (server :mastodon word) word))))))
(pushnew 'go-address f::*address-handlers*)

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
