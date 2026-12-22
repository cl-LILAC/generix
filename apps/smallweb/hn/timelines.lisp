;;;; Public timelines. The browsing server stays explicit even for remote authors.
(in-package #:generix.folio-hn)

(declaim (ftype function tree selected show-mode browser fold-comments save-comment
                         focus-reader %open-url-in-browser view-page))

(defun open-mastodon (app backend feed &key (host "") (query "") (cursors '(nil)) initial)
  (let ((local (or initial (member feed '(:saved :replies)))))
    (unless local
      (f::required (not (f::offline-p app)) "Offline · open Saved or Replies")
      (f::required (instance-p host) "Enter a public server name, without https://.")
      (setf query (ecase feed
                    (:account (account-address query host))
                    (:tag (mastodon-tag query))
                    ((:local :federated) ""))))
    (data app :mastodon)
    (f::visit app nil :source
      (make-mastodon-view :backend backend :instance host :feed feed :query query :cursors cursors))
    (focus-list app)
    (unless local (request app :feed feed))))

(defun browse-mastodon (app v feed)
  (let ((q (f::trim (ui-value (node app :search)))))
    (open-mastodon app (view-backend v) (or feed (if (f::prefix "#" q) :tag :account))
                    :host (string-downcase (f::trim (ui-value (node app :mastodon-server))))
                    :query q)))

(defmethod f::source-install :before ((v mastodon-view) app)
  ;; Back, Forward and source switching restore position, never consent.
  (declare (ignore app))
  (setf (mastodon-view-revealed v) nil (mastodon-view-media-reply v) nil)
  (dolist (c (view-comments v)) (setf (reply-revealed-p c) nil)))

(defun mastodon-controls (app v)
  (let ((feed (view-feed v)) (stack (mastodon-view-cursors v)))
    (flet ((submit (n) (declare (ignore n)) (f::safely app (browse-mastodon app v nil)))
           (page-to (cursors)
             (f::safely app
               (open-mastodon app (view-backend v) feed :host (browsing-instance v)
                               :query (view-query v) :cursors cursors))))
      (list
        (ui-row :padding 0
          (ui-lbl "Server")
          (make-instance 'ui-text-input :id :mastodon-server :weight 1 :value (browsing-instance v)
                         :action (lambda (n) (declare (ignore n))
                                   (f::safely app (browse-mastodon app v
                                     (if (member feed '(:saved :replies)) :local feed))))
                         :tooltip "Browsing server, for example mastodon.social"))
        (ui-row :padding 0
          (ui-lbl "@ / #")
          (make-instance 'ui-text-input :id :search :weight 1 :min-w 32
                         :value (if (eq feed :tag) (f::cat "#" (view-query v)) (view-query v))
                         :action #'submit :tooltip "@user, @user@server or #tag")
          (ui-btn "Go" (lambda () (submit nil)) :id :search-hn))
        (make-instance 'ui-segmented-bar :id :feeds :value feed
          :options '((:local "Local") (:federated "Federated") (:account "Account") (:tag "Tag"))
          :on-change (lambda (n choice)
                       (setf (ui-value n) feed)
                       (f::safely app (browse-mastodon app v choice))))
        (unless (member feed '(:saved :replies))
          (ui-row :padding 0
            (ui-btn "Prev" (lambda () (page-to (rest stack))) :id :prev-page :weight 1)
            (ui-lbl (format nil "Page ~D" (view-page v)) :align :center :weight 1)
            (ui-btn "Next" (lambda () (page-to (cons (mastodon-view-more v) stack))) :id :next-page :weight 1)))
        (inbox-controls app v)))))

(defun reply-media-p (c)
  (and (typep c 'mastodon-comment) (or (not (reply-warning c)) (reply-revealed-p c))
       (plusp (length (status-media c)))))

(defun attachment-nodes (app post)
  (loop for item across (status-media post)
        for node = (f::preview-nodes app (aref item 1) :alt (aref item 0) :image t)
        when node collect node))

(defun hide-sensitive (app v)
  (f::stop-request app)
  (setf (f::expanded app) nil)
  (etypecase v
    (mastodon-view
     (setf (mastodon-view-revealed v) nil (mastodon-view-media-reply v) nil)
     (dolist (c (view-comments v)) (setf (reply-revealed-p c) nil)))
    (lemmy-view (setf (lemmy-view-revealed v) nil)))
  (f::draw-page app))

(defun sync-mastodon-controls (app c)
  (when (node app :reveal-reply)
    (setf (ui-enabled-p (node app :reveal-reply)) (not (null (reply-warning c)))
          (ui-label-text (node app :reveal-reply))
          (if (and (reply-warning c) (reply-revealed-p c)) "Hide reply" "Show reply")))
  (when (node app :reply-media)
    (let* ((v (f::source app)) (tray (node app :reply-previews))
           (visible (and (reply-media-p c) (eql c (mastodon-view-media-reply v)))))
      (unless visible (setf (mastodon-view-media-reply v) nil))
      (setf (ui-enabled-p (node app :reply-media)) (reply-media-p c)
            (ui-label-text (node app :reply-media)) (if visible "Hide media" "Reply media"))
      (when (and tray (not visible) (ui-children tray))
        (ui-rebuild-children tray nil)))))

(defun show-attachments (app post)
  (f::prompt app "Media descriptions"
    (loop for item across (status-media post) append
      (let ((url (aref item 1)))
        (list (f::text-block (or (f::nonempty (aref item 0)) "No description supplied."))
              (f::text-block url :caption)
              (ui-btn "Open in browser"
                (lambda ()
                  (f::safely app
                    (f::required (not (f::offline-p app)) "Offline · browser disabled")
                    (multiple-value-bind (ok message) (%open-url-in-browser url :target :article)
                      (f::status app message (unless ok :warn)))))))))))

(defun earlier-statuses (app s)
  (f::prompt app "Earlier posts"
    (append (when (status-parent (first (earlier-posts s)))
              (list (f::text-block "Earlier parent unavailable." :caption)))
            (loop for p in (earlier-posts s) append
              (list (f::text-block (f::cat "@" (story-by p)) :heading)
                    (f::text-block (if (sensitive-p p) (story-title p) (story-text p))))))))

(defun mastodon-intro (v)
  (or (mastodon-view-message v)
      (case (view-feed v)
        (:saved "Open saved posts offline. Replies are saved separately.")
        (:replies "Open a saved reply and the chain of replies leading to it.")
        (t (cond ((equal "" (browsing-instance v))
                  "Enter a server such as mastodon.social. Type @user@server or #tag and choose Go, or choose Local or Federated. Some servers require login for public timelines.")
                 ((not (mastodon-view-verified v)) "Loading public posts...")
                 ((not (view-posts v)) "No public posts on this page.")
                 ((eq :account (view-feed v)) "Select a post to read. Add to Inbox keeps a local copy of public posts by this author. Refresh with r.")
                 (t "Select a post to read. Only accounts you add appear in Inbox."))))))

(defun context-label (v s)
  (cond ((view-excerpt v) "Saved reply and parent context")
        ((not (view-loaded v)) "Replies not loaded")
        ((mastodon-view-incomplete v) "Conversation unavailable on this server.")
        (t (format nil "~D repl~:@P known to ~A   ·   Context may be incomplete.~A"
                   (reply-count (view-comments v)) (item-server (story-id s))
                   (if (and (status-parent s) (not (earlier-posts s))) " Parent unavailable." "")))))

(defmethod f::source-body ((v mastodon-view) app hinting)
  (let ((s (view-story v)) (comments (view-comments v)))
    (setf (f::hints app) nil)
    (flet ((button (label fn &optional id)
             (ui-btn label (lambda () (f::safely app (setf (view-focus v) :reader) (funcall fn)))
                     :id id :weight 1)))
      (cond
        ((not s)
         (f::article-column
           (list (f::text-block "Mastodon" :title) (f::text-block (mastodon-intro v)))))
        ((hidden-story-p v)
         (f::article-column
           (list (f::text-block (format nil "@~A~@[   ·   Boosted by @~A~]" (story-by s) (boosted-by s)) :section)
                 (f::text-block "Content warning" :heading)
                 (f::text-block (content-warning s))
                 (button "Show content" (lambda () (setf (mastodon-view-revealed v) t)
                                                  (show-mode app (view-mode v))) :reveal-post))))
        ((eq (view-mode v) :source)
         (f::article-column
           (remove nil (list (match-control app v)
             (f::text-block (f::cat "MASTODON   /   via " (item-server (story-id s))) :section)
             (f::text-block (permalink s))
             (button "Open original post" (lambda () (browser app t)) :thread-browser)
             (when (story-url s) (f::text-block (story-url s)))
             (when (story-url s) (button "Open article" (lambda () (browser app)) :default-browser))))))
        ((and (eq :story (view-mode v)) (matched-entry app v))
         (f::article-column (f::article-nodes app (matched-entry app v) hinting)))
        (t
         (ui-col :id :article :padding 0 :gap 0
           (ui-col :padding 10 :gap 8
             (f::text-block (format nil "MASTODON   /   via ~A~@[   ·   Boosted by @~A~]"
                                    (item-server (story-id s)) (boosted-by s)) :section)
             (f::text-block (f::cat "@" (story-by s)) :heading)
             (when (sensitive-p s)
               (button "Hide content" (lambda () (hide-sensitive app v)) :hide-post))
             (f::text-block (story-text s))
             (when (story-url s) (f::preview-nodes app (story-url s) :supplied (story-preview s)))
             (when (plusp (length (status-media s)))
               (ui-col :padding 0 :gap 6 :children (attachment-nodes app s)))
             (ui-toolbar :padding 0
               (button "Browse account"
                 (lambda () (open-mastodon app (view-backend v) :account
                                :host (item-server (story-id s)) :query (story-by s))) :browse-account)
               (when (earlier-posts s)
                 (button "Earlier posts" (lambda () (earlier-statuses app s)) :earlier-posts))
               (when (plusp (length (status-media s)))
                 (button "Media" (lambda () (show-attachments app s)) :post-media)))
             (when (mastodon-view-message v)
               (f::text-block (f::cat (mastodon-view-message v) " Showing the previous copy.") :warning))
             (when (eq :discussion (view-mode v))
               (f::text-block (context-label v s) :caption)))
           (when (and (eq :discussion (view-mode v)) comments)
             (ui-col :padding 0 :gap 0
               (ui-toolbar :padding 0
                 (button "Fold all" (lambda () (fold-comments app t)))
                 (button "Save reply" (lambda () (save-comment app)) :save-comment)
                 (when (some #'reply-warning comments)
                   (button "Show reply"
                     (lambda ()
                       (let ((c (selected v)))
                         (when (reply-warning c)
                           (setf (reply-revealed-p c) (not (reply-revealed-p c)))
                           (f::draw-page app nil (f::offset app))
                           (focus-reader app)))) :reveal-reply))
                 (when (some (lambda (c) (plusp (length (status-media c)))) comments)
                   (button "Reply media"
                     (lambda ()
                       (let ((c (selected v)))
                         (when (reply-media-p c)
                           (setf (mastodon-view-media-reply v)
                                 (unless (eq c (mastodon-view-media-reply v)) c))
                           (f::draw-page app nil (f::offset app))))) :reply-media)))
               (let ((c (mastodon-view-media-reply v)))
                 (ui-col :id :reply-previews :padding 0 :gap 5 :children
                   (when (and c (eq c (selected v)) (reply-media-p c))
                     (append (attachment-nodes app c)
                             (list (button "Open media links" (lambda () (show-attachments app c))))))))
               (tree app v)))))))))
