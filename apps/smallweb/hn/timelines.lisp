;;;; Public timelines. The browsing server stays explicit even for remote authors.
(in-package #:generix.folio-hn)

(declaim (ftype function tree selected show-mode browser discussion-page page-button %open-url-in-browser))

(defun open-mastodon (app backend feed &key (host "") (query "") initial)
  (let ((local (or initial (member feed '(:saved :replies)))))
    (unless local
      (f::required (not (f::offline-p app)) "Offline. Open Saved posts or Saved replies.")
      (f::required (instance-p host) "Type a Mastodon server in the address field, for example mastodon.social.")
      (setf query (ecase feed
                    (:account (account-address query host))
                    (:tag (mastodon-tag query))
                    ((:local :federated) ""))))
    (data app :mastodon)
    (f::visit app nil :source
      (make-mastodon-view :backend backend :instance host :feed feed :query query))
    (focus-list app)
    (unless local (request app :feed feed))))

(defun browse-mastodon (app v feed &key (host (mastodon-view-instance v)) (query (view-query v)))
  (open-mastodon app (view-backend v) feed :host (string-downcase host) :query query))

(defmethod f::source-install :before ((v mastodon-view) app)
  ;; Back, Forward and source switching restore position, never consent.
  (declare (ignore app))
  (setf (mastodon-view-revealed v) nil (mastodon-view-media-reply v) nil)
  (dolist (c (view-comments v)) (setf (reply-revealed-p c) nil)))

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

(defun sync-reply-media (app v c)
  "Close the previews of a reply once another one is selected."
  (unless (and c (reply-media-p c) (eq c (mastodon-view-media-reply v)))
    (setf (mastodon-view-media-reply v) nil)
    (let ((tray (node app :reply-previews)))
      (when (and tray (ui-children tray)) (ui-rebuild-children tray nil)))))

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

(defun context-label (v s)
  (cond ((view-excerpt v) "Saved reply and parent context")
        ((not (view-loaded v)) "Replies not loaded")
        ((mastodon-view-incomplete v) "Conversation unavailable on this server.")
        (t (format nil "~D repl~:@P known to ~A · Context may be incomplete.~A"
                   (reply-count (view-comments v)) (item-server (story-id s))
                   (if (and (status-parent s) (not (earlier-posts s))) " Parent unavailable." "")))))

(defmethod f::source-body ((v mastodon-view) app hinting)
  (let ((s (view-story v)))
    (setf (f::hints app) nil)
    (cond
      ((not s) (f::article-column nil))
      ((hidden-story-p v)
       (f::article-column
         (list (f::text-block (format nil "@~A~@[ · Boosted by @~A~]" (story-by s) (boosted-by s)) :section)
               (f::text-block "Content warning" :heading)
               (f::text-block (content-warning s))
               (page-button app "Show content" (lambda () (setf (mastodon-view-revealed v) t)
                                                         (show-mode app (view-mode v))) :reveal-post))))
      ((eq (view-mode v) :source)
       (f::article-column
         (remove nil (list (match-control app v)
           (f::text-block (f::cat "MASTODON   /   via " (item-server (story-id s))) :section)
           (f::text-block (permalink s))
           (page-button app "Open original post" (lambda () (browser app t)) :thread-browser)
           (when (story-url s) (f::text-block (story-url s)))
           (when (story-url s) (page-button app "Open article" (lambda () (browser app)) :default-browser))))))
      ((and (eq :story (view-mode v)) (matched-entry app v))
       (f::article-column (f::article-nodes app (matched-entry app v) hinting)))
      (t
       (let ((reply (mastodon-view-media-reply v)) (talk (eq :discussion (view-mode v))))
         (discussion-page app v
           (list (when (boosted-by s) (f::text-block (format nil "Boosted by @~A" (boosted-by s)) :section))
                 (f::text-block (f::cat "@" (story-by s)) :heading)
                 (f::text-block (format nil "~@[~A · ~]~A" (f::nonempty (hn-format-age (story-time s)))
                                        (if talk (context-label v s) (f::cat "via " (item-server (story-id s))))) :caption))
           (list (list "Browse account"
                       (lambda () (open-mastodon app (view-backend v) :account
                                    :host (item-server (story-id s)) :query (story-by s))) :browse-account)
                 (when (earlier-posts s)
                   (list "Earlier posts" (lambda () (earlier-statuses app s)) :earlier-posts))
                 (when (plusp (length (status-media s)))
                   (list "Media" (lambda () (show-attachments app s)) :post-media)))
           (list* (f::text-block (story-text s)) (attachment-nodes app s))
           (when (and talk (view-comments v))
             (list
               (ui-col :id :reply-previews :padding 0 :gap 5 :children
                 (when (and reply (eq reply (selected v)) (reply-media-p reply))
                   (append (attachment-nodes app reply)
                           (list (page-button app "Open media links" (lambda () (show-attachments app reply)))))))
               (tree app v)))))))))
