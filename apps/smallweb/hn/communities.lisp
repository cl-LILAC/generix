;;;; Local inclusion only. No account, write request or background polling.
(in-package #:generix.folio-hn)

(declaim (ftype function node focus-list open-post page-buttons data))

(defstruct community host address posts)

(defun inbox-name (network)
  (ecase network (:lemmy "lemmy-inbox") (:mastodon "mastodon-inbox")))

(defun included-author-p (story network address)
  (ecase network
    (:lemmy (and (typep story 'lemmy-story) (equal address (lemmy-community story))))
    (:mastodon (and (typep story 'mastodon-story) (not (boosted-by story)) (equal address (story-by story))))))

(defun load-communities (&optional (network :lemmy))
  (loop for record in (f::read-records (f::storage (inbox-name network))) collect
    (destructuring-bind (host address rows) (coerce record 'list)
      (f::required (and (instance-p host) (community-address-p address) (<= (length rows) 100))
                   "Invalid local inbox.")
      (let ((posts (map 'list #'unpack-story rows)))
        (dolist (s posts)
          (f::required (and (included-author-p s network address)
                            (equal (item-server (story-id s)) host) (not (sensitive-p s)))
                       "Invalid post in local inbox."))
        (make-community :host host :address address :posts posts)))))

(defun inbox-key (network)
  (ecase network (:lemmy :communities) (:mastodon :mastodon-accounts)))

(defun communities (app &optional (network :lemmy))
  (let ((cache (f::source-data app)) (key (inbox-key network)))
    (unless (nth-value 1 (gethash key cache))
      (setf (gethash key cache) (load-communities network)))
    (gethash key cache)))

(defun browsing-instance (v)
  (etypecase v (lemmy-view (lemmy-view-instance v)) (mastodon-view (mastodon-view-instance v))))

(defun verified-list-p (v)
  (etypecase v (lemmy-view (lemmy-view-verified v)) (mastodon-view (mastodon-view-verified v))))

(defun find-community (v groups)
  (and (eq (if (mastodon-view-p v) :account :community) (view-feed v))
       (find-if (lambda (g) (and (equal (community-host g) (browsing-instance v))
                                 (equal (community-address g) (view-query v)))) groups)))

(defun update-communities (app v action)
  ;; Always re-read before a mutation. A late response cannot re-add a removed group.
  (let* ((network (network-id v)) (groups (load-communities network)) (group (find-community v groups)))
    (ecase action
      (:remove (setf groups (remove group groups)))
      ((:add :refresh)
       (when (and (eq action :refresh) (null group)) (return-from update-communities))
       (f::required (and (verified-list-p v) (eq (view-feed v) (if (mastodon-view-p v) :account :community))
                         (not (view-list-restricted v))) "Open a public community or account first.")
       (unless group
         (setf group (make-community :host (browsing-instance v) :address (view-query v)))
         (push group groups))
       (let ((posts (remove-duplicates (append (view-posts v) (community-posts group))
                                       :key #'story-id :test #'equal :from-end t)))
         (setf posts (remove-if (lambda (s) (or (sensitive-p s)
                                                (not (included-author-p s network (view-query v))))) posts)
               (community-posts group) (subseq posts 0 (min 100 (length posts)))))))
    (f::write-records (f::storage (inbox-name network))
      (loop for g in groups collect
        (vector (community-host g) (community-address g) (map 'vector #'pack-story (community-posts g)))))
    (setf (gethash (inbox-key network) (f::source-data app)) groups)
    (when (eq action :add) (setf (f::demo-p app) nil))))

(defun cached-community (app group network)
  (let* ((last (gethash (last-key network) (f::source-data app)))
         (mastodon (eq network :mastodon))
         (backend (if last (view-backend (f::location-source last))
                      (make-instance (if mastodon 'mastodon-backend 'lemmy-backend)))))
    (funcall (if mastodon #'make-mastodon-view #'make-lemmy-view)
             :backend backend :feed (if mastodon :account :community)
             :instance (community-host group) :query (community-address group)
             :posts (community-posts group))))

(defun inbox-post (group story state network)
  (let ((id (story-id story)))
    (make-instance 'f::network-entry
      :id id :source (format nil "~A~A via ~A" (if (eq network :mastodon) "@" "!")
                             (community-address group) (community-host group))
      :title (story-title story) :url (permalink story)
      :read (gethash id (hn-state-read-ids state))
      :open (lambda (app)
              (open-post app story :from (f::make-location :source (cached-community app group network)))))))

(defun local-inbox (app network)
  (handler-case
      (loop for group in (communities app network) append
        (loop for story in (community-posts group)
              collect (inbox-post group story (store-state (data app network)) network)))
    (error () (f::status app (f::cat "Check " (inbox-name network) ".json.") :warn) nil)))

(defun lemmy-inbox (app) (local-inbox app :lemmy))
(defun mastodon-inbox (app) (local-inbox app :mastodon))

(defun manage-communities (app)
  (f::stop-request app)
  (let* ((network (network-id (f::source app))) (mastodon (eq network :mastodon)))
    (f::prompt app (if mastodon "Mastodon accounts" "Lemmy communities")
      (cons (f::text-block "Open a local copy and refresh it with r. Removing it keeps saved posts and replies.")
            (loop for g in (communities app network) append
              (let ((v (cached-community app g network)))
                (list (f::text-block (format nil "~A~A via ~A" (if mastodon "@" "!")
                                             (view-query v) (browsing-instance v)) :heading)
                      (ui-row :padding 0
                        (ui-btn "Open copy" (lambda () (f::safely app (f::visit app nil :source v) (focus-list app)))
                                :weight 1)
                        (ui-btn "Remove" (lambda ()
                                           (f::safely app
                                             (update-communities app v :remove)
                                             (f::draw-page app nil (f::before-prompt app))
                                             (f::status app "Removed from Inbox.")))
                                :weight 1)))))))))

(defun inbox-controls (app v)
  (let ((mastodon (mastodon-view-p v)))
    (ui-row :padding 0
      (when (eq (view-feed v) (if mastodon :account :community))
        (ui-btn "Add to Inbox"
          (lambda ()
            (f::safely app
              (let ((remove (find-community v (communities app (network-id v)))))
                (update-communities app v (if remove :remove :add))
                (f::sync-controls app)
                (f::status app (if remove "Removed from Inbox." "Added to Inbox on this device.")))))
          :id (if mastodon :mastodon-inbox :lemmy-inbox) :weight 1))
      (ui-btn (if mastodon "Inbox list" "Communities") (lambda () (f::safely app (manage-communities app)))
              :id (if mastodon :inbox-accounts :communities) :weight 1))))

(defun open-lemmy (app backend feed &key (host "") (query "") (sort :hot) (page 1) initial)
  (let ((local (or initial (member feed '(:saved :replies)))))
    (unless local
      (f::required (instance-p host) "Enter a server name such as lemmy.world, without https://.")
      (when (eq feed :community) (setf query (normalize-community query host))))
    (data app :lemmy)
    (f::visit app nil :source (make-lemmy-view :backend backend :instance host :sort sort :feed feed
                                               :query query :page page))
    (focus-list app)
    (unless local (request app :feed feed))))

(defun browse-lemmy (app v feed &optional (sort (lemmy-view-sort v)))
  (open-lemmy app (view-backend v) feed :sort sort
              :host (string-downcase (f::trim (ui-value (node app :lemmy-server))))
              :query (f::trim (ui-value (node app :search)))))

(defun lemmy-controls (app v)
  (let ((feed (view-feed v)))
    (flet ((browse (n) (declare (ignore n))
             (f::safely app (browse-lemmy app v (if (member feed '(:local :all)) feed :community))))
           (community (n) (declare (ignore n)) (f::safely app (browse-lemmy app v :community))))
      (list
        (ui-row :padding 0
          (ui-lbl "Server")
          (make-instance 'ui-text-input :id :lemmy-server :weight 1 :value (lemmy-view-instance v)
                         :action #'browse :tooltip "Browsing server, for example lemmy.world"))
        (ui-row :padding 0
          (ui-lbl "!")
          (make-instance 'ui-text-input :id :search :weight 1 :value (view-query v)
                         :action #'community :tooltip "Community name or !name@server")
          (ui-btn "Go" (lambda () (community nil)) :id :search-hn))
        (make-instance 'ui-segmented-bar :id :feeds :value feed
          :options '((:community "Community") (:local "Local") (:all "All"))
          :on-change (lambda (n choice)
                       (setf (ui-value n) feed)
                       (f::safely app (browse-lemmy app v choice))))
        (make-instance 'ui-segmented-bar :id :lemmy-sort :value (lemmy-view-sort v)
          :options '((:hot "Hot") (:new "New") (:active "Active") (:day "Top day"))
          :on-change (lambda (n order)
                       (setf (ui-value n) (lemmy-view-sort v))
                       (f::safely app (browse-lemmy app v (if (member feed '(:local :all)) feed :community) order))))
        (unless (member feed '(:saved :replies)) (page-buttons app v))
        (inbox-controls app v)))))

(defun sync-inbox-controls (app v)
  (let ((button (node app (if (mastodon-view-p v) :mastodon-inbox :lemmy-inbox))))
    (when button
      (let ((included (find-community v (communities app (network-id v)))))
        (setf (ui-label-text button) (if included "Remove from Inbox" "Add to Inbox")
              (ui-enabled-p button)
              (or (not (null included)) (and (verified-list-p v) (not (view-list-restricted v)))))))))

(defun revealed-p (v)
  (etypecase v (lemmy-view (lemmy-view-revealed v)) (mastodon-view (mastodon-view-revealed v))))

(defun hidden-story-p (v)
  (and (sensitive-p (view-story v)) (not (revealed-p v))))

(defun lemmy-header (s)
  (format nil "LEMMY   /   !~A   via ~A~:[~;   NSFW~]"
          (lemmy-community s) (item-server (story-id s)) (sensitive-p s)))
