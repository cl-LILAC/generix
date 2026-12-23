;;;; Local inclusion only. No account, write request or background polling.
(in-package #:generix.folio-hn)

(declaim (ftype function node focus-list open-post data))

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
    (when (eq action :add) (setf (f::demo-p app) nil))
    (f::refresh-rail app)))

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
              (open-post app story :from (f::make-page-mark :source (cached-community app group network)))))))

(defun local-inbox (app network)
  (handler-case
      (loop for group in (communities app network) append
        (loop for story in (community-posts group)
              collect (inbox-post group story (store-state (data app network)) network)))
    (error () (f::status app (f::cat "Check " (inbox-name network) ".json.") :warn) nil)))

(defun lemmy-inbox (app) (local-inbox app :lemmy))
(defun mastodon-inbox (app) (local-inbox app :mastodon))

(defun open-community (app network host address)
  "Open the local copy of an included community or account. Send no request."
  (let ((group (find-if (lambda (g) (and (equal host (community-host g)) (equal address (community-address g))))
                        (communities app network))))
    (f::required group "No longer in Inbox.")
    (f::visit app nil :source (cached-community app group network))
    (focus-list app)))

(defun community-places (app network)
  "Return the included communities or accounts to nest below their network."
  (handler-case
      (let ((groups (communities app network)))
        (when groups
          (let ((read (hn-state-read-ids (store-state (data app network))))
                (feed (if (eq network :mastodon) :account :community)))
            (loop for g in groups collect
              (let ((host (community-host g)) (address (community-address g))
                    (new (count-if-not (lambda (s) (gethash (story-id s) read)) (community-posts g))))
                (list (list :community network host address)
                      (f::cat (if (eq network :mastodon) "@" "!") (subseq address 0 (position #\@ address)))
                      (when (plusp new) (princ-to-string new))
                      (lambda () (open-community app network host address))
                      (lambda ()
                        (let ((v (f::source app)))
                          (and (view-p v) (eq network (network-id v)) (eq feed (view-feed v))
                               (equal host (browsing-instance v)) (equal address (view-query v)))))))))))
    (error () nil)))
(defun lemmy-places (app) (community-places app :lemmy))
(defun mastodon-places (app) (community-places app :mastodon))

(defun inbox-row (app v)
  "Name the open community or account and offer to keep it in the local Inbox."
  (let ((mastodon (mastodon-view-p v)))
    (when (and (eq (view-feed v) (if mastodon :account :community)) (string/= "" (view-query v)))
      (ui-row :padding 0
        (ui-lbl (f::cat (if mastodon "@" "!") (view-query v)) :weight 1 :shrink-p t :color-role :muted)
        (f::quiet "Add to Inbox"
          (lambda ()
            (f::safely app
              (let ((remove (find-community v (communities app (network-id v)))))
                (update-communities app v (if remove :remove :add))
                (f::sync-controls app)
                (f::status app (if remove "Removed from Inbox." "Added to Inbox on this device.")))))
          :id (if mastodon :mastodon-inbox :lemmy-inbox))))))

(defun open-lemmy (app backend feed &key (host "") (query "") (sort :hot) initial)
  (let ((local (or initial (member feed '(:saved :replies)))))
    (unless local
      (f::required (not (f::offline-p app)) "Offline. Open Saved posts or Saved replies.")
      (f::required (instance-p host) "Type a Lemmy server in the address field, for example lemmy.world.")
      (when (eq feed :community) (setf query (normalize-community query host))))
    (data app :lemmy)
    (f::visit app nil :source (make-lemmy-view :backend backend :instance host :sort sort :feed feed :query query))
    (focus-list app)
    (unless local (request app :feed feed))))

(defun browse-lemmy (app v feed &key (sort (lemmy-view-sort v)) (host (lemmy-view-instance v)) (query (view-query v)))
  (open-lemmy app (view-backend v) feed :sort sort :host (string-downcase host) :query query))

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
