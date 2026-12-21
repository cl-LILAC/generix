;;;; Local inclusion only. No account, write request or background polling.
(in-package #:generix.folio-hn)

(declaim (ftype function node focus-list open-post page-buttons data))

(defstruct community host address posts)

(defun load-communities ()
  (loop for record in (f::read-records (f::storage "lemmy-inbox")) collect
    (destructuring-bind (host address rows) (coerce record 'list)
      (f::required (and (instance-p host) (community-address-p address) (<= (length rows) 100))
                   "Invalid Lemmy inbox.")
      (let ((posts (map 'list #'unpack-story rows)))
        (dolist (s posts)
          (f::required (and (typep s 'lemmy-story) (equal (item-server (story-id s)) host)
                            (equal (lemmy-community s) address) (not (sensitive-p s)))
                       "Invalid community in Lemmy inbox."))
        (make-community :host host :address address :posts posts)))))

(defun communities (app)
  (let ((cache (f::source-data app)))
    (unless (nth-value 1 (gethash :communities cache))
      (setf (gethash :communities cache) (load-communities)))
    (gethash :communities cache)))

(defun find-community (v groups)
  (and (eq :community (view-feed v))
       (find-if (lambda (g) (and (equal (community-host g) (lemmy-view-instance v))
                                 (equal (community-address g) (view-query v)))) groups)))

(defun update-communities (app v action)
  ;; Always re-read before a mutation. A late response cannot re-add a removed group.
  (let* ((groups (load-communities)) (group (find-community v groups)))
    (ecase action
      (:remove (setf groups (remove group groups)))
      ((:add :refresh)
       (when (and (eq action :refresh) (null group)) (return-from update-communities))
       (f::required (and (lemmy-view-verified v) (eq (view-feed v) :community)
                         (not (view-list-restricted v))) "Open a public community first.")
       (unless group
         (setf group (make-community :host (lemmy-view-instance v) :address (view-query v)))
         (push group groups))
       (let ((posts (remove-duplicates (append (view-posts v) (community-posts group))
                                       :key #'story-id :test #'equal :from-end t)))
         (setf posts (remove-if #'sensitive-p posts)
               (community-posts group) (subseq posts 0 (min 100 (length posts)))))))
    (f::write-records (f::storage "lemmy-inbox")
      (loop for g in groups collect
        (vector (community-host g) (community-address g) (map 'vector #'pack-story (community-posts g)))))
    (setf (gethash :communities (f::source-data app)) groups)
    (when (eq action :add) (setf (f::demo-p app) nil))))

(defun lemmy-backend-for (app)
  (let ((last (gethash :last-lemmy (f::source-data app))))
    (if last (view-backend (f::location-source last)) (make-instance 'lemmy-backend))))

(defun cached-community (app group)
  (make-lemmy-view :backend (lemmy-backend-for app) :feed :community
                   :instance (community-host group) :query (community-address group)
                   :posts (community-posts group)))

(defun inbox-post (group story state)
  (let ((id (story-id story)))
    (make-instance 'f::network-entry
      :id id :source (format nil "!~A via ~A" (community-address group) (community-host group))
      :title (story-title story) :url (permalink story)
      :read (gethash id (hn-state-read-ids state))
      :open (lambda (app)
              (open-post app story :from (f::make-location :source (cached-community app group)))))))

(defun lemmy-inbox (app)
  (handler-case
      (loop for group in (communities app) append
        (loop for story in (community-posts group)
              collect (inbox-post group story (store-state (data app :lemmy)))))
    (error () (f::status app "Check the saved Lemmy library." :warn) nil)))

(defun manage-communities (app)
  (f::stop-request app)
  (f::prompt app "Lemmy communities"
    (cons (f::text-block "Open a local copy and refresh it with r. Removing a community keeps saved stories and replies.")
          (loop for g in (communities app) append
            (let ((v (cached-community app g)))
              (list (f::text-block (format nil "!~A via ~A" (view-query v) (lemmy-view-instance v)) :heading)
                    (ui-row :padding 0
                      (ui-btn "Open copy" (lambda () (f::safely app (f::visit app nil :source v) (focus-list app)))
                              :weight 1)
                      (ui-btn "Remove" (lambda ()
                                         (f::safely app
                                           (update-communities app v :remove)
                                           (f::draw-page app nil (f::before-prompt app))
                                           (f::status app "Community removed from Inbox.")))
                              :weight 1))))))))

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
        (ui-row :padding 0
          (when (eq feed :community)
            (ui-btn "Add to Inbox"
              (lambda ()
                (f::safely app
                  (let ((remove (find-community v (communities app))))
                    (update-communities app v (if remove :remove :add))
                    (f::sync-controls app)
                    (f::status app (if remove "Removed from Inbox." "Added to Inbox on this device.")))))
              :id :lemmy-inbox :weight 1))
          (ui-btn "Communities" (lambda () (f::safely app (manage-communities app))) :id :communities :weight 1))))))

(defun sync-lemmy-controls (app v online)
  (setf (ui-enabled-p (node app :lemmy-sort)) online)
  (when (node app :lemmy-inbox)
    (let ((included (find-community v (communities app))))
      (setf (ui-label-text (node app :lemmy-inbox)) (if included "Remove from Inbox" "Add to Inbox")
            (ui-enabled-p (node app :lemmy-inbox))
            (or (not (null included)) (and (lemmy-view-verified v) (not (view-list-restricted v))))))))

(defun hidden-story-p (v)
  (and (sensitive-p (view-story v)) (not (lemmy-view-revealed v))))

(defun lemmy-header (s)
  (format nil "LEMMY   /   !~A   via ~A~:[~;   NSFW~]"
          (lemmy-community s) (item-server (story-id s)) (sensitive-p s)))
