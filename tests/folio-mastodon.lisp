;;;; Fictional public Mastodon server. Every unexpected request fails.
(in-package #:generix.folio-hn-tests)

(defun status-fixture (name)
  (f::utf8 (uiop:read-file-string (f::cat "tests/fixtures/folio-mastodon/v1/" name ".json"))))

(defparameter +timeline+ "timelines/public?limit=20")
(defparameter +lookup+ "accounts/lookup?acct=mira%40coast.example.org")
(defparameter +federated+ '("north.example.org" :federated "" (nil)))

(defun denied (code)
  (lambda (r) (declare (ignore r)) (error 'f::http-failure :status code)))

(defun mastodon-http (&optional path response)
  (flet ((route (s body) (cons (f::cat "https://north.example.org/api/v1/" s) body)))
    (make-instance 'f:mock-smallweb-backend :responses
      (append (when path (list (route path response)))
        (list (route +timeline+ (status-fixture "timeline"))
              (route "timelines/public?limit=20&max_id=101" (f::utf8 "[]"))
              (route "timelines/public?local=true&limit=20" (denied 422))
              (route "timelines/tag/radio?limit=20" (status-fixture "timeline"))
              (route +lookup+ (f::utf8 "{\"acct\":\"mira@coast.example.org\",\"id\":\"10\"}"))
              (route "accounts/10/statuses?exclude_reblogs=true&limit=20" (status-fixture "account"))
              (route "statuses/42" (status-fixture "status"))
              (route "statuses/42/context" (status-fixture "context"))
              (route "statuses/43" (status-fixture "warning"))
              (route "statuses/43/context" (denied 404)))))))

(defun mastodon-result (http &optional (subject +federated+))
  (let ((op (hn::make-operation :backend (make-instance 'hn::mastodon-backend :transport http)
                                :kind (if (listp subject) :feed :thread) :subject subject)))
    (f::transaction (make-instance 'hn::adapter) (f::make-request :kind op))))

(defun mastodon-checks ()
  (let* ((http (mastodon-http))
         (page (f::result-data (mastodon-result http)))
         (posts (hn::listing-stories page)) (post (first posts))
         (thread (f::result-data (mastodon-result http post)))
         (comments (hn::discussion-comments thread)))
    (run-check "Only public originals survive. The next cursor uses the outer boost."
      (and (= 3 (length posts)) (equal "101" (hn::mastodon-listing-more page))
           (equal "mira@coast.example.org" (hn:story-by post))
           (equal "lee@north.example.org" (hn::boosted-by post))
           (equal "https://coast.example.org/@mira/42" (hn::permalink post))
           (equal "mastodon/north.example.org/42" (hn:story-id post))
           (every (lambda (url) (f::prefix "https://north.example.org/api/v1/" url)) (f::calls http))))
    (run-check "Public context includes ancestors, nested replies and a gap for a private parent"
      (and (= 1 (length (hn::earlier-posts (hn::discussion-story thread))))
           (equal '(0 1 2 0 1 0 1) (mapcar #'hn:comment-depth comments))
           (typep (sixth comments) 'hn::unavailable-parent)
           (not (find "Private annotation" comments :key #'hn:comment-text :test #'equal))))
    (run-check "Warnings mask list, clip and agent text even after reveal"
      (let ((c (fourth comments)) (w (second posts)))
        (setf (hn::reply-revealed-p c) t)
        (and (search "CW: Storm damage" (hn:story-title w))
             (not (search "Storm footage" (hn::clip-markdown w nil)))
             (not (search "Storm footage" (ag:packet-markdown (ag:serialize-for-agent w))))
             (not (search "secret" (hn::clip-markdown post c)))
             (not (search "secret" (ag:packet-markdown (ag:serialize-for-agent c))))
             (not (search "secret" (hn::reply-preview c))))))
    (run-check "Malformed accounts, cursors, tags and cross-origin redirects are rejected"
      (and (fails (lambda () (hn::account-address "mira?x=1" "north.example.org")))
           (fails (lambda () (hn::mastodon-tag "../radio")))
           (fails (lambda () (mastodon-result http '("north.example.org" :local "" ("a/b" nil)))))
           (let ((mock (mastodon-http +timeline+ (f::make-result :status :redirect
                                         :meta "https://coast.example.org/api/v1/timelines/public"))))
             (and (fails (lambda () (mastodon-result mock))) (= 1 (length (f::calls mock)))))))
    (run-check "No-store on lookup covers the full account transaction"
      (f::result-no-store
        (mastodon-result
          (mastodon-http +lookup+ (f::make-result :no-store t
            :data (f::utf8 "{\"acct\":\"mira@coast.example.org\",\"id\":\"10\"}")))
          '("north.example.org" :account "mira@coast.example.org" (nil)))))
    (flet ((message (path response subject text)
             (handler-case (progn (mastodon-result (mastodon-http path response) subject) nil)
               (error (e) (search text (princ-to-string e))))))
      (run-check "Restricted, deleted and rate-limited requests fail visibly"
        (and (message +timeline+ (denied 403) +federated+ "login")
             (message "statuses/42" (denied 410) post "deleted")
             (message "statuses/42" (f::utf8 "{\"visibility\":\"private\"}") post "no longer public")
             (message +timeline+ (lambda (r) (declare (ignore r)) (error 'f::rate-limited))
                      +federated+ "Rate limited"))))))

(defun mastodon-screen (dir width theme name)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "legacy" dir))
         (generix.settings:*auto-save-config-p* nil)
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      :width width :height 840 :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s) (http (mastodon-http))
         (backend (make-instance 'hn::mastodon-backend :transport http)))
    (unwind-protect
        (progn
          (generix.theme:switch-theme theme)
          (let* ((win (invoke-command 'f:open-smallweb nil)) (app (w:native-window-app win)))
            (labels ((v () (f::source app))
                     (node (id) (f::widget app id))
                     (click (id) (generix.ui::activate (node id)) (settle s app))
                     (visit (text) (f::go-to app text) (settle s app))
                     (choose-list (feed) (f::choose (node :feeds) feed) (settle s app))
                     (offers (key) (assoc key (hn::reply-actions app (v) (hn::selected (v)))))
                     (reply (key) (hn::run-reply-action app key) (settle s app))
                     (open-first () (hn::open-post app (hn::hn-story-list-selected (node :hn-list))) (settle s app)))
              (pump s)
              (click :mastodon)
              (run-check "Mastodon starts empty and does not contact a default server"
                (and (hn::mastodon-view-p (v)) (not (f::active app)) (equal "" (hn::browsing-instance (v))) (node :list-note)))
              (setf (hn::view-backend (v)) backend)
              (visit "North.example.org")
              (run-check "A server requiring login explains the restriction in the pane"
                (and (search "login" (hn::view-message (v))) (node :list-note)))
              (when (> width 1000) (capture s "mastodon-restricted"))
              (visit "#radio")
              (run-check "Hashtags browse without adding to Inbox"
                (and (eq :tag (hn::view-feed (v))) (= 3 (length (hn::view-posts (v)))) (null (hn::mastodon-inbox app))))
              (f::source-key (v) app 50) (settle s app)
              (click :load-more)
              (run-check "Loading older posts uses max_id, keeps the rows and stops at an empty page"
                (and (equal '("101" nil) (hn::mastodon-view-cursors (v))) (= 3 (length (hn::view-posts (v))))
                     (not (node :load-more))))
              (when (< width 500) (capture s "mastodon-list-narrow"))
              (let ((n (length (f::calls http))))
                (hn::open-post app (second (hn::view-posts (v)))) (settle s app)
                (run-check "A warning does not load context or expose media before reveal"
                  (and (= n (length (f::calls http))) (node :reveal-post) (not (node :post-media))
                       (fails (lambda () (hn::clip-preview app)))))
                (when (> width 1000) (capture s "mastodon-warning"))
                (click :reveal-post)
                (run-check "Unavailable context leaves the revealed post readable"
                  (and (node :post-media) (hn::mastodon-view-incomplete (v)) (= (+ n 2) (length (f::calls http)))))
                (hn::open-post app (first (hn::view-posts (v)))) (settle s app)
                (when (< width 500) (f::move-history app t))
                (f::move-history app t) (settle s app)
                (run-check "Back restores the post with its warning closed"
                  (and (node :reveal-post) (not (node :post-media)) (= (+ n 4) (length (f::calls http))))))
              (hn::open-post app (first (hn::view-posts (v)))) (settle s app)
              (run-check "Conversation fills the pane and offers ancestors and media on demand"
                (and (discussion-fills-pane-p app) (node :earlier-posts) (node :post-media)
                     (null (hn::mastodon-inbox app))))
              (capture s name)
              (when (uiop:getenvp "GENERIX_FOLIO_THEMES")
                (dolist (preset '(:motif-crimson :motif-indigo :motif-obsidian :motif-broica
                                  :motif-parchment :genera-beos :amiga-wb3 :litho-botanical
                                  :litho-charcoal :litho-stone))
                  (generix.theme:switch-theme preset) (capture s (format nil "~A-~(~A~)" name preset)))
                (generix.theme:switch-theme theme) (pump s))
              (idle-check s win)
              (let ((n (length (f::calls http))))
                (click :post-media)
                (when (> width 1000) (capture s "mastodon-media"))
                (f::move-history app t) (settle s app)
                (run-check "Media descriptions make no external requests" (= n (length (f::calls http)))))
              (hn::hn-comment-tree-select-index (node :tree) 3 :notify t)
              (run-check "A warned reply offers Show and keeps its media closed"
                (and (offers :reveal) (not (offers :media))))
              (reply :reveal)
              (run-check "Only the selected reply reveals sensitive text and media"
                (and (search "secret" (hn::reply-display-text (hn::selected (v))))
                     (offers :media)))
              (reply :media)
              (run-check "Revealed reply media opens inline with a separate request button"
                (let ((url (aref (aref (hn::status-media (hn::selected (v))) 0) 1)))
                  (and (node (list :load-preview url)) (not (f::modal-p app)))))
              (reply :media)
              (hn::save-comment app) (hn::save-post app)
              (click :browse-account)
              (run-check "Browse account stays on the chosen server and excludes boosts by others"
                (and (equal "mira@coast.example.org" (hn::view-query (v)))
                     (= 3 (length (hn::view-posts (v)))) (null (hn::mastodon-inbox app))))
              (f::move-history app t) (settle s app)
              (run-check "Back restores selection and hides a previously revealed reply"
                (and (equal "CW: Loud audio" (hn::reply-display-text (hn::selected (v))))
                     (not (offers :media))))
              (f::move-history app nil) (settle s app)
              (let ((n (length (f::calls http))))
                (click :mastodon-inbox)
                (run-check "Inbox is local, explicit and excludes warning posts"
                  (and (= n (length (f::calls http))) (= 2 (length (hn::mastodon-inbox app)))))
                (click :unread)
                (run-check "Only the unread post by this author appears in Unread"
                  (equal '("mastodon/north.example.org/40")
                         (loop for entry in (f::rows app) when (typep entry 'f::network-entry) collect (f::doc-id entry))))
                (f::toggle-offline app)
                (click :mastodon) (click :mastodon-inbox)
                (remhash :mastodon-store (f::source-data app))
                (choose-list :replies) (open-first)
                (run-check "Offline removal preserves saves and re-hides the saved reply and media"
                  (and (= n (length (f::calls http))) (null (hn::load-communities :mastodon))
                       (equal "CW: Loud audio" (hn::reply-display-text (hn::selected (v))))
                       (not (offers :media))
                       (= 1 (length (hn:hn-saved-stories-list (hn::store-state (hn::load-store :mastodon)))))))))))
      (s:destroy-desktop-session s))))

(defun exercise-mastodon ()
  (with-temp-dir (dir "mastodon-" :in "build/")
    (let ((f::*storage-root* dir)) (mastodon-checks))
    (mastodon-screen dir 1380 :litho-stone "mastodon"))
  (with-temp-dir (dir "mastodon-" :in "build/") (mastodon-screen dir 410 :litho-charcoal "mastodon-narrow")))
