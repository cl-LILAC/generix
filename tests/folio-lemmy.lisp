;;;; Two fictional instances share post and comment numbers, never identity.
(in-package #:generix.folio-hn-tests)

(defun lemmy-fixture (name)
  (f::utf8 (uiop:read-file-string (f::cat "tests/fixtures/folio-lemmy/v3/" name ".json"))))

(defun lemmy-url (host path) (f::cat "https://" host ".example.org/api/v3/" path))
(defparameter +community+ "community?name=mesh%40radio.example.org")
(defparameter +listing+ "post/list?community_id=19&type_=All&sort=Hot&limit=25&page=1")
(defparameter +comments+ "comment/list?post_id=42&type_=All&sort=Hot&limit=50&page=1")
(defparameter +north+ '("north.example.org" :community "mesh@radio.example.org" :hot 1))

(defun lemmy-http (&optional path response)
  (make-instance 'f:mock-smallweb-backend :responses
    (append (when path (list (cons (lemmy-url "north" path) response)))
            (loop for (host route file) in
              (list (list "north" "site" "site") (list "south" "site" "site")
                    (list "north" +community+ "community") (list "north" +listing+ "listing")
                    (list "north" "post/list?community_id=19&type_=All&sort=Hot&limit=25&page=2" "page2")
                    (list "north" "post/list?type_=Local&sort=New&limit=25&page=1" "listing")
                    (list "north" "post/list?type_=All&sort=TopDay&limit=25&page=1" "listing")
                    (list "north" "post?id=42" "post") (list "north" +comments+ "comments")
                    (list "north" "post?id=44" "sensitive")
                    (list "south" "post/list?type_=All&sort=Hot&limit=25&page=1" "south")
                    (list "south" "post?id=42" "south-post") (list "south" +comments+ "south-comments"))
              collect (cons (lemmy-url host route) (lemmy-fixture file)))
            (list (cons (lemmy-url "north" "comment/list?post_id=44&type_=All&sort=Hot&limit=50&page=1")
                        (f::utf8 "{\"comments\":[]}"))))))

(defun lemmy-result (http &optional (subject +north+))
  (let ((op (hn::make-operation :backend (make-instance 'hn::lemmy-backend :transport http)
                                :kind (if (listp subject) :feed :thread) :subject subject)))
    (f::transaction (make-instance 'hn::adapter) (f::make-request :kind op))))

(defun lemmy-checks ()
  (let* ((http (lemmy-http))
         (posts (hn::listing-stories (f::result-data (lemmy-result http))))
         (post (first posts))
         (thread (f::result-data (lemmy-result http post)))
         (comments (hn::discussion-comments thread)))
    (run-check "Lemmy deduplicates a remote post and never fetches the federation origin"
      (and (= 3 (length posts)) (hn::sensitive-p (third posts))
           (equal (hn::local-post-url post) "https://north.example.org/post/42")
           (equal (hn::permalink post) "https://radio.example.org/post/342")
           (every (lambda (url) (f::prefix (lemmy-url "north" "") url)) (f::calls http))))
    (run-check "Replies to a federated post are requested from every server, not only the local one"
      (some (lambda (url) (search "comment/list?post_id=42&type_=All&" url)) (f::calls http)))
    (run-check "Lemmy restores an out-of-order child, a deleted reply and a missing parent"
      (and (= 4 (hn::reply-count comments))
           (equal '(0 1 0 0 1) (mapcar #'hn:comment-depth comments))
           (equal "[deleted]" (hn:comment-text (third comments)))
           (typep (fourth comments) 'hn::unavailable-parent)
           (equal "lemmy/north.example.org/comment/17" (hn:comment-parent-id (fifth comments)))))
    (run-check "The original reply and browsing server both reach the explicit clip and agent"
      (let* ((c (second comments)) (clip (hn::clip-markdown post c))
             (packet (ag:packet-markdown (ag:serialize-for-agent c))))
        (and (search "https://radio.example.org/comment/22" clip)
             (search "https://radio.example.org/comment/22" packet)
             (search "lemmy/north.example.org/" clip) (search "lemmy/north.example.org/" packet))))
    (run-check "Wrong federated post or wrong reply collection is rejected"
      (and (fails (lambda () (lemmy-result (lemmy-http "post?id=42" (lemmy-fixture "south-post")) post)))
           (fails (lambda () (lemmy-result (lemmy-http +comments+ (lemmy-fixture "south-comments")) post)))))
    (run-check "Only well-formed instance and community names can be used"
      (and (notany #'hn::instance-p '("localhost" "192.168.1.2" "user@site.org" "foo.org:80" "foo.org/bar"))
           (equal "mesh@radio.example.org" (hn::normalize-community "!Mesh" "radio.example.org"))
           (fails (lambda () (hn::normalize-community "!mesh&limit=10" "radio.example.org")))
           (fails (lambda () (hn::native-id "lemmy/localhost/post/2")))
           (fails (lambda () (lemmy-result http '("north.example.org" :all "" :hot 101))))))
    (run-check "Cross-server and insecure redirects stop before a second request"
      (every (lambda (url)
               (let ((mock (lemmy-http "site" (f::make-result :status :redirect :meta url))))
                 (and (fails (lambda () (lemmy-result mock))) (= 1 (length (f::calls mock))))))
             '("https://south.example.org/api/v3/site" "http://north.example.org/api/v3/site"
               "https://north.example.org/admin")))
    (run-check "A no-store response applies to the entire operation"
      (f::result-no-store (lemmy-result (lemmy-http +community+
                                         (f::make-result :no-store t :data (lemmy-fixture "community"))))))
    (flet ((message (path response text)
             (handler-case (progn (lemmy-result (lemmy-http path response)) nil)
               (error (e) (search text (princ-to-string e))))))
      (run-check "Unsupported version, private, missing and rate-limited communities are explained"
        (and (message "site" (lemmy-fixture "unsupported") "0.19")
             (message +community+ (lemmy-fixture "private") "not public")
             (message +community+ (lambda (r) (declare (ignore r)) (error 'f::http-failure :status 404))
                      "Community unavailable")
             (message +community+ (lambda (r) (declare (ignore r)) (error 'f::http-failure :status 403))
                      "Access denied")
             (message +listing+ (lambda (r) (declare (ignore r)) (error 'f::rate-limited)) "Rate limited"))))
    (run-check "Both public listings accept v3 sort controls"
      (and (lemmy-result http '("north.example.org" :local "" :new 1))
           (lemmy-result http '("north.example.org" :all "" :day 1))
           (not (probe-file (f::storage "lemmy-inbox")))))))

(defun lemmy-screen (dir width theme name)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "legacy" dir))
         (generix.settings:*auto-save-config-p* nil)
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      :width width :height 840 :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s) (http (lemmy-http))
         (backend (make-instance 'hn::lemmy-backend :transport http)))
    (unwind-protect
        (progn
          (generix.theme:switch-theme theme)
          (let* ((win (invoke-command 'f:open-smallweb nil)) (app (w:native-window-app win))
                 (entry (matching-feed app)))
            (labels ((v () (f::source app))
                     (node (id) (f::widget app id))
                     (click (id) (generix.ui::activate (node id)) (settle s app))
                     (open-first () (hn::open-post app (hn::hn-story-list-selected (node :hn-list))) (settle s app))
                     (inbox () (remove-if-not (lambda (d) (typep d 'f::network-entry)) (f::rows app))))
              (pump s)
              (click :lemmy)
              (run-check "Lemmy starts empty without contacting a default server"
                (and (hn::lemmy-view-p (v)) (not (f::active app)) (equal "" (ui-value (node :lemmy-server)))
                     (not (ui-enabled-p (node :lemmy-inbox)))))
              (setf (hn::view-backend (v)) backend (ui-value (node :lemmy-server)) "North.example.org"
                    (ui-value (node :search)) "!mesh@radio.example.org")
              (click :search-hn)
              (run-check "Highlighting and browsing leave Inbox untouched"
                (hn::move app 1) (hn::move app -1)
                (and (= 3 (length (f::calls http))) (= 3 (length (hn::view-posts (v))))
                     (not (hn::lemmy-inbox app)) (not (hn::view-story (v)))))
              (click :next-page)
              (run-check "Pagination keeps instance, community and sorting"
                (and (= 2 (hn::view-page (v))) (equal "lemmy/north.example.org/post/45" (hn::view-highlighted (v)))
                     (not (ui-enabled-p (node :next-page)))))
              (click :prev-page)
              (run-check "Page changes keep the list visible even on narrow screens"
                (ui-visible-p (node :library)))
              (when (< width 500) (capture s "lemmy-list-narrow"))
              (let ((n (length (f::calls http))))
                (hn::open-post app (third (hn::view-posts (v)))) (settle s app)
                (run-check "NSFW hides the title, disables sharing and waits before loading the thread"
                  (and (= n (length (f::calls http))) (node :reveal-post)
                       (not (node :tree)) (fails (lambda () (hn::clip-preview app)))
                       (fails (lambda () (hn::handoff app :agent)))))
                (when (> width 1000) (capture s "lemmy-warning"))
                (click :reveal-post)
                (run-check "Explicit reveal loads only the chosen NSFW discussion"
                  (and (hn::view-loaded (v)) (not (node :reveal-post)) (= (+ 3 n) (length (f::calls http))))))
              (let ((n (length (f::calls http))))
                (click :lemmy-inbox)
                (run-check "Add to Inbox is local and excludes sensitive posts"
                  (and (= n (length (f::calls http))) (= 2 (length (hn::lemmy-inbox app)))
                       (= 1 (length (hn::load-communities))))))
              (click :next-page)
              (run-check "Manually loading another page updates the included community"
                (= 3 (length (hn::lemmy-inbox app))))
              (click :prev-page)
              (open-first)
              (run-check "Lemmy discussion uses the full pane, preserving the local feed article"
                (and (discussion-fills-pane-p app) (node :match-lemmy) (node :match-feed)
                     (eq entry (hn::matched-entry app (v))) (not (f::read-p app entry))))
              (capture s name)
              (when (uiop:getenvp "GENERIX_FOLIO_THEMES")
                (dolist (preset '(:motif-crimson :motif-indigo :motif-obsidian :motif-broica
                                  :motif-parchment :genera-beos :amiga-wb3 :litho-botanical
                                  :litho-charcoal :litho-stone))
                  (generix.theme:switch-theme preset) (capture s (format nil "~A-~(~A~)" name preset)))
                (generix.theme:switch-theme theme) (pump s))
              (idle-check s win)
              (hn::hn-comment-tree-select-index (node :tree) 1 :notify t)
              (hn::save-comment app) (hn::save-post app)
              (let ((north (v)) (n (length (f::calls http))))
                (click :match-feed) (click :match-lemmy)
                (run-check "Feed restores Lemmy selection without loading anything"
                  (and (eq north (v)) (= n (length (f::calls http)))
                       (equal "lemmy/north.example.org/comment/12" (hn::view-selected north))))
                (hn::show-mode app :source) (pump s)
                (when (> width 1000) (capture s "lemmy-source"))
                (setf (ui-value (node :lemmy-server)) "south.example.org")
                (f::source-key (v) app 51) (settle s app)
                (run-check "All on a second server never inherits the first server's read or saved state"
                  (let ((other (first (hn::view-posts (v)))))
                    (and (equal "lemmy/south.example.org/post/42" (hn:story-id other))
                         (not (hn:story-read-p other)) (not (hn:story-saved-p other))
                         (not (node :lemmy-inbox)))))
                (open-first)
                (run-check "Two #42 posts and two #11 replies never mix"
                  (and (equal "lemmy/south.example.org/comment/11" (hn::view-selected (v)))
                       (equal "Different reply on the second server." (hn:comment-text (hn::selected (v))))
                       (equal "lemmy/north.example.org/comment/12" (hn::view-selected north))
                       (= 3 (length (hn::lemmy-inbox app))))))
              (click :unread)
              (run-check "Unread includes only unread community entries"
                (and (= 2 (length (inbox))) (equal "lemmy/north.example.org/post/43" (f::doc-id (first (inbox))))))
              (click :inbox)
              (when (> width 1000) (capture s "lemmy-inbox"))
              (let ((n (length (f::calls http))))
                (f::toggle-offline app)
                (f::open-row app (second (inbox))) (settle s app)
                (run-check "Offline Inbox opens the cached post in its original instance"
                  (and (equal "north.example.org" (hn::lemmy-view-instance (v)))
                       (equal "lemmy/north.example.org/post/43" (hn:story-id (hn::view-story (v))))))
                (click :lemmy-inbox)
                (remhash :lemmy-store (f::source-data app))
                (click :saved-replies) (open-first)
                (run-check "Removing a community offline preserves the saved submission and reply chain"
                  (and (null (hn::load-communities)) (= n (length (f::calls http)))
                       (equal '("lemmy/north.example.org/comment/11" "lemmy/north.example.org/comment/12")
                              (mapcar #'hn:comment-id (hn::view-comments (v))))
                       (equal "https://radio.example.org/comment/22" (hn::permalink (hn::selected (v))))
                       (= 1 (length (hn:hn-saved-stories-list (hn::store-state (hn::load-store :lemmy)))))))))))
      (s:destroy-desktop-session s))))

(defun exercise-lemmy ()
  (with-temp-dir (dir "lemmy-" :in "build/")
    (let ((f::*storage-root* dir)) (lemmy-checks))
    (lemmy-screen dir 1380 :litho-stone "lemmy"))
  (with-temp-dir (dir "lemmy-" :in "build/") (lemmy-screen dir 410 :litho-charcoal "lemmy-narrow")))
