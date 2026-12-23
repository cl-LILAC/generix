;;;; Loaded by test-folio-hn.lisp to exercise both networks in a single reader.
(in-package #:generix.folio-hn-tests)

(defun lobster-fixture (file)
  (uiop:read-file-string (merge-pathnames file #p"tests/fixtures/folio-lobsters/")))

(defun lobster-http (&optional overrides)
  (make-instance 'f:mock-smallweb-backend :responses
    (append overrides
      (loop for (path file) in '(("hottest" "listing") ("active" "listing") ("newest" "listing")
                                 ("t/lisp" "listing") ("page/2" "page2") ("t/lisp/page/2" "page2")
                                 ("s/aa0bx1" "thread") ("s/abc012" "empty"))
            collect (cons (f::cat "https://lobste.rs/" path ".json")
                          (f::utf8 (lobster-fixture (f::cat file ".json"))))))))

(defun lobster-result (http &optional story)
  (let ((op (hn::make-operation :backend (make-instance 'hn::lobsters-backend :transport http)
                               :kind (if story :thread :feed)
                               :subject (or story '(:hottest "" 1)))))
    (f::transaction (make-instance 'hn::adapter) (f::make-request :kind op))))

(defun lobster-provider-checks ()
  (let* ((http (lobster-http))
         (posts (hn::listing-stories (f::result-data (lobster-result http))))
         (s (first posts))
         (thread (f::result-data (lobster-result http s)))
         (comments (hn::discussion-comments thread)))
    (run-check "Lobsters tags, short IDs, public links and self posts"
      (and (= 3 (length posts)) (equal '("lisp" "linux" "graphics") (hn::story-tags s))
           (equal "https://lobste.rs/s/aa0bx1" (hn::permalink s))
           (equal "s/aa0bx1" (hn::native-id (hn::namespaced (hn:story-id s))))
           (equal "lobste.rs" (hn:story-domain (third posts)))
           (equal "What did you change this year?" (hn:story-text (third posts)))))
    (run-check "Browser link accepts mixed-case schemes without changing the article suffix"
      (equal (hn::article-url s) "https://SBCL.ORG:443/blog/generix-wayland-compositor"))
    (run-check "Offset dates compare in UTC"
      (= (hn:story-time s) (hn::lobsters-time "2026-12-21T13:46:32Z")))
    (run-check "Parent IDs restore nested replies with sanitized deleted and missing parents"
      (and (= 6 (hn::reply-count comments))
           (equal '(0 1 2 0 0 0 1) (mapcar #'hn:comment-depth comments))
           (hn:comment-op-p (second comments))
           (equal "[deleted]" (hn:comment-text (fifth comments)))
           (equal "[parent unavailable]" (hn:comment-text (sixth comments)))
           (equal "c/absent" (hn:comment-parent-id (seventh comments)))))
    (run-check "Empty discussion is a successful response"
      (null (hn::discussion-comments (f::result-data (lobster-result http (second posts))))))
    (run-check "A cycle, mismatched discussion or invalid ID never becomes a comment tree"
      (and (every (lambda (file)
                    (fails (lambda () (lobster-result
                      (lobster-http (list (cons "https://lobste.rs/s/aa0bx1.json"
                                               (f::utf8 (lobster-fixture file))))) s))))
                  '("cycle.json" "empty.json"))
           (fails (lambda () (hn::lobsters-id "s/" "../evil")))))
    (run-check "Tags and page numbers are validated before issuing requests"
      (and (equal "https://lobste.rs/page/2.json" (hn::lobsters-list-url :hottest "" 2))
           (equal "https://lobste.rs/t/c++.json" (hn::lobsters-list-url :tag "c++" 1))
           (equal "https://lobste.rs/newest/page/3.json" (hn::lobsters-list-url :newest "" 3))
           (equal "https://lobste.rs/t/lisp/page/2.json" (hn::lobsters-list-url :tag "lisp" 2))
           (fails (lambda () (hn::lobsters-list-url :tag "lisp/other" 1)))
           (fails (lambda () (hn::lobsters-list-url :active "" 101)))))
    (run-check "A redirected request cannot leave Lobsters"
      (let ((h (lobster-http (list (cons "https://lobste.rs/hottest.json"
                                         (f::make-result :status :redirect :meta "https://hn.algolia.com/"))))))
        (and (fails (lambda () (lobster-result h))) (= 1 (length (f::calls h))))))
    (run-check "HTTP 429 stops immediately with a rate-limit warning"
      (let ((h (lobster-http
                 (list (cons "https://lobste.rs/hottest.json"
                             (lambda (req)
                               (f::http-result
                                 (f::utf8 (with-output-to-string (out)
                                   (with-input-from-string (in (lobster-fixture "limited.http"))
                                     (loop for line = (read-line in nil) while line
                                           do (write-string (f::crlf line) out)))))
                                 (f::request-url req) nil)))))))
        (and (handler-case (progn (lobster-result h) nil)
               (error (e) (search "Rate limited" (princ-to-string e))))
             (= 1 (length (f::calls h))))))
    (run-check "Clip preview and agent keep the exact Lobsters reply link"
      (let ((reply (second comments)))
        (and (search "https://lobste.rs/c/c00001" (hn::clip-markdown s reply))
             (search "https://lobste.rs/c/c00001" (ag:packet-markdown (ag:serialize-for-agent reply))))))
    (run-check "Lobsters saves cannot be imported as HN records"
      (let ((store (hn::make-store)))
        (hn::toggle-reply store s comments (third comments))
        (let* ((data (hn::records store)) (copy (hn::restore-records data :lobsters)))
          (and (fails (lambda () (hn::restore-records data)))
               (= 3 (length (hn::reply-chain (first (hn::store-replies copy)))))
               (not (hn::toggle-reply copy s comments (third comments)))))))
    (run-check "Match keys normalize scheme, host and default port only"
      (let ((k (hn::article-key "HTTPS://Example.ORG:443/A?a=1&b=2#X")))
        (and (equal k "https://example.org/A?a=1&b=2#X")
             (notany (lambda (url) (equal k (hn::article-key url)))
                     '("https://example.org/a?a=1&b=2#X" "https://example.org/A?b=2&a=1#X"
                       "https://example.org/A?a=1&b=2#x" "https://example.org/A?a=1&b=2"
                       "https://example.org:444/A?a=1&b=2#X" "http://example.org/A?a=1&b=2#X")))))
    (run-check "A cached Atom entry keeps its original link and fragment"
      (let* ((atom "<feed xmlns='http://www.w3.org/2005/Atom'><title>F</title><entry><id>tag:x</id><title>A</title><link href='https://EXAMPLE.org:443/One#two'/></entry></feed>")
             (docs (f:sw-decode (make-instance 'f::feed) (f::make-request :url "https://example.org/feed")
                                (f::make-result :data atom))))
        (with-temp-dir (dir "atom-" :in "build/")
          (let ((path (merge-pathnames "entry.json" dir)))
            (f::write-records path (list (f::pack-doc (second docs))))
            (equal "https://example.org/One#two"
                   (hn::entry-key (f::unpack-doc (first (f::read-records path)))))))))
    (run-check "Private hosts, ambiguous numeric addresses and non-web links stay separate"
      (notany #'hn::article-key
        '("http://10.1.2.3/" "http://localhost/" "http://localhost.localdomain/" "http://127.1/"
          "http://router/" "http://0x7f.0.0.1/" "https://user@example.org/" "gopher://example.org/")))))

(defun matching-feed (app)
  (let* ((url "https://example.org/feed")
         (body "<rss><channel><title>Systems Notebook</title><item><title>A closer look at compositor redraws</title><link>https://sbcl.org/blog/generix-wayland-compositor</link><description>We instrumented the redraw path and measured allocations in the compositor.</description></item><item><title>No link</title></item></channel></rss>")
         (docs (f:sw-decode (make-instance 'f::feed) (f::make-request :url url) (f::make-result :data body))))
    (run-check "Linkless feed entries never match the feed URL" (not (hn::entry-key (third docs))))
    (f::remember (f::library-of app) url (f::make-result :data docs))
    (second docs)))

(defun lobster-screen (dir width theme name)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "legacy" dir))
         (generix.settings:*auto-save-config-p* nil)
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      ;; Short enough for the folded thread to scroll.
                                      :width width :height (if (< width 500) 560 840) :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s) (backend (make-instance 'fixture)) (http (lobster-http))
         (lobsters (make-instance 'hn::lobsters-backend :transport http)))
    (unwind-protect
        (progn
          (generix.theme:switch-theme theme)
          (let* ((win (invoke-command 'f:open-smallweb nil)) (app (w:native-window-app win))
                 (entry (matching-feed app)))
            (labels ((v () (f::source app))
                     (node (id) (f::widget app id))
                     (click (id) (generix.ui::activate (node id)) (settle s app))
                     (open-first ()
                       (hn::open-post app (hn::hn-story-list-selected (node :hn-list))) (settle s app))
                     (selected () (hn::view-selected (v)))
                     (reload () (hn::refresh-listing app) (settle s app))
                     (choose (i) (hn::hn-comment-tree-select-index (node :tree) i :notify t)))
              (pump s)
              (hn::open-feed app :top :backend backend) (settle s app) (open-first)
              (hn::fold-comments app)
              (let ((hn-view (v)))
                (hn::open-feed app :hottest :backend lobsters) (settle s app)
                (run-check "Lobsters lists and highlighting have no unread or thread side effects"
                  (hn::move app 1) (hn::move app -1)
                  (and (= 1 (length (f::calls http))) (= 3 (length (hn::view-posts (v))))
                       (not (f::read-p app entry)) (not (hn::view-story (v)))))
                (click :load-more)
                (run-check "Loading more appends the correct second page and reloading restores the first"
                  (let ((ids (mapcar #'hn:story-id (hn::view-posts (v)))))
                    (and (= 2 (hn::lobsters-view-page (v))) (member "s/def345" ids :test #'equal)
                         (> (length ids) 3) (equal ids (remove-duplicates ids :test #'equal))
                         (progn (reload) (= 1 (hn::lobsters-view-page (v)))) (= 3 (length (hn::view-posts (v)))))))
                (f::go-to app "Lisp") (settle s app)
                (run-check "A typed tag and loading more preserve the tag"
                  (and (eq :tag (hn::view-feed (v))) (equal "lisp" (hn::view-query (v)))
                       (equal "Lobsters / #lisp" (ui-value (node :address)))
                       (progn (click :load-more) (equal "https://lobste.rs/t/lisp/page/2.json" (first (f::calls http))))))
                (reload)
                (when (< width 500) (capture s "lobsters-list-narrow"))
                (open-first)
                (run-check "One RSS story links two independent full-width discussions"
                  (and (node :match-hn) (node :match-feed) (node :match-lobsters)
                       (discussion-fills-pane-p app)
                       (eq entry (hn::matched-entry app (v))) (not (f::read-p app entry))
                       (= 23 (hn:story-score (hn::view-story (v))))
                       (= 548 (hn:story-score (hn::view-story hn-view)))))
                (capture s name)
                (when (uiop:getenvp "GENERIX_FOLIO_THEMES")
                  (dolist (preset '(:motif-crimson :motif-indigo :motif-obsidian :motif-broica
                                    :motif-parchment :genera-beos :amiga-wb3 :litho-botanical
                                    :litho-charcoal :litho-stone))
                    (generix.theme:switch-theme preset)
                    (capture s (format nil "~A-~(~A~)" name preset)))
                  (generix.theme:switch-theme theme) (pump s))
                (idle-check s win)
                (choose 1) (hn::fold-comments app) (pump s)
                (ui-scroll-to (node :scroll) :y 38) (pump s)
                (let ((lv (v)) (n (length (f::calls http))) (scroll-y (f::offset app)))
                  (click :match-hn)
                  (run-check "Switch back to HN restores the exact folded thread"
                    (and (eq hn-view (v)) (= 42002001 (selected))
                         (hn:comment-collapsed-p (hn::selected (v))) (= 2 (calls backend))))
                  (when (> width 1000) (capture s "matched-hn"))
                  (click :match-feed)
                  (run-check "Only opening Feed marks the feed item read"
                    (and (eq entry (f::shown app)) (f::read-p app entry) (node :match-lobsters)))
                  (when (> width 1000) (capture s "matched-feed"))
                  (click :match-lobsters)
                  (run-check "Lobsters focus, tag, fold and selected child survive both switches without I/O"
                    (and (eq lv (v)) (equal "c/c00001" (selected)) (hn:comment-collapsed-p (hn::selected (v)))
                         (eq :tag (hn::view-feed (v))) (= 2 (calls backend)) (= n (length (f::calls http)))))
                  (run-check "Switching back restores the scroll position independently"
                    (and (or (> width 1000) (plusp scroll-y)) (= scroll-y (f::offset app))))
                  (hn::show-mode app :story) (pump s)
                  (when (> width 1000) (capture s "matched-story"))
                  (hn::show-mode app :source) (pump s)
                  (when (> width 1000) (capture s "matched-source"))
                  (click :separate)
                  (remhash :separate (f::source-data app))
                  (run-check "Separate persists locally and changes neither discussion"
                    (and (not (node :match-hn)) (not (hn::matched-entry app (v)))
                         (not (hn::separated-p app (hn::view-story hn-view)))))
                  (click :separate)
                  (run-check "Restore brings back the same article and both discussions"
                    (and (node :match-hn) (eq entry (hn::matched-entry app (v)))))
                  (hn::show-mode app :discussion) (pump s)
                  (hn::save-comment app) (hn::save-post app)
                  (let ((fresh (hn::load-store :lobsters)) (other (hn::load-store)))
                    (run-check "Offline saves and read flags remain provider-scoped"
                      (and (equal '("s/aa0bx1") (mapcar #'hn:story-id (hn:hn-saved-stories-list (hn::store-state fresh))))
                           (gethash "s/aa0bx1" (hn:hn-state-read-ids (hn::store-state fresh)))
                           (not (gethash 42001001 (hn:hn-state-read-ids (hn::store-state fresh))))
                           (gethash 42001001 (hn:hn-state-read-ids (hn::store-state other)))
                           (not (hn::store-replies other)))))
                  (f::toggle-offline app)
                  (remhash :lobsters-store (f::source-data app))
                  (f::choose (node :feeds) :replies) (settle s app) (open-first)
                  (run-check "Reopen Lobsters reply and parents offline without replacing a live thread"
                    (and (equal '("c/p00001" "c/c00001") (mapcar #'hn:comment-id (hn::view-comments (v))))
                         (= n (length (f::calls http))) (not (node :match-hn)) (discussion-fills-pane-p app)))
                  (f::toggle-offline app)
                  (hn::open-feed app :newest :backend lobsters) (settle s app)
                  (hn::move app 1) (open-first)
                  (run-check "Identical titles with different targets stay separate"
                    (and (hn::view-loaded (v)) (null (hn::view-comments (v))) (not (node :match-hn))
                         (not (hn::matched-entry app (v)))))
                  ;; Follow an indexed listing before ever opening its detail.
                  (clrhash (f::article-index app))
                  (hn::open-feed app :active :backend lobsters) (settle s app)
                  (let ((before (length (f::calls http))))
                    (f::visit app entry) (pump s)
                    (click :match-lobsters)
                    (run-check "Feed to unopened listing requests only the chosen detail"
                      (and (hn::view-loaded (v)) (eq :active (hn::view-feed (v)))
                           (= (1+ before) (length (f::calls http))) (= 2 (calls backend)))))
                  (let* ((answer (f::make-result :no-store t :data (f::utf8 (lobster-fixture "thread.json"))))
                         (restricted (lobster-http (list (cons "https://lobste.rs/s/aa0bx1.json" answer)))))
                    (hn::open-feed app :hottest :backend
                                   (make-instance 'hn::lobsters-backend :transport restricted))
                    (settle s app) (open-first)
                    (run-check "Display-only Lobsters detail cannot join an article, save, clip or reach an agent"
                      (and (hn::view-restricted (v)) (not (node :match-feed))
                           (not (gethash "s/aa0bx1" (f::article-index app)))
                           (fails (lambda () (hn::save-comment app)))
                           (fails (lambda () (hn::clip-preview app)))
                           (fails (lambda () (hn::handoff app :agent)))))))))))
      (s:destroy-desktop-session s))))

(defun exercise-lobsters ()
  (lobster-provider-checks)
  (with-temp-dir (dir "lobsters-" :in "build/") (lobster-screen dir 1380 :litho-stone "lobsters"))
  (with-temp-dir (dir "lobsters-" :in "build/") (lobster-screen dir 410 :litho-charcoal "lobsters-narrow")))
