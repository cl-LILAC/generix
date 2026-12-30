;;;; Folio fixtures use private state and an isolated headless desktop.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.folio-hn-tests
  (:use #:cl #:generix.ui #:generix.protocol #:generix.test-helpers)
  (:local-nicknames (#:f #:generix.smallweb) (#:s #:generix.session)
                    (#:hn #:generix.folio-hn) (#:dm #:generix.desktop-menu)
                    (#:ag #:generix.agentic)
                    (#:w #:generix.windows) (#:wb #:generix.workbench)))
(in-package #:generix.folio-hn-tests)

(defun pump (s &optional (count 4) (timeout 8))
  (dotimes (i count) (s:session-step s :timeout-ms timeout)))

(defun capture (s name)
  (s:session-sync-workspace s :force t)
  (pump s 6)
  (capture-session-png s (format nil "build/folio-~A.png" name)))

(defun idle-check (s win)
  (let* ((app (w:native-window-app win)) (root (ui-app-root app))
         (canvas (w:native-window-canvas win)) (theme (generix.theme:active-theme))
         (saved (s::next-widget-poll s)))
    (unwind-protect
         (progn
           ;; Keep unrelated asynchronous system telemetry outside the sample.
           (setf (s::next-widget-poll s) most-positive-fixnum)
           (generix.notifications:dismiss-notification :all)
           (pump s 48 0)
           (sb-ext:gc :full t)
           (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
           (dotimes (i 16) (ui-render root canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 60) (ui-render root canvas theme root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (record-check "60 warmed full reader paints allocate 0 B" (zerop bytes) bytes)))
           ;; As with Settings, warm after GC. GET-BYTES-CONSED also
           ;; charges finalizers that were still running when GC returned.
           (sb-ext:gc :full t)
           (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
           (pump s 80 0)
           (let ((paints (ui-paint-count root)) (uploads (ui-upload-count root))
                 (before (settled-heap-bytes)))
             (pump s 4096 0)
             (let ((bytes (- (settled-heap-bytes) before)))
               (record-check "4096 idle steps allocate 0 B without paint or upload"
                             (and (zerop bytes) (= paints (ui-paint-count root))
                                  (= uploads (ui-upload-count root))) bytes))))
      (setf (s::next-widget-poll s) saved))))


(defun fails (fn) (handler-case (progn (funcall fn) nil) (error () t)))

(defun migration (dir)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "hn-state.sexp" dir))
         (new (f::storage "hacker-news")) (legacy hn:*hn-state-path*)
         (post (hn:make-hn-story :id 54 :title "Test" :by "test" :text "A note λ" :descendants 17))
         (shelf (f::make-shelf :read '("54") :saved (list (first (f::samples))))))
    (run-check "The HN clipping directory follows Folio’s Notes root unless overridden"
      (let ((f::*notes-root* dir) (hn:*hn-notes-directory* nil))
        (and (equal (merge-pathnames "Clippings/HN/" dir) (hn::resolve-hn-notes-directory))
             (let ((hn:*hn-notes-directory* dir)) (equal dir (hn::resolve-hn-notes-directory))))))
    (f::persist shelf)
    (run-check "Missing input does not publish a migration"
      (and (equal "missing" (hn::store-origin (hn::load-store))) (not (probe-file new))))
    (run-check "Corrupt, truncated, unsafe and future inputs fail without a completion marker"
      (every (lambda (text)
               (f::atomic-write legacy text)
               (and (fails #'hn::load-store) (not (probe-file new))))
             '("" "(" "(:version 1)" "#.(error)" "(:version 2 :read-ids () :seen-comment-counts () :saved-stories ())"
               "(:version 1 :read-ids () :seen-comment-counts ((3 . -1)) :saved-stories ())")))
    (f::atomic-write legacy "(:version 1 :read-ids () :seen-comment-counts () :saved-stories ())")
    (run-check "A valid empty store is distinct from missing or unreadable input"
      (equal "empty" (hn::store-origin (hn::load-store))))
    (delete-file new)
    ;; Freeze the v1 wire format here. Folio never writes the original file.
    (f::atomic-write legacy
      "(:version 1 :read-ids (54) :seen-comment-counts ((54 . 17))
        :saved-stories ((:id 54 :title \"Test\" :by \"test\" :descendants 17 :text \"A note λ\" :kind :story)))")
    (let ((original (uiop:read-file-string legacy)) (library (uiop:read-file-string (f::storage "library"))))
      (f::atomic-write (merge-pathnames ".folio-interrupted" new) "[1,")
      (run-check "Restart imports scoped keys, read flags, saved text and comment deltas"
        (let* ((store (hn::load-store)) (state (hn::store-state store)))
          (setf (hn:story-descendants post) 25)
          (hn:hn-decorate-story-with-state state post)
          (and (search "hn/news.ycombinator.com/54" (uiop:read-file-string new))
               (equal (hn::store-origin store) "imported") (hn:story-read-p post) (hn:story-saved-p post)
               (= 8 (hn:story-new-comments-delta post))
               (equal "A note λ" (hn:story-text (first (hn:hn-saved-stories-list state)))))))
      (run-check "Reruns preserve newer edits and both originals"
        (let ((store (hn::load-store)))
          (hn:hn-toggle-story-saved (hn::store-state store) post)
          (hn::commit-store store)
          (and (not (hn:hn-saved-stories-list (hn::store-state (hn::load-store))))
               (equal original (uiop:read-file-string legacy))
               (equal library (uiop:read-file-string (f::storage "library"))))))
      (run-check "A corrupt new store never triggers reimport over newer edits"
        (f::atomic-write new "[1]")
        (fails #'hn::load-store)))))

(defclass fixture (hn:mock-hn-backend) ((calls :initform 0 :accessor calls)))
(defmethod hn:hn-fetch-comments :before ((b fixture) story &key max-count max-depth)
  (declare (ignore story max-count max-depth)) (incf (calls b)))
(defmethod hn:hn-fetch-feed :before ((b fixture) feed &key limit)
  (declare (ignore feed limit)) (incf (calls b)))

(defun settle (s app)
  (loop repeat 100 while (f::active app) do (pump s 1 5))
  (pump s)
  (when (f::active app) (error "Job did not finish.")))


(defun provider-checks ()
  (run-check "API destinations reject downgrades, arbitrary ports, credentials and foreign origins"
    (and (hn::permitted-api-p "https://hn.algolia.com/api/v1/items/1")
         (notany (lambda (url) (ignore-errors (hn::permitted-api-p url)))
                 '("http://hn.algolia.com/" "https://other.test/" "https://hn.algolia.com:8080/"
                   "https://x@hn.algolia.com/" "https://hn.algolia.com.evil.test/"))))
  (run-check "Every Algolia listing URL passes Folio's checked transport"
    (let ((backend (make-instance 'hn:firebase-hn-backend)))
      (every (lambda (feed) (hn::permitted-api-p (hn::%algolia-feed-url backend feed 30)))
             '(:top :best :new :ask :show))))
  (run-check "A duplicate submission cannot replace a listing"
    (let* ((backend (make-instance 'hn:firebase-hn-backend :json-reader
                      (lambda (url)
                        (declare (ignore url))
                        (generix.json:parse-json
                          "{\"hits\":[{\"objectID\":\"7\",\"title\":\"A\"},{\"objectID\":\"7\",\"title\":\"B\"}]}"))))
           (op (hn::make-operation :kind :feed :backend backend :subject :top)))
      (fails (lambda () (f::transaction (make-instance 'hn::adapter) (f::make-request :kind op))))))
  (run-check "Rate limits are distinct and no-store survives transport"
    (flet ((response (header)
             (f::http-result (f::utf8 (f::crlf (f::crlf header))) "https://hn.algolia.com/" nil)))
      (and (handler-case (response "HTTP/1.1 429 Too Many Requests") (f::rate-limited () t))
           (f::result-no-store (response (f::cat (f::crlf "HTTP/1.1 200 OK") "Cache-Control: no-store"))))))
  (run-check "A clip keeps the exact reply permalink and treats Notes markup as plain text"
    (let* ((raw (f::cat "$" "{do_something()} [[Page]]"))
           (s (hn:make-hn-story :id 41 :title raw :by "reader" :text raw))
           (c (hn:make-hn-comment :id 42 :story-id 41 :text raw :by "another"))
           (md (hn::clip-markdown s c)))
      (and (search (hn:hn-story-hn-url 42) md) (not (search (f::cat "$" "{") md))
           (not (search "[[Page]]" md))
           (progn (setf (hn:comment-story-id c) 4) (fails (lambda () (hn::clip-markdown s c)))))))
  (run-check "Firebase jobstories is a real feed and preserves job type"
    (let* ((urls nil)
           (b (make-instance 'hn:firebase-hn-backend :json-reader
                (lambda (url)
                  (push url urls)
                  (if (search "jobstories.json" url) #(15)
                      (generix.json:parse-json "{\"id\":15,\"type\":\"job\",\"title\":\"Hiring\"}")))))
           (stories (hn:hn-fetch-feed b :jobs)))
      (and (= 2 (length urls)) (eq :job (hn:story-kind (first stories))))))
  (run-check "Only validated HTTP(S) submissions can become Story links"
    (and (hn::article-url (hn:make-hn-story :url "https://example.org/story"))
         (notany (lambda (url) (hn::article-url (hn:make-hn-story :url url)))
                 '("sample:ridge" "gopher://example.org/" "https://user@example.org/"))))
  (run-check "A conflicting Algolia parent or story cannot be rewritten as a valid reply"
    (every (lambda (field)
             (let ((backend (make-instance 'hn:firebase-hn-backend :json-reader
                              (lambda (url)
                                (unless (search "/items/" url) (error "No fallback."))
                                (generix.json:parse-json
                                  (format nil "{\"id\":7,\"children\":[{\"id\":8,\"~A\":99,\"text\":\"test\"}]}" field))))))
               (fails (lambda () (hn:hn-fetch-comments backend (hn:make-hn-story :id 7))))))
           '("parent_id" "story_id")))
  (run-check "Malformed, cross-thread and duplicate replies cannot be committed"
    (let* ((s (hn:make-hn-story :id 1)) (c (hn:make-hn-comment :id 2 :story-id 1 :parent-id 1)))
      (and (fails (lambda () (hn::validate-tree s (list c c))))
           (progn (setf (hn:comment-story-id c) 3) (fails (lambda () (hn::validate-tree s (list c)))))
           (progn (setf (hn:comment-story-id c) 1 (hn:comment-parent-id c) 5)
                  (fails (lambda () (hn::validate-tree s (list c)))))))))

(defun reliability (s app)
  (let ((v (f::source app)))
    (run-check "Agent and Inspect keep the typed selection and comment source"
      (let ((c (hn::target app)))
        (and (typep c 'hn:hn-comment) (= 42002006 (hn:comment-id c))
             (search "42002006" (generix.agentic:packet-markdown (generix.agentic:serialize-for-agent c))))))
    (run-check "A late commenter profile cannot cover the newly selected reply"
      (let ((c (hn::selected v)))
        (hn::request app :commenter c)
        (hn::move app -1)
        (settle s app)
        (and (not (f::modal-p app))
             (not (eql (hn:comment-id c) (hn::view-selected v)))
             (progn (hn::move app 1) (eq c (hn::selected v))))))
    (run-check "Story links and Boosted Only have independent f bindings"
      (hn::show-mode app :story)
      (f::source-key v app 102)
      (and (f::hints app) (not (hn::view-boosted v))
           (progn (f::cancel-load app) (hn::show-mode app :discussion) t)))
    (run-check "A superseded list and detail error cannot reach the current pane"
      (let* ((post (hn::view-story v))
             (op (hn::make-operation :backend (hn::view-backend v) :kind :thread :subject post))
             (bad (f::make-result :status :error :meta "late error")))
        (setf (hn::view-detail-token v) (hn::copy-operation op))
        (f::source-deliver v app op bad)
        (f::source-deliver v app (hn::make-operation :backend (hn::view-backend v) :kind :feed :subject :top) bad)
        (not (equal "late error" (ui-label-text (f::widget app :status))))))
    (run-check "Profile fetch is explicit and preserves the thread"
      (hn::request app :user (hn:story-by (hn::view-story v)))
      (settle s app)
      (and (f::modal-p app) (progn (f::cancel-load app) (= 42002006 (hn::view-selected v)))))
    (run-check "A rapid feed switch to search cannot deliver the old list"
      (hn::open-feed app :new)
      (hn::open-feed app :search :query "sbcl")
      (settle s app)
      (and (eq :search (hn::view-feed (f::source app)))
           (equal '(42001001) (mapcar #'hn:story-id (hn::view-posts (f::source app))))))
    (run-check "Changing mute and boost rules rebuilds the list without I/O"
      (hn::open-feed app :top) (settle s app)
      (let ((hn:*hn-mute-domains* '("lwn.net"))
            (hn:*hn-boost-predicates* (list (cons "Lisp" (lambda (post) (equal "lisper" (hn:story-by post)))))))
        (hn::rebuild-list app)
        (and (not (find 42001002 (hn::stories (f::source app) app) :key #'hn:story-id))
             (progn (f::source-key (f::source app) app 102)
                    (equal '(42001001) (mapcar #'hn:story-id (hn::stories (f::source app) app))))
             (not (f::active app)))))
    (run-check "One worker coalesces requests per lane and prioritizes a visible detail"
      (let* ((v (f::source app)) (p (first (hn::view-posts v))))
        (setf (hn::view-story v) p)
        (hn::request app :feed :top) (hn::request app :feed :top)
        (hn::request app :thread p) (hn::request app :feed :top)
        (and (equal '(:detail :list) (mapcar (lambda (p) (f::request-lane (cdr p))) (f::pending app)))
             (progn (settle s app) (hn::view-loaded v)) (hn::view-posts v))))
    (run-check "No-store discussions block saving, clipping and agent handoff"
      (let ((v (f::source app)))
        (setf (hn::view-restricted v) t)
        (and (fails (lambda () (hn::save-post app))) (fails (lambda () (hn::clip-preview app)))
             (fails (lambda () (hn::handoff app :agent))))))
    (run-check "Going offline before delivery suppresses both successful and failed jobs"
      (hn::open-feed app :best) (f::toggle-offline app) (settle s app)
      (and (not (hn::view-posts (f::source app))) (f::offline-p app)
           (progn (f::toggle-offline app) t)))))

(defun big-tree (app)
  (let* ((v (f::source app)) (s (hn:make-hn-story :id 99 :title "Long thread" :descendants 120))
         (old generix.canvas:*ui-font-size*)
         (comments (loop for i below 120 for depth = (mod i 8)
                         collect (hn:make-hn-comment :id (+ 100 i) :story-id 99 :depth depth
                                   :parent-id (if (zerop depth) 99 (+ 99 i))
                                   :by "reader" :text "A long comment to exercise retained text layout and folding."))))
    (setf (hn::view-story v) s (hn::view-comments v) (hn::validate-tree s comments) (hn::view-loaded v) t)
    (f::draw-page app)
    (unwind-protect
         (run-check "120 replies retain folds and selection through a width and font change"
           (let ((tree (f::widget app :tree)))
             (ui-measure tree 710 550)
             (hn::hn-comment-tree-select-index tree 32 :notify t)
             (hn::fold-comments app t)
             (generix.theme::ui-font-size-changed nil (+ old 2))
             (ui-measure tree 286 420)
             (and (= 15 (length (hn::ctree-blocks tree)))
                  (= 132 (hn:comment-id (hn::hn-comment-tree-selected tree)))
                  (= 286 (hn::ctree-cached-width tree)))))
      (generix.theme::ui-font-size-changed nil old))))


(defun discussion-fills-pane-p (app)
  (let ((tree (f::widget app :tree)) (scroll (f::widget app :scroll)))
    (and tree (= (ui-x tree) (ui-x scroll))
         (= (ui-w tree) (generix.ui::viewport-width scroll) (hn::ctree-cached-width tree)))))

(defun screen (dir width theme name)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "state" dir))
         (hn:*hn-notes-directory* dir) (generix.settings:*auto-save-config-p* nil)
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      :width width :height 840 :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s) (backend (make-instance 'fixture)))
    (unwind-protect
         (progn
           (generix.theme:switch-theme theme)
           (let* ((win (invoke-command 'f:open-smallweb nil)) (app (w:native-window-app win)))
             (flet ((key (code) (w:app-handle-key app win (s:session-engine s) 0 code 0 1))
                    (node (id) (f::widget app id)) (v () (f::source app)))
               (pump s)
               (run-check "The Lisp launcher and command share Folio, backend and feed"
                 (let ((hn:*hn-backend* backend))
                   (and (eq win (generix.hacker-news:open-hacker-news :backend backend :feed :top))
                        (eq win (invoke-command 'generix.front-panel::open-hacker-news nil))
                        (eq backend (hn::view-backend (v))) (eq :top (hn::view-feed (v))))))
               (settle s app)
               (run-check "Highlighting is local, Enter requests one discussion even on duplicate opens"
                 (key 106) (key 107)
                 (let ((n (calls backend)) (story (hn::hn-story-list-selected (node :hn-list))))
                   (key #xff0d) (hn::open-post app story) (settle s app)
                   (and (= 1 n) (= 2 (calls backend)) (= 7 (length (hn::view-comments (v))))
                        (null (f::shelf-sources (f::library-of app))))))
               (capture s name)
               (run-check "Discussion wraps at the reader's full viewport width"
                 (discussion-fills-pane-p app))
               (when (uiop:getenvp "GENERIX_FOLIO_THEMES")
                 (dolist (preset '(:motif-crimson :motif-indigo :motif-obsidian :motif-broica
                                   :motif-parchment :genera-beos :amiga-wb3 :litho-botanical))
                   (generix.theme:switch-theme preset)
                   (capture s (format nil "~A-~(~A~)" name preset)))
                 (generix.theme:switch-theme theme)
                 (pump s))
               (run-check "The alternate Litho theme preserves the selected discussion"
                 (generix.theme:switch-theme (if (eq theme :litho-stone) :litho-charcoal :litho-stone))
                 (capture s (if (> width 1000) "hn-dark" "hn-narrow-light"))
                 (generix.theme:switch-theme theme)
                 (pump s)
                 (and (ui-visible-p (node :right))
                      (= 42002001 (hn:comment-id (hn::hn-comment-tree-selected (node :tree))))))
               (when (> width 1000)
                 (idle-check s win)
                 (let ((split-width (ui-w (node :tree)))
                       (split-height (hn::ctree-total-h (node :tree))))
                   (f::toggle-list app)
                   (capture s "hn-expanded")
                   (run-check "Hiding the list gives its space to the discussion"
                     (and (> (ui-w (node :tree)) split-width)
                          (discussion-fills-pane-p app)))
                   (generix.ui::activate (node :source-toggle))
                   (capture s "hn-full")
                   (run-check "Hiding both navigation panes rewraps the discussion into fewer lines"
                     (and (discussion-fills-pane-p app)
                          (< (hn::ctree-total-h (node :tree)) split-height)))
                   (generix.ui::activate (node :source-toggle)) (pump s)
                   (hn::show-mode app :story) (pump s)
                   (run-check "Story retains its reading column"
                     (< (ui-w (node :article)) (generix.ui::viewport-width (node :scroll))))
                   (hn::show-mode app :discussion) (pump s)
                   (f::toggle-list app) (pump s)
                   (run-check "Restoring the list reflows the same selected reply"
                     (and (discussion-fills-pane-p app) (= split-width (ui-w (node :tree)))
                          (= 42002001 (hn::view-selected (v))) (= 2 (calls backend)))))
                 (run-check "Reader controls target the displayed story while browsing another row"
                   (let ((opened nil) (post (hn::view-story (v))))
                     (let ((f::*open-browser* (lambda (url) (setf opened url))))
                       (hn::show-mode app :source)
                       (key 104) (key 106)
                       (generix.ui::activate (node :bridge))
                       (key 104) (key 107) (key 122)
                       (hn::show-mode app :discussion)
                       (and (equal opened (hn:story-url post))
                            (not (hn:comment-collapsed-p (first (hn::view-comments (v)))))))))
                 (run-check "A folded branch and selected reply survive a feed round trip"
                   (key 122) (key 106) (key 106)
                   (let ((id (hn::view-selected (v))))
                     (f::open-row app (second (f::examples app))) (pump s)
                     (f::move-history app t) (pump s)
                     (and (= id 42002006) (= id (hn::view-selected (v)))
                          (hn:comment-collapsed-p (first (hn::view-comments (v))))
                          (= 4 (length (hn::ctree-blocks (node :tree)))))))
                 (run-check "Reply and submission saves are independent"
                   (hn::save-comment app)
                   (and (null (hn:hn-saved-stories-list (hn::store-state (hn::load-store))))
                        (progn (key 98) (= 1 (length (hn:hn-saved-stories-list (hn::store-state (hn::load-store))))))))
                 (run-check "Reopen a saved reply with its parent from disk, offline, without a fetch"
                   (f::toggle-offline app)
                   (remhash :hn-store (f::source-data app))
                   (f::open-row app (first (f::examples app)))
                   (setf (ui-value (node :tabs)) :saved)
                   (f::refresh-list app)
                   (generix.ui::activate (node :hn-replies))
                   (key #xff0d) (pump s)
                   (and (= 2 (calls backend)) (not (f::active app)) (= 42002006 (hn::view-selected (v)))
                        (equal '(42002005 42002006) (mapcar #'hn:comment-id (hn::view-comments (v))))))
                 (capture s "hn-reply")
                 (run-check "Offline reply context also fills the reader"
                   (discussion-fills-pane-p app))
                 (run-check "Saved reply title fits in the list with its right padding"
                   (let* ((list (node :hn-list)) (row (aref (hn::s-list-rows list) 0)))
                     (<= (generix.canvas:measure-text (hn::srow-footer row) :font :mono-small)
                         (- (ui-w list) 24))))
                 (run-check "Both browser paths are blocked offline"
                   (let* ((opened nil) (f::*open-browser* (lambda (url) (setf opened url)))
                          (hn:*hn-open-url-fn* (lambda (url &key target) (declare (ignore target)) (setf opened url))))
                     (key 111)
                     (and (fails (lambda () (hn::browser app nil t))) (not opened)
                          (progn (f::toggle-offline app) (key 111) opened))))
                 (run-check "Clipping requires confirmation and retains reply attribution"
                   (key 99)
                   (and (f::modal-p app) (not (directory (merge-pathnames "*.md" dir)))
                        (progn (generix.ui::activate (node :confirm))
                               (search "42002006" (uiop:read-file-string (first (directory (merge-pathnames "*.md" dir)))))))))
               (when (> width 1000) (reliability s app) (big-tree app))
               (when (< width 600)
                 (run-check "Narrow Back restores list and selected story"
                   (f::move-history app t) (pump s)
                   (and (ui-visible-p (node :library)) (not (ui-visible-p (node :right)))
                        (= 42001001 (hn::view-highlighted (v)))))
                 (capture s "hn-list")
                 (run-check "Sources drawer switches to the inbox and returns to the same narrow list"
                   (generix.ui::activate (node :source-toggle)) (pump s)
                   (let ((drawer (ui-visible-p (node :sources))))
                     (generix.ui::activate (node :inbox)) (pump s)
                     (and drawer (null (v))
                          (progn (generix.ui::activate (node :source-toggle)) (pump s)
                                 (generix.ui::activate (node :hacker-news)) (pump s)
                                 (ui-visible-p (node :library)))
                          (eq :list (hn::view-focus (v))) (= 2 (calls backend))))))
               (run-check "Relaunch handles a backend and feed change, closing rejects a late callback"
                 (let ((b (make-instance 'fixture)))
                   (hn:open-hacker-news :backend b :feed :show)
                   (let ((v (v)))
                     (w:app-window-closing app win)
                     (settle s app)
                     (f::drain app)
                     (and (eq b (hn::view-backend v)) (eq :show (hn::view-feed v))
                          (f::closed-p app) (null (hn::view-posts v)))))))))
      (s:destroy-desktop-session s))))

(defun check-package (dir)
  ;; Copy the complete Folio source into an isolated Epoch package.
  (let* ((src (merge-pathnames "apps/smallweb/" (uiop:getcwd)))
         (dst (merge-pathnames "smallweb/" dir))
         (system "generix-pkg-smallweb")
         (asd "generix-pkg-smallweb.asd")
         (version (f:smallweb-package-version)))
    (dolist (file (cons (merge-pathnames asd src)
                        (directory (merge-pathnames "**/*.lisp" src))))
      (uiop:copy-file file (ensure-directories-exist
                            (merge-pathnames (enough-namestring file src) dst))))
    (with-open-file (out (merge-pathnames "package.sexp" dst) :direction :output)
      (write (list :format 1 :slot :pkg :id "smallweb" :version version :arch :any :generix-api 1
                   :systems (list system) :entry-asd asd :reload-mode :hot
                   :check-fn "generix.smallweb:smallweb-package-self-check" :files nil)
             :stream out))
    (multiple-value-bind (ok detail)
        (generix.packages:hot-load-live-package dst :notify-p nil :preload-system "generix/smallweb")
      (record-check "Folio precompiles and hot-loads with its own HN source" ok detail)
      (when ok
        (run-check "The Folio package self-check exercises RSS, Mastodon and saved HN replies"
          (let ((result (f:smallweb-package-self-check)))
            (and (getf result :ok) (eq :smallweb (getf result :app))
                 (equal version (getf result :version))
                 (equal version (asdf:component-version (asdf:find-system system))))))))))

(defun browser-tests (dir)
  ;; Use a private PATH so no real browser can be started.
  (let ((path (sb-posix:getenv "PATH"))
        (prev-browser (sb-posix:getenv "BROWSER"))
        (url "https://example.org/article?q=one&tag=two#part"))
    (dolist (name '("firefox" "xdg-open" "gio"))
      (let ((file (merge-pathnames name dir)))
        (with-open-file (out file :direction :output)
          (write-line "#!/bin/sh" out)
          (write-line "printf '%s\\n' \"$@\" > \"$0.args\"" out))
        (sb-posix:chmod file #o700)))
    (flet ((launch ()
             (let ((process (hn::%launch-default-browser nil url)))
               (when process (sb-ext:process-wait process)))))
      (unwind-protect
           (progn
             (sb-posix:setenv "PATH" (namestring dir) 1)
             (sb-posix:unsetenv "BROWSER")
             (launch)
             (run-check "firefox gets the entire web link ahead of xdg-open by default"
               (equal (list url) (uiop:read-file-lines (merge-pathnames "firefox.args" dir))))
             (delete-file (merge-pathnames "firefox" dir))
             (launch)
             (run-check "xdg-open gets the entire web link when firefox is unavailable"
               (equal (list url) (uiop:read-file-lines (merge-pathnames "xdg-open.args" dir))))
             (delete-file (merge-pathnames "xdg-open" dir))
             (launch)
             (run-check "gio open handles the link when xdg-open is unavailable"
               (equal (list "open" url) (uiop:read-file-lines (merge-pathnames "gio.args" dir)))))
        (sb-posix:setenv "PATH" path 1)
        (if prev-browser
            (sb-posix:setenv "BROWSER" prev-browser 1)
            (sb-posix:unsetenv "BROWSER")))))
  (let ((hn:*hn-open-url-fn* (lambda (&rest args) (error "Unexpected link: ~S" args))))
    (run-check "Desktop file URLs and command options are rejected"
      (and (not (hn::%open-url-in-browser "file:///tmp/example"))
           (not (hn::%open-url-in-browser "--help"))))))

(defun model-tests ()
  ;; HTML entity & tag decoding
  (let* ((raw (format nil "Hello &amp; welcome! It&#x27;s &quot;fast&quot; &lt;1ms&gt; &mdash; <i>really</i>.<p>Inline <code>(car x)</code> and link: <a href=\"https://sbcl.org/manual/#Memory&amp;GC\" rel=\"nofollow\">https://sbcl.org/manual/...</a><p><pre><code>(defun hi ()~%  (+ 1 2))</code></pre>"))
         (decoded (hn:hn-decode-html raw)))
    (run-check "hn-decode-html decodes named/hex entities, tags, inline code, links, and <pre><code> blocks"
      (and (search "Hello & welcome!" decoded)
           (search "It's \"fast\" <1ms> — *really*." decoded)
           (search "`(car x)`" decoded)
           (search "https://sbcl.org/manual/#Memory&GC" decoded)
           (not (search "&#x27;" decoded))
           (not (search "<p>" decoded))
           (not (search "<pre>" decoded))
           (search "    (defun hi ()" decoded)
           (search "      (+ 1 2))" decoded))))

  (run-check "hn-extract-domain strips scheme, www., and path cleanly"
    (and (string= "sbcl.org" (hn:hn-extract-domain "https://www.sbcl.org/manual/index.html"))
         (string= "lwn.net" (hn:hn-extract-domain "https://lwn.net/Articles/991420/"))
         (string= "" (hn:hn-extract-domain nil))))

  (run-check "hn-format-age formats minutes, hours, and days cleanly"
    (let ((now 1765760000))
      (and (string= "just now" (hn:hn-format-age (- now 12) now))
           (string= "45m" (hn:hn-format-age (- now (* 45 60)) now))
           (string= "3h" (hn:hn-format-age (- now (* 3 3600)) now))
           (string= "2d" (hn:hn-format-age (- now (* 2 86400)) now)))))

  ;; Live Lisp filter & boost predicates
  (let* ((backend (make-instance 'hn:mock-hn-backend))
         (all (hn:hn-fetch-feed backend :top :limit 30)))
    (let ((hn:*hn-mute-domains* '("spam.example")))
      (let* ((filtered (hn:hn-apply-filters all))
             (boosted-only (hn:hn-apply-filters all :boosted-only-p t)))
        (run-check "*hn-mute-domains* hides muted domains and *hn-boost-predicates* tags matching stories"
          (and (not (find "growth.spam.example" filtered :key #'hn:story-domain :test #'string=))
               (= (1- (length all)) (length filtered))
               (string= "LISP" (hn:story-boost-tag (first filtered)))
               (hn:story-boosted-p (first filtered))
               (string= "SYS" (hn:story-boost-tag (second filtered)))
               (every #'hn:story-boosted-p boosted-only)
               (plusp (length boosted-only))))))
    ;; Custom live predicate added dynamically (as from Workbench REPL)
    (let ((hn:*hn-boost-predicates*
            (cons (cons "BEVEL" (lambda (s) (search "Bevel" (hn:story-title s))))
                  hn:*hn-boost-predicates*)))
      (let* ((filtered (hn:hn-apply-filters all))
             (bevel (find 42001006 filtered :key #'hn:story-id)))
        (run-check "Custom live Lisp boost predicate in *hn-boost-predicates* tags stories immediately"
          (and bevel (string= "BEVEL" (hn:story-boost-tag bevel)) (hn:story-boosted-p bevel))))))

  ;; Presentations & Agentic serialization (hn-story, hn-comment, hn-user)
  (let* ((backend (make-instance 'hn:mock-hn-backend))
         (story (first (hn:hn-fetch-feed backend :top :limit 5)))
         (comment (first (hn:hn-fetch-comments backend story)))
         (user (hn:hn-fetch-user backend "lisper"))
         (p-story (ag:serialize-for-agent story :detail-level :standard))
         (p-comment (ag:serialize-for-agent comment :detail-level :standard))
         (p-user (ag:serialize-for-agent user :detail-level :standard)))
    (run-check "HN domain presentations register types and serialize to agentic context packets"
      (and (find-presentation-type 'hn:hn-story)
           (find-presentation-type 'hn:hn-comment)
           (find-presentation-type 'hn:hn-user)
           (eq 'hn:hn-story (present-object story))
           (eq 'hn:hn-comment (present-object comment))
           (eq 'hn:hn-user (present-object user))
           (typep p-story 'ag:agent-context-packet)
           (typep p-comment 'ag:agent-context-packet)
           (typep p-user 'ag:agent-context-packet)
           (search "Zero-Allocation Wayland Compositor" (ag:packet-markdown p-story))
           (search "cl_veteran" (ag:packet-markdown p-comment))
           (search "14820" (ag:packet-markdown p-user))))))

(defun fixture-backend (reader)
  "Supply a per-instance JSON reader for both services. Never start curl."
  (make-instance 'hn:firebase-hn-backend :json-reader reader
                 :algolia-base "fixture:tree" :firebase-base "fixture:item"))

(defun comment-delivery-tests ()
  (flet ((fetch (responses &optional kids)
           (hn:hn-fetch-comments
            (fixture-backend
             (lambda (url)
               (let ((line (cdr (assoc url responses :test #'equal))))
                 (unless line (error "Fixture unavailable"))
                 (generix.json:parse-json line))))
            (hn:make-hn-story :id 7 :kids kids))))
    (run-check "An empty Algolia discussion is complete even without Firebase"
      (null (fetch '(("fixture:tree/items/7" . "{\"id\":7,\"children\":[]}")))))
    (run-check "Firebase can establish an empty thread if Algolia is unavailable"
      (null (fetch '(("fixture:item/item/7.json" . "{\"type\":\"story\",\"id\":7}")))))
    (run-check "Deleted or absent Firebase child records leave no visible rows"
      (null (fetch '(("fixture:item/item/8.json" . "{\"type\":\"comment\",\"id\":8,\"deleted\":true}")
                     ("fixture:item/item/9.json" . "null")) '(8 9))))
    (run-check "A failed child fetch cannot establish an empty discussion"
      (handler-case (progn (fetch nil '(8)) nil)
        (error (e) (search "Fixture unavailable" (princ-to-string e)))))
    (run-check "A failed child fetch preserves usable siblings from the fallback"
      (equal '(9)
             (mapcar #'hn:comment-id
                     (fetch '(("fixture:item/item/9.json" . "{\"type\":\"comment\",\"id\":9,\"text\":\"OK\"}"))
                            '(8 9)))))))

(defun folio-only-p ()
  (let ((item (dm:find-desktop-menu-item :folio)))
    (and item (string-equal "OPEN-SMALLWEB" (dm:desktop-menu-item-command item))
         (find-command 'generix.front-panel::open-hacker-news)
         (find-application 'f::folio)
         (not (dm:find-desktop-menu-item :hacker-news))
         (not (find "HACKER-NEWS" (list-applications) :key #'application-name :test #'string-equal))
         (not (asdf:find-system "generix/hacker-news" nil))
         (not (find-symbol "HACKER-NEWS-APP" :generix.folio-hn))
         (not (find-symbol "SAVE-HN-STATE" :generix.folio-hn))
         (not (assoc "hacker-news" generix.packages:*builtin-package-systems* :test #'equal)))))

(load (merge-pathnames "folio-lobsters.lisp" *load-truename*))
(load (merge-pathnames "folio-lemmy.lisp" *load-truename*))
(load (merge-pathnames "folio-mastodon.lisp" *load-truename*))
(load (merge-pathnames "folio-dock.lisp" *load-truename*))

(defun exercise-reader ()
  (run-check "Folio owns the launcher, window and storage" (folio-only-p))
  (model-tests)
  (comment-delivery-tests)
  (with-temp-dir (dir "browsers-" :in "build/") (browser-tests dir))
  (run-check "Folio documents all reader and HN exports"
    (null (wb:audit-exported-docstrings '(:generix.smallweb :generix.folio-hn))))
  (provider-checks)
  (exercise-lobsters)
  (exercise-lemmy)
  (exercise-mastodon)
  (exercise-dock)
  (with-temp-dir (dir "import-" :in "build/") (migration dir))
  (with-temp-dir (dir "folio-hn-" :in "build/") (screen dir 1380 :litho-stone "hn"))
  (with-temp-dir (dir "folio-hn-" :in "build/") (screen dir 410 :litho-charcoal "hn-narrow")))

(with-checks ("Folio HN")
  (if (uiop:getenvp "GENERIX_FOLIO_PACKAGES")
      (with-temp-dir (dir "folio-packages-" :in "build/")
        (let ((generix.packages:*package-fasl-cache-root* (merge-pathnames "cache/" dir)))
          (check-package dir)
          (exercise-reader)
          (multiple-value-bind (ok state)
              (generix.packages:rollback-live-package "smallweb" :target-dir :base :notify-p nil)
            (record-check "Folio rolls back with its HN source and no standalone app"
                          (and ok (eq :base (generix.packages:live-package-status state))
                               (getf (f:smallweb-package-self-check) :ok)
                               (folio-only-p)) state))))
      (exercise-reader)))
