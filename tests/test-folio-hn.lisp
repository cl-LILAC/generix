;;;; Folio fixtures use private state and an isolated headless desktop.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.folio-hn-tests
  (:use #:cl #:generix.ui #:generix.protocol #:generix.test-helpers)
  (:local-nicknames (#:f #:generix.smallweb) (#:s #:generix.session)
                    (#:h #:generix.folio-hn) (#:hn #:generix.hacker-news)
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
         (s (hn:make-hn-local-state))
         (post (hn:make-hn-story :id 54 :title "Test" :by "test" :text "A note λ" :descendants 17))
         (shelf (f::make-shelf :read '("54") :saved (list (first (f::samples))))))
    (f::persist shelf)
    (run-check "Missing input does not publish a migration"
      (and (equal "missing" (h::store-origin (h::load-store))) (not (probe-file new))))
    (run-check "Corrupt, truncated, unsafe and future inputs fail without a completion marker"
      (every (lambda (text)
               (f::atomic-write legacy text)
               (and (fails #'h::load-store) (not (probe-file new))))
             '("" "(" "(:version 1)" "#.(error)" "(:version 2 :read-ids () :seen-comment-counts () :saved-stories ())"
               "(:version 1 :read-ids () :seen-comment-counts ((3 . -1)) :saved-stories ())")))
    (hn:save-hn-state s)
    (run-check "A valid empty store is distinct from missing or unreadable input"
      (equal "empty" (h::store-origin (h::load-store))))
    (delete-file new)
    (hn:hn-mark-story-read s post)
    (hn:hn-toggle-story-saved s post)
    (hn:save-hn-state s)
    (let ((original (uiop:read-file-string legacy)) (library (uiop:read-file-string (f::storage "library"))))
      (f::atomic-write (merge-pathnames ".folio-interrupted" new) "[1,")
      (run-check "Restart imports scoped keys, read flags, saved text and comment deltas"
        (let* ((store (h::load-store)) (state (h::store-state store)))
          (setf (hn:story-descendants post) 25)
          (hn:hn-decorate-story-with-state state post)
          (and (search "hn/news.ycombinator.com/54" (uiop:read-file-string new))
               (equal (h::store-origin store) "imported") (hn:story-read-p post) (hn:story-saved-p post)
               (= 8 (hn:story-new-comments-delta post))
               (equal "A note λ" (hn:story-text (first (hn:hn-saved-stories-list state)))))))
      (run-check "Reruns preserve newer edits and both originals"
        (let ((store (h::load-store)))
          (hn:hn-toggle-story-saved (h::store-state store) post)
          (h::commit-store store)
          (and (not (hn:hn-saved-stories-list (h::store-state (h::load-store))))
               (equal original (uiop:read-file-string legacy))
               (equal library (uiop:read-file-string (f::storage "library"))))))
      (run-check "A corrupt new store never triggers reimport over newer edits"
        (f::atomic-write new "[1]")
        (fails #'h::load-store)))))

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
    (and (h::permitted-api-p "https://hn.algolia.com/api/v1/items/1")
         (notany (lambda (url) (ignore-errors (h::permitted-api-p url)))
                 '("http://hn.algolia.com/" "https://other.test/" "https://hn.algolia.com:8080/"
                   "https://x@hn.algolia.com/" "https://hn.algolia.com.evil.test/"))))
  (run-check "Every Algolia listing URL passes Folio's checked transport"
    (let ((backend (make-instance 'hn:firebase-hn-backend)))
      (every (lambda (feed) (h::permitted-api-p (hn::%algolia-feed-url backend feed 30)))
             '(:top :best :new :ask :show))))
  (run-check "A duplicate submission cannot replace a listing"
    (let* ((backend (make-instance 'hn:firebase-hn-backend :json-reader
                      (lambda (url)
                        (declare (ignore url))
                        (generix.json:parse-json
                          "{\"hits\":[{\"objectID\":\"7\",\"title\":\"A\"},{\"objectID\":\"7\",\"title\":\"B\"}]}"))))
           (op (h::make-operation :kind :feed :backend backend :subject :top)))
      (fails (lambda () (f::transaction (make-instance 'h::adapter) (f::make-request :kind op))))))
  (run-check "Rate limits are distinct and no-store survives transport"
    (flet ((response (header)
             (f::http-result (f::utf8 (f::crlf (f::crlf header))) "https://hn.algolia.com/" nil)))
      (and (handler-case (response "HTTP/1.1 429 Too Many Requests") (f::rate-limited () t))
           (f::result-no-store (response (f::cat (f::crlf "HTTP/1.1 200 OK") "Cache-Control: no-store"))))))
  (run-check "A clip keeps the exact reply permalink and treats Notes markup as plain text"
    (let* ((raw (f::cat "$" "{do_something()} [[Page]]"))
           (s (hn:make-hn-story :id 41 :title raw :by "reader" :text raw))
           (c (hn:make-hn-comment :id 42 :story-id 41 :text raw :by "another"))
           (md (h::clip-markdown s c)))
      (and (search (hn:hn-story-hn-url 42) md) (not (search (f::cat "$" "{") md))
           (not (search "[[Page]]" md))
           (progn (setf (hn:comment-story-id c) 4) (fails (lambda () (h::clip-markdown s c)))))))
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
    (and (h::article-url (hn:make-hn-story :url "https://example.org/story"))
         (notany (lambda (url) (h::article-url (hn:make-hn-story :url url)))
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
      (and (fails (lambda () (h::validate-tree s (list c c))))
           (progn (setf (hn:comment-story-id c) 3) (fails (lambda () (h::validate-tree s (list c)))))
           (progn (setf (hn:comment-story-id c) 1 (hn:comment-parent-id c) 5)
                  (fails (lambda () (h::validate-tree s (list c)))))))))

(defun reliability (s app)
  (let ((v (f::source app)))
    (run-check "Agent and Inspect keep the typed selection and comment source"
      (let ((c (h::target app)))
        (and (typep c 'hn:hn-comment) (= 42002006 (hn:comment-id c))
             (search "42002006" (generix.agentic:packet-markdown (generix.agentic:serialize-for-agent c))))))
    (run-check "A late commenter profile cannot cover the newly selected reply"
      (let ((c (h::selected v)))
        (h::request app :commenter c)
        (h::move app -1)
        (settle s app)
        (and (not (f::modal-p app))
             (not (eql (hn:comment-id c) (h::view-selected v)))
             (progn (h::move app 1) (eq c (h::selected v))))))
    (run-check "Story links and Boosted Only have independent f bindings"
      (h::show-mode app :story)
      (f::source-key v app 102)
      (and (f::hints app) (not (h::view-boosted v))
           (progn (f::cancel-load app) (h::show-mode app :discussion) t)))
    (run-check "A superseded list and detail error cannot reach the current pane"
      (let* ((post (h::view-story v))
             (op (h::make-operation :backend (h::view-backend v) :kind :thread :subject post))
             (bad (f::make-result :status :error :meta "late error")))
        (setf (h::view-detail-token v) (h::copy-operation op))
        (f::source-deliver v app op bad)
        (f::source-deliver v app (h::make-operation :backend (h::view-backend v) :kind :feed :subject :top) bad)
        (not (equal "late error" (ui-label-text (f::widget app :status))))))
    (run-check "Profile fetch is explicit and preserves the thread"
      (h::request app :user (hn:story-by (h::view-story v)))
      (settle s app)
      (and (f::modal-p app) (progn (f::cancel-load app) (= 42002006 (h::view-selected v)))))
    (run-check "A rapid feed switch to search cannot deliver the old list"
      (h::open-feed app :new)
      (h::open-feed app :search :query "sbcl")
      (settle s app)
      (and (eq :search (h::view-feed (f::source app)))
           (equal '(42001001) (mapcar #'hn:story-id (h::view-posts (f::source app))))))
    (run-check "Changing mute and boost rules rebuilds the list without I/O"
      (h::open-feed app :top) (settle s app)
      (let ((hn:*hn-mute-domains* '("lwn.net"))
            (hn:*hn-boost-predicates* (list (cons "Lisp" (lambda (post) (equal "lisper" (hn:story-by post)))))))
        (h::rebuild-list app)
        (and (not (find 42001002 (h::stories (f::source app) app) :key #'hn:story-id))
             (progn (f::source-key (f::source app) app 102)
                    (equal '(42001001) (mapcar #'hn:story-id (h::stories (f::source app) app))))
             (not (f::active app)))))
    (run-check "One worker coalesces requests per lane and prioritizes a visible detail"
      (let* ((v (f::source app)) (p (first (h::view-posts v))))
        (setf (h::view-story v) p)
        (h::request app :feed :top) (h::request app :feed :top)
        (h::request app :thread p) (h::request app :feed :top)
        (and (equal '(:detail :list) (mapcar (lambda (p) (f::request-lane (cdr p))) (f::pending app)))
             (progn (settle s app) (h::view-loaded v)) (h::view-posts v))))
    (run-check "No-store discussions block saving, clipping and agent handoff"
      (let ((v (f::source app)))
        (setf (h::view-restricted v) t)
        (and (fails (lambda () (h::save-post app))) (fails (lambda () (h::clip-preview app)))
             (fails (lambda () (h::handoff app :agent))))))
    (run-check "Going offline before delivery suppresses both successful and failed jobs"
      (h::open-feed app :best) (f::toggle-offline app) (settle s app)
      (and (not (h::view-posts (f::source app))) (f::offline-p app)
           (progn (f::toggle-offline app) t)))))

(defun big-tree (app)
  (let* ((v (f::source app)) (s (hn:make-hn-story :id 99 :title "Long thread" :descendants 120))
         (old generix.canvas:*ui-font-size*)
         (comments (loop for i below 120 for depth = (mod i 8)
                         collect (hn:make-hn-comment :id (+ 100 i) :story-id 99 :depth depth
                                   :parent-id (if (zerop depth) 99 (+ 99 i))
                                   :by "reader" :text "A long comment to exercise retained text layout and folding."))))
    (setf (h::view-story v) s (h::view-comments v) (h::validate-tree s comments) (h::view-loaded v) t)
    (f::draw-page app)
    (unwind-protect
         (run-check "120 replies retain folds and selection through a width and font change"
           (let ((tree (f::widget app :tree)))
             (ui-measure tree 710 550)
             (hn::hn-comment-tree-select-index tree 32 :notify t)
             (h::fold-comments app t)
             (generix.theme::ui-font-size-changed nil (+ old 2))
             (ui-measure tree 286 420)
             (and (= 15 (length (hn::ctree-blocks tree)))
                  (= 132 (hn:comment-id (hn::hn-comment-tree-selected tree)))
                  (= 286 (hn::ctree-cached-width tree)))))
      (generix.theme::ui-font-size-changed nil old))))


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
                   (and (eq win (hn:open-hacker-news :backend backend :feed :top))
                        (eq win (invoke-command 'generix.front-panel::open-hacker-news nil))
                        (eq backend (h::view-backend (v))) (eq :top (h::view-feed (v))))))
               (settle s app)
               (run-check "Highlighting is local, Enter requests one discussion even on duplicate opens"
                 (key 106) (key 107)
                 (let ((n (calls backend)) (story (hn::hn-story-list-selected (node :hn-list))))
                   (key #xff0d) (h::open-post app story) (settle s app)
                   (and (= 1 n) (= 2 (calls backend)) (= 7 (length (h::view-comments (v))))
                        (null (f::shelf-sources (f::library-of app))))))
               (capture s name)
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
                 (run-check "Reader controls target the displayed story while browsing another row"
                   (let ((opened nil) (post (h::view-story (v))))
                     (let ((f::*open-browser* (lambda (url) (setf opened url))))
                       (h::show-mode app :source)
                       (key 104) (key 106)
                       (generix.ui::activate (node :bridge))
                       (key 104) (key 107) (key 122)
                       (h::show-mode app :discussion)
                       (and (equal opened (hn:story-url post))
                            (not (hn:comment-collapsed-p (first (h::view-comments (v)))))))))
                 (run-check "A folded branch and selected reply survive a feed round trip"
                   (key 122) (key 106) (key 106)
                   (let ((id (h::view-selected (v))))
                     (f::open-row app (second (f::examples app))) (pump s)
                     (f::move-history app t) (pump s)
                     (and (= id 42002006) (= id (h::view-selected (v)))
                          (hn:comment-collapsed-p (first (h::view-comments (v))))
                          (= 4 (length (hn::ctree-blocks (node :tree)))))))
                 (run-check "Reply and submission saves are independent"
                   (h::save-comment app)
                   (and (null (hn:hn-saved-stories-list (h::store-state (h::load-store))))
                        (progn (key 98) (= 1 (length (hn:hn-saved-stories-list (h::store-state (h::load-store))))))))
                 (run-check "Reopen a saved reply with its parent from disk, offline, without a fetch"
                   (f::toggle-offline app)
                   (remhash :hn-store (f::source-data app))
                   (f::open-row app (first (f::examples app)))
                   (setf (ui-value (node :tabs)) :saved)
                   (f::refresh-list app)
                   (generix.ui::activate (node :hn-replies))
                   (key #xff0d) (pump s)
                   (and (= 2 (calls backend)) (not (f::active app)) (= 42002006 (h::view-selected (v)))
                        (equal '(42002005 42002006) (mapcar #'hn:comment-id (h::view-comments (v))))))
                 (capture s "hn-reply")
                 (run-check "Saved reply title fits in the list with its right padding"
                   (let* ((list (node :hn-list)) (row (aref (hn::s-list-rows list) 0)))
                     (<= (generix.canvas:measure-text (hn::srow-footer row) :font :mono-small)
                         (- (ui-w list) 24))))
                 (run-check "Both browser paths are blocked offline"
                   (let* ((opened nil) (f::*open-browser* (lambda (url) (setf opened url)))
                          (hn:*hn-open-url-fn* (lambda (url &key target) (declare (ignore target)) (setf opened url))))
                     (key 111)
                     (and (fails (lambda () (h::browser app nil t))) (not opened)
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
                        (= 42001001 (h::view-highlighted (v)))))
                 (capture s "hn-list")
                 (run-check "Sources drawer switches to the inbox and returns to the same narrow list"
                   (generix.ui::activate (node :source-toggle)) (pump s)
                   (let ((drawer (ui-visible-p (node :sources))))
                     (generix.ui::activate (node :inbox)) (pump s)
                     (and drawer (null (v))
                          (progn (generix.ui::activate (node :source-toggle)) (pump s)
                                 (generix.ui::activate (node :hacker-news)) (pump s)
                                 (ui-visible-p (node :library)))
                          (eq :list (h::view-focus (v))) (= 2 (calls backend))))))
               (run-check "Relaunch handles a backend and feed change, closing rejects a late callback"
                 (let ((b (make-instance 'fixture)))
                   (hn:open-hacker-news :backend b :feed :show)
                   (let ((v (v)))
                     (w:app-window-closing app win)
                     (settle s app)
                     (f::drain app)
                     (and (eq b (h::view-backend v)) (eq :show (h::view-feed v))
                          (f::closed-p app) (null (h::view-posts v)))))))))
      (s:destroy-desktop-session s))))

(defun check-package (dir id)
  ;; Model a source directory delivered by Epoch. The worker must find
  ;; everything it needs in the copy or the preloaded desktop systems.
  (let* ((src (merge-pathnames (format nil "apps/~A/" id) (uiop:getcwd)))
         (dst (merge-pathnames (format nil "~A/" id) dir))
         (system (format nil "generix-pkg-~A" id))
         (asd (format nil "~A.asd" system))
         (name (string-upcase id))
         (pkg (format nil "GENERIX.~A" name))
         (check (format nil "~A-PACKAGE-SELF-CHECK" name))
         (version (uiop:symbol-call pkg (format nil "~A-PACKAGE-VERSION" name))))
    (ensure-directories-exist dst)
    (dolist (file (cons (merge-pathnames asd src) (directory (merge-pathnames "*.lisp" src))))
      (uiop:copy-file file (merge-pathnames (file-namestring file) dst)))
    (with-open-file (out (merge-pathnames "package.sexp" dst) :direction :output)
      (write (list :format 1 :slot :pkg :id id :version version :arch :any :generix-api 1
                   :systems (list system) :entry-asd asd :reload-mode :hot
                   :check-fn (format nil "~A:~A" pkg check) :files nil)
             :stream out))
    (multiple-value-bind (ok detail)
        (generix.packages:hot-load-live-package dst :notify-p nil :preload-system "generix/folio-hn")
      (record-check (format nil "~A precompiles, self-checks and hot-loads" id) ok detail)
      (when ok
        (run-check (format nil "~A version matches ASDF and the live self-check" id)
          (let ((result (uiop:symbol-call pkg check)))
            (and (getf result :ok) (string-equal id (getf result :app))
                 (equal version (getf result :version))
                 (equal version (asdf:component-version (asdf:find-system system))))))))))

(defun exercise-reader ()
  (run-check "Folio, HN and the integration document every export"
    (null (wb:audit-exported-docstrings '(:generix.smallweb :generix.hacker-news :generix.folio-hn))))
  (provider-checks)
  (with-temp-dir (dir "import-" :in "build/") (migration dir))
  (with-temp-dir (dir "folio-hn-" :in "build/") (screen dir 1380 :litho-stone "hn"))
  (with-temp-dir (dir "folio-hn-" :in "build/") (screen dir 410 :litho-charcoal "hn-narrow")))

(with-checks ("Folio HN")
  (if (uiop:getenvp "GENERIX_FOLIO_PACKAGES")
      (with-temp-dir (dir "folio-packages-" :in "build/")
        (let ((generix.packages:*package-fasl-cache-root* (merge-pathnames "cache/" dir)))
          (dolist (id '("smallweb" "hacker-news" "folio-hn")) (check-package dir id))
          ;; Measure the live overlays before restoring the built-in systems.
          (exercise-reader)
          (dolist (id '("folio-hn" "hacker-news" "smallweb"))
            (multiple-value-bind (ok state)
                (generix.packages:rollback-live-package id :target-dir :base :notify-p nil)
              (record-check (format nil "~A returns to its built-in system" id)
                            (and ok (eq :base (generix.packages:live-package-status state))) state)))))
      (exercise-reader)))
