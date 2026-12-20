;;;; Native Common Lisp Hacker News Desktop Reader (generix/hacker-news) test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-hacker-news.lisp
;;;;   GENERIX_HN_CAPTURE=1 sbcl --noinform --non-interactive --load tests/test-hacker-news.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.hacker-news-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:hn #:generix.hacker-news)
                    (#:ag #:generix.agentic)
                    (#:async #:generix.async)
                    (#:dm #:generix.desktop-menu)))
(in-package #:generix.hacker-news-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun list-dir-names (dir)
  (when (probe-file dir)
    (mapcar #'file-namestring (uiop:directory-files dir))))

;;; ---------------------------------------------------------------------------
;;; 1. Unit Tests: HTML Decoder, Filters, Persistent State, Clipping, Presentations
;;; ---------------------------------------------------------------------------

(defun browser-tests (dir)
  ;; Use a private PATH so no real browser can be started.
  (let ((path (sb-posix:getenv "PATH"))
        (url "https://example.org/article?q=one&tag=two#part"))
    (dolist (name '("xdg-open" "gio"))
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
             (launch)
             (check "xdg-open gets the entire web link as one argument"
               (equal (list url) (uiop:read-file-lines (merge-pathnames "xdg-open.args" dir))))
             (delete-file (merge-pathnames "xdg-open" dir))
             (launch)
             (check "gio open handles the link when xdg-open is unavailable"
               (equal (list "open" url) (uiop:read-file-lines (merge-pathnames "gio.args" dir)))))
        (sb-posix:setenv "PATH" path 1))))
  (let ((hn:*hn-open-url-fn* (lambda (&rest args) (error "Unexpected link: ~S" args))))
    (check "Desktop file URLs and command options are rejected"
      (and (not (hn::%open-url-in-browser "file:///tmp/example"))
           (not (hn::%open-url-in-browser "--help"))))))

(defun hn-unit-tests (dir)
  (check "All public Hacker News definitions have documentation"
    (null (generix.workbench:audit-exported-docstrings :generix.hacker-news)))

  ;; 1. HTML entity & tag decoding
  (let* ((raw (format nil "Hello &amp; welcome! It&#x27;s &quot;fast&quot; &lt;1ms&gt; &mdash; <i>really</i>.<p>Inline <code>(car x)</code> and link: <a href=\"https://sbcl.org/manual/#Memory&amp;GC\" rel=\"nofollow\">https://sbcl.org/manual/...</a><p><pre><code>(defun hi ()~%  (+ 1 2))</code></pre>"))
         (decoded (hn:hn-decode-html raw)))
    (check "hn-decode-html decodes named/hex entities, tags, inline code, links, and <pre><code> blocks"
      (and (search "Hello & welcome!" decoded)
           (search "It's \"fast\" <1ms> — *really*." decoded)
           (search "`(car x)`" decoded)
           (search "https://sbcl.org/manual/#Memory&GC" decoded)
           (not (search "&#x27;" decoded))
           (not (search "<p>" decoded))
           (not (search "<pre>" decoded))
           (search "    (defun hi ()" decoded)
           (search "      (+ 1 2))" decoded))))

  (check "hn-extract-domain strips scheme, www., and path cleanly"
    (and (string= "sbcl.org" (hn:hn-extract-domain "https://www.sbcl.org/manual/index.html"))
         (string= "lwn.net" (hn:hn-extract-domain "https://lwn.net/Articles/991420/"))
         (string= "" (hn:hn-extract-domain nil))))

  (check "hn-format-age formats minutes, hours, and days cleanly"
    (let ((now 1765760000))
      (and (string= "just now" (hn:hn-format-age (- now 12) now))
           (string= "45m" (hn:hn-format-age (- now (* 45 60)) now))
           (string= "3h" (hn:hn-format-age (- now (* 3 3600)) now))
           (string= "2d" (hn:hn-format-age (- now (* 2 86400)) now)))))

  ;; 2. Live Lisp filter & boost predicates
  (let* ((backend (make-instance 'hn:mock-hn-backend))
         (all (hn:hn-fetch-feed backend :top :limit 30)))
    (let ((hn:*hn-mute-domains* '("spam.example")))
      (let* ((filtered (hn:hn-apply-filters all))
             (boosted-only (hn:hn-apply-filters all :boosted-only-p t)))
        (check "*hn-mute-domains* hides muted domains and *hn-boost-predicates* tags matching stories"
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
        (check "Custom live Lisp boost predicate in *hn-boost-predicates* tags stories immediately"
          (and bevel (string= "BEVEL" (hn:story-boost-tag bevel)) (hn:story-boosted-p bevel))))))

  ;; 3. Persistent state round-trip (read IDs, saved offline stories, +N new comment delta)
  (let* ((state-dir (merge-pathnames "hn-state/" dir))
         (state-path (merge-pathnames "hn-state.sexp" state-dir))
         (st (hn:make-hn-local-state))
         (s1 (hn:make-hn-story :id 9001 :title "Lisp Machines Forever"
                               :url "https://lisp.example/machines"
                               :by "alice" :score 320 :descendants 40 :kind :story)))
    (hn:hn-mark-story-read st s1)
    (let ((saved-now (hn:hn-toggle-story-saved st s1)))
      (hn:save-hn-state st state-path)
      (let* ((files (list-dir-names state-dir))
             (reloaded (hn:load-hn-state state-path))
             ;; Simulate revisiting the story later when 15 new comments arrived
             (s1-later (hn:make-hn-story :id 9001 :title "Lisp Machines Forever"
                                         :url "https://lisp.example/machines"
                                         :by "alice" :score 390 :descendants 55 :kind :story))
             (saved-offline (hn:hn-saved-stories-list reloaded)))
        (hn:hn-decorate-story-with-state reloaded s1-later)
        (check "Persistent hn-state.sexp writes atomically, reloads read/saved state, and computes +N new comment delta"
          (and saved-now
               (equal '("hn-state.sexp") files)
               (hn:story-read-p s1-later)
               (hn:story-saved-p s1-later)
               (= 40 (hn:story-last-seen-comments s1-later))
               (= 15 (hn:story-new-comments-delta s1-later))
               (= 1 (length saved-offline))
               (string= "Lisp Machines Forever" (hn:story-title (first saved-offline))))))))

  ;; 4. SilverBullet Markdown note clipping
  (let* ((notes-dir (merge-pathnames "hn-notes/" dir))
         (s (hn:make-hn-story :id 7777 :title "Safe Clipping Test"
                              :url "https://example.org/clip" :by "bob"
                              :score 99 :descendants 12
                              :text (concatenate 'string "Beware $" "{lua} injection!")))
         (c (hn:make-hn-comment :id 7778 :story-id 7777 :by "carol" :depth 0 :op-p nil
                                :text "Insightful engineering comment.")))
    (multiple-value-bind (path md)
        (hn:hn-clip-story-to-notes s :comments (list c) :selected-comment c :directory notes-dir)
      (let ((disk (uiop:read-file-string path :external-format :utf-8)))
        (check "hn-clip-story-to-notes writes valid SilverBullet frontmatter atomically without Lua delimiter"
          (and (probe-file path)
               (string= md disk)
               (search "tags: [clipping, hacker-news]" disk)
               (search "hn_id: 7777" disk)
               (search "Insightful engineering comment." disk)
               (not (search (concatenate 'string "$" "{") disk))
               (= 1 (length (list-dir-names notes-dir))))))))

  ;; 5. Presentations & Agentic serialization (hn-story, hn-comment, hn-user)
  (let* ((backend (make-instance 'hn:mock-hn-backend))
         (story (first (hn:hn-fetch-feed backend :top :limit 5)))
         (comment (first (hn:hn-fetch-comments backend story)))
         (user (hn:hn-fetch-user backend "lisper"))
         (p-story (ag:serialize-for-agent story :detail-level :standard))
         (p-comment (ag:serialize-for-agent comment :detail-level :standard))
         (p-user (ag:serialize-for-agent user :detail-level :standard)))
    (check "HN domain presentations register types and serialize to agentic context packets"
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
           (search "14820" (ag:packet-markdown p-user)))))

  ;; 6. Desktop Menu Applications drawer registration
  (check "Folio owns the menu entry and the old command remains registered"
    (let ((item (dm:find-desktop-menu-item :folio)))
      (and item (string-equal "OPEN-SMALLWEB" (dm:desktop-menu-item-command item))
           (null (dm:find-desktop-menu-item :hacker-news))
           (generix.protocol:find-command 'generix.front-panel::open-hacker-news)))))

;;; ---------------------------------------------------------------------------
;;; 2. Headless wlroots Compositor UI, Keybinds, Folding, Screenshot & 0 B Gate
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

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
    (check "An empty Algolia discussion is complete even without Firebase"
      (null (fetch '(("fixture:tree/items/7" . "{\"id\":7,\"children\":[]}")))))
    (check "Firebase can establish an empty thread if Algolia is unavailable"
      (null (fetch '(("fixture:item/item/7.json" . "{\"type\":\"story\",\"id\":7}")))))
    (check "Deleted or absent Firebase child records leave no visible rows"
      (null (fetch '(("fixture:item/item/8.json" . "{\"type\":\"comment\",\"id\":8,\"deleted\":true}")
                     ("fixture:item/item/9.json" . "null")) '(8 9))))
    (check "A failed child fetch cannot establish an empty discussion"
      (handler-case (progn (fetch nil '(8)) nil)
        (error (e) (search "Fixture unavailable" (princ-to-string e)))))
    (check "A failed child fetch preserves usable siblings from the fallback"
      (equal '(9)
             (mapcar #'hn:comment-id
                     (fetch '(("fixture:item/item/9.json" . "{\"type\":\"comment\",\"id\":9,\"text\":\"OK\"}"))
                            '(8 9)))))))

;; Queue real worker closures locally. Each completion runs on demand against
;; the mock dataset, including the normal error-posting and mailbox paths.
(defclass delayed-backend (hn:mock-hn-backend) ())
(defvar *reply* :normal)

(defmethod hn:hn-fetch-comments :around ((backend delayed-backend) story &key max-depth max-count)
  (declare (ignore max-depth max-count))
  (case *reply*
    (:normal (call-next-method))
    (:fail (error "fixture failure"))
    (otherwise *reply*)))

(defun request-order-tests (app)
  (let* ((original (hn:hn-app-backend app))
         (backend (make-instance 'delayed-backend :sync-p nil))
         (jobs nil)
         (hn::*hn-submit-job* (lambda (job &key name) (declare (ignore name)) (push job jobs)))
         (a (hn:hn-fetch-item backend 42001001))
         (b (hn:hn-fetch-item backend 42001002))
         (foreign (first (hn:hn-fetch-comments backend a))))
    (labels ((select (story) (hn:hn-app-select-story app story :mark-read nil))
             (status () (ui-label-text (hn::%hn-status-label app)))
             (finish (&optional (reply :normal))
               (let ((*reply* reply)) (funcall (pop jobs)))
               (hn::%hn-drain-inbox app))
             (blocked ()
               (and (null (hn:hn-app-selected-comment app))
                    (null (hn:hn-app-comments app))
                    (zerop (length (hn::ctree-blocks (hn::%hn-comment-tree app))))
                    (null (hn::%hn-action-target app))
                    (null (hn:hn-app-clip-notes app :directory :must-not-write)))))
      (unwind-protect
           (progn
             (setf (hn:hn-app-backend app) backend)
             (hn:hn-app-select-feed app :top)
             (finish)
             (finish)
             (hn::hn-app-set-focus-pane app :comments)
             (check "Initial replies belong to the first story"
               (= 42001001 (hn:comment-story-id (hn:hn-app-selected-comment app))))
             (select b)
             (select b)
             (check "A second click shares the pending request" (= 1 (length jobs)))
             (check "Pending story clears the prior tree and refuses comment handoffs and clipping"
               (and (eq b (hn:hn-app-selected-story app)) (blocked)))
             (select a)
             (select b)
             (finish)
             (let ((loaded (status)))
               (check "A late failure and an older success for the same ID cannot disturb the new thread"
                 (and (not (finish :fail)) (not (finish)) (equal loaded (status))
                      (= 42001002 (hn:comment-story-id (hn::%hn-action-target app))))))
             (check "Markdown rejects unrelated selected and excerpt comments independently"
               (and (handler-case (progn (hn:hn-format-story-markdown b :selected-comment foreign) nil)
                      (error () t))
                    (handler-case (progn (hn:hn-format-story-markdown b :comments (list foreign)) nil)
                      (error () t))))
             (select a)
             (select b)
             (hn:hn-app-refresh app)
             (check "Refreshing clears stale rows and restores selection by ID"
               (and (null (hn:hn-app-selected-story app)) (finish)
                    (= 42001002 (hn:story-id (hn:hn-app-selected-story app)))))
             (check "Explicit refresh requests fresh comments even with an earlier fetch pending"
               (= 3 (length jobs)))
             (finish (list foreign))
             (check "Stale results cannot repair the new thread"
               (and (not (finish)) (not (finish))))
             (check "A malformed current reply cannot enable a handoff" (blocked))
             (select b)
             (hn:hn-app-search app "Game Boy")
             (setf jobs (reverse jobs))
             (let ((searching (status)))
               (check "Late comments cannot settle the replacement search"
                 (and (not (finish)) (equal searching (status)) (eq :search (hn::%hn-loading-p app)))))
             (finish)
             (finish :fail)
             (check "Current failure offers retry even with only one row"
               (and (= 1 (length (hn:hn-app-stories app))) (search "fixture failure" (status))
                    (search "retry" (ui-label-text (hn::%hn-comment-pane-hdr app))) (blocked)))
             (hn::hn-app-set-focus-pane app :stories)
             (hn::%hn-move-selection app 1)
             (finish nil)
             (check "Reselecting the only row retries and zero replies is a completed thread"
               (and (hn::%hn-thread-current-p app) (null (hn:hn-app-comments app))
                    (= 42001003 (hn:story-id (hn::%hn-action-target app)))))
             (hn:hn-app-select-feed app :top)
             (let ((old-seq (hn::%hn-feed-seq app)))
               (hn:hn-app-search app "no-such-fixture-xyz")
               (let ((searching (status)))
                 (hn:hn-app-toggle-boosted-only app)
                 (hn:hn-app-toggle-boosted-only app)
                 (check "Changing the local filter preserves the outstanding request"
                   (and (eq :search (hn::%hn-loading-p app)) (equal searching (status))))
                 (async:channel-post (hn::hn-app-inbox app) (list :request-error :feed old-seq "late feed"))
                 (async:channel-post (hn::hn-app-inbox app)
                                     (list :request-error :comments (hn::%hn-comments-seq app) "wrong kind"))
                 (check "A stale feed error and a wrong-kind failure leave the search pending"
                   (and (null (hn::%hn-drain-inbox app)) (equal searching (status)))))
               (finish)
               (check "Late feed cannot repopulate empty search results"
                 (and (not (finish)) (null (hn:hn-app-selected-story app)) (null jobs))))
             (let ((online nil)
                   (story (hn:make-hn-story :id 7)))
               (setf (hn:hn-app-backend app)
                     (fixture-backend
                      (lambda (url)
                        (declare (ignore url))
                        (unless online (error "Fixture offline"))
                        (generix.json:parse-json "{\"id\":7,\"children\":[]}"))))
               (hn::hn-app-set-focus-pane app :comments)
               (select story)
               (finish)
               (check "Failure of both transports reports an error and prevents clipping"
                 (and (search "Fixture offline" (status)) (blocked)))
               (setf online t)
               (select story)
               (finish)
               (check "A successful retry can deliver a genuinely empty thread"
                 (and (hn::%hn-thread-current-p app) (null (hn:hn-app-comments app)) (null jobs)))))
        (setf (hn:hn-app-backend app) original)))))

(defun stories-pane-tests (s win app)
  (let* ((root (ui-app-root app))
         (split (ui-find-node root :hn-split))
         (button (ui-find-node root :hn-toggle-stories))
         (tree (ui-find-node root :hn-comment-tree))
         (story (hn:hn-app-selected-story app))
         (first-comment (hn:hn-app-selected-comment app))
         (original (ui-sash-position split))
         (position (- original 40)))
    (flet ((key (sym &optional (mods 0))
             (app-handle-key app win (session-engine s) 0 sym mods 1))
           (click (node)
             (let* ((entry (window-entry win))
                    (x (+ (surface-entry-x entry) (ui-draw-x node root) 3))
                    (y (+ (surface-entry-y entry) (ui-draw-y node root) 3)))
               (app-pointer-button app win (session-engine s) x y 272 1 0)
               (app-pointer-button app win (session-engine s) x y 272 0 0)
               (pump s 2))))
      (setf (ui-sash-position split) position)
      (pump s 2)
      (let ((width (ui-w tree)))
        (key #x73 4)
        (check "Stories starts visible and Ctrl+s leaves the layout alone"
          (and (not (split-collapsed-p split)) (funcall (ui-button-active-fn button))))
        (key #x73)
        (pump s 2)
        (check "s hides Stories, focuses comments and rewraps the thread across the freed width"
          (and (split-collapsed-p split) (not (funcall (ui-button-active-fn button)))
               (null (ui-find-node root :hn-story-list :active-only t))
               (eq :comments (hn:hn-app-focus-pane app)) (eq tree (ui-focused-node root))
               (= (+ width position) (ui-w tree) (hn::ctree-cached-width tree))
               (eq story (hn:hn-app-selected-story app))
               (eq first-comment (hn:hn-app-selected-comment app))))
        (when (uiop:getenvp "GENERIX_HN_CAPTURE")
          (capture s "build/hacker-news-collapsed.png"))
        (key #x6a) ; j
        (let ((reply (hn:hn-app-selected-comment app)))
          (click split)
          (check "Clicking the left sash restores the custom split and keeps the selected reply"
            (and (not (eq reply first-comment)) (eq reply (hn:hn-app-selected-comment app))
                 (eq story (hn:hn-app-selected-story app))
                 (funcall (ui-button-active-fn button))
                 (= position (ui-sash-position split) (ui-w (first (ui-active-children split))))
                 (= width (ui-w tree) (hn::ctree-cached-width tree)))))
        (key #x6b) ; k
        (click button)
        (key #x2f) ; /
        (key #x73)
        (check "Typing s in search leaves the toolbar's collapsed state intact"
          (and (split-collapsed-p split) (string= "s" (ui-value (hn::%hn-search-input app)))))
        (setf (ui-value (hn::%hn-search-input app)) "")
        (key #xff1b)
        (check "Esc from search returns to the visible thread"
          (and (split-collapsed-p split) (eq tree (ui-focused-node root))))
        (click button)
        (check "The toolbar restores the list and story navigation"
          (and (not (split-collapsed-p split)) (eq :stories (hn:hn-app-focus-pane app))
               (eq (hn::%hn-story-list app) (ui-focused-node root))))
        (dolist (sym '(#x73 #x68 #xff51 #xff09))
          (key #x73)
          (key sym)
          (check (format nil "Key ~X restores visible story focus from full width" sym)
            (and (not (split-collapsed-p split))
                 (eq (hn::%hn-story-list app) (ui-focused-node root)))))
        (setf (ui-sash-position split) original)
        (pump s 2))
      ;; Reflow both control groups in a small tile, then restore the
      ;; compositor's layout. The wider thread can fit its actions in one row.
      (let ((browser (ui-find-node root :hn-btn-browser))
            (inspect (ui-find-node root :hn-btn-inspect))
            (status (ui-find-node root :hn-status)))
        (ui-layout root 0 0 800 540)
        (check "Open in Browser shows the shortcut and fits in a narrow tile"
          (and (string= "Open in Browser [o]" (ui-label-text browser))
               (>= (ui-w browser) (ui-measure browser 800 540))))
        (check "A narrow tile keeps the feed status and all thread controls visible"
          (and (> (ui-y status) (ui-y button)) (plusp (ui-w status))
               (> (ui-y inspect) (ui-y browser)) (plusp (ui-w inspect))))
        (key #x73)
        (ui-layout root 0 0 800 540)
        (check "A full-width thread fits its actions on one row in the same tile"
          (and (= (ui-y inspect) (ui-y browser)) (plusp (ui-w inspect))))
        (key #x73)
        (pump s 2)
        (check "Restoring the window also restores the split ratio"
          (= original (ui-sash-position split)))))))

(defun check-reader-allocation (s win app)
  (let* ((root (ui-app-root app))
         (entry (window-entry win))
         (canvas (generix.canvas:make-rgba-canvas (surface-entry-width entry) (surface-entry-height entry)))
         (theme (generix.theme:active-theme)))
    (unwind-protect
         (dolist (mode '(:expanded :collapsed))
           (when (eq mode :collapsed) (hn:hn-app-toggle-stories app))
           (pump s 12)
           (dotimes (i 60) (session-step s :timeout-ms 0))
           (dotimes (i 8) (ui-render root canvas theme root))
           (sb-ext:gc :full t)
           (let ((paints (ui-paint-count root)) (before (settled-heap-bytes)))
             (dotimes (i 4096) (session-step s :timeout-ms 0))
             (let ((bytes (- (settled-heap-bytes) before)))
               (check (format nil "~A reader, 4096 idle steps, ~D B and no repaints" mode bytes)
                 (and (zerop bytes) (= paints (ui-paint-count root))))))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 128) (ui-render root canvas theme root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (check (format nil "~A reader, 128 steady renders, ~D B" mode bytes)
                 (zerop bytes)))))
      (generix.canvas:destroy-rgba-canvas canvas))
    (hn:hn-app-toggle-stories app)
    (pump s 2)))

(defun compositor-tests (s dir)
  (let* ((opened-urls nil)
         (opened-notes nil)
         (hn:*hn-state-path* (merge-pathnames "live-state/hn-state.sexp" dir))
         (hn:*hn-notes-directory* (merge-pathnames "live-notes/" dir))
         (hn:*hn-open-url-fn* (lambda (url &key target)
                                (push (cons target url) opened-urls)))
         (hn:*hn-open-note-fn* (lambda (path story)
                                 (push (cons path (hn:story-id story)) opened-notes)))
         (hn:*hn-mute-domains* '("spam.example"))
         (backend (make-instance 'hn:mock-hn-backend))
         (eng (session-engine s)))
    ;; Pre-seed state so story #2 shows a live "+14 new" badge in the demo UI!
    (let ((seed (hn:make-hn-local-state)))
      (setf (gethash 42001002 (hn:hn-state-read-ids seed)) t
            (gethash 42001002 (hn:hn-state-seen-comment-counts seed)) 122)
      (hn:hn-toggle-story-saved seed (hn:hn-fetch-item backend 42001003))
      (hn:save-hn-state seed hn:*hn-state-path*))

    ;; 1. Launch Hacker News app with mock backend
    (let* ((hn:*standalone-hacker-news-p* t)
           (win (hn:open-hacker-news :backend backend :feed :top))
           (app (and win (native-window-app win))))
      (pump s 6)
      (check "Hacker News window opens live with mock stories, boost tags, +N new delta, and comment tree"
        (and win (native-window-live-p win)
             (typep app 'hn:hacker-news-app)
             (= 6 (length (hn:hn-app-stories app)))
             (hn:hn-app-selected-story app)
             (= 42001001 (hn:story-id (hn:hn-app-selected-story app)))
             (= 7 (length (hn:hn-app-comments app)))
             (let ((s2 (find 42001002 (hn:hn-app-stories app) :key #'hn:story-id)))
               (and s2 (hn:story-read-p s2) (= 14 (hn:story-new-comments-delta s2))))))

      ;; Capture demo screenshot while the rich top story & nested thread are displayed!
      (when (uiop:getenvp "GENERIX_HN_CAPTURE")
        (capture s "build/hacker-news-demo.png"))
      (stories-pane-tests s win app)

      ;; 2. Comment tree folding (Tab -> comments, z fold/unfold, Z fold/unfold all, n/p top-level jump)
      (app-handle-key app win eng 0 #xff09 0 1) ; Tab -> focus comments
      (pump s 2)
      (check "Tab toggles focus to comment tree pane"
        (eq :comments (hn:hn-app-focus-pane app)))
      (let* ((ct (hn::%hn-comment-tree app))
             (vis-before (length (hn::ctree-blocks ct))))
        ;; Fold first top-level comment (which has 3 descendants!)
        (app-handle-key app win eng 0 #x7a 0 1) ; 'z'
        (pump s 2)
        (let ((vis-folded (length (hn::ctree-blocks ct)))
              (first-blk (svref (hn::ctree-blocks ct) 0)))
          (check "Pressing 'z' collapses comment subtree and shows [+3] hidden count"
            (and (= vis-before 7)
                 (= vis-folded 4)
                 (hn:comment-collapsed-p (hn:hn-app-selected-comment app))
                 (equal "[+3]" (hn::cblk-hidden-str first-blk)))))
        ;; Expand back with Space
        (app-handle-key app win eng 0 #x20 0 1) ; Space
        (pump s 2)
        (check "Pressing Space expands collapsed comment subtree back to 7 visible comments"
          (and (= 7 (length (hn::ctree-blocks ct)))
               (not (hn:comment-collapsed-p (hn:hn-app-selected-comment app)))))
        ;; 'n' jumps to next top-level comment (42002005), 'p' jumps back (42002001)
        (app-handle-key app win eng 0 #x6e 0 1) ; 'n'
        (pump s 2)
        (let ((id-after-n (hn:comment-id (hn:hn-app-selected-comment app))))
          (app-handle-key app win eng 0 #x70 0 1) ; 'p'
          (pump s 2)
          (check "Keys 'n' and 'p' jump between top-level comments"
            (and (= id-after-n 42002005)
                 (= 42002001 (hn:comment-id (hn:hn-app-selected-comment app))))))
        ;; 'Z' collapses all top-level threads, second 'Z' expands all
        (app-handle-key app win eng 0 #x5a 1 1) ; 'Z'
        (pump s 2)
        (let ((collapsed-count (length (hn::ctree-blocks ct))))
          (app-handle-key app win eng 0 #x5a 1 1) ; 'Z' again
          (pump s 2)
          (check "Shift+Z toggles collapse-all (3 top-level) and expand-all (7 visible)"
            (and (= 3 collapsed-count)
                 (= 7 (length (hn::ctree-blocks ct)))))))

      ;; 3. Switch back to stories pane, navigate with j/k, open links (o / O)
      (app-handle-key app win eng 0 #xff09 0 1) ; Tab -> stories
      (app-handle-key app win eng 0 #x6a 0 1)   ; 'j' -> select story #2
      (pump s 2)
      (check "Navigating with 'j' selects story #2, marks it read, and loads its comments"
        (and (= 42001002 (hn:story-id (hn:hn-app-selected-story app)))
             (hn:story-read-p (hn:hn-app-selected-story app))
             (= 3 (length (hn:hn-app-comments app)))))

      (app-handle-key app win eng 0 #x6f 0 1) ; 'o' -> article URL
      (app-handle-key app win eng 0 #x4f 1 1) ; 'O' -> HN thread URL
      (pump s 2)
      (check "Keys 'o' and 'O' send the article and discussion URLs to the browser hook"
        (and (equal '(:article . "https://lwn.net/Articles/991420/") (second opened-urls))
             (equal '(:thread . "https://news.ycombinator.com/item?id=42001002") (first opened-urls))))

      ;; 4. Bookmark toggle ('b') + Saved feed ('6') + Ask ('4') + Show ('5')
      (app-handle-key app win eng 0 #x62 0 1) ; 'b' -> save story #2
      (pump s 2)
      (app-handle-key app win eng 0 #x36 0 1) ; '6' -> Saved tab
      (pump s 2)
      (check "Key 'b' saves story and '6' switches to offline Saved tab containing saved stories"
        (and (eq :saved (hn:hn-app-feed app))
             (find 42001002 (hn:hn-app-stories app) :key #'hn:story-id)
             (find 42001003 (hn:hn-app-stories app) :key #'hn:story-id)))
      ;; Unsave story #2 from Saved tab
      (app-handle-key app win eng 0 #x62 0 1) ; 'b' -> remove from Saved
      (pump s 2)
      (check "Toggling 'b' again removes story from Saved tab and persists state"
        (not (find 42001002 (hn:hn-app-stories app) :key #'hn:story-id)))

      (app-handle-key app win eng 0 #x34 0 1) ; '4' -> Ask HN
      (pump s 2)
      (let ((ask-story (hn:hn-app-selected-story app))
            (self-lines (hn::ctree-self-lines (hn::%hn-comment-tree app))))
        (check "Key '4' switches to Ask HN and renders story self-text block"
          (and (eq :ask (hn:hn-app-feed app))
               ask-story (= 42001005 (hn:story-id ask-story))
               (plusp (length self-lines)))))

      (app-handle-key app win eng 0 #x6f 0 1)
      (check "Opening a self-post sends its discussion URL to the browser"
        (equal '(:article . "https://news.ycombinator.com/item?id=42001005") (first opened-urls)))

      (app-handle-key app win eng 0 #x35 0 1) ; '5' -> Show HN
      (pump s 2)
      (check "Key '5' switches to Show HN feed"
        (and (eq :show (hn:hn-app-feed app))
             (hn:hn-app-selected-story app)
             (= 42001003 (hn:story-id (hn:hn-app-selected-story app)))))

      ;; 5. Search ('/') + Clip to Notes ('c') + Send to Agent ('a') + Inspect ('i')
      (app-handle-key app win eng 0 #x2f 0 1) ; '/' -> focus search input
      (pump s 2)
      (check "Pressing '/' focuses the search input box"
        (eq (hn::%hn-search-input app) (ui-focused-node (ui-app-root app))))
      (setf (ui-value (hn::%hn-search-input app)) "Game Boy")
      (hn:hn-app-search app "Game Boy")
      (app-handle-key app win eng 0 #xff1b 0 1) ; Escape returns focus to stories
      (pump s 2)
      (check "Search finds matching stories and Escape returns focus to stories list"
        (and (= 1 (length (hn:hn-app-stories app)))
             (= 42001003 (hn:story-id (first (hn:hn-app-stories app))))
             (eq :stories (hn:hn-app-focus-pane app))))

      ;; Clip to SilverBullet Notes ('c')
      (app-handle-key app win eng 0 #x63 0 1) ; 'c'
      (pump s 2)
      (check "Key 'c' clips story + thread to SilverBullet Notes directory"
        (and (= 1 (length opened-notes))
             (= 42001003 (cdar opened-notes))
             (probe-file (caar opened-notes))
             (search "CHROMA" (uiop:read-file-string (caar opened-notes) :external-format :utf-8))))

      ;; Send to Agent ('a') & Inspect ('i')
      (let ((history-before (length (ag:list-dispatch-history))))
        (app-handle-key app win eng 0 #x61 0 1) ; 'a'
        (pump s 2)
        (check "Key 'a' dispatches HN-STORY via present-to-agent"
          (> (length (ag:list-dispatch-history)) history-before)))

      (app-handle-key app win eng 0 #x69 0 1) ; 'i'
      (pump s 4)
      (let* ((iw (session-inspector-win s))
             (iapp (and iw (native-window-live-p iw) (native-window-app iw))))
        (check "Key 'i' opens Object Inspector on selected HN-STORY"
          (and iapp (typep (generix.apps:inspector-app-target iapp) 'hn:hn-story)))
        (when (and iw (native-window-live-p iw))
          (invoke-command 'close-window (window-entry iw))
          (pump s 4)))

      ;; 6. Verify async mailbox drain via poll-hacker-news
      (let ((seq (incf (hn::%hn-feed-seq app)))
            (async-story (hn:make-hn-story :id 99999 :title "Async Mailbox Story"
                                           :url "https://async.example/test" :by "worker"
                                           :score 123 :descendants 5)))
        (async:channel-post (hn::hn-app-inbox app) (list :feed seq :top (list async-story)))
        (pump s 2)
        (check "Session poller poll-hacker-news drains async worker mailbox on compositor thread"
          (and (= 1 (length (hn:hn-app-stories app)))
               (= 99999 (hn:story-id (first (hn:hn-app-stories app)))))))

      (request-order-tests app)

      ;; Restore Top feed before idle gate
      (hn:hn-app-select-feed app :top :force t)
      (pump s 4)

      ;; 7. Strict 0 B idle allocation gate across 4,096 idle session-step calls
      (generix.notifications:dismiss-notification :all)
      (check-reader-allocation s win app)

      ;; Splicing uses the displayed object even when the app supplied its
      ;; own backend. Exercise both pointer handlers and the real REPL field.
      (let* ((stories (hn::%hn-story-list app))
             (tree (hn::%hn-comment-tree app))
             (story (hn::srow-story (svref (hn::s-list-rows stories) 0)))
             (block (svref (hn::ctree-blocks tree) 0))
             (id (hn:comment-id (hn::cblk-comment block)))
             (w (invoke-command 'generix.workbench:open-workbench-shell nil))
             (model (generix.workbench::shell-model (native-window-app w)))
             (field (generix.shell::shell-field model))
             (hn:*hn-backend* nil))
        (setf (generix.shell:shell-app-input-buffer model) "")
        (ui-handle-pointer stories :press (ui-x stories) (ui-y stories) 274 0)
        (check "Middle-clicking a story splices only its ID into the Workbench REPL"
          (and (string= (format nil "~D" (hn:story-id story)) (ui-value field))
               (string= (ui-value field) (generix.shell:shell-app-input-buffer model))))
        (setf (generix.shell:shell-app-input-buffer model) "")
        (ui-handle-pointer tree :press (ui-x tree) (+ (ui-y tree) (hn::cblk-y-offset block)) 274 0)
        (check "Comment IDs use the same splice path and a malformed ID leaves the input alone"
          (and (string= (format nil "~D" id) (ui-value field))
               (null (hn::%splice-object-to-repl (hn:make-hn-story :id "unexpected")))
               (string= (format nil "~D" id) (generix.shell:shell-app-input-buffer model))))))))

(ensure-directories-exist "build/")
(with-checks ("Hacker News Desktop Reader (generix/hacker-news)")
  (with-temp-dir (dir "hacker-news-" :in "build/")
    (hn-unit-tests dir)
    (browser-tests dir)
    (comment-delivery-tests)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&Hacker News checks passed.~%")
