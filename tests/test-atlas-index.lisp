;;;; Saved passage search, durable postings and exact destinations.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.atlas-index-tests
  (:use #:cl #:generix.protocol #:generix.session #:generix.windows #:generix.ui
        #:generix.test-helpers)
  (:local-nicknames (#:a #:generix.atlas) (#:p #:generix.palette) (#:hb #:generix.handbook)
                    (#:wb #:generix.workbench) (#:ed #:generix.editor)))
(in-package #:generix.atlas-index-tests)

(defun fixture (root name text)
  (let ((path (merge-pathnames name root)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text out))
    path))

(defun hits (index query)
  (let (ids)
    (a::map-matches index query
      (lambda (rows i pos) (declare (ignore rows pos)) (push i ids)))
    (nreverse ids)))

(defun check-data (root notes folder)
  (let* ((file (fixture folder "readme.txt" "Lemon Thyme"))
         (path (merge-pathnames "test.bin" root))
         (corpus (a::collect-sources t notes (list (namestring folder))))
         (index (a::index-corpus-text corpus path)))
    (run-check "Handbook matches reader text across references and skips heading markers"
      (and (hits index "Follow this link") (hits index "Under the hood")
           (not (hits index "## Under the hood"))))
    (run-check "Index is owner-only and reusable from disk"
      (and (zerop (logand #o077 (sb-posix:stat-mode (sb-posix:stat path))))
           (a::index-cached-p (a::index-corpus-text corpus path))))
    (run-check "Literal matching is case insensitive and reports separate passages"
      (and (= 1 (length (hits index "LEMON thyme"))) (= 3 (length (hits index "café at dusk")))
           (null (hits index "café.*dusk")) (null (hits index "at"))))
    (run-check "Match set agrees with a direct scan, including punctuation and repeated triples"
      (let ((rows (a::corpus-rows corpus)))
        (loop for word in '("ion" "che" "CAFÉ" "and thread" "the registry." "++++" "(+ 17" "aaaa")
              always (equal (hits index word)
                            (loop for row across rows for i from 0
                                  when (search word (a::passage-text row) :test #'char-equal) collect i)))))
    (run-check "Overlap, hidden files, links, binary data, oversized files and notebook exclusions"
      (and (= 2 (length (hits index "copper lantern")))
           (null (hits index "skip this secret"))
           (= 2 (length (hits (a::index-corpus-text
                               (a::collect-sources nil notes (list (namestring folder)
                                                                  (namestring folder))) path)
                              "copper lantern")))))
    (fixture folder "readme.txt" "Peach Thyme")
    (let ((fresh (a::index-corpus-text (a::collect-sources t notes (list (namestring folder))) path)))
      (run-check "Same-size edits replace old matches"
        (and (hits fresh "peach thyme") (null (hits fresh "lemon thyme")))))
    (fixture root "test.bin" "broken")
    (let ((restored (a::index-corpus-text corpus path)))
      (run-check "Broken cache rebuilds from source"
        (and (not (a::index-cached-p restored)) (hits restored "lemon thyme")
             (a::index-cached-p (a::index-corpus-text corpus path)))))
    (let ((fallback (a::index-corpus-text corpus (merge-pathnames "readme.txt/cache.bin" folder))))
      (run-check "Search works in memory when the cache cannot be written"
        (and (a::index-memory-only-p fallback) (hits fallback "lemon thyme"))))
    (delete-file file)))

(defun check-source-balance ()
  (let* ((corpus (a::make-corpus))
         (index (a::make-index :corpus corpus)))
    (dolist (source '(:handbook :notes :folders))
      (let ((doc (a::make-document :source source :title "Garden" :page "sample")))
        (dotimes (i (if (eq source :handbook) 100 2))
          (a::add-line corpus doc (1+ i) "A common phrase with repeated aaaaaa."))))
    (setf (a::index-postings index) (a::build-postings (a::corpus-rows corpus)))
    (let ((items (a::index-items index :all "common phrase")))
      (run-check "A common term still leaves room for each source within the passage limit"
        (and (= a::+match-limit+ (length items))
             (= 2 (count :notes items :key #'p:palette-item-provider-id))
             (= 2 (count :folders items :key #'p:palette-item-provider-id)))))
    (run-check "Repeated triples return each line once"
      (= 104 (length (hits index "aaaa"))))
    (let ((row (aref (a::corpus-rows corpus) 0)))
      (run-check "A moved passage with two possible destinations is never guessed"
        (null (a::locate-line (vector "extra line" (a::passage-text row) (a::passage-text row)) row))))))

(defun pump (s &optional (n 3))
  (dotimes (i n) (session-step s :timeout-ms 5)))

(defun press (s key)
  (dolist (state '(1 0))
    (generix.hal:hal-inject-key (session-backend s) 0 key 0 state))
  (pump s))

(defun settle (s)
  (loop repeat 600 while (or a::*due* a::*building* wb::*picker-receiver*)
        do (pump s 1) (sleep 0.002))
  (assert (not (or a::*due* a::*building* wb::*picker-receiver*)))
  (pump s))

(defun dialog () (native-window-app (p:meta-run-window)))
(defun results () (p:meta-run-results (dialog)))
(defun selected () (nth (p:meta-run-selected-index (dialog)) (results)))
(defun provider (item) (p:palette-item-provider-id item))
(defun search-for (s query)
  (p:meta-run-open-with-prefix query s)
  (settle s)
  (remove-if-not (lambda (x) (typep x 'p::passage-item)) (results)))

(defun check-reader (s)
  (p:meta-run-open-with-prefix "?quick search" s)
  (press s #xff1b)
  (settle s)
  (run-check "A quick dismissal cancels queued disk work"
    (and (not (p:meta-run-window)) (null a::*index*)))
  (p:meta-run-open-with-prefix "needle and thread" s)
  (run-check "Cold search schedules a background build" (and a::*due* (p::atlas-pending-p (dialog))))
  (p::edit-query (dialog) "?owns the registry")
  (settle s)
  (run-check "Worker finishes against the current query and default sources are Handbook only"
    (and (eq (provider (selected)) :handbook) (search "owns the registry" (p:palette-item-detail (selected)))
         (null (hits a::*index* "café at dusk"))))
  (press s #xff0d)
  (let* ((window (find-if (lambda (w) (typep (native-window-app w) 'hb:handbook-app))
                          (session-native-windows s)))
         (place (hb::current (hb::app-panel (native-window-app window)))))
    (run-check "Return opens the chapter at the matched depth and line"
      (and (null (p:meta-run-window)) (equal "start" (hb::place-value place))
           (= 2 (hb::place-depth place)) (= 9 (hb::place-line place))))
    (search-for s "?owns the registry")
    (press s #xffc1)
    (press s #xff54)
    (press s #xff0d)
    (let ((whole (hb::current (hb::app-panel (native-window-app window)))))
      (run-check "View whole document opens the same Handbook chapter from the beginning"
        (and (null (p:meta-run-window)) (equal "start" (hb::place-value whole))
             (not (hb::place-line whole))))))
  (p:meta-run-open-with-prefix "needle and thread" s)
  (a::rebuild)
  (p:open-meta-run-picker "Private picker" nil "Empty")
  (settle s)
  (run-check "Late publications cannot replace a dedicated picker"
    (and (eq :picker (p:meta-run-category (dialog))) (not (results))))
  (press s #xff1b))

(defun check-sources (s folder)
  (invoke-command 'a::atlas-sources (generix.file-browser:intern-fs-entry folder))
  (run-check "Source picker offers the presented folder without enabling it"
    (and (eq :picker (p:meta-run-category (dialog))) (not (a::folders))
         (find-if (lambda (row) (and (equal "Include chosen" (p:palette-item-label row))
                                     (equal (namestring folder) (p:palette-item-detail row)))) (results))
         (ui-find-node (ui-app-root (dialog)) :atlas-folder)))
  (generix.notifications:dismiss-notification :all)
  (pump s)
  (capture-session-png s "build/atlas-sources.png")
  (p::edit-query (dialog) "Include")
  (press s #xff0d)
  (settle s)
  (run-check "Folder opt-in returns only its own passages"
    (and (equal (a::folders) (list (namestring folder)))
         (= 1 (length (search-for s "café at dusk")))))
  (press s #xff1b)
  (p:meta-run-open-with-prefix ">atlas-sources" s)
  (press s #xff0d)
  (p::edit-query (dialog) "Enable Workbench")
  (press s #xff0d)
  (settle s)
  (run-check "Enable local Notes from Meta-Run"
    (and (setting-value :atlas-notes-p) (= 3 (length (search-for s "café at dusk")))))
  (run-check "Docs contains both note passages and Files contains the chosen text file"
    (and (= 2 (length (search-for s "?café at dusk")))
         (every (lambda (x) (eq :notes (provider x))) (results))
         (= 1 (length (search-for s "@café at dusk"))) (eq :folders (provider (selected)))
         (null (search-for s ">café at dusk"))))
  (run-check "An ordinary All query mixes existing command names and indexed text"
    (progn (search-for s "open-handbook")
           (and (find :cmd (results) :key #'p:palette-item-kind)
                (find :folders (results) :key #'provider))))
  (press s #xff1b))

(defun check-navigation (s path)
  (search-for s "copper lantern")
  (press s #xffbf)
  (press s #xff54)
  (let* ((choice (selected)) (key (p::passage-key choice)))
    (run-check "Preview includes the neighboring lines from this note"
      (and (equal "The north gate is open." (p::passage-before choice))
           (equal "Keep a spare wick." (p::passage-after choice))))
    (a::rebuild)
    (settle s)
    (run-check "A rebuild preserves the selected passage and expanded layout"
      (and (p::atlas-expanded-p (dialog)) (equal key (p::passage-key (selected)))))
    (generix.notifications:dismiss-notification :all)
    (pump s 12)
    (capture-session-png s "build/atlas-notes.png")
    (dotimes (i 64) (session-step s :timeout-ms 0))
    (sb-ext:gc :full t)
    (let ((before (settled-heap-bytes)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((n (- (settled-heap-bytes) before)))
        (run-check (format nil "4096 idle ticks with real passages allocate ~D B" n) (zerop n)))))
  (press s #xffc1)
  (run-check "A note offers typed file actions tied to its saved path"
    (let ((object (generix.presentation-menu:presentation-menu-object (session-presentation-menu s))))
      (and (typep object 'generix.file-browser:fs-entry)
           (equal (p:palette-item-object (selected)) (generix.file-browser:entry-path object)))))
  (capture-session-png s "build/atlas-action-note.png")
  (press s #xff0d)
  (settle s)
  (let* ((wb (wb::picker-workbench)) (buffer (wb:code-buffer (wb::widget wb :note-view))))
    (run-check "The second passage opens in Notes on the correct line and column"
      (and (eq (wb:workbench-mode wb) :notes) (= 4 (ed:buffer-cursor-line buffer))
           (= 9 (ed:buffer-cursor-col buffer)))))
  (search-for s "@café at dusk")
  (fixture (uiop:pathname-directory-pathname path) "garden.txt"
           (format nil "New preface~%Find the café at dusk.~%Use open-handbook to read."))
  (press s #xff0d)
  (settle s)
  (let* ((wb (wb::picker-workbench)) (buffer (wb:code-buffer (wb:workbench-code wb))))
    (run-check "A moved line opens at its new position in the Workbench Editor"
      (and (eq (wb:workbench-mode wb) :code) (equal (ed:buffer-pathname buffer) path)
           (= 1 (ed:buffer-cursor-line buffer)) (= 9 (ed:buffer-cursor-col buffer))))
    (setf (setting-value :atlas-buffers-p) nil)
    (search-for s "@café at dusk")
    (press s #xffc1)
    (press s #xff54)
    (press s #xff0d)
    (settle s)
    (run-check "Whole document reuses the file buffer and resets both coordinates"
      (and (null (p:meta-run-window)) (eq buffer (wb:code-buffer (wb:workbench-code wb)))
           (zerop (ed:buffer-cursor-line buffer)) (zerop (ed:buffer-cursor-col buffer))))
    (search-for s "?copper lantern")
    (let ((old (selected)))
      (press s #xffc1)
      (a::rebuild)
      (setf (setting-value :atlas-notes-p) nil)
      (run-check "Revoking Notes drops visible matches and menu immediately"
        (and (not (results)) (not (generix.presentation-menu:presentation-menu-open-p
                                    (session-presentation-menu s)))))
      (settle s)
      (funcall (p:palette-item-action-fn old))
      (run-check "Revoked results and old work cannot bring Notes back"
        (and (not (results)) (not wb::*picker-receiver*) (not (hits a::*index* "copper lantern")))))))

(with-checks ("Atlas passage index")
  (with-temp-dir (root "atlas-" :in "build/")
    (let* ((notes (merge-pathnames "notes/" root)) (folder (merge-pathnames "chosen/" root))
           (wb:*notes-dir* notes) (wb:*switchyard-notes-provider* (lambda (&rest args) (declare (ignore args)) nil))
           (wb:*workbench-state-path* (merge-pathnames "workbench.sexp" root))
           (generix.settings:*auto-save-config-p* nil)
           (old (uiop:getenv "GENERIX_HANDBOOK_DIR")) (cache (uiop:getenv "XDG_CACHE_HOME"))
           (path (fixture folder "garden.txt" (format nil "Find the café at dusk.~%Use open-handbook to read."))))
      (unwind-protect
           (progn
             (sb-posix:setenv "GENERIX_HANDBOOK_DIR" (namestring (truename "tests/fixtures/handbook/")) 1)
             (sb-posix:setenv "XDG_CACHE_HOME" (namestring root) 1)
             (fixture notes "Garden/Lantern walk.md"
                      (format nil "# Lantern walk~%Leave a copper lantern at the café at dusk.~%Turn inland at the café at dusk.~%The north gate is open.~%Hang the copper lantern beside the old clock.~%Keep a spare wick."))
             (fixture notes "_plug/skip.md" "skip this secret")
             (fixture folder ".private/hidden.md" "skip this secret")
             (fixture folder "bytes.txt" (concatenate 'string "skip this secret" (string #\Nul)))
             (fixture folder "big.md" (concatenate 'string "skip this secret" (make-string a::+file-limit+ :initial-element #\x)))
             (sb-posix:symlink (fixture root "outside.txt" "skip this secret") (merge-pathnames "link.txt" folder))
             (sb-posix:symlink root (merge-pathnames "loop" folder))
             (check-data root notes folder)
             (check-source-balance)
             (let ((s (make-workspace-session :headless-p t :nested-p nil :width 1160 :height 740
                                              :launch-listener-p nil :launch-inspector-p nil)))
               (unwind-protect
                    (progn (check-reader s) (check-sources s folder) (check-navigation s path))
                 (destroy-desktop-session s))))
        (if old (sb-posix:setenv "GENERIX_HANDBOOK_DIR" old 1) (sb-posix:unsetenv "GENERIX_HANDBOOK_DIR"))
        (if cache (sb-posix:setenv "XDG_CACHE_HOME" cache 1) (sb-posix:unsetenv "XDG_CACHE_HOME"))))))
