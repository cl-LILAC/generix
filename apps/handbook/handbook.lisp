(in-package #:generix.handbook)

;;;; One independent reader per host, whether the host is a window or Docs.
(defstruct place kind value (depth 0) (offset 0) line)
(defclass reader-panel (ui-vstack)
  ((book :initform nil :accessor book)
   (place :initform nil :accessor current)
   (back :initform nil :accessor past)
   (forward :initform nil :accessor future)
   (keys :initform nil :accessor live-keys)
   (contents :initform :auto :accessor contents-mode)
   (volume :initform nil :accessor contents-volume)
   (problem :initform nil :accessor load-problem))
  (:default-initargs :id :handbook-reader :padding 6 :gap 5 :weight 1))

(defclass reading-pane (ui-scroll-view)
  ((jump :initform nil :accessor pending-jump))
  (:default-initargs :id :reader-scroll :weight 1 :well-p t :shrink-p t))

(defclass contents-pane (ui-scroll-view)
  ((destination :initform nil :accessor pending-link))
  (:default-initargs :id :reader-nav-scroll :weight 1 :shrink-p t))

(defmethod ui-layout :after ((pane contents-pane) x y w h)
  (declare (ignore x w h))
  ;; Reveal the chapter once on navigation. Continuous recentering would
  ;; prevent the reader from scrolling the table of contents independently.
  (let ((link (shiftf (pending-link pane) nil)))
    (when link
      (let ((top (- (ui-y link) y)) (height (generix.ui::viewport-height pane)))
        (when (or (minusp top) (> (+ top (ui-h link)) height))
          (ui-scroll-to pane :y (+ (ui-scroll-y pane) top (- (floor height 3)))))))))

(defun widget (reader id) (ui-find-node reader id))
(defun reading-pane (reader) (widget reader :reader-scroll))
(defun depth-of (reader) (if (current reader) (place-depth (current reader)) 0))

(defun focus-pane (reader)
  (when (ui-root-of reader)
    (ui-focus (ui-root-of reader) (reading-pane reader))))

(defmethod ui-layout :after ((node reading-pane) x y w h)
  (declare (ignore x w h))
  ;; Anchor positions depend on the available width and the current font.
  (let ((to (pending-jump node)))
    (when to
      (setf (pending-jump node) nil)
      (ui-scroll-to node :y
                    (if (numberp to) to
                        (+ (ui-scroll-y node) (- (ui-y to) y 12)))))))

(defclass reader-toolbar (ui-container) ())

(defmethod ui-measure ((node reader-toolbar) w h)
  (destructuring-bind (navigation search) (ui-children node)
    (multiple-value-bind (left height) (ui-measure navigation w h)
      (values 120 (if (< w (+ left 70 (ui-measure search w h))) (+ height height 4) height)))))

(defmethod ui-layout ((node reader-toolbar) x y w h)
  (destructuring-bind (navigation search) (ui-children node)
    (multiple-value-bind (left height) (ui-measure navigation w h)
      (if (> h height)
          (progn (ui-layout navigation x y w height)
                 (ui-layout search x (+ y height 4) w height))
          (progn (ui-layout navigation x y left h)
                 (ui-layout search (+ x left 4) y (max 0 (- w left 4)) h))))))

(defun narrow-p (reader &optional (width (ui-w reader)))
  (< width (* 50 *ui-font-size*)))

(defun visible (node show)
  (unless (eq (ui-visible-p node) show) (setf (ui-visible-p node) show)))

(defmethod ui-layout :before ((reader reader-panel) x y w h)
  (declare (ignore x y h))
  ;; UI-W still holds the previous width here. Choose columns before the
  ;; reading pane consumes a pending jump at the new wrapping width.
  (let* ((narrow (narrow-p reader w))
         (open (case (contents-mode reader) (:show t) (:hide nil) (t (not narrow))))
         (root (ui-root-of reader))
         (focused (and root (ui-focused-node root)))
         (nav (widget reader :reader-contents))
         (width (if narrow 48 (* 18 *ui-font-size*)))
         (layers (widget reader :reader-layers)))
    (unless (= (ui-min-w nav) width) (setf (ui-min-w nav) width))
    (unless (= (ui-weight nav) (if narrow 1 0)) (setf (ui-weight nav) (if narrow 1 0)))
    (visible nav open)
    (visible (reading-pane reader) (not (and narrow open)))
    (when (and focused (not (ui-focused-node root)))
      (ui-focus root (if open (widget reader :reader-toggle) (reading-pane reader))))
    (visible (widget reader :reader-heading) (not narrow))
    (visible (widget reader :reader-hint) (>= w (* 62 *ui-font-size*)))
    (let ((labels (if (< w (* 34 *ui-font-size*))
                      '((0 "User") (1 "Hacker") (2 "Design"))
                      '((0 "User") (1 "Lisp hacker") (2 "System designer")))))
      (unless (equal (segmented-options layers) labels) (setf (segmented-options layers) labels)))))

(defun message (reader text &optional role)
  (let ((status (widget reader :reader-status)))
    (setf (ui-label-text status) text (label-color-role status) role)))

(declaim (ftype function visit visit-page follow-reference show-place))

(defun save-position (reader)
  (when (current reader)
    (setf (place-offset (current reader)) (ui-scroll-y (reading-pane reader))
          (place-line (current reader)) nil)))

(defun visit (reader kind value &key line (depth (depth-of reader)))
  (when (current reader)
    (save-position reader)
    (push (current reader) (past reader)))
  (setf (future reader) nil)
  (show-place reader (make-place :kind kind :value value :depth depth :line line)))

(defun visit-page (reader destination)
  (multiple-value-bind (page line) (split-destination (book reader) destination)
    (if page
        (visit reader :chapter (item-id page)
               :depth (max (depth-of reader) (if line (line-depth line) 0))
               :line (and line (line-number-of line)))
        (message reader (format nil "No such chapter or heading in this edition – ~A" destination) :warn))))

(defun history-step (reader backwards)
  (when (if backwards (past reader) (future reader))
    (save-position reader)
    (if backwards
        (progn (push (current reader) (future reader)) (show-place reader (pop (past reader))))
        (progn (push (current reader) (past reader)) (show-place reader (pop (future reader)))))))

(defun follow-reference (reader ref)
  (if (equal (item-kind ref) "link")
      (visit-page reader (item-target ref))
      (visit reader :reference ref)))

(defun copy-action (reader text &optional (label "Copy example"))
  (ui-btn label
          (lambda ()
            (let ((s generix.session:*active-session*))
              (if (generix.hal:copy-clipboard-text (and s (generix.session:session-backend s)) text)
                  (message reader "Copied to the clipboard" :ok)
                  (message reader "Clipboard copy failed. The example is still here." :warn))))
          :id :reader-copy :hint "Copy the original text without running it"))

(defun code-widgets (reader text &optional id)
  (list (paragraph text :style :code :id id)
        (ui-row :padding 0 (copy-action reader text))))

(defun page-link (reader page &key line)
  (let ((id (item-id page)))
    (ui-btn (item-label page)
            (lambda ()
              (if line
                  (visit reader :chapter id :line (line-number-of line)
                         :depth (max (line-depth line) (depth-of reader)))
                  (visit-page reader id)))
            :id (list :page id) :tooltip (json-field page "precis"))))

(defun guide-link (reader guide)
  (ui-btn (case (first guide)
            (:window-management "BSP tiling") (:live-hacking "Live hacking")
            (:ui-toolkit "UI toolkit") (:plugins "Plugins")
            (:architecture "Architecture") (t (second guide)))
          (lambda () (visit reader :guide (first guide))) :tooltip (second guide)))

(declaim (ftype function install-reader-controls))

(defun upgrade-reader-controls (reader)
  ;; A source reload updates the class of an open panel, but not the
  ;; existing widgets or the closures that refer to it. Upgrade in place
  ;; on the next navigation, outside the layout and paint paths.
  (unless (widget reader :reader-index)
    (let ((query (ui-value (widget reader :reader-query))))
      (install-reader-controls reader)
      (setf (ui-value (widget reader :reader-query)) query)
      t)))

(defun build-contents (reader &optional selection)
  (upgrade-reader-controls reader)
  ;; Choosing a volume browses its table of contents. It should neither
  ;; displace the current article nor add an entry to reading history.
  (let* ((book (book reader)) (volumes (and book (edition-volumes book)))
         (selected (or selection (and book (item-id (aref volumes 0))) :quick))
         (shelf (eq selected :volumes)) (many (> (length volumes) 1))
         (root (ui-root-of reader))
         (focused (and root (ui-focused-node root)))
         (items nil))
    (setf (contents-volume reader) selected)
    (visible (widget reader :reader-volumes) (and many (not shelf)))
    (visible (widget reader :reader-index) (plusp (length (edition-catalog book))))
    (cond
      (shelf
       (push (ui-lbl "VOLUMES" :font :ui-bold :color-role :accent) items)
       (when (plusp (length (edition-routes book)))
         (push (ui-btn "Read by question" (lambda () (visit reader :routes nil))
                       :id :reader-routes) items))
       (loop for vol across volumes do
         (let* ((id (item-id vol))
                (count (count id (edition-pages book) :test #'equal
                              :key (lambda (p) (json-field p "volume")))))
           (push (ui-btn (format nil "~A  (~D)" (item-label vol) count)
                         (lambda () (build-contents reader id)) :id (list :volume id))
                 items)))
       (push (ui-btn "Quick guides" (lambda () (build-contents reader :quick))
                     :id :reader-guides) items))
      ((stringp selected)
       (let ((vol (find selected volumes :test #'equal :key #'item-id)))
         (push (ui-lbl (string-upcase (item-label vol)) :font :ui-bold :color-role :accent) items))
       (loop with group = nil for page across (edition-pages book)
             when (equal selected (json-field page "volume")) do
         (let ((next (json-field page "group")))
           (when (and next (not (equal next group)))
             (setf group next)
             (push (ui-lbl next :font :ui-bold :color-role :muted) items)))
         (let ((button (page-link reader page)) (here (current reader)))
           (when (and here (eq (place-kind here) :chapter)
                      (equal (place-value here) (item-id page)))
             (setf (ui-button-latched-p button) t))
           (push button items)))))
    (when (or (not many) (eq selected :quick))
      (push (ui-lbl "QUICK GUIDES" :font :ui-bold :color-role :accent) items)
      (dolist (guide generix.workbench::*handbook-chapters*)
        (push (guide-link reader guide) items)))
    (ui-rebuild-children (widget reader :reader-list) (nreverse items))
    (let ((pane (widget reader :reader-nav-scroll))
          (buttons (ui-children (widget reader :reader-list))))
      (setf (pending-link pane) (find-if (lambda (node) (and (typep node 'ui-button)
                                                             (ui-button-latched-p node)))
                                         buttons))
      ;; Hiding All volumes or replacing a focused volume button clears
      ;; focus at the root. Shortcuts only reach this panel through a child.
      (when (and focused (not (ui-focused-node root)))
        (ui-focus root (or (pending-link pane) (find-if #'ui-focusable-p buttons)
                           (widget reader :reader-toggle))))
      (ui-scroll-to pane :y 0))))

(defun volume-label (book page)
  (item-label (find (json-field page "volume") (edition-volumes book) :key #'item-id :test #'equal)))

(defun page-context (book page)
  (format nil "~A   /   ~A~@[   /   ~A~]" (volume-label book page)
          (item-label page) (json-field page "group")))

(defun figure-widgets (book page anchor)
  (when anchor
    (loop for block across (json-field page "figures")
          when (equal (json-field block "anchor") anchor) append
      (loop for fig across (json-field block "images")
            for image = (load-illustration book fig)
            append (list (or image (paragraph (format nil "Figure unavailable – ~A" (json-field fig "title"))
                                              :style :warning))
                         (paragraph (json-field fig "caption") :style :caption))))))

(defun chapter-widgets (reader page depth)
  (let* ((book (book reader)) (pages (edition-pages book))
         (index (position page pages))
         (items nil) (block nil) (start nil))
    (flet ((emit (node) (push node items)))
      (emit (paragraph (page-context book page) :style :section))
      (let ((warning (review-warning page)))
        (when warning (emit (paragraph warning :style :warning :id :reader-review))))
      (loop for line across (chapter-lines page) when (<= (line-depth line) depth) do
        (let ((kind (item-kind line)) (id (line-number-of line)))
          (cond
            ((equal kind "blank"))
            ((equal kind "fence")
             (if start
                 (progn
                   (dolist (w (code-widgets reader (format nil "~{~A~^~%~}" (nreverse block)) start))
                     (emit w))
                   (setf block nil start nil))
                 (setf start id)))
            ((equal kind "code") (push (line-text line) block))
            ((equal kind "heading")
             (let* ((heading (line-text line)) (title (uiop:string-prefix-p "# " heading)))
               (emit (paragraph (string-trim '(#\# #\Space) heading)
                                :style (if title :title :heading) :id id))
               (dolist (widget (figure-widgets book page (line-anchor line))) (emit widget))))
            (t (emit (paragraph (line-parts line) :id id :keys (live-keys reader)
                                :follow (lambda (ref) (follow-reference reader ref))))))))
      (when (< depth 2)
        (emit (ui-row :padding 0
                      (ui-btn (if (zerop depth) "Continue into Lisp" "Continue into system design")
                              (lambda ()
                                (let ((line (find (1+ depth) (chapter-lines page) :key #'line-depth)))
                                  (visit reader :chapter (item-id page) :depth (1+ depth)
                                         :line (when line (line-number-of line)))))))))
      (when (plusp (length (json-field page "examples")))
        (emit (paragraph "Companion files" :style :heading))
        (loop for file across (json-field page "examples") do
          (let ((name file))
            (emit (ui-btn name (lambda () (visit reader :example name)))))))
      (emit (make-instance 'ui-divider))
      (emit (paragraph (format nil "~A    ·    ~A" (string-capitalize (json-field page "status"))
                               (or (review-warning page) (json-field page "verified"))) :style :caption))
      (when (< (1+ index) (length pages))
        (let ((next (aref pages (1+ index))))
          (emit (ui-btn (format nil "Next    /    ~A" (item-label next))
                        (lambda () (visit-page reader (item-id next))) :id :reader-next))))
      (nreverse items))))

;;;; A reference can point to a live descriptor, a recorded file and line,
;;;; or just the edition text. Never invoke the command being described.
(defun live-descriptor (kind name &optional owner)
  ;; A plugin can register another symbol with the same print name. Respect
  ;; the recorded package and decline unqualified, ambiguous lookups.
  (flet ((unique (target items key)
           (let ((found nil))
             (dolist (item items found)
               (let ((id (funcall key item)))
                 (when (and (string-equal target id)
                            (or (null owner)
                                (and (symbolp id) (symbol-package id)
                                     (string-equal owner (package-name (symbol-package id))))))
                   (when found (return nil))
                   (setf found item)))))))
    (cond ((member kind '("key" "cmd") :test #'equal)
           (unique (subseq name 0 (position #\Space name)) (list-commands) #'command-name))
          ((equal kind "app") (unique name (list-applications) #'application-name))
          ((equal kind "protocol") (unique name (list-protocols) #'protocol-name))
          ((equal kind "setting") (unique name (list-settings) #'setting-name)))))

(defun local-source (ref)
  (let ((source (json-field ref "source")))
    (when (and source (uiop:string-prefix-p "generix/" source) (not (search ".." source))
               (every (lambda (ch) (or (alphanumericp ch) (find ch "/-._"))) source))
      (ignore-errors
        (let* ((root (truename (desktop-root)))
               (relative (subseq source (length "generix/")))
               (path (and (or (uiop:string-prefix-p "lisp/" relative)
                              (uiop:string-prefix-p "apps/" relative)
                              (uiop:string-prefix-p "c/" relative)
                              (equal relative "generix.asd"))
                          (merge-pathnames relative root))))
          (when (and path (member (pathname-type path) '("lisp" "asd" "c" "h") :test #'equal)
                     (uiop:subpathp (truename path) root))
            (let ((resolved (generix.world:resolve-source path)))
              (when (and resolved (probe-file resolved))
                (generix.shell:make-source-reference resolved :line (json-field ref "source-line"))))))))))

(defun show-binding (command)
  ;; The command can have several argument rows. Leave the choice and
  ;; capture to Settings. Never displace a rebind already in progress.
  (let* ((win (invoke-command 'open-settings nil))
         (app (and win (generix.windows:native-window-app win))))
    (when (and app (not (generix.settings:settings-capturing-p app)))
      (setf (generix.settings:settings-app-tab app) :keybinds
            (generix.settings:settings-app-keymap-name app) :global-wm
            (generix.settings:settings-app-filter app) (string-downcase (command-name command))))))

(defun related-pages (reader ref entry)
  (let* ((book (book reader))
         (ids (and entry (strings-field entry "chapters")))
         (guide (and entry (find-page book (json-field entry "guide"))))
         (cover (format nil "~A:~A" (item-kind ref) (item-target ref)))
         (links (when book
                  (loop for page across (edition-pages book)
                        when (or (find (item-id page) ids :test #'equal)
                                 (find cover (strings-field page "covers") :test #'equal))
                          collect (page-link reader page
                                             :line (when entry (chapter-citation page entry)))))))
    (append (when links (cons (paragraph "Read in context" :style :heading) links))
            (when (and guide (not (find (item-id guide) ids :test #'equal)))
              (list (paragraph "Overview" :style :section) (page-link reader guide))))))

(declaim (ftype function shortcut-index key-result))

(defun reference-widgets (reader ref)
  (let* ((entry (find-catalog-entry (book reader) ref))
         (kind (item-kind ref)) (name (item-target ref))
         (key (equal kind "key")) (command (equal kind "cmd"))
         (related (related-pages reader ref entry))
         ;; Short reading lists fit alongside the definition. Keep the
         ;; actions reachable for a ubiquitous command or a key lookup.
         (early-links (and (not key) (<= (length related) 6)))
         (owner (json-field ref "owner"))
         (live (live-descriptor kind name owner))
         (source (or live (local-source ref)))
         (file (json-field ref "source"))
         (location (and file (format nil "~A~@[:~D~]" file (json-field ref "source-line")))))
    (append
     (remove nil
       (list (paragraph (format nil "~A~@[   /   ~A~]" (string-upcase kind) owner) :style :section)
             (paragraph (if (and entry (not key)) (item-label entry) name) :style :title)
             (when (and entry (not key) (not (string-equal name (item-label entry))))
               (paragraph name :style :code))
             (when key (paragraph (format nil "**Live global key**   ~A"
                                          (chord-summary (gethash name (live-keys reader))))))
             (when key (paragraph (format nil "**Published default**   ~A"
                                          (chord-summary (strings-field ref "chords")))))
             (when (json-field ref "doc") (paragraph (json-field ref "doc")))
             (when (json-field entry "detail")
               (paragraph (json-field entry "detail") :id :reader-detail :style :code))))
     (when early-links related)
     (remove nil
       (list
             (when (and (or key command) live)
               (ui-btn "Find in Settings" (lambda () (show-binding live)) :id :reader-settings))
             (when (and (or key command) (find-page (book reader) "bindings"))
               (ui-btn "How to move a shortcut" (lambda () (visit-page reader "bindings#move"))))
             (when live
               (ui-btn "Inspect live object"
                       (lambda ()
                         (invoke-command 'open-inspector nil)
                         (invoke-command 'inspect-anything live))
                       :object live :id :reader-inspect))
             (when location (paragraph location :style :code))
             (when (or file live)
               (paragraph (cond (live "Open the descriptor in your running image. Its definition can differ from the edition.")
                                (source "Open the local file at the recorded line. Edits can move a definition.")
                                (t "This source file is unavailable in the local desktop tree."))
                          :style :caption))
             (when source (ui-btn (if live "Open live source" "Open local file")
                                  (lambda () (invoke-command 'edit-source source))
                                  :id :reader-source))
             (when location (copy-action reader location "Copy location"))))
     (when command
       (let ((rows (loop for binding in (shortcut-index reader)
                         for target = (item-target binding)
                         when (equal name (subseq target 0 (position #\Space target)))
                           collect (key-result reader binding))))
         (when rows (cons (paragraph "Global shortcuts" :style :heading) rows))))
     (unless early-links related))))

(defun shortcut-index (reader)
  (let ((rows (make-hash-table :test #'equal)))
    (when (book reader)
      (loop for ref across (edition-shortcuts (book reader))
            do (setf (gethash (item-target ref) rows) ref)))
    ;; Include personal and plugin bindings absent from this edition.
    (loop for target being the hash-keys of (live-keys reader)
          unless (gethash target rows) do
            (let ((row (make-hash-table :test #'equal)))
              (setf (gethash "kind" row) "key" (gethash "target" row) target
                    (gethash "label" row) target (gethash target rows) row)))
    (sort (loop for row being the hash-values of rows collect row) #'string< :key #'item-target)))

(defun key-result (reader ref)
  (let* ((name (item-target ref)) (live (gethash name (live-keys reader)))
         (stock (json-field ref "chords"))
         (detail (format nil "~A~@[    ·    edition ~A~]"
                         (chord-summary live)
                         (when (and stock (not (equal live (sort (coerce stock 'list) #'string<))))
                           (chord-summary stock)))))
    (paragraph (vector ref "    " detail) :id (list :key name)
               :follow (lambda (row) (visit reader :reference row)))))

(defparameter *catalog-headings*
  '(("app" . "Applications") ("mode" . "Workbench modes") ("cmd" . "Commands")
    ("setting" . "Settings") ("tour" . "Tour cards") ("mcp" . "MCP tools")
    ("protocol" . "Protocols") ("presentation" . "Presentation types")
    ("cli" . "Command lines")))

(defun catalog-heading (kind)
  (or (cdr (assoc kind *catalog-headings* :test #'equal)) kind))

(defun catalog-result (reader entry &optional show-kind)
  (let* ((name (item-target entry)) (kind (item-kind entry))
         (title (item-label entry)) (doc (json-field entry "doc")))
    (list (ui-btn title (lambda () (visit reader :reference entry))
                  :id (list :entry kind name (json-field entry "owner"))
                  :tooltip (or doc name))
          (paragraph (format nil "~@[~A   /   ~]~@[~A   ·   ~]~A"
                             (when show-kind (catalog-heading kind))
                             (unless (string-equal title name) name)
                             (or doc (json-field entry "detail") "See declaration"))
                     :style :caption))))

(defun catalog-widgets (reader kind)
  (let ((rows (edition-catalog (book reader))))
    (if kind
        (list* (paragraph (catalog-heading kind) :style :title)
               (ui-btn "All categories" (lambda () (visit reader :catalog nil)))
               (loop for entry across rows when (equal kind (item-kind entry))
                     append (catalog-result reader entry)))
        (list* (paragraph "Reference index" :style :title)
               (paragraph "Browse the published declarations. Choose a name to see its source and the chapters that use it. Find searches all categories. Keys shows your live shortcuts.")
               (loop for kind in (remove-duplicates (map 'list #'item-kind rows) :test #'equal :from-end t)
                     for total = (count kind rows :test #'equal :key #'item-kind)
                     collect (let ((selection kind))
                               (ui-btn (format nil "~A    (~D)" (catalog-heading kind) total)
                                       (lambda () (visit reader :catalog selection))
                                       :id (list :category kind))))))))

(defun declaration-results (reader query &optional limit)
  ;; Keep a broad match (e.g. "open") from burying the text of the book.
  (when (plusp (length query))
    (let* ((matches (catalog-matches (book reader) query)) (count (length matches)))
      (when matches
        (append
         (list (paragraph (format nil "~D declaration~:P" count) :style :heading))
         (loop for entry in matches repeat (or limit count) append (catalog-result reader entry t))
         (when (and limit (> count limit))
           (list (ui-btn (format nil "Show all ~D declarations" count)
                         (lambda () (visit reader :declarations query)) :id :reader-all-declarations))))))))

(defun result-widgets (reader query keys-only)
  (let* ((book (book reader))
         (terms (uiop:split-string query :separator '(#\Space #\Tab)))
         (chapters (when (and book (not keys-only))
                     (loop for page across (ranked-pages book query)
                           for match = (chapter-match page query (live-keys reader)) when match
                             append (if (eq match :title)
                                        (list (page-link reader page)
                                              (paragraph (json-field page "precis") :style :caption))
                                        (list (page-link reader page :line match)
                                              (paragraph (line-text match (live-keys reader)) :style :caption))))))
         (matches (unless keys-only (declaration-results reader query 4)))
         (keys (loop for ref in (shortcut-index reader)
                     when (matches-all-p
                           terms (format nil "~A ~A ~A ~A" (item-target ref) (or (json-field ref "doc") "")
                                         (chord-summary (gethash (item-target ref) (live-keys reader)))
                                         (chord-summary (strings-field ref "chords"))))
                       collect (key-result reader ref))))
    (append (list (paragraph (if keys-only "Global shortcuts" "Search the Handbook") :style :title))
            (when (plusp (length query)) (list (paragraph (format nil "Results for “~A”" query))))
            (unless (or keys chapters matches)
              (list (paragraph "No matches. Try a command, a key like Super+Space or part of a sentence.")))
            (unless (find #\+ query)
              (if (manual-page book query) (append chapters matches) (append matches chapters)))
            (when keys
              (list (paragraph (format nil "~D global command~:P" (length keys)) :style :heading)
                    (paragraph "Keys come from this session. A different published default appears beside the live key. Select a command for details." :style :caption)))
            keys
            (when (find #\+ query) (append matches chapters)))))

(defun route-link (reader index number id)
  (let* ((book (book reader)) (page (find-page book id)))
    (ui-btn (format nil "~D   ~A   /   ~A" number (volume-label book page) (item-label page))
            (lambda () (visit-page reader id))
            :id (list :route index id) :tooltip (json-field page "title"))))

(defun route-widgets (reader)
  (list* (paragraph "Read by question" :style :title)
         (paragraph "Choose a chapter. Back returns to this list. Your reading depth follows you across volumes.")
         (loop for route across (edition-routes (book reader)) for index from 0 append
           (cons (paragraph (json-field route "question") :style :heading)
                 (loop for id across (json-field route "chapters") for n from 1
                       collect (route-link reader index n id))))))

(defun reader-help (reader)
  (append
   (list (paragraph "Generix Handbook" :style :title)
         (paragraph (or (load-problem reader) "No local edition found.") :style :warning)
         (paragraph "The full volumes and reference index live in cl-LILAC/generix-handbook. Put that checkout beside generix and choose Reload. For a desktop build, run `make stage-handbook` before packaging.")
         (paragraph "These quick guides and the live Keys list work without an edition." :style :heading))
   (loop for guide in generix.workbench::*handbook-chapters* collect (guide-link reader guide))))

(defun place-widgets (reader place)
  (let* ((value (place-value place)) (book (book reader)))
    (ecase (place-kind place)
      (:chapter (chapter-widgets reader (find-page book value) (place-depth place)))
      (:guide (let ((guide (assoc value generix.workbench::*handbook-chapters*)))
                (cons (paragraph (second guide) :style :title) (mapcar #'paragraph (cddr guide)))))
      (:reference (reference-widgets reader value))
      (:catalog (catalog-widgets reader value))
      (:routes (route-widgets reader))
      (:declarations (cons (paragraph (format nil "Results for “~A”" value) :style :title)
                           (or (declaration-results reader value)
                               (list (paragraph "No matching declarations in this edition.")))))
      (:example (let ((file (find value (edition-files book) :test #'equal
                                  :key (lambda (file) (json-field file "name")))))
                  (cons (paragraph value :style :title)
                        (if file (code-widgets reader (json-field file "text"))
                            (list (paragraph "This file is missing from the edition." :style :warning))))))
      ((:search :keys) (result-widgets reader value (eq (place-kind place) :keys)))
      (:help (reader-help reader)))))

(defun show-place (reader place)
  (when (upgrade-reader-controls reader) (build-contents reader))
  (let* ((pane (reading-pane reader))
         (article (widget reader :reader-article))
         (chapter (and (eq (place-kind place) :chapter)
                       (find-page (book reader) (place-value place))))
         (title (if chapter (item-label chapter)
                    (case (place-kind place)
                      ((:catalog :declarations) "Reference index")
                      (:routes "Reading guide")
                      (:reference "Reference") (:search "Search") (:keys "Global shortcuts")
                      (:guide "Quick guides") (:example "Companion file") (t "Handbook")))))
    (when (narrow-p reader)
      ;; The layout pass happens later. The keyboard needs an eligible
      ;; target now, before a navigation button disappears from the tree.
      (setf (contents-mode reader) :auto)
      (visible pane t))
    (setf (current reader) place (live-keys reader) (global-chords)
          (ui-value (widget reader :reader-layers)) (place-depth place)
          (ui-label-text (widget reader :reader-heading)) title
          (ui-enabled-p (widget reader :reader-back)) (not (null (past reader)))
          (ui-enabled-p (widget reader :reader-forward)) (not (null (future reader))))
    (when (member (place-kind place) '(:keys :search :declarations))
      (setf (ui-value (widget reader :reader-query)) (place-value place)))
    (when (and chapter (not (equal (contents-volume reader) (json-field chapter "volume"))))
      (build-contents reader (json-field chapter "volume")))
    (dolist (link (ui-children (widget reader :reader-list)))
      (when (typep link 'ui-button)
        (let ((selected (and chapter (equal (ui-id link) (list :page (item-id chapter))))))
          (setf (ui-button-latched-p link) selected)
          (when selected (setf (pending-link (widget reader :reader-nav-scroll)) link)))))
    (ui-rebuild-children article (place-widgets reader place))
    (setf (pending-jump pane)
          (or (when (place-line place)
                ;; Code is one widget per fence, including its matching source lines.
                (loop for widget in (ui-children article)
                      when (and (integerp (ui-id widget)) (<= (ui-id widget) (place-line place)))
                        maximize (ui-id widget) into id
                      finally (return (and id (ui-find-node article id)))))
              (place-offset place)))
    ;; The volume is already in the article. Keep the verification pin in
    ;; view even when Docs shares a tile with the Workbench inspector.
    (let ((warning (or (load-problem reader) (and chapter (review-warning chapter)))))
      (cond (warning (message reader warning :warn))
            (chapter (message reader (format nil "~A · ~A"
                                             (string-capitalize (json-field chapter "status"))
                                             (json-field chapter "verified")) :muted))
            (t (message reader "Ctrl+F  Find    ·    Alt+Left  Back    ·    Page Up / Down  Read" :muted))))
    (focus-pane reader)
    (ui-invalidate reader :layout t)))

(defun resume-place (reader old)
  ;; Retain identity, never a reference object or a source line from an old
  ;; edition. In particular, Reload on a shortcut should update both columns.
  (when old
    (let ((value (place-value old)) (book (book reader)))
      (case (place-kind old)
        ((:keys :search :guide :declarations) old)
        (:routes (when (plusp (length (edition-routes book))) old))
        (:catalog (let ((entries (edition-catalog book)))
                    (when (and (plusp (length entries))
                               (or (null value) (find value entries :test #'equal :key #'item-kind))) old)))
        (:chapter (when (find-page book value) old))
        (:example (when (find value (edition-files book) :test #'equal
                              :key (lambda (file) (json-field file "name"))) old))
        (:reference
         (let ((ref (if (equal "key" (item-kind value))
                        (progn
                          (setf (live-keys reader) (global-chords))
                          (find (item-target value) (shortcut-index reader) :key #'item-target :test #'equal))
                        (find-catalog-entry book value))))
           (when ref (make-place :kind :reference :value ref :depth (place-depth old)))))))))

(defun reload-handbook (host &optional path)
  "Reread the local edition and live keys in HOST. Keep the previous book on failure.
HOST can be a Handbook app or its reader panel. Return the new book or NIL."
  (let* ((reader (if (typep host 'reader-panel) host (widget (ui-app-root host) :handbook-reader)))
         (old (current reader))
         (replacement
           (handler-case (read-edition (or path (handbook-path)))
             (error (condition)
               (setf (load-problem reader) (format nil "Unable to load Handbook – ~A" condition))
               nil))))
    (save-position reader)
    (cond (replacement
           (setf (load-problem reader) nil (book reader) replacement
                 (past reader) nil (future reader) nil)
           (build-contents reader)
           (show-place reader (or (resume-place reader old)
                                  (make-place :kind :chapter
                                              :value (item-id (aref (edition-pages replacement) 0))))))
          (old (message reader (load-problem reader) :warn))
          (t (build-contents reader) (show-place reader (make-place :kind :help))))
    replacement))

(defun set-depth (reader depth)
  (let* ((here (current reader))
         (page (and (eq :chapter (place-kind here)) (find-page (book reader) (place-value here)))))
    (cond (page
           (let ((first (find depth (chapter-lines page) :key #'line-depth)))
             (visit reader :chapter (item-id page) :depth depth
                    :line (and (plusp depth) first (line-number-of first)))))
          (t (setf (place-depth here) depth)))))

(defun run-search (reader &optional keys-only)
  (let ((query (string-trim '(#\Space #\Tab #\Newline) (ui-value (widget reader :reader-query)))))
    (visit reader (if keys-only :keys :search) query)))

(defun search-focus (reader)
  (let ((field (widget reader :reader-query)))
    (ui-focus (ui-root-of reader) field)
    (ui-text-set-caret field 0)
    (ui-text-set-caret field (length (ui-value field)) t)))

(defun toggle-contents (reader)
  (let ((nav (widget reader :reader-contents)))
    (setf (contents-mode reader) (if (ui-visible-p nav) :hide :show))
    (when (and (eq :hide (contents-mode reader)) (narrow-p reader))
      (visible (reading-pane reader) t)
      (focus-pane reader))
    (ui-invalidate reader :layout t)))

(defun install-reader-controls (panel)
  (let* ((back (ui-btn "Back" (lambda () (history-step panel t))
                       :id :reader-back :hint "Alt+Left"))
         (forward (ui-btn "Fwd" (lambda () (history-step panel nil))
                          :id :reader-forward :hint "Alt+Right"))
         (query (make-instance 'ui-text-input :id :reader-query :weight 1 :min-w 36
                               :tooltip "Search all chapters, declarations and live global shortcuts"
                               :action (lambda (field) (declare (ignore field)) (run-search panel))))
         (layers (make-instance 'ui-segmented-bar :id :reader-layers :weight 1
                                :hint "Each depth includes the preceding text"
                                :options '((0 "User") (1 "Lisp hacker") (2 "System designer"))
                                :on-change (lambda (node depth) (declare (ignore node))
                                             (set-depth panel depth))))
         (navigation (ui-toolbar :padding 0
                                 (ui-btn "Contents" (lambda () (toggle-contents panel)) :id :reader-toggle)
                                 back forward
                                 (ui-btn "Index" (lambda () (visit panel :catalog nil))
                                         :id :reader-index :hint "Browse stock declarations by kind")))
         (search (ui-toolbar :padding 0
                             (ui-lbl "Search" :id :reader-hint :color-role :muted)
                             query
                             (ui-btn "Find" (lambda () (run-search panel)) :id :reader-find)
                             (ui-btn "Keys" (lambda () (run-search panel t))
                                     :id :reader-keys :hint "Filter the live global shortcuts")
                             (ui-btn "Reload" (lambda () (reload-handbook panel)) :id :reader-reload)))
         (toolbar (make-instance 'reader-toolbar :children (list navigation search)))
         (section (ui-row :padding 0
                          (ui-lbl "" :id :reader-heading :shrink-p t :weight 1 :font :ui-bold)
                          layers))
         (contents (ui-col :id :reader-contents :min-w 220 :weight 0 :padding 0 :gap 4
                           (ui-btn "All volumes" (lambda () (build-contents panel :volumes))
                                   :id :reader-volumes)
                           (make-instance 'contents-pane
                                          :children (list (ui-col :id :reader-list :padding 2 :gap 3)))))
         (scroll (make-instance 'reading-pane
                                :children (list (ui-col :id :reader-article :padding 18 :gap 9))))
         (body (ui-row :padding 0 :gap 6 :weight 1 contents scroll)))
    (ui-rebuild-children panel
                         (list toolbar section body
                               (ui-lbl "" :id :reader-status :shrink-p t :font :ui-small)))))

(defun make-reader ()
  (let ((panel (make-instance 'reader-panel)))
    (install-reader-controls panel)
    (reload-handbook panel)
    panel))

(defmethod ui-handle-key ((reader reader-panel) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let ((pane (reading-pane reader)) (mask (logand mods #x4d)))
      (cond ((and (= mask 4) (= ks #x66)) (search-focus reader) t)
            ((and (= mask 8) (= ks #xff51)) (history-step reader t) t)
            ((and (= mask 8) (= ks #xff53)) (history-step reader nil) t)
            ((= ks #xff1b)
             (when (and (narrow-p reader) (eq :show (contents-mode reader))) (toggle-contents reader))
             (focus-pane reader) t)
            ((and (zerop mask) (ui-visible-p pane))
             (case ks
               (#xff50 (ui-scroll-to pane :y 0) t)
               (#xff57 (ui-scroll-to pane :y most-positive-fixnum) t)
               (#xff52 (ui-scroll-to pane :y (- (ui-scroll-y pane) 36)) t)
               (#xff54 (ui-scroll-to pane :y (+ (ui-scroll-y pane) 36)) t)
               ((#xff55 #xff56) (ui-handle-key pane 0 ks mods state))))))))

(defclass handbook-app (ui-window-app)
  ((panel :initform (make-reader) :reader app-panel))
  (:default-initargs :title "Handbook")
  (:documentation "Read the Generix Handbook and explore live bindings alongside published declarations."))

(defmethod initialize-instance :after ((app handbook-app) &key)
  (ui-attach (ui-app-root app) (app-panel app))
  (focus-pane (app-panel app)))

(define-application handbook (:title "Handbook" :default-activity :dev)
  "Read the Handbook, search live shortcuts and look up stock declarations across the system."
  (make-instance 'handbook-app))

(defun show-declaration (reader kind name &key qualified)
  ;; Resolve descriptors by registry identity. Pre-index editions and
  ;; live definitions outside the edition can still use full-text search.
  (let* ((package (and qualified (symbolp name) (symbol-package name)))
         (address (format nil "~A:~@[~A:~]~A" kind (when package (package-name package)) name))
         (entry (catalog-lookup (book reader) address)))
    (if entry
        (visit reader :reference entry)
        (visit reader :search (string-downcase name)))))

(defun show-target (reader target)
  (typecase target
    (string
     (if (find #\: target)
         (multiple-value-bind (ref problem) (catalog-lookup (book reader) target)
           (cond (ref (visit reader :reference ref))
                 (problem (message reader "Ambiguous reference. Include the server or package." :warn))
                 (t (message reader (format nil "Unknown reference – ~A" target) :warn))))
         (let ((page (manual-page (book reader) target)))
           (visit-page reader (if page (item-id page) target)))))
    (command-descriptor (show-declaration reader "cmd" (command-name target) :qualified t))
    (setting-descriptor (show-declaration reader "setting" (setting-name target)))
    (application-descriptor (show-declaration reader "app" (application-name target)))
    (protocol-descriptor (show-declaration reader "protocol" (protocol-name target) :qualified t))
    (t (let ((type (and target (ignore-errors (present-object target)))))
         ;; Never copy the live object's label or contents into the search.
         (cond ((and type (symbolp type))
                (show-declaration reader "presentation" type :qualified t))
               ((current reader)
                (save-position reader)
                (show-place reader (current reader))))))))

(define-command open-handbook ((target presentation-object)) ()
  "Open Handbook at a page ID, page#anchor, kind:name, desktop descriptor or presented object's type. NIL resumes."
  (let ((session generix.session:*active-session*))
    (when session
      (let* ((existing (find-if (lambda (win)
                                  (and (generix.windows:native-window-live-p win)
                                       (typep (generix.windows:native-window-app win) 'handbook-app)))
                                (generix.session:session-native-windows session)))
             (win (generix.session:open-session-tool 'handbook :existing existing)))
        (when (and win (or existing target))
          (show-target (app-panel (generix.windows:native-window-app win)) target))
        win))))

(defun mount-reader (host target)
  (let* ((current (first (ui-children host)))
         (reader (or current (ui-attach host (make-reader)))))
    (when (or target current) (show-target reader target))))

(setf generix.workbench::*handbook-reader* 'mount-reader)

(defun handbook-package-version ()
  "Return the active Handbook reader package version."
  "0.1.0")

(defun handbook-package-self-check ()
  "Exercise the reader panel and offline query path in a package worker."
  (assert (typep (make-instance 'reader-panel) 'reader-panel))
  (assert (matches-all-p '("log") "lilac-logd"))
  (list :ok t :app :handbook :version (handbook-package-version)))
