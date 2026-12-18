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
   (problem :initform nil :accessor load-problem))
  (:default-initargs :id :handbook-reader :padding 6 :gap 5 :weight 1))

(defclass reading-pane (ui-scroll-view)
  ((jump :initform nil :accessor pending-jump))
  (:default-initargs :id :reader-scroll :weight 1 :well-p t :shrink-p t))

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

(defun narrow-p (reader) (< (ui-w reader) (* 50 *ui-font-size*)))

(defun visible (node show)
  (unless (eq (ui-visible-p node) show) (setf (ui-visible-p node) show)))

(defmethod ui-layout :before ((reader reader-panel) x y w h)
  (declare (ignore x y h))
  (let* ((narrow (narrow-p reader))
         (open (case (contents-mode reader) (:show t) (:hide nil) (t (not narrow))))
         (nav (widget reader :reader-contents))
         (width (if narrow 48 (* 18 *ui-font-size*)))
         (layers (widget reader :reader-layers)))
    (unless (= (ui-min-w nav) width) (setf (ui-min-w nav) width))
    (unless (= (ui-weight nav) (if narrow 1 0)) (setf (ui-weight nav) (if narrow 1 0)))
    (visible nav open)
    (visible (reading-pane reader) (not (and narrow open)))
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
            (let* ((s generix.session:*active-session*)
                   (backend (and s (generix.tier1:engine-backend (generix.session:session-engine s))))
                   (result (and backend (ignore-errors (generix.hal:backend-clipboard-set backend text)))))
              (if (or (eq result t) (equal result text)
                      (eql result (length (sb-ext:string-to-octets text :external-format :utf-8))))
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

(defun build-contents (reader)
  (let ((book (book reader)) (items nil))
    (when book
      (loop for vol across (edition-volumes book) do
        (when items (push (make-instance 'ui-divider) items))
        (push (ui-lbl (string-upcase (item-label vol)) :font :ui-bold :color-role :accent) items)
        (loop with group = nil for page across (edition-pages book)
              when (equal (json-field page "volume") (item-id vol)) do
          (let ((next (json-field page "group")))
            (when (and next (not (equal next group)))
              (setf group next)
              (push (ui-lbl next :font :ui-bold :color-role :muted) items)))
          (push (page-link reader page) items))))
    (push (ui-lbl "QUICK GUIDES" :font :ui-bold :color-role :accent) items)
    (dolist (guide generix.workbench::*handbook-chapters*)
      (push (guide-link reader guide) items))
    (ui-rebuild-children (widget reader :reader-list) (nreverse items))))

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
(defun live-descriptor (kind name)
  (cond ((member kind '("key" "cmd") :test #'equal)
         (find (subseq name 0 (position #\Space name)) (list-commands)
               :key #'command-name :test #'string-equal))
        ((equal kind "app") (find name (list-applications) :key #'application-name :test #'string-equal))
        ((equal kind "setting") (find name (list-settings) :key #'setting-name :test #'string-equal))))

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

(defun reference-widgets (reader ref)
  (let* ((kind (item-kind ref)) (name (item-target ref))
         (key (equal kind "key")) (owner (json-field ref "owner"))
         (live (live-descriptor kind name))
         (source (or live (local-source ref)))
         (file (json-field ref "source"))
         (location (and file (format nil "~A~@[:~D~]" file (json-field ref "source-line"))))
         (cover (format nil "~A:~A" kind name)))
    (append
     (remove nil
       (list (paragraph (format nil "~A~@[   /   ~A~]" (string-upcase kind) owner) :style :section)
             (paragraph name :style :title)
             (when key (paragraph (format nil "**Live global key**   ~A"
                                          (chord-summary (gethash name (live-keys reader))))))
             (when key (paragraph (format nil "**Published default**   ~A"
                                          (chord-summary (strings-field ref "chords")))))
             (when (json-field ref "doc") (paragraph (json-field ref "doc")))
             (when (and key live)
               (ui-btn "Find in Settings" (lambda () (show-binding live)) :id :reader-settings))
             (when (and key (find-page (book reader) "bindings"))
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
     (when (book reader)
       (loop for page across (edition-pages (book reader))
             when (member cover (coerce (strings-field page "covers") 'list) :test #'equal)
               collect (page-link reader page))))))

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

(defun result-widgets (reader query keys-only)
  (let* ((book (book reader))
         (terms (uiop:split-string query :separator '(#\Space #\Tab)))
         (chapters (when (and book (not keys-only))
                     (loop for page across (edition-pages book)
                           for match = (chapter-match page query (live-keys reader)) when match
                             append (if (eq match :title)
                                        (list (page-link reader page)
                                              (paragraph (json-field page "precis") :style :caption))
                                        (list (page-link reader page :line match)
                                              (paragraph (line-text match (live-keys reader)) :style :caption))))))
         (keys (loop for ref in (shortcut-index reader)
                     when (matches-all-p
                           terms (format nil "~A ~A ~A ~A" (item-target ref) (or (json-field ref "doc") "")
                                         (chord-summary (gethash (item-target ref) (live-keys reader)))
                                         (chord-summary (strings-field ref "chords"))))
                       collect (key-result reader ref))))
    (append (list (paragraph (if keys-only "Global shortcuts" "Search the Handbook") :style :title))
            (when (plusp (length query)) (list (paragraph (format nil "Results for “~A”" query))))
            (unless (or keys chapters)
              (list (paragraph "No matches. Try a command, a key like Super+Space or part of a sentence.")))
            (unless (find #\+ query) chapters)
            (when keys
              (list (paragraph (format nil "~D global command~:P" (length keys)) :style :heading)
                    (paragraph "Keys come from this session. A different published default appears beside the live key. Select a command for details." :style :caption)))
            keys
            (when (find #\+ query) chapters))))

(defun reader-help (reader)
  (append
   (list (paragraph "Generix Handbook" :style :title)
         (paragraph (or (load-problem reader) "No local edition found.") :style :warning)
         (paragraph "The full Desktop and CHROMA Studio volumes live in cl-LILAC/generix-handbook. Put that checkout beside generix and choose Reload. For a desktop build, run `make stage-handbook` before packaging.")
         (paragraph "These quick guides and the live Keys list work without an edition." :style :heading))
   (loop for guide in generix.workbench::*handbook-chapters* collect (guide-link reader guide))))

(defun place-widgets (reader place)
  (let* ((value (place-value place)) (book (book reader)))
    (ecase (place-kind place)
      (:chapter (chapter-widgets reader (find-page book value) (place-depth place)))
      (:guide (let ((guide (assoc value generix.workbench::*handbook-chapters*)))
                (cons (paragraph (second guide) :style :title) (mapcar #'paragraph (cddr guide)))))
      (:reference (reference-widgets reader value))
      (:example (let ((file (find value (edition-files book) :test #'equal
                                  :key (lambda (file) (json-field file "name")))))
                  (cons (paragraph value :style :title)
                        (if file (code-widgets reader (json-field file "text"))
                            (list (paragraph "This file is missing from the edition." :style :warning))))))
      ((:search :keys) (result-widgets reader value (eq (place-kind place) :keys)))
      (:help (reader-help reader)))))

(defun show-place (reader place)
  (let* ((pane (reading-pane reader))
         (article (widget reader :reader-article))
         (chapter (and (eq (place-kind place) :chapter)
                       (find-page (book reader) (place-value place))))
         (title (if chapter (item-label chapter)
                    (case (place-kind place)
                      (:reference "Reference") (:search "Search") (:keys "Global shortcuts")
                      (:guide "Quick guides") (:example "Companion file") (t "Handbook")))))
    (when (narrow-p reader) (setf (contents-mode reader) :auto))
    (setf (current reader) place (live-keys reader) (global-chords)
          (ui-value (widget reader :reader-layers)) (place-depth place)
          (ui-label-text (widget reader :reader-heading)) title
          (ui-enabled-p (widget reader :reader-back)) (not (null (past reader)))
          (ui-enabled-p (widget reader :reader-forward)) (not (null (future reader))))
    (when (member (place-kind place) '(:keys :search))
      (setf (ui-value (widget reader :reader-query)) (place-value place)))
    (dolist (link (ui-children (widget reader :reader-list)))
      (when (typep link 'ui-button)
        (setf (ui-button-latched-p link) (and chapter (equal (ui-id link) (list :page (item-id chapter)))))))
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
        ((:keys :search :guide) old)
        (:chapter (when (find-page book value) old))
        (:example (when (find value (edition-files book) :test #'equal
                              :key (lambda (file) (json-field file "name"))) old))
        (:reference
         (when (equal "key" (item-kind value))
           (setf (live-keys reader) (global-chords))
           (let ((ref (find (item-target value) (shortcut-index reader) :key #'item-target :test #'equal)))
             (when ref (make-place :kind :reference :value ref :depth (place-depth old))))))))))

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
    (ui-invalidate reader :layout t)))

(defun make-reader ()
  (let* ((panel (make-instance 'reader-panel))
         (back (ui-btn "Back" (lambda () (history-step panel t))
                       :id :reader-back :hint "Alt+Left"))
         (forward (ui-btn "Forward" (lambda () (history-step panel nil))
                          :id :reader-forward :hint "Alt+Right"))
         (query (make-instance 'ui-text-input :id :reader-query :weight 1 :min-w 36
                               :tooltip "Search both volumes and live global shortcuts"
                               :action (lambda (field) (declare (ignore field)) (run-search panel))))
         (layers (make-instance 'ui-segmented-bar :id :reader-layers :weight 1
                                :hint "Each depth includes the preceding text"
                                :options '((0 "User") (1 "Lisp hacker") (2 "System designer"))
                                :on-change (lambda (node depth) (declare (ignore node))
                                             (set-depth panel depth))))
         (navigation (ui-toolbar :padding 0
                                 (ui-btn "Contents" (lambda () (toggle-contents panel)) :id :reader-toggle)
                                 back forward))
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
         (contents (ui-scroll (ui-col :id :reader-list :padding 2 :gap 3)
                              :id :reader-contents :shrink-p t :min-w 220 :weight 0))
         (scroll (make-instance 'reading-pane
                                :children (list (ui-col :id :reader-article :padding 18 :gap 9))))
         (body (ui-row :padding 0 :gap 6 :weight 1 contents scroll)))
    (ui-rebuild-children panel
                         (list toolbar section body
                               (ui-lbl "" :id :reader-status :shrink-p t :font :ui-small)))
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
  (:documentation "A native reader for the Desktop and CHROMA Studio volumes."))

(defmethod initialize-instance :after ((app handbook-app) &key)
  (ui-attach (ui-app-root app) (app-panel app))
  (focus-pane (app-panel app)))

(define-application handbook (:title "Handbook" :default-activity :dev)
  "Explore Generix, live keyboard shortcuts and CHROMA Studio at three reading depths."
  (make-instance 'handbook-app))

(defun show-target (reader target)
  (typecase target
    (string (visit-page reader target))
    (command-descriptor (visit reader :search (string-downcase (command-name target))))
    (setting-descriptor (visit reader :search (string-downcase (setting-name target))))
    (application-descriptor (visit reader :search (string-downcase (application-name target))))
    (t (when (current reader)
         (save-position reader)
         (show-place reader (current reader))))))

(define-command open-handbook ((target presentation-object)) ()
  "Open or reveal Handbook. Pass NIL to resume, a page ID, page#anchor or a desktop descriptor."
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
