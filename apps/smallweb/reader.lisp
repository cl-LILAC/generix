(in-package #:generix.smallweb)

;;; These are local documents, not subscriptions. No address in the example
;;; collection is fetched, even when the reader is online.
(defun samples ()
  (flet ((doc (kind slug title source date &rest blocks)
           (let ((url (cat "sample:" slug)))
             (make-instance kind :url url :id url :title title :source source :date date :blocks blocks))))
    (list
      (doc 'feed-entry "ridge" "A packet from Pine Ridge" "Field Signals" "20 Dec 2026"
           '(:body ("I took a pocket radio up the old fire road this morning. Just past the last switchback, a single line appeared on the screen. "
                    ("Heard you from the valley." :bold)))
           '(:body ("The whole exchange fit in a handful of bytes. I put the route in the "
                    ("relay notebook" :bold "sample:relay") " and left a plain text copy on "
                    ("chate.io" :bold "sample:chate") "."))
           '(:heading "What made the difference?")
           '(:body "At the first overlook I was still behind a shoulder of granite. Fifty steps farther up, the water tower came into view. I sent the same greeting again without changing a single setting.")
           '(:body "On the way down I marked the spot on the map. Next time I’ll take the lower trail and compare the two routes.")
           '(:section "The hand-drawn network map" "sample:map"))
      (doc 'feed-entry "lisp" "Keeping a Lisp image alive" "Lambda Letter" "07:18"
           '(:body "The editor, the inspector and this reader live in the same image. Try Inspect on this entry to see what the reader knows about it.")
           '(:body "A named predicate in *smallweb-boost-predicates* can tag matching entries as the library changes."))
      (doc 'feed-entry "bytes" "What fits in 4 KB?" "Low Bandwidth" "Yesterday"
           '(:body "A trail description, a short weather report, and all the addresses you need for the trip home.")
           '(:body "Read the relay notebook" "sample:relay"))
      (doc 'feed-entry "zero" "Drawing a better zero" "The Type Case" "Dec 18"
           '(:body "I test a new face with the shortest string I know that catches three different mistakes.")
           '(:code "0O  Il1  rn m"))
      (doc 'feed-entry "map" "The hand-drawn network map" "Field Signals" "Dec 17"
           '(:code "Valley  -----  Water tower  -----  Pine Ridge")
           '(:body "Read the field report" "sample:ridge"))
      (doc 'gopher-item "chate" "chate.io" "Gopher" ""
           (sample-broadcast)
           '(:caption "Sample menu. To visit the live site, open gopher://chate.io/1")
           '(:body "A packet from Pine Ridge.txt" "sample:ridge")
           '(:body "Network map.txt" "sample:map"))
      (doc 'gemini-page "wayfinder" "Wayfinder" "Gemini" ""
           '(:body "A small directory of field reports and trail notes.")
           '(:body "Field Signals" "sample:ridge") '(:body "Relay notebook" "sample:relay"))
      (doc 'micron-page "relay" "Relay notebook" "NomadNet" ""
           '(:heading "Pine Ridge · log 08") '(:body "08:42   Heard you from the valley.")
           '(:body "View route" "sample:map") '(:caption "Sample page · no radio connection")))))

;; A provider owns its native values. History retains data, never a live widget.
(defstruct location doc source (offset 0) (list-y 0) filter tab selection demo)
;; Later slots go here. A live update cannot change the layout of LOCATION.
(defstruct (page-mark (:include location) (:conc-name location-)) scope index)
(defgeneric related-actions (app object)
  (:documentation "Build local article and discussion choices for the visible item."))
(defmethod related-actions (app object) (declare (ignore app object)) nil)
(defvar *sources* nil)
(defvar *address-handlers* nil
  "Functions of the app and the typed text. The first to return true has handled the address.")
(defun register-source (id label open &key saved inbox places)
  "PLACES returns (key label note open active-p) rows to nest below this network."
  (setf *sources* (acons id (list label open saved inbox places) (remove id *sources* :key #'first))))
(defgeneric source-install (view app))
(defgeneric source-body (view app hinting)
  (:documentation "Return the widget to lay out in the reader viewport."))
(defgeneric source-open-p (view)
  (:documentation "True once an item is open beside the list."))
(defgeneric source-address (view)
  (:documentation "Return the location line for the address field."))
(defgeneric source-sync (view app))
(defgeneric source-key (view app key))
(defgeneric source-refresh (view app))
(defgeneric source-stopped (view app)
  (:documentation "Forget requests that were cancelled for VIEW."))
(defgeneric source-refilter (view app)
  (:documentation "Rebuild the list with the current Lisp rules and no request."))
(defgeneric source-focus (view app pane))
(defgeneric source-deliver (view app operation result))
(defclass folio-app (ui-window-app)
  ((shelf :initform (restore-shelf) :reader library-of)
   (samples :initform (samples) :reader examples)
   (demo :initform nil :accessor demo-p)
   (current :initform nil :accessor current)
   (scope :initform nil :accessor scope) ; address of one subscription, or NIL for all
   (rail-rows :initform nil :accessor rail-rows)
   (article-index :initform (make-hash-table :test 'equal) :reader article-index)
   (source-data :initform (make-hash-table) :reader source-data)
   (preview-mode :initform :inline :accessor preview-mode)
   (previews :initform nil :accessor previews)
   (expanded :initform nil :accessor expanded)
   (accounts :initform nil :accessor accounts)
   (past :initform nil :accessor past)
   (future :initform nil :accessor future)
   (rows :initform nil :accessor rows)
   (selection :initform nil :accessor selection)
   (hints :initform nil :accessor hints)
   (digits :initform "" :accessor digits)
   (modal :initform nil :accessor modal-p)
   (before-prompt :initform 0 :accessor before-prompt)
   (inbox :initform (async:make-async-channel) :reader inbox)
   (backend :initarg :backend :initform nil :reader override-backend)
   (active :initform nil :accessor active)
   (pending :initform nil :accessor pending)
   (closed :initform nil :accessor closed-p))
  (:default-initargs :title "Folio")
  (:documentation "A local library and reading pane for feeds, Gopher, Gemini and NomadNet."))

(declaim (ftype function follow-link visit refresh-list draw-page open-row cancel-load go-to
                show-clip show-help toggle-saved toggle-bookmark toggle-read move-history reload-page
                toggle-offline toggle-demo inspect-current preview-nodes preview-controls show-accounts preview-url-p
                wipe-account-inputs expire-accounts disconnect-all manage-source))

(defun widget (app id) (ui-find-node (ui-app-root app) id))
(defun focus (app id) (ui-focus (ui-app-root app) (widget app id)))
(defun status (app text &optional role)
  (let ((label (widget app :status)))
    (setf (ui-label-text label) (short (safe-label text) 240) (label-color-role label) role)))
(defmacro safely (app &body forms)
  `(handler-case (progn ,@forms)
     (error (e) (status ,app (princ-to-string e) :warn))))
(defun offline-p (app) (shelf-offline (library-of app)))
(defun example-p (d) (prefix "sample:" (document-url d)))
(defun member-doc (d docs) (find (doc-id d) docs :key #'doc-id :test #'equal))
(defclass network-entry (feed-entry)
  ((read :initarg :read :reader network-read-p)
   (open :initarg :open :reader network-open)))

(defun read-p (app doc)
  (if (typep doc 'network-entry) (network-read-p doc)
      (member (doc-id doc) (shelf-read (library-of app)) :test #'equal)))
(defun source (app) (when (current app) (location-source (current app))))
(defun shown (app) (when (current app) (location-doc (current app))))
(defun offset (app) (ui-scroll-y (widget app :scroll)))

(defun article-column (nodes)
  (make-instance 'reading-column :children
                 (list (ui-col :id :article :gap 10 :padding 24 :children nodes))))

;;; Panes. With nothing open the list is a full-width index. Opening an item
;;; docks the list beside the reader. A narrow window shows one of the two.
(defclass reader-panel (ui-vstack)
  ((app :initarg :app :reader panel-app)
   (dock :initform t :accessor dock-p)          ; keep the list beside the reader
   (index :initform nil :accessor index-p)      ; back at the index, with an item still open
   (rail :initform :auto :accessor rail)))
(defun close-drawer (panel)
  "Undo a temporary Show of the sources. A preference to hide them stays."
  (when (eq (rail panel) :show) (setf (rail panel) :auto)))
(defun narrow-p (panel) (< (ui-w panel) (* 53 *ui-font-size*)))

(defun something-open-p (app)
  (if (source app) (source-open-p (source app)) (not (null (shown app)))))
(defun reading-p (app)
  (or (modal-p app) (and (something-open-p app) (not (index-p (widget app :panel))))))

(defparameter +index-keys+ "j/k Move    Enter Open    s Sources    / Go to    ? All keys")
(defparameter +library-keys+ "j/k Move    Enter Open    s Sources    / Filter    ? All keys")
(defparameter +reading-keys+ "j/k Move    Enter Fold    h Index    Tab List    ? All keys")
(defparameter +article-keys+ "j/k Move    Enter Open    f Links    h Index    ? All keys")

(defun arrange (panel w)
  "Show the panes that suit width W. Change nothing when nothing differs, or idle layouts never settle."
  (let* ((app (panel-app panel)) (em *ui-font-size*)
         (small (< w (* 53 em)))
         (reading (reading-p app))
         (docked (and reading (not small) (dock-p panel)))
         (rail (and *sources* (case (rail panel) (:show t) (:auto (>= w (* 76 em))))))
         (drawer (and rail (< w (* 67 em))))
         (keys (cond ((source app) (if reading +reading-keys+ +index-keys+)) (reading +article-keys+) (t +library-keys+))))
    (flet ((show (id flag)
             (let ((n (ui-find-node panel id)) (flag (not (null flag))))
               (unless (eq flag (ui-visible-p n)) (setf (ui-visible-p n) flag))))
           (weigh (id weight)
             (let ((n (ui-find-node panel id)))
               (unless (eql weight (ui-weight n)) (setf (ui-weight n) weight)))))
      (show :sources rail)
      (weigh :sources (if drawer 1 0))
      (show :source-toggle (and *sources* (or drawer (not rail))))
      (show :panes (not drawer))
      (show :library (or docked (not reading)))
      (show :right reading)
      (show :close docked)
      (show :toggle (and reading (not docked)))
      (show :list-info (and (not reading) (not small)))
      (show :keys (>= w (* 64 em)))
      (let ((label (ui-find-node panel :keys)))
        (unless (eq keys (ui-label-text label)) (setf (ui-label-text label) keys))))))
(defmethod ui-layout :before ((panel reader-panel) x y w h)
  (declare (ignore x y h)) (arrange panel w))

(defun update-panes (app)
  ;; Focus needs the new visibility before the next layout.
  (let ((panel (widget app :panel)))
    (when (plusp (ui-w panel)) (arrange panel (ui-w panel)))
    (ui-invalidate panel :layout t)))

(defun focus-local-list (app) (focus app :sidebar-scroll))
(defun show-index (app)
  "Return to the list at full width. The open item keeps its place."
  (setf (index-p (widget app :panel)) t)
  (update-panes app)
  (if (source app) (source-focus (source app) app :list) (focus-local-list app)))

(defun reveal-article (app)
  (setf (index-p (widget app :panel)) nil)
  (update-panes app)
  (if (reading-p app) (focus app :scroll) (focus-local-list app)))

(defun toggle-list (app)
  "Hide or restore the docked list. A narrow window swaps list and reader instead."
  (let ((panel (widget app :panel)))
    (cond ((not (reading-p app))
           (if (source app) (source-focus (source app) app :reader) (reveal-article app)))
          ((narrow-p panel) (show-index app))
          (t (setf (dock-p panel) (not (dock-p panel)))
             (update-panes app)
             (when (source app)
               (source-focus (source app) app (if (dock-p panel) :list :reader)))))))

(defun toggle-rail (app)
  (let ((panel (widget app :panel)))
    (setf (rail panel) (if (ui-visible-p (widget app :sources)) :hide :show))
    (update-panes app)))

(defun network-inbox-p (app)
  (some (lambda (source) (and (fifth source) (funcall (fifth source) app))) *sources*))

;;; The library.
(defun feed-revisions (app)
  (remove-if-not (lambda (r) (typep (first (revision-docs r)) 'feed-source)) (shelf-revisions (library-of app))))
(defun all-entries (app &optional scope)
  (if (demo-p app) (remove-if-not (lambda (d) (typep d 'feed-entry)) (examples app))
      (loop for r in (feed-revisions app)
            when (or (null scope) (equal scope (revision-url r))) append (rest (revision-docs r)))))
(defun all-bookmarks (app)
  (if (demo-p app) (remove-if (lambda (d) (typep d 'feed-entry)) (examples app))
      (shelf-bookmarks (library-of app))))

(defvar *rule-failed* nil)
(defun test-rule (rule d) (handler-case (funcall rule d) (error () (setf *rule-failed* t) nil)))
(defun muted-p (d) (some (lambda (rule) (test-rule rule d)) *smallweb-mute-predicates*))
(defun unread-p (app d) (and (typep d 'feed-entry) (not (read-p app d))))

(defun inbox-groups (app)
  "Return (title . entries) for subscriptions and included network posts, without muted entries."
  (flet ((group (title docs) (when docs (list (cons title (remove-if #'muted-p docs))))))
    (append (group "FEED ENTRIES" (all-entries app (scope app)))
            (unless (or (demo-p app) (scope app))
              (loop for source in *sources* when (fifth source)
                    append (group (string-upcase (second source)) (funcall (fifth source) app)))))))

(defun open-library (app tab &optional scope)
  "Browse local entries at full width, keeping the last local page open behind them."
  (let ((last (find-if-not #'location-source (cons (current app) (past app))))
        (panel (widget app :panel)))
    (when (or scope (and (network-inbox-p app) (or (source app) (demo-p app))))
      (setf (demo-p app) nil)
      (when (and last (location-doc last) (example-p (location-doc last))) (setf last nil)))
    (when (or (source app) (modal-p app) (and (shown app) (example-p (shown app)) (not (demo-p app))))
      (visit app (and last (location-doc last)) :position (if last (location-offset last) 0)))
    (setf (scope app) scope
          (ui-value (widget app :tabs)) tab
          (ui-value (widget app :filter)) "")
    (close-drawer panel)
    (refresh-list app)
    (sync-controls app)
    (show-index app)))

(defun ask-address (app &optional (text "") (hint "Type gopher://, gemini://, https:// or a NomadNet address. Press Enter to open it."))
  "Put TEXT in the address field, ready for the rest."
  (let ((field (widget app :address)))
    (setf (ui-value field) text)
    (focus app :address)
    (ui-text-set-caret field (length text))
    (status app hint)))

;;; Sources. Rebuild the rail only when a label or count differs.
(defun place-kind (d)
  (typecase d (gopher-item "gopher") (gemini-page "gemini") ((or nomadnet-node micron-page) "nomad") (t "web")))

(defun rail-spec (app)
  "Return (id label note indent action active-p) rows. A string alone is a caption."
  (let* ((tabs (widget app :tabs)) (s (library-of app)) (demo (demo-p app))
         (groups (let ((scope (shiftf (scope app) nil)))
                   (unwind-protect (inbox-groups app) (setf (scope app) scope))))
         (total (reduce #'+ groups :key (lambda (g) (length (rest g)))))
         (unread (reduce #'+ groups :key (lambda (g) (count-if (lambda (d) (unread-p app d)) (rest g))))))
    (labels ((note (n) (when (plusp n) (princ-to-string n)))
             (place-p (d) (and (null (source app)) (null (scope app)) (shown app)
                               (equal (doc-id d) (doc-id (shown app)))))
             (library (id label tab note)
               (list id label note 0 (lambda () (open-library app tab))
                     ;; An open bookmark is where you are, even with the library beside it.
                     (lambda () (and (null (source app)) (null (scope app)) (eq tab (ui-value tabs))
                                     (notany #'place-p (all-bookmarks app)))))))
      (append
        (list "LIBRARY" (library :inbox "Inbox" :all (note total))
              (library :unread "Unread" :unread (note unread)) (library :saved "Saved" :saved nil)
              "NETWORKS")
        (loop for (id label open nil nil places) in *sources* append
          (let ((id id) (open open) (rows (and places (funcall places app))))
            (cons (list id label nil 0 (lambda () (funcall open app))
                        (lambda () (and (eq id (gethash :selected (source-data app)))
                                        (notany (lambda (row) (funcall (fifth row))) rows))))
                  (loop for (key label note open active) in rows
                        collect (list key label note 12 open active)))))
        (list "FEEDS AND PLACES")
        (unless demo
          (loop for source in (shelf-sources s) collect
            (let* ((url (document-url source)))
              (list (list :feed url) (document-title source)
                    (note (count-if (lambda (d) (and (unread-p app d) (not (muted-p d)))) (all-entries app url)))
                    0 (lambda () (open-library app :all url))
                    (lambda () (and (null (source app)) (equal url (scope app))))))))
        (loop for d in (all-bookmarks app) collect
          (let ((d d))
            (list (list :place (doc-id d)) (document-title d) (place-kind d) 0
                  (lambda () (open-row app d))
                  (lambda () (place-p d)))))
        (list (list :add-address "+ Add address" nil 0 (lambda () (ask-address app)) nil))))))

(defun refresh-rail (app)
  (let* ((spec (rail-spec app))
         (labels (loop for row in spec collect (if (consp row) (subseq row 0 4) row))))
    (unless (equal labels (rail-rows app))
      (setf (rail-rows app) labels)
      (ui-rebuild-children (widget app :rail)
        (loop for row in spec collect
          (if (stringp row) (make-instance 'rail-caption :text row)
              (destructuring-bind (id label note indent action active) row
                (quiet label (lambda () (safely app (funcall action)))
                       :id id :note note :indent indent :row-p :fill :tooltip label
                       :role (when (eq id :add-address) :accent)
                       :active-fn (or active (constantly nil))))))))))

(defun sources-pane ()
  (ui-scroll (ui-col :id :rail :gap 0 :padding 0)
             :id :sources :auto-hide-p t :weight 0 :min-w 150 :shrink-p t :visible-p nil))

;;; One entry. A single line in the index, title over details when docked.
(defclass entry-row (ui-node)
  ((app :initarg :app :reader row-app)
   (origin :initarg :origin :reader row-origin)
   (date :initarg :date :reader row-date)
   (tag :initarg :tag :reader row-tag)
   (unread :initarg :unread :reader row-unread)
   (fitted :initform nil :accessor row-fitted)   ; width and theme generation of the strings below
   (lines :initform nil :accessor row-lines)
   (detail :initform "" :accessor row-detail)
   (date-w :initform 0 :accessor row-date-w)))
(defun title-step () (+ 4 *ui-font-size*))
(defun compact-height (lines) (+ 14 *ui-font-size* (* lines (title-step))))

(defun fit-entry (n w)
  (unless (and (row-fitted n) (= w (car (row-fitted n))) (eql (theme-generation) (cdr (row-fitted n))))
    (let ((title (one-line (document-title (ui-object n)))) (tag (row-tag n)))
      (setf (row-fitted n) (cons w (theme-generation)))
      (if (table-p w)
          (multiple-value-bind (points replies left source) (index-columns w)
            (declare (ignore points replies left))
            (setf (row-lines n) (list (fit-label title (- source 34) :font (if (row-unread n) :ui-bold :ui)))
                  (row-date-w n) (measure-text (row-date n) :font :mono-small)
                  (row-detail n) (fit-label (row-origin n) (- w source 24 (row-date-w n)))))
          (setf (row-lines n) (two-lines title (- w 26) (if (row-unread n) :ui-bold :ui))
                (row-detail n) (fit-label tag (- w 26)))))))
(defmethod ui-measure ((n entry-row) w h)
  (declare (ignore h))
  (fit-entry n w)
  (values 60 (if (table-p w) (line-height*) (compact-height (length (row-lines n))))))
(defmethod ui-render ((n entry-row) canvas theme root)
  (let* ((d (ui-object n)) (x (ui-draw-x n root)) (y (ui-draw-y n root))
         (width (ui-w n)) (height (ui-h n)) (table (table-p width))
         (selected (eq d (selection (row-app n)))) (unread (row-unread n))
         (accent (theme-semantic-fg theme :accent)) (muted (theme-semantic-fg theme :muted))
         (face (if unread :ui-bold :ui)) (ink (if (or unread selected) (theme-well-fg theme) muted)))
    (when (or selected (eq n (ui-hovered-node root)))
      (canvas-fill-rect canvas x y width height (theme-well-dim-bg theme)))
    (when selected (canvas-fill-rect canvas x y 3 height accent))
    (when unread
      (canvas-fill-rect canvas (+ x 9) (+ y (if table (floor (- height 5) 2) 10)) 5 5 accent))
    (if table
        (multiple-value-bind (points replies left source age) (index-columns width)
          (declare (ignore points replies left))
          (let ((ty (text-top y height)))
            (canvas-draw-text canvas (first (row-lines n)) (+ x 22) ty ink :font face)
            (canvas-draw-text canvas (row-detail n) (+ x source) ty muted :font :mono-small)
            (canvas-draw-text canvas (row-date n) (- (+ x age) (row-date-w n)) ty muted :font :mono-small)))
        (let ((ty (+ y 5)))
          (dolist (line (row-lines n))
            (canvas-draw-text canvas line (+ x 20) ty ink :font face)
            (incf ty (title-step)))
          (canvas-draw-text canvas (row-detail n) (+ x 20) ty muted :font :mono-small)))
    (canvas-fill-rect canvas x (+ y height -1) width 1 (theme-rule-muted theme))))
(defmethod ui-handle-pointer ((n entry-row) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272))
    (open-row (row-app n) (ui-object n)) t))

(defclass entry-list (ui-vstack) ((app :initarg :app :reader row-app)))
(defmethod selected-span ((n entry-list))
  (let* ((d (selection (row-app n)))
         (row (and d (find-if (lambda (c) (and (typep c 'entry-row) (eq d (ui-object c)))) (ui-children n)))))
    (when row (values (ui-y row) (ui-h row)))))

(defun library-empty-p (app)
  (not (or (demo-p app) (shelf-sources (library-of app)) (shelf-bookmarks (library-of app)) (network-inbox-p app))))

(defun list-message (app mode query)
  (flet ((note (&rest nodes) (list (ui-col :padding 14 :gap 10 :children nodes))))
    (cond ((and (library-empty-p app) (eq mode :all) (equal query ""))
           (note (text-block "Your library" :heading)
                 (text-block "Type a Gopher or Gemini address, or a NomadNet destination, in the field above. Paste the address of an RSS or Atom feed to subscribe to it.")
                 (ui-row :padding 0
                   (ui-btn "Open gopher://chate.io/1" (lambda () (follow-link app "gopher://chate.io/1"))))))
          (t (note (text-block
                     (cond ((plusp (length query))
                            (format nil "Nothing in your library matches \"~A\". Start an address with gopher://, gemini:// or https:// to open it." query))
                           ((eq mode :saved) "Save a page to keep a copy.")
                           ((eq mode :unread) "All caught up.")
                           (t "No entries yet. Bookmarks and subscriptions are listed under Feeds and places."))))))))

(defun refresh-list (app)
  (let* ((s (library-of app)) (tabs (widget app :tabs)) (mode (ui-value tabs))
         (query (trim (ui-value (widget app :filter)))) (items nil) (docs nil)
         (*rule-failed* nil) (groups (inbox-groups app)) (unread 0)
         (feed (and (scope app) (find (scope app) (shelf-sources s) :key #'document-url :test #'equal))))
    (labels ((group (title entries &optional feeds)
               (let ((header nil))
                 (dolist (d entries)
                   (let* ((new (unread-p app d))
                          (boost (and feeds (car (find-if (lambda (pair) (test-rule (cdr pair) d))
                                                          *smallweb-boost-predicates*))))
                          (date (or (nonempty (doc-date d)) ""))
                          (origin (format nil "~@[~A   ~]~A" boost (document-source d)))
                          (tag (format nil "~A~:[~;  ·  ~:*~A~]" origin (nonempty date))))
                     (when (and feeds new) (incf unread))
                     (when (and (or (not feeds) (eq mode :all) (and (eq mode :unread) new))
                                (or (search query (document-title d) :test #'char-equal)
                                    (search query tag :test #'char-equal)))
                       (unless header
                         (when title (push (make-instance 'rail-caption :text title) items))
                         (setf header t))
                       (push d docs)
                       (push (make-instance 'entry-row :object d :ptype (if (typep d 'network-entry) 'feed-entry (type-of d)) :app app
                                             :unread new :origin origin :date date :tag tag
                                             :tooltip (document-title d)) items)))))))
      (loop for (title . entries) in groups do (group (when (rest groups) title) entries t))
      (cond ((eq mode :saved)
             (dolist (source *sources*)
               (let ((saved (fourth source)))
                 (when saved
                   (push (make-instance 'rail-caption :text (string-upcase (second source))) items)
                   (push (funcall saved app) items))))
             (group "SAVED COPIES" (shelf-saved s)))
            ;; Places live in the rail. A filter also searches them.
            ((and (eq mode :all) (plusp (length query))) (group "PLACES" (all-bookmarks app)))))
    (setf (rows app) (nreverse docs))
    (set-options tabs (list '(:all "All") (list :unread (format nil "Unread ~D" unread)) '(:saved "Saved")))
    (when (typep (selection app) 'network-entry)
      (setf (selection app) (find (doc-id (selection app)) (rows app) :test #'equal :key #'doc-id)))
    (unless (member (selection app) (rows app)) (setf (selection app) nil))
    (setf (ui-visible-p (widget app :manage-feed)) (not (null feed)))
    (unless (source app)
      (setf (ui-label-text (widget app :list-info))
            (format nil "~D entr~:@P~@[ from ~A~]" (length (rows app)) (and feed (short (document-title feed) 32)))))
    (ui-rebuild-children (widget app :items) (or (nreverse items) (list-message app mode query)))
    (refresh-rail app)
    (when *rule-failed* (status app "A local filter failed. Check your predicates." :warn))))

(defun text-block (text &optional (style :body))
  (make-instance 'ui-rich-text :style style :parts (vector text)
                 :size-adjust (case style (:title 9) (:body 2) (t 0))))
(defun art-page-p (d)
  (and (typep d 'gopher-item) (some #'fourth (blocks d))))

(defun art-mode (app) (gethash :gopher-display (source-data app) :ansi))
(defun art-width (app) (gethash :gopher-width (source-data app) :fit))

(defmethod related-actions (app (d gopher-item))
  (when (art-page-p d)
    (flet ((change (id value)
             (setf (gethash id (source-data app)) value)
             (draw-page app (not (null (hints app))) (offset app))))
      (remove nil
        (list (make-instance 'ui-segmented-bar :id :gopher-display :weight 1
                :options '((:ansi "ANSI") (:plain "Plain") (:escapes "Escapes"))
                :value (art-mode app)
                :on-change (lambda (n value) (declare (ignore n)) (change :gopher-display value)))
              (unless (eq :escapes (art-mode app))
                (make-instance 'ui-segmented-bar :id :gopher-width :min-w 114
                  :options '((:fit "Fit") (:fixed "80 cols"))
                  :value (art-width app)
                  :on-change (lambda (n value) (declare (ignore n)) (change :gopher-width value)))))))))

(defun article-nodes (app d show-hints)
  (let* ((links nil) (n 0) (nodes nil)
         (seen nil) (budget 12)
         (art (art-page-p d))
         (glyphs (when (and art (not (eq :escapes (art-mode app)))) (art-glyphs d))))
    (push (text-block (cat (string-upcase (document-source d))
                           (when (nonempty (doc-date d)) (cat "    |    " (doc-date d)))) :section) nodes)
    (push (text-block (document-title d) :title) nodes)
    (when art
      (push (text-block
             (format nil "80 columns   /   ~A   /   ~A"
                     (if (some (lambda (b) (and (fourth b) (eq :cp437 (gopher-art-encoding (fourth b)))))
                               (blocks d)) "CP437 fallback" "UTF-8")
                     (case (art-mode app)
                       (:escapes "Visible control codes")
                       (:plain "Plain text")
                       (t "ANSI art"))) :caption) nodes))
    (when (equal (document-url d) "sample:ridge")
      (let ((img (ignore-errors (generix.image:load-image-file (root-path "assets/folio/ridge.png")))))
        (when img
          (let ((node (preview-nodes app "sample:ridge" :local img :alt "Pine Ridge at sunset")))
            (when node (push node nodes))))))
    (dolist (block (blocks d))
      (cond
        ((fourth block)
         (push (if (eq (art-mode app) :escapes)
                   (text-block (art-escapes (fourth block)) :code)
                   (art-widget (fourth block) glyphs (art-mode app) (eq (art-width app) :fixed))) nodes)
         (when (third block)
           (let ((target (third block)))
             (when show-hints (push target links))
             (push (make-instance 'ui-rich-text :style :body
                     :parts (vector (list (if show-hints (format nil "[~D] Open ~A" (incf n) target)
                                              (cat "Open " target)) :bold target))
                     :follow (lambda (url) (follow-link app url))) nodes))))
        ((eq :figure (first block))
         (let ((url (third block)) (alt (second block)))
           (when (and (not (private-p d)) (preview-url-p url) (plusp budget))
             (decf budget)
             (push (preview-nodes app url :image t :alt alt) nodes))
           (when show-hints (push url links))
           (push (make-instance 'ui-rich-text :style :caption
                   :parts (vector (list (if show-hints (format nil "[~D] Open image" (incf n))
                                            "Open image") :bold url))
                   :follow (lambda (target) (follow-link app target))) nodes)))
        ((eq :anchor (first block))
         (push (make-instance 'ui-node :id (list :anchor (second block))) nodes))
        (t
          (let ((parts
                  (map 'vector
                       (lambda (r)
                         (if (and show-hints (listp r) (third r))
                             (progn (push (third r) links)
                                    (list (format nil "[~D] ~A" (incf n) (first r)) :bold (third r)))
                             r)) (runs block))))
            (push (make-instance 'ui-rich-text :parts parts :style (first block)
                     :size-adjust (case (first block) (:heading 4) (:body 2) (t 0))
                     :follow (lambda (url) (follow-link app url))) nodes)
            (unless (or (private-p d) (example-p d) (eq (preview-mode app) :text))
              (dolist (r (runs block))
                (let ((url (and (consp r) (third r))))
                  (when (and (plusp budget) (preview-url-p url) (not (member url seen :test #'equal)))
                    (push url seen) (decf budget)
                    (push (preview-nodes app url) nodes)))))))))
    (setf (hints app) (nreverse links) (digits app) "")
    (nreverse nodes)))

(defun show-reader-head (app)
  ;; A prompt covers the page, so it also hides the actions for that page.
  (let ((local (and (null (source app)) (not (modal-p app)))) (remote (and (source app) (not (modal-p app)))))
    (dolist (id '(:local-actions :sample-tag)) (setf (ui-visible-p (widget app id)) local))
    (dolist (id '(:source-actions :source-tabs)) (setf (ui-visible-p (widget app id)) (not (null remote))))))

(defun clear-prompt (app)
  (wipe-account-inputs app)
  (let ((secret (widget app :secret)))
    (when secret (ui-clear-secret secret)))
  (ui-rebuild-children (widget app :prompt) nil)
  (setf (ui-visible-p (widget app :prompt)) nil (modal-p app) nil)
  (show-reader-head app))

(defun page-address (app)
  (let ((d (shown app)))
    (cond ((source app) (source-address (source app)))
          ((and d (not (private-p d))) (document-url d))
          (t ""))))
(defun show-address (app)
  "Show where the reader is. Leave the field alone while someone types in it."
  (let ((field (widget app :address)) (text (page-address app)))
    (unless (or (modal-p app) (eq field (ui-focused-node (ui-app-root app))) (equal text (ui-value field)))
      (setf (ui-value field) text)
      (ui-text-set-caret field 0))))

(defun sync-controls (app)
  (let* ((s (library-of app)) (d (shown app)) (ok (and d (not (private-p d)) (not (modal-p app))))
         (entry (typep d 'feed-entry)))
    (flet ((enable (id flag) (setf (ui-enabled-p (widget app id)) (not (null flag))))
           (label (id text)
             (let ((n (widget app id))) (unless (equal text (ui-label-text n)) (setf (ui-label-text n) text)))))
      (enable :back (or (past app) (modal-p app) (source app))) (enable :forward (future app))
      (enable :read (and ok entry)) (enable :save ok) (enable :clip ok) (enable :inspect ok)
      (enable :bookmark (and ok (not entry) (not (example-p d))))
      (enable :reload (and (not (offline-p app))
                           (or (scope app) (and d (not (private-p d)) (not (example-p d))))))
      (label :read (if (and entry (read-p app d)) "Mark unread" "Mark read"))
      (label :bookmark (if (and d (member-doc d (shelf-bookmarks s))) "Unpin" "Bookmark"))
      (setf (ui-visible-p (widget app :read)) entry (ui-visible-p (widget app :bookmark)) (not entry))
      (label :save (if (and d (member-doc d (shelf-saved s))) "Unsave" "Save"))
      (label :network (if (offline-p app) "Offline" "Online"))
      (label :demo (if (demo-p app) "My library" "Samples"))
      (label :sample-tag (cond ((and d (private-p d)) "Private")
                               ((and d (example-p d)) "Sample")
                               ((and d (member-doc d (shelf-saved s))) "Saved")
                               (t "Local copy")))
      (show-address app)
      (when (source app)
        (enable :reload (not (offline-p app)))
        (source-sync (source app) app)))))

(defun draw-page (app &optional hinting (position 0))
  (clear-prompt app)
  (let* ((d (shown app)))
    (let ((choices (related-actions app (or (source app) d)))
          (bar (widget app :related)))
      (ui-rebuild-children bar choices)
      (setf (ui-visible-p bar) (not (null choices))))
    (ui-rebuild-children (widget app :scroll)
      (list
       (cond ((source app) (source-body (source app) app hinting))
             ((art-page-p d)
              (ui-col :id :article :padding 10 :gap 8 :children (article-nodes app d hinting)))
             (d (article-column (article-nodes app d hinting)))
             (t (article-column nil)))))
    (setf (jump (widget app :scroll)) position)
    (sync-controls app)
    (update-panes app)
    (cond ((reading-p app) (focus app :scroll))
          ((not (source app)) (focus-local-list app)))))

(defun main-menu (app)
  (flet ((item (label id run &optional note)
           (quiet label (lambda () (close-popup (widget app :frame)) (safely app (funcall run app)))
                  :id id :row-p t :note note)))
    (popup-column :id :menu
      (item "Accounts" :accounts #'show-accounts)
      (item "Previews / Inline" :previews #'preview-controls)
      (item "Add address..." :subscribe #'ask-address)
      (item "Samples" :demo #'toggle-demo)
      (item "Reapply filters" :reapply (lambda (app)
                                         (if (source app) (source-refilter (source app) app) (refresh-list app))))
      (item "Sources" :menu-sources #'toggle-rail "s")
      (item "List beside reader" :menu-list #'toggle-list "w")
      (item "Shortcuts" :help #'show-help "?"))))

(defun build-panel (app)
  (let* ((address (make-instance 'address-field :id :address :weight 1 :min-w 36
                    :empty "Address, !community, @user, #tag or words to search"
                    :tooltip "Go to an address, !community, @user or #tag, or type words to search"
                    :action (lambda (node) (go-to app (ui-value node)))))
         (nav (ui-toolbar :padding 0
                (ui-btn "Sources" (lambda () (toggle-rail app)) :id :source-toggle :hint "s" :visible-p nil)
                (ui-btn "<" (lambda () (move-history app t)) :id :back :hint "Alt+Left" :tooltip "Back")
                (ui-btn ">" (lambda () (move-history app nil)) :id :forward :hint "Alt+Right" :tooltip "Forward")
                (ui-btn "Reload" (lambda () (reload-page app)) :id :reload :hint "r")
                address
                (ui-btn "Menu" (lambda () (open-popup (widget app :menu) (widget app :menu-button))) :id :menu-button
                        :tooltip "Accounts, previews, samples and help")))
         (items (make-instance 'entry-list :id :items :gap 0 :padding 3 :app app))
         (local-list (ui-col :id :local-list :weight 1 :gap 0 :padding 0
                 (make-instance 'list-scroll :id :sidebar-scroll :list items :children (list items))))
         (local-head (ui-row :id :local-head :weight 1 :padding 0
                 (make-instance 'choice-button :id :tabs :value :all :prefix "Show: "
                   :options '((:all "All") (:unread "Unread") (:saved "Saved"))
                   :on-choose (lambda (n v) (setf (ui-value n) v) (refresh-list app)))
                 (quiet "Manage" (lambda ()
                                   (let ((feed (find (scope app) (shelf-sources (library-of app))
                                                     :key #'document-url :test #'equal)))
                                     (when feed (manage-source app feed)))) :id :manage-feed :visible-p nil)
                 (make-instance 'hint-field :id :filter :weight 1 :min-w 36 :empty "Filter" :tooltip "Filter the library"
                   :on-change (lambda (n v) (declare (ignore n v)) (refresh-list app))
                   :action (lambda (n) (declare (ignore n)) (when (rows app) (open-row app (first (rows app))))))))
         (left (ui-col :id :library :padding 0 :gap 4 :min-w 180
                 (ui-row :padding 0
                   local-head
                   (ui-row :id :source-head :weight 1 :padding 0 :visible-p nil)
                   (ui-lbl "" :id :list-info :color-role :muted)
                   (quiet "Index" (lambda () (show-index app)) :id :close :note "h" :hint "Back to the index"))
                 local-list
                 (ui-col :id :source-list :weight 1 :gap 0 :padding 0 :visible-p nil)))
         (right (ui-col :id :right :weight 1 :gap 4 :padding 0 :min-w 300
                  (make-instance 'wrap-row :children
                    (list
                      (ui-row :padding 0
                        (quiet "List" (lambda () (toggle-list app)) :id :toggle :note "w" :hint "Show the list")
                        (ui-row :id :source-tabs :padding 0 :visible-p nil)
                        (ui-lbl "" :id :sample-tag :color-role :muted))
                      (ui-row :padding 0
                        (ui-row :id :source-actions :padding 0 :gap 0 :visible-p nil)
                        (ui-row :id :local-actions :padding 0 :gap 0
                          (quiet "Mark unread" (lambda () (toggle-read app)) :id :read :note "u")
                          (quiet "Bookmark" (lambda () (toggle-bookmark app)) :id :bookmark)
                          (quiet "Save" (lambda () (toggle-saved app)) :id :save :note "b")
                          (quiet "Clip" (lambda () (show-clip app)) :id :clip :note "c")
                          (quiet "Inspect" (lambda () (inspect-current app)) :id :inspect :note "i")))))
                  (ui-col :id :prompt :padding 0 :visible-p nil)
                  (flow nil :id :related :visible-p nil)
                  (make-instance 'reading-scroll :id :scroll :well-p t :weight 1 :auto-hide-p t
                      :shrink-p t :focusable-p t)))
         (panel (make-instance 'reader-panel :id :panel :app app :padding 6 :gap 5
                  :children (list nav (ui-row :weight 1 :gap 6 :padding 0 (sources-pane)
                                              (make-instance 'dock-pane :id :panes :weight 1
                                                :position (* 23 *ui-font-size*) :children (list left right)))
                                  (ui-row :padding 0
                                    (ui-lbl "" :id :keys :color-role :muted)
                                    (ui-lbl "" :id :status :weight 1 :align :right :shrink-p t)
                                    (quiet "Cancel" (lambda () (cancel-load app)) :id :cancel :note "Esc" :visible-p nil)
                                    (quiet "Online" (lambda () (toggle-offline app)) :id :network
                                           :hint "Toggle offline mode"))))))
    (make-instance 'popup-frame :id :frame
      :children (list panel (main-menu app) (popup-column :id :choices)))))
