;;;; The index, the docked list, popups and typed locations. All posts are fictional.
(in-package #:generix.folio-hn-tests)

(defparameter +dock-titles+
  #("Self-hosted map tiles finally fit on a small board" "The library loans out soldering irons now"
    "A field guide to repairing cheap headlamps" "What do you keep in your go bag, and why did you stop carrying the rest of it?"
    "Night trains are back on the coastal line"))

(defun dock-post (page i)
  (let ((id (+ (* 100 page) i)) (place (aref #("repair" "maps" "trains") (mod i 3))))
    (format nil "{\"post\":{\"id\":~D,\"name\":\"~A\",\"ap_id\":\"https://far.example.org/post/~D\"~@[,~A~],\"body\":\"The body of the post.\",\"published\":\"2026-12-20T10:00:00Z\"},
\"community\":{\"name\":\"~A\",\"actor_id\":\"https://far.example.org/c/~A\"},\"creator\":{\"name\":\"rowan\",\"actor_id\":\"https://far.example.org/u/rowan\"},\"counts\":{\"score\":~D,\"comments\":~D}}"
            id (aref +dock-titles+ (mod i 5)) id
            (when (evenp i)
              (format nil "\"url\":\"https://news.example.org/story/~D\",\"embed_description\":\"A short summary supplied by the server.\",\"thumbnail_url\":\"https://far.example.org/thumb/~D.png\"" id id))
            place place (- 400 i) (* 3 i))))

(defun dock-listing (page count)
  (f::utf8 (format nil "{\"posts\":[~{~A~^,~}]~@[,\"next_page\":\"~A\"~]}"
                   (loop for i below count collect (dock-post page i)) (when (= page 1) "more"))))

(defun dock-http ()
  (flet ((route (path body) (cons (f::cat "https://near.example.org/api/v3/" path) body)))
    (make-instance 'f:mock-smallweb-backend :responses
      (append
        (list (route "site" (lemmy-fixture "site"))
              (route "post/list?type_=All&sort=Hot&limit=25&page=1" (dock-listing 1 25))
              (route "post/list?type_=All&sort=Hot&limit=25&page=2" (dock-listing 2 7))
              (route "post/list?type_=All&sort=New&limit=25&page=1" (denied 500)))
        (loop for i below 25 for id = (+ 100 i) append
          (list (route (format nil "post?id=~D" id) (f::utf8 (format nil "{\"post_view\":~A}" (dock-post 1 i))))
                (route (format nil "comment/list?post_id=~D&type_=All&sort=Hot&limit=50&page=1" id)
                       (f::utf8
                         (format nil "{\"comments\":[~{~A~^,~}]}"
                           (loop for n from 1 to 12 collect
                             (format nil "{\"comment\":{\"id\":~D,\"post_id\":~D,\"path\":\"0.~D\",\"content\":\"Reply ~D from another server.\",\"published\":\"2026-12-20T11:00:00Z\",\"ap_id\":\"https://far.example.org/comment/~D\"},\"post\":{\"ap_id\":\"https://far.example.org/post/~D\"},\"creator\":{\"name\":\"ash\",\"actor_id\":\"https://far.example.org/u/ash\"}}"
                                     (+ (* id 100) n) id (+ (* id 100) n) n n id)))))))))))

(defun shown-nodes (node)
  "Return the visible descendants of NODE that are not inside a scroll view."
  (when (ui-visible-p node)
    (cons node (when (and (typep node 'ui-container) (not (typep node 'ui-scroll-view)))
                 (mapcan #'shown-nodes (copy-list (ui-children node)))))))

(defun overflow (app)
  "Return the first visible control that leaves the window or covers its right neighbour."
  (let* ((panel (f::widget app :panel)) (right (+ (ui-x panel) (ui-w panel))))
    (or (find-if (lambda (n) (> (+ (ui-x n) (ui-w n)) right)) (shown-nodes panel))
        (loop for row in (remove-if-not (lambda (n) (typep n '(or ui-hstack f::wrap-row))) (shown-nodes panel))
              thereis (loop for (a b) on (remove-if-not #'ui-visible-p (ui-children row)) while b
                            when (and (= (ui-y a) (ui-y b)) (> (+ (ui-x a) (ui-w a)) (ui-x b))) return a)))))

(defun dock-screen (dir)
  (let* ((f::*storage-root* dir) (hn:*hn-state-path* (merge-pathnames "legacy" dir))
         (generix.settings:*auto-save-config-p* nil)
         ;; The window in the original report was 1256 by 644 inside.
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      :width 1296 :height 760 :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s) (http (dock-http)))
    (unwind-protect
      (progn
        (generix.theme:switch-theme :litho-stone)
        (let* ((win (invoke-command 'f:open-smallweb nil)) (app (w:native-window-app win)) (root (ui-app-root app)))
          (labels ((v () (f::source app))
                   (node (id) (f::widget app id))
                   (seen (id) (ui-visible-p (node id)))
                   (focused () (ui-focused-node root))
                   (key (code &optional (mods 0))
                     (w:app-handle-key app win (s:session-engine s) 0 code mods 1) (settle s app))
                   (press (x y)
                     ;; Real clicks arrive in screen coordinates.
                     (multiple-value-bind (left top) (generix.ui::window-point win 0 0) (decf x left) (decf y top))
                     (dolist (state '(1 0)) (w:app-pointer-button app win (s:session-engine s) x y 272 state 0))
                     (settle s app))
                   (press-on (n) (press (+ (ui-x n) (floor (ui-w n) 2)) (+ (ui-y n) (floor (ui-h n) 2))))
                   (visit (text) (f::go-to app text) (settle s app))
                   (at (width) (generix.ui::ensure-layout root width 640))
                   (rows-in-view ()
                     (let* ((list (node :hn-list)) (scroll (node :source-scroll))
                            (bottom (+ (ui-y scroll) (generix.ui::viewport-height scroll))))
                       (count-if (lambda (r) (<= (+ (ui-y list) (hn::srow-top r) (hn::srow-height r)) bottom))
                                 (hn::s-list-rows list)))))
            (pump s)
            (let ((backend (make-instance 'hn::lemmy-backend :transport http)))
              (hn::resume-lemmy app)
              (setf (hn::view-backend (v)) backend)
              (visit "Lemmy / near.example.org / All"))
            (run-check "The index lists posts at full width, one per line, without a reader"
              (and (not (seen :right)) (seen :sources) (> (ui-w (node :source-scroll)) 1000)
                   (= 25 (length (hn::s-list-rows (node :hn-list)))) (>= (rows-in-view) 23)
                   (every (lambda (r) (null (rest (hn::srow-lines r)))) (hn::s-list-rows (node :hn-list)))))
            (capture s "index")
            (run-check "Column titles stand above their columns"
              (= (ui-w (f::heads-list (find-if (lambda (n) (typep n 'f::column-heads)) (ui-children (node :source-list)))))
                 (ui-w (node :hn-list))))
            (idle-check s win)
            (run-check "Sources fit their rail without sideways scrolling"
              (<= (ui-w (node :rail)) (generix.ui::viewport-width (node :sources))))
            (press (+ (ui-x (node :hn-list)) 300)
                   (+ (ui-y (node :hn-list)) (hn::srow-top (aref (hn::s-list-rows (node :hn-list)) 2)) 5))
            (run-check "Opening a post docks the list beside its replies"
              (and (seen :library) (seen :right) (= 102 (parse-integer (hn::local-number (hn:story-id (hn::view-story (v))))))
                   (<= 250 (ui-w (node :library)) 310) (= 12 (length (hn::view-comments (v))))
                   (> (ui-w (node :tree)) 740) (< (- (ui-y (node :tree)) (ui-y (node :right))) 220)))
            (capture s "dock")
            (idle-check s win)
            (run-check "A supplied thumbnail downloads only after a request"
              (and (node '(:load-preview "https://far.example.org/thumb/102.png"))
                   (notany (lambda (url) (search "thumb" url)) (f::calls http))))
            (run-check "h returns to the index, l to the reader and Back to the index before it"
              (key 104)
              (and (not (seen :right)) (eq (node :hn-list) (focused))
                   (progn (key 108) (and (seen :right) (eq (node :tree) (focused))))
                   (progn (key #xff1b) (not (seen :right)))
                   (progn (key 108) (key #xff51 8) (not (hn::view-story (v))))
                   (progn (key #xff53 8) (and (hn::view-story (v)) (seen :right)))))
            (run-check "w gives the list's space to the reader, and Tab reaches a hidden list"
              (let ((width (ui-w (node :tree))))
                (key 119)
                (and (not (seen :library)) (> (ui-w (node :tree)) (+ width 250)) (seen :toggle)
                     (progn (key #xff09) (seen :library))
                     (progn (key 108) (key 119) (and (seen :library) (= width (ui-w (node :tree))))))))
            (run-check "Actions on the selected reply act on that reply"
              (key 108) (key 106)
              (let* ((tree (node :tree)) (c (hn::selected (v))) (block (aref (hn::ctree-blocks tree) 1)))
                (multiple-value-bind (left count) (hn::actions-start tree block)
                  (press (+ (ui-x tree) left 12) (+ (ui-y tree) (hn::cblk-y-offset block) 8))
                  (and (= count (length (hn::ctree-actions tree)))
                       (eq c (hn::selected (v))) (hn::reply-saved-p app c)
                       (equal "Unsave" (second (first (hn::ctree-actions tree))))
                       (null (hn:hn-saved-stories-list (hn::store-state (hn::load-store :lemmy))))))))
            (run-check "Loading more adds rows and leaves the open discussion untouched"
              (ui-scroll-to (node :scroll) :y 40) (pump s)
              (let ((page (node :article)) (y (f::offset app)))
                (key 109)
                (and (= 32 (length (hn::view-posts (v)))) (eq page (node :article)) (= y (f::offset app))
                     (= 12 (length (hn::view-comments (v)))) (not (node :load-more)))))
            ;; Popups
            (run-check "The Show menu opens under its button and stays inside the window"
              (press-on (node :feeds))
              (let ((popup (node :choices)))
                (and (ui-visible-p popup) (>= (ui-y popup) (+ (ui-y (node :feeds)) (ui-h (node :feeds))))
                     (<= (+ (ui-x popup) (ui-w popup)) (ui-w root)) (= 5 (length (ui-children popup)))
                     (eq :all (ui-value (node :feeds))))))
            (capture s "chooser")
            (idle-check s win)
            (run-check "A press outside only closes the menu"
              (let ((post (hn::view-story (v))) (n (length (f::calls http))))
                (press (+ (ui-x (node :hn-list)) 60) (+ (ui-y (node :hn-list)) 420))
                (and (not (seen :choices)) (eq post (hn::view-story (v))) (= n (length (f::calls http))))))
            (run-check "Arrow keys, Enter and Escape work in a menu, and other keys keep their meaning"
              (let ((n (length (f::calls http))))
                (generix.ui::activate (node :menu-button))
                (and (seen :menu) (eq (node :accounts) (focused))
                     (progn (key #xff54) (eq (node :previews) (focused)))
                     (progn (key #xff1b) (and (not (seen :menu)) (seen :right)))
                     (progn (generix.ui::activate (node :feeds)) (key 104) (and (not (seen :choices)) (not (seen :right))))
                     (progn (generix.ui::activate (node :feeds)) (key #xff54) (key #xff0d)
                            (eq :saved (hn::view-feed (v))))
                     (= n (length (f::calls http))))))
            (f::move-history app t) (settle s app)
            ;; A failed list keeps explaining itself.
            (key 104)
            (f::choose (node :sort) :new) (settle s app)
            (run-check "A list that fails to load says so in place and offers another try"
              (and (hn::view-message (v)) (node :list-note) (null (hn::view-posts (v)))
                   (search "Press r" (hn::list-note app (v) 0))))
            (f::move-history app t) (settle s app)
            ;; Locations
            (run-check "Locations round trip through the address field"
              (let ((n (length (f::calls http))))
                (and (equal "Lemmy / near.example.org / All" (ui-value (node :address)))
                     (progn (visit "Mastodon / Tide.example.org / #radio")
                            (and (hn::mastodon-view-p (v)) (eq :tag (hn::view-feed (v))) (equal "radio" (hn::view-query (v)))
                                 (equal "Mastodon / tide.example.org / #radio" (f::source-address (v)))))
                     (progn (visit "@Mira") (and (eq :account (hn::view-feed (v))) (equal "mira@tide.example.org" (hn::view-query (v)))))
                     (progn (visit "!maps") (and (hn::lemmy-view-p (v)) (equal "maps@near.example.org" (hn::view-query (v)))))
                     (progn (visit "Lobsters / Newest") (eq :newest (hn::view-feed (v))))
                     (<= n (length (f::calls http))))))
            (run-check "A location that cannot be parsed stays in the field for correction"
              (visit "Lemmy / near.example.org / Everything")
              (and (eq (node :address) (focused)) (hn::view-p (v))
                   (progn (key #xff1b) (equal (f::source-address (v)) (ui-value (node :address))))))
            (run-check "A web address asks before anything is sent"
              (let ((opened nil))
                (let ((f::*open-browser* (lambda (url) (setf opened url))))
                  (visit "https://news.example.org/feed.xml")
                  (and (f::modal-p app) (node :confirm) (not (f::active app)) (not opened)
                       (progn (generix.ui::activate (node :open-web)) (pump s)
                              (and (not (f::modal-p app)) (equal opened "https://news.example.org/feed.xml")))))))
            (run-check "Words typed in the library filter it"
              (generix.ui::activate (node :inbox)) (pump s)
              (visit "zero")
              (and (null (v)) (equal "zero" (ui-value (node :filter))) (= 1 (length (f::rows app)))))
            (run-check "Sources marks one current place"
              (flet ((current ()
                       (loop for row in (f::rail-spec app)
                             when (and (consp row) (sixth row) (funcall (sixth row))) collect (second row))))
                (and (equal '("Inbox") (current))
                     (progn (f::open-row app (find "sample:chate" (f::examples app) :key #'f:document-url :test #'equal))
                            (settle s app) (equal '("chate.io") (current))))))
            (run-check "A live update rebuilds an open window and keeps it usable"
              (visit "Lemmy / near.example.org / All")
              (hn::open-post app (first (hn::view-posts (v)))) (settle s app)
              (let ((panel (node :panel)))
                (f::renew-windows) (pump s)
                (and (not (eq panel (node :panel))) (eq app (w:native-window-app win)) (null (v)) (null (f::past app))
                     (progn (hn::resume-lemmy app)
                            (setf (hn::view-backend (v)) (make-instance 'hn::lemmy-backend :transport http))
                            (visit "Lemmy / near.example.org / All") (= 25 (length (hn::view-posts (v))))))))
            (f::open-library app :all) (settle s app)
            ;; Every width, with a post open, at the index and in the library.
            (flet ((sweep () (loop for width from 340 to 1600 by 45
                                   do (at width) (at width)
                                   when (overflow app) return (list width (ui-id (overflow app)) (overflow app)))))
              (let ((library (sweep)))
                (visit "Lemmy / near.example.org / All")
                (let ((index (sweep)))
                  (hn::open-post app (first (hn::view-posts (v)))) (settle s app)
                  (let ((reading (sweep)))
                    (record-check "No control overlaps or leaves the window from 340 to 1600 pixels"
                                  (not (or library index reading)) (list library index reading)))))))))
      (s:destroy-desktop-session s))))

;;; A live update loads into a desktop that already holds the previous release.
;;; A loaded structure cannot change its slots, so an edit here breaks the update.
;;; Put a new field in a new structure instead, as PAGE-MARK does.
(defparameter +released-layouts+
  '((f::account service host label secret expires entries)
    (f::art-line text pens)
    (f::art-pen fg bg bold under reverse faint strike)
    (f::card title summary thumbnail image)
    (f::element name ns attrs base children)
    (f::gopher-art source encoding lines)
    (f::grant host id secret scope verifier expires)
    (f::location doc source offset list-y filter tab selection demo)
    (f::private-item title by text warning media)
    (f::request url kind lane validators pin identity cancelled private)
    (f::result status data meta validators lifetime no-store mime)
    (f::revision url docs validators ephemeral)
    (f::shelf sources bookmarks saved read resume offline pins pin-error revisions warning)
    (hn::community host address posts)
    (hn::discussion story comments)
    (hn::hn-comment-block comment depth fold-str fold-w author-str author-w op-p age-str age-w hidden-str
      hidden-w lines code-flags y-offset height)
    (hn::lemmy-listing stories more)
    (hn::lemmy-view backend feed query boosted posts highlighted story comments selected loaded excerpt mode
      focus list-restricted restricted positions list-token detail-token instance sort page verified more
      revealed)
    (hn::listing stories)
    (hn::lobsters-view backend feed query boosted posts highlighted story comments selected loaded excerpt
      mode focus list-restricted restricted positions list-token detail-token page)
    (hn::mastodon-discussion story comments unavailable)
    (hn::mastodon-listing stories more)
    (hn::mastodon-view backend feed query boosted posts highlighted story comments selected loaded excerpt
      mode focus list-restricted restricted positions list-token detail-token instance cursors more verified
      revealed message incomplete media-reply)
    (hn::operation backend kind subject)
    (hn::reference url story location)
    (hn::reply story chain)
    (hn::store state replies origin)
    (hn::view backend feed query boosted posts highlighted story comments selected loaded excerpt mode focus
      list-restricted restricted positions list-token detail-token)))

(defun exercise-dock ()
  (dolist (row +released-layouts+)
    (let ((slots (mapcar #'sb-mop:slot-definition-name (sb-mop:class-slots (find-class (first row))))))
      (unless (equal (mapcar #'string (rest row)) (mapcar #'string slots))
        (record-check (format nil "~A keeps its released layout" (first row)) nil slots))))
  (record-check "Structure layouts match the previous release" t)
  (run-check "Text is shortened and wrapped without losing its end silently"
    (flet ((fits (text width) (<= (generix.canvas:measure-text text :font :ui) width)))
      (let ((text "What do you keep in your go bag, and why did you stop carrying the rest of it?"))
        (and (equal "short" (f::fit-label "short" 200 :font :ui))
             (fits (f::fit-label text 120 :font :ui) 120)
             (= 2 (length (f::two-lines text 180 :ui)))
             (search "..." (second (f::two-lines text 180 :ui)))
             (every (lambda (line) (fits line 180)) (f::two-lines text 180 :ui))
             (equal text (format nil "~{~A~^ ~}" (f::wrap-line text 180 :ui)))))))
  (with-temp-dir (dir "dock-" :in "build/") (dock-screen dir)))
