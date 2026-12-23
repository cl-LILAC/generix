;;;; Folio fixtures use private state and an isolated headless desktop.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.smallweb-tests
  (:use #:cl #:generix.ui #:generix.protocol #:generix.test-helpers)
  (:local-nicknames (#:f #:generix.smallweb) (#:s #:generix.session)
                    (#:w #:generix.windows) (#:wb #:generix.workbench)))
(in-package #:generix.smallweb-tests)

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
(defun xml (s &optional (url "https://reader.test/feed"))
  (f:sw-decode (make-instance 'f::feed) (f::make-request :url url) (f::make-result :data s)))

(defparameter *rss*
  "<rss version='2.0' xmlns:content='http://purl.org/rss/1.0/modules/content/'>
  <channel><title>News &amp; notes</title><item><title>News</title>
  <link>/post</link><guid isPermaLink='false'>opaque</guid><description>Excerpt</description>
  <content:encoded><![CDATA[<p>Hello <a href='gopher://host.test/1dir'>there</a>
  <script>never()</script><img src='bad'></p>]]></content:encoded></item></channel></rss>")

(defun parser-checks ()
  (run-check "RSS content takes precedence, preserves links and suppresses active content"
    (let* ((batch (xml *rss*)) (d (second batch)))
      (and (equal "News & notes" (f:document-title (first batch)))
           (equal "https://reader.test/post" (f:document-url d))
           (search "Hello there" (f::plain-text d))
           (not (search "never" (f::plain-text d)))
           (equal "gopher://host.test/1dir" (third (second (f::runs (first (f::blocks d))))))
           (not (equal (f::doc-id d) (f::doc-id (second (xml *rss* "https://other.test/feed"))))))))
  (run-check "Prefixed Atom, inherited bases, opaque IDs, inline HTML and external src fallback"
    (let* ((batch (xml "<?xml version='1.0' encoding='UTF-8'?>
      <a:feed xmlns:a='http://www.w3.org/2005/Atom' xml:base='/blog/'>
      <a:title>Feed</a:title><a:entry xml:base='dir/'><a:id>ID</a:id>
      <a:title>&#x2603;</a:title><a:link href='../article'/><a:content type='html'>&lt;b&gt;OK&lt;/b&gt;</a:content></a:entry>
      <a:entry><a:id>id</a:id><a:content src='external'/><a:summary>fallback</a:summary></a:entry></a:feed>"))
           (a (second batch)))
      (and (= 3 (length batch)) (equal "☃" (f:document-title a))
           (equal "https://reader.test/blog/article" (f:document-url a))
           (search "OK" (f::plain-text a)) (search "fallback" (f::plain-text (third batch))))))
  (run-check "XHTML keeps anchor destinations without loading embedded content"
    (let* ((batch (xml "<feed xmlns='http://www.w3.org/2005/Atom'><entry><id>1</id>
      <content type='xhtml'><div xmlns='http://www.w3.org/1999/xhtml'><p><a href='/go'>Go</a>
      <script>danger</script></p></div></content></entry></feed>"))
           (d (second batch)))
      (and (not (search "danger" (f::plain-text d)))
           (equal "https://reader.test/go" (third (first (f::runs (first (f::blocks d)))))))))
  (run-check "Reject DTDs, unknown entities, bad nesting, excessive depth and non-UTF-8"
    (every (lambda (x) (fails (lambda () (xml x))))
           (list "<!DOCTYPE rss SYSTEM 'file:///tmp/example'><rss><channel/></rss>"
                 "<rss><channel>&other;</channel></rss>" "<rss><channel></rss>"
                 (format nil "<rss><channel>~{~A~}</channel></rss>" (make-list 65 :initial-element "<x>"))
                 "<?xml version='1.0' encoding='Latin1'?><rss><channel/></rss>")))
  (run-check "Reject non-public addresses, userinfo, control characters and active schemes"
    (and (notany #'f::public-ip-p '(#(127 0 0 1) #(100 64 0 1) #(169 254 1 1) #(192 168 0 2)))
         (every (lambda (s) (fails (lambda () (f::endpoint s))))
                '("https://user@host/" "http://h:8080x/" "file:///home" "javascript:test"))
         (every (lambda (s) (fails (lambda () (f::gopher-request s))))
                '("/0a%0A" "/0a%00" "/1a%09b" "/7a%09b%09c" "/9bin" "/1abc%"))))
  (run-check "Gopher selector bytes and type 7 search separator survive exactly once"
    (and (equalp #(47 49 255 13 10) (nth-value 1 (f::gopher-request "/1/1%ff")))
         (equalp (f::utf8 (f::crlf (format nil "dir~Ckey" #\Tab)))
                 (nth-value 1 (f::gopher-request "/7dir%09key")))
         (nth-value 2 (f::gopher-request "/7dir"))))
  (run-check "Menu selector bytes, inert malformed lines, type h and early EOF"
    (let* ((b (make-instance 'f::gopher)) (req (f::make-request :url "gopher://host.test/1"))
           (bytes (concatenate '(vector (unsigned-byte 8))
                   (f::utf8 "1Notes") #(9 255 9) (f::utf8 "host.test") #(9 55 48 13 10)
                   (f::utf8 (format nil "broken~%hWeb~CURL:https://test.example/~Ctest~C70~%.~%" #\Tab #\Tab #\Tab))))
           (blocks (f::blocks (f:sw-decode b req (f::make-result :data bytes)))))
      (and (equal "gopher://host.test:70/1%FF" (third (first blocks)))
           (null (third (second blocks))) (equal "https://test.example/" (third (third blocks)))
           (fails (lambda () (f:sw-decode b req (f::make-result :data "broken")))))))
  (run-check "Gemini status classes, strict CRLF and fenced literal links"
    (let* ((b (make-instance 'f::gemini)) (req (f::make-request :url "gemini://host.test/blog/index"))
           (data (f::cat (f::crlf "20 text/gemini") (format nil "```~%=> hidden~%```~%=> ../a visible")))
           (d (f:sw-decode b req (f::gemini-result (f::utf8 data)))))
      (and (eq :secret (f::result-status (f::gemini-result (f::utf8 (f::crlf "11 Secret")))))
           (eq :redirect (f::result-status (f::gemini-result (f::utf8 (f::crlf "30 new")))))
           (fails (lambda () (f::gemini-result (f::utf8 (format nil "20 ~%")))))
           (equal '((:code "=> hidden") (:body "visible" "gemini://host.test/a")) (f::blocks d)))))
  (run-check "Micron links stay on the correct node, forms disabled, lifetime honored"
    (let* ((node "abcdabcdabcdabcdabcdabcdabcdabcd")
           (d (f:sw-decode (make-instance 'f::nomadnet) (f::make-request :url node)
                           (f::make-result :data (format nil "#!c=0~%>Hello~%`:route~%`[go`:/page/a.mu]~%`[post`:/page/a.mu`*]")))))
      (and (= 0 (f::lifetime d))
           (equal '((:anchor "hello") (:heading "Hello") (:anchor "route")) (subseq (f::blocks d) 0 3))
           (equal (f::cat node ":/page/a.mu") (third (first (f::runs (fourth (f::blocks d))))))
           (search "[disabled]" (f::plain-text d))))))

(defun local-fetch (kind path reply expected)
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
         (ip #(127 0 0 1)) (f::*resolve-address* (lambda (name) (declare (ignore name)) ip))
         (thread nil) (received nil))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket ip 0)
           (sb-bsd-sockets:socket-listen socket 1)
           (setf thread
                 (sb-thread:make-thread
                  (lambda ()
                    (sb-ext:with-timeout 6
                      (let ((client (sb-bsd-sockets:socket-accept socket)))
                        (unwind-protect
                             (let ((out (sb-bsd-sockets:socket-make-stream client :input t :output t
                                                :element-type '(unsigned-byte 8) :buffering :none)))
                               (loop with buffer = (make-array 32 :element-type '(unsigned-byte 8)
                                                                :adjustable t :fill-pointer 0)
                                     for byte = (read-byte out) do (vector-push-extend byte buffer)
                                     when (and (= byte 10) (or (eq kind 'f::gopher)
                                                               (search #(13 10 13 10) buffer)))
                                       do (setf received (f::decode buffer)) (return))
                               (let ((data (f::utf8 reply)))
                                 (write-sequence data out :end (1- (length data)))
                                 (sleep 0.01)
                                 (write-byte (aref data (1- (length data))) out)))
                          (sb-bsd-sockets:socket-close client)))))))
           (let* ((url (format nil "~A://reader.test:~D~A" (if (eq kind 'f::gopher) "gopher" "http")
                               (nth-value 1 (sb-bsd-sockets:socket-name socket)) path))
                  (req (f::make-request :url url :validators (list url "news" "")))
                  (result (f::transaction (make-instance kind) req)))
             (sb-thread:join-thread thread)
             (and (search expected received) result)))
      (sb-bsd-sockets:socket-close socket))))

(defun transport-checks ()
  (run-check "Live loopback Gopher socket handles dot stuffing and a split terminator"
    (let ((r (local-fetch 'f::gopher "/0/notes" (f::cat (f::crlf "..hello") (f::crlf ".")) (f::crlf "/notes"))))
      (equal ".hello" (f::trim (f::plain-text (f::result-data r))))))
  (run-check "Real curl replays validators to the checked loopback fixture"
    (let* ((reply (f::cat (f::crlf "HTTP/1.1 200 OK") (f::crlf "ETag: new")
                          (f::crlf "Connection: close") (f::crlf "") *rss*))
           (r (local-fetch 'f::feed "/rss" reply "If-None-Match: news")))
      (and (equal "new" (second (f::result-validators r))) (typep (second (f::result-data r)) 'f:feed-entry)))))

(defun library-checks (dir)
  (let* ((f::*storage-root* dir) (f::*notes-root* dir) (s (f::make-shelf))
         (batch (xml *rss*)) (entry (second batch)) (url (f:document-url (first batch)))
         (validators (list url "etag" "")) (gem "gemini://example.test/") (key (make-string 64 :initial-element #\a)))
    (f::remember s url (f::make-result :data batch :validators validators))
    (setf (f::shelf-read s) (list (f::doc-id entry)) (f::shelf-saved s) (list entry))
    (f::persist s)
    (f::approve-pin s gem key)
    (run-check "HTTP 304 and malformed refresh preserve cached content, flags and snapshots across restart"
      (f::remember s url (f::make-result :status :unchanged :validators validators))
      (and (fails (lambda () (f::remember s url (f::make-result :data (xml "<rss/>")))))
           (let* ((loaded (f::restore-shelf)) (r (f::cached loaded url)))
             (and (equal validators (f::revision-validators r)) (equal key (f::lookup-pin loaded gem))
                  (equal (f::shelf-read loaded) (list (f::doc-id entry)))
                  (equal (f::plain-text entry) (f::plain-text (second (f::revision-docs r))))
                  (equal (f::plain-text entry) (f::plain-text (first (f::shelf-saved loaded))))))))
    (run-check "No-store removes older cache data without deleting saved text"
      (f::remember s url (f::make-result :data batch :lifetime 0))
      (let ((loaded (f::restore-shelf))) (and (null (f::cached loaded url)) (f::shelf-saved loaded))))
    (run-check "Unreadable pin store fails closed"
      (f::atomic-write (f::storage "gemini-pins") "invalid")
      (fails (lambda () (f::lookup-pin (f::restore-shelf) gem))))
    (run-check "SilverBullet clipping is inert, fixed-frontmatter and exclusive"
      (let* ((evil (format nil "~C{danger}~%[[wiki]]~%```query~%<script>" #\$))
             (doc (make-instance 'f:feed-entry :url "https://example.test/?secret" :source evil :title evil
                                               :blocks (list (list :body evil))))
             (text (f::clip-text doc)) (path (f::write-clip text)))
        (and (notany (lambda (s) (search s text)) (list (f::cat "$" "{") "[[" "```" "<script>" "secret"))
             (fails (lambda () (f::atomic-write path "replacement" :exclusive t)))
             (equal text (uiop:read-file-string path)))))))

(defun interactions (s win app)
  (flet ((key (code &optional (mods 0))
           (w:app-handle-key app win (s:session-engine s) 0 code mods 1))
         (node (id) (f::widget app id))
         (url () (f:document-url (f::shown app))))
    (run-check "j highlights without marking read, Return opens and Back restores position"
      (ui-scroll-to (node :scroll) :y 50)
      (let ((y (f::offset app)))
        (key 106)
        (and (not (f::read-p app (f::selection app)))
             (progn (key #xff0d) (pump s) (equal (url) "sample:lisp"))
             (f::read-p app (f::shown app))
             (progn (key #xff51 8) (pump s) (and (equal (url) "sample:ridge") (= y (f::offset app)))))))
    (run-check "Numbered links, Save and a return to the feed"
      (key 102) (pump s) (key 49) (key #xff0d) (pump s)
      (key 98)
      (and (equal (url) "sample:relay") (f::shelf-saved (f::restore-shelf))
           (progn (key #xff51 8) (pump s) (equal (url) "sample:ridge"))))
    (run-check "Clip preview holds the correct revision and cancel writes nothing"
      (key 99) (pump s) (capture s "clip")
      (and (f::modal-p app) (node :confirm) (not (ui-enabled-p (node :save)))
           (progn (key #xff1b) (not (f::modal-p app)))
           (not (probe-file (merge-pathnames "Clippings/" f::*notes-root*)))))
    (run-check "Keyboard filter owns text and applies named local rules"
      (key 47) (pump s)
      (let ((f:*smallweb-mute-predicates* (list (lambda (d) (equal (f:document-url d) "sample:zero"))))
            (f:*smallweb-boost-predicates* (list (cons "Tagged" (lambda (d) (equal (f:document-url d) "sample:lisp"))))))
        (setf (ui-value (node :filter)) "Tagged")
        (prog1 (and (eq (ui-focused-node (ui-app-root app)) (node :filter)) (= 1 (length (f::rows app)))
                    (equal (f:document-url (first (f::rows app))) "sample:lisp"))
          (setf (ui-value (node :filter)) "") (key #xff1b))))
    (f::refresh-list app)
    (run-check "Offline prevents browser and network requests"
      (let* ((called nil) (f::*open-browser* (lambda (url) (setf called url))))
        (f::toggle-offline app) (f::follow-link app "https://reader.test/")
        (f::follow-link app "gopher://reader.test/1")
        (and (not called) (not (f::active app))
             (progn (f::toggle-offline app) (f::follow-link app "https://reader.test/") called))))
    (run-check "Masked prompts clear on dismissal"
      (f::input-prompt app "gemini://reader.test/" (f::make-result :status :secret :meta "Password"))
      (let ((field (node :secret)))
        (ui-text-insert field "private")
        (and (not (search "private" (ui-value field)))
             (progn (key #xff1b) (zerop (ui-secret-length field))))))
    (run-check "Gemini approval is an explicit decision and Cancel preserves pins"
      (let ((url "gemini://example.test/"))
        (f::trust-prompt app url (f::make-result :status :trust :meta (make-string 64 :initial-element #\a)
                                                 :data "Test certificate"))
        (pump s) (capture s "trust")
        (and (node :confirm) (progn (key #xff1b) (null (f::lookup-pin (f::library-of app) url))))))
    (run-check "A late success and a late error cannot commit after cancellation"
      (let* ((b (make-instance 'f:mock-smallweb-backend))
             (req (f::make-request :url "gopher://example.test/1"))
             (pair (cons b req)) (before (f::shown app)))
        (setf (f::active app) pair)
        (f::cancel-load app)
        (generix.async:channel-post (f::inbox app) (cons pair (f::make-result :data (second (f::examples app)))))
        (generix.async:channel-post (f::inbox app) (cons pair (f::make-result :status :error :meta "late")))
        (f::drain app)
        (and (eq before (f::shown app)) (equal (ui-label-text (node :status)) "Cancelled."))))
    (run-check "Real worker and session mailbox deliver the requested page"
      (let* ((page (make-instance 'f:gopher-item :id "gopher://reader.test/1" :url "gopher://reader.test/1"
                                   :source "Gopher" :title "Menu" :blocks '((:body "Fixture"))))
             (b (make-instance 'f:mock-smallweb-backend :responses (list (cons (f:document-url page) page)))))
        (f::launch-job app (cons b (f::make-request :url (f:document-url page))))
        (loop repeat 30 while (f::active app) do (pump s 1 4))
        (and (eq page (f::shown app))
             (progn (f::toggle-bookmark app) (f::shelf-bookmarks (f::restore-shelf)))
             (progn (f::move-history app t) (pump s) (equal "sample:ridge" (url))))))))

(defun subscription-checks (app)
  (let* ((data (xml *rss*)) (source (first data)) (url (f:document-url source))
         (shelf (f::library-of app)))
    (run-check "A new subscription installs a batch, keeping the first item unread"
      (f::handle-result app (f::make-request :url url) (f::make-result :data data))
      (and (member source (f::shelf-sources shelf)) (not (f::demo-p app))
           (not (f::read-p app (second data)))))
    (run-check "Removing a subscription leaves saved snapshots and read IDs intact"
      (f::open-row app (second data))
      (f::toggle-saved app)
      (f::open-row app source)
      (generix.ui::activate (f::widget app :confirm))
      (let ((restored (f::restore-shelf)))
        (and (null (f::shelf-sources restored)) (null (f::cached restored url))
             (member (f::doc-id (second data)) (f::shelf-read restored) :test #'equal)
             (f::member-doc (second data) (f::shelf-saved restored)))))))

(load (merge-pathnames "folio-gopher-art.lisp" *load-truename*))

(load (merge-pathnames "folio-reading.lisp" *load-truename*))

(defun screen-check (dir &optional (width 1280) (theme :litho-stone) (name "native"))
  (let* ((f::*storage-root* dir) (f::*notes-root* dir)
         (generix.settings:*auto-save-config-p* nil)
         (s (s:make-workspace-session :library "build/libhal_wlroots.so" :headless-p t :nested-p nil
                                      :width width :height 830 :launch-listener-p nil :launch-inspector-p nil))
         (s:*active-session* s))
    (unwind-protect
         (progn
           (generix.theme:switch-theme theme)
           (let* ((win (invoke-command 'f:open-smallweb nil))
                  (app (w:native-window-app win)))
             (pump s)
             (capture s name)
             (run-check "Samples available offline" (and (f::demo-p app) (= 5 (length (f::rows app)))))
             (when (= width 1280) (idle-check s win) (interactions s win app) (subscription-checks app))
             (art-screen s win app (< width 500))
             (reading-screen s win app (< width 500))))
      (s:destroy-desktop-session s))))

(with-checks ("Folio")
  (parser-checks)
  (reading-checks)
  (with-temp-dir (dir "gopher-art-" :in "build/") (art-checks dir))
  (transport-checks)
  (with-temp-dir (store "shelf-" :in "build/") (library-checks store))
  (with-temp-dir (dir "folio-" :in "build/")
    (run-check "All public exports have documentation"
      (null (wb:audit-exported-docstrings '(:generix.smallweb))))
    (screen-check dir))
  (with-temp-dir (dir "narrow-" :in "build/")
    (screen-check dir 410 :litho-charcoal "narrow")))
