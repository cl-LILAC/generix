;;;; All addresses, identities and credentials here are synthetic.
(in-package #:generix.smallweb-tests)

(defun picture-post ()
  (second (xml "<rss><channel><title>Field Signals</title>
<item><title>The ridge at dusk</title><link>https://radio.example/field-notes</link>
<description><![CDATA[<p>A final signal rose over the ridge just as the sun went down.</p>
<img src='/ridge.png' alt='The last light on Pine Ridge'>
<p>Read the station log for the full transmission.</p>]]></description></item></channel></rss>")))

(defun preview-fixture ()
  (make-instance 'f:mock-smallweb-backend :responses
    (list (cons "https://reader.test/ridge.png"
                (f::make-result :data (generix.image::read-file-octets (f::root-path "assets/folio/ridge.png"))
                                :mime "image/png"))
          (cons "https://radio.example/field-notes"
                (f::make-result :mime "text/html; charset=UTF-8"
                  :data (f::utf8 "<head><script><title>ignore</title></script>
<title>Station log</title><meta content='June &amp; July' name='description'>
<meta property='og:image' content='/cover.jpg'></head>"))))))

(defun account-fixture (url body token json)
  (f::utf8
    (cond ((equal url "https://social.example/api/v1/apps")
           (assert (and (search "profile" body) (not token)))
           "{\"client_id\":\"public-id\",\"client_secret\":\"secret-client\"}")
          ((equal url "https://social.example/oauth/token")
           (assert (and (search "code_verifier=" body) (search "code=test-code" body)))
           "{\"access_token\":\"sample-token\",\"expires_in\":1800}")
          ((equal url "https://social.example/api/v1/accounts/verify_credentials")
           (assert (equal token "sample-token"))
           "{\"acct\":\"rei\"}")
          ((equal url "https://social.example/api/v1/timelines/home?limit=20")
           (assert (equal token "sample-token"))
           "[{\"account\":{\"acct\":\"rei@field.example\"},\"content\":\"<p>The listening party is back. Meet us at the old ferry station this Friday.</p>\"},
             {\"account\":{\"acct\":\"mira@radio.example\"},\"content\":\"Hidden forecast\",\"spoiler_text\":\"Storm photographs\"}]")
          ((equal url "https://mesh.example/api/v3/user/login")
           (assert (and json (null token) (search "totp_2fa_token" body)))
           "{\"jwt\":\"session-token\"}")
          ((equal url "https://mesh.example/api/v3/post/list?type_=Subscribed&sort=New&limit=20")
           (assert (equal token "session-token"))
           "{\"posts\":[{\"community\":{\"name\":\"radio\"},\"post\":{\"name\":\"Field notes\",\"body\":\"A new tower\"}}]}")
          ((equal url "https://lobste.rs/rss?secret=private-key")
           (assert (not token)) *rss*)
          (t (error "Unexpected account destination.")))))

(defun reading-checks ()
  (let* ((doc (picture-post)) (image (find :figure (f::blocks doc) :key #'first)))
    (run-check "Feed images preserve original alt and resolved target through saving"
      (and (equal image '(:figure "The last light on Pine Ridge" "https://reader.test/ridge.png"))
           (equal image (f::unpack-block (cl-side2:json-parse (cl-side2:json-stringify (f::pack-block image)))))))
    (run-check "Image enclosures are optional and script URLs stay inert"
      (let* ((s "<rss><channel><item><title>A</title><enclosure type='image/jpeg' url='/a.jpg'/>
<description><![CDATA[<img src='javascript:bad'>]]></description></item></channel></rss>")
             (rows (f::blocks (second (xml s)))))
        (equal (remove-if-not (lambda (b) (eq (first b) :figure)) rows)
               '((:figure "Image" "https://reader.test/a.jpg"))))))
  (let ((f::*preview-fetch* (preview-fixture)) (req (f::make-request)))
    (when (generix.protocol:find-executable-in-path "ffmpeg")
      (run-check "Single-frame GIF follows the bounded decoder path"
        (let* ((data '(71 73 70 56 57 97 1 0 1 0 128 0 0 0 0 0 255 255 255 44 0 0 0 0 1 0 1 0 0 2 1 76 0 59))
               (image (f::preview-image (coerce data '(simple-array (unsigned-byte 8) (*))))))
          (= 1 (generix.image:image-width image) (generix.image:image-height image)))))
    (run-check "Images that exceed decoded pixel limits are refused"
      (let ((bytes (generix.image::read-file-octets (f::root-path "assets/folio/ridge.png"))))
        (setf (aref bytes 16) 127)
        (fails (lambda () (f::preview-image bytes)))))
    (run-check "URL preview extracts metadata without loading scripts or a thumbnail"
      (let ((card (f::fetch-preview req "https://radio.example/field-notes" nil)))
        (and (equal "Station log" (f::card-title card)) (equal "June & July" (f::card-summary card))
             (equal "https://radio.example/cover.jpg" (f::card-thumbnail card))
             (= 1 (length (f::calls f::*preview-fetch*))))))
    (run-check "Cross-host preview redirect and invalid images fail closed"
      (let ((f::*preview-fetch*
              (make-instance 'f:mock-smallweb-backend :responses
                (list (cons "https://public.example/a" (f::make-result :status :redirect :meta "https://other.example/"))))))
        (and (fails (lambda () (f::fetch-preview req "https://public.example/a" nil)))
             (= 1 (length (f::calls f::*preview-fetch*)))
             (fails (lambda () (f::preview-image (f::utf8 "not a PNG file"))))))))
  (let* ((f::*account-http* #'account-fixture) (req (f::make-request :private t))
         (grant (f::begin-mastodon req "social.example"))
         (feed (f::private-feed :lobsters "https://lobste.rs/rss?secret=private-key")))
    (run-check "Browser approval uses S256 and exposes no client secret"
      (let ((url (f::authorization-url grant)))
        (and (search "code_challenge_method=S256" url) (not (search "secret-client" url))
             (not (search (f::grant-verifier grant) url)))))
    (run-check "Lemmy v3 two-factor login reads Subscribed and wipes the password"
      (let* ((pw (copy-seq "test-password"))
             (a (f::login-lemmy req "mesh.example" "reader" pw (copy-seq "123456"))))
        (and (every (lambda (ch) (char= ch #\Nul)) pw)
             (equal "Field notes" (f::private-item-title (first (f::read-personal req a)))))))
    (run-check "Private feeds isolate credentials and reject the wrong server"
      (and (not (search "private-key" (prin1-to-string feed)))
           (search "Hello there" (f::private-item-text (first (f::read-personal req feed))))
           (fails (lambda () (f::private-feed :lobsters "https://other.example/rss")))
           (fails (lambda () (f::private-feed :rss "http://reader.test/feed")))))
    (run-check "Private requests pass secrets only on stdin and do not follow redirects"
      (let* ((f::*account-http* nil) (f::*resolve-address* (constantly #(203 0 113 5)))
             (args nil) (text nil) (sent nil)
             (f::*account-command*
               (lambda (argv seconds limit input)
                 (declare (ignore seconds limit))
                 (setf args argv text (copy-seq input) sent input)
                 (f::utf8 (f::cat (f::crlf "HTTP/1.1 302 Found")
                                  (f::crlf (f::crlf "Location: https://other.example/")))))))
        (and (fails (lambda () (f::api-request req "https://mesh.example/feed?private-key"
                                :bearer "session-token" :body "{\"pw\":\"sample-secret\"}" :json t)))
             (equal (second args) "-q")
             (not (intersection args '("--location" "-L") :test #'equal))
             (every (lambda (key) (and (search key text)
                                       (notany (lambda (arg) (search key arg)) args)))
                    '("private-key" "session-token" "sample-secret"))
             (search "Content-Type: application/json" text)
             (search "data-raw = \"{\\\"pw\\\":\\\"sample-secret\\\"}\"" text)
             (every (lambda (ch) (char= ch #\Nul)) sent))))
    (run-check "Expired token is refused before it can fetch personal data"
      (let ((f::*account-http*
              (lambda (url &rest args)
                (declare (ignore url args))
                (f::utf8 "{\"access_token\":\"expired\",\"expires_in\":0,\"acct\":\"invalid\"}"))))
        (fails (lambda () (f::login-mastodon req grant (copy-seq "test-code"))))))
    (run-check "Expired authorization cannot be exchanged"
      (setf (f::grant-expires grant) 0)
      (fails (lambda () (f::login-mastodon req grant "unused"))))))

(defun reading-screen (s win app narrow)
  (let ((f::*account-http* #'account-fixture) (f::*preview-fetch* (preview-fixture))
        (opened nil))
    (labels ((node (id) (f::widget app id))
             (click (id)
               (let ((n (node id))) (assert (and n (ui-enabled-p n))) (funcall (generix.ui::button-on-click n)))
               (pump s))
             (shot (name) (capture s (if narrow (f::cat name "-narrow") name)))
             (settle ()
               (loop repeat 300 while (f::active app) do (pump s 1))
               (assert (not (f::active app))) (pump s)))
      (f::visit app (picture-post)) (pump s)
      (run-check "Image remains local until destination and download are confirmed"
        (click '(:load-preview "https://reader.test/ridge.png"))
        (and (f::modal-p app) (null (f::calls f::*preview-fetch*))))
      (shot "consent")
      (click :confirm) (settle)
      (click '(:load-preview "https://radio.example/field-notes")) (click :confirm) (settle)
      (run-check "Image and metadata are inline, with a separate thumbnail request"
        (and (node '(:load-preview "https://radio.example/cover.jpg"))
             (= 2 (length (f::calls f::*preview-fetch*))) (not (f::modal-p app))))
      (shot "previews")
      (idle-check s win)
      (let ((id '(:load-preview "https://radio.example/cover.jpg")))
        (click :network)
        (run-check "Offline preserves loaded previews and disables new downloads"
          (and (not (ui-enabled-p (node id))) (node '(:preview "https://reader.test/ridge.png"))))
        (click :network)
        (run-check "Returning online restores controls without making a request"
          (and (ui-enabled-p (node id)) (= 2 (length (f::calls f::*preview-fetch*))))))
      (click :previews) (shot "preview-modes")
      (generix.ui::%select-segment-index (node :preview-choice) 1) (pump s)
      (run-check "Ask first folds local content and reveals only the chosen image"
        (click '(:show-preview "https://reader.test/ridge.png"))
        (and (node '(:preview "https://reader.test/ridge.png"))
             (node '(:show-preview "https://radio.example/field-notes"))
             (= 2 (length (f::calls f::*preview-fetch*)))))
      (click :previews)
      (generix.ui::%select-segment-index (node :preview-choice) 2) (pump s)
      (run-check "Text only removes all preview actions"
        (and (eq (f::preview-mode app) :text)
             (not (node '(:load-preview "https://radio.example/cover.jpg")))))
      (click :accounts) (shot "accounts")
      (click '(:connect :lemmy)) (shot "lemmy-login")
      (setf (ui-value (node :password)) "discard")
      (let ((field (node :password)))
        (click :dismiss)
        (run-check "Dismissing account form wipes secret storage" (zerop (ui-secret-length field))))
      (let ((f::*open-browser* (lambda (url) (setf opened url))))
        (click :accounts) (click '(:connect :mastodon))
        (setf (ui-value (node :login-host)) "social.example") (click :confirm) (settle)
        (run-check "Mastodon approval opens on the selected host"
          (and opened (search "https://social.example/oauth/authorize?" opened) (node :credential)))
        (shot "approve")
        (setf (ui-value (node :credential)) "test-code")
        (click :confirm) (settle))
      (run-check "Home stays separate from the current public document"
        (and (f::connected app :mastodon) (f::modal-p app) (not (ui-enabled-p (node :save)))
             (equal "The ridge at dusk" (f:document-title (f::shown app)))))
      (shot "home") (idle-check s win)
      (click '(:private-entry 2))
      (run-check "Private posts keep their content warning" (node :personal-reveal))
      (click :personal-reveal)
      (run-check "Private entry reveal stays out of the saved library"
        (f::persist (f::library-of app))
        (let ((data (uiop:read-file-string (f::storage "library"))))
          (and (null (node :personal-reveal)) (not (search "Hidden forecast" data))
               (not (search "sample-token" data)) (not (search "social.example" data)))))
      (click :accounts) (shot "connected")
      (let* ((old (f::connected app :mastodon))
             (new (f::make-account :service :mastodon :host "social.example" :label "@mira"
                                  :secret (copy-seq "switch-token") :expires (+ (get-universal-time) 60))))
        (f::account-ready app new)
        (run-check "Switch on the same server discards the previous identity and timeline"
          (and (eq new (f::connected app :mastodon)) (null (f::account-entries old))
               (every (lambda (ch) (char= ch #\Nul)) (f::account-secret old))))
        (let ((f::*account-http* (lambda (&rest args) (declare (ignore args)) (error 'f::http-failure :status 401))))
          (click :personal-refresh) (settle))
        (run-check "Access denied clears the session and offers reconnect"
          (and (null (f::accounts app)) (node '(:connect :mastodon)))))
      (click '(:connect :lobsters))
      (setf (ui-value (node :credential)) "https://lobste.rs/rss?secret=private-key")
      (click :confirm) (click :confirm) (settle)
      (let ((a (f::connected app :lobsters)))
        (assert (f::account-entries a))
        (f::refresh-personal app a)
        ;; The job may already have finished. Disconnect before its result is drained.
        (f::disconnect app a) (settle)
        (run-check "Disconnect rejects a late refresh and clears the protected URL"
          (and (null (f::accounts app)) (null (f::account-entries a)) (not (node :personal-refresh))
               (every (lambda (ch) (char= ch #\Nul)) (f::account-secret a)))))
      (let ((a (f::private-feed :rss (copy-seq "https://reader.test/private"))))
        (f::account-ready app a)
        (setf (f::account-expires a) 0)
        (pump s)
        (run-check "Clock expiry clears private entries, token and view"
          (and (null (f::accounts app)) (null (f::account-entries a)) (not (f::modal-p app))
               (every (lambda (ch) (char= ch #\Nul)) (f::account-secret a))))))))
