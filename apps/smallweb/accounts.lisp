;;;; Account reading never enters a public provider, location, inbox or article index.
(in-package #:generix.smallweb)

(declaim (ftype function print-private account-badge))
(defstruct (account (:print-object print-private)) service host label secret expires entries)
(defstruct (private-item (:print-object print-private)) title by text warning media)
(defstruct (grant (:print-object print-private)) host id secret scope verifier expires)
(defvar *account-http* nil) ; dynamically supplied only by offline fixtures
(defvar *account-command* #'bounded)
(defvar *known-server* nil) ; function of the app and service, set by the public readers

(defun print-private (object stream)
  (print-unreadable-object (object stream :type t) (write-string "private" stream)))

(defun erase-string (value)
  (when (stringp value) (fill value #\Nul)))

(defun wipe-account-inputs (app)
  (dolist (id '(:login-name :password :totp :credential))
    (let ((field (widget app id))) (when field (ui-clear-secret field)))))

(defun connected (app service)
  (find service (accounts app) :key #'account-service))

(defun forget-account (app account)
  (erase-string (account-secret account))
  (setf (account-entries account) nil
        (accounts app) (remove account (accounts app))))

(defun disconnect-all (app)
  (dolist (a (accounts app)) (forget-account app a)))

(defun expire-accounts (app)
  (let (changed)
    (when (accounts app)
      (let ((now (get-universal-time)))
        (dolist (a (accounts app))
          (when (<= (account-expires a) now)
            (forget-account app a)
            (setf changed t)))))
    (when changed
      (account-badge app)
      (cancel-load app)
      (status app "Session expired. Reconnect from Accounts." :warn))
    changed))

(defun form-body (&rest pairs)
  (with-output-to-string (s)
    (loop for (key value) on pairs by #'cddr for i from 0 do
      (unless (zerop i) (write-char #\& s))
      (write-string key s) (write-char #\= s)
      (write-string (escape-bytes (utf8 value)) s))))

(defun private-site (name)
  (let ((host (string-downcase (trim name))))
    (required (and (clean-host-p host) (position #\. host)) "Enter a server name without https:// or a path.")
    host))

(defun api-request (req url &key body bearer json)
  ;; Curl receives the private URL and all credentials on stdin. Disable
  ;; configuration, proxies, redirects, cookies and automatic URL expansion.
  (checkpoint req)
  (multiple-value-bind (scheme host port) (endpoint url)
    (required (and (equal scheme "https") (not (position #\# url))) "HTTPS required.")
    (when bearer (required (and (clean-header bearer) (nonempty bearer)) "Invalid session."))
    (if *account-http*
        (funcall *account-http* url body bearer json)
        (let* ((ip (address-string (funcall *resolve-address* host)))
               (argv (list "curl" "-q" "--globoff" "--noproxy" "*" "--proto" "=https"
                           "--resolve" (format nil "~A:~D:~A" host port ip)
                           "--connect-timeout" "5" "--max-time" "12" "--max-filesize" "4194304"
                           "-siS" "-H" "Accept-Encoding: identity" "--config" "-"))
               (config
                 (with-output-to-string (s)
                   (flet ((pair (k v)
                            (format s "~A = \"" k)
                            (loop for ch across v do
                              (required (graphic-char-p ch) "Invalid request value.")
                              (when (find ch "\\\"") (write-char #\\ s))
                              (write-char ch s))
                            (write-line "\"" s)))
                     (pair "url" url)
                     (when bearer (pair "header" (cat "Authorization: Bearer " bearer)))
                     (when body
                       (pair "header" (if json "Content-Type: application/json"
                                         "Content-Type: application/x-www-form-urlencoded"))
                       (pair "data-raw" body))))))
          (unwind-protect
               (progn (checkpoint req)
                      (let ((result (http-result (funcall *account-command* argv 14 4259840 config) url nil)))
                        (required (eq (result-status result) :ok) "Account redirect blocked.")
                        (result-data result)))
            (erase-string config))))))

(defun api-json (req url &rest args)
  (let ((bytes (apply #'api-request req url args)))
    (unwind-protect (cl-side2:json-parse bytes :max-depth 32)
      (when (typep bytes '(vector (unsigned-byte 8))) (fill bytes 0)))))

(defun get-field (row name)
  (when (hash-table-p row) (gethash name row)))

(defun required-field (row name)
  (let ((s (get-field row name)))
    (required (and (stringp s) (<= 1 (length s) 4096) (clean-header s)) "Invalid account response.")
    s))

(defun base64url (bytes)
  (string-right-trim "=" (substitute #\_ #\/ (substitute #\- #\+ (cl-side2:base64-encode bytes)))))

(defun verifier ()
  (let ((bytes (make-array 32 :element-type '(unsigned-byte 8))))
    (with-open-file (s "/dev/urandom" :element-type '(unsigned-byte 8))
      (required (= 32 (read-sequence bytes s)) "No system randomness."))
    (base64url bytes)))

(defparameter +oob+ "urn:ietf:wg:oauth:2.0:oob")

(defun begin-mastodon (req host)
  (let ((url (cat "https://" host "/api/v1/apps")))
    (labels ((register (scope)
               (let ((row (api-json req url :body (form-body "client_name" "Generix Folio"
                                                   "redirect_uris" +oob+ "scopes" scope))))
                 (make-grant :host host :id (required-field row "client_id")
                             :secret (required-field row "client_secret") :scope scope
                             :verifier (verifier) :expires (+ (get-universal-time) 600)))))
      (handler-case (register "read:statuses profile")
        (http-failure (e)
          (unless (member (http-status e) '(400 422)) (error e))
          (register "read:statuses read:accounts"))))))

(defun authorization-url (grant)
  (cat "https://" (grant-host grant) "/oauth/authorize?"
       (form-body "client_id" (grant-id grant) "response_type" "code"
                  "redirect_uri" +oob+ "scope" (grant-scope grant) "force_login" "true"
                  "code_challenge_method" "S256"
                  "code_challenge" (base64url (bounded '("openssl" "dgst" "-sha256" "-binary")
                                                        3 32 (grant-verifier grant))))))

(defun login-mastodon (req grant code)
  (required (< (get-universal-time) (grant-expires grant)) "Approval expired.")
  (let* ((host (grant-host grant)) (root (cat "https://" host))
         (body (form-body "grant_type" "authorization_code" "client_id" (grant-id grant)
                          "client_secret" (grant-secret grant) "redirect_uri" +oob+
                          "code_verifier" (grant-verifier grant) "code" code))
         (row (unwind-protect (api-json req (cat root "/oauth/token") :body body)
                (erase-string body) (erase-string code)))
         (token (required-field row "access_token"))
         (ttl (get-field row "expires_in"))
         (expires (+ (get-universal-time) (if (integerp ttl) (min ttl 28800) 28800))))
    (required (> expires (get-universal-time)) "Session expired.")
    (make-account :service :mastodon :host host :secret token
                  :label (cat "@" (required-field
                                    (api-json req (cat root "/api/v1/accounts/verify_credentials")
                                              :bearer token) "acct"))
                  :expires expires)))

(defun login-lemmy (req host name password otp)
  (let ((form (make-hash-table :test 'equal)))
    (setf (gethash "username_or_email" form) name (gethash "password" form) password)
    (when (nonempty otp) (setf (gethash "totp_2fa_token" form) otp))
    (let* ((body (cl-side2:json-stringify form))
           (row (unwind-protect
                    (api-json req (cat "https://" host "/api/v3/user/login") :body body :json t)
                  (mapc #'erase-string (list body password otp))))
           (token (required-field row "jwt")))
      (make-account :service :lemmy :host host :secret token
                    :label (short (safe-label (subseq name 0 (position #\@ name))) 48)
                    :expires (+ (get-universal-time) 28800)))))

(defun private-text (value &optional (limit 8192))
  (if (stringp value) (short (safe-label (trim value)) limit) ""))

(defun plain-html (html)
  (with-output-to-string (s)
    (dolist (word (html-runs (make-instance 'feed) "https://example.invalid/" (private-text html 32768)))
      (write-string (if (consp word) (first word) word) s))))

(defun personal-status (row)
  (let* ((post (if (hash-table-p (get-field row "reblog")) (get-field row "reblog") row))
         (author (private-text (get-field (get-field post "account") "acct") 100))
         (attachments (get-field post "media_attachments"))
         (cw (or (nonempty (private-text (get-field row "spoiler_text") 240))
                 (nonempty (private-text (get-field post "spoiler_text") 240))
                 (and (or (eq :true (get-field row "sensitive")) (eq :true (get-field post "sensitive")))
                      "Sensitive content"))))
    (make-private-item :by (cat "@" author)
      :warning cw :text (short (plain-html (get-field post "content")) 8192)
      :media (when (typep attachments 'simple-vector)
               (loop for att across attachments repeat 8
                     collect (or (nonempty (private-text (get-field att "description") 512))
                                 "Media without a description"))))))

(defun subscribed-post (row)
  (let* ((post (get-field row "post")) (group (get-field row "community"))
         (cw (when (or (eq :true (get-field group "nsfw")) (eq :true (get-field post "nsfw")))
               "Sensitive content")))
    (unless (or (eq :true (get-field post "deleted")) (eq :true (get-field post "removed")))
      (make-private-item :by (cat "!" (private-text (get-field group "name") 120))
                         :title (private-text (get-field post "name") 300)
                         :warning cw :text (private-text (get-field post "body"))))))

(defun private-feed (service url)
  (multiple-value-bind (scheme host port) (endpoint url)
    (required (and (equal scheme "https") (not (position #\# url))
                   (or (eq service :rss) (and (equal host "lobste.rs") (= port 443))))
              "Enter a private HTTPS feed address for this service.")
    (make-account :service service :host host :label (if (eq service :rss) "Members" "Filtered")
                  :secret url :expires (+ (get-universal-time) 28800))))

(defun read-personal (req account)
  (let ((token (account-secret account)) (base (cat "https://" (account-host account))))
    (required (< (get-universal-time) (account-expires account)) "Session expired.")
    (ecase (account-service account)
      ((:rss :lobsters)
       ;; Never pass the feed credential to the parser, even as the base URL.
       (let* ((bytes (api-request req token))
              (items (sw-decode (make-instance 'feed) (make-request :url (cat base "/") :private t)
                                (make-result :data bytes))))
         (loop for doc in (rest items) repeat 30
               collect (make-private-item :title (document-title doc)
                         :by (private-text (doc-date doc) 80) :text (short (plain-text doc) 8192)))))
      (:mastodon
       (let ((rows (api-json req (cat base "/api/v1/timelines/home?limit=20") :bearer token)))
         (required (typep rows 'simple-vector) "Invalid Home timeline.")
         (loop for post across rows repeat 20 when (hash-table-p post) collect (personal-status post))))
      (:lemmy
       (let* ((response (api-json req (cat base "/api/v3/post/list?type_=Subscribed&sort=New&limit=20")
                                  :bearer token))
              (rows (get-field response "posts")))
         (required (typep rows 'simple-vector) "Invalid Subscribed listing.")
         (loop for post across rows repeat 20 for item = (subscribed-post post)
               when item collect item))))))

(defun account-name (service)
  (ecase service (:mastodon "Mastodon") (:lemmy "Lemmy") (:rss "RSS / Atom")
         (:lobsters "Lobsters") (:hn "Hacker News") (:gemini "Gemini")))

(defun timeline-label (service)
  (ecase service (:mastodon "Home") (:lemmy "Subscribed") (:rss "Members") (:lobsters "Filtered")))

(declaim (ftype function show-personal refresh-personal show-account-form approve-mastodon))

(defun account-badge (app)
  (setf (ui-label-text (widget app :accounts))
        (if (accounts app) (format nil "Accounts (~D)" (length (accounts app))) "Accounts")))

(defun disconnect (app account)
  (stop-request app)
  (forget-account app account)
  (account-badge app)
  (show-accounts app)
  (status app "Disconnected. Private reading cleared."))

(defun personal-controls (app a)
  (ui-row :padding 0
    (ui-btn "Refresh" (lambda () (refresh-personal app a)) :id :personal-refresh
            :enabled-p (not (offline-p app)) :weight 1)
    (ui-btn "Public" (lambda () (cancel-load app)) :id :guest :weight 1)
    (ui-btn "Disconnect" (lambda () (disconnect app a)) :id :disconnect :weight 1)))

(defun display-entry (app account entry &optional reveal)
  (let ((warning (private-item-warning entry)))
    (prompt app "Private"
      (append
        (list (ui-row :padding 0
                (ui-btn "Back to list" (lambda () (show-personal app account)) :weight 1)
                (ui-btn "Disconnect" (lambda () (disconnect app account)) :id :disconnect))
              (text-block (private-item-by entry) :section))
        (if (and warning (not reveal))
            (list (text-block warning :warning)
                  (ui-btn "Show content" (lambda () (display-entry app account entry t)) :id :personal-reveal))
            (append
              (when warning (list (ui-btn "Hide content" (lambda () (display-entry app account entry)))))
              (when (private-item-title entry) (list (text-block (private-item-title entry) :heading)))
              (list (text-block (private-item-text entry)))
              (loop for alt in (private-item-media entry) collect (text-block alt :caption))))))))

(defun show-personal (app account)
  (required (member account (accounts app)) "This account has disconnected.")
  (prompt app "Private"
    (append
      (list (text-block (cat (account-name (account-service account)) "   /   "
                             (timeline-label (account-service account))) :section)
            (text-block (cat (account-label account) "  /  " (account-host account)) :heading)
            (personal-controls app account)
            (text-block "Window only. Close to return to public reading." :caption))
      (unless (account-entries account) (list (text-block "No posts available.")))
      (loop for item in (account-entries account) for i from 1 collect
        (let ((entry item))
          (ui-col :padding 6 :gap 4
            (text-block (private-item-by entry) :section)
            (let ((title (or (private-item-warning entry) (private-item-title entry))))
              (when title (text-block title :heading)))
            (unless (private-item-warning entry)
              (text-block (short (or (nonempty (private-item-text entry)) (first (private-item-media entry)) "") 260)))
            (ui-btn (if (private-item-warning entry) "View warning" "Read")
                    (lambda () (display-entry app account entry)) :id (list :private-entry i))))))))

(defun account-failure (app denied)
  (show-accounts app (if denied "Access denied or expired. Check your login and reconnect."
                         "Could not connect. Check the server, credentials and network.")))

(defun account-job (app work success &optional active-account)
  (let ((http *account-http*))
    (stop-request app)
    (prompt app "Connecting" (list (text-block "Waiting for the selected server..." :heading)
                                    (text-block "Close to cancel. Your public reading position stays here.")))
    (safely app
      (reader-task app :account
        (lambda (req)
          (let ((*account-http* http))
            (handler-case (funcall work req)
              (http-failure (e)
                (if (member (http-status e) '(401 403)) :denied (error e))))))
        (lambda (reader result)
          (let ((data (result-data result)))
            (cond ((and (eq :ok (result-status result)) (not (eq :denied data)))
                   (funcall success reader data))
                  (t
                   (when (and active-account (eq :denied data))
                     (forget-account reader active-account) (account-badge reader))
                   (account-failure reader (eq data :denied))))))))))

(defun refresh-personal (app a)
  (when (member a (accounts app))
    (account-job app (lambda (req) (read-personal req a))
      (lambda (reader entries)
        (when (member a (accounts reader))
          (setf (account-entries a) entries)
          (show-personal reader a))) a)))

(defun account-ready (app a)
  (let ((old (connected app (account-service a))))
    (when old (forget-account app old)))
  (push a (accounts app))
  (account-badge app)
  (show-personal app a))

(defun connect-account (app login)
  (account-job app
    (lambda (req)
      (let ((account (funcall login req)))
        (checkpoint req)
        (setf (account-entries account) (read-personal req account))
        account))
    #'account-ready))


(defvar *account-browser* nil)
(defun account-browser (app url)
  (safely app
    (required (not (offline-p app)) "Offline. Browser handoff disabled.")
    (if *account-browser*
        (funcall *account-browser* app url)
        (open-browser app url))))

(defun masked-row (app field)
  ;; Import only on this deliberate action. Secret input never exports the
  ;; contents to the ordinary text-input clipboard or selection handlers.
  (ui-row :padding 0 field
    (ui-btn "Paste" (lambda ()
      (let* ((s session:*active-session*)
             (text (and s (generix.hal:backend-clipboard-get (session:session-backend s)))))
        (handler-case
            (progn
              (required (and (stringp text) (plusp (length text)) (every #'graphic-char-p text))
                        "Expected one line.")
              (setf (ui-value field) text)
              (status app "Pasted. The system clipboard is unchanged."))
          (error () (status app "Paste a single, shorter line." :warn))))))))

(defun credential-field (id &optional (capacity 128))
  (make-instance 'ui-secret-input :id id :capacity capacity :min-w 42 :weight 1))

(defun approve-mastodon (app pair)
  (destructuring-bind (grant url) pair
    (let ((code (credential-field :credential 1024)))
      (prompt app "Mastodon"
        (list (text-block "Approve in your browser" :title)
              (text-block (grant-host grant) :section)
              (text-block (cat "Requested scopes   " (grant-scope grant)) :caption)
              (text-block "Check the server and identity in your browser. Approve read access, then paste the code here within ten minutes.")
              (ui-btn "Open approval page" (lambda () (account-browser app url)) :id :authorize)
              (text-block "Authorization code" :section) (masked-row app code))
        "Connect"
        (lambda ()
          (if (and (< (get-universal-time) (grant-expires grant)) (plusp (ui-secret-length code)))
              (let ((value (ui-take-secret code)))
                (connect-account app (lambda (req) (login-mastodon req grant value))))
              (status app "Enter the code before approval expires." :warn))))
      (ui-focus (ui-app-root app) code)
      (account-browser app url))))

(defun server-field (app service)
  (make-instance 'ui-text-input :id :login-host :min-w 60
    :value (or (and *known-server* (funcall *known-server* app service))
               (if (eq service :mastodon) "mastodon.social" "lemmy.world"))))

(defun server-form (app service)
  (let* ((field (server-field app service)) (mast (eq service :mastodon))
         (name (credential-field :login-name 320)) (password (credential-field :password 512))
         (otp (credential-field :totp)))
    (prompt app (account-name service)
      (append
        (list (text-block (if mast "Connect Mastodon" "Connect Lemmy") :title)
              (text-block "Server" :section) field)
        (if mast
            (list (text-block "Your server will register Folio and open approval in a browser. Your password stays with the server.")
                  (text-block "Read Home and identify your account. Folio requests no writing permissions." :caption))
            (list (text-block "Check the server before connecting. Lemmy v3 issues a session that can also write. Folio only reads Subscribed." :warning)
                  (text-block "Username or email" :section) (masked-row app name)
                  (text-block "Password" :section) (masked-row app password)
                  (text-block "One-time code, if required" :section) (masked-row app otp))))
      (if mast "Continue" "Sign in")
      (lambda ()
        (safely app
          (let ((host (private-site (ui-value field))))
            (if mast
                (account-job app
                  (lambda (req) (let ((g (begin-mastodon req host))) (list g (authorization-url g))))
                  #'approve-mastodon)
                (progn
                  (required (and (plusp (ui-secret-length name)) (plusp (ui-secret-length password)))
                            "Enter both account name and password.")
                  (let ((n (ui-take-secret name)) (p (ui-take-secret password)) (o (ui-take-secret otp)))
                    (connect-account app
                      (lambda (req)
                        (unwind-protect (login-lemmy req host n p o)
                          (mapc #'erase-string (list n p o))))))))))))
    (ui-focus (ui-app-root app) field)))

(defun feed-form (app service)
  (let ((field (credential-field :credential 4096)))
    (prompt app (account-name service)
      (append (list (text-block "Connect a private feed" :title)
                    (text-block "Use the complete HTTPS subscription address. Treat it like a password. Only the server name will be displayed.")
                    (text-block "Private address" :section)
                    (masked-row app field))
              (when (eq service :lobsters)
                (list (ui-btn "Open Lobsters in browser"
                        (lambda () (account-browser app "https://lobste.rs/login")))
                      (text-block "Sign in on the web and copy the private RSS link with your tag filters." :caption))))
      "Continue"
      (lambda ()
        (handler-case
            (let ((a (private-feed service (ui-take-secret field))))
              (prompt app "Confirm feed"
                (list (text-block (account-host a) :title)
                      (text-block "Send your private subscription address to this server and read its latest entries in this window?"))
                "Connect" (lambda () (connect-account app (lambda (req) (declare (ignore req)) a)))))
          (error () (status app "Check the private HTTPS feed address." :warn)))))
    (ui-focus (ui-app-root app) field)))

(defun show-account-form (app service)
  (stop-request app)
  (case service
    ((:mastodon :lemmy) (server-form app service))
    ((:rss :lobsters) (feed-form app service))
    (:hn
     (prompt app "Hacker News"
       (list (text-block "Use your browser session" :title)
             (text-block "Sign in on Hacker News to vote or reply. Folio keeps this discussion open and never receives your password or browser cookies.")
             (ui-btn "Sign in on Hacker News"
               (lambda () (account-browser app "https://news.ycombinator.com/login"))
               :enabled-p (not (offline-p app)) :id :hn-login))))
    (:gemini
     (prompt app "Gemini"
       (list (text-block "Capsule identities" :title)
             (text-block "Open a capsule as a guest. If it asks for a certificate, choose an existing PEM identity for that one request.")
             (text-block "The certificate and private key must share a private PEM file. Folio never remembers the path." :caption))))))

(defun service-row (app service)
  (let* ((a (connected app service)) (connected (not (null a)))
         (caption (if a (cat (account-label a) "  /  " (account-host a))
                      (ecase service
                        (:mastodon "Home timeline")
                        (:lemmy "Subscribed communities")
                        (:rss "Members-only entries")
                        (:lobsters "Personal RSS with tag filters")
                        (:hn "Reply and vote in your browser")
                        (:gemini "Use a certificate on request"))))
         (start (ui-btn (cond (a "Switch") ((eq service :hn) "Web sign-in")
                              ((eq service :gemini) "How to") (t "Connect"))
                        (lambda () (show-account-form app service)) :id (list :connect service)
                        :enabled-p (or (member service '(:gemini :hn)) (not (offline-p app))))))
    (ui-col :gap 5 :padding 4
      (ui-row :padding 0
        (ui-col :padding 0 :gap 1 :weight 1
          (ui-lbl (account-name service) :font :ui-bold)
          (ui-lbl caption :shrink-p t :color-role (if connected :ok :muted)))
        (unless a start))
      (when a
        (ui-row :padding 0
          (ui-btn (timeline-label service) (lambda () (show-personal app a))
                  :id (list :personal service) :weight 1)
          start
          (ui-btn "Disconnect" (lambda () (disconnect app a))
                  :id (list :disconnect service)))))))

(defun show-accounts (app &optional warning)
  (stop-request app)
  (account-badge app)
  (setf (rail (widget app :panel)) :auto)
  (prompt app "Accounts"
    (append (list (text-block "Reading accounts" :title))
            (when warning (list (text-block warning :warning)))
            (list (text-block "Public browsing stays available. Private reading lasts up to eight hours or until you close this window." :caption))
            (loop for service in '(:mastodon :lemmy :hn :lobsters :rss :gemini)
                  collect (service-row app service))
            (list (text-block "Gopher and NomadNet use guest access. Disconnect clears this window. Manage server grants on the service website." :caption)
                  (ui-btn "Return to public reading" (lambda () (cancel-load app)) :id :guest)))))

(defmethod agent:serialize-for-agent ((app folio-app) &key detail-level)
  (declare (ignore detail-level))
  (agent:make-context-packet :folio "Folio" :fields (agent:context-fields "Mode" "Reader")))
