;;;; Secret-safe HTTP/HTTPS client for the generix-tube LAN companion daemon.
;;;;
;;;; Uses bounded curl with --config - (URL and Bearer token passed strictly via
;;;; stdin, never argv), auto-detects local LAN CA certificates, caches PNG
;;;; thumbnails on disk, and exposes *TUBE-HTTP-REQUEST-FN* for hermetic tests.

(in-package #:generix.tube)

(defvar *tube-http-request-fn* nil
  "Optional test override (METHOD PATH &key BODY CONTENT-TYPE BINARY-P TIMEOUT)
-> (VALUES HTTP-CODE BODY-OR-OCTETS ERROR-STRING).
When NIL, performs bounded HTTPS requests via curl --config -.")

(defvar *tube-thumbnail-cache-dir* nil
  "Optional pathname override for the local PNG thumbnail cache directory.")

(defvar *tube-curl-seq* 0)

(defun %expand-user-path (p)
  (when (and p (or (pathnamep p) (and (stringp p) (plusp (length p)))))
    (let ((s (if (pathnamep p) (namestring p) p)))
      (if (uiop:string-prefix-p "~/" s)
          (merge-pathnames (subseq s 2) (user-homedir-pathname))
          (pathname s)))))

(defun tube-service-url ()
  "Return the configured base URL for the generix-tube daemon without trailing slash."
  (let* ((from-setting (setting-value :generix-tube-url))
         (from-env (uiop:getenvp "GENERIX_TUBE_URL"))
         (url-file (merge-pathnames ".config/generix-tube/url" (user-homedir-pathname)))
         (from-file (when (probe-file url-file)
                      (ignore-errors (uiop:read-file-string url-file :external-format :utf-8))))
         (raw (string-trim '(#\Space #\Tab #\Return #\Newline)
                           (or (and (stringp from-setting) (plusp (length from-setting)) from-setting)
                               (and (stringp from-env) (plusp (length from-env)) from-env)
                               (and (stringp from-file) (plusp (length from-file)) from-file)
                               "http://127.0.0.1:8760"))))
    (string-right-trim '(#\/) raw)))

(defun tube-token-file ()
  "Return the resolved pathname of the generix-tube bearer token file, or NIL."
  (%expand-user-path (setting-value :generix-tube-token-file)))

(defun tube-ca-cert-path ()
  "Return the resolved CA certificate path string for HTTPS calls, or NIL."
  (let ((explicit (or (setting-value :generix-tube-ca-cert) (uiop:getenvp "GENERIX_TUBE_CA_CERT"))))
    (cond
      (explicit
       (let ((p (%expand-user-path explicit)))
         (when (and p (probe-file p)) (namestring (truename p)))))
      ((uiop:string-prefix-p "https://" (tube-service-url))
       (loop for cand in (append
                          (list (merge-pathnames ".config/generix-tube/ca.crt" (user-homedir-pathname))
                                #P"/etc/lilac/lan-ca.crt"
                                (merge-pathnames ".config/lilac/lan-ca.crt" (user-homedir-pathname)))
                          (ignore-errors (directory #P"/etc/lilac/*-ca.crt"))
                          (ignore-errors (directory (merge-pathnames ".config/lilac/*-ca.crt" (user-homedir-pathname)))))
             when (and cand (probe-file cand))
               return (namestring (truename cand))))
      (t nil))))

(defun %read-tube-token ()
  (let ((p (tube-token-file)))
    (when (and p (probe-file p))
      (let ((raw (string-trim '(#\Space #\Tab #\Return #\Newline)
                              (uiop:read-file-string p :external-format :utf-8))))
        (when (uiop:string-prefix-p "GENERIX_TUBE_TOKEN=" raw)
          (setf raw (string-trim '(#\Space #\" #\') (subseq raw (length "GENERIX_TUBE_TOKEN=")))))
        (when (plusp (length raw)) raw)))))

(defun %tube-cache-dir ()
  (or *tube-thumbnail-cache-dir*
      (merge-pathnames "generix/generix-tube/thumbs/"
                       (uiop:ensure-directory-pathname
                        (or (uiop:getenvp "XDG_CACHE_HOME")
                            (merge-pathnames ".cache/" (user-homedir-pathname)))))))

(defun tube-thumbnail-cache-path (video-id &optional (width 320))
  "Return the local cached PNG pathname for VIDEO-ID at pixel WIDTH."
  (merge-pathnames (format nil "~A_~D.png" video-id width) (%tube-cache-dir)))

(defun %curl-escape (s)
  (with-output-to-string (out)
    (loop for ch across s do
      (case ch
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        ((#\Return #\Newline) nil)
        (t (write-char ch out))))))

(defun %url-encode (text)
  (with-output-to-string (out)
    (loop for b across (sb-ext:string-to-octets (or text "") :external-format :utf-8) do
      (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (find (code-char b) "-._~"))
          (write-char (code-char b) out)
          (format out "%~2,'0X" b)))))

(defun %read-file-octets (path)
  (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun %tube-http-request (method path &key body (content-type "application/json") binary-p (timeout 30))
  "Perform a secret-safe HTTP request to PATH on the generix-tube daemon."
  (when *tube-http-request-fn*
    (return-from %tube-http-request
      (funcall *tube-http-request-fn* method path :body body :content-type content-type
               :binary-p binary-p :timeout timeout)))
  (let* ((tmp-dir (ensure-directories-exist (%tube-cache-dir)))
         (seq (incf *tube-curl-seq*))
         (out-tmp (merge-pathnames (format nil ".resp-~D-~D.tmp" (get-internal-real-time) seq) tmp-dir))
         (in-tmp (when body
                   (merge-pathnames (format nil ".req-~D-~D.tmp" (get-internal-real-time) seq) tmp-dir)))
         (token (%read-tube-token))
         (ca (tube-ca-cert-path))
         (full-url (concatenate 'string (tube-service-url) path)))
    (unwind-protect
         (progn
           (when in-tmp
             (with-open-file (fh in-tmp :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string body fh)))
           (let* ((cfg (with-output-to-string (out)
                         (format out "url = \"~A\"~%" (%curl-escape full-url))
                         (format out "request = \"~A\"~%" method)
                         (when token
                           (format out "header = \"Authorization: Bearer ~A\"~%" (%curl-escape token)))
                         (when (and body content-type)
                           (format out "header = \"Content-Type: ~A\"~%" (%curl-escape content-type)))
                         (when ca
                           (format out "cacert = \"~A\"~%" (%curl-escape ca)))))
                  (argv (append (list "curl" "-q" "--silent" "--show-error" "--globoff"
                                      "--proto" "=http,https"
                                      "--connect-timeout" "8"
                                      "--max-time" (format nil "~D" timeout)
                                      "--output" (namestring out-tmp)
                                      "--write-out" "%{http_code}"
                                      "--config" "-")
                                (when in-tmp (list "--data-binary" (concatenate 'string "@" (namestring in-tmp)))))))
             (unwind-protect
                  (multiple-value-bind (stdout stderr code)
                      (async:run-bounded-command argv :timeout (+ timeout 5) :input cfg)
                    (let ((http-code (or (parse-integer (string-trim '(#\Space #\Tab #\Return #\Newline) stdout)
                                                        :junk-allowed t)
                                         0)))
                      (cond
                        ((and (zerop code) (<= 200 http-code 299) (probe-file out-tmp))
                         (values http-code
                                 (if binary-p
                                     (%read-file-octets out-tmp)
                                     (uiop:read-file-string out-tmp :external-format :utf-8))
                                 nil))
                        ((plusp http-code)
                         (let* ((err-body (when (and (not binary-p) (probe-file out-tmp))
                                            (ignore-errors (uiop:read-file-string out-tmp :external-format :utf-8))))
                                (parsed (when err-body (ignore-errors (json:parse-json err-body))))
                                (msg (or (and (hash-table-p parsed) (json:json-field parsed "error"))
                                         (format nil "HTTP ~D" http-code))))
                           (values http-code nil msg)))
                        (t
                         (values 0 nil
                                 (if (plusp (length stderr))
                                     (format nil "Network error (curl exit ~D)" code)
                                     (format nil "Request failed (exit ~D)" code)))))))
               (fill cfg #\Nul))))
      (when token (fill token #\Nul))
      (ignore-errors (when (probe-file out-tmp) (delete-file out-tmp)))
      (ignore-errors (when (and in-tmp (probe-file in-tmp)) (delete-file in-tmp))))))

(defun %tube-json-request (method path &key body (timeout 30))
  (multiple-value-bind (status raw err)
      (%tube-http-request method path :body body :timeout timeout)
    (if err
        (values nil err status)
        (handler-case
            (values (json:parse-json raw) nil status)
          (error (e)
            (values nil (format nil "Invalid JSON response: ~A" e) status))))))

;;; ---------------------------------------------------------------------------
;;; JSON -> Domain Decoders
;;; ---------------------------------------------------------------------------

(defun %str (val &optional (default ""))
  (if (stringp val) val default))

(defun %num-or-nil (val)
  (when (numberp val) val))

(defun %float-or-zero (val)
  (if (numberp val) (float val 1.0f0) 0.0f0))

(defun %decode-video (ht)
  (when (hash-table-p ht)
    (let ((vid (%str (json:json-field ht "video_id"))))
      (make-tube-video
       :id vid
       :url (%str (json:json-field ht "url")
                  (if (plusp (length vid)) (format nil "https://www.youtube.com/watch?v=~A" vid) ""))
       :title (%str (json:json-field ht "title") vid)
       :channel-id (%str (json:json-field ht "channel_id"))
       :channel-title (%str (json:json-field ht "channel_title"))
       :description (%str (json:json-field ht "description"))
       :published-at (%str (json:json-field ht "published_at"))
       :duration-sec (%num-or-nil (json:json-field ht "duration_sec"))
       :view-count (%num-or-nil (json:json-field ht "view_count"))
       :thumbnail-url (%str (json:json-field ht "thumbnail_url"))
       :thumbnail-png-url (%str (json:json-field ht "thumbnail_png_url")
                                (if (plusp (length vid)) (format nil "/api/thumbnails/~A.png" vid) ""))
       :short-p (not (null (json:json-truthy-p (json:json-field ht "is_short"))))
       :live-p (not (null (json:json-truthy-p (json:json-field ht "is_live"))))
       :watched-p (not (null (json:json-truthy-p (json:json-field ht "watched"))))
       :position-sec (%float-or-zero (json:json-field ht "position_sec"))
       :in-queue-p (not (null (json:json-truthy-p (json:json-field ht "in_queue"))))
       :queue-note (%str (json:json-field ht "queue_note"))))))

(defun %decode-video-list (ht key)
  (let ((vec (json:json-field ht key)))
    (when (typep vec 'sequence)
      (loop for i below (length vec)
            for item = (elt vec i)
            for v = (%decode-video item)
            when v collect v))))

(defun %decode-comment (ht)
  (when (hash-table-p ht)
    (make-tube-comment
     :id (%str (json:json-field ht "comment_id"))
     :author (%str (json:json-field ht "author") "Anonymous")
     :channel-id (%str (json:json-field ht "channel_id"))
     :creator-p (not (null (json:json-truthy-p (json:json-field ht "is_creator"))))
     :verified-p (not (null (json:json-truthy-p (json:json-field ht "is_verified"))))
     :published-time (%str (json:json-field ht "published_time"))
     :likes (%str (json:json-field ht "likes") "0")
     :reply-count (%str (json:json-field ht "reply_count") "0")
     :text (%str (json:json-field ht "text")))))

(defun %decode-comment-list (ht key)
  (let ((vec (json:json-field ht key)))
    (when (typep vec 'sequence)
      (loop for i below (length vec)
            for c = (%decode-comment (elt vec i))
            when c collect c))))

(defun %decode-channel (ht)
  (when (hash-table-p ht)
    (make-tube-channel
     :id (%str (json:json-field ht "channel_id"))
     :handle (%str (json:json-field ht "handle"))
     :title (%str (json:json-field ht "title"))
     :rss-url (%str (json:json-field ht "rss_url"))
     :video-count (or (let ((n (json:json-field ht "video_count"))) (and (integerp n) n)) 0)
     :unwatched-count (or (let ((n (json:json-field ht "unwatched_count"))) (and (integerp n) n)) 0)
     :last-polled-at (%str (json:json-field ht "last_polled_at"))
     :last-error (%str (json:json-field ht "last_error"))
     :muted-p (not (null (json:json-truthy-p (json:json-field ht "muted")))))))

(defun %preset-key (name)
  (cond
    ((string-equal name "best") :best)
    ((string-equal name "1080p") :1080p)
    ((string-equal name "720p") :720p)
    ((string-equal name "480p") :480p)
    ((string-equal name "audio_only") :audio-only)
    (t (intern (string-upcase name) :keyword))))

(defun %decode-headers-alist (ht)
  (when (hash-table-p ht)
    (let ((out nil))
      (maphash (lambda (k v)
                 (when (and (stringp k) (stringp v))
                   (push (cons k v) out)))
               ht)
      (nreverse out))))

(defun %decode-resolved-stream (ht)
  (when (hash-table-p ht)
    (let ((presets-ht (json:json-field ht "presets"))
          (presets nil)
          (chapters nil)
          (subs nil))
      (when (hash-table-p presets-ht)
        (maphash
         (lambda (k p)
           (when (hash-table-p p)
             (push (cons (%preset-key k)
                         (list :kind (%str (json:json-field p "kind"))
                               :format-id (%str (json:json-field p "format_id"))
                               :video-url (json:json-field p "video_url")
                               :audio-url (json:json-field p "audio_url")
                               :url (json:json-field p "url")
                               :height (%num-or-nil (json:json-field p "height"))
                               :width (%num-or-nil (json:json-field p "width"))
                               :fps (%num-or-nil (json:json-field p "fps"))
                               :vcodec (%str (json:json-field p "vcodec"))
                               :acodec (%str (json:json-field p "acodec"))
                               :abr (%num-or-nil (json:json-field p "abr"))
                               :format-note (%str (json:json-field p "format_note"))
                               :is-premium (not (null (json:json-truthy-p (json:json-field p "is_premium"))))
                               :http-headers (%decode-headers-alist (json:json-field p "http_headers"))))
                   presets)))
         presets-ht))
      (let ((raw-ch (json:json-field ht "chapters")))
        (when (typep raw-ch 'sequence)
          (loop for i below (length raw-ch)
                for ch = (elt raw-ch i)
                when (hash-table-p ch) do
                  (push (make-tube-chapter
                         :title (%str (json:json-field ch "title"))
                         :start-sec (%float-or-zero (json:json-field ch "start_sec"))
                         :end-sec (%float-or-zero (json:json-field ch "end_sec")))
                        chapters))))
      (let ((raw-subs (json:json-field ht "subtitles")))
        (when (typep raw-subs 'sequence)
          (loop for i below (length raw-subs)
                for s = (elt raw-subs i)
                when (hash-table-p s) do
                  (push (list :lang (%str (json:json-field s "lang"))
                              :auto (not (null (json:json-truthy-p (json:json-field s "auto"))))
                              :name (%str (json:json-field s "name"))
                              :url (%str (json:json-field s "url"))
                              :vtt-path (%str (json:json-field s "vtt_path")))
                        subs))))
      (make-tube-resolved-stream
       :video-id (%str (json:json-field ht "video_id"))
       :title (%str (json:json-field ht "title"))
       :channel-title (%str (json:json-field ht "channel_title"))
       :channel-id (%str (json:json-field ht "channel_id"))
       :description (%str (json:json-field ht "description"))
       :duration-sec (%num-or-nil (json:json-field ht "duration_sec"))
       :view-count (%num-or-nil (json:json-field ht "view_count"))
       :live-p (not (null (json:json-truthy-p (json:json-field ht "is_live"))))
       :used-cookies-p (not (null (json:json-truthy-p (json:json-field ht "used_cookies"))))
       :premium-available-p (not (null (json:json-truthy-p (json:json-field ht "premium_format_available"))))
       :presets (nreverse presets)
       :chapters (nreverse chapters)
       :subtitles (nreverse subs)
       :expires-at (%str (json:json-field ht "expires_at"))))))

;;; ---------------------------------------------------------------------------
;;; Public Client API
;;; ---------------------------------------------------------------------------

(defun tube-fetch-status ()
  "Fetch daemon health, yt-dlp/deno versions, Premium auth status, and counts.
Returns (VALUES PLIST ERROR-STRING)."
  (multiple-value-bind (data err) (%tube-json-request "GET" "/api/status" :timeout 12)
    (if err
        (values nil err)
        (let ((ytdlp (json:json-field data "ytdlp"))
              (auth (json:json-field data "auth"))
              (counts (json:json-field data "counts")))
          (values
           (list :ok t
                 :version (%str (json:json-field data "version"))
                 :ytdlp-version (%str (and (hash-table-p ytdlp) (json:json-field ytdlp "version")))
                 :deno-version (%str (and (hash-table-p ytdlp) (json:json-field ytdlp "deno_version")))
                 :cookies-configured (not (null (and (hash-table-p auth)
                                                     (json:json-truthy-p (json:json-field auth "configured")))))
                 :cookies-verified (not (null (and (hash-table-p auth)
                                                   (json:json-truthy-p (json:json-field auth "verified")))))
                 :channels (or (and (hash-table-p counts) (json:json-field counts "channels")) 0)
                 :videos (or (and (hash-table-p counts) (json:json-field counts "videos")) 0)
                 :unwatched (or (and (hash-table-p counts) (json:json-field counts "unwatched_feed")) 0)
                 :queue (or (and (hash-table-p counts) (json:json-field counts "queue")) 0))
           nil)))))

(defun tube-fetch-feed (&key channel-id unwatched-only (include-shorts t) query (limit 60))
  "Fetch chronological subscription feed videos. Returns (VALUES VIDEOS ERROR-STRING)."
  (let ((path (format nil "/api/feed?limit=~D&unwatched=~:[0~;1~]&shorts=~:[0~;1~]~@[&channel_id=~A~]~@[&q=~A~]"
                      limit unwatched-only include-shorts
                      (when (and channel-id (plusp (length channel-id))) (%url-encode channel-id))
                      (when (and query (plusp (length query))) (%url-encode query)))))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 20)
      (if err
          (values nil err)
          (values (%decode-video-list data "videos") nil)))))

(defun tube-fetch-recommended (&key (limit 30) continuation force)
  "Fetch personalized Home / Recommended videos for the active YouTube account.
Returns (VALUES VIDEOS CONTINUATION-TOKEN ERROR-STRING)."
  (let ((path (format nil "/api/recommended?limit=~D&force=~:[0~;1~]~@[&continuation=~A~]"
                      limit force
                      (when (and (stringp continuation) (plusp (length continuation)))
                        (%url-encode continuation)))))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 45)
      (if err
          (values nil "" err)
          (values (%decode-video-list data "videos")
                  (%str (json:json-field data "continuation"))
                  nil)))))

(defun tube-fetch-related (video-id &key (limit 25) force)
  "Fetch Up Next / Related videos for VIDEO-ID. Returns (VALUES VIDEOS ERROR-STRING)."
  (let ((path (format nil "/api/related/~A?limit=~D&force=~:[0~;1~]"
                      (%url-encode video-id) limit force)))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 45)
      (if err
          (values nil err)
          (values (%decode-video-list data "videos") nil)))))

(defun tube-fetch-comments (video-id &key (limit 30) continuation force)
  "Fetch top comments for VIDEO-ID. Returns (VALUES COMMENTS CONTINUATION-TOKEN ERROR-STRING)."
  (let ((path (format nil "/api/comments/~A?limit=~D&force=~:[0~;1~]~@[&continuation=~A~]"
                      (%url-encode video-id) limit force
                      (when (and (stringp continuation) (plusp (length continuation)))
                        (%url-encode continuation)))))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 45)
      (if err
          (values nil "" err)
          (values (%decode-comment-list data "comments")
                  (%str (json:json-field data "continuation"))
                  nil)))))

(defun tube-search (query &key (limit 20))
  "Search YouTube via the generix-tube daemon. Returns (VALUES VIDEOS BACKEND ERROR-STRING)."
  (let ((path (format nil "/api/search?q=~A&limit=~D" (%url-encode query) limit)))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 35)
      (if err
          (values nil nil err)
          (values (%decode-video-list data "videos")
                  (%str (json:json-field data "backend"))
                  nil)))))

(defun tube-fetch-subscriptions ()
  "Fetch subscribed channels from generix-tube. Returns (VALUES CHANNELS ERROR-STRING)."
  (multiple-value-bind (data err) (%tube-json-request "GET" "/api/subscriptions" :timeout 15)
    (if err
        (values nil err)
        (values (let ((vec (json:json-field data "channels")))
                  (when (typep vec 'sequence)
                    (loop for i below (length vec)
                          for ch = (%decode-channel (elt vec i))
                          when ch collect ch)))
                nil))))

(defun tube-subscribe (channel-input)
  "Subscribe to CHANNEL-INPUT (@handle, UC... ID, or URL). Returns (VALUES CHANNEL ERROR-STRING)."
  (let ((body (json:encode-json (json:json-object "channel" channel-input "poll" (json:json-bool t)))))
    (multiple-value-bind (data err) (%tube-json-request "POST" "/api/subscriptions" :body body :timeout 35)
      (if err
          (values nil err)
          (values (%decode-channel (json:json-field data "channel")) nil)))))

(defun tube-unsubscribe (channel-id)
  "Unsubscribe from CHANNEL-ID. Returns (VALUES REMOVED-P ERROR-STRING)."
  (multiple-value-bind (data err)
      (%tube-json-request "DELETE" (format nil "/api/subscriptions/~A" (%url-encode channel-id)) :timeout 15)
    (if err
        (values nil err)
        (values (not (null (json:json-truthy-p (json:json-field data "removed")))) nil))))

(defun tube-sync-youtube-subscriptions (&key (poll t))
  "Pull the authenticated YouTube account's subscriptions into local RSS tracking.
Returns (VALUES SYNCED-COUNT ERROR-STRING)."
  (let ((body (json:encode-json (json:json-object "poll" (json:json-bool poll)))))
    (multiple-value-bind (data err)
        (%tube-json-request "POST" "/api/subscriptions/sync-youtube" :body body :timeout 120)
      (if err
          (values 0 err)
          (values (or (json:json-field data "synced") 0) nil)))))

(defun tube-refresh-feed (&key channel-id force)
  "Trigger an immediate Atom RSS refresh on generix-tube. Returns (VALUES INGESTED-COUNT ERROR-STRING)."
  (let ((path (format nil "/api/feed/refresh?force=~:[0~;1~]~@[&channel_id=~A~]"
                      force (when channel-id (%url-encode channel-id)))))
    (multiple-value-bind (data err) (%tube-json-request "POST" path :body "{}" :timeout 60)
      (if err
          (values 0 err)
          (values (or (json:json-field data "videos_ingested") 0) nil)))))

(defun tube-fetch-queue ()
  "Fetch the persistent Generix playback queue. Returns (VALUES VIDEOS ERROR-STRING)."
  (multiple-value-bind (data err) (%tube-json-request "GET" "/api/queue" :timeout 15)
    (if err
        (values nil err)
        (values (%decode-video-list data "queue") nil))))

(defun tube-queue-add (video-id-or-url &key (note "") front)
  "Add VIDEO-ID-OR-URL to the persistent queue. Returns (VALUES T ERROR-STRING)."
  (let ((body (json:encode-json (json:json-object "video" video-id-or-url
                                                  "note" note
                                                  "front" (json:json-bool front)))))
    (multiple-value-bind (data err) (%tube-json-request "POST" "/api/queue" :body body :timeout 30)
      (declare (ignore data))
      (if err (values nil err) (values t nil)))))

(defun tube-queue-remove (video-id)
  "Remove VIDEO-ID from the persistent queue. Returns (VALUES REMOVED-P ERROR-STRING)."
  (multiple-value-bind (data err)
      (%tube-json-request "DELETE" (format nil "/api/queue/~A" (%url-encode video-id)) :timeout 15)
    (if err
        (values nil err)
        (values (not (null (json:json-truthy-p (json:json-field data "removed")))) nil))))

(defun tube-fetch-history (&key (limit 50))
  "Fetch recently watched videos with saved resume positions. Returns (VALUES VIDEOS ERROR-STRING)."
  (multiple-value-bind (data err)
      (%tube-json-request "GET" (format nil "/api/history?limit=~D" limit) :timeout 15)
    (if err
        (values nil err)
        (values (%decode-video-list data "history") nil))))

(defun tube-fetch-playlist (&key (playlist "WL") (limit 50))
  "Fetch a YouTube playlist (default Watch Later 'WL') using Premium cookies.
Returns (VALUES VIDEOS TITLE ERROR-STRING)."
  (let ((path (format nil "/api/playlist?id=~A&limit=~D&cookies=1" (%url-encode playlist) limit)))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 60)
      (if err
          (values nil "" err)
          (values (%decode-video-list data "videos")
                  (%str (json:json-field data "title") playlist)
                  nil)))))

(defun tube-resolve-video (video-id-or-url &key force)
  "Resolve playback presets, chapters, subtitles, and Premium streams for VIDEO-ID-OR-URL.
Returns (VALUES TUBE-RESOLVED-STREAM ERROR-STRING)."
  (let ((body (json:encode-json (json:json-object "video" video-id-or-url
                                                  "force" (json:json-bool force)))))
    (multiple-value-bind (data err) (%tube-json-request "POST" "/api/resolve" :body body :timeout 65)
      (if err
          (values nil err)
          (values (%decode-resolved-stream data) nil)))))

(defun tube-fetch-transcript (video-id &key (lang "en") force)
  "Fetch timestamped caption cues for VIDEO-ID. Returns (VALUES CUES LANG ERROR-STRING)."
  (let ((path (format nil "/api/transcript/~A?lang=~A&force=~:[0~;1~]"
                      (%url-encode video-id) (%url-encode lang) force)))
    (multiple-value-bind (data err) (%tube-json-request "GET" path :timeout 45)
      (if err
          (values nil lang err)
          (let* ((vec (json:json-field data "cues"))
                 (cues (when (typep vec 'sequence)
                         (loop for i below (length vec)
                               for c = (elt vec i)
                               when (hash-table-p c)
                                 collect (make-tube-transcript-cue
                                          :start-sec (%float-or-zero (json:json-field c "start_sec"))
                                          :end-sec (%float-or-zero (json:json-field c "end_sec"))
                                          :text (%str (json:json-field c "text")))))))
            (values cues (%str (json:json-field data "lang") lang) nil))))))

(defun %tube-subtitle-cache-path (video-id lang)
  (let* ((safe-vid (substitute-if-not #\_ (lambda (ch) (or (alphanumericp ch) (char= ch #\-) (char= ch #\_)))
                                      (or video-id "unknown")))
         (safe-lang (substitute-if-not #\_ (lambda (ch) (or (alphanumericp ch) (char= ch #\-) (char= ch #\_)))
                                       (or lang "en")))
         (base (or (and *tube-thumbnail-cache-dir*
                        (merge-pathnames "subs/" (uiop:ensure-directory-pathname *tube-thumbnail-cache-dir*)))
                   (merge-pathnames "generix/generix-tube/subs/"
                                    (uiop:ensure-directory-pathname
                                     (or (uiop:getenvp "XDG_CACHE_HOME")
                                         (merge-pathnames ".cache/" (user-homedir-pathname))))))))
    (ensure-directories-exist base)
    (merge-pathnames (format nil "~A-~A.vtt" safe-vid safe-lang) base)))

(defun tube-fetch-subtitle-vtt (video-id &key (lang "en") force)
  "Fetch clean deduplicated WebVTT captions for VIDEO-ID from /api/subtitles/<id>.vtt
and cache them to a local .vtt file. Returns (VALUES LOCAL-PATH-STRING ERROR-STRING)."
  (let* ((eff-lang (if (and (stringp lang) (plusp (length lang))) lang "en"))
         (dest (%tube-subtitle-cache-path video-id eff-lang)))
    (when (and (not force) (probe-file dest))
      (return-from tube-fetch-subtitle-vtt (values (namestring dest) nil)))
    (let ((path (format nil "/api/subtitles/~A.vtt?lang=~A~:[~;&force=1~]"
                        (%url-encode video-id) (%url-encode eff-lang) force)))
      (multiple-value-bind (code body err)
          (%tube-http-request "GET" path :timeout 60)
        (cond
          (err (values nil err))
          ((and code (<= 200 code 299) (stringp body) (search "WEBVTT" body))
           (let ((tmp (make-pathname :type "vtt.tmp" :defaults dest)))
             (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string body out))
             (rename-file tmp dest)
             (values (namestring dest) nil)))
          (t
           (values nil (format nil "No captions available (HTTP ~A)" (or code "?")))))))))

(defun tube-update-watch-state (video-id &key (watched nil watched-supplied-p) position-sec duration-sec)
  "Sync watched flag and/or resume position for VIDEO-ID back to generix-tube.
Returns (VALUES T ERROR-STRING)."
  (let ((pairs (list "video" video-id)))
    (when watched-supplied-p
      (setf pairs (append pairs (list "watched" (json:json-bool watched)))))
    (when (numberp position-sec)
      (setf pairs (append pairs (list "position_sec" (float position-sec 1.0d0)))))
    (when (numberp duration-sec)
      (setf pairs (append pairs (list "duration_sec" (float duration-sec 1.0d0)))))
    (let ((body (json:encode-json (apply #'json:json-object pairs))))
      (multiple-value-bind (data err) (%tube-json-request "POST" "/api/watch" :body body :timeout 15)
        (declare (ignore data))
        (if err (values nil err) (values t nil))))))

(defun tube-trigger-ytdlp-update (&key (channel "stable"))
  "Trigger an on-demand yt-dlp upgrade on generix-tube. Returns (VALUES VERSION UPDATED-P ERROR-STRING)."
  (let ((body (json:encode-json (json:json-object "channel" channel))))
    (multiple-value-bind (data err)
        (%tube-json-request "POST" "/api/admin/update-ytdlp" :body body :timeout 180)
      (if err
          (values nil nil err)
          (values (%str (json:json-field data "version"))
                  (not (null (json:json-truthy-p (json:json-field data "updated"))))
                  (let ((uerr (%str (json:json-field data "error"))))
                    (when (plusp (length uerr)) uerr)))))))

(defun tube-fetch-thumbnail-png (video-id &key (width 320))
  "Fetch and locally cache the resized PNG thumbnail for VIDEO-ID.
Returns (VALUES GENERIX-IMAGE LOCAL-PATH ERROR-STRING)."
  (let ((cache-path (tube-thumbnail-cache-path video-id width)))
    (when (probe-file cache-path)
      (let ((img (ignore-errors (img:decode-png-octets (%read-file-octets cache-path)))))
        (when img
          (return-from tube-fetch-thumbnail-png (values img cache-path nil)))))
    (let ((path (format nil "/api/thumbnails/~A.png?w=~D" (%url-encode video-id) width)))
      (multiple-value-bind (status octets err)
          (%tube-http-request "GET" path :binary-p t :timeout 15)
        (declare (ignore status))
        (if (or err (null octets) (< (length octets) 8))
            (values nil nil (or err "Empty thumbnail response"))
            (let ((decoded (ignore-errors (img:decode-png-octets octets))))
              (if (null decoded)
                  (values nil nil "Invalid PNG thumbnail")
                  (progn
                    (ignore-errors
                      (ensure-directories-exist cache-path)
                      (with-open-file (out cache-path :direction :output :if-exists :supersede
                                           :element-type '(unsigned-byte 8))
                        (write-sequence octets out)))
                    (values decoded cache-path nil)))))))))
