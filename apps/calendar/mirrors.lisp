;;;; Read-only remote RFC 5545 .ics mirror client for Generix Calendar.
;;;;
;;;; Fetches normalized remote .ics feeds (such as cal-mirror over LAN/Tailscale)
;;;; asynchronously via curl + generix.async, stores atomic offline caches under
;;;; <calendar-directory>/mirrors/<id>.ics, and keeps steady-state idle cost at 0 B.

(in-package #:generix.calendar)

;;; ---------------------------------------------------------------------------
;;; 1. Mirror Configuration & Settings
;;; ---------------------------------------------------------------------------

(defstruct (calendar-mirror (:constructor %make-calendar-mirror)
                            (:conc-name mirror-))
  "Configuration for one read-only remote .ics calendar mirror."
  (id "" :type string)
  (name "" :type string)
  (url "" :type string)
  (token-file nil)
  (ca-cert nil)
  (poll-seconds 300 :type fixnum))

(setf (documentation 'mirror-id 'function) "Return the short filesystem-safe identifier of a CALENDAR-MIRROR."
      (documentation 'mirror-name 'function) "Return the display name of a CALENDAR-MIRROR."
      (documentation 'mirror-url 'function) "Return the HTTP/HTTPS feed URL of a CALENDAR-MIRROR."
      (documentation 'mirror-token-file 'function) "Return the optional bearer-token file path for a CALENDAR-MIRROR."
      (documentation 'mirror-ca-cert 'function) "Return the optional CA certificate path for a CALENDAR-MIRROR."
      (documentation 'mirror-poll-seconds 'function) "Return the background poll interval in seconds for a CALENDAR-MIRROR.")

(defun %safe-mirror-id-p (id)
  (and (stringp id)
       (<= 1 (length id) 64)
       (alphanumericp (char id 0))
       (every (lambda (ch) (or (alphanumericp ch) (member ch '(#\- #\_ #\.)))) id)))

(defun make-calendar-mirror (id url &key name token-file ca-cert (poll-seconds 300))
  "Construct a validated CALENDAR-MIRROR descriptor."
  (let ((clean-id (string-trim '(#\Space #\Tab) (or id "")))
        (clean-url (string-trim '(#\Space #\Tab) (or url ""))))
    (unless (%safe-mirror-id-p clean-id)
      (error "Invalid calendar mirror id: ~S" id))
    (unless (or (uiop:string-prefix-p "https://" clean-url)
                (uiop:string-prefix-p "http://" clean-url))
      (error "Calendar mirror URL must start with http:// or https://"))
    (%make-calendar-mirror
     :id clean-id
     :name (if (and (stringp name) (plusp (length name))) name clean-id)
     :url clean-url
     :token-file token-file
     :ca-cert ca-cert
     :poll-seconds (max 30 (if (integerp poll-seconds) poll-seconds 300)))))

(defvar *calendar-mirrors* nil
  "Optional dynamic/test override list of CALENDAR-MIRROR specs.
When NIL, uses the :CALENDAR-MIRRORS setting.")

(defvar *calendar-mirror-fetch-fn* nil
  "Optional test hook (MIRROR ETAG) -> (VALUES STATUS-CODE BODY-STRING NEW-ETAG ERROR-STRING).
When NIL, fetches over HTTP/HTTPS via bounded curl.")

(define-setting :calendar-mirrors (or null list simple-vector) nil
  "Read-only remote .ics calendar mirrors. Each entry is a vector #(ID URL NAME TOKEN-FILE CA-CERT POLL-SECONDS) or plist (:id ... :url ...).")

(define-setting :calendar-mirror-ca-cert (or null string pathname) nil
  "Optional default CA certificate path for HTTPS calendar mirrors (auto-detects local watson-lan CA when NIL).")

(defun %coerce-mirror-spec (spec)
  (cond
    ((typep spec 'calendar-mirror) spec)
    ((and (vectorp spec) (>= (length spec) 2))
     (make-calendar-mirror (aref spec 0) (aref spec 1)
                           :name (and (> (length spec) 2) (aref spec 2))
                           :token-file (and (> (length spec) 3) (aref spec 3))
                           :ca-cert (and (> (length spec) 4) (aref spec 4))
                           :poll-seconds (or (and (> (length spec) 5) (aref spec 5)) 300)))
    ((and (consp spec) (keywordp (first spec)))
     (make-calendar-mirror (getf spec :id) (getf spec :url)
                           :name (getf spec :name)
                           :token-file (getf spec :token-file)
                           :ca-cert (getf spec :ca-cert)
                           :poll-seconds (or (getf spec :poll-seconds) 300)))
    (t nil)))

(defun configured-calendar-mirrors ()
  "Return the active list of validated CALENDAR-MIRROR structs."
  (let ((raw (or *calendar-mirrors* (setting-value :calendar-mirrors))))
    (when (and raw (or (listp raw) (vectorp raw)))
      (loop for spec in (coerce raw 'list)
            for m = (ignore-errors (%coerce-mirror-spec spec))
            when m collect m))))

(defun %expand-user-path (p)
  (when (and p (or (pathnamep p) (and (stringp p) (plusp (length p)))))
    (let ((s (if (pathnamep p) (namestring p) p)))
      (if (uiop:string-prefix-p "~/" s)
          (merge-pathnames (subseq s 2) (user-homedir-pathname))
          (pathname s)))))

(defun %resolve-mirror-ca-cert (mirror)
  (let ((explicit (or (mirror-ca-cert mirror) (setting-value :calendar-mirror-ca-cert))))
    (cond
      (explicit
       (let ((p (%expand-user-path explicit)))
         (when (and p (probe-file p)) (namestring (truename p)))))
      ((search ".watson.lan" (mirror-url mirror) :test #'char-equal)
       (loop for candidate in (list #P"/etc/lilac/watson-lan-caddy-ca.crt"
                                    (merge-pathnames ".config/lilac/watson-lan-caddy-ca.crt"
                                                     (user-homedir-pathname)))
             when (probe-file candidate)
               return (namestring (truename candidate))))
      (t nil))))

(defun %read-mirror-token (mirror)
  "Read bearer token from MIRROR's token-file without retaining it in long-lived slots."
  (let ((p (%expand-user-path (mirror-token-file mirror))))
    (when (and p (probe-file p))
      (let ((raw (string-trim '(#\Space #\Tab #\Return #\Newline)
                              (uiop:read-file-string p :external-format :utf-8))))
        (when (plusp (length raw))
          raw)))))

(defun calendar-mirror-cache-path (mirror-or-id &key (directory (resolve-calendar-directory)))
  "Return the local read-only cache path <DIRECTORY>/mirrors/<id>.ics for MIRROR-OR-ID."
  (let ((id (if (typep mirror-or-id 'calendar-mirror) (mirror-id mirror-or-id) mirror-or-id)))
    (unless (%safe-mirror-id-p id)
      (error "Invalid calendar mirror id: ~S" id))
    (merge-pathnames (format nil "~A.ics" id) (resolve-calendar-mirrors-directory directory))))

(defun %mirror-etag-path (id directory)
  (merge-pathnames (format nil ".~A.etag" id) (resolve-calendar-mirrors-directory directory)))

(defun %read-cached-etag (id directory)
  (let ((p (%mirror-etag-path id directory)))
    (when (probe-file p)
      (let ((s (string-trim '(#\Space #\Tab #\Return #\Newline)
                            (uiop:read-file-string p :external-format :utf-8))))
        (when (plusp (length s)) s)))))

(defun %write-cached-etag (id directory etag)
  (when (and (stringp etag) (plusp (length etag)))
    (%write-ics-content-atomic (%mirror-etag-path id directory)
                               (concatenate 'string etag (string #\Newline)))))

;;; ---------------------------------------------------------------------------
;;; 2. Secret-Safe Bounded HTTP Fetch (curl --config -)
;;; ---------------------------------------------------------------------------

(defun %curl-escape-config-value (s)
  (with-output-to-string (out)
    (loop for ch across s do
      (case ch
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        ((#\Return #\Newline) nil)
        (t (write-char ch out))))))

(defun %extract-etag-header (header-text)
  (when (stringp header-text)
    (let ((found nil))
      (with-input-from-string (in header-text)
        (loop for line = (read-line in nil nil)
              while line
              for trimmed = (string-trim '(#\Return #\Space #\Tab) line) do
                (when (and (> (length trimmed) 5)
                           (string-equal "etag:" (subseq trimmed 0 5)))
                  (setf found (string-trim '(#\Space #\Tab) (subseq trimmed 5))))))
      found)))

(defun %curl-fetch-mirror (mirror etag directory)
  "Fetch MIRROR via bounded curl, keeping URL and bearer token strictly on stdin."
  (let* ((mirrors-dir (ensure-directories-exist (resolve-calendar-mirrors-directory directory)))
         (seq (incf *atomic-write-seq*))
         (hdr-tmp (merge-pathnames (format nil ".hdr-~D-~D.tmp" (get-internal-real-time) seq) mirrors-dir))
         (body-tmp (merge-pathnames (format nil ".body-~D-~D.tmp" (get-internal-real-time) seq) mirrors-dir))
         (token (%read-mirror-token mirror))
         (ca-cert (%resolve-mirror-ca-cert mirror)))
    (unwind-protect
         (let* ((cfg (with-output-to-string (out)
                       (format out "url = \"~A\"~%" (%curl-escape-config-value (mirror-url mirror)))
                       (when token
                         (format out "header = \"Authorization: Bearer ~A\"~%"
                                 (%curl-escape-config-value token)))
                       (when (and etag (plusp (length etag)))
                         (format out "header = \"If-None-Match: ~A\"~%"
                                 (%curl-escape-config-value etag)))
                       (when ca-cert
                         (format out "cacert = \"~A\"~%" (%curl-escape-config-value ca-cert)))))
                (argv (list "curl" "-q" "--silent" "--show-error" "--globoff"
                            "--proto" "=http,https"
                            "--connect-timeout" "8" "--max-time" "20"
                            "--dump-header" (namestring hdr-tmp)
                            "--output" (namestring body-tmp)
                            "--write-out" "%{http_code}"
                            "--config" "-")))
           (unwind-protect
                (multiple-value-bind (stdout stderr code)
                    (generix.async:run-bounded-command argv :timeout 25 :input cfg)
                  (let ((http-code (or (parse-integer (string-trim '(#\Space #\Tab #\Return #\Newline) stdout)
                                                      :junk-allowed t)
                                       0))
                        (new-etag (when (probe-file hdr-tmp)
                                    (%extract-etag-header
                                     (uiop:read-file-string hdr-tmp :external-format :utf-8)))))
                    (cond
                      ((and (zerop code) (= http-code 304))
                       (values 304 nil (or new-etag etag) nil))
                      ((and (zerop code) (= http-code 200) (probe-file body-tmp))
                       (values 200
                               (uiop:read-file-string body-tmp :external-format :utf-8)
                               new-etag
                               nil))
                      ((plusp http-code)
                       (values http-code nil nil (format nil "HTTP ~D" http-code)))
                      (t
                       (values 0 nil nil
                               (if (plusp (length stderr))
                                   (format nil "network error (exit ~D)" code)
                                   (format nil "fetch failed (exit ~D)" code)))))))
             (fill cfg #\Nul)))
      (when token (fill token #\Nul))
      (when (probe-file hdr-tmp) (ignore-errors (delete-file hdr-tmp)))
      (when (probe-file body-tmp) (ignore-errors (delete-file body-tmp))))))

;;; ---------------------------------------------------------------------------
;;; 3. Sync State, Synchronous & Async Mirror Refresh
;;; ---------------------------------------------------------------------------

(defvar *mirror-sync-channel* (generix.async:make-async-channel)
  "Lock-free channel delivering background mirror sync results to the UI loop at 0 B idle.")

(defvar *mirror-sync-in-flight-p* nil
  "True while a background calendar mirror sync worker thread is running.")

(defvar *mirror-last-sync-ut* 0
  "Universal time of the last successful mirror sync check (0 if never synced).")

(defvar *mirror-last-error* nil
  "Sanitized summary of the most recent mirror sync error, or NIL.")

(defvar *mirror-last-sync-label* ""
  "Pre-formatted ASCII status fragment for mirror sync state.")

(defun %format-hhmm-local (ut)
  (multiple-value-bind (sec min hr) (decode-universal-time ut)
    (declare (ignore sec))
    (format nil "~2,'0D:~2,'0D" hr min)))

(defun calendar-mirror-status-summary ()
  "Return a short ASCII status string for configured mirrors, or NIL if none configured."
  (when (plusp (length *mirror-last-sync-label*))
    *mirror-last-sync-label*))

(defun %update-mirror-status-label (ok-count err-msg)
  (cond
    (err-msg
     (setf *mirror-last-error* err-msg
           *mirror-last-sync-label*
           (if (plusp *mirror-last-sync-ut*)
               (format nil "Mirrors: cached (~A)" err-msg)
               (format nil "Mirrors: ~A" err-msg))))
    ((plusp ok-count)
     (let ((now (get-universal-time)))
       (setf *mirror-last-sync-ut* now
             *mirror-last-error* nil
             *mirror-last-sync-label*
             (format nil "Mirrors: synced ~A" (%format-hhmm-local now)))))
    (t
     (setf *mirror-last-sync-label* ""))))

(defun fetch-calendar-mirror (mirror &key (directory (resolve-calendar-directory)))
  "Fetch MIRROR and atomically update its local read-only cache under DIRECTORY/mirrors/.
Return (VALUES STATUS CHANGED-P ERROR-STRING) where STATUS is :UPDATED, :UNCHANGED, or :ERROR."
  (let* ((id (mirror-id mirror))
         (cache-path (calendar-mirror-cache-path mirror :directory directory))
         (etag (and (probe-file cache-path) (%read-cached-etag id directory))))
    (multiple-value-bind (code body new-etag err)
        (if *calendar-mirror-fetch-fn*
            (funcall *calendar-mirror-fetch-fn* mirror etag)
            (%curl-fetch-mirror mirror etag directory))
      (cond
        ((= code 304)
         (when new-etag (%write-cached-etag id directory new-etag))
         (values :unchanged nil nil))
        ((and (= code 200) (stringp body) (search "BEGIN:VCALENDAR" body :test #'char-equal))
         (%write-ics-content-atomic cache-path body)
         (when new-etag (%write-cached-etag id directory new-etag))
         (values :updated t nil))
        ((= code 200)
         (values :error nil "invalid .ics payload"))
        (t
         (values :error nil (or err (format nil "HTTP ~D" code))))))))

(defun %run-sync-all-mirrors (mirrors directory)
  (let ((ok-count 0)
        (changed-p nil)
        (first-err nil))
    (dolist (m mirrors)
      (multiple-value-bind (status changed err)
          (handler-case (fetch-calendar-mirror m :directory directory)
            (error (e) (values :error nil (princ-to-string e))))
        (if (eq status :error)
            (unless first-err (setf first-err (or err "sync failed")))
            (progn
              (incf ok-count)
              (when changed (setf changed-p t))))))
    (values ok-count changed-p first-err)))

(defun sync-calendar-mirrors (&key (async nil) (directory (resolve-calendar-directory)))
  "Synchronize all configured read-only remote .ics calendar mirrors.
When ASYNC is true, runs on a worker thread and posts the result to the calendar poller channel."
  (let ((mirrors (configured-calendar-mirrors)))
    (unless mirrors
      (setf *mirror-last-sync-label* "")
      (return-from sync-calendar-mirrors nil))
    (if async
        (if *mirror-sync-in-flight-p*
            :in-flight
            (progn
              (setf *mirror-sync-in-flight-p* t)
              (let ((fetch-fn *calendar-mirror-fetch-fn*))
                (generix.async:submit-async-job
                 (lambda ()
                   (let ((*calendar-mirror-fetch-fn* fetch-fn))
                     (%run-sync-all-mirrors mirrors directory)))
                 :name "Generix calendar mirror sync"
                 :channel *mirror-sync-channel*
                 :timeout 60))
              :started))
        (multiple-value-bind (ok-count changed-p first-err)
            (%run-sync-all-mirrors mirrors directory)
          (%update-mirror-status-label ok-count first-err)
          (values ok-count changed-p first-err)))))

(defun %calendar-mirror-poll-due-p (ut)
  (let ((mirrors (configured-calendar-mirrors)))
    (when mirrors
      (let ((min-interval (reduce #'min mirrors :key #'mirror-poll-seconds :initial-value 300)))
        (>= (- ut *mirror-last-sync-ut*) min-interval)))))
