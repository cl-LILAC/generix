;;;; Read-only Switchyard views. The worker returns data, never UI nodes.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defpackage #:generix.switchyard-app
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel))
  (:shadowing-import-from #:generix.json #:json-field)
  (:export #:open-switchyard #:open-switchyard-desk #:make-switchyard-workbench-view
           #:switchyard-workbench-badge #:switchyard-workbench-poll #:switchyard-desk-app
           #:refresh-switchyard #:*switchyard-source*
           #:*switchyard-open-url-fn* #:default-open-artifact-url
           #:*switchyard-browser-command* #:*switchyard-spawn-fn*
           #:open-artifact-url #:copy-artifact-url #:open-switchyard-artifact
           #:sy-host #:sy-lease #:sy-job #:sy-artifact #:sy-id #:sy-name
           #:sy-artifact-url #:sy-artifact-download-url #:sy-artifact-content-type
           #:sy-artifact-filename #:sy-artifact-notes))
(in-package #:generix.switchyard-app)

(defclass sy-record ()
  ((id :initarg :id :reader sy-id) (name :initarg :name :initform "" :accessor sy-name)
   (details :initform nil :accessor details)))
(defclass sy-host (sy-record) ())
(defclass sy-lease (sy-record) ())
(defclass sy-job (sy-record) ())
(defclass sy-artifact (sy-record)
  ((url :initarg :url :initform nil :accessor sy-artifact-url)
   (download-url :initarg :download-url :initform nil :accessor sy-artifact-download-url)
   (content-type :initarg :content-type :initform nil :accessor sy-artifact-content-type)
   (filename :initarg :filename :initform nil :accessor sy-artifact-filename)
   (notes :initarg :notes :initform nil :accessor sy-artifact-notes)))
(define-presentation-type sy-host (presentation-object) "Registered host, pool member or Android device.")
(define-presentation-type sy-lease (presentation-object) "Switchyard device ledger entry.")
(define-presentation-type sy-job (presentation-object) "Switchyard compute queue ticket.")
(define-presentation-type sy-artifact (presentation-object) "Switchyard artifact metadata.")
(defmethod present-object ((r sy-record)) (values (class-name (class-of r)) (sy-name r)))
(defmethod inspect-object ((r sy-record) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (cons (format nil "~A   ~A" (sy-id r) (sy-name r))
          (loop for (topic . fields) in (details r) append
            (cons (string-capitalize topic)
                  (loop for (label . value) in fields collect (format nil "~A   ~A" label value)))))))

(defmethod inspect-object ((r sy-artifact) (body generix.apps::item-list))
  (let* ((url (sy-artifact-url r))
         (dl-url (sy-artifact-download-url r))
         (ct (sy-artifact-content-type r))
         (notes (sy-artifact-notes r))
         (have-url nil) (have-dl nil) (have-ct nil) (have-notes nil)
         (rows (list (format nil "~A   ~A" (sy-id r) (sy-name r)))))
    (when url
      (setf rows (nconc rows (list (generix.apps::item "[OPEN URL]" r 'sy-artifact 'open-switchyard-artifact)))))
    (dolist (section (details r))
      (destructuring-bind (topic . fields) section
        (setf rows (nconc rows (list (string-capitalize topic))))
        (dolist (pair fields)
          (let ((label (car pair)) (value (cdr pair)))
            (cond ((string= label "URL") (setf have-url t))
                  ((string= label "Download") (setf have-dl t))
                  ((string= label "Content-Type") (setf have-ct t))
                  ((string= label "Notes") (setf have-notes t)))
            (setf rows (nconc rows (list (format nil "~A   ~A" label value))))))))
    (when (and ct (not have-ct))
      (setf rows (nconc rows (list (format nil "Content-Type   ~A" ct)))))
    (when (and url (not have-url))
      (setf rows (nconc rows (list (format nil "URL   ~A" url)))))
    (when (and dl-url (not have-dl))
      (setf rows (nconc rows (list (format nil "Download   ~A" dl-url)))))
    (when (and notes (not have-notes))
      (setf rows (nconc rows (list (format nil "Notes   ~A" notes)))))
    (generix.apps::show-rows body rows)))

(defun %safe-http-url-p (url)
  "Return T when URL is a safe http:// or https:// URL without control chars or whitespace."
  (and (stringp url)
       (<= 8 (length url) 2048)
       (let ((prefix-len (cond ((uiop:string-prefix-p "https://" url) 8)
                               ((uiop:string-prefix-p "http://" url) 7)
                               (t nil))))
         (and prefix-len
              (> (length url) prefix-len)
              (every (lambda (ch)
                       (let ((code (char-code ch)))
                         (and (> code 32) (/= code 127) (/= code #x00a0))))
                     url)))))

(defun %validate-http-url (raw)
  (when (%safe-http-url-p raw) raw))

(defun %non-empty-string (v)
  (when (and (stringp v) (plusp (length v))) v))

(defun %truncate-url (url &optional (max-len 64))
  (cond ((not (stringp url)) "")
        ((<= (length url) max-len) url)
        (t (concatenate 'string (subseq url 0 (max 1 (1- max-len))) "…"))))

(defvar *switchyard-open-url-fn* 'default-open-artifact-url
  "Function of one validated HTTP(S) URL string used to open Switchyard artifacts.")
(defvar *switchyard-browser-command* nil
  "Optional explicit browser command override (e.g. \"nyxt\" or \"firefox\") for Switchyard artifact links.")
(defvar *switchyard-path-env* nil
  "Optional override for $PATH used by %FIND-EXECUTABLE-ON-PATH (NIL reads POSIX PATH).")
(defvar *switchyard-browser-env* :env
  "Optional override for $BROWSER used by %RESOLVE-BROWSER-ARGV (:ENV reads POSIX BROWSER).")
(defvar *last-copied-artifact-url* nil
  "Most recent artifact URL accepted by the clipboard.")

(defun %socket-exists-p (path)
  "Return T when PATH names an existing Unix domain socket (probe-file can fail on sockets in SBCL)."
  (let ((p (cond ((and (stringp path) (plusp (length path))) path)
                 ((pathnamep path) (namestring path))
                 (t nil))))
    (when p
      (handler-case
          (let ((st (sb-posix:stat p)))
            (not (null (sb-posix:s-issock (sb-posix:stat-mode st)))))
        (error () nil)))))

(defun %firefox-bridge-reachable-p ()
  "Return T when generix.firefox-bridge is loaded and either connected or its Unix socket exists."
  (let ((pkg (find-package :generix.firefox-bridge)))
    (when pkg
      (let ((conn-fn (find-symbol "FIREFOX-CONNECTED-P" pkg))
            (ep-fn (find-symbol "ENDPOINT" pkg)))
        (or (and conn-fn (fboundp conn-fn)
                 (ignore-errors (funcall conn-fn)))
            (and ep-fn (fboundp ep-fn)
                 (let ((ep (ignore-errors (funcall ep-fn))))
                   (and (stringp ep) (%socket-exists-p ep)))))))))

(defun %focus-firefox-surface ()
  "Best-effort focus of any mapped Firefox surface in the active Generix session."
  (let* ((pkg (find-package :generix.firefox-bridge))
         (focus-fn (and pkg (find-symbol "FOCUS-FIREFOX-WINDOW" pkg))))
    (when (and focus-fn (fboundp focus-fn))
      (ignore-errors (funcall focus-fn)))))

(defun %nyxt-bridge-reachable-p ()
  "Return T when generix.nyxt-bridge is loaded and either connected or its Unix socket exists."
  (let ((pkg (find-package :generix.nyxt-bridge)))
    (when pkg
      (let ((conn-fn (find-symbol "NYXT-CONNECTED-P" pkg))
            (ep-fn (find-symbol "ENDPOINT" pkg)))
        (or (and conn-fn (fboundp conn-fn)
                 (ignore-errors (funcall conn-fn)))
            (and ep-fn (fboundp ep-fn)
                 (let ((ep (ignore-errors (funcall ep-fn))))
                   (and (stringp ep)
                        (not (uiop:string-suffix-p ep "/nyxt/nyxt.socket"))
                        (%socket-exists-p ep)))))))))

(defun %focus-nyxt-surface ()
  "Best-effort focus of any mapped Nyxt surface in the active Generix session."
  (let* ((pkg (find-package :generix.nyxt-bridge))
         (focus-fn (and pkg (find-symbol "FOCUS-NYXT-WINDOW" pkg))))
    (when (and focus-fn (fboundp focus-fn))
      (ignore-errors (funcall focus-fn)))))

(defun %executable-file-p (path)
  "Return T when PATH resolves (following symlinks) to an existing regular executable file."
  (and (stringp path)
       (plusp (length path))
       (handler-case
           (let ((st (sb-posix:stat path)))
             (and (sb-posix:s-isreg (sb-posix:stat-mode st))
                  (zerop (sb-posix:access path sb-posix:x-ok))))
         (error () nil))))

(defun %find-executable-on-path (name)
  "Resolve executable NAME against $PATH (or directly when NAME contains '/').
Returns the resolved executable path string when it exists as a regular executable file, else NIL."
  (when (and (stringp name) (plusp (length name)))
    (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) name)))
      (when (plusp (length trimmed))
        (if (find #\/ trimmed)
            (when (%executable-file-p trimmed) trimmed)
            (let* ((path-str (if (stringp *switchyard-path-env*)
                                 *switchyard-path-env*
                                 (or (sb-ext:posix-getenv "PATH") "")))
                   (len (length path-str))
                   (start 0))
              (loop for i from 0 to len do
                (when (or (= i len) (char= (char path-str i) #\:))
                  (let ((dir (subseq path-str start i)))
                    (when (plusp (length dir))
                      (let ((cand (format nil "~A/~A" (string-right-trim "/" dir) trimmed)))
                        (when (%executable-file-p cand)
                          (return-from %find-executable-on-path cand)))))
                  (setf start (1+ i))))
              nil))))))

(defun %first-command-word (str)
  "Extract the leading command token from STR, trimming surrounding whitespace."
  (when (stringp str)
    (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) str))
           (end (position-if (lambda (ch) (member ch '(#\Space #\Tab))) trimmed)))
      (when (plusp (length trimmed))
        (subseq trimmed 0 (or end (length trimmed)))))))

(defun %executable-basename (path)
  (let* ((s (string-right-trim "/" (or path "")))
         (slash (position #\/ s :from-end t)))
    (if slash (subseq s (1+ slash)) s)))

(defun %resolve-browser-argv (url)
  "Resolve an executable browser command argv for URL.
Returns (values argv browser-label) or (values NIL NIL) when no browser is found."
  (flet ((try-cmd (raw &optional extra-args)
           (let* ((word (%first-command-word raw))
                  (resolved (and word (%find-executable-on-path word))))
             (when resolved
               (values (append (list resolved) extra-args (list url))
                       (%executable-basename resolved))))))
    (when (stringp *switchyard-browser-command*)
      (multiple-value-bind (argv label) (try-cmd *switchyard-browser-command*)
        (when argv (return-from %resolve-browser-argv (values argv label)))))
    (let ((browser-env (if (eq *switchyard-browser-env* :env)
                           (sb-ext:posix-getenv "BROWSER")
                           *switchyard-browser-env*)))
      (when (and (stringp browser-env) (plusp (length browser-env)))
        (multiple-value-bind (argv label) (try-cmd browser-env)
          (when argv (return-from %resolve-browser-argv (values argv label))))))
    (multiple-value-bind (argv label) (try-cmd "nyxt")
      (when argv (return-from %resolve-browser-argv (values argv label))))
    (multiple-value-bind (argv label) (try-cmd "xdg-open")
      (when argv (return-from %resolve-browser-argv (values argv label))))
    (multiple-value-bind (argv label) (try-cmd "gio" '("open"))
      (when argv (return-from %resolve-browser-argv (values argv label))))
    (dolist (cand '("firefox" "librewolf" "chromium" "google-chrome" "brave"))
      (multiple-value-bind (argv label) (try-cmd cand)
        (when argv (return-from %resolve-browser-argv (values argv label)))))
    (values nil nil)))

(defun %desktop-launch-env-argv (exec-argv)
  "Wrap EXEC-ARGV with Generix's Wayland/XWayland environment via /usr/bin/env when a session display is active.
Returns (values program args)."
  (let* ((session generix.session:*active-session*)
         (backend (and session (ignore-errors (generix.session:session-backend session))))
         (display-name (or (and session
                                (%non-empty-string (ignore-errors (generix.session::session-display-name session))))
                           (and backend
                                (%non-empty-string (ignore-errors (generix.hal:backend-display-name backend))))))
         (xdisplay-name (or (and backend
                                 (%non-empty-string (ignore-errors (generix.hal:backend-xwayland-display backend))))
                            (%non-empty-string (sb-ext:posix-getenv "DISPLAY"))))
         (pkg (find-package :generix.palette))
         (env-fn (and pkg (find-symbol "BUILD-DESKTOP-ENV-ARGS" pkg))))
    (if (and display-name env-fn (fboundp env-fn))
        (values "/usr/bin/env" (funcall env-fn display-name xdisplay-name exec-argv))
        (values (first exec-argv) (rest exec-argv)))))

(defun %default-spawn-browser (program args)
  (sb-ext:run-program program args
                      :search (not (find #\/ program))
                      :wait nil :input nil :output nil :error nil))

(defvar *switchyard-spawn-fn* '%default-spawn-browser
  "Function of (program args) used by DEFAULT-OPEN-ARTIFACT-URL to launch a browser asynchronously.")

(defun default-open-artifact-url (url)
  "Open validated URL in a live Nyxt bridge when reachable, else launch a browser with Generix's Wayland env.
Returns (values T url via) on success, or (values NIL reason) on failure."
  (unless (%safe-http-url-p url)
    (return-from default-open-artifact-url (values nil "Invalid or unsafe URL")))
  (when (%firefox-bridge-reachable-p)
    (let* ((pkg (find-package :generix.firefox-bridge))
           (open-fn (and pkg (find-symbol "FIREFOX-OPEN-URL" pkg))))
      (when (and open-fn (fboundp open-fn)
                 (ignore-errors (funcall open-fn url)))
        (%focus-firefox-surface)
        (return-from default-open-artifact-url (values t url "Firefox")))))
  (when (%nyxt-bridge-reachable-p)
    (let* ((pkg (find-package :generix.nyxt-bridge))
           (open-fn (and pkg (find-symbol "NYXT-OPEN-URL" pkg))))
      (when (and open-fn (fboundp open-fn)
                 (ignore-errors (funcall open-fn url)))
        (%focus-nyxt-surface)
        (return-from default-open-artifact-url (values t url "Nyxt")))))
  (multiple-value-bind (exec-argv via) (%resolve-browser-argv url)
    (unless exec-argv
      (return-from default-open-artifact-url
        (values nil "No browser found (install nyxt, xdg-open, or set $BROWSER)")))
    (multiple-value-bind (program args) (%desktop-launch-env-argv exec-argv)
      (handler-case
          (progn
            (funcall *switchyard-spawn-fn* program args)
            (values t url (or via (%executable-basename (first exec-argv)))))
        (error (e)
          (values nil (princ-to-string e)))))))

(defun %resolve-artifact-url (target &key download-p)
  (cond
    ((typep target 'sy-artifact)
     (let ((raw (if download-p (sy-artifact-download-url target) (sy-artifact-url target))))
       (cond ((null raw)
              (values nil (if download-p "Artifact has no download URL" "Artifact has no URL")))
             ((%safe-http-url-p raw)
              (values raw nil))
             (t
              (values nil "Invalid or unsafe URL")))))
    ((stringp target)
     (if (%safe-http-url-p target)
         (values target nil)
         (values nil "Invalid or unsafe URL")))
    (t
     (values nil "Missing artifact or URL"))))

(defun open-artifact-url (target &key download-p)
  "Open TARGET (a SY-ARTIFACT or validated HTTP(S) URL string). Returns (values T url via) or (values NIL reason)."
  (multiple-value-bind (url reason) (%resolve-artifact-url target :download-p download-p)
    (unless url
      (return-from open-artifact-url (values nil reason)))
    (handler-case
        (multiple-value-bind (ok detail via) (funcall *switchyard-open-url-fn* url)
          (if ok
              (values t url via)
              (values nil (or detail "Failed to open URL"))))
      (error (e)
        (values nil (princ-to-string e))))))

(defparameter *feeds*
  '((:leases "ledgers" "lease" "list" "--json")
    (:hosts "hosts" "hosts") (:fleet "hosts" "fleet") (:android "devices" "android" "devices")
    (:compute "hosts" "compute" "hosts") (:artifacts "artifacts" "artifact" "list")
    (:jobs "tickets" "compute" "queue")))
(defun cli-source (topic)
  (generix.async:run-bounded-command (cons "switchyard" (cddr (assoc topic *feeds*)))
                                     :timeout 6 :ignore-error-status nil))
(defvar *switchyard-source* 'cli-source
  "Function of a feed keyword returning that list command's JSON text.")
(defvar *desk-windows* nil)
;; Widget callbacks own their controller while the host retains the view.
(defvar *embedded-desks* (make-hash-table :weakness :key))
(defvar *rail-badge* nil)
(defvar *rows* (make-hash-table))
(defvar *errors* (make-hash-table))
(defvar *interned* (make-hash-table :test 'equal :weakness :value))
(defvar *badge* "No data")
(defvar *badge-state* :unknown)
(defvar *next-poll* 0)
(defvar *job* nil)
(defvar *want-desk* nil)
(defstruct fetch full results)

(defun text-value (v)
  (typecase v (null "—") (string v) (number (princ-to-string v)) (otherwise "—")))
(defun lease-state (record)
  (cond ((hash-table-p (json-field record "blocked")) "Blocked")
        ((eq t (json-field (json-field record "current") "suspect")) "Suspect")
        (t (string-capitalize (or (json-field record "state") "unknown")))))

(defun decode-row (topic r)
  ;; Only retain fields used by this desk. In particular host key material,
  ;; deployment configuration and artifact contents do not enter presentations.
  (flet ((f (key) (json-field r key)))
    (multiple-value-bind (type id name fields meta)
        (ecase topic
          (:hosts (values 'sy-host (f "id") (f "name")
                          (list (cons "Host" (f "id")) (cons "Platform" (f "kind"))
                                (cons "Verification" (json-field (f "verification") "state")))))
          (:fleet (values 'sy-host (f "id") (f "name")
                          (list (cons "Hostname" (f "hostname")) (cons "Kind" (f "kind"))
                                (cons "Observation" (json-field (f "observation") "freshness")))))
          (:android (values 'sy-host (f "device_id") (f "name")
                            (list (cons "Model" (f "model")) (cons "Transport" (f "transport_kind"))
                                  (cons "Connection" (if (eq t (f "online")) "Online" "Offline")))))
          (:compute (values 'sy-host (f "host_id") (f "hostname")
                            (list (cons "CPU threads" (f "logical_cpus")) (cons "Usable MiB" (f "usable_ram_mib"))
                                  (cons "Availability" (if (eq t (f "eligible_now")) "Available" "Unavailable")))))
          (:leases (let ((current (or (f "current") (f "switchyard_lease"))))
                     (values 'sy-lease (or (json-field current "lease_id") (f "device")) (f "device")
                             (list (cons "State" (lease-state r)) (cons "Owner" (json-field current "owner"))
                                   (cons "Scope" (json-field current "scope"))))))
          (:jobs (let ((id (or (f "ticket_id") (f "id"))))
                   (values 'sy-job id id
                           (list (cons "State" (or (f "status") (f "state")))
                                 (cons "Owner" (f "owner")) (cons "Scope" (f "scope"))))))
          (:artifacts
           (let* ((url (%validate-http-url (f "url")))
                  (dl-url (%validate-http-url (f "download_url")))
                  (content-type (%non-empty-string (f "content_type")))
                  (filename (%non-empty-string (f "filename")))
                  (notes (%non-empty-string (f "notes"))))
             (values 'sy-artifact (f "id") (f "title")
                     (list (cons "Project" (f "project"))
                           (cons "File" (f "filename"))
                           (cons "Bytes" (f "size_bytes"))
                           (cons "Link" (if url "↗ Open" "—")))
                     (list :url url
                           :download-url dl-url
                           :content-type content-type
                           :filename filename
                           :notes notes)))))
      (unless (and (stringp id) (plusp (length id))) (error "Missing ~A identifier" topic))
      (let ((normalized (loop for (key . val) in fields collect (cons key (text-value val)))))
        (if meta
            (list type id (if (stringp name) name id) normalized meta)
            (list type id (if (stringp name) name id) normalized))))))

(defun fetch-topic (topic source)
  (handler-case
      (let* ((obj (generix.json:parse-json (funcall source topic)))
             (items (generix.json:json-records obj (second (assoc topic *feeds*)))))
        (list topic (loop for item across items collect (decode-row topic item)) nil))
    (error (e) (list topic nil (princ-to-string e)))))

(defun refresh-switchyard (&key (full t))
  "Start one bounded background fetch. Coalesce requests made before it finishes."
  (let ((jobs (and full (plusp (hash-table-count *embedded-desks*)))))
    (cond
      (*job*
       (when (and full (or (not (fetch-full *job*))
                           (and jobs (not (eq :jobs (fetch-full *job*))))))
         (setf *want-desk* t)))
      (t
       (let ((job (make-fetch :full (if jobs :jobs full))) (source *switchyard-source*))
         (setf *job* job)
         (handler-case
             (sb-thread:make-thread
              (lambda ()
                (let ((results (loop for (topic) in *feeds*
                                     when (case topic (:leases t) (:jobs jobs) (t full))
                                       collect (fetch-topic topic source))))
                  (sb-ext:compare-and-swap (fetch-results job) nil results)))
              :name "Switchyard read-only refresh")
           (error (e) (setf *job* nil) (error e)))))))
  nil)

(defun publish-row (topic row)
  (destructuring-bind (type id name fields &optional meta) row
    (let* ((key (list type id))
           (object (or (gethash key *interned*)
                       (setf (gethash key *interned*) (make-instance type :id id)))))
      (when (or (not (eq topic :compute)) (not (slot-boundp object 'name)))
        (setf (sy-name object) name))
      (let ((detail-fields fields))
        (when (typep object 'sy-artifact)
          (let ((url (getf meta :url))
                (dl-url (getf meta :download-url))
                (content-type (getf meta :content-type))
                (filename (getf meta :filename))
                (notes (getf meta :notes)))
            (setf (sy-artifact-url object) url
                  (sy-artifact-download-url object) dl-url
                  (sy-artifact-content-type object) content-type
                  (sy-artifact-filename object) filename
                  (sy-artifact-notes object) notes)
            (setf detail-fields
                  (append (remove "Link" fields :key #'car :test #'string=)
                          (when content-type (list (cons "Content-Type" content-type)))
                          (when url (list (cons "URL" url)))
                          (when dl-url (list (cons "Download" dl-url)))
                          (when notes (list (cons "Notes" notes)))))))
        (let ((section (assoc topic (details object))))
          (if section (setf (cdr section) detail-fields) (push (cons topic detail-fields) (details object)))))
      (list* object name (mapcar #'cdr fields)))))

(defun publish-badge ()
  (let ((rows (gethash :leases *rows*)))
    (cond ((gethash :leases *errors*) (setf *badge-state* :unknown *badge* "Offline"))
          (t (let ((held (count "Held" rows :key #'third :test #'equal))
                   (alerts (count-if (lambda (row) (member (third row) '("Blocked" "Suspect") :test #'equal)) rows)))
               (setf *badge-state* (cond ((plusp alerts) :alert) ((plusp held) :held) (t :free))
                     *badge* (if (plusp alerts) (format nil "~D alert" alerts) (format nil "~D held" held))))))))

(defun switchyard-workbench-badge ()
  "Return the cached lease alert/busy count, or the number of fresh fleet hosts."
  *rail-badge*)

(defun publish-rail-badge ()
  (let* ((leases (unless (gethash :leases *errors*) (gethash :leases *rows*)))
         (busy (count-if (lambda (r) (member (third r) '("Blocked" "Suspect" "Held") :test #'equal)) leases))
         (up (unless (gethash :fleet *errors*)
               (count "fresh" (gethash :fleet *rows*) :key #'fifth :test #'string-equal))))
    (setf *rail-badge* (cond ((plusp busy) (format nil "~D BUSY" busy))
                             ((and up (plusp up)) (format nil "~D UP" up))))))

(defparameter *tab-feeds* '((:hosts :fleet :android) (:leases) (:compute) (:artifacts) (:jobs)))
(defconstant +artifacts-tab-index+ 3)
(defclass desk-filter (ui-text-input) ((app :initarg :app :reader filter-app)))
(defclass switchyard-desk-app (ui-window-app)
  ((tabs :accessor desk-tabs) (filter :accessor desk-filter-input)
   (tables :initform nil :accessor desk-tables)
   (artifact-link-bar :initform nil :accessor desk-artifact-link-bar)
   (artifact-open-btn :initform nil :accessor desk-artifact-open-btn)
   (artifact-download-btn :initform nil :accessor desk-artifact-download-btn)
   (artifact-copy-btn :initform nil :accessor desk-artifact-copy-btn)
   (artifact-inspect-btn :initform nil :accessor desk-artifact-inspect-btn)
   (status :initform (make-instance 'ui-label) :reader desk-status))
  (:default-initargs :title "Switchyard Desk"))

(defun %set-desk-status-text (app text)
  (when (and app (slot-boundp app 'status))
    (setf (ui-label-text (desk-status app)) text)))

(defun %broadcast-desk-status (text)
  (dolist (app *desk-windows*) (%set-desk-status-text app text))
  (maphash (lambda (app present) (declare (ignore present)) (%set-desk-status-text app text))
           *embedded-desks*))

(defun %write-system-clipboard (text)
  (let ((s generix.session:*active-session*))
    (generix.hal:copy-clipboard-text (and s (generix.session:session-backend s)) text)))

(defun copy-artifact-url (artifact &key download-p app)
  "Copy ARTIFACT's validated URL (or download URL) to clipboard and update desk status."
  (multiple-value-bind (url reason) (%resolve-artifact-url artifact :download-p download-p)
    (unless url
      (when app (%set-desk-status-text app reason))
      (return-from copy-artifact-url (values nil reason)))
    (let* ((copied (%write-system-clipboard url))
           (status (if copied "Copied URL" "URL copy failed")))
      (when copied (setf *last-copied-artifact-url* url))
      (if app
          (%set-desk-status-text app status)
          (%broadcast-desk-status status))
      (values copied (if copied url status)))))

(defun open-artifact-in-desk (app artifact &key download-p)
  (multiple-value-bind (ok detail via) (open-artifact-url artifact :download-p download-p)
    (if ok
        (let ((label (if (typep artifact 'sy-artifact)
                         (sy-name artifact)
                         (%truncate-url detail 64))))
          (%set-desk-status-text
           app
           (if (and (stringp via) (plusp (length via)))
               (format nil "Opened ~A via ~A" label via)
               (format nil "Opened ~A" label))))
        (%set-desk-status-text app (or detail "No URL")))
    (values ok detail via)))

(defclass artifact-link-button (ui-button) ()
  (:default-initargs :min-w 80 :weight 1 :font :mono-small))

(defmethod ui-measure ((n artifact-link-button) w h)
  (declare (ignore w h))
  (values (max 80 (ui-min-w n)) (ui-control-height)))

(defclass artifact-table (ui-table)
  ((app :initarg :app :reader artifact-table-app)
   (last-click-obj :initform nil :accessor artifact-table-last-click-obj)
   (last-click-ms :initform 0 :accessor artifact-table-last-click-ms)
   (pending-open-p :initform nil :accessor artifact-table-pending-open-p))
  (:default-initargs :fit-viewport-p t :min-w 240 :column-weights '(3 2 2 1 1)))

(defclass artifact-row (generix.ui::data-row) ())

(defmethod (setf ui-rows) :after (rows (table artifact-table))
  (declare (ignore rows))
  (dolist (row (ui-children table))
    (unless (typep row 'artifact-row)
      (change-class row 'artifact-row))))

(defun artifact-link-col-offset (table width)
  "Return the X offset (relative to row left) of the Link column in TABLE (0 B)."
  (let* ((headers (table-headers table))
         (count (max 1 (length headers)))
         (weights (table-column-weights table))
         (total-wt (generix.ui::table-weights-total weights count))
         (wt-tail (and total-wt weights))
         (used 0))
    (dotimes (i (1- count) used)
      (incf used (if total-wt
                     (max 1 (floor (* width (max 1 (car wt-tail))) total-wt))
                     (max 1 (floor width count))))
      (when wt-tail (setf wt-tail (cdr wt-tail))))))

(defun artifact-point-in-link-col-p (row x)
  (let* ((table (generix.ui::row-owner row))
         (rw (ui-w row))
         (rel-x (- x (ui-x row)))
         (col-x (artifact-link-col-offset table rw)))
    (and (>= rel-x col-x) (< rel-x rw))))

(defmethod ui-pointer-action ((row artifact-row) (button (eql 272)))
  (let ((obj (ui-object row)))
    (if (and (typep obj 'sy-artifact) (sy-artifact-url obj))
        (values :select "Select artifact (click Link, Ctrl+click or double-click to open)")
        (values :select "Select artifact"))))

(defmethod ui-handle-pointer :around ((row artifact-row) phase x y button mods)
  (let ((table (generix.ui::row-owner row)))
    (if (and (typep table 'artifact-table)
             (eq phase :release)
             (= button 272)
             (or (ui-pressed-p row) (eq row generix.ui::*captured-target*))
             (eq row (and (ui-root-of row) (ui-hit-test (ui-root-of row) x y))))
        (let* ((obj (ui-object row))
               (now-ms (floor (* (get-internal-real-time) 1000) internal-time-units-per-second))
               (dbl-p (and (eql obj (artifact-table-last-click-obj table))
                           (< (- now-ms (artifact-table-last-click-ms table)) 400)))
               (ctrl-p (plusp (logand mods #x04)))
               (link-col-p (artifact-point-in-link-col-p row x)))
          (setf (artifact-table-last-click-obj table) (if dbl-p nil obj)
                (artifact-table-last-click-ms table) now-ms
                (artifact-table-pending-open-p table) (or link-col-p ctrl-p dbl-p))
          (unwind-protect (call-next-method)
            (setf (artifact-table-pending-open-p table) nil)))
        (call-next-method))))

(defmethod ui-render ((row artifact-row) c theme root)
  (let* ((table (generix.ui::row-owner row))
         (x (ui-draw-x row root))
         (y (ui-draw-y row root))
         (w (ui-w row))
         (h (ui-h row))
         (selected (eql (ui-value table) (ui-object row)))
         (hovered (eq row (ui-hovered-node root)))
         (cells (generix.ui::row-cells row))
         (obj (ui-object row))
         (has-url (and (typep obj 'sy-artifact) (not (null (sy-artifact-url obj)))))
         (weights (table-column-weights table))
         (count (max 1 (length cells)))
         (total-wt (generix.ui::table-weights-total weights count))
         (used 0)
         (r (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (bg (cond (selected (bevel-ramp-base ar))
                   (hovered (theme-cur-line-bg theme))
                   ((evenp (generix.ui::row-index row)) (theme-well-base theme))
                   (t (theme-gutter-bg theme))))
         (fg (if selected (bevel-ramp-fg ar) (theme-well-fg theme)))
         (link-fg (cond (selected (bevel-ramp-fg ar))
                        (has-url (theme-semantic-fg theme :kw :surface :well))
                        (t (theme-muted-fg theme))))
         (text-y (+ y (max 1 (floor (- h 15) 2)))))
    (if selected
        (paint-bevel c x y w h (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar) :bevel 1)
        (progn
          (canvas-fill-rect c x y w h bg)
          (canvas-fill-rect c x (+ y h -1) w 1 (bevel-ramp-lo r))))
    (loop for cell in cells for i from 0
          for wt-tail = (and total-wt weights) then (cdr wt-tail)
          for cw = (if (= i (1- count))
                       (max 1 (- w used))
                       (if total-wt
                           (max 1 (floor (* w (max 1 (car wt-tail))) total-wt))
                           (max 1 (floor w count))))
          for cx = (+ x used)
          for last-col = (= i (1- count))
          for cell-str = (if (stringp cell) cell (princ-to-string cell))
          for cell-fg = (if last-col link-fg fg)
          do (with-widget-clip (c cx y cw h)
               (canvas-draw-text c cell-str (+ cx 6) text-y cell-fg :font :mono-small)
               (when (and last-col has-url (> cw 14))
                 (let ((ul-w (min (max 0 (- cw 12))
                                  (measure-text cell-str :font :mono-small))))
                   (when (plusp ul-w)
                     (canvas-fill-rect c (+ cx 6) (+ text-y 14) ul-w 1 cell-fg)))))
             (when (and (< i (1- count)) (not selected))
               (canvas-fill-rect c (+ cx cw -1) (+ y 2) 1 (max 0 (- h 4)) (bevel-ramp-lo r)))
             (incf used cw))))

(defun selected-artifact (app)
  (let ((table (fourth (desk-tables app))))
    (and table (typep (ui-value table) 'sy-artifact) (ui-value table))))

(defun sync-artifact-link-bar-visibility (app)
  (when (and (slot-boundp app 'artifact-link-bar) (desk-artifact-link-bar app)
             (slot-boundp app 'tabs) (desk-tabs app))
    (let* ((bar (desk-artifact-link-bar app))
           (show (eql +artifacts-tab-index+ (ui-selected-index (desk-tabs app)))))
      (unless (eq (not (null show)) (not (null (ui-visible-p bar))))
        (setf (ui-visible-p bar) show)))))

(defun update-artifact-link-bar (app)
  (sync-artifact-link-bar-visibility app)
  (when (and (slot-boundp app 'artifact-link-bar) (desk-artifact-link-bar app))
    (let* ((art (selected-artifact app))
           (url (and art (sy-artifact-url art)))
           (dl-url (and art (sy-artifact-download-url art)))
           (copy-url (or url dl-url))
           (open-btn (desk-artifact-open-btn app))
           (dl-btn (desk-artifact-download-btn app))
           (copy-btn (desk-artifact-copy-btn app))
           (ins-btn (desk-artifact-inspect-btn app)))
      (when open-btn
        (setf (ui-enabled-p open-btn) (not (null url))
              (ui-button-primary-p open-btn) (not (null url))
              (ui-label-text open-btn) (if url (format nil "↗ ~A" (%truncate-url url 64)) "No URL")
              (ui-button-hint open-btn) (or url "Selected artifact has no URL")))
      (when dl-btn
        (setf (ui-enabled-p dl-btn) (not (null dl-url))
              (ui-button-hint dl-btn) (or dl-url "Selected artifact has no download URL")))
      (when copy-btn
        (setf (ui-enabled-p copy-btn) (not (null copy-url))
              (ui-button-hint copy-btn) (or copy-url "Selected artifact has no URL to copy")))
      (when ins-btn
        (setf (ui-enabled-p ins-btn) (not (null art)))))))

(defun fleet-rows ()
  (let ((fleet (gethash :fleet *rows*)))
    (append (loop for r in (gethash :hosts *rows*)
                  for observation = (assoc (car r) fleet)
                  collect (list (first r) (second r) "Host" (or (third observation) (third r))
                                (or (fifth observation) (fifth r))))
            (loop for r in fleet unless (assoc (car r) (gethash :hosts *rows*))
                  collect (list (first r) (second r) "Host" (third r) (fifth r)))
            (loop for r in (gethash :android *rows*) collect
              (list (first r) (second r) "Android" (third r) (fifth r))))))

(defun update-desk (app)
  (let ((filter (ui-value (desk-filter-input app))))
    (loop for table in (desk-tables app) for feeds in *tab-feeds*
          for rows = (if (rest feeds) (fleet-rows) (gethash (first feeds) *rows*))
          do (setf (ui-rows table)
                   (remove-if-not (lambda (r) (some (lambda (cell) (search filter cell :test #'char-equal))
                                                    (rest r))) rows)))
    (let ((art-table (fourth (desk-tables app))))
      (when art-table
        (let ((sel (ui-value art-table)))
          (when (and sel (not (assoc sel (ui-rows art-table))))
            (setf (ui-value art-table) nil)))))
    (update-artifact-link-bar app)
    (let ((errors (loop for (topic) in *feeds*
                        when (and (gethash topic *errors*)
                                  (or (not (eq topic :jobs)) (gethash app *embedded-desks*)))
                          collect topic)))
      (setf (ui-label-text (desk-status app))
            (cond (*job* "Refreshing…")
                  (errors (format nil "Unavailable: ~{~(~A~)~^, ~}. Showing last received data." errors))
                  (t "Read-only fleet snapshot"))))))
(defmethod (setf ui-value) :after (value (field desk-filter))
  (when (slot-boundp (filter-app field) 'filter) (update-desk (filter-app field))))

(defun poll-switchyard (fp ticks)
  (when (and *job* (fetch-results *job*))
    (sb-thread:barrier (:read))
    (let ((results (fetch-results *job*)))
      (dolist (result results)
        (destructuring-bind (topic rows error) result
          (setf (gethash topic *errors*) error)
          (unless error (setf (gethash topic *rows*) (loop for r in rows collect (publish-row topic r))))))
      (setf *job* nil)
      (publish-badge)
      (publish-rail-badge)
      (when *want-desk* (setf *want-desk* nil) (refresh-switchyard))
      (mapc #'update-desk *desk-windows*)
      (maphash (lambda (app present) (declare (ignore present)) (update-desk app)) *embedded-desks*)
      (when fp (setf (fp:front-panel-dirty-p fp) t))))
  (when (>= ticks *next-poll*)
    (setf *next-poll* (+ ticks (* 60 internal-time-units-per-second)))
    (let ((has-open-desk (or (not (null *desk-windows*))
                             (plusp (hash-table-count *embedded-desks*)))))
      (when (and (or generix.settings:*auto-save-config-p*
                     (not (eq *switchyard-source* 'cli-source)))
                 (not (and (eq *switchyard-source* 'cli-source)
                           (not has-open-desk)
                           (equal (sb-ext:posix-getenv "WLR_BACKENDS") "headless"))))
        (refresh-switchyard :full has-open-desk)))))
(pushnew 'poll-switchyard generix.session:*panel-pollers*)

(defun switchyard-workbench-poll ()
  "Publish completed snapshots and schedule the next read on the usual cadence."
  (let ((session generix.session:*active-session*))
    (poll-switchyard (and session (generix.session:session-front-panel session)) (get-internal-real-time))))

(defmethod initialize-instance :after ((app switchyard-desk-app) &key embedded on-pop-out)
  (let* ((pages '(("Hosts & Fleet" "Device" "Type" "Host / Model" "Status")
                  ("Leases" "Device" "State" "Owner" "Scope")
                  ("Compute Pool" "Host" "CPU threads" "Usable MiB" "Availability")
                  ("Artifacts" "Artifact" "Project" "File" "Bytes" "Link")))
         (pages (if embedded (append pages '(("Jobs" "Ticket" "State" "Owner" "Scope"))) pages))
         (tables (loop for (nil . headers) in pages
                       for idx from 0
                       collect
                       (if (= idx +artifacts-tab-index+)
                           (make-instance 'artifact-table :app app :headers headers
                                          :action (lambda (n)
                                                    (let ((art (ui-value n))
                                                          (open-now (artifact-table-pending-open-p n)))
                                                      (setf (artifact-table-pending-open-p n) nil)
                                                      (update-artifact-link-bar app)
                                                      (when (and open-now (typep art 'sy-artifact))
                                                        (open-artifact-in-desk app art)))))
                           (make-instance 'ui-table :headers headers
                                          :action (lambda (n) (invoke-command 'inspect-anything (ui-value n)))))))
         (tabs (make-instance 'ui-tab-view :weight 1 :titles (mapcar #'first pages)
                              :on-change (lambda (node old new)
                                           (declare (ignore node old new))
                                           (update-artifact-link-bar app))
                              :children (loop for table in tables collect
                                              (make-instance 'ui-scroll-view :children (list table)))))
         (open-btn (make-instance 'artifact-link-button :id :artifact-open-btn :label "No URL"
                                  :enabled-p nil
                                  :hint "Selected artifact has no URL"
                                  :action (lambda (n)
                                            (declare (ignore n))
                                            (let ((art (selected-artifact app)))
                                              (when art (open-artifact-in-desk app art))))))
         (dl-btn (make-instance 'ui-button :id :artifact-download-btn :label "⬇ Download"
                                :enabled-p nil :hint "Selected artifact has no download URL"
                                :action (lambda (n)
                                          (declare (ignore n))
                                          (let ((art (selected-artifact app)))
                                            (when art (open-artifact-in-desk app art :download-p t))))))
         (copy-btn (make-instance 'ui-button :id :artifact-copy-btn :label "Copy URL"
                                  :enabled-p nil :hint "Copy artifact URL to clipboard"
                                  :action (lambda (n)
                                            (declare (ignore n))
                                            (let ((art (selected-artifact app)))
                                              (when art
                                                (copy-artifact-url art
                                                                   :download-p (null (sy-artifact-url art))
                                                                   :app app))))))
         (ins-btn (make-instance 'ui-button :id :artifact-inspect-btn :label "Inspect"
                                 :enabled-p nil :hint "Inspect selected artifact"
                                 :action (lambda (n)
                                           (declare (ignore n))
                                           (let ((art (selected-artifact app)))
                                             (when art (invoke-command 'inspect-anything art))))))
         (link-bar (make-instance 'ui-hstack :id :artifact-link-bar :gap 6 :padding 4
                                  :raised-p t :visible-p nil
                                  :children (list open-btn dl-btn copy-btn ins-btn)))
         (filter (make-instance 'desk-filter :app app :weight 1 :value "")))
    (setf (desk-tabs app) tabs
          (desk-filter-input app) filter
          (desk-tables app) tables
          (desk-artifact-link-bar app) link-bar
          (desk-artifact-open-btn app) open-btn
          (desk-artifact-download-btn app) dl-btn
          (desk-artifact-copy-btn app) copy-btn
          (desk-artifact-inspect-btn app) ins-btn)
    (let* ((refresh (make-instance 'ui-button :label "Refresh" :action
                                   (lambda (n) (declare (ignore n)) (refresh-switchyard) (update-desk app))))
           (toolbar (make-instance 'ui-hstack :gap 6 :children
                                   (list (make-instance 'ui-label :text "Filter") filter refresh)))
           (body (make-instance 'ui-vstack :gap 6 :padding 10 :weight 1 :children
                                (list toolbar tabs link-bar (desk-status app)))))
      (when on-pop-out
        (ui-attach toolbar (make-instance 'ui-button :label "POP OUT" :id :pop-out
                                          :action (lambda (n) (declare (ignore n)) (funcall on-pop-out)))))
      (unless embedded (ui-attach (ui-app-root app) body)))
    (if embedded (setf (gethash app *embedded-desks*) t) (push app *desk-windows*))
    (refresh-switchyard)
    (update-desk app)))

(defun make-switchyard-workbench-view (&key on-pop-out)
  "Return an independent fleet desk body. ON-POP-OUT is a nullary callback."
  (let ((app (make-instance 'switchyard-desk-app :embedded t :on-pop-out on-pop-out)))
    (ui-parent (desk-tabs app))))
(defun prune-embedded-desks-for-root (wb-root)
  "Remove embedded Switchyard desks whose UI root matches WB-ROOT (or is detached)."
  (let ((stale nil))
    (maphash (lambda (app present)
               (declare (ignore present))
               (let* ((tabs (and (slot-boundp app 'tabs) (desk-tabs app)))
                      (root (and tabs (ui-root-of tabs))))
                 (when (or (null root) (eq root wb-root))
                   (push app stale))))
             *embedded-desks*)
    (dolist (app stale) (remhash app *embedded-desks*))))

(defmethod generix.windows:app-window-closing :after ((app switchyard-desk-app) win)
  (declare (ignore win))
  (setf *desk-windows* (delete app *desk-windows*))
  (remhash app *embedded-desks*))
(define-application switchyard-desk (:title "Switchyard Desk" :default-activity :dev)
  "Read-only fleet, lease, compute and artifact browser." (make-instance 'switchyard-desk-app))
(define-command open-switchyard ((object presentation-object)) ()
  "Open the Switchyard fleet desk." (declare (ignore object)) (generix.session:open-session-tool 'switchyard-desk))

(define-command open-switchyard-desk ((object presentation-object)) ()
  "Open the standalone Switchyard fleet desk."
  (open-switchyard object))

(define-command open-switchyard-artifact ((artifact sy-artifact)) ()
  "Open a Switchyard artifact's URL in the browser."
  (open-artifact-url artifact))

(fp:define-panel-instrument :switchyard-leases :after :ai-quota :width 89
  :documentation "Switchyard lease and blocked-device status."
  :render-fn (lambda (inst c x y w h engine fp theme)
               (declare (ignore inst w h engine fp))
               (let ((fg (bevel-ramp-fg (theme-chrome-ramp theme))))
                 (generix.session:draw-panel-text c "LEASES" (+ x 5) (+ y 9) fg)
                 (canvas-fill-rect c (+ x 5) (+ y 28) 9 9
                   (case *badge-state* (:unknown (theme-muted-fg theme)) (:alert (theme-err-fg theme))
                         (:held (theme-warn-fg theme)) (t (theme-ok-fg theme))))
                 (generix.session:draw-panel-text c *badge* (+ x 19) (+ y 29) fg)))
  :click-fn (lambda (inst engine fp) (declare (ignore inst engine fp)) (open-switchyard nil)))
