;;;; Generix Passwords — Official Bitwarden CLI (`bw`) read-only wrapper backend
;;;; and deterministic offline MOCK-VAULT-BACKEND.
;;;;
;;;; Security invariants:
;;;;   * 100% read-only: only invokes `bw status`, `bw unlock`, `bw lock`,
;;;;     `bw sync`, `bw list folders|items`, and `bw get password|totp|notes|username|uri`.
;;;;   * Never runs `bw serve`, `bw export`, `bw create`, `bw edit`, or `bw delete`.
;;;;   * Never passes master passwords or BW_SESSION on argv (`--session` is never used).
;;;;   * Master password and BW_SESSION pass strictly via child-only EXTRA-ENV
;;;;     in GENERIX.ASYNC:RUN-BOUNDED-COMMAND, scrubbed on unwind.
;;;;   * `bw list items` JSON is projected immediately into metadata-only
;;;;     VAULT-ENTRY instances; raw stdout and parsed secret strings are scrubbed.

(in-package #:generix.passwords)

;;; ---------------------------------------------------------------------------
;;; 1. Executable Resolution & Private Session Box
;;; ---------------------------------------------------------------------------

(defun %split-env-path (path-str)
  (let ((parts '()) (start 0) (len (length path-str)))
    (loop for i from 0 to len do
      (when (or (= i len) (char= (char path-str i) #\:))
        (when (> i start)
          (push (subseq path-str start i) parts))
        (setf start (1+ i))))
    (nreverse parts)))

(defun %executable-file-p (path)
  (and path
       (let ((p (ignore-errors (probe-file path))))
         (and p (not (uiop:directory-pathname-p p))
              (ignore-errors (zerop (sb-posix:access (namestring p) sb-posix:x-ok)))))))

(defun resolve-bw-executable (&optional (preferred *bw-cli-path*))
  "Locate the official `bw` CLI executable on PATH or under ~/.local/bin.
Return an executable path string or NIL if not installed."
  (let ((cand (or preferred "bw")))
    (cond
      ((and (stringp cand) (find #\/ cand))
       (when (%executable-file-p cand) cand))
      (t
       (let ((dirs (append (%split-env-path (or (sb-ext:posix-getenv "PATH") ""))
                           (list (namestring (merge-pathnames ".local/bin/" (user-homedir-pathname)))
                                 "/usr/local/bin" "/usr/bin"))))
         (loop for dir in dirs
               for full = (concatenate 'string (string-right-trim "/" dir) "/" cand)
               when (%executable-file-p full)
                 return full))))))

(defun %make-session-box ()
  "Create a private closure-backed mutable session token holder.
Supports :GET, :SET, :PRESENT-P, and :WIPE without exposing a readable slot."
  (let ((token nil)
        (lock (sb-thread:make-mutex :name "generix-vault-session")))
    (lambda (op &optional value)
      (sb-thread:with-mutex (lock)
        (case op
          (:present-p (and (stringp token) (plusp (length token))))
          (:get (when (and (stringp token) (plusp (length token)))
                  (copy-seq token)))
          (:set
           (scrub-string token)
           (setf token (if (and (stringp value) (plusp (length value)))
                           (copy-seq value)
                           nil))
           (not (null token)))
          (:wipe
           (scrub-string token)
           (setf token nil)
           t)
          (otherwise nil))))))

;;; ---------------------------------------------------------------------------
;;; 2. JSON Parsers (Metadata-Only Projection + Sensitive Field Scrubbing)
;;; ---------------------------------------------------------------------------

(defun %json-string (obj key &optional (default ""))
  (let ((v (json:json-field obj key nil)))
    (if (stringp v) v default)))

(defun %json-bool (obj key)
  (let ((v (json:json-field obj key nil)))
    (and v (not (eq v :false)))))

(defun %json-nonempty-string-p (obj key)
  (let ((v (json:json-field obj key nil)))
    (and (stringp v) (plusp (length v)))))

(defun %bw-item-kind (type-code)
  (case type-code
    (1 :login)
    (2 :note)
    (3 :card)
    (4 :identity)
    (5 :ssh-key)
    (otherwise :login)))

(defun %scrub-bw-json-item (ht)
  "Scrub sensitive string values inside parsed Bitwarden item hash-table HT."
  (when (hash-table-p ht)
    (dolist (k '("notes"))
      (let ((v (gethash k ht)))
        (when (stringp v) (scrub-string v) (remhash k ht))))
    (let ((login (gethash "login" ht)))
      (when (hash-table-p login)
        (dolist (k '("password" "totp"))
          (let ((v (gethash k login)))
            (when (stringp v) (scrub-string v) (remhash k login))))))
    (let ((card (gethash "card" ht)))
      (when (hash-table-p card)
        (dolist (k '("number" "code"))
          (let ((v (gethash k card)))
            (when (stringp v) (scrub-string v) (remhash k card))))))
    (let ((ssh (gethash "sshKey" ht)))
      (when (hash-table-p ssh)
        (let ((v (gethash "privateKey" ssh)))
          (when (stringp v) (scrub-string v) (remhash "privateKey" ssh)))))
    (let ((fields (gethash "fields" ht)))
      (when (vectorp fields)
        (loop for f across fields when (hash-table-p f) do
          (let ((v (gethash "value" f)))
            (when (stringp v) (scrub-string v) (remhash "value" f))))))))

(defun %extract-last4 (card-ht)
  "Extract only the last 4 digits of a card number string (never stores full PAN)."
  (let ((num (and (hash-table-p card-ht) (json:json-field card-ht "number" nil))))
    (if (and (stringp num) (>= (length num) 4))
        (subseq num (- (length num) 4))
        "")))

(defun %extract-bw-uris (login-ht)
  (let ((uris-vec (and (hash-table-p login-ht) (json:json-field login-ht "uris" nil)))
        (res '()))
    (when (vectorp uris-vec)
      (loop for u across uris-vec when (hash-table-p u) do
        (let ((uri (%json-string u "uri" "")))
          (when (plusp (length uri))
            (push uri res)))))
    (nreverse res)))

(defun parse-bw-status-json (json-text &key (backend-kind :bitwarden))
  "Parse `bw status` JSON output into a VAULT-STATUS-INFO snapshot."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) (or json-text "")))
         (ht (when (plusp (length trimmed))
               (handler-case (json:parse-json trimmed)
                 (error () nil)))))
    (if (not (hash-table-p ht))
        (make-vault-status-info :state :error
                                :backend-kind backend-kind
                                :message "Could not parse Bitwarden CLI status output.")
        (let* ((raw-state (string-downcase (%json-string ht "status" "locked")))
               (state (cond ((string= raw-state "unlocked") :unlocked)
                            ((string= raw-state "locked") :locked)
                            ((string= raw-state "unauthenticated") :unauthenticated)
                            (t :error)))
               (server (%json-string ht "serverUrl" ""))
               (email (%json-string ht "userEmail" ""))
               (last-sync (%json-string ht "lastSync" "")))
          (make-vault-status-info
           :state state
           :server-url (if (plusp (length server)) server "https://vault.bitwarden.com")
           :user-email email
           :last-sync last-sync
           :backend-kind backend-kind
           :message (case state
                      (:unauthenticated "Not logged in. Run `bw login` in a terminal once, then Refresh.")
                      (:locked "Vault is locked. Enter your master passphrase to unlock.")
                      (:unlocked "Vault unlocked (read-only).")
                      (otherwise "Bitwarden CLI returned an unexpected status.")))))))

(defun parse-bw-folders-json (json-text)
  "Parse `bw list folders` JSON output into a sorted list of VAULT-FOLDER objects."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) (or json-text "")))
         (vec (when (plusp (length trimmed))
                (handler-case (json:parse-json trimmed)
                  (error () nil)))))
    (when (vectorp vec)
      (let ((folders '()))
        (loop for item across vec when (hash-table-p item) do
          (let ((id (%json-string item "id" ""))
                (name (%json-string item "name" "")))
            (when (and (plusp (length id)) (plusp (length name)))
              (push (make-vault-folder :id id :name name) folders))))
        (sort folders #'string-lessp :key #'vault-folder-name)))))

(defun parse-bw-items-metadata-json (json-text &key folder-map (backend-kind :bitwarden))
  "Parse `bw list items` JSON into metadata-only VAULT-ENTRY objects, immediately
scrubbing secret string values from the parsed structures."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) (or json-text "")))
         (vec (when (plusp (length trimmed))
                (handler-case (json:parse-json trimmed)
                  (error () nil)))))
    (when (vectorp vec)
      (let ((entries '()))
        (unwind-protect
             (loop for item across vec when (hash-table-p item) do
               (let* ((id (%json-string item "id" ""))
                      (name (%json-string item "name" ""))
                      (kind (%bw-item-kind (json:json-field item "type" 1)))
                      (login (json:json-field item "login" nil))
                      (card (json:json-field item "card" nil))
                      (username (if (hash-table-p login) (%json-string login "username" "") ""))
                      (uris (%extract-bw-uris login))
                      (fid (let ((v (json:json-field item "folderId" nil)))
                             (if (and (stringp v) (plusp (length v))) v nil)))
                      (fname (if (and fid folder-map)
                                 (or (gethash fid folder-map) "")
                                 ""))
                      (fav (%json-bool item "favorite"))
                      (has-pw (and (hash-table-p login) (%json-nonempty-string-p login "password")))
                      (has-totp (and (hash-table-p login) (%json-nonempty-string-p login "totp")))
                      (has-notes (%json-nonempty-string-p item "notes"))
                      (rev (%json-string item "revisionDate" ""))
                      (brand (if (hash-table-p card) (%json-string card "brand" "") ""))
                      (last4 (%extract-last4 card)))
                 (%scrub-bw-json-item item)
                 (when (and (plusp (length id)) (plusp (length name)))
                   (push (make-vault-entry :id id :name name :kind kind
                                           :username username :uris uris
                                           :folder-id fid :folder-name fname
                                           :favorite-p fav
                                           :has-password-p has-pw
                                           :has-totp-p has-totp
                                           :has-notes-p has-notes
                                           :revision-date rev
                                           :backend-kind backend-kind
                                           :card-brand brand
                                           :card-last4 last4)
                         entries))))
          ;; Ensure all parsed items are scrubbed even on early unwind.
          (loop for item across vec when (hash-table-p item) do
            (%scrub-bw-json-item item)))
        (sort entries #'string-lessp :key #'vault-entry-name)))))

;;; ---------------------------------------------------------------------------
;;; 3. Official Bitwarden CLI Read-Only Backend
;;; ---------------------------------------------------------------------------

(defclass bitwarden-cli-backend ()
  ((cli-path    :initarg :cli-path    :initform *bw-cli-path* :accessor bw-backend-cli-path)
   (timeout     :initarg :timeout     :initform 20            :accessor bw-backend-timeout)
   (runner      :initarg :runner      :initform #'async:run-bounded-command :accessor %bw-runner)
   (session-box :initform (%make-session-box) :reader %bw-session-box)
   (folder-map  :initform (make-hash-table :test #'equal) :accessor %bw-folder-map))
  (:documentation "Read-only VAULT-PROTOCOL backend wrapping the official Bitwarden CLI (`bw`)."))

(defmethod print-object ((b bitwarden-cli-backend) stream)
  (print-unreadable-object (b stream :type t)
    (format stream "~A [~A]"
            (bw-backend-cli-path b)
            (if (vault-backend-unlocked-p b) "unlocked" "locked"))))

(defmethod inspect-object ((b bitwarden-cli-backend) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Backend      Bitwarden CLI (read-only)")
          (format nil "Executable   ~A" (or (resolve-bw-executable (bw-backend-cli-path b))
                                            (bw-backend-cli-path b)))
          (format nil "Unlocked     ~A" (if (vault-backend-unlocked-p b) "yes" "no"))
          (format nil "Session      [redacted]"))))

(defmethod agent:serialize-for-agent ((b bitwarden-cli-backend) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :vault-backend "Bitwarden CLI (read-only)"
    :fields (agent:context-fields
             "Kind" :bitwarden
             "Available" (if (vault-backend-available-p b) "yes" "no")
             "Unlocked" (if (vault-backend-unlocked-p b) "yes" "no")
             "Session" "[redacted]")
    :body nil))

(defun %bw-exec (backend args &key extra-env include-session-p (output-limit (* 8 1024 1024)))
  "Invoke official `bw` with strict ARGS vector and optional child-only EXTRA-ENV.
Never injects secrets on argv. Returns (VALUES STDOUT STDERR CODE)."
  (let* ((exe (or (and (not (eq (%bw-runner backend) #'async:run-bounded-command))
                       (bw-backend-cli-path backend))
                  (resolve-bw-executable (bw-backend-cli-path backend))))
         (session (when include-session-p (funcall (%bw-session-box backend) :get))))
    (unless exe
      (scrub-string session)
      (return-from %bw-exec (values "" "Bitwarden CLI (`bw`) not found on PATH." 127)))
    (unwind-protect
         (let ((env (append (when include-session-p
                              (list (cons "BW_SESSION" session)))
                            (list (cons "BITWARDENCLI_APPDATA_DIR"
                                        (sb-ext:posix-getenv "BITWARDENCLI_APPDATA_DIR")))
                            extra-env)))
           ;; Drop nil-valued BITWARDENCLI_APPDATA_DIR unless explicitly set so bw uses its default.
           (setf env (remove-if (lambda (pair)
                                  (and (string= (car pair) "BITWARDENCLI_APPDATA_DIR")
                                       (null (cdr pair))))
                                env))
           (multiple-value-bind (out err code)
               (funcall (%bw-runner backend)
                        (cons exe args)
                        :timeout (bw-backend-timeout backend)
                        :output-limit output-limit
                        :extra-env env
                        :ignore-error-status t)
             (values (or out "") (or err "") (or code 1))))
      (scrub-string session))))

(defun %clean-bw-error (stderr &optional (fallback "Bitwarden CLI command failed."))
  (let ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (or stderr ""))))
    (if (plusp (length s))
        ;; Never echo accidental multi-line dumps; keep first concise line.
        (let ((nl (position #\Newline s)))
          (if nl (subseq s 0 nl) s))
        fallback)))

(defmethod vault-backend-kind ((b bitwarden-cli-backend))
  (declare (ignore b))
  :bitwarden)

(defmethod vault-backend-label ((b bitwarden-cli-backend))
  (declare (ignore b))
  "Bitwarden CLI")

(defmethod vault-backend-available-p ((b bitwarden-cli-backend))
  (or (not (eq (%bw-runner b) #'async:run-bounded-command))
      (not (null (resolve-bw-executable (bw-backend-cli-path b))))))

(defmethod vault-backend-unlocked-p ((b bitwarden-cli-backend))
  (not (null (funcall (%bw-session-box b) :present-p))))

(defmethod vault-status ((b bitwarden-cli-backend))
  (unless (vault-backend-available-p b)
    (return-from vault-status
      (make-vault-status-info
       :state :missing
       :backend-kind :bitwarden
       :message "Official Bitwarden CLI (`bw`) is not installed. Install `bitwarden-cli` and run `bw login`.")))
  (multiple-value-bind (out err code)
      (%bw-exec b '("status" "--nointeraction") :include-session-p (vault-backend-unlocked-p b))
    (cond
      ((= code 127)
       (make-vault-status-info :state :missing :backend-kind :bitwarden
                               :message (%clean-bw-error err "Bitwarden CLI (`bw`) not found.")))
      ((zerop code)
       (let ((st (parse-bw-status-json out :backend-kind :bitwarden)))
         (unless (eq (vault-status-state st) :unlocked)
           (funcall (%bw-session-box b) :wipe))
         st))
      (t
       (make-vault-status-info :state :error :backend-kind :bitwarden
                               :message (%clean-bw-error err "Unable to query Bitwarden status."))))))

(defmethod vault-unlock ((b bitwarden-cli-backend) passphrase)
  (when (or (null passphrase) (not (stringp passphrase)) (zerop (length passphrase)))
    (return-from vault-unlock (values nil "Master passphrase is empty.")))
  (unless (vault-backend-available-p b)
    (return-from vault-unlock (values nil "Bitwarden CLI (`bw`) is not installed.")))
  ;; Pass master passphrase strictly via child-only environment variable (never argv).
  (multiple-value-bind (out err code)
      (%bw-exec b '("unlock" "--raw" "--passwordenv" "GENERIX_BW_MASTER" "--nointeraction")
                :extra-env (list (cons "GENERIX_BW_MASTER" passphrase)
                                 (cons "BW_SESSION" nil))
                :output-limit 8192)
    (unwind-protect
         (let ((tok (string-trim '(#\Space #\Tab #\Return #\Newline) out)))
           (cond
             ((and (zerop code) (plusp (length tok)))
              (funcall (%bw-session-box b) :set tok)
              (scrub-string tok)
              (values t "Vault unlocked (read-only)."))
             (t
              (scrub-string tok)
              (funcall (%bw-session-box b) :wipe)
              (values nil (%clean-bw-error err "Invalid master passphrase or vault unauthenticated.")))))
      (scrub-string out))))

(defmethod vault-lock ((b bitwarden-cli-backend))
  (funcall (%bw-session-box b) :wipe)
  (clrhash (%bw-folder-map b))
  (when (vault-backend-available-p b)
    (%bw-exec b '("lock" "--nointeraction") :extra-env '(("BW_SESSION" . nil)) :output-limit 4096))
  (values t "Vault locked."))

(defmethod vault-sync ((b bitwarden-cli-backend))
  (unless (vault-backend-unlocked-p b)
    (return-from vault-sync (values nil "Unlock the vault before syncing.")))
  (multiple-value-bind (out err code)
      (%bw-exec b '("sync" "--nointeraction") :include-session-p t :output-limit 16384)
    (declare (ignore out))
    (if (zerop code)
        (values t "Vault synced.")
        (values nil (%clean-bw-error err "Bitwarden sync failed.")))))

(defmethod vault-list-folders ((b bitwarden-cli-backend))
  (unless (vault-backend-unlocked-p b)
    (return-from vault-list-folders nil))
  (multiple-value-bind (out err code)
      (%bw-exec b '("list" "folders" "--nointeraction") :include-session-p t)
    (declare (ignore err))
    (when (zerop code)
      (let ((folders (parse-bw-folders-json out))
            (fmap (%bw-folder-map b)))
        (clrhash fmap)
        (dolist (f folders)
          (setf (gethash (vault-folder-id f) fmap) (vault-folder-name f)))
        folders))))

(defmethod vault-list-entries ((b bitwarden-cli-backend))
  (unless (vault-backend-unlocked-p b)
    (return-from vault-list-entries nil))
  (multiple-value-bind (out err code)
      (%bw-exec b '("list" "items" "--nointeraction") :include-session-p t)
    (declare (ignore err))
    (unwind-protect
         (when (zerop code)
           (parse-bw-items-metadata-json out :folder-map (%bw-folder-map b)
                                             :backend-kind :bitwarden))
      ;; Scrub raw stdout buffer containing plaintext item JSON immediately.
      (scrub-string out))))

(defun %bw-field-subcommand (field)
  (case (validate-secret-field field)
    (:password "password")
    (:totp     "totp")
    (:notes    "notes")
    (:username "username")
    (:uri      "uri")))

(defmethod vault-get-secret ((b bitwarden-cli-backend) entry-id field)
  (validate-vault-id entry-id)
  (let ((subcmd (%bw-field-subcommand field)))
    (unless (vault-backend-unlocked-p b)
      (return-from vault-get-secret (values nil nil "Vault is locked.")))
    (multiple-value-bind (out err code)
        (%bw-exec b (list "get" subcmd entry-id "--nointeraction")
                  :include-session-p t
                  :output-limit (* 512 1024))
      (if (zerop code)
          ;; Preserve interior newlines for :notes; strip trailing CR/LF for single-line fields.
          (let ((val (if (eq field :notes)
                         (string-right-trim '(#\Return #\Newline) out)
                         (string-trim '(#\Space #\Tab #\Return #\Newline) out))))
            (unless (eq val out) (scrub-string out))
            (if (plusp (length val))
                (values val t "Fetched.")
                (values nil nil (format nil "Entry has no ~(~A~)." field))))
          (progn
            (scrub-string out)
            (values nil nil (%clean-bw-error err (format nil "Could not fetch ~(~A~)." field))))))))

;;; ---------------------------------------------------------------------------
;;; 4. Deterministic Offline Mock Backend (Tests & Offline Preview)
;;; ---------------------------------------------------------------------------

(defun %default-mock-vault-data ()
  "Return (VALUES FOLDERS ENTRIES SECRETS-TABLE) for deterministic offline testing."
  (let* ((folders (list (make-vault-folder :id "fld-personal" :name "Personal")
                        (make-vault-folder :id "fld-work"     :name "Work")
                        (make-vault-folder :id "fld-homelab"  :name "Homelab")
                        (make-vault-folder :id "fld-finance"  :name "Finance")))
         (entries (list
                   (make-vault-entry :id "item-github" :name "GitHub" :kind :login
                                     :username "swatson" :uris '("https://github.com/login")
                                     :folder-id "fld-work" :folder-name "Work"
                                     :favorite-p t :has-password-p t :has-totp-p t :has-notes-p t
                                     :revision-date "2026-12-14T18:22:00Z" :backend-kind :mock)
                   (make-vault-entry :id "item-fastmail" :name "Fastmail" :kind :login
                                     :username "simon@watson.lan" :uris '("https://app.fastmail.com/")
                                     :folder-id "fld-personal" :folder-name "Personal"
                                     :favorite-p t :has-password-p t :has-totp-p t :has-notes-p nil
                                     :revision-date "2026-12-10T09:11:00Z" :backend-kind :mock)
                   (make-vault-entry :id "item-switchyard" :name "Switchyard Control Plane" :kind :login
                                     :username "admin" :uris '("https://switchyard.watson.lan:8712/")
                                     :folder-id "fld-homelab" :folder-name "Homelab"
                                     :favorite-p t :has-password-p t :has-totp-p nil :has-notes-p t
                                     :revision-date "2026-12-18T02:40:00Z" :backend-kind :mock)
                   (make-vault-entry :id "item-cloudflare" :name "Cloudflare" :kind :login
                                     :username "ops@spw.systems" :uris '("https://dash.cloudflare.com/")
                                     :folder-id "fld-work" :folder-name "Work"
                                     :favorite-p nil :has-password-p t :has-totp-p t :has-notes-p nil
                                     :revision-date "2026-12-01T15:05:00Z" :backend-kind :mock)
                   (make-vault-entry :id "item-recovery" :name "Homelab Recovery Kit" :kind :note
                                     :username "" :uris nil
                                     :folder-id "fld-homelab" :folder-name "Homelab"
                                     :favorite-p nil :has-password-p nil :has-totp-p nil :has-notes-p t
                                     :revision-date "2026-11-29T20:00:00Z" :backend-kind :mock)
                   (make-vault-entry :id "item-card-travel" :name "Sapphire Travel Card" :kind :card
                                     :username "Simon Watson" :uris nil
                                     :folder-id "fld-finance" :folder-name "Finance"
                                     :favorite-p nil :has-password-p nil :has-totp-p nil :has-notes-p t
                                     :revision-date "2026-10-12T12:00:00Z" :backend-kind :mock
                                     :card-brand "Visa" :card-last4 "4242")
                   (make-vault-entry :id "item-ssh-bastion" :name "Chungus2 Bastion Key" :kind :ssh-key
                                     :username "swatson" :uris '("ssh://chungus2.watson.lan")
                                     :folder-id "fld-homelab" :folder-name "Homelab"
                                     :favorite-p nil :has-password-p t :has-totp-p nil :has-notes-p t
                                     :revision-date "2026-12-15T14:30:00Z" :backend-kind :mock)))
         (secrets (make-hash-table :test #'equal)))
    ;; Secrets live strictly outside VAULT-ENTRY instances.
    (setf (gethash "item-github" secrets)
          (list :password "gh-mock-p@ss-9841" :totp "482917"
                :notes "Work & OSS GitHub account. Hardware YubiKey backup in safe."
                :username "swatson" :uri "https://github.com/login")
          (gethash "item-fastmail" secrets)
          (list :password "fm-mock-amber-3104" :totp "739205"
                :username "simon@watson.lan" :uri "https://app.fastmail.com/")
          (gethash "item-switchyard" secrets)
          (list :password "sy-mock-rail-7712"
                :notes "Authority runs on chungus2; nightly backups on chungus1."
                :username "admin" :uri "https://switchyard.watson.lan:8712/")
          (gethash "item-cloudflare" secrets)
          (list :password "cf-mock-edge-5509" :totp "194628"
                :username "ops@spw.systems" :uri "https://dash.cloudflare.com/")
          (gethash "item-recovery" secrets)
          (list :notes "Mock recovery kit note — safe placeholder for offline UI testing.")
          (gethash "item-card-travel" secrets)
          (list :notes "Visa ending in 4242 — travel notifications enabled.")
          (gethash "item-ssh-bastion" secrets)
          (list :password "ssh-mock-passphrase-2026"
                :notes "Ed25519 key for homelab administration."
                :username "swatson" :uri "ssh://chungus2.watson.lan"))
    (values folders entries secrets)))

(defclass mock-vault-backend ()
  ((passphrase  :initarg :passphrase  :initform "demo" :accessor mock-vault-passphrase)
   (state       :initarg :state       :initform :locked :accessor %mock-state)
   (user-email  :initarg :user-email  :initform "simon@watson.lan" :accessor %mock-email)
   (server-url  :initarg :server-url  :initform "https://vault.bitwarden.com" :accessor %mock-server)
   (last-sync   :initform "2026-12-19T12:00:00Z" :accessor %mock-last-sync)
   (sync-count  :initform 0 :accessor %mock-sync-count)
   (folders     :initform nil :accessor %mock-folders)
   (entries     :initform nil :accessor %mock-entries)
   (secrets     :initform nil :accessor %mock-secrets))
  (:documentation "Deterministic offline VAULT-PROTOCOL backend for tests and visual demos."))

(defmethod initialize-instance :after ((b mock-vault-backend) &key start-unlocked-p &allow-other-keys)
  (multiple-value-bind (folders entries secrets) (%default-mock-vault-data)
    (setf (%mock-folders b) folders
          (%mock-entries b) entries
          (%mock-secrets b) secrets))
  (when start-unlocked-p
    (setf (%mock-state b) :unlocked)))

(defmethod print-object ((b mock-vault-backend) stream)
  (print-unreadable-object (b stream :type t)
    (format stream "~A" (%mock-state b))))

(defmethod vault-backend-kind ((b mock-vault-backend))
  (declare (ignore b))
  :mock)

(defmethod vault-backend-label ((b mock-vault-backend))
  (declare (ignore b))
  "Mock Vault")

(defmethod vault-backend-available-p ((b mock-vault-backend))
  (declare (ignore b))
  t)

(defmethod vault-backend-unlocked-p ((b mock-vault-backend))
  (eq (%mock-state b) :unlocked))

(defmethod vault-status ((b mock-vault-backend))
  (make-vault-status-info
   :state (%mock-state b)
   :server-url (%mock-server b)
   :user-email (%mock-email b)
   :last-sync (%mock-last-sync b)
   :backend-kind :mock
   :message (case (%mock-state b)
              (:unlocked "Mock vault unlocked (read-only).")
              (:unauthenticated "Mock vault unauthenticated.")
              (:missing "Mock CLI missing.")
              (otherwise "Mock vault locked. Passphrase is \"demo\"."))))

(defmethod vault-unlock ((b mock-vault-backend) passphrase)
  (cond
    ((and (stringp passphrase) (string= passphrase (mock-vault-passphrase b)))
     (setf (%mock-state b) :unlocked)
     (values t "Mock vault unlocked (read-only)."))
    (t
     (values nil "Incorrect passphrase (mock passphrase is \"demo\")."))))

(defmethod vault-lock ((b mock-vault-backend))
  (setf (%mock-state b) :locked)
  (values t "Mock vault locked."))

(defmethod vault-sync ((b mock-vault-backend))
  (if (vault-backend-unlocked-p b)
      (progn
        (incf (%mock-sync-count b))
        (setf (%mock-last-sync b) (format nil "2026-12-19T12:0~D:00Z" (mod (%mock-sync-count b) 10)))
        (values t "Mock vault synced."))
      (values nil "Unlock the vault before syncing.")))

(defmethod vault-list-folders ((b mock-vault-backend))
  (when (vault-backend-unlocked-p b)
    (copy-list (%mock-folders b))))

(defmethod vault-list-entries ((b mock-vault-backend))
  (when (vault-backend-unlocked-p b)
    (copy-list (%mock-entries b))))

(defmethod vault-get-secret ((b mock-vault-backend) entry-id field)
  (validate-vault-id entry-id)
  (validate-secret-field field)
  (unless (vault-backend-unlocked-p b)
    (return-from vault-get-secret (values nil nil "Vault is locked.")))
  (let* ((plist (gethash entry-id (%mock-secrets b)))
         (val (getf plist field)))
    (if (and (stringp val) (plusp (length val)))
        (values (copy-seq val) t "Fetched.")
        (values nil nil (format nil "Entry has no ~(~A~)." field)))))

(dolist (pair '((bw-backend-cli-path   . "Executable name or path of the official Bitwarden CLI (`bw`).")
                (bw-backend-timeout    . "Per-command timeout in seconds for Bitwarden CLI invocations.")
                (mock-vault-passphrase . "Passphrase string accepted by MOCK-VAULT-BACKEND for offline tests.")))
  (setf (documentation (car pair) 'function) (cdr pair)))
