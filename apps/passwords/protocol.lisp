;;;; Generix Passwords — Read-only CLOS metadata models, strict ID validation,
;;;; secret hygiene helpers, and pluggable VAULT-PROTOCOL.
;;;;
;;;; Security boundary:
;;;;   * VAULT-ENTRY and VAULT-FOLDER objects hold ONLY non-secret metadata.
;;;;   * Secret material (passwords, TOTP codes, secure note bodies, session
;;;;     tokens) MUST NEVER be stored on presentation objects, printed by
;;;;     PRINT-OBJECT, shown in Object Inspector, or returned by
;;;;     SERIALIZE-FOR-AGENT.

(defpackage #:generix.passwords
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:async #:generix.async)
                    (#:json #:generix.json)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:palette #:generix.palette))
  (:export
   ;; Read-only metadata models (ZERO secret fields)
   #:vault-folder #:make-vault-folder
   #:vault-folder-id #:vault-folder-name
   #:vault-entry #:make-vault-entry
   #:vault-entry-id #:vault-entry-name #:vault-entry-kind
   #:vault-entry-username #:vault-entry-uris #:vault-entry-primary-host
   #:vault-entry-folder-id #:vault-entry-folder-name
   #:vault-entry-favorite-p #:vault-entry-has-password-p
   #:vault-entry-has-totp-p #:vault-entry-has-notes-p
   #:vault-entry-revision-date #:vault-entry-backend-kind
   #:vault-entry-card-brand #:vault-entry-card-last4
   #:vault-status-info #:make-vault-status-info
   #:vault-status-state #:vault-status-server-url
   #:vault-status-user-email #:vault-status-last-sync
   #:vault-status-backend-kind #:vault-status-message
   ;; Validation & hygiene helpers
   #:*allowed-secret-fields*
   #:safe-vault-id-p #:validate-vault-id #:validate-secret-field
   #:scrub-string #:fnv1a-64-string #:extract-uri-host
   #:totp-seconds-remaining
   ;; Pluggable read-only VAULT-PROTOCOL
   #:vault-protocol
   #:vault-backend-kind #:vault-backend-label #:vault-backend-available-p
   #:vault-backend-unlocked-p
   #:vault-status #:vault-unlock #:vault-lock #:vault-sync
   #:vault-list-folders #:vault-list-entries #:vault-get-secret
   ;; Backends & parsers
   #:*vault-backend* #:*bw-cli-path*
   #:resolve-bw-executable
   #:bitwarden-cli-backend #:bw-backend-cli-path #:bw-backend-timeout
   #:parse-bw-status-json #:parse-bw-folders-json #:parse-bw-items-metadata-json
   #:mock-vault-backend #:mock-vault-passphrase
   ;; Desktop application, timers & palette integration
   #:*vault-idle-lock-seconds* #:*clipboard-clear-seconds*
   #:*reveal-auto-hide-seconds* #:*vault-lock-on-close-p*
   #:passwords #:passwords-app #:open-passwords #:lock-passwords
   #:poll-passwords #:vault-palette-candidates #:vault-meta-run-candidates
   #:pwd-app-backend #:pwd-app-backend-choice #:pwd-app-state
   #:pwd-app-status-info #:pwd-app-folders #:pwd-app-entries
   #:pwd-app-filtered-entries #:pwd-app-selected-entry
   #:pwd-app-category #:pwd-app-folder-id #:pwd-app-search-query
   #:pwd-app-clipboard-active-p #:pwd-app-clipboard-remaining-sec
   #:pwd-app-reveal-active-p #:pwd-app-reveal-field #:pwd-app-reveal-remaining-sec
   #:pwd-app-switch-backend #:pwd-app-refresh-status
   #:pwd-app-unlock #:pwd-app-lock #:pwd-app-sync
   #:pwd-app-select-category #:pwd-app-cycle-folder #:pwd-app-set-search
   #:pwd-app-select-entry #:pwd-app-copy-field #:pwd-app-clear-clipboard
   #:pwd-app-reveal-field-action #:pwd-app-hide-reveal
   #:pwd-app-inspect-selected
   #:vault-entry-list-view))

(in-package #:generix.passwords)

;;; ---------------------------------------------------------------------------
;;; 1. Constants, Validation & Hygiene Helpers
;;; ---------------------------------------------------------------------------

(defparameter *allowed-secret-fields*
  '(:password :totp :notes :username :uri)
  "Strict allowlist of read-only item fields that VAULT-GET-SECRET may fetch.")

(defvar *vault-backend* nil
  "Optional global default VAULT-PROTOCOL backend instance.")

(defvar *bw-cli-path* "bw"
  "Default executable name or path for the official Bitwarden CLI binary.")

(defparameter *vault-idle-lock-seconds* 600
  "Idle timeout in seconds after which an unlocked Passwords vault auto-locks.")

(defparameter *clipboard-clear-seconds* 30
  "Seconds after which a copied secret is automatically cleared from the Wayland clipboard.")

(defparameter *reveal-auto-hide-seconds* 15
  "Seconds after which an explicitly revealed secret is automatically hidden and scrubbed.")

(defparameter *vault-lock-on-close-p* t
  "When T, closing the Passwords window locks the active vault and scrubs session state.")

(defun scrub-string (string)
  "Overwrite every character of mutable STRING with #\\Nul. Safe no-op on NIL."
  (when (and (stringp string) (plusp (length string)))
    (ignore-errors (fill string #\Nul)))
  nil)

(defun fnv1a-64-string (string)
  "Return a 64-bit FNV-1a hash of STRING mixed with its length for clipboard ownership checks
without retaining the plaintext secret."
  (let ((h #xcbf29ce484222325)
        (prime #x100000001b3)
        (mask #xffffffffffffffff))
    (declare (type (unsigned-byte 64) h prime mask))
    (when (stringp string)
      (loop for ch across string do
        (setf h (logand (* (logxor h (char-code ch)) prime) mask)))
      (setf h (logand (* (logxor h (length string)) prime) mask)))
    h))

(defun safe-vault-id-p (id)
  "Return T when ID is a safe non-empty vault identifier ([A-Za-z0-9._:-]+, no leading hyphen)."
  (and (stringp id)
       (plusp (length id))
       (<= (length id) 128)
       (not (char= (char id 0) #\-))
       (every (lambda (ch)
                (or (alphanumericp ch)
                    (find ch "._:-")))
              id)))

(defun validate-vault-id (id)
  "Validate ID with SAFE-VAULT-ID-P and return it, or signal an error."
  (unless (safe-vault-id-p id)
    (error "Unsafe vault entry identifier: ~S" id))
  id)

(defun validate-secret-field (field)
  "Validate FIELD against *ALLOWED-SECRET-FIELDS* and return it, or signal an error."
  (unless (member field *allowed-secret-fields* :test #'eq)
    (error "Disallowed vault field ~S (allowed: ~S)" field *allowed-secret-fields*))
  field)

(defun extract-uri-host (uri)
  "Extract a concise display host from URI (e.g. \"https://github.com/login\" -> \"github.com\")."
  (if (or (null uri) (not (stringp uri)) (zerop (length uri)))
      ""
      (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) uri))
             (scheme-end (search "://" s))
             (start (if scheme-end (+ scheme-end 3) 0))
             (slash (position #\/ s :start start))
             (qmark (position #\? s :start start))
             (end (min (or slash (length s)) (or qmark (length s))))
             (authority (subseq s start end))
             (at (position #\@ authority :from-end t)))
        (if at (subseq authority (1+ at)) authority))))

(defun totp-seconds-remaining (&optional (universal-time (get-universal-time)))
  "Return seconds remaining (1..30) in the standard 30-second RFC 6238 TOTP window."
  (let* ((unix-sec (- universal-time 2208988800))
         (rem (mod unix-sec 30)))
    (- 30 rem)))

;;; ---------------------------------------------------------------------------
;;; 2. Metadata-Only CLOS Presentation Models (ZERO Secret Material)
;;; ---------------------------------------------------------------------------

(defclass vault-folder ()
  ((id   :initarg :id   :initform "" :reader vault-folder-id)
   (name :initarg :name :initform "" :reader vault-folder-name))
  (:documentation "Metadata-only vault folder descriptor (ID and display name)."))

(defun make-vault-folder (&key (id "") (name ""))
  "Construct a metadata-only VAULT-FOLDER instance."
  (make-instance 'vault-folder :id (or id "") :name (or name "")))

(defmethod print-object ((folder vault-folder) stream)
  (print-unreadable-object (folder stream :type t)
    (format stream "~A" (vault-folder-name folder))))

(defclass vault-entry ()
  ((id             :initarg :id             :initform ""     :reader vault-entry-id)
   (name           :initarg :name           :initform ""     :reader vault-entry-name)
   (kind           :initarg :kind           :initform :login :reader vault-entry-kind)
   (username       :initarg :username       :initform ""     :reader vault-entry-username)
   (uris           :initarg :uris           :initform nil    :reader vault-entry-uris)
   (primary-host   :initarg :primary-host   :initform ""     :reader vault-entry-primary-host)
   (folder-id      :initarg :folder-id      :initform nil    :reader vault-entry-folder-id)
   (folder-name    :initarg :folder-name    :initform ""     :reader vault-entry-folder-name)
   (favorite-p     :initarg :favorite-p     :initform nil    :reader vault-entry-favorite-p)
   (has-password-p :initarg :has-password-p :initform nil    :reader vault-entry-has-password-p)
   (has-totp-p     :initarg :has-totp-p     :initform nil    :reader vault-entry-has-totp-p)
   (has-notes-p    :initarg :has-notes-p    :initform nil    :reader vault-entry-has-notes-p)
   (revision-date  :initarg :revision-date  :initform ""     :reader vault-entry-revision-date)
   (backend-kind   :initarg :backend-kind   :initform :bitwarden :reader vault-entry-backend-kind)
   (card-brand     :initarg :card-brand     :initform ""     :reader vault-entry-card-brand)
   (card-last4     :initarg :card-last4     :initform ""     :reader vault-entry-card-last4))
  (:documentation "Opaque metadata-only vault item presentation. Never holds passwords, TOTP secrets, note bodies, or full card numbers."))

(defun make-vault-entry (&key (id "") (name "") (kind :login) (username "")
                              uris folder-id (folder-name "")
                              favorite-p has-password-p has-totp-p has-notes-p
                              (revision-date "") (backend-kind :bitwarden)
                              (card-brand "") (card-last4 ""))
  "Construct a metadata-only VAULT-ENTRY presentation object."
  (let* ((clean-uris (remove-if (lambda (u) (or (null u) (zerop (length u))))
                                (or uris nil)))
         (host (if clean-uris (extract-uri-host (first clean-uris)) "")))
    (make-instance 'vault-entry
                   :id (or id "")
                   :name (or name "")
                   :kind (or kind :login)
                   :username (or username "")
                   :uris clean-uris
                   :primary-host host
                   :folder-id folder-id
                   :folder-name (or folder-name "")
                   :favorite-p (not (null favorite-p))
                   :has-password-p (not (null has-password-p))
                   :has-totp-p (not (null has-totp-p))
                   :has-notes-p (not (null has-notes-p))
                   :revision-date (or revision-date "")
                   :backend-kind (or backend-kind :bitwarden)
                   :card-brand (or card-brand "")
                   :card-last4 (or card-last4 ""))))

(defmethod print-object ((entry vault-entry) stream)
  (print-unreadable-object (entry stream :type t)
    (format stream "~A [~A]" (vault-entry-name entry) (vault-entry-kind entry))))

(defclass vault-status-info ()
  ((state        :initarg :state        :initform :locked    :reader vault-status-state)
   (server-url   :initarg :server-url   :initform ""         :reader vault-status-server-url)
   (user-email   :initarg :user-email   :initform ""         :reader vault-status-user-email)
   (last-sync    :initarg :last-sync    :initform ""         :reader vault-status-last-sync)
   (backend-kind :initarg :backend-kind :initform :bitwarden :reader vault-status-backend-kind)
   (message      :initarg :message      :initform ""         :reader vault-status-message))
  (:documentation "Non-secret status snapshot returned by VAULT-STATUS."))

(defun make-vault-status-info (&key (state :locked) (server-url "") (user-email "")
                                    (last-sync "") (backend-kind :bitwarden) (message ""))
  "Construct a VAULT-STATUS-INFO status snapshot."
  (make-instance 'vault-status-info
                 :state state
                 :server-url (or server-url "")
                 :user-email (or user-email "")
                 :last-sync (or last-sync "")
                 :backend-kind backend-kind
                 :message (or message "")))

(defmethod print-object ((st vault-status-info) stream)
  (print-unreadable-object (st stream :type t)
    (format stream "~A (~A)" (vault-status-state st) (vault-status-backend-kind st))))

(dolist (pair '((vault-folder-id          . "Unique folder identifier string of a VAULT-FOLDER.")
                (vault-folder-name        . "Display name of a VAULT-FOLDER.")
                (vault-entry-id           . "Unique vault item identifier string of a VAULT-ENTRY.")
                (vault-entry-name         . "Display title of a VAULT-ENTRY.")
                (vault-entry-kind         . "Entry kind keyword (:LOGIN, :NOTE, :CARD, :IDENTITY, or :SSH-KEY).")
                (vault-entry-username     . "Non-secret login username of a VAULT-ENTRY.")
                (vault-entry-uris         . "List of associated URI strings on a VAULT-ENTRY.")
                (vault-entry-primary-host . "Extracted display hostname of the primary URI on a VAULT-ENTRY.")
                (vault-entry-folder-id    . "Owning folder ID string of a VAULT-ENTRY, or NIL.")
                (vault-entry-folder-name  . "Resolved display name of the owning folder of a VAULT-ENTRY.")
                (vault-entry-favorite-p   . "Boolean indicating whether a VAULT-ENTRY is starred as a favorite.")
                (vault-entry-has-password-p . "Boolean indicating whether a VAULT-ENTRY has a fetchable password.")
                (vault-entry-has-totp-p   . "Boolean indicating whether a VAULT-ENTRY has a fetchable TOTP generator.")
                (vault-entry-has-notes-p  . "Boolean indicating whether a VAULT-ENTRY has fetchable notes.")
                (vault-entry-revision-date . "ISO-8601 revision timestamp string of a VAULT-ENTRY.")
                (vault-entry-backend-kind . "Backend keyword (:BITWARDEN or :MOCK) owning a VAULT-ENTRY.")
                (vault-entry-card-brand   . "Non-secret payment card brand string (e.g. Visa), if applicable.")
                (vault-entry-card-last4   . "Last four digits of a payment card (never the full card number).")
                (vault-status-state       . "Vault lock/setup state keyword (:MISSING :UNAUTHENTICATED :LOCKED :UNLOCKED :ERROR).")
                (vault-status-server-url  . "Configured Bitwarden server URL string.")
                (vault-status-user-email  . "Logged-in account email string reported by the vault backend.")
                (vault-status-last-sync   . "ISO-8601 timestamp string of the last vault sync.")
                (vault-status-backend-kind . "Backend keyword (:BITWARDEN or :MOCK) for this status snapshot.")
                (vault-status-message     . "Human-readable non-secret status message.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

;;; ---------------------------------------------------------------------------
;;; 3. Presentation Types, Inspector & Secret-Safe Agent Serialization
;;; ---------------------------------------------------------------------------

(define-presentation-type vault-entry (presentation-object)
  "A read-only metadata descriptor for a password vault entry (never carries secrets).")

(define-presentation-type vault-folder (presentation-object)
  "A metadata descriptor for a password vault folder.")

(defmethod present-object ((e vault-entry))
  (values 'vault-entry
          (if (plusp (length (vault-entry-username e)))
              (format nil "~A (~A) [~A]"
                      (vault-entry-name e)
                      (vault-entry-username e)
                      (string-upcase (symbol-name (vault-entry-kind e))))
              (format nil "~A [~A]"
                      (vault-entry-name e)
                      (string-upcase (symbol-name (vault-entry-kind e)))))))

(defmethod present-object ((f vault-folder))
  (values 'vault-folder (format nil "Folder: ~A" (vault-folder-name f))))

(defmethod inspect-object ((e vault-entry) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Entry        ~A" (vault-entry-name e))
          (format nil "Kind         ~S" (vault-entry-kind e))
          (format nil "Backend      ~S (read-only)" (vault-entry-backend-kind e))
          (format nil "ID           ~A" (vault-entry-id e))
          (format nil "Username     ~A"
                  (if (plusp (length (vault-entry-username e))) (vault-entry-username e) "--"))
          (format nil "Folder       ~A"
                  (if (plusp (length (vault-entry-folder-name e))) (vault-entry-folder-name e) "(No folder)"))
          (format nil "Primary Host ~A"
                  (if (plusp (length (vault-entry-primary-host e))) (vault-entry-primary-host e) "--"))
          (format nil "Favorite     ~A" (if (vault-entry-favorite-p e) "yes" "no"))
          (format nil "Secrets      password=~A totp=~A notes=~A (never cached)"
                  (if (vault-entry-has-password-p e) "yes" "no")
                  (if (vault-entry-has-totp-p e) "yes" "no")
                  (if (vault-entry-has-notes-p e) "yes" "no"))
          (format nil "Revised      ~A"
                  (if (plusp (length (vault-entry-revision-date e))) (vault-entry-revision-date e) "--")))))

(defmethod inspect-object ((f vault-folder) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Folder       ~A" (vault-folder-name f))
          (format nil "ID           ~A" (vault-folder-id f)))))

(defmethod agent:serialize-for-agent ((e vault-entry) &key (detail-level :standard))
  (declare (ignore detail-level))
  ;; Strictly metadata only; never include passwords, TOTP values, or note contents.
  (agent:make-context-packet :vault-entry (vault-entry-name e)
    :fields (agent:context-fields
             "Kind" (vault-entry-kind e)
             "Backend" (vault-entry-backend-kind e)
             "ID" (vault-entry-id e)
             "Username" (when (plusp (length (vault-entry-username e))) (vault-entry-username e))
             "Folder" (when (plusp (length (vault-entry-folder-name e))) (vault-entry-folder-name e))
             "Host" (when (plusp (length (vault-entry-primary-host e))) (vault-entry-primary-host e))
             "Favorite" (if (vault-entry-favorite-p e) "yes" "no")
             "Has Password" (if (vault-entry-has-password-p e) "yes" "no")
             "Has TOTP" (if (vault-entry-has-totp-p e) "yes" "no")
             "Has Notes" (if (vault-entry-has-notes-p e) "yes" "no")
             "Secret Material" "[redacted]")
    :body nil))

(defmethod agent:serialize-for-agent ((f vault-folder) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :vault-folder (vault-folder-name f)
    :fields (agent:context-fields "ID" (vault-folder-id f))
    :body nil))

;;; ---------------------------------------------------------------------------
;;; 4. Pluggable Read-Only VAULT-PROTOCOL
;;; ---------------------------------------------------------------------------

(define-protocol vault-protocol
  "Pluggable read-only password vault backend protocol (Bitwarden CLI first; KeePassXC / pass later)."
  (:generic vault-backend-kind (backend)
   "Return keyword identifying BACKEND (:BITWARDEN or :MOCK).")
  (:generic vault-backend-label (backend)
   "Return a concise human-readable label for BACKEND.")
  (:generic vault-backend-available-p (backend)
   "Return T when BACKEND's binary or provider is present on this host.")
  (:generic vault-backend-unlocked-p (backend)
   "Return T when BACKEND currently holds an active unlocked session.")
  (:generic vault-status (backend)
   "Probe BACKEND status and return a VAULT-STATUS-INFO snapshot.")
  (:generic vault-unlock (backend passphrase)
   "Unlock BACKEND using PASSPHRASE (never logged or passed on argv). Return (VALUES OK-P MESSAGE).")
  (:generic vault-lock (backend)
   "Lock BACKEND and wipe any active session token. Return (VALUES OK-P MESSAGE).")
  (:generic vault-sync (backend)
   "Refresh BACKEND's local vault snapshot from upstream. Return (VALUES OK-P MESSAGE).")
  (:generic vault-list-folders (backend)
   "Return a list of metadata-only VAULT-FOLDER objects.")
  (:generic vault-list-entries (backend)
   "Return a list of metadata-only VAULT-ENTRY objects (no secret values retained).")
  (:generic vault-get-secret (backend entry-id field)
   "Fetch read-only FIELD (:PASSWORD :TOTP :NOTES :USERNAME :URI) for ENTRY-ID on demand. Return (VALUES SECRET-OR-NIL OK-P MESSAGE)."))
