;;;; Native Firefox desk & bidirectional bridge (zero-eval data protocol).
;;;; Only transport/listener threads touch sockets. The desktop publishes
;;;; complete snapshots and owns every presentation and UI node.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.firefox-bridge
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:sock #:sb-bsd-sockets) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wm #:generix.tier1)
                    (#:wb #:generix.workbench) (#:fp #:generix.front-panel))
  (:export #:*firefox-socket-path* #:*firefox-endpoint* #:*firefox-transport* #:*firefox-timeout*
           #:*firefox-events-socket-path*
           #:*firefox-search-engines* #:*firefox-default-search-url*
           #:*firefox-meta-run-target*
           #:firefox-connected-p #:refresh-firefox #:poll-firefox #:firefox-busy-p
           #:firefox-start-event-listener #:firefox-stop-event-listener
           #:firefox-event-listener-running-p #:firefox-handle-event
           #:firefox-tab #:firefox-bookmark #:firefox-history-entry #:firefox-resource
           #:firefox-id #:firefox-window-id #:firefox-title #:firefox-url
           #:firefox-mode #:firefox-excerpt
           #:firefox-tab-pinned-p #:firefox-tab-audible-p #:firefox-tab-muted-p
           #:firefox-tab-loading-p #:firefox-tab-active-p
           #:firefox-tabs #:firefox-bookmarks #:firefox-history #:active-firefox-tab
           #:firefox-palette-candidates #:on-generix-theme-switched #:firefox-theme-colors
           #:firefox-resolve-url-or-search #:firefox-execute-web-query #:firefox-open-meta-run
           #:firefox-bridge-app #:open-firefox-bridge #:firefox-open-url #:firefox-navigate-tab
           #:firefox-focus-tab #:firefox-focus-tab-index #:firefox-close-tab #:firefox-reopen-tab
           #:firefox-tab-next #:firefox-tab-prev
           #:firefox-history-back #:firefox-history-forward #:firefox-reload-tab
           #:firefox-toggle-pin #:firefox-toggle-mute #:firefox-duplicate-tab #:firefox-detach-tab
           #:firefox-sync-theme #:firefox-splice-tab-to-workbench
           #:firefox-ytm-like-state #:firefox-ytm-toggle-like
           #:firefox-tab-bar-mode #:firefox-cycle-tab-bar-mode
           #:firefox-modeline-height #:firefox-modeline-sync
           #:firefox-modeline-render #:firefox-modeline-cleanup))

(in-package #:generix.firefox-bridge)

(defvar *firefox-socket-path* nil
  "Override the Firefox native messaging command Unix socket path.")
(defvar *firefox-events-socket-path* nil
  "Override the reverse Firefox->Generix event Unix socket path.")
(defvar *firefox-endpoint* nil
  "Override the Firefox bridge socket path for tests or custom transports.")
(defvar *firefox-timeout* 2
  "Timeout in seconds for outbound Firefox bridge requests.")
(defvar *firefox-event-read-timeout* 2.0d0
  "Maximum seconds to wait for a complete event line from a peer on the reverse event socket.")
(defconstant +reply-limit+ 524288)
(defvar *firefox-event-max-bytes* +reply-limit+
  "Maximum bytes accepted for a single reverse Firefox event line.")
(defvar *firefox-default-search-url* "https://duckduckgo.com/?q=~A"
  "Format control string taking a URL-encoded query for unprefixed Meta-Run web searches.")
(defvar *firefox-search-engines*
  '(("ddg" . "https://duckduckgo.com/?q=~A")
    ("g"   . "https://www.google.com/search?q=~A")
    ("k"   . "https://kagi.com/search?q=~A")
    ("gh"  . "https://github.com/search?q=~A")
    ("cl"  . "https://duckduckgo.com/?q=site%3Alispworks.com%2Fdocumentation%2FHyperSpec+~A")
    ("w"   . "https://en.wikipedia.org/w/index.php?search=~A"))
  "Alist of short search engine prefixes (e.g. \"gh\", \"cl\", \"g\") to URL format templates.")
(defvar *firefox-meta-run-target* :new-tab
  "Target mode (:NEW-TAB or :CURRENT-TAB) for the next Meta-Run Web omnibox execution.")

(define-condition oversized-reply (error) ()
  (:report "Firefox reply exceeds the 512 KiB limit."))

(defun runtime-generix-dir ()
  "Return the per-user runtime directory holding Generix IPC sockets."
  (format nil "~A/generix"
          (or (uiop:getenvp "XDG_RUNTIME_DIR")
              (format nil "/run/user/~D" (sb-posix:getuid)))))

(defun endpoint ()
  "Return the configured outbound Firefox bridge Unix socket path."
  (or *firefox-endpoint* *firefox-socket-path*
      (uiop:getenvp "GENERIX_FIREFOX_SOCKET")
      (format nil "~A/firefox-bridge.sock" (runtime-generix-dir))))

(defun events-socket-path ()
  "Return the configured inbound Firefox->Generix Unix event socket path."
  (or *firefox-events-socket-path*
      (uiop:getenvp "GENERIX_FIREFOX_EVENTS_SOCKET")
      (format nil "~A/firefox-events.sock" (runtime-generix-dir))))

(defun send-line (socket text)
  "Write a UTF-8 command line to SOCKET and half-close the write side."
  (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (unless (<= 1 (length bytes) 65536) (error "Invalid Firefox request length"))
    (loop with offset = 0 while (< offset (length bytes))
          for count = (sock:socket-send socket (if (zerop offset) bytes (subseq bytes offset))
                                        nil :nosignal t)
          do (unless (and count (plusp count)) (error "Firefox write failed"))
             (incf offset count))
    (sock:socket-shutdown socket :direction :output)))

(defun %monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun receive-line (socket &key (timeout *firefox-timeout*) (max-bytes +reply-limit+))
  "Read a single UTF-8 newline-terminated line from SOCKET with bounded timeout and byte limit."
  (let* ((bytes (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
         (fd (sock:socket-file-descriptor socket))
         (deadline (when timeout (+ (%monotonic-seconds) (float timeout 1.0d0))))
         (limit (max 1 (or max-bytes +reply-limit+)))
         (prev-nb (ignore-errors (sock:non-blocking-mode socket))))
    (unwind-protect
         (progn
           (ignore-errors (setf (sock:non-blocking-mode socket) t))
           (loop
             (when deadline
               (let ((remaining (- deadline (%monotonic-seconds))))
                 (when (<= remaining 0.0d0)
                   (error "Timed out reading Firefox line"))
                 (unless (sb-sys:wait-until-fd-usable fd :input remaining)
                   (error "Timed out reading Firefox line"))))
             (multiple-value-bind (data size)
                 (handler-case (sock:socket-receive socket chunk nil)
                   (sock:interrupted-error () (values nil :retry))
                   (sock:try-again-error () (values nil :retry)))
               (cond
                 ((or (eq size :retry) (null size))
                  (unless deadline (sb-sys:wait-until-fd-usable fd :input 0.05)))
                 ((zerop size) (error "Truncated Firefox reply"))
                 (t
                  (dotimes (i size)
                    (when (= (aref data i) 10)
                      (return-from receive-line
                        (sb-ext:octets-to-string bytes :external-format :utf-8)))
                    (when (>= (length bytes) limit) (error 'oversized-reply))
                    (vector-push-extend (aref data i) bytes)))))))
      (ignore-errors (setf (sock:non-blocking-mode socket) prev-nb)))))

(defun bridge-socket-p (path)
  "Return true when PATH exists and is a Unix domain socket inode."
  (and (or (stringp path) (pathnamep path))
       (handler-case (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat (namestring path))))
         (sb-posix:syscall-error () nil))))

(defun unix-exchange (path payload)
  "Connect to local Unix socket PATH, send PAYLOAD line, and read one reply line."
  (unless (bridge-socket-p path) (error "Firefox bridge socket unavailable"))
  (let ((socket (make-instance 'sock:local-socket :type :stream)))
    (unwind-protect
         (progn
           (sock:socket-connect socket (namestring path))
           (send-line socket (format nil "~A~%" (substitute #\Space #\Newline payload)))
           (receive-line socket))
      (ignore-errors (sock:socket-close socket)))))

(defun socket-transport (endpoint operation payload)
  "Default transport that exchanges single-line S-expression data over a Unix socket."
  (declare (ignore operation))
  (unix-exchange endpoint payload))

(defvar *firefox-transport* 'socket-transport
  "Function of (endpoint operation payload) returning one UTF-8 reply line.")

;;; Strict pure-data reader (never evaluates, never interns untrusted symbols).
(defun parse-reply (text)
  "Parse one pure-data S-expression line from the Firefox native messaging host."
  (let ((data (with-standard-io-syntax
                (let ((*read-eval* nil)
                      (*package* (find-package :generix.firefox-bridge)))
                  (with-input-from-string (stream text)
                    (prog1 (read stream)
                      (unless (eq :eof (read stream nil :eof))
                        (error "Unexpected trailing tokens in Firefox reply"))))))))
    (labels ((pure-data-p (value depth)
               (and (<= depth 8)
                    (or (null value) (eq value t) (stringp value) (integerp value)
                        (and (listp value)
                             (every (lambda (item) (pure-data-p item (1+ depth))) value))))))
      (unless (and (consp data) (stringp (first data)) (pure-data-p data 0))
        (error "Invalid Firefox wire payload"))
      data)))

(defun valid-tab-row-p (row)
  "Return true when ROW is a validated 6-element Firefox tab descriptor."
  (and (listp row) (= (length row) 6)
       (every #'stringp row)
       (plusp (length (first row)))))

(defun valid-link-row-p (row)
  "Return true when ROW is a validated 5-element bookmark or history descriptor."
  (and (listp row) (= (length row) 5)
       (every #'stringp row)
       (plusp (length (first row)))))

(defun valid-snapshot-p (data)
  "Return true when DATA is a valid Firefox snapshot payload."
  (and (listp data) (= (length data) 5) (equal "snapshot" (first data))
       (or (null (second data)) (stringp (second data)))
       (listp (third data)) (every #'valid-tab-row-p (third data))
       (listp (fourth data)) (every #'valid-link-row-p (fourth data))
       (listp (fifth data)) (every #'valid-link-row-p (fifth data))))

(defun decode-reply (operation text)
  "Validate and decode a Firefox bridge reply line for OPERATION."
  (let ((data (parse-reply text)))
    (ecase operation
      (:snapshot
       (unless (valid-snapshot-p data) (error "Invalid Firefox snapshot"))
       data)
      (:splice
       (unless (and (= (length data) 2) (equal "splice" (first data))
                    (valid-tab-row-p (second data)))
         (error "Invalid Firefox splice"))
       data)
      ((:focus :focus-index :open :navigate :tab-step :reopen :detach)
       (unless (and (>= (length data) 1) (equal "ok" (first data))
                    (every #'stringp (rest data)))
         (error "Firefox command failed"))
       data)
      ((:close :theme :history-step :reload :toggle-pin :toggle-mute :duplicate)
       (unless (equal '("ok") data) (error "Firefox command failed"))
       data)
      (:ytm-like
       (unless (and (= (length data) 2) (equal "ytm-like" (first data))
                    (member (second data) '("liked" "unliked" "unavailable") :test #'equal))
         (error "Invalid Firefox YTM like reply"))
       data))))

(defun decode-event (text)
  "Validate one allowlisted incoming Firefox->Generix event without evaluating code."
  (let* ((data (parse-reply text))
         (tag (first data)))
    (cond
      ((equal tag "snapshot")
       (unless (valid-snapshot-p data) (error "Invalid Firefox snapshot event"))
       data)
      ((member tag '("splice-workbench" "splice-notes" "present-agent" "inspect-tab") :test #'equal)
       (unless (and (= (length data) 2) (valid-tab-row-p (second data)))
         (error "Invalid Firefox tab event"))
       data)
      ((member tag '("open-desk" "cycle-theme" "cycle-tab-bar") :test #'equal)
       (unless (= (length data) 1) (error "Invalid Firefox action event"))
       data)
      ((equal tag "open-meta-run")
       (unless (and (= (length data) 3)
                    (stringp (second data)) (stringp (third data)))
         (error "Invalid Firefox open-meta-run event"))
       data)
      ((equal tag "set-clipboard")
       (unless (and (= (length data) 2) (stringp (second data)))
         (error "Invalid Firefox clipboard event"))
       data)
      ((equal tag "hello")
       (unless (and (= (length data) 2) (stringp (second data)))
         (error "Invalid Firefox hello event"))
       data)
      (t (error "Unsupported Firefox event tag ~S" tag)))))

(defun wire-sexp (data)
  "Serialize pure Lisp data DATA into a single-line S-expression string."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*package* (find-package :generix.firefox-bridge)))
      (write-to-string data))))

(defun safe-http-url-p (url)
  "Return true when URL is a bounded, single-line http(s) URL string."
  (and (stringp url)
       (<= 8 (length url) 4096)
       (or (uiop:string-prefix-p "https://" url)
           (uiop:string-prefix-p "http://" url))
       (every (lambda (c) (> (char-code c) 32)) url)))

(defgeneric firefox-id (resource)
  (:documentation "Return the Firefox-local string identifier for RESOURCE."))
(defgeneric firefox-window-id (resource)
  (:documentation "Return the Firefox window identifier owning RESOURCE, or empty string."))
(defgeneric firefox-title (resource)
  (:documentation "Return the title string of Firefox RESOURCE."))
(defgeneric firefox-url (resource)
  (:documentation "Return the URL string of Firefox RESOURCE."))
(defgeneric firefox-mode (resource)
  (:documentation "Return the short tab status marker (active/pinned/tab) for RESOURCE."))
(defgeneric firefox-excerpt (resource)
  (:documentation "Return the captured plain-text excerpt or selection for RESOURCE."))

;;; Presentation objects (stable identity across refreshes for Inspector & Meta-Run).
(defclass firefox-resource ()
  ((id :initarg :id :reader firefox-id
       :documentation "Browser-local string identifier for this Firefox resource.")
   (window-id :initarg :window-id :initform "" :accessor firefox-window-id
              :documentation "Firefox window identifier owning this tab, or empty string.")
   (title :initarg :title :accessor firefox-title
          :documentation "Human-readable title of the Firefox tab, bookmark, or history entry.")
   (url :initarg :url :accessor firefox-url
        :documentation "URL string associated with this Firefox resource.")
   (mode :initarg :mode :initform "" :accessor firefox-mode
         :documentation "Short tab status marker such as active, pinned, or tab.")
   (excerpt :initarg :excerpt :initform "" :accessor firefox-excerpt
            :documentation "Optional plain-text excerpt or selection captured from the page."))
  (:documentation "Base presentation object for Firefox tabs, bookmarks, and history entries."))

(defclass firefox-tab (firefox-resource) ()
  (:documentation "Presentation object representing one live Firefox browser tab."))

(defclass firefox-bookmark (firefox-resource) ()
  (:documentation "Presentation object representing one Firefox bookmark."))

(defclass firefox-history-entry (firefox-resource) ()
  (:documentation "Presentation object representing one Firefox history entry."))

(define-presentation-type firefox-resource (presentation-object)
  "Firefox tab, bookmark, or history entry.")
(define-presentation-type firefox-tab (firefox-resource)
  "Live Firefox browser tab.")
(define-presentation-type firefox-bookmark (firefox-resource)
  "Firefox bookmark.")
(define-presentation-type firefox-history-entry (firefox-resource)
  "Firefox history entry.")

(defun display-title (item)
  "Return a non-empty display label for Firefox resource ITEM."
  (if (plusp (length (firefox-title item))) (firefox-title item) (firefox-url item)))

(defmethod present-object ((item firefox-resource))
  (values (class-name (class-of item)) (display-title item)))

(defmethod describe-pointer-actions ((item firefox-tab))
  (values (format nil "#<FIREFOX-TAB ~S>" (display-title item))
          "Focus Tab"
          "Close Tab"
          "Toggle Pin / Super+Right: inspect"))

(defun %mode-flag-p (mode flag)
  "Return true when whitespace-delimited token FLAG appears in MODE (0 B allocation)."
  (declare (type simple-string flag))
  (when (and (stringp mode) (plusp (length mode)))
    (let ((mlen (length mode))
          (flen (length flag)))
      (loop with pos = 0
            for idx = (search flag mode :start2 pos :test #'char-equal)
            while idx
            for before-ok = (or (zerop idx) (char= (char mode (1- idx)) #\Space))
            for after-idx = (+ idx flen)
            for after-ok = (or (= after-idx mlen) (char= (char mode after-idx) #\Space))
            when (and before-ok after-ok) return t
            do (setf pos (1+ idx))))))

(defun firefox-tab-pinned-p (tab)
  "Return true when Firefox tab TAB is pinned."
  (and (typep tab 'firefox-resource) (%mode-flag-p (firefox-mode tab) "pinned")))

(defun firefox-tab-audible-p (tab)
  "Return true when Firefox tab TAB is actively playing audio."
  (and (typep tab 'firefox-resource) (%mode-flag-p (firefox-mode tab) "audible")))

(defun firefox-tab-muted-p (tab)
  "Return true when Firefox tab TAB is muted."
  (and (typep tab 'firefox-resource) (%mode-flag-p (firefox-mode tab) "muted")))

(defun firefox-tab-loading-p (tab)
  "Return true when Firefox tab TAB is currently loading."
  (and (typep tab 'firefox-resource) (%mode-flag-p (firefox-mode tab) "loading")))

(defmethod inspect-object ((item firefox-resource) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (display-title item)
          (firefox-url item)
          (format nil "ID  ~A~@[  Window  ~A~]" (firefox-id item)
                  (and (plusp (length (firefox-window-id item))) (firefox-window-id item)))
          (firefox-mode item)
          (firefox-excerpt item))))

;;; Shared compositor-owned state (mutated only on the desktop thread).
(defvar *offline-message*
  "Firefox offline. Install apps/firefox-bridge/install.sh and load the Generix Bridge extension.")
(defvar *status* :offline)
(defvar *message* *offline-message*)
(defvar *tabs* nil)
(defvar *bookmarks* nil)
(defvar *history* nil)
(defvar *active* nil)
(defvar *snapshot-generation* 0)
(declaim (type fixnum *snapshot-generation*))
(defvar *interned* (make-hash-table :test 'equal :weakness :value))
(defvar *desks* nil)

(defun %bump-snapshot-generation ()
  (setf *snapshot-generation* (logand #x3FFFFFFF (1+ *snapshot-generation*))))

(defun firefox-connected-p ()
  "Return true when the Firefox bridge has an active connection or recent live snapshot."
  (eq *status* :connected))

(defun firefox-tabs ()
  "Return the cached list of live FIREFOX-TAB objects."
  *tabs*)

(defun firefox-bookmarks ()
  "Return the cached list of FIREFOX-BOOKMARK objects."
  *bookmarks*)

(defun firefox-history ()
  "Return the cached list of FIREFOX-HISTORY-ENTRY objects."
  *history*)

(defun active-firefox-tab ()
  "Return the currently active FIREFOX-TAB object, or NIL when disconnected."
  *active*)

(defun firefox-tab-active-p (tab)
  "Return true when Firefox tab TAB is active in its window or is the global active tab."
  (and (typep tab 'firefox-resource)
       (or (eq tab *active*) (%mode-flag-p (firefox-mode tab) "active"))))

(defun intern-tab-row (ep row)
  (destructuring-bind (id window-id title url mode excerpt) row
    (let* ((key (list ep 'firefox-tab id))
           (item (gethash key *interned*)))
      (if item
          (setf (firefox-window-id item) window-id
                (firefox-title item) title
                (firefox-url item) url
                (firefox-mode item) mode
                (firefox-excerpt item) (if (plusp (length excerpt)) excerpt (firefox-excerpt item)))
          (setf item (make-instance 'firefox-tab :id id :window-id window-id
                                    :title title :url url :mode mode :excerpt excerpt)
                (gethash key *interned*) item))
      item)))

(defun intern-link-row (ep class row)
  (destructuring-bind (id title url mode excerpt) row
    (let* ((key (list ep class id))
           (item (gethash key *interned*)))
      (if item
          (setf (firefox-title item) title (firefox-url item) url
                (firefox-mode item) mode (firefox-excerpt item) excerpt)
          (setf item (make-instance class :id id :window-id ""
                                    :title title :url url :mode mode :excerpt excerpt)
                (gethash key *interned*) item))
      item)))

(defun publish-snapshot (ep snapshot)
  (destructuring-bind (tag active-id tab-rows bookmark-rows history-rows) snapshot
    (declare (ignore tag))
    (setf *tabs* (mapcar (lambda (row) (intern-tab-row ep row)) tab-rows)
          *bookmarks* (mapcar (lambda (row) (intern-link-row ep 'firefox-bookmark row)) bookmark-rows)
          *history* (mapcar (lambda (row) (intern-link-row ep 'firefox-history-entry row)) history-rows)
          *active* (or (find active-id *tabs* :key #'firefox-id :test #'equal) (first *tabs*))
          *message* (format nil "~D tabs, ~D bookmarks, ~D history"
                            (length *tabs*) (length *bookmarks*) (length *history*)))
    (%bump-snapshot-generation)))

(defun firefox-surface-p (entry)
  "Return true when compositor surface ENTRY belongs to Firefox or a Gecko fork."
  (let ((app-id (wm:surface-entry-app-id entry))
        (title (wm:surface-entry-title entry)))
    (or (search "firefox" app-id :test #'char-equal)
        (search "librewolf" app-id :test #'char-equal)
        (search "floorp" app-id :test #'char-equal)
        (search "firefox" title :test #'char-equal)
        (search "librewolf" title :test #'char-equal))))

(defun %surface-matches-title-p (entry expected-title)
  (and (stringp expected-title)
       (plusp (length expected-title))
       (let* ((stitle (wm:surface-entry-title entry))
              (needle (subseq expected-title 0 (min 48 (length expected-title)))))
         (and (plusp (length stitle))
              (search needle stitle :test #'char-equal)))))

(defun focus-firefox-window (&optional expected-title)
  "Reveal and raise the Firefox window matching EXPECTED-TITLE (or the first Firefox surface)."
  (when session:*active-session*
    (let* ((engine (session:session-engine session:*active-session*))
           (candidates (remove-if-not #'firefox-surface-p
                                      (wm:engine-list-all-active-surfaces engine)))
           (entry (or (and expected-title
                           (find-if (lambda (e) (%surface-matches-title-p e expected-title))
                                    candidates))
                      (first candidates)))
           (id (and entry (wm:surface-entry-id entry))))
      (when (and id (session:reveal-window id))
        (wm:engine-raise-window engine id)
        id))))

(defun notify-desktop (title body)
  (let* ((pkg (find-package :generix.notifications))
         (fn (and pkg (find-symbol "PUSH-NOTIFICATION" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (funcall fn title body :source :firefox)))))

(defun workbench-note (row)
  ;; Always quote the data. Never evaluate web content or replace an edited document.
  (destructuring-bind (id window-id title url mode excerpt) row
    (declare (ignore window-id mode))
    (let ((note (with-standard-io-syntax
                  (let ((*print-readably* nil))
                    (format nil "'(:title ~S~%  :url ~S~%  :excerpt ~S)~%" title url excerpt))))
          (window (invoke-command 'open-workbench nil)))
      (when window
        (let ((app (win:native-window-app window)))
          (wb::select-buffer app (generix.editor:make-editor-buffer
                                  :name (format nil "Firefox ~A" id) :text note))
          (ui-focus (ui-app-root app) (wb:workbench-code app))))
      (setf *message* (if window "Note added to Workbench" "Workbench unavailable"))
      note)))

(defun workbench-markdown-note (row)
  "Splice a Firefox tab as clean Markdown into Workbench Notes + clipboard."
  (destructuring-bind (id window-id title url mode excerpt) row
    (declare (ignore window-id mode))
    (let* ((heading (if (plusp (length title)) title url))
           (md (format nil "# ~A~%~%Source: <~A>~%~@[~%> ~A~%~]"
                       heading url (and (plusp (length excerpt)) excerpt)))
           (session session:*active-session*)
           (copied (generix.hal:copy-clipboard-text (and session (session:session-backend session)) md)))
      (let ((window (invoke-command 'open-workbench nil)))
        (when window
          (let ((app (win:native-window-app window)))
            (wb::select-buffer app (generix.editor:make-editor-buffer
                                    :name (format nil "Firefox ~A.md" id) :text md))
            (ui-focus (ui-app-root app) (wb:workbench-code app))))
        (setf *message* (cond ((and window copied) "Markdown clipping added & copied")
                              (window "Markdown clipping added — clipboard copy failed")
                              (copied "Workbench unavailable — Markdown copied")
                              (t "Workbench unavailable — clipboard copy failed")))
        (notify-desktop "Firefox -> Notes" (format nil "~A — ~A" *message* heading))
        md))))

(defun present-row-to-agent (row)
  "Present a Firefox tab row to Generix Agent Desk if loaded."
  (let* ((item (intern-tab-row (endpoint) row))
         (pkg (find-package :generix.agentic))
         (present-fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg)))
         (open-cmd (and pkg (find-symbol "OPEN-AGENTIC-DESK" pkg))))
    (when (and present-fn (fboundp present-fn))
      (ignore-errors (funcall present-fn item)))
    (when (and open-cmd (find-command open-cmd))
      (ignore-errors (invoke-command open-cmd nil)))
    (setf *message* (format nil "Presented ~A to Agent Desk" (display-title item)))
    (notify-desktop "Firefox -> Agent Desk" (display-title item))
    item))

(defun inspect-row-in-desktop (row)
  "Intern a Firefox tab row and open it in the Generix Inspector."
  (let ((item (intern-tab-row (endpoint) row)))
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything item)))
    (setf *message* (format nil "Inspecting ~A" (display-title item)))
    item))

;;; Reverse Firefox->Generix event listener (allowlisted, zero-eval, passive idle).
(defvar *events-lock* (sb-thread:make-mutex :name "Firefox incoming events"))
(defvar *incoming-events* nil)
(defvar *incoming-event-pending-p* nil)
(defvar *event-listener-thread* nil)
(defvar *event-listener-socket* nil)
(defvar *event-listener-running-p* nil)
(defvar *event-listener-path* nil)
(defvar *event-listener-identity* nil)

(defun firefox-event-listener-running-p ()
  "Return true when the passive Firefox->Generix Unix event listener is live."
  (and *event-listener-running-p*
       *event-listener-thread*
       (sb-thread:thread-alive-p *event-listener-thread*)))

(defun enqueue-incoming-event (event)
  (sb-thread:with-mutex (*events-lock*)
    (if (equal "snapshot" (first event))
        (setf *incoming-events*
              (nconc (delete "snapshot" *incoming-events* :key #'first :test #'equal)
                     (list event)))
        (when (< (length *incoming-events*) 32)
          (setf *incoming-events* (nconc *incoming-events* (list event)))))
    (setf *incoming-event-pending-p* t)))

(defun drain-incoming-events ()
  (sb-thread:with-mutex (*events-lock*)
    (prog1 *incoming-events*
      (setf *incoming-events* nil
            *incoming-event-pending-p* nil))))

(defgeneric update-desk (app))
(defgeneric sync-connection-badge (app))

(defun firefox-handle-event (event)
  "Apply one validated incoming Firefox event on the compositor thread."
  (let ((tag (first event)))
    (cond
      ((equal tag "snapshot")
       (setf *status* :connected)
       (publish-snapshot (endpoint) event))
      ((equal tag "hello")
       (setf *status* :connected)
       (firefox-sync-theme nil))
      ((equal tag "splice-workbench")
       (workbench-note (second event)))
      ((equal tag "splice-notes")
       (workbench-markdown-note (second event)))
      ((equal tag "present-agent")
       (present-row-to-agent (second event)))
      ((equal tag "inspect-tab")
       (inspect-row-in-desktop (second event)))
      ((equal tag "open-desk")
       (invoke-command 'open-firefox-bridge nil))
      ((equal tag "cycle-tab-bar")
       (when (fboundp 'firefox-cycle-tab-bar-mode)
         (funcall 'firefox-cycle-tab-bar-mode nil)))
      ((equal tag "open-meta-run")
       (firefox-open-meta-run (second event) (third event)))
      ((equal tag "set-clipboard")
       (let ((backend (and session:*active-session*
                           (session:session-backend session:*active-session*)))
             (text (second event)))
         (when backend
           (ignore-errors (generix.hal:copy-clipboard-text backend text :history :external)))))
      ((equal tag "cycle-theme")
       (let* ((pkg (find-package :generix.theme))
              (cmd (and pkg (find-symbol "SWITCH-THEME" pkg))))
         (when (and cmd (find-command cmd))
           (invoke-command cmd nil))))))
  (mapc #'update-desk *desks*)
  t)

(defun serve-event-peer (peer)
  (let ((line (receive-line peer :timeout *firefox-event-read-timeout*
                            :max-bytes *firefox-event-max-bytes*)))
    (let ((event (decode-event line)))
      (enqueue-incoming-event event)
      (send-line peer (format nil "(\"ok\")~%")))))

(defun %firefox-event-listener-step (socket)
  "Accept and handle one incoming Firefox event connection. Reload-safe symbol dispatch target."
  (handler-case
      (let ((peer (sock:socket-accept socket)))
        (unwind-protect
             (ignore-errors (serve-event-peer peer))
          (ignore-errors (sock:socket-close peer))))
    (error ()
      (when *event-listener-running-p*
        (sleep 0.05)))))

(defun %firefox-event-listener-loop (socket)
  (unwind-protect
       (loop while (and *event-listener-running-p* (eq socket *event-listener-socket*))
             do (funcall '%firefox-event-listener-step socket))
    (ignore-errors (sock:socket-close socket))))

(defun firefox-stop-event-listener ()
  "Stop the passive Firefox->Generix reverse event listener and unlink its socket."
  (setf *event-listener-running-p* nil)
  (let ((sock *event-listener-socket*)
        (thread *event-listener-thread*)
        (path *event-listener-path*)
        (identity *event-listener-identity*))
    (setf *event-listener-socket* nil
          *event-listener-thread* nil
          *event-listener-path* nil
          *event-listener-identity* nil)
    (generix.local-listener:close-listener sock path identity)
    (when (and thread (sb-thread:thread-alive-p thread)
               (not (eq thread sb-thread:*current-thread*)))
      (ignore-errors (sb-thread:terminate-thread thread))))
  (when (fboundp 'firefox-modeline-cleanup)
    (ignore-errors (funcall 'firefox-modeline-cleanup)))
  t)

(defun firefox-start-event-listener (&key path sync-if-present-p restart-p)
  "Start the passive Unix domain listener for Firefox->Generix events and live tab pushes.
Returns the bound socket path or NIL if startup fails. Safe to call repeatedly or after live reloads."
  (let ((target (namestring (or path (events-socket-path)))))
    (when (firefox-event-listener-running-p)
      (if (and (not restart-p) (equal target *event-listener-path*))
          (return-from firefox-start-event-listener *event-listener-path*)
          (firefox-stop-event-listener)))
    (when (or *event-listener-socket* *event-listener-thread*)
      (firefox-stop-event-listener))
    (let ((socket (make-instance 'sock:local-socket :type :stream)))
      (handler-case
          (progn
            (setf *event-listener-identity* (generix.local-listener:bind-listener socket target 8)
                  *event-listener-socket* socket
                  *event-listener-path* target
                  *event-listener-running-p* t
                  *event-listener-thread*
                  (sb-thread:make-thread
                   (lambda () (funcall '%firefox-event-listener-loop socket))
                   :name "Generix Firefox event listener"))
            (when (and sync-if-present-p (bridge-socket-p (endpoint)))
              (refresh-firefox)
              (firefox-sync-theme nil))
            target)
        (error ()
          (if (eq socket *event-listener-socket*)
              (firefox-stop-event-listener)
              (ignore-errors (sock:socket-close socket)))
          nil)))))

;;; One bounded FIFO. UI polling does 0 B allocation while idle, and never blocks.
(defstruct request endpoint transport timeout operation payload expected-title result)
(defvar *job* nil)
(defvar *queue* nil)

(defun firefox-busy-p ()
  "Return true while an asynchronous outbound Firefox request is in flight."
  (not (null *job*)))

(defun run-request (job)
  (let* ((*firefox-timeout* (request-timeout job))
         (op (request-operation job))
         (result
           (handler-case
               (sb-ext:with-timeout *firefox-timeout*
                 (decode-reply op (funcall (request-transport job)
                                           (request-endpoint job) op (request-payload job))))
             (oversized-reply () :oversized)
             (sb-ext:timeout () :timeout)
             (error () :failed))))
    (sb-ext:compare-and-swap (request-result job) nil result)))

(defun start-request (job)
  (setf *job* job)
  (dolist (app *desks*) (sync-connection-badge app))
  (handler-case
      (sb-thread:make-thread (lambda () (run-request job)) :name "Firefox bridge request")
    (error () (setf (request-result job) :failed))))

(defun submit (operation payload &key expected-title)
  (let ((ep (endpoint)))
    (when (and (eq *firefox-transport* 'socket-transport)
               (not (bridge-socket-p ep)))
      (setf *status* :offline *message* *offline-message*)
      (mapc #'update-desk *desks*)
      (return-from submit nil)))
  (when (member operation '(:snapshot :theme))
    (setf *queue* (delete operation *queue* :key #'request-operation)))
  (when (< (length *queue*) 12)
    (let ((job (make-request :endpoint (endpoint) :transport *firefox-transport*
                             :timeout *firefox-timeout* :operation operation
                             :payload payload :expected-title expected-title)))
      (if *job* (setf *queue* (nconc *queue* (list job))) (start-request job))
      t)))

(defun refresh-firefox ()
  "Schedule an asynchronous Firefox snapshot refresh. Leaves last good rows intact if offline."
  (unless (and *job* (eq :snapshot (request-operation *job*)))
    (submit :snapshot (wire-sexp '("snapshot")))))

(defun poll-firefox ()
  "Publish finished outbound jobs and incoming Firefox events on the compositor thread.
Zero allocation when idle; never blocks."
  (let ((did-work nil))
    (when *incoming-event-pending-p*
      (dolist (ev (drain-incoming-events))
        (ignore-errors (firefox-handle-event ev))
        (setf did-work t)))
    (when (and *job* (request-result *job*))
      (sb-thread:barrier (:read))
      (let* ((job *job*) (result (request-result job)) (op (request-operation job)))
        (setf *job* nil)
        (when *queue* (start-request (pop *queue*)))
        (cond
          ((eq result :oversized)
           (setf *status* :connected
                 *message* "Firefox reply exceeds 512 KiB. Kept the previous view."))
          ((keywordp result)
           (unless (eq *status* :offline) (%bump-snapshot-generation))
           (setf *status* :offline
                 *message* (if (eq result :timeout)
                               "Timed out. Check the Firefox Generix Bridge extension."
                               *offline-message*)))
          (t
           (unless (eq *status* :connected) (%bump-snapshot-generation))
           (setf *status* :connected)
           (ecase op
             (:snapshot (publish-snapshot (request-endpoint job) result))
             (:focus
              (let ((title (or (and (stringp (second result)) (plusp (length (second result)))
                                    (second result))
                               (request-expected-title job))))
                (focus-firefox-window title)
                (refresh-firefox)))
             ((:tab-step :focus-index :detach)
              (let ((title (and (stringp (second result)) (second result))))
                (focus-firefox-window title)
                (refresh-firefox)))
             ((:open :navigate :reopen)
              (let ((title (and (stringp (third result)) (third result))))
                (focus-firefox-window title)
                (refresh-firefox)))
             ((:close :toggle-pin :toggle-mute :duplicate) (refresh-firefox))
             ((:history-step :reload) nil)
             (:theme (setf *message* "Theme applied in Firefox"))
             (:splice (workbench-note (second result))))))
        (mapc #'update-desk *desks*)
        (setf did-work t)))
    did-work))

(defun poll-firefox-session (session)
  "Session step poller: checks two booleans (0 B idle) and drains pending Firefox work."
  (declare (ignore session))
  (when (or *job* *incoming-event-pending-p*)
    (poll-firefox)))

(session:register-session-poller :firefox-bridge 'poll-firefox-session)

;;; Live Firefox WebExtension theme palette mapping across all Generix themes.
(defun css-color (rgba)
  (format nil "#~6,'0X" (ash rgba -8)))

(defparameter *litho-firefox-palettes*
  '((:litho-stone
     :frame #xEFECE3FF
     :frame-inactive #xE6E1D5FF
     :tab-bg-text #x161614FF
     :toolbar #xF4F1E8FF
     :toolbar-text #x161614FF
     :field #xFDFBF5FF
     :field-text #x161614FF
     :field-border #xD6D0C2FF
     :accent #xD44D28FF
     :on-accent #xFDFBF5FF
     :tab-selected #xFDFBF5FF
     :tab-text #x161614FF
     :hairline #xD6D0C2FF
     :hover #xE0DBCEFF)
    (:litho-botanical
     :frame #xECF0E9FF
     :frame-inactive #xE1E7DCFF
     :tab-bg-text #x1C2B23FF
     :toolbar #xF2F5EEFF
     :toolbar-text #x1C2B23FF
     :field #xFCFCF8FF
     :field-text #x1C2B23FF
     :field-border #xCFD7C9FF
     :accent #xCC4E28FF
     :on-accent #xFCFCF8FF
     :tab-selected #xFCFCF8FF
     :tab-text #x1C2B23FF
     :hairline #xCFD7C9FF
     :hover #xDCE3D7FF)
    (:litho-charcoal
     :frame #x0C0D0BFF
     :frame-inactive #x131411FF
     :tab-bg-text #xF0ECE0FF
     :toolbar #x1C1E19FF
     :toolbar-text #xF0ECE0FF
     :field #x131411FF
     :field-text #xF0ECE0FF
     :field-border #x2E3129FF
     :accent #xF0673EFF
     :on-accent #x131411FF
     :tab-selected #x1C1E19FF
     :tab-text #xF0ECE0FF
     :hairline #x272A23FF
     :hover #x272A23FF))
  "Curated Firefox WebExtension palettes for Generix's Chroma Lithograph themes.")

(defun %theme-palette-plist (theme)
  (let ((curated (cdr (assoc (theme-name theme) *litho-firefox-palettes* :test #'eq))))
    (when curated (return-from %theme-palette-plist curated)))
  (let* ((well (theme-well-base theme))
         (well-fg (theme-well-fg theme))
         (chrome (theme-chrome-base theme))
         (chrome-fg (bevel-ramp-fg (theme-chrome-ramp theme)))
         (light-p (theme-well-light-p theme))
         (accent (if (litho-theme-p theme)
                     (theme-signal-accent theme)
                     (theme-active-base theme)))
         (on-accent (auto-contrast-fg accent))
         (hairline (theme-hairline theme))
         (frame (if (litho-theme-p theme)
                    (theme-surface-0 theme)
                    (if light-p (theme-gutter-bg theme) (bevel-ramp-lo (theme-chrome-ramp theme))))))
    (list :frame frame
          :frame-inactive chrome
          :tab-bg-text (auto-contrast-fg frame)
          :toolbar chrome
          :toolbar-text chrome-fg
          :field well
          :field-text well-fg
          :field-border hairline
          :accent accent
          :on-accent on-accent
          :tab-selected (if light-p well (bevel-ramp-hi (theme-chrome-ramp theme)))
          :tab-text (if light-p well-fg chrome-fg)
          :hairline hairline
          :hover (if light-p (theme-well-dim-bg theme) (bevel-ramp-hi (theme-chrome-ramp theme))))))

(defun firefox-theme-colors (&optional name)
  "Return a flat key/hex-color list compatible with Firefox's browser.theme.update() API."
  (let* ((theme (if name (find-theme name) (active-theme)))
         (p (cond (theme (%theme-palette-plist theme))
                  ((and name (assoc name *litho-firefox-palettes* :test #'eq))
                   (cdr (assoc name *litho-firefox-palettes* :test #'eq)))
                  (t nil))))
    (when p
      (list "frame" (css-color (getf p :frame))
            "frame_inactive" (css-color (getf p :frame-inactive))
            "tab_background_text" (css-color (getf p :tab-bg-text))
            "toolbar" (css-color (getf p :toolbar))
            "toolbar_text" (css-color (getf p :toolbar-text))
            "toolbar_field" (css-color (getf p :field))
            "toolbar_field_text" (css-color (getf p :field-text))
            "toolbar_field_border" (css-color (getf p :field-border))
            "toolbar_field_border_focus" (css-color (getf p :accent))
            "toolbar_top_separator" (css-color (getf p :hairline))
            "toolbar_bottom_separator" (css-color (getf p :hairline))
            "tab_line" (css-color (getf p :accent))
            "tab_selected" (css-color (getf p :tab-selected))
            "tab_text" (css-color (getf p :tab-text))
            "popup" (css-color (getf p :field))
            "popup_text" (css-color (getf p :field-text))
            "popup_border" (css-color (getf p :hairline))
            "popup_highlight" (css-color (getf p :accent))
            "popup_highlight_text" (css-color (getf p :on-accent))
            "sidebar" (css-color (getf p :toolbar))
            "sidebar_text" (css-color (getf p :toolbar-text))
            "sidebar_border" (css-color (getf p :hairline))
            "icons" (css-color (getf p :toolbar-text))
            "icons_attention" (css-color (getf p :accent))
            "button_background_hover" (css-color (getf p :hover))
            "button_background_active" (css-color (getf p :field-border))))))

;;; Commands.
(defun tab-key (item)
  (typecase item
    (firefox-tab (values (firefox-id item) (firefox-window-id item) (firefox-title item)))
    (integer (values (write-to-string item :base 10 :radix nil) nil nil))
    (string (when (and (< 0 (length item) 128)
                       (every (lambda (c) (>= (char-code c) 32)) item))
              (values item nil nil)))))

(define-command firefox-focus-tab ((item firefox-tab)) ()
  "Activate a Firefox tab by presentation or ID and reveal/raise its Generix window."
  (multiple-value-bind (id win-id title) (tab-key (or item *active*))
    (when id
      (submit :focus (wire-sexp (list "focus-tab" id win-id))
              :expected-title title))))

(define-command firefox-close-tab ((item firefox-tab)) ()
  "Close a Firefox tab by presentation or ID."
  (multiple-value-bind (id win-id title) (tab-key (or item *active*))
    (declare (ignore win-id title))
    (when id
      (submit :close (wire-sexp (list "close-tab" id))))))

(defun %url-encode (text)
  (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (with-output-to-string (out)
      (loop for b across bytes do
        (let ((ch (code-char b)))
          (cond
            ((or (<= #x30 b #x39) (<= #x41 b #x5a) (<= #x61 b #x7a)
                 (member ch '(#\- #\_ #\. #\~)))
             (write-char ch out))
            ((= b #x20) (write-char #\+ out))
            (t (format out "%~2,'0X" b))))))))

(defun %looks-like-host-p (text)
  (and (plusp (length text))
       (not (find #\Space text))
       (not (find #\Tab text))
       (every (lambda (c) (> (char-code c) 32)) text)
       (or (uiop:string-prefix-p "localhost" text)
           (position #\. text)
           (position #\: text))))

(defun %local-host-p (text)
  (let* ((slash (position #\/ text))
         (hostport (if slash (subseq text 0 slash) text))
         (colon (position #\: hostport))
         (host (if colon (subseq hostport 0 colon) hostport)))
    (or (string-equal host "localhost")
        (uiop:string-suffix-p (string-downcase host) ".lan")
        (uiop:string-suffix-p (string-downcase host) ".local")
        (and (plusp (length host))
             (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host)))))

(defun firefox-resolve-url-or-search (query)
  "Resolve QUERY into a validated HTTP(S) URL via direct URL, search prefix, bare domain, or default search."
  (let ((trimmed (and (stringp query)
                      (string-trim '(#\Space #\Tab #\Return #\Newline) query))))
    (when (and trimmed (plusp (length trimmed)))
      (cond
        ((safe-http-url-p trimmed) trimmed)
        (t
         (let* ((sp (position #\Space trimmed))
                (prefix (and sp (subseq trimmed 0 sp)))
                (rest (and sp (string-left-trim '(#\Space #\Tab) (subseq trimmed (1+ sp)))))
                (engine (and prefix rest (plusp (length rest))
                             (assoc prefix *firefox-search-engines* :test #'string-equal))))
           (cond
             (engine (format nil (cdr engine) (%url-encode rest)))
             ((%looks-like-host-p trimmed)
              (let ((candidate (format nil "~A://~A"
                                       (if (%local-host-p trimmed) "http" "https")
                                       trimmed)))
                (when (safe-http-url-p candidate) candidate)))
             (t (format nil *firefox-default-search-url* (%url-encode trimmed))))))))))

(define-command firefox-open-url ((target firefox-resource)) ()
  "Open a validated HTTP(S) URL or presented Firefox location in a new Firefox tab."
  (let ((url (if (typep target 'firefox-resource) (firefox-url target) target)))
    (when (safe-http-url-p url)
      (submit :open (wire-sexp (list "open-url" url))))))

(define-command firefox-navigate-tab ((target firefox-resource)) ()
  "Navigate the active Firefox tab to a validated HTTP(S) URL or presented location."
  (let ((url (if (typep target 'firefox-resource) (firefox-url target) target)))
    (when (safe-http-url-p url)
      (submit :navigate (wire-sexp (list "navigate-tab" url nil))))))

(define-command firefox-tab-next ((ignored presentation-object)) ()
  "Switch to the next tab in the active Firefox window."
  (declare (ignore ignored))
  (submit :tab-step (wire-sexp '("tab-step" "next"))))

(define-command firefox-tab-prev ((ignored presentation-object)) ()
  "Switch to the previous tab in the active Firefox window."
  (declare (ignore ignored))
  (submit :tab-step (wire-sexp '("tab-step" "prev"))))

(define-command firefox-focus-tab-index ((index presentation-object)) ()
  "Switch to the 1-based tab INDEX (1..999) in the active Firefox window."
  (let ((idx (typecase index
               (integer index)
               (string (ignore-errors (parse-integer index :junk-allowed nil)))
               (t nil))))
    (when (and (integerp idx) (<= 1 idx 999))
      (submit :focus-index (wire-sexp (list "focus-tab-index" idx))))))

(define-command firefox-reopen-tab ((ignored presentation-object)) ()
  "Reopen the most recently closed Firefox tab."
  (declare (ignore ignored))
  (submit :reopen (wire-sexp '("reopen-tab"))))

(define-command firefox-history-back ((ignored presentation-object)) ()
  "Navigate the active Firefox tab backward in history."
  (declare (ignore ignored))
  (submit :history-step (wire-sexp '("history-step" "back"))))

(define-command firefox-history-forward ((ignored presentation-object)) ()
  "Navigate the active Firefox tab forward in history."
  (declare (ignore ignored))
  (submit :history-step (wire-sexp '("history-step" "forward"))))

(define-command firefox-reload-tab ((bypass-cache presentation-object)) ()
  "Reload the active Firefox tab. Pass non-NIL to bypass cache."
  (submit :reload (wire-sexp (list "reload-tab" (not (null bypass-cache))))))

(define-command firefox-toggle-pin ((item firefox-tab)) ()
  "Toggle pinned state on a Firefox tab (or the active tab when NIL)."
  (multiple-value-bind (id win-id title) (tab-key item)
    (declare (ignore win-id title))
    (submit :toggle-pin (wire-sexp (list "toggle-pin" id)))))

(define-command firefox-toggle-mute ((item firefox-tab)) ()
  "Toggle muted audio state on a Firefox tab (or the active tab when NIL)."
  (multiple-value-bind (id win-id title) (tab-key item)
    (declare (ignore win-id title))
    (submit :toggle-mute (wire-sexp (list "toggle-mute" id)))))

(define-command firefox-duplicate-tab ((item firefox-tab)) ()
  "Duplicate a Firefox tab (or the active tab when NIL)."
  (multiple-value-bind (id win-id title) (tab-key item)
    (declare (ignore win-id title))
    (submit :duplicate (wire-sexp (list "duplicate-tab" id)))))

(define-command firefox-detach-tab ((item firefox-tab)) ()
  "Detach a Firefox tab into its own new browser window."
  (multiple-value-bind (id win-id title) (tab-key item)
    (declare (ignore win-id title))
    (submit :detach (wire-sexp (list "detach-tab" id)))))

(defun firefox-execute-web-query (query &key (new-tab-p :auto))
  "Resolve QUERY as a URL or search engine query and open or navigate in Firefox.
When NEW-TAB-P is :AUTO, honors *FIREFOX-META-RUN-TARGET* and resets it to :NEW-TAB."
  (let* ((open-new (if (eq new-tab-p :auto)
                       (not (eq *firefox-meta-run-target* :current-tab))
                       (not (null new-tab-p))))
         (url (firefox-resolve-url-or-search query)))
    (setf *firefox-meta-run-target* :new-tab)
    (when url
      (if open-new
          (firefox-open-url url)
          (firefox-navigate-tab url))
      url)))

(defun firefox-open-meta-run (&optional (mode "open-new") (prefill ""))
  "Open Generix Meta-Run in Web omnibox mode for Firefox (summoned by o/O/go/T/b)."
  (setf *firefox-meta-run-target*
        (if (member mode '("open-current" "edit-url") :test #'string-equal)
            :current-tab
            :new-tab))
  (let* ((pkg (find-package :generix.palette))
         (fn (and pkg (find-symbol "META-RUN-OPEN-WITH-PREFIX" pkg)))
         (query (if (and (stringp prefill) (plusp (length prefill)))
                    (format nil "%~A" prefill)
                    "%")))
    (when (and fn (fboundp fn))
      (funcall fn query))))

(define-command firefox-sync-theme ((theme-name presentation-object)) ()
  "Push a Generix theme palette to Firefox via browser.theme.update(). NIL uses the active theme."
  (let* ((colors (firefox-theme-colors theme-name))
         (resolved-name (or theme-name (and (active-theme) (theme-name (active-theme))))))
    (when colors
      (submit :theme (wire-sexp (list "sync-theme" colors
                                      (if resolved-name
                                          (string-downcase (symbol-name resolved-name))
                                          "")))))))

(defun on-generix-theme-switched (theme-name)
  "Called by the desktop theme switcher to repaint Browser Desks and live Firefox chrome."
  (dolist (app *desks*) (ui-invalidate (ui-app-root app) :layout t))
  (when (or (firefox-connected-p) (bridge-socket-p (endpoint)))
    (firefox-sync-theme theme-name)))

(define-command firefox-splice-tab-to-workbench ((item firefox-tab)) ()
  "Fetch a fresh page/selection excerpt from Firefox and open a quoted Workbench note."
  (multiple-value-bind (id win-id title) (tab-key item)
    (declare (ignore win-id title))
    (when (or id (null item))
      (submit :splice (wire-sexp (list "splice-tab" id))))))

(defun %ytm-like-exchange (op-string &key (timeout 1))
  (let ((ep (endpoint)))
    (when (and (eq *firefox-transport* 'socket-transport)
               (not (bridge-socket-p ep)))
      (return-from %ytm-like-exchange nil))
    (let ((*firefox-timeout* timeout))
      (handler-case
          (sb-ext:with-timeout timeout
            (let ((reply (decode-reply :ytm-like
                           (funcall *firefox-transport* ep :ytm-like
                                    (wire-sexp (list op-string))))))
              (cond ((equal (second reply) "liked") :liked)
                    ((equal (second reply) "unliked") :unliked)
                    (t nil))))
        (error () nil)))))

(defun firefox-ytm-like-state (&key (timeout 1))
  "Query the active Firefox YouTube Music tab's Like button state.
Returns :LIKED, :UNLIKED, or NIL when the bridge or YTM tab is unavailable."
  (%ytm-like-exchange "ytm-like-state" :timeout timeout))

(defun firefox-ytm-toggle-like (&key (timeout 1))
  "Toggle the Like button on the active Firefox YouTube Music tab.
Returns the resulting :LIKED or :UNLIKED state, or NIL when unavailable."
  (%ytm-like-exchange "ytm-toggle-like" :timeout timeout))

(defun firefox-palette-candidates ()
  "Return Meta-Run fuzzy candidates for live Firefox tabs, bookmarks, and history with zero wait.
Tabs: Enter focuses, Shift+Enter detaches to a new window, Ctrl+Enter closes.
Bookmarks/History: Enter opens (respecting *FIREFOX-META-RUN-TARGET*), Shift+Enter flips current/new tab."
  (let ((seen-urls (make-hash-table :test 'equal)))
    (dolist (tab *tabs*) (setf (gethash (firefox-url tab) seen-urls) t))
    (append
     (loop for resource in *tabs*
           collect
           (let ((item resource))
             (make-instance 'generix.palette:palette-item
                            :kind :firefox-tab
                            :label (format nil "~A~A~A~A~A"
                                           (display-title item)
                                           (if (eq item *active*) "  [active]" "")
                                           (if (firefox-tab-pinned-p item) "  [pinned]" "")
                                           (cond ((firefox-tab-muted-p item) "  [muted]")
                                                 ((firefox-tab-audible-p item) "  [audio]")
                                                 (t ""))
                                           (if (firefox-tab-loading-p item) "  [loading]" ""))
                            :detail (firefox-url item)
                            :object item
                            :action-fn (lambda ()
                                         (setf *firefox-meta-run-target* :new-tab)
                                         (invoke-command 'firefox-focus-tab item))
                            :shift-action-fn (lambda ()
                                               (setf *firefox-meta-run-target* :new-tab)
                                               (invoke-command 'firefox-detach-tab item))
                            :ctrl-action-fn (lambda ()
                                              (setf *firefox-meta-run-target* :new-tab)
                                              (invoke-command 'firefox-close-tab item)))))
     (loop for resource in *bookmarks*
           collect
           (let ((item resource))
             (setf (gethash (firefox-url item) seen-urls) t)
             (make-instance 'generix.palette:palette-item
                            :kind :firefox-bookmark
                            :label (format nil "~A  [bookmark]" (display-title item))
                            :detail (firefox-url item)
                            :object item
                            :action-fn (lambda ()
                                         (let ((cur (eq *firefox-meta-run-target* :current-tab)))
                                           (setf *firefox-meta-run-target* :new-tab)
                                           (invoke-command (if cur 'firefox-navigate-tab 'firefox-open-url) item)))
                            :shift-action-fn (lambda ()
                                               (let ((cur (eq *firefox-meta-run-target* :current-tab)))
                                                 (setf *firefox-meta-run-target* :new-tab)
                                                 (invoke-command (if cur 'firefox-open-url 'firefox-navigate-tab) item))))))
     (loop for resource in *history*
           unless (gethash (firefox-url resource) seen-urls)
             collect
             (let ((item resource))
               (setf (gethash (firefox-url item) seen-urls) t)
               (make-instance 'generix.palette:palette-item
                              :kind :firefox-history
                              :label (format nil "~A  [history]" (display-title item))
                              :detail (firefox-url item)
                              :object item
                              :action-fn (lambda ()
                                           (let ((cur (eq *firefox-meta-run-target* :current-tab)))
                                             (setf *firefox-meta-run-target* :new-tab)
                                             (invoke-command (if cur 'firefox-navigate-tab 'firefox-open-url) item)))
                              :shift-action-fn (lambda ()
                                                 (let ((cur (eq *firefox-meta-run-target* :current-tab)))
                                                   (setf *firefox-meta-run-target* :new-tab)
                                                   (invoke-command (if cur 'firefox-open-url 'firefox-navigate-tab) item)))))))))

;;; Retained Firefox Browser Desk.
(defclass firefox-bridge-app (ui-window-app)
  ((filter :accessor desk-filter) (tabs :accessor desk-tabs)
   (tables :accessor desk-tables) (preview :accessor desk-preview)
   (badge :accessor desk-badge)
   (message :initform (make-instance 'ui-label :color-role :well :font :mono-small :weight 1)
            :reader desk-message)
   (focus :accessor desk-focus) (detach-btn :accessor desk-detach-btn)
   (close-btn :accessor desk-close-btn)
   (splice :accessor desk-splice) (open :accessor desk-open)
   (tab-bar-btn :accessor desk-tab-bar-btn))
  (:default-initargs :title "Firefox  /  Browser Desk")
  (:documentation "Native Generix Browser Desk for live Firefox tabs, bookmarks, history, and theme sync."))

(defclass preview (ui-node)
  ((item :accessor preview-item :initform nil))
  (:documentation "Right-hand detail and live Firefox palette preview pane."))

(defmethod sync-connection-badge ((app firefox-bridge-app))
  (when (slot-boundp app 'badge)
    (let* ((badge (desk-badge app))
           (cap (cond (*job* "WORKING") ((firefox-connected-p) "CONNECTED") (t "OFFLINE")))
           (role (cond (*job* :warn) ((firefox-connected-p) :ok) (t :err))))
      (setf (ui-badge-caption badge) cap
            (ui-badge-led-role badge) role
            (ui-badge-color-role badge) :well))))

(defun wrap-lines (text width limit)
  (loop with start = 0 repeat limit while (< start (length text))
        for end = (min (length text) (+ start width))
        for split = (if (= end (length text)) end
                        (or (position #\Space text :start (1+ start) :end end :from-end t) end))
        collect (subseq text start split)
        do (setf start (if (and (< split (length text)) (char= (char text split) #\Space))
                           (1+ split) split))))

(defmethod ui-render ((node preview) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (width (ui-w node)) (height (ui-h node))
         (litho (litho-theme-p theme))
         (col (+ x 16)) (line (+ y 13)) (room (max 4 (floor (- width 32) 9)))
         (item (preview-item node)) (fg (theme-well-fg theme))
         (accent (if litho (theme-signal-accent theme) (theme-syn-kw theme))))
    (if litho
        (progn
          (canvas-fill-rect c x y width height (theme-well-base theme))
          (canvas-stroke-rect c x y width height 1 (theme-hairline theme)))
        (let ((r (theme-chrome-ramp theme)))
          (paint-bevel c x y width height (theme-well-base theme)
                       (bevel-ramp-hi r) (bevel-ramp-lo r) :bevel 1 :sunken-p t)))
    (with-widget-clip (c (+ x 2) (+ y 2) (max 0 (- width 4)) (max 0 (- height 4)))
      (labels ((draw-line (text color &optional (step 21))
                 (canvas-draw-text c (truncate-text text room) col line color :font :mono)
                 (incf line step))
               (rule ()
                 (canvas-fill-rect c col line (max 0 (- width 32)) 1 (theme-hairline theme))
                 (incf line 14)))
        (if item
            (progn
              (draw-line (typecase item
                           (firefox-tab (format nil "TAB ~A~A" (firefox-id item)
                                                (if (eq item *active*) "   /   ACTIVE" "")))
                           (firefox-bookmark "BOOKMARK")
                           (t "HISTORY"))
                         accent 26)
              (draw-line (display-title item) fg)
              (dolist (s (wrap-lines (firefox-url item) room 2))
                (draw-line s (theme-syn-str theme)))
              (when (typep item 'firefox-tab)
                (incf line 8)
                (draw-line (format nil "Window ~A  /  ~A"
                                   (firefox-window-id item)
                                   (if (plusp (length (firefox-mode item))) (firefox-mode item) "tab"))
                           fg)
                (when (plusp (length (firefox-excerpt item)))
                  (incf line 8)
                  (dolist (s (wrap-lines (firefox-excerpt item) room 4))
                    (draw-line s fg 18)))))
            (draw-line "Select a tab, bookmark, or history entry" fg))
        (incf line 14)
        (rule)
        (draw-line (format nil "FIREFOX THEME   /   ~A" (theme-name theme)) accent 26)
        (let ((p (%theme-palette-plist theme)))
          (loop for (label key) in '(("frame" :frame) ("toolbar" :toolbar)
                                     ("field" :field) ("accent" :accent)
                                     ("tab_selected" :tab-selected))
                while (< line (- (+ y height) 24))
                for color = (getf p key)
                do (canvas-fill-rect c col (+ line 2) 29 14 color)
                   (canvas-stroke-rect c col (+ line 2) 29 14 1 (theme-hairline theme))
                   (draw-line (format nil "     ~A  ~A" label (css-color color)) fg 22)))))))

(defun selected-item (app)
  (ui-value (nth (ui-selected-index (desk-tabs app)) (desk-tables app))))

(defun address (app)
  (let ((query (ui-value (desk-filter app))))
    (if (safe-http-url-p query) query (selected-item app))))

(defun update-selection (app)
  (let* ((item (selected-item app))
         (tabp (typep item 'firefox-tab))
         (preview (desk-preview app)))
    (setf (preview-item preview) item
          (ui-enabled-p (desk-focus app)) tabp
          (ui-enabled-p (desk-detach-btn app)) tabp
          (ui-enabled-p (desk-close-btn app)) tabp
          (ui-enabled-p (desk-splice app)) tabp
          (ui-enabled-p (desk-open app)) (not (null (address app))))
    (ui-invalidate preview)))

(defun site (url)
  (let* ((marker (search "://" url)) (start (if marker (+ marker 3) 0)))
    (subseq url start (position #\/ url :start start))))

(defmethod update-desk ((app firefox-bridge-app))
  (let ((query (ui-value (desk-filter app))))
    (loop for table in (desk-tables app) for items in (list *tabs* *bookmarks* *history*)
          for rows = (loop for item in items
                           when (or (search query (firefox-title item) :test #'char-equal)
                                    (search query (firefox-url item) :test #'char-equal))
                             collect (list item (display-title item) (site (firefox-url item))))
          do (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows))
             (unless (assoc (ui-value table) rows)
               (setf (ui-value table) (if (assoc *active* rows) *active* (caar rows)))))
    (sync-connection-badge app)
    (when (and (slot-boundp app 'tab-bar-btn) (fboundp 'firefox-tab-bar-mode))
      (setf (ui-label-text (desk-tab-bar-btn app))
            (format nil "Tab Bar: ~A" (string-capitalize (symbol-name (funcall 'firefox-tab-bar-mode))))))
    (setf (ui-label-text (desk-message app)) *message*)
    (update-selection app)
    (ui-invalidate (ui-app-root app))))

(defmethod initialize-instance :after ((app firefox-bridge-app) &key)
  (labels ((button (id label action &key primary hint)
             (make-instance 'ui-button :id id :label label :primary primary :hint hint
               :on-click (lambda ()
                           (funcall action)
                           (ui-invalidate (ui-app-root app)))))
           (open-address () (firefox-open-url (address app)))
           (select (table) (declare (ignore table)) (update-selection app)))
    (let* ((tables (loop for name in '(:tabs :bookmarks :history)
                         collect (make-instance 'ui-table :id name :fit-viewport-p t :min-w 200
                                                :headers '("Title" "Site")
                                                :action #'select)))
           (tabs (make-instance 'ui-tab-view :id :tabs :min-w 190
                   :titles '("Tabs" "Bookmarks" "History")
                   :on-change (lambda (n old new)
                                (declare (ignore n old new))
                                (when (slot-boundp app 'tables) (update-selection app)))
                   :children (loop for table in tables
                                   collect (make-instance 'ui-scroll-view :shrink-p t :min-w 190 :min-h 80
                                                          :children (list table)))))
           (filter (make-instance 'ui-text-input :id :filter :value "" :weight 1
                                   :on-change (lambda (n val)
                                                (declare (ignore n val))
                                                (when (slot-boundp app 'tables) (update-desk app)))
                                   :action (lambda (node) (declare (ignore node)) (open-address))))
           (badge (make-instance 'ui-badge :id :connection-badge :surface :sunken-well
                                 :caption "OFFLINE" :led-role :err :color-role :well
                                 :font :mono :min-w 128 :min-h 24
                                 :hint "Firefox bridge connection status"))
           (preview (make-instance 'preview :id :preview :min-w 180 :min-h 80))
           (focus (button :focus "Focus Tab" (lambda () (firefox-focus-tab (selected-item app)))
                          :primary t :hint "Activate selected Firefox tab and raise its window"))
           (detach-btn (button :detach-tab "Split Window"
                               (lambda () (firefox-detach-tab (selected-item app)))
                               :hint "Split selected Firefox tab out into a new browser window"))
           (close-btn (button :close-tab "Close Tab" (lambda () (firefox-close-tab (selected-item app)))
                              :hint "Close selected Firefox tab"))
           (open (button :open "Open URL" #'open-address :hint "Open URL or selected bookmark in Firefox"))
           (sync (button :sync "Sync Theme" (lambda () (firefox-sync-theme nil))
                         :hint "Push active Generix theme palette to Firefox"))
           (tab-bar-btn (button :tab-bar-mode "Tab Bar: Modeline"
                                (lambda ()
                                  (when (fboundp 'firefox-cycle-tab-bar-mode)
                                    (funcall 'firefox-cycle-tab-bar-mode nil))
                                  (update-desk app))
                                :hint "Cycle Firefox window tab bar (:modeline / :full / :hidden)"))
           (splice (button :splice "Splice to Workbench"
                           (lambda () (firefox-splice-tab-to-workbench (selected-item app)))
                           :hint "Splice selected tab excerpt into Workbench")))
      (setf (desk-filter app) filter (desk-tabs app) tabs (desk-tables app) tables
            (desk-preview app) preview (desk-badge app) badge
            (desk-focus app) focus (desk-detach-btn app) detach-btn
            (desk-close-btn app) close-btn
            (desk-splice app) splice (desk-open app) open
            (desk-tab-bar-btn app) tab-bar-btn)
      (ui-attach (ui-app-root app)
        (make-instance 'ui-vstack :padding 10 :gap 8 :children
          (list (make-instance 'ui-hstack :padding 0 :gap 8 :children
                  (list badge (make-instance 'ui-label :text "Filter or URL")
                        filter (button :refresh "Refresh" #'refresh-firefox
                                       :hint "Refresh live Firefox tabs and bookmarks")))
                (make-instance 'ui-split-pane :min-w 300 :min-h 80 :weight 1 :children (list tabs preview))
                (make-instance 'ui-hstack :padding 0 :gap 6 :children
                  (list focus detach-btn close-btn open sync tab-bar-btn splice))
                (make-instance 'ui-readout-strip :padding 3 :gap 4 :children (list (desk-message app))))))
      (push app *desks*)
      (refresh-firefox)
      (update-desk app)
      (ui-focus (ui-app-root app) filter))))

(defmethod win:app-window-closing :after ((app firefox-bridge-app) window)
  (declare (ignore window))
  (setf *desks* (delete app *desks*)))

(define-application firefox-bridge (:title "Firefox Browser Desk" :default-activity :dev)
  "Browse live Firefox tabs, bookmarks and history."
  (make-instance 'firefox-bridge-app))

(define-command open-firefox-bridge ((object presentation-object)) ()
  "Open the native Firefox Browser Desk."
  (declare (ignore object))
  (let ((s session:*active-session*))
    (when s
      (let ((win (win:launch-application 'firefox-bridge (session:session-engine s))))
        (push win (session:session-native-windows s))
        (invoke-command 'focus-window (win:window-entry win))
        win))))
