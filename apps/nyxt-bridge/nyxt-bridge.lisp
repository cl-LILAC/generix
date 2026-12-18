;;;; Native Nyxt desk & bidirectional bridge.
;;;; Only transport/listener threads touch sockets. The desktop publishes
;;;; complete snapshots and owns every presentation and UI node.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.nyxt-bridge
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:sock #:sb-bsd-sockets) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wm #:generix.tier1)
                    (#:wb #:generix.workbench) (#:fp #:generix.front-panel))
  (:export #:*nyxt-socket-path* #:*nyxt-endpoint* #:*nyxt-transport* #:*nyxt-timeout*
           #:*nyxt-events-socket-path*
           #:nyxt-connected-p #:refresh-nyxt #:poll-nyxt #:nyxt-busy-p
           #:nyxt-start-event-listener #:nyxt-stop-event-listener #:nyxt-event-listener-running-p
           #:nyxt-handle-event
           #:nyxt-buffer #:nyxt-bookmark #:nyxt-history-entry #:nyxt-resource
           #:nyxt-id #:nyxt-title #:nyxt-url #:nyxt-mode #:nyxt-excerpt
           #:nyxt-buffers #:nyxt-bookmarks #:nyxt-history #:active-nyxt-buffer
           #:nyxt-palette-candidates #:on-generix-theme-switched #:nyxt-theme-form
           #:nyxt-bridge-app #:open-nyxt-bridge #:nyxt-open-url #:nyxt-focus-buffer
           #:nyxt-sync-theme #:nyxt-splice-buffer-to-workbench #:nyxt-generate-generix-config))

(in-package #:generix.nyxt-bridge)

(defvar *nyxt-socket-path* nil "Override the dedicated Generix bridge socket.")
(defvar *nyxt-events-socket-path* nil "Override the reverse Nyxt->Generix event socket.")
(defvar *nyxt-endpoint* nil
  "Override the local Nyxt socket path, or use (:tcp PORT) for a loopback
raw Lisp evaluator returning one printed result line (not a Swank port).")
(defvar *nyxt-timeout* 2)
(defvar *nyxt-event-read-timeout* 2.0d0
  "Maximum seconds to wait for a complete event line from a peer on the reverse event socket.")
(defconstant +reply-limit+ 524288)
(defvar *nyxt-event-max-bytes* +reply-limit+
  "Maximum bytes accepted for a single reverse event line.")
(define-condition oversized-reply (error) ()
  (:report "Nyxt reply exceeds the 512 KiB limit."))

(defun runtime-generix-dir ()
  (format nil "~A/generix"
          (or (uiop:getenvp "XDG_RUNTIME_DIR")
              (format nil "/run/user/~D" (sb-posix:getuid)))))

(defun endpoint ()
  (or *nyxt-endpoint* *nyxt-socket-path*
      (uiop:getenvp "GENERIX_NYXT_SOCKET")
      (format nil "~A/nyxt-bridge.sock" (runtime-generix-dir))))

(defun events-socket-path ()
  (or *nyxt-events-socket-path*
      (uiop:getenvp "GENERIX_NYXT_EVENTS_SOCKET")
      (format nil "~A/nyxt-events.sock" (runtime-generix-dir))))

(defun send-source (socket source)
  (let ((bytes (sb-ext:string-to-octets source :external-format :utf-8)))
    (unless (<= 1 (length bytes) 65536) (error "Invalid Nyxt request length"))
    (loop with offset = 0 while (< offset (length bytes))
          for count = (sock:socket-send socket (if (zerop offset) bytes (subseq bytes offset))
                                        nil :nosignal t)
          do (unless (and count (plusp count)) (error "Nyxt write failed"))
             (incf offset count))
    (sock:socket-shutdown socket :direction :output)))

(defun %nyxt-monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun receive-line (socket &key (timeout *nyxt-timeout*) (max-bytes +reply-limit+))
  "Read a single UTF-8 newline-terminated line from SOCKET with bounded timeout and byte limit."
  (let* ((bytes (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
         (fd (sock:socket-file-descriptor socket))
         (deadline (when timeout (+ (%nyxt-monotonic-seconds) (float timeout 1.0d0))))
         (limit (max 1 (or max-bytes +reply-limit+)))
         (prev-nb (ignore-errors (sock:non-blocking-mode socket))))
    (unwind-protect
         (progn
           (ignore-errors (setf (sock:non-blocking-mode socket) t))
           (loop
             (when deadline
               (let ((remaining (- deadline (%nyxt-monotonic-seconds))))
                 (when (<= remaining 0.0d0)
                   (error "Timed out reading Nyxt line"))
                 (unless (sb-sys:wait-until-fd-usable fd :input remaining)
                   (error "Timed out reading Nyxt line"))))
             (multiple-value-bind (data size)
                 (handler-case (sock:socket-receive socket chunk nil)
                   (sock:interrupted-error () (values nil :retry))
                   (sock:try-again-error () (values nil :retry)))
               (cond
                 ((or (eq size :retry) (null size))
                  ;; Spurious wakeup / EAGAIN on non-blocking socket: wait again until deadline.
                  (unless deadline (sb-sys:wait-until-fd-usable fd :input 0.05)))
                 ((zerop size) (error "Truncated Nyxt reply"))
                 (t
                  (dotimes (i size)
                    (when (= (aref data i) 10)
                      (return-from receive-line (sb-ext:octets-to-string bytes :external-format :utf-8)))
                    (when (>= (length bytes) limit) (error 'oversized-reply))
                    (vector-push-extend (aref data i) bytes)))))))
      (ignore-errors (setf (sock:non-blocking-mode socket) prev-nb)))))

(defun exchange (socket source)
  (send-source socket (format nil "~A~%" (substitute #\Space #\Newline source)))
  (receive-line socket))

(defun bridge-socket-p (path)
  ;; Accept only a socket inode. In particular, never send forms to Nyxt's
  ;; URL-opening endpoint, even if an old configuration still names it.
  (and (not (uiop:string-suffix-p (namestring path) "/nyxt/nyxt.socket"))
       (handler-case (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat (namestring path))))
         (sb-posix:syscall-error () nil))))

(defun unix-eval (path source)
  (unless (bridge-socket-p path) (error "Dedicated Nyxt bridge socket unavailable"))
  (let ((socket (make-instance 'sock:local-socket :type :stream)))
    (unwind-protect
         (progn
           (sock:socket-connect socket (namestring path))
           (exchange socket source))
      (sock:socket-close socket))))

(defun socket-transport (endpoint operation source)
  (declare (ignore operation))
  (if (consp endpoint)
      (destructuring-bind (kind port) endpoint
        (unless (and (eq kind :tcp) (typep port '(integer 1 65535)))
          (error "Expected (:tcp PORT)"))
        (let ((s (make-instance 'sock:inet-socket :type :stream :protocol :tcp)))
          (unwind-protect
               (progn
                 (sock:socket-connect s #(127 0 0 1) port)
                 (exchange s source))
            (sock:socket-close s))))
      (unix-eval endpoint source)))

(defvar *nyxt-transport* 'socket-transport
  "Function of (endpoint operation Lisp-source) called on a worker.
Return one UTF-8 Lisp data string. Actions return (\"ok\"). A snapshot is
(\"snapshot\" active-id buffers bookmarks history). Each row contains five
strings (id title url mode excerpt). A splice returns (\"splice\" row).")

(defun parse-reply (text)
  ;; Only the string reader is needed. Never intern symbols from the wire,
  ;; dispatch reader macros, accept dotted/cyclic data, or read a second form.
  (check-type text string)
  ;; The injectable transport returns characters. Apply the same byte budget.
  (when (or (> (length text) +reply-limit+)
            (and (> (length text) (floor +reply-limit+ 4))
                 (> (length (sb-ext:string-to-octets text :external-format :utf-8)) +reply-limit+)))
    (error 'oversized-reply))
  (with-standard-io-syntax
    (let ((*read-eval* nil) (pos 0) (nodes 0))
      (labels ((peek ()
                 (loop while (and (< pos (length text))
                                  (member (char text pos) '(#\Space #\Tab #\Return #\Newline)))
                       do (incf pos))
                 (when (< pos (length text)) (char text pos)))
               (item (depth)
                 (when (or (> depth 4) (> (incf nodes) 4096)) (error "Complex Nyxt reply"))
                 (case (peek)
                   (#\( (incf pos)
                        (loop until (eql (peek) #\)) collect (item (1+ depth)) finally (incf pos)))
                   (#\" (multiple-value-bind (s end) (read-from-string text t nil :start pos)
                          (setf pos end) s))
                   (#\N (unless (and (<= (+ pos 3) (length text))
                                     (string= "NIL" text :start2 pos :end2 (+ pos 3)))
                          (error "Invalid atom"))
                        (incf pos 3) nil)
                   (otherwise (error "Expected string or list")))))
        (prog1 (item 0) (when (peek) (error "Trailing Nyxt data")))))))

(defun valid-row-p (row)
  (and (listp row) (= 5 (length row)) (every #'stringp row)
       (plusp (length (first row)))
       (loop for s in row for limit in '(4096 512 4096 256 512)
             always (and (<= (length s) limit)
                         (every (lambda (ch) (>= (char-code ch) 32)) s)))))

(defun valid-snapshot-p (data)
  (and (listp data) (= 5 (length data))
       (equal "snapshot" (first data))
       (stringp (second data))
       (loop for rows in (cddr data)
             always (and (listp rows) (<= (length rows) 200)
                         (every #'valid-row-p rows)
                         (= (length rows) (length (remove-duplicates rows :key #'car
                                                                         :test #'equal)))))))

(defun decode-reply (operation text)
  (let ((data (parse-reply text)))
    (unless (and (listp data)
                 (case operation
                   (:snapshot (valid-snapshot-p data))
                   (:splice (and (= 2 (length data)) (equal "splice" (first data))
                                 (valid-row-p (second data))))
                   (otherwise (equal data '("ok")))))
      (error "Invalid Nyxt result"))
    data))

(defun decode-event (text)
  "Validate an incoming Nyxt->Generix event against an explicit allowlist.
Never evaluates code or interns symbols from the wire."
  (let ((data (parse-reply text)))
    (unless (and (listp data) (stringp (first data)))
      (error "Invalid Nyxt event"))
    (let ((tag (first data)))
      (cond
        ((equal tag "snapshot")
         (unless (valid-snapshot-p data) (error "Invalid Nyxt snapshot event"))
         data)
        ((member tag '("splice-workbench" "splice-notes" "present-agent" "inspect-buffer")
                 :test #'equal)
         (unless (and (= 2 (length data)) (valid-row-p (second data)))
           (error "Invalid Nyxt row event"))
         data)
        ((equal tag "set-clipboard")
         (unless (and (= 2 (length data)) (stringp (second data)) (<= (length (second data)) 65536))
           (error "Invalid Nyxt clipboard event"))
         data)
        ((member tag '("open-desk" "cycle-theme") :test #'equal)
         (unless (= 1 (length data)) (error "Invalid Nyxt action event"))
         data)
        (t (error "Unknown Nyxt event ~S" tag))))))

;;; Source is read only by Nyxt. Keep version-specific Nyxt symbols out of the
;;; reader so package-locked Nyxt 5 (which removed CURRENT-BUFFER) never errors.
;;; Bookmark and distinct history URLs are their stable IDs.
(defun browser-source (body)
  (format nil
  "(let* ((cb-fn (find-symbol \"CURRENT-BUFFER\" :nyxt))
          (cw-fn (find-symbol \"CURRENT-WINDOW\" :nyxt))
          (buf-sym (or (find-symbol \"BUFFER\" :nyxt) (find-symbol \"ACTIVE-BUFFER\" :nyxt)))
          (win (and cw-fn (fboundp cw-fn) (ignore-errors (funcall cw-fn))))
          (current (or (and cb-fn (fboundp cb-fn) (ignore-errors (funcall cb-fn)))
                       (and win buf-sym (slot-exists-p win buf-sym) (slot-boundp win buf-sym)
                            (slot-value win buf-sym))
                       (first (nyxt::buffer-list)))))
     (labels ((clean (s n)
                (let ((s (if (stringp s) s \"\")))
                  (substitute-if #\\Space (lambda (c) (< (char-code c) 32))
                                 (subseq s 0 (min n (length s))))))
              (key (b) (princ-to-string (nyxt::id b)))
              (row (item bufferp)
                (let ((url (ignore-errors (nyxt::render-url (nyxt::url item)))))
                  (when (and (stringp url) (<= (length url) 4096) (or bufferp (plusp (length url))))
                    (list (if bufferp (key item) url) (clean (ignore-errors (nyxt::title item)) 512) url
                      (if bufferp (clean (format nil \"~~{~~(~~A~~)~~^, ~~}\"
                        (mapcar (lambda (m) (class-name (class-of m))) (nyxt::modes item))) 256) \"\")
                      (if (and bufferp (or (eq bufferp :splice) (eq item current)))
                          (clean (ignore-errors (nyxt::ps-eval :buffer item
                                   (ps:chain document body inner-text (slice 0 480)))) 480) \"\")))))
              (rows (items &optional buffers)
                (remove-duplicates
                  (loop for item in items repeat 150 for r = (row item buffers) when r collect r)
                  :key #'car :test #'equal :from-end t)))
       ~A))" body))

(defun snapshot-source ()
  ;; Do not intern version-specific symbols in Nyxt's locked package.
  (browser-source
   "(let* ((recent (find-symbol \"RECENT-HISTORY-ENTRIES\" :nyxt))
           (legacy (find-symbol \"HISTORY-INITIAL-SUGGESTIONS\" :nyxt))
           (bm-pkg (find-package \"NYXT/MODE/BOOKMARK\"))
           (bm-fn (and bm-pkg (find-symbol \"BOOKMARKS-FILE\" bm-pkg))))
      (list \"snapshot\" (if current (key current) \"\")
            (rows (nyxt::buffer-list) t)
            (rows (when (and current bm-fn (fboundp bm-fn))
                    (ignore-errors (nfiles:content (funcall bm-fn current)))))
            (rows (ignore-errors
                    (cond ((and recent (fboundp recent)) (funcall recent 150 nyxt::*browser*))
                          ((and legacy (fboundp legacy)) (funcall legacy)))))))"))

;;; Presentation identity is scoped by endpoint, kind and persistent key.
(defclass nyxt-resource ()
  ((id :initarg :id :reader nyxt-id)
   (title :accessor nyxt-title) (url :accessor nyxt-url)
   (mode :accessor nyxt-mode) (excerpt :accessor nyxt-excerpt)))
(defclass nyxt-buffer (nyxt-resource) ())
(defclass nyxt-bookmark (nyxt-resource) ())
(defclass nyxt-history-entry (nyxt-resource) ())
(define-presentation-type nyxt-resource (presentation-object) "Nyxt location.")
(define-presentation-type nyxt-buffer (nyxt-resource) "Open Nyxt web buffer.")
(define-presentation-type nyxt-bookmark (nyxt-resource) "Nyxt bookmark.")
(define-presentation-type nyxt-history-entry (nyxt-resource) "Recent Nyxt location.")

(defun display-title (item)
  (if (plusp (length (nyxt-title item))) (nyxt-title item) (nyxt-url item)))
(defmethod present-object ((item nyxt-resource))
  (values (class-name (class-of item)) (display-title item)))
(defmethod inspect-object ((item nyxt-resource) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (display-title item) (nyxt-url item) (format nil "ID  ~A" (nyxt-id item))
          (nyxt-mode item) (nyxt-excerpt item))))

(defvar *resources* (make-hash-table :test 'equal :weakness :value))
(defvar *buffers* nil)
(defvar *bookmarks* nil)
(defvar *history* nil)
(defvar *active* nil)
(defvar *status* :initial)
(defvar *message* "Connect to a local Nyxt session")
(defvar *desks* nil)
(defparameter *offline-message*
  "Nyxt bridge not running — press [G] to install ~/.config/nyxt/generix.lisp and restart Nyxt")
(defun nyxt-buffers () *buffers*)
(defun nyxt-bookmarks () *bookmarks*)
(defun nyxt-history () *history*)
(defun active-nyxt-buffer () *active*)
(defun nyxt-connected-p () (eq *status* :connected))

(defun intern-row (endpoint type row)
  (destructuring-bind (id title url mode excerpt) row
    (let* ((key (list endpoint type id))
           (item (or (gethash key *resources*)
                     (setf (gethash key *resources*) (make-instance type :id id)))))
      (setf (nyxt-title item) title (nyxt-url item) url
            (nyxt-mode item) mode (nyxt-excerpt item) excerpt)
      item)))

(defun publish-snapshot (endpoint data)
  (destructuring-bind (tag current buffers bookmarks history) data
    (declare (ignore tag))
    (flet ((rows (type values)
             (loop for row in values collect (intern-row endpoint type row))))
      (setf *buffers* (rows 'nyxt-buffer buffers)
            *active* (find current *buffers* :key #'nyxt-id :test #'equal)
            *bookmarks* (rows 'nyxt-bookmark bookmarks)
            *history* (rows 'nyxt-history-entry history)
            *message* (format nil "~D buffers    ~D bookmarks    ~D recent"
                               (length buffers) (length bookmarks) (length history))))))

(defun nyxt-surface-p (entry)
  "True when ENTRY is a mapped foreign Nyxt browser surface."
  (and (not (eq :native (wm:surface-entry-kind entry)))
       (let ((app-id (or (wm:surface-entry-app-id entry) ""))
             (title (or (wm:surface-entry-title entry) "")))
         (or (search "nyxt" app-id :test #'char-equal)
             (member app-id '("nyxt" "engineer.atlas.Nyxt" "org.nyxt.Nyxt")
                     :test #'string-equal)
             (uiop:string-suffix-p title "Nyxt")
             (search "－ Nyxt" title)
             (search "- Nyxt" title)))))

(defun focus-nyxt-window ()
  (when session:*active-session*
    (let* ((engine (session:session-engine session:*active-session*))
           (entry (find-if #'nyxt-surface-p
                           (wm:engine-list-all-active-surfaces engine))))
      (when entry
        (unless (eq (wm:surface-entry-activity entry) (wm:engine-active-activity engine))
          (invoke-command 'switch-activity (wm:surface-entry-activity entry)))
        (invoke-command 'raise-window entry)
        (invoke-command 'focus-window entry)
        (wm:engine-mark-dirty engine)
        entry))))

(defun notify-desktop (title body)
  (let* ((pkg (find-package :generix.notifications))
         (fn (and pkg (find-symbol "PUSH-NOTIFICATION" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (funcall fn title body :source :nyxt)))))

(defun workbench-note (row)
  ;; Always quote the data. Never evaluate web content or replace an edited document.
  (destructuring-bind (id title url mode excerpt) row
    (declare (ignore mode))
    (let ((note (with-standard-io-syntax
                  (let ((*print-readably* nil))
                    (format nil "'(:title ~S~%  :url ~S~%  :excerpt ~S)~%" title url excerpt))))
          (window (invoke-command 'open-workbench nil)))
      (when window
        (let ((app (win:native-window-app window)))
          (wb::select-buffer app (generix.editor:make-editor-buffer
                                  :name (format nil "Nyxt ~A" id) :text note))
          (ui-focus (ui-app-root app) (wb:workbench-code app))))
      (setf *message* (if window "Note added to Workbench" "Workbench unavailable"))
      note)))

(defun workbench-markdown-note (row)
  "Splice a Nyxt buffer as clean Markdown into Workbench Notes + clipboard."
  (destructuring-bind (id title url mode excerpt) row
    (declare (ignore mode))
    (let* ((heading (if (plusp (length title)) title url))
           (md (format nil "# ~A~%~%Source: <~A>~%~@[~%> ~A~%~]"
                       heading url (and (plusp (length excerpt)) excerpt)))
           (session session:*active-session*)
           (copied (generix.hal:copy-clipboard-text (and session (session:session-backend session)) md)))
      (let ((window (invoke-command 'open-workbench nil)))
        (when window
          (let ((app (win:native-window-app window)))
            (wb::select-buffer app (generix.editor:make-editor-buffer
                                    :name (format nil "Nyxt ~A.md" id) :text md))
            (ui-focus (ui-app-root app) (wb:workbench-code app))))
        (setf *message* (cond ((and window copied) "Markdown clipping added & copied")
                               (window "Markdown clipping added — clipboard copy failed")
                               (copied "Workbench unavailable — Markdown copied")
                               (t "Workbench unavailable — clipboard copy failed")))
        (notify-desktop "Nyxt → Notes" (format nil "~A — ~A" *message* heading))
        md))))

(defun present-row-to-agent (row)
  "Present a Nyxt buffer row to Generix Agent Desk if loaded."
  (let* ((item (intern-row (endpoint) 'nyxt-buffer row))
         (pkg (find-package :generix.agentic))
         (present-fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg)))
         (open-cmd (and pkg (find-symbol "OPEN-AGENTIC-DESK" pkg))))
    (when (and present-fn (fboundp present-fn))
      (ignore-errors (funcall present-fn item)))
    (when (and open-cmd (find-command open-cmd))
      (ignore-errors (invoke-command open-cmd nil)))
    (setf *message* (format nil "Presented ~A to Agent Desk" (display-title item)))
    (notify-desktop "Nyxt → Agent Desk" (display-title item))
    item))

(defun inspect-row-in-desktop (row)
  "Intern a Nyxt buffer row and open it in the Generix Inspector."
  (let ((item (intern-row (endpoint) 'nyxt-buffer row)))
    (when (find-command 'open-inspector)
      (ignore-errors (invoke-command 'open-inspector nil)))
    (when (find-command 'inspect-anything)
      (ignore-errors (invoke-command 'inspect-anything item)))
    (setf *message* (format nil "Inspecting ~A" (display-title item)))
    item))

;;; Reverse Nyxt->Generix event listener (allowlisted, zero-eval, passive idle).
(defvar *events-lock* (sb-thread:make-mutex :name "Nyxt incoming events"))
(defvar *incoming-events* nil)
(defvar *incoming-event-pending-p* nil)
(defvar *event-listener-thread* nil)
(defvar *event-listener-socket* nil)
(defvar *event-listener-running-p* nil)
(defvar *event-listener-path* nil)

(defun nyxt-event-listener-running-p ()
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

(defun nyxt-handle-event (event)
  "Apply one validated incoming Nyxt event on the compositor thread."
  (let ((tag (first event)))
    (cond
      ((equal tag "snapshot")
       (setf *status* :connected)
       (publish-snapshot (endpoint) event))
      ((equal tag "splice-workbench")
       (workbench-note (second event)))
      ((equal tag "splice-notes")
       (workbench-markdown-note (second event)))
      ((equal tag "present-agent")
       (present-row-to-agent (second event)))
      ((equal tag "inspect-buffer")
       (inspect-row-in-desktop (second event)))
      ((equal tag "set-clipboard")
       (let ((backend (and session:*active-session* (session:session-backend session:*active-session*)))
             (text (second event)))
         (if (zerop (length text))
             (when backend (ignore-errors (generix.hal:backend-clipboard-set backend text)))
             (unless (generix.hal:copy-clipboard-text backend text)
               (setf *message* "Nyxt clipboard copy failed")))))
      ((equal tag "open-desk")
       (invoke-command 'open-nyxt-bridge nil))
      ((equal tag "cycle-theme")
       (let* ((pkg (find-package :generix.theme))
              (cmd (and pkg (find-symbol "SWITCH-THEME" pkg))))
         (when (and cmd (find-command cmd))
           (invoke-command cmd nil))))))
  (mapc #'update-desk *desks*)
  t)

(defun serve-event-peer (peer)
  (let ((line (receive-line peer :timeout *nyxt-event-read-timeout* :max-bytes *nyxt-event-max-bytes*)))
    (let ((event (decode-event line)))
      (enqueue-incoming-event event)
      (send-source peer (format nil "(\"ok\")~%")))))

(defun %nyxt-event-listener-step (socket)
  "Accept and handle one incoming Nyxt event connection. Reload-safe symbol dispatch target."
  (handler-case
      (let ((peer (sock:socket-accept socket)))
        (unwind-protect
             (ignore-errors (serve-event-peer peer))
          (ignore-errors (sock:socket-close peer))))
    (error ()
      (when *event-listener-running-p*
        (sleep 0.05)))))

(defun %nyxt-event-listener-loop (socket)
  (unwind-protect
       (loop while (and *event-listener-running-p* (eq socket *event-listener-socket*))
             do (funcall '%nyxt-event-listener-step socket))
    (ignore-errors (sock:socket-close socket))))

(defun nyxt-stop-event-listener ()
  "Stop the passive Nyxt->Generix reverse event listener and unlink its socket."
  (setf *event-listener-running-p* nil)
  (let ((sock *event-listener-socket*)
        (thread *event-listener-thread*)
        (path *event-listener-path*))
    (setf *event-listener-socket* nil
          *event-listener-thread* nil
          *event-listener-path* nil)
    (when sock (ignore-errors (sock:socket-close sock)))
    (when (and thread (sb-thread:thread-alive-p thread)
               (not (eq thread sb-thread:*current-thread*)))
      (ignore-errors (sb-thread:terminate-thread thread)))
    (when (and path (probe-file path))
      (ignore-errors (sb-posix:unlink path))))
  t)

(defun nyxt-start-event-listener (&key path sync-if-present-p restart-p)
  "Start the passive Unix domain listener for Nyxt->Generix events and live tab pushes.
Returns the bound socket path or NIL if startup fails. Safe to call repeatedly or after live reloads."
  (let ((target (namestring (or path (events-socket-path)))))
    (when (nyxt-event-listener-running-p)
      (if (and (not restart-p) (equal target *event-listener-path*))
          (return-from nyxt-start-event-listener *event-listener-path*)
          (nyxt-stop-event-listener)))
    (when (or *event-listener-socket* *event-listener-thread*)
      (nyxt-stop-event-listener))
    (let* ((parent (uiop:pathname-directory-pathname target))
           (socket (make-instance 'sock:local-socket :type :stream)))
      (handler-case
          (progn
            (ensure-directories-exist target)
            (ignore-errors (sb-posix:chmod (string-right-trim "/" (namestring parent)) #o700))
            (when (probe-file target)
              (when (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat target)))
                (sb-posix:unlink target)))
            (sock:socket-bind socket target)
            (ignore-errors (sb-posix:chmod target #o600))
            (sock:socket-listen socket 8)
            (setf *event-listener-socket* socket
                  *event-listener-path* target
                  *event-listener-running-p* t
                  *event-listener-thread*
                  (sb-thread:make-thread
                   (lambda () (funcall '%nyxt-event-listener-loop socket))
                   :name "Generix Nyxt event listener"))
            (when (and sync-if-present-p (bridge-socket-p (endpoint)))
              (refresh-nyxt))
            target)
        (error ()
          (ignore-errors (sock:socket-close socket))
          nil)))))

;;; One bounded FIFO. UI polling does no work while idle, and never waits for
;;; the transport. Capture dynamic overrides before leaving the caller thread.
(defstruct request endpoint transport timeout operation source result)
(defvar *job* nil)
(defvar *queue* nil)
(defun nyxt-busy-p () (not (null *job*)))

(defun run-request (job)
  (let* ((*nyxt-timeout* (request-timeout job))
         (op (request-operation job))
         (result
           (handler-case
               (sb-ext:with-timeout *nyxt-timeout*
                 (decode-reply op (funcall (request-transport job)
                                          (request-endpoint job) op (request-source job))))
             (oversized-reply () :oversized)
             (sb-ext:timeout () :timeout)
             (error () :failed))))
    (sb-ext:compare-and-swap (request-result job) nil result)))

(defun start-request (job)
  (setf *job* job)
  (dolist (app *desks*) (sync-connection-badge app))
  (handler-case
      (sb-thread:make-thread (lambda () (run-request job)) :name "Nyxt remote evaluation")
    (error () (setf (request-result job) :failed))))

(defgeneric update-desk (app))
(defgeneric sync-connection-badge (app))

(defun submit (operation source)
  (let ((endpoint (endpoint)))
    (when (and (eq *nyxt-transport* 'socket-transport) (not (consp endpoint))
               (not (bridge-socket-p endpoint)))
      (setf *status* :offline *message* *offline-message*)
      (mapc #'update-desk *desks*)
      (return-from submit nil)))
  (when (member operation '(:snapshot :theme))
    (setf *queue* (delete operation *queue* :key #'request-operation)))
  (when (< (length *queue*) 12)
    (let ((job (make-request :endpoint (endpoint) :transport *nyxt-transport*
                             :timeout *nyxt-timeout* :operation operation :source source)))
      (if *job* (setf *queue* (nconc *queue* (list job))) (start-request job))
      t)))

(defun refresh-nyxt ()
  "Schedule a snapshot. An absent browser leaves the last good rows intact."
  (unless (and *job* (eq :snapshot (request-operation *job*)))
    (submit :snapshot (snapshot-source))))

(defun poll-nyxt ()
  "Publish finished outbound jobs and incoming Nyxt events on the compositor thread.
Zero allocation when idle; never blocks."
  (let ((did-work nil))
    (when *incoming-event-pending-p*
      (dolist (ev (drain-incoming-events))
        (ignore-errors (nyxt-handle-event ev))
        (setf did-work t)))
    (when (and *job* (request-result *job*))
      (sb-thread:barrier (:read))
      (let* ((job *job*) (result (request-result job)) (op (request-operation job)))
        (setf *job* nil)
        (when *queue* (start-request (pop *queue*)))
        (cond
          ((eq result :oversized)
           (setf *status* :connected
                 *message* "Nyxt reply exceeds 512 KiB. Kept the previous view."))
          ((keywordp result)
           (setf *status* :offline
                 *message* (if (eq result :timeout) "Timed out. Check the Nyxt bridge."
                               *offline-message*)))
          (t
           (setf *status* :connected)
           (ecase op
             (:snapshot (publish-snapshot (request-endpoint job) result))
             (:focus (focus-nyxt-window) (refresh-nyxt))
             (:open (focus-nyxt-window) (refresh-nyxt))
             (:theme (setf *message* "Theme applied in Nyxt"))
             (:splice (workbench-note (second result))))))
        (mapc #'update-desk *desks*)
        (setf did-work t)))
    did-work))

;; The retained front panel already checks its dirty bit every desktop cycle.
;; Checking two booleans allocates 0 B when idle.
(defmethod fp:front-panel-dirty-p :after ((panel fp:front-panel-state))
  (when (or *job* *incoming-event-pending-p*) (poll-nyxt)))

(defun css-color (rgba)
  (format nil "#~6,'0X" (ash rgba -8)))

(defparameter *litho-nyxt-palettes*
  '((:litho-stone
     :background-color    #xFDFBF5FF
     :background-color-   #xEFECE3FF
     :background-color+   #xFFFFFFFF
     :on-background-color #x161614FF
     :surface-color       #xF4F1E8FF
     :primary-color       #xD44D28FF
     :primary-color-      #xAE3F21FF
     :primary-color+      #xDB694AFF
     :on-primary-color    #xFDFBF5FF
     :secondary-color     #xE6E1D5FF
     :secondary-color-    #xD6D0C2FF
     :secondary-color+    #xF3F0E7FF
     :on-secondary-color  #x161614FF
     :button-color        #xEFECE3FF
     :button-color-       #xE0DBCEFF
     :heading-color       #x161614FF
     :action-color        #xD44D28FF
     :on-action-color     #xFDFBF5FF
     :highlight-color     #xD44D28FF
     :on-highlight-color  #xFDFBF5FF
     :success-color       #x246B45FF
     :warning-color       #x9E5A10FF)
    (:litho-botanical
     :background-color    #xFCFCF8FF
     :background-color-   #xECF0E9FF
     :background-color+   #xFFFFFFFF
     :on-background-color #x1C2B23FF
     :surface-color       #xF2F5EEFF
     :primary-color       #xCC4E28FF
     :primary-color-      #xA63F20FF
     :primary-color+      #xD96C4BFF
     :on-primary-color    #xFCFCF8FF
     :secondary-color     #xE1E7DCFF
     :secondary-color-    #xCFD7C9FF
     :secondary-color+    #xEFF3EBFF
     :on-secondary-color  #x1C2B23FF
     :button-color        #xECF0E9FF
     :button-color-       #xDCE3D7FF
     :heading-color       #x1C2B23FF
     :action-color        #xCC4E28FF
     :on-action-color     #xFCFCF8FF
     :highlight-color     #xCC4E28FF
     :on-highlight-color  #xFCFCF8FF
     :success-color       #x256D46FF
     :warning-color       #x9B5C12FF)
    (:litho-charcoal
     :background-color    #x131411FF
     :background-color-   #x0C0D0BFF
     :background-color+   #x1E201BFF
     :on-background-color #xF0ECE0FF
     :surface-color       #x1C1E19FF
     :primary-color       #xF0673EFF
     :primary-color-      #xC7502CFF
     :primary-color+      #xF58665FF
     :on-primary-color    #x131411FF
     :secondary-color     #x272A23FF
     :secondary-color-    #x1B1D18FF
     :secondary-color+    #x34382FFF
     :on-secondary-color  #xF0ECE0FF
     :button-color        #x232620FF
     :button-color-       #x181A16FF
     :heading-color       #xF0ECE0FF
     :action-color        #xF0673EFF
     :on-action-color     #x131411FF
     :highlight-color     #xF0673EFF
     :on-highlight-color  #x131411FF
     :success-color       #x7CC98BFF
     :warning-color       #xE8B45BFF))
  "Curated Nyxt 3/4/5 theme palettes for Generix's Chroma Lithograph themes.")

(defun theme-colors (theme)
  "Full Nyxt 3/4/5 palette derived from Generix's active Motif/CDE or Chroma Lithograph theme.
Adapts contrast accents cleanly for light themes such as :motif-parchment and :litho-stone."
  (let ((curated (cdr (assoc (theme-name theme) *litho-nyxt-palettes* :test #'eq))))
    (when curated
      (return-from theme-colors curated)))
  (when (litho-theme-p theme)
    (let* ((well (theme-well-base theme))
           (well-fg (theme-well-fg theme))
           (light-p (theme-well-light-p theme))
           (surface0 (theme-surface-0 theme))
           (surface2 (theme-surface-2 theme))
           (chrome (theme-chrome-base theme))
           (accent (theme-signal-accent theme))
           (on-accent (auto-contrast-fg accent)))
      (return-from theme-colors
        (list :background-color well
              :background-color- surface0
              :background-color+ (if light-p (adjust-rgba-luma well 0.04f0) surface2)
              :on-background-color well-fg
              :surface-color chrome
              :primary-color accent
              :primary-color- (adjust-rgba-luma accent -0.18f0)
              :primary-color+ (adjust-rgba-luma accent 0.16f0)
              :on-primary-color on-accent
              :secondary-color surface2
              :secondary-color- (theme-rule-muted theme)
              :secondary-color+ (if light-p chrome (adjust-rgba-luma surface2 0.10f0))
              :on-secondary-color (auto-contrast-fg surface2)
              :button-color surface0
              :button-color- (theme-rule-muted theme)
              :heading-color well-fg
              :action-color accent
              :on-action-color on-accent
              :highlight-color accent
              :on-highlight-color on-accent
              :success-color (theme-semantic-fg theme :ok :surface :well)
              :warning-color (theme-semantic-fg theme :warn :surface :well)))))
  (let* ((well (theme-well-base theme))
         (well-fg (theme-well-fg theme))
         (light-p (theme-well-light-p theme))
         (chrome (theme-chrome-base theme))
         (chrome-ramp (theme-chrome-ramp theme))
         (active (theme-active-base theme))
         (active-ramp (theme-active-ramp theme))
         (secondary (if light-p (theme-well-dim-bg theme) chrome))
         (action (theme-semantic-fg theme :kw :surface :well))
         (highlight (theme-search-border theme)))
    (list :background-color well
          :background-color- (if light-p (theme-gutter-bg theme) (bevel-ramp-lo chrome-ramp))
          :background-color+ (if light-p (adjust-rgba-luma well 0.04f0) chrome)
          :on-background-color well-fg
          :surface-color (if light-p (theme-cur-line-bg theme) chrome)
          :primary-color active
          :primary-color- (bevel-ramp-lo active-ramp)
          :primary-color+ (bevel-ramp-hi active-ramp)
          :on-primary-color (bevel-ramp-fg active-ramp)
          :secondary-color secondary
          :secondary-color- (if light-p (adjust-rgba-luma secondary -0.10f0) (bevel-ramp-lo chrome-ramp))
          :secondary-color+ (if light-p (adjust-rgba-luma secondary 0.08f0) (bevel-ramp-hi chrome-ramp))
          :on-secondary-color (auto-contrast-fg secondary)
          :button-color (if light-p (theme-gutter-bg theme) chrome)
          :button-color- (if light-p (theme-well-dim-bg theme) (bevel-ramp-lo chrome-ramp))
          :heading-color active
          :action-color action
          :on-action-color (auto-contrast-fg action)
          :highlight-color highlight
          :on-highlight-color (auto-contrast-fg highlight)
          :success-color (theme-semantic-fg theme :ok :surface :well)
          :warning-color (theme-semantic-fg theme :warn :surface :well))))

(defun theme-constructor-from-colors (colors indent)
  ;; The config initializes a browser slot before there is a live *browser*.
  (with-output-to-string (out)
    (write-string "(make-instance 'theme:theme" out)
    (loop for (key rgba) on colors by #'cddr
          do (format out "~%~A:~(~A~) ~S" indent key (css-color rgba)))
    (write-char #\) out)))

(defun theme-constructor (theme indent)
  (theme-constructor-from-colors (theme-colors theme) indent))

(defun nyxt-theme-form (&optional name)
  "Return readable Nyxt source without needing Nyxt packages in Generix."
  (let ((theme (if name (find-theme name) (active-theme))))
    (cond (theme
           (format nil "(setf (nyxt::theme nyxt::*browser*) ~A)" (theme-constructor theme "  ")))
          ((and name (assoc name *litho-nyxt-palettes* :test #'eq))
           (format nil "(setf (nyxt::theme nyxt::*browser*) ~A)"
                   (theme-constructor-from-colors
                    (cdr (assoc name *litho-nyxt-palettes* :test #'eq)) "  "))))))

;; Preset generator lives in apps/nyxt-bridge/nyxt-preset.lisp.
(defgeneric %render-generix-nyxt-config (option))

(define-command nyxt-generate-generix-config ((option presentation-object)) ()
  "Return the first-class Generix Evil/Motif Nyxt 5 preset and bridge config
without touching disk or contacting Nyxt.
NIL includes the active Generix colors. Pass :NO-THEME to keep Nyxt's theme."
  (%render-generix-nyxt-config option))

(defun literal (text)
  (with-standard-io-syntax (let ((*print-readably* nil)) (write-to-string text))))

(defun buffer-key (item)
  (typecase item
    (nyxt-buffer (nyxt-id item))
    (integer (write-to-string item :base 10 :radix nil))
    (string (when (and (< 0 (length item) 128)
                       (every (lambda (c) (>= (char-code c) 32)) item)) item))))

(defun find-source (id)
  (format nil "(find ~A (nyxt::buffer-list) :test #'equal
                :key (lambda (b) (princ-to-string (nyxt::id b))))" (literal id)))

(define-command nyxt-focus-buffer ((item nyxt-buffer)) ()
  "Focus a Nyxt buffer by presentation or ID and raise its mapped window."
  (let ((id (buffer-key (or item *active*))))
    (when id
      (submit :focus (format nil "(progn (nyxt::set-current-buffer (or ~A (error \"Closed\")))
                                    (list \"ok\"))" (find-source id))))))

(define-command nyxt-open-url ((target nyxt-resource)) ()
  "Open an HTTP(S) URL or a presented browser location in Nyxt."
  (let ((url (if (typep target 'nyxt-resource) (nyxt-url target) target)))
    (when (and (stringp url) (<= (length url) 4096)
               (or (uiop:string-prefix-p "https://" url) (uiop:string-prefix-p "http://" url))
               (every (lambda (c) (> (char-code c) 32)) url))
      (submit :open (format nil "(progn (nyxt::make-buffer-focus :url ~A) (list \"ok\"))"
                            (literal url))))))

(define-command nyxt-sync-theme ((theme-name presentation-object)) ()
  "Push a Generix theme to Nyxt and refresh its live chrome. NIL uses the active theme."
  (let ((form (nyxt-theme-form theme-name)))
    (when form
      (submit :theme
              (format nil "(progn ~A (let ((fn (find-symbol \"GENERIX-REFRESH-THEME\" :nyxt-user))) (when (and fn (fboundp fn)) (ignore-errors (funcall fn)))) (list \"ok\"))"
                      form)))))

(defun on-generix-theme-switched (theme-name)
  "Called by the theme switcher. A disconnected browser stays disconnected."
  (dolist (app *desks*) (ui-invalidate (ui-app-root app) :layout t))
  (when (nyxt-connected-p) (nyxt-sync-theme theme-name)))

(define-command nyxt-splice-buffer-to-workbench ((item nyxt-buffer)) ()
  "Fetch a fresh excerpt and open a quoted Workbench note. NIL uses the live active buffer."
  (let ((id (buffer-key item)))
    (when (or id (null item))
      (submit :splice (browser-source
                       (format nil "(list \"splice\" (row ~A :splice))"
                               (if id (find-source id) "current")))))))

(defun nyxt-palette-candidates ()
  "Return native fuzzy candidates immediately, even during a refresh."
  (loop for resource in (append *buffers* *bookmarks*)
        collect
        (let* ((item resource) (bufferp (typep item 'nyxt-buffer))
               (command (if bufferp 'nyxt-focus-buffer 'nyxt-open-url)))
          (make-instance 'generix.palette:palette-item :kind (if bufferp :buf :bookmark)
            :label (if bufferp
                       (format nil "~A~A" (display-title item)
                               (if (eq item *active*) "  [active]" ""))
                       (format nil "~A  [bookmark]" (display-title item)))
            :detail (nyxt-url item) :object item
            :action-fn (lambda () (invoke-command command item))))))

;;; Retained browser desk. Rows keep their presentation objects, so the
;;; generic Inspector and middle-click behavior work without special cases.
(defclass nyxt-bridge-app (ui-window-app)
  ((filter :accessor desk-filter) (tabs :accessor desk-tabs)
   (tables :accessor desk-tables) (preview :accessor desk-preview)
   (badge :accessor desk-badge)
   (message :initform (make-instance 'ui-label :color-role :well :font :mono-small :weight 1) :reader desk-message)
   (focus :accessor desk-focus) (splice :accessor desk-splice) (open :accessor desk-open))
  (:default-initargs :title "Nyxt  /  Browser Desk"))

(defclass preview (ui-node) ((item :accessor preview-item :initform nil)))

(defmethod sync-connection-badge ((app nyxt-bridge-app))
  (when (slot-boundp app 'badge)
    (let* ((badge (desk-badge app))
           (cap (cond (*job* "WORKING") ((nyxt-connected-p) "CONNECTED") (t "OFFLINE")))
           (role (cond (*job* :warn) ((nyxt-connected-p) :ok) (t :err))))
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
      (labels ((line (text color &optional (step 21))
                 (canvas-draw-text c (truncate-text text room) col line color :font :mono)
                 (incf line step))
               (rule ()
                 (canvas-fill-rect c col line (max 0 (- width 32)) 1 (theme-hairline theme))
                 (incf line 14)))
        (if item
            (progn
              (line (typecase item
                      (nyxt-buffer (format nil "BUFFER ~A~A" (nyxt-id item)
                                           (if (eq item *active*) "   /   ACTIVE" "")))
                      (nyxt-bookmark "BOOKMARK") (t "HISTORY")) accent 26)
              (line (display-title item) fg)
              (dolist (s (wrap-lines (nyxt-url item) room 2)) (line s (theme-syn-str theme)))
              (when (typep item 'nyxt-buffer)
                (incf line 8)
                (line (format nil "Mode   ~A" (nyxt-mode item)) fg)
                (incf line 8)
                (dolist (s (wrap-lines (nyxt-excerpt item) room 4)) (line s fg 18))))
            (line "Select a location to preview it" fg))
        (incf line 14)
        (rule)
        (line (format nil "NYXT THEME   /   ~A" (theme-name theme)) accent 28)
        (line "(make-instance 'theme:theme" fg)
        (loop for (key color) on (theme-colors theme) by #'cddr
              while (< line (- (+ y height) 24))
              do (canvas-fill-rect c col (+ line 2) 29 14 color)
                 (canvas-stroke-rect c col (+ line 2) 29 14 1 (theme-hairline theme))
                 (line (format nil "     :~(~A~)  ~S" key (css-color color)) fg 23))
        (line ")" fg)))))

(defun selected-item (app)
  (ui-value (nth (ui-selected-index (desk-tabs app)) (desk-tables app))))

(defun address (app)
  (let ((query (ui-value (desk-filter app))))
    (if (or (uiop:string-prefix-p "https://" query) (uiop:string-prefix-p "http://" query))
        query (selected-item app))))

(defun update-selection (app)
  (let* ((item (selected-item app)) (bufferp (typep item 'nyxt-buffer))
         (preview (desk-preview app)))
    (setf (preview-item preview) item
          (ui-enabled-p (desk-focus app)) bufferp
          (ui-enabled-p (desk-splice app)) bufferp
          (ui-enabled-p (desk-open app)) (not (null (address app))))
    (ui-invalidate preview)))

(defun site (url)
  (let* ((marker (search "://" url)) (start (if marker (+ marker 3) 0)))
    (subseq url start (position #\/ url :start start))))

(defmethod update-desk ((app nyxt-bridge-app))
  (let ((query (ui-value (desk-filter app))))
    (loop for table in (desk-tables app) for items in (list *buffers* *bookmarks* *history*)
          for rows = (loop for item in items
                           when (or (search query (nyxt-title item) :test #'char-equal)
                                    (search query (nyxt-url item) :test #'char-equal))
                             collect (list item (display-title item) (site (nyxt-url item))))
          do (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows))
             (unless (assoc (ui-value table) rows)
               (setf (ui-value table) (if (assoc *active* rows) *active* (caar rows)))))
    (sync-connection-badge app)
    (setf (ui-label-text (desk-message app)) *message*)
    (update-selection app)
    (ui-invalidate (ui-app-root app))))

(defun copy-config (app)
  (let* ((session session:*active-session*)
         (text (nyxt-generate-generix-config nil))
         (backend (and session (session:session-backend session))))
    (setf (ui-label-text (desk-message app))
          (if (generix.hal:copy-clipboard-text backend text)
              "Config copied (Generix Evil preset + bridge)."
              "Could not copy Nyxt config."))))

(defun install-config (app)
  (handler-case
      (let* ((dir (merge-pathnames "nyxt/" (uiop:xdg-config-home)))
             (bridge (merge-pathnames "generix.lisp" dir))
             (init (merge-pathnames "config.lisp" dir))
             (loader "(load (merge-pathnames \"generix.lisp\" *load-truename*))"))
        (ensure-directories-exist bridge)
        (uiop:with-temporary-file (:stream out :pathname tmp :directory dir
                                   :direction :output :prefix ".generix-" :external-format :utf-8)
          (write-string (nyxt-generate-generix-config nil) out)
          (close out)
          (uiop:rename-file-overwriting-target tmp bridge))
        (unless (and (probe-file init) (search loader (uiop:read-file-string init)))
          (with-open-file (out init :direction :output :if-exists :append :if-does-not-exist :create)
            (format out "~%~A~%" loader)))
        (setf *message* "Generix Evil preset installed. Restart Nyxt and click Refresh."))
    (error (e) (setf *message* (format nil "Installation failed: ~A" e))))
  (update-desk app))

(defmethod win:app-handle-key :around ((app nyxt-bridge-app) win eng kc ks mods state)
  (if (and (eq *status* :offline) (= state 1) (zerop (logand mods #xfc)) (member ks '(#x67 #x47))
           (not (eq (ui-focused-node (ui-app-root app)) (desk-filter app))))
      (progn (install-config app) t)
      (call-next-method)))

(defmethod initialize-instance :after ((app nyxt-bridge-app) &key)
  (labels ((button (id label action &key primary hint)
             (make-instance 'ui-button :id id :label label :primary primary :hint hint
               :on-click (lambda ()
                           (funcall action)
                           (ui-invalidate (ui-app-root app)))))
           (open-address () (nyxt-open-url (address app)))
           (select (table) (declare (ignore table)) (update-selection app)))
    (let* ((tables (loop for name in '(:buffers :bookmarks :history)
                         collect (make-instance 'ui-table :id name :fit-viewport-p t :min-w 200
                                                :headers '("Title" "Site")
                                                :action #'select)))
           (tabs (make-instance 'ui-tab-view :id :tabs :min-w 190
                   :titles '("Buffers" "Bookmarks" "History")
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
                                 :hint "Nyxt bridge connection status"))
           (preview (make-instance 'preview :id :preview :min-w 180 :min-h 80))
           (focus (button :focus "Focus" (lambda () (nyxt-focus-buffer (selected-item app)))
                          :primary t :hint "Focus selected Nyxt buffer"))
           (install (button :install "[G] Install" (lambda () (install-config app))
                            :hint "Install Generix Evil/Motif Nyxt config [G]"))
           (open (button :open "Open URL" #'open-address :hint "Open URL or selected bookmark in Nyxt"))
           (sync (button :sync "Sync theme" (lambda () (nyxt-sync-theme nil))
                         :hint "Push active Generix theme to Nyxt"))
           (splice (button :splice "Splice to Workbench"
                           (lambda () (nyxt-splice-buffer-to-workbench (selected-item app)))
                           :hint "Splice buffer excerpt into Workbench")))
      (setf (desk-filter app) filter (desk-tabs app) tabs (desk-tables app) tables
            (desk-preview app) preview (desk-badge app) badge
            (desk-focus app) focus (desk-splice app) splice (desk-open app) open)
      (ui-attach (ui-app-root app)
        (make-instance 'ui-vstack :padding 10 :gap 8 :children
          (list (make-instance 'ui-hstack :padding 0 :gap 8 :children
                  (list badge (make-instance 'ui-label :text "Filter or URL")
                        filter (button :refresh "Refresh" #'refresh-nyxt :hint "Refresh Nyxt snapshot")))
                (make-instance 'ui-split-pane :min-w 300 :min-h 80 :weight 1 :children (list tabs preview))
                (make-instance 'ui-hstack :padding 0 :gap 6 :children
                  (list focus open sync splice
                        install
                        (button :copy-config "Copy config" (lambda () (copy-config app))
                                :hint "Copy Generix Nyxt config to clipboard")))
                (make-instance 'ui-readout-strip :padding 3 :gap 4 :children (list (desk-message app))))))
      (push app *desks*)
      (refresh-nyxt)
      (update-desk app)
      (ui-focus (ui-app-root app) (if (eq *status* :offline) install filter)))))

(defmethod win:app-window-closing :after ((app nyxt-bridge-app) window)
  (setf *desks* (delete app *desks*)))

(define-application nyxt-bridge (:title "Nyxt Browser Desk" :default-activity :dev)
  "Browse live Nyxt buffers, bookmarks and history." (make-instance 'nyxt-bridge-app))

(define-command open-nyxt-bridge ((object presentation-object)) ()
  "Open the native Nyxt Browser Desk."
  (declare (ignore object))
  (let ((s session:*active-session*))
    (when s
      (let ((win (win:launch-application 'nyxt-bridge (session:session-engine s))))
        (push win (session:session-native-windows s))
        (invoke-command 'focus-window (win:window-entry win))
        win))))
