(in-package #:generix.side2)

;;; side2d companion client.
;;;
;;; build/libgenerix_side2.so owns the socket on a plain pthread and publishes
;;; decoded control-plane events into an off-heap ring. Nothing here runs off
;;; the compositor thread: SIDE2-POLL reads one process-wide pending counter
;;; (no foreign call, no allocation while it is zero) and drains events into
;;; interned CLOS objects. The screens of attached terminals never reach the
;;; Lisp heap: the shim keeps their cells and paints them (section 5b).
;;;
;;; The companion attaches to a terminal only as an observer, which never
;;; resizes it, and never publishes EditorContext. The requests that change
;;; daemon state are each sent once for one user action: PromptAnswer,
;;; BufferResolveHunk, TerminalPaste, BufferOpen, a key or text typed into an
;;; attached terminal, and TerminalResize from SIDE2-CLAIM-TERMINAL-SIZE.
;;; Everything else it sends is a read.

;; The reviewer's and the terminal's additions are exported here so
;; lisp/package.lisp, which other work owns, stays as it is.
(export '(side2-reviewer-available-p
          ;; UTF-8 geometry
          utf8-boundary-p utf8-floor utf8-char-count utf8-column-byte utf8-line-starts
          utf8-string
          ;; Buffers under review
          side2-find-buffer side2-buffer-label side2-buffer-text-state side2-buffer-octets
          side2-buffer-string side2-buffer-line-count side2-buffer-line-bounds
          side2-buffer-line-string side2-buffer-byte-line side2-buffer-byte-position
          side2-buffer-position-byte
          side2-buffer-highlights side2-buffer-proposals side2-buffer-hunks
          side2-buffer-diagnostics side2-buffer-annotations side2-buffer-stamp
          side2-buffer-watched-p side2-watch-buffer side2-unwatch-buffer side2-open-buffer
          ;; Proposals and hunks
          side2-proposal side2-proposal-buffer side2-proposal-label side2-proposal-hunks
          side2-hunk side2-hunk-proposal side2-hunk-buffer side2-hunk-index side2-hunk-start
          side2-hunk-end side2-hunk-replacement side2-hunk-status side2-hunk-note
          side2-hunk-open-p side2-hunk-name side2-hunk-preview side2-hunk-patched-string
          side2-resolve-hunk
          ;; Diagnostics and annotations
          side2-diagnostic side2-diagnostic-buffer side2-diagnostic-line
          side2-diagnostic-column side2-diagnostic-end-line side2-diagnostic-end-column
          side2-diagnostic-severity side2-diagnostic-severity-label side2-diagnostic-message
          side2-annotation side2-annotation-buffer side2-annotation-line side2-annotation-text
          ;; Talking to an agent
          side2-send-to-agent
          ;; Terminals
          side2-terminals-available-p side2-terminal-serial side2-set-wake-callback
          side2-terminal-attached-p side2-attach-terminal side2-detach-terminal
          side2-send-terminal-key side2-send-terminal-text side2-paste-to-terminal
          side2-claim-terminal-size side2-scroll-terminal
          side2-terminal-info side2-terminal-row-text side2-terminal-cell side2-terminal-error
          side2-terminal-geometry side2-terminal-frames side2-paint-terminal
          ghostty-key ghostty-mods keysym-text
          ;; Commands
          accept-hunk reject-hunk send-to-side2-agent open-side2-buffer
          attach-side2-terminal detach-side2-terminal))

;;; ---------------------------------------------------------------------------
;;; 1. Foreign interface
;;; ---------------------------------------------------------------------------

(defparameter *shim-abi* 3
  "The shim ABI this file speaks. ABI 2 added buffers, proposals and paste;
ABI 3 added terminal grids, their painter and the wake callback.")
(defconstant +open-minimal+ 1
  "Hydrate with WorkspaceGet + AgentStatusList only (wire probes).")

(sb-alien:define-alien-routine ("gx_side2_abi_version" %abi-version) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_built_revision" %built-revision) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_opcode_count" %opcode-count) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_pending_ptr" %pending-ptr) sb-sys:system-area-pointer)
(sb-alien:define-alien-routine ("gx_side2_open" %open) sb-sys:system-area-pointer
  (socket-path sb-alien:c-string) (client-name sb-alien:c-string)
  (backoff-min-ms sb-alien:int) (backoff-max-ms sb-alien:int) (flags sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_close" %close) sb-alien:void
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_state" %state) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_next_event" %next-event) sb-alien:int
  (handle sb-sys:system-area-pointer)
  (data sb-sys:system-area-pointer :out) (len sb-alien:unsigned-int :out))
(sb-alien:define-alien-routine ("gx_side2_pop_event" %pop-event) sb-alien:void
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_refresh" %refresh) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_reconnect_now" %reconnect-now) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_answer_prompt" %answer-prompt) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (prompt-id (sb-alien:unsigned 64)) (prompt-epoch (sb-alien:unsigned 64))
  (idempotency-key sb-alien:c-string) (option-index sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_resolve_hunk" %resolve-hunk) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (buffer-id (sb-alien:unsigned 64)) (proposal-id (sb-alien:unsigned 64))
  (hunk-index sb-alien:unsigned-int) (accept sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_terminal_paste" %terminal-paste) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64)) (utf8 (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_open_buffer" %open-buffer) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_watch_buffer" %watch-buffer) sb-alien:int
  (handle sb-sys:system-area-pointer) (buffer-id (sb-alien:unsigned 64)) (on sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_term_serial_ptr" %term-serial-ptr)
    sb-sys:system-area-pointer)
(sb-alien:define-alien-routine ("generix_side2_set_wake_callback" %set-wake-callback)
    sb-alien:void
  (handle sb-sys:system-area-pointer) (callback sb-sys:system-area-pointer)
  (user sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_terminal_attach" %terminal-attach) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64)) (on sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_terminal_key" %terminal-key) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (key sb-alien:unsigned-int) (action sb-alien:unsigned-int) (mods sb-alien:unsigned-int)
  (utf8 (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_terminal_input" %terminal-input) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (bytes sb-sys:system-area-pointer) (len sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_terminal_resize" %terminal-resize) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int)
  (cell-w sb-alien:unsigned-int) (cell-h sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_scroll" %term-scroll) (sb-alien:signed 64)
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (mode sb-alien:int) (amount (sb-alien:signed 64)))
(sb-alien:define-alien-routine ("gx_side2_term_info" %term-info) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (out sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_term_error" %term-error) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_row_text" %term-row-text) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (row sb-alien:unsigned-int) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_cell" %term-cell) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (row sb-alien:unsigned-int) (column sb-alien:unsigned-int)
  (out sb-sys:system-area-pointer))
;; The canvas, view and rectangle are passed as addresses: a fixnum argument
;; allocates nothing, where a fresh pointer object would on every frame.
(sb-alien:define-alien-routine ("generix_side2_paint_terminal" %paint-terminal) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (bgra (sb-alien:unsigned 64)) (canvas-w sb-alien:int) (canvas-h sb-alien:int)
  (view (sb-alien:unsigned 64)) (full sb-alien:int) (out-rect (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_counter" %counter) (sb-alien:unsigned 64)
  (handle sb-sys:system-area-pointer) (which sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_fixture" %fixture) sb-alien:int
  (name sb-alien:c-string) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_frame_to_event" %frame-to-event) sb-alien:int
  (frame sb-sys:system-area-pointer) (len sb-alien:unsigned-int)
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))

(declaim (type (or null sb-sys:system-area-pointer) *pending-sap* *term-serial-sap*))
(defvar *pending-sap* nil
  "Address of the shim's atomic count of unread events, or NIL without the shim.")
(defvar *term-serial-sap* nil
  "Address of the shim's terminal change counter, or NIL without a terminal-capable shim.")
(defvar *library-loaded* nil)
(defvar *library-problem* "side2 client library not loaded"
  "Why the shim is unavailable, for display.")

(defun %library-candidates ()
  (remove nil
          (list (sb-posix:getenv "GENERIX_SIDE2_LIBRARY")
                "build/libgenerix_side2.so"
                (ignore-errors
                 (namestring (asdf:system-relative-pathname :generix "build/libgenerix_side2.so"))))))

(defun load-side2-library (&optional path)
  "Load the optional side2 shim once. Returns T when it is usable; a host
without a side2 checkout simply has no shim and Generix runs without it."
  (or *library-loaded*
      (dolist (candidate (if path (list path) (%library-candidates))
                         (progn (setf *library-problem*
                                      "libgenerix_side2.so is not built (make side2 needs a side2 checkout)")
                                nil))
        (let ((file (probe-file candidate)))
          (when file
            (return
              (handler-case
                  (progn
                    (sb-alien:load-shared-object (namestring file) :dont-save t)
                    (unless (= (%abi-version) *shim-abi*)
                      (error "shim ABI ~D, expected ~D; rebuild with make side2"
                             (%abi-version) *shim-abi*))
                    (setf *pending-sap* (%pending-ptr) *library-loaded* t))
                (error (c)
                  (setf *library-problem* (format nil "~A" c))
                  nil))))))))

(defun side2-available-p () (and *library-loaded* t))

(defun side2-reviewer-available-p ()
  "True when the loaded shim can read buffers and proposals. An image that
loaded the first shim keeps it until Generix restarts."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_watch_buffer")))))

(defun side2-protocol-info ()
  "Describe the side2 protocol the shim was compiled against."
  (if (load-side2-library)
      (list :available t :abi (%abi-version) :revision (%built-revision)
            :opcode-count (%opcode-count))
      (list :available nil :problem *library-problem*)))

(defun default-socket-path ()
  "The socket side2d listens on, resolved the way side2 itself resolves it."
  (let ((explicit (sb-posix:getenv "SIDE2_SOCKET"))
        (runtime (sb-posix:getenv "XDG_RUNTIME_DIR")))
    (cond ((and explicit (plusp (length explicit))) explicit)
          ((and runtime (plusp (length runtime))) (format nil "~A/side2/side2d.sock" runtime))
          (t "/tmp/side2/side2d.sock"))))

;;; ---------------------------------------------------------------------------
;;; 2. Object model
;;; ---------------------------------------------------------------------------

(defclass side2-endpoint ()
  ((name :initarg :name :initform "local" :reader endpoint-name)
   (socket-path :initarg :socket-path :reader endpoint-socket-path)
   (client-name :initarg :client-name :initform "generix" :reader endpoint-client-name)
   ;; :companion never publishes EditorContext; side2d keeps one slot for it.
   (mode :initarg :mode :initform :companion :reader endpoint-mode)
   ;; Policy for a future terminal attach. :observer never sends TerminalResize.
   (resize-policy :initarg :resize-policy :initform :observer :reader endpoint-resize-policy)
   (handle :initform nil :accessor endpoint-handle)
   (state :initform :closed :accessor endpoint-state)
   (message :initform "" :accessor endpoint-message)
   (attempt :initform 0 :accessor endpoint-attempt)
   (retry-ms :initform 0 :accessor endpoint-retry-ms)
   (synced :initform nil :accessor endpoint-synced-p)
   (daemon :initform nil :accessor endpoint-daemon)
   (next-request :initform 0 :accessor endpoint-next-request)
   (continuations :initform (make-hash-table) :reader endpoint-continuations)
   (decode-faults :initform 0 :accessor endpoint-decode-faults))
  (:documentation "One way to reach a side2d. The base class is a Unix socket on this host."))

(defclass side2-forwarded-endpoint (side2-endpoint)
  ((remote-host :initarg :remote-host :reader endpoint-remote-host)
   (remote-socket :initarg :remote-socket :initform nil :reader endpoint-remote-socket))
  (:documentation "A remote side2d whose socket is forwarded to SOCKET-PATH on this host
(ssh -L local.sock:remote.sock). The tunnel itself is managed outside Generix."))

(defgeneric endpoint-label (endpoint)
  (:method ((endpoint side2-endpoint)) (endpoint-name endpoint))
  (:method ((endpoint side2-forwarded-endpoint))
    (format nil "~A (ssh ~A)" (endpoint-name endpoint) (endpoint-remote-host endpoint))))

(defun endpoint-may-publish-editor-context-p (endpoint)
  "False for every companion endpoint: the daemon's single EditorContext slot
belongs to the editor the user is actually typing in."
  (not (eq (endpoint-mode endpoint) :companion)))

(defclass side2-object ()
  ((daemon :initarg :daemon :reader side2-object-daemon)
   (id :initarg :id :reader side2-object-id))
  (:documentation "A daemon-owned object, interned by id so views can hold it by identity."))

(defclass side2-daemon ()
  ((id :initarg :id :reader side2-daemon-id)
   (endpoint :initarg :endpoint :accessor side2-daemon-endpoint)
   (version :initform 0 :accessor side2-daemon-version)
   (workspace-rev :initform 0 :accessor side2-daemon-workspace-rev)
   (active-space-id :initform 0 :accessor side2-daemon-active-space-id)
   (spaces :initform nil :accessor side2-daemon-spaces)
   (terminals :initform nil :accessor side2-daemon-terminals)
   (buffers :initform nil :accessor side2-daemon-buffers)
   (agents :initform nil :accessor side2-daemon-agents)
   (prompts :initform nil :accessor side2-daemon-prompts)
   (tables :initform (make-hash-table :test #'equal) :reader %daemon-tables)))

(defclass side2-space (side2-object)
  ((name :initform "" :accessor side2-space-name)
   (cwd :initform "" :accessor side2-space-cwd)
   (active-tab-id :initform 0 :accessor side2-space-active-tab-id)
   (tabs :initform nil :accessor side2-space-tabs)
   (labels :initform nil :accessor side2-space-labels)))

(defclass side2-tab (side2-object)
  ((space :initform nil :accessor side2-tab-space)
   (title :initform "" :accessor side2-tab-title)
   (pinned :initform nil :accessor side2-tab-pinned-p)
   (panes :initform nil :accessor side2-tab-panes)
   (labels :initform nil :accessor side2-tab-labels)))

(defclass side2-pane (side2-object)
  ((tab :initform nil :accessor side2-pane-tab)
   (index :initform 0 :accessor side2-pane-index)
   (kind :initform :terminal :accessor side2-pane-kind)
   (terminal :initform nil :accessor side2-pane-terminal)
   (buffer :initform nil :accessor side2-pane-buffer)
   (name :initform "" :accessor side2-pane-name)
   (harness :initform "" :accessor side2-pane-harness)
   (cwd :initform "" :accessor side2-pane-cwd)
   (active :initform nil :accessor side2-pane-active-p)))

(defclass side2-terminal (side2-object)
  ((cols :initform 0 :accessor side2-terminal-cols)
   (rows :initform 0 :accessor side2-terminal-rows)
   (alive :initform t :accessor side2-terminal-alive-p)
   (exit-status :initform -1 :accessor side2-terminal-exit-status)
   (attention :initform nil :accessor side2-terminal-attention-p)
   (unread :initform nil :accessor side2-terminal-unread-p)
   ;; True while the shim keeps this terminal's screen (section 5b).
   (attached :initform nil :accessor side2-terminal-attached-p)))

(defclass side2-buffer (side2-object)
  ((path :initform "" :accessor side2-buffer-path)
   (revision :initform 0 :accessor side2-buffer-revision)
   (dirty :initform nil :accessor side2-buffer-dirty-p)
   ;; Review state. Text, highlights, diagnostics and annotations are held
   ;; only while the buffer is watched; proposals are always current.
   (watched :initform nil :accessor side2-buffer-watched-p)
   ;; NIL, :loading, :ready, :too-large or :missing.
   (text-state :initform nil :accessor side2-buffer-text-state)
   (octets :initform nil :accessor side2-buffer-octets)
   (line-starts :initform nil :accessor side2-buffer-line-starts)
   (highlights :initform nil :accessor side2-buffer-highlights)
   (highlight-revision :initform -1 :accessor side2-buffer-highlight-revision)
   (proposals :initform nil :accessor side2-buffer-proposals)
   (diagnostics :initform nil :accessor side2-buffer-diagnostics)
   (annotations :initform nil :accessor side2-buffer-annotations)
   (stamp :initform 0 :accessor side2-buffer-stamp))
  (:documentation "A side2d editor buffer. Its text is UTF-8 octets: every offset
side2d reports is a byte offset. STAMP changes whenever anything a review shows
about the buffer changes."))

(defclass side2-proposal (side2-object)
  ((buffer :initarg :buffer :reader side2-proposal-buffer)
   (label :initform "" :accessor side2-proposal-label)
   (hunks :initform nil :accessor side2-proposal-hunks))
  (:documentation "A set of edits an agent proposes for one buffer. Its id is the proposal id."))

(defclass side2-hunk (side2-object)
  ((proposal :initarg :proposal :reader side2-hunk-proposal)
   (index :initarg :index :reader side2-hunk-index)
   (start :initform 0 :accessor side2-hunk-start)
   (end :initform 0 :accessor side2-hunk-end)
   (replacement :initform (make-array 0 :element-type '(unsigned-byte 8))
                :accessor side2-hunk-replacement)
   ;; :open, :accepting, :rejecting, :accepted, :rejected or :gone.
   (status :initform :open :accessor side2-hunk-status)
   (note :initform "" :accessor side2-hunk-note))
  (:documentation "One edit of a proposal: replace the bytes [START, END) with
REPLACEMENT. Its id is (proposal-id . index)."))

(defclass side2-diagnostic (side2-object)
  ((buffer :initarg :buffer :reader side2-diagnostic-buffer)
   (line :initform 1 :accessor side2-diagnostic-line)
   (column :initform 1 :accessor side2-diagnostic-column)
   (end-line :initform 1 :accessor side2-diagnostic-end-line)
   (end-column :initform 1 :accessor side2-diagnostic-end-column)
   (severity :initform 1 :accessor side2-diagnostic-severity)
   (message :initform "" :accessor side2-diagnostic-message))
  (:documentation "A language-server finding. Lines and columns are 1-based and
columns count characters, as side2d reports them."))

(defclass side2-annotation (side2-object)
  ((buffer :initarg :buffer :reader side2-annotation-buffer)
   (line :initarg :line :reader side2-annotation-line)
   (text :initform "" :accessor side2-annotation-text))
  (:documentation "A note an agent left on a line (1-based). Its id is (buffer-id . line)."))

(defclass side2-agent (side2-object)
  ((state :initform :unknown :accessor side2-agent-state)
   (harness :initform "" :accessor side2-agent-harness)
   (detail :initform "" :accessor side2-agent-detail)
   (source :initform "" :accessor side2-agent-source)
   (external-session-id :initform "" :accessor side2-agent-external-session-id)
   (seq :initform 0 :accessor side2-agent-seq))
  (:documentation "Agent status of one terminal session. Its id is the session id."))

(defclass side2-prompt (side2-object)
  ((epoch :initarg :epoch :reader side2-prompt-epoch)
   (session-id :initform 0 :accessor side2-prompt-session-id)
   (question :initform "" :accessor side2-prompt-question)
   (options :initform nil :accessor side2-prompt-options)
   ;; :open, :answering, or the daemon's final status string.
   (status :initform :open :accessor side2-prompt-status)
   (choice :initform nil :accessor side2-prompt-choice)))

(defvar *endpoints* nil "Endpoints with a live shim connection, oldest first.")
(defvar *daemons* (make-hash-table) "Daemon id -> SIDE2-DAEMON, kept across reconnects.")
(declaim (type fixnum *model-generation*))
(defvar *model-generation* 0 "Bumped whenever the object model changes.")
(defvar *side2-event-hook* nil
  "Function designator called on the compositor thread as (KIND OBJECT) for
:agent-blocked, :prompt-opened, :prompt-resolved and :link.")

(defun side2-endpoints () (copy-list *endpoints*))
(defun side2-model-generation () *model-generation*)
(defun side2-daemons ()
  "Daemons of the configured endpoints, in endpoint order."
  (loop for endpoint in *endpoints*
        when (endpoint-daemon endpoint) collect (endpoint-daemon endpoint)))

(defun side2-daemon-live-p (daemon)
  (let ((endpoint (side2-daemon-endpoint daemon)))
    (and endpoint (eq (endpoint-daemon endpoint) daemon)
         (eq (endpoint-state endpoint) :connected))))

(defun %touch () (setf *model-generation* (logand (1+ *model-generation*) most-positive-fixnum)))
(defun %signal (kind object)
  (when *side2-event-hook*
    (handler-case (funcall *side2-event-hook* kind object)
      (error (c) (format *error-output* "~&[generix.side2] event hook: ~A~%" c)))))

(defun %intern (daemon class id &rest initargs)
  "Return the one CLASS instance for ID on DAEMON, and whether it is new."
  (let* ((key (cons class id)) (table (%daemon-tables daemon))
         (found (gethash key table)))
    (if found
        (values found nil)
        (values (setf (gethash key table)
                      (apply #'make-instance class :daemon daemon :id id initargs))
                t))))
(defun %lookup (daemon class id) (gethash (cons class id) (%daemon-tables daemon)))
(defun %retain (daemon class keep)
  "Forget interned CLASS instances that are not in KEEP."
  (let ((table (%daemon-tables daemon)) (dead nil))
    (maphash (lambda (key object)
               (when (and (eq (car key) class) (not (member object keep))) (push key dead)))
             table)
    (dolist (key dead) (remhash key table))))

(defun %retain-where (daemon class test keep)
  "Forget interned CLASS instances that satisfy TEST and are not in KEEP.
Returns the forgotten instances."
  (let ((table (%daemon-tables daemon)) (dead nil))
    (maphash (lambda (key object)
               (when (and (eq (car key) class) (funcall test object) (not (member object keep)))
                 (push (cons key object) dead)))
             table)
    (dolist (entry dead) (remhash (car entry) table))
    (mapcar #'cdr dead)))

(defun side2-find-buffer (daemon buffer-id) (%lookup daemon 'side2-buffer buffer-id))
(defun side2-hunk-buffer (hunk) (side2-proposal-buffer (side2-hunk-proposal hunk)))
(defun side2-hunk-open-p (hunk) (eq (side2-hunk-status hunk) :open))
(defun side2-buffer-hunks (buffer)
  "Every pending hunk of BUFFER, in proposal order."
  (loop for proposal in (side2-buffer-proposals buffer) append (side2-proposal-hunks proposal)))
(defun side2-find-terminal (daemon session-id) (%lookup daemon 'side2-terminal session-id))
(defun side2-find-agent (daemon session-id) (%lookup daemon 'side2-agent session-id))
(defun side2-agent-terminal (agent)
  (side2-find-terminal (side2-object-daemon agent) (side2-object-id agent)))
(defun side2-terminal-agent (terminal)
  (side2-find-agent (side2-object-daemon terminal) (side2-object-id terminal)))
(defun side2-prompt-agent (prompt)
  (side2-find-agent (side2-object-daemon prompt) (side2-prompt-session-id prompt)))
(defun side2-prompt-open-p (prompt) (member (side2-prompt-status prompt) '(:open :answering)))
(defun side2-terminal-pane (terminal)
  "The first pane showing TERMINAL, if any tab does."
  (dolist (space (side2-daemon-spaces (side2-object-daemon terminal)))
    (dolist (tab (side2-space-tabs space))
      (dolist (pane (side2-tab-panes tab))
        (when (eq (side2-pane-terminal pane) terminal) (return-from side2-terminal-pane pane))))))

(defun side2-all-agents ()
  "Agent rows of every live daemon."
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon) append (copy-list (side2-daemon-agents daemon))))
(defun side2-open-prompts ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (remove-if-not #'side2-prompt-open-p (side2-daemon-prompts daemon))))

(defun side2-agent-summary ()
  "Values: blocked, working, idle agents, open prompts, and the link state of the
first endpoint (:none without one). Unknown and exited sessions are not counted."
  (let ((blocked 0) (working 0) (idle 0))
    (dolist (agent (side2-all-agents))
      (case (side2-agent-state agent)
        (:blocked (incf blocked)) (:working (incf working)) (:idle (incf idle))))
    (values blocked working idle (length (side2-open-prompts))
            (cond ((null *endpoints*) :none)
                  ((find :connected *endpoints* :key #'endpoint-state) :connected)
                  (t (endpoint-state (first *endpoints*)))))))

;;; ---------------------------------------------------------------------------
;;; 2b. UTF-8 geometry
;;; ---------------------------------------------------------------------------
;;;
;;; side2d addresses buffer text by byte offset. A view needs lines and
;;; character columns. These functions map between the two without decoding
;;; more than the line being asked about.

(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline %continuation-byte-p))
(defun %continuation-byte-p (byte) (= #x80 (logand #xC0 byte)))

(defun utf8-boundary-p (octets index)
  "True when INDEX does not fall inside a multi-byte character of OCTETS."
  (or (<= index 0) (>= index (length octets))
      (not (%continuation-byte-p (aref octets index)))))

(defun utf8-floor (octets index)
  "INDEX clamped to OCTETS and moved back to the start of its character."
  (let ((index (max 0 (min index (length octets)))))
    (loop until (utf8-boundary-p octets index) do (decf index))
    index))

(defun utf8-char-count (octets start end)
  "Characters that start in the bytes [START, END) of OCTETS."
  (loop for i from (max 0 start) below (min end (length octets))
        count (not (%continuation-byte-p (aref octets i)))))

(defun utf8-column-byte (octets start end column)
  "Byte offset of character COLUMN (0-based) in the bytes [START, END),
clamped to END."
  (let ((i start))
    (loop while (and (plusp column) (< i end))
          do (incf i)
             (loop while (and (< i end) (%continuation-byte-p (aref octets i))) do (incf i))
             (decf column))
    i))

(defun utf8-string (octets &optional (start 0) (end (length octets)))
  (sb-ext:octets-to-string octets :start start :end end
                                  :external-format (list :utf-8 :replacement (code-char #xFFFD))))

(defun utf8-line-starts (octets)
  "Byte offset at which each line of OCTETS starts. There is always a first line."
  (let ((starts (list 0)))
    (dotimes (i (length octets))
      (when (= 10 (aref octets i)) (push (1+ i) starts)))
    (coerce (nreverse starts) 'simple-vector)))

(defun %line-of-byte (starts byte)
  "Index of the last line that starts at or before BYTE."
  (let ((low 0) (high (1- (length starts))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (svref starts middle) byte) (setf low middle) (setf high (1- middle)))))
    low))

(defun side2-buffer-line-count (buffer)
  "Lines of BUFFER's loaded text. A final newline does not start another line."
  (let ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer)))
    (cond ((null octets) 0)
          ((and (> (length starts) 1)
                (= (svref starts (1- (length starts))) (length octets)))
           (1- (length starts)))
          (t (length starts)))))

(defun side2-buffer-line-bounds (buffer line)
  "Byte range of LINE (0-based) of BUFFER, without its line terminator."
  (let* ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer))
         (line (max 0 (min line (1- (length starts)))))
         (start (svref starts line))
         (end (if (< (1+ line) (length starts)) (1- (svref starts (1+ line))) (length octets))))
    (when (and (> end start) (= 13 (aref octets (1- end)))) (decf end))
    (values start end)))

(defun side2-buffer-line-string (buffer line)
  (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
    (utf8-string (side2-buffer-octets buffer) start end)))

(defun side2-buffer-byte-line (buffer byte)
  "The 0-based line of BUFFER that holds byte offset BYTE."
  (%line-of-byte (side2-buffer-line-starts buffer) byte))

(defun side2-buffer-byte-position (buffer byte)
  "Line and character column, both 0-based, of byte offset BYTE in BUFFER."
  (let* ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer))
         (byte (utf8-floor octets byte))
         (line (%line-of-byte starts byte)))
    (values line (utf8-char-count octets (svref starts line) byte))))

(defun side2-buffer-position-byte (buffer line column)
  "Byte offset of character COLUMN on LINE (both 0-based), clamped to the line."
  (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
    (utf8-column-byte (side2-buffer-octets buffer) start end column)))

(defun side2-buffer-string (buffer)
  "BUFFER's loaded text as a string, or NIL."
  (let ((octets (side2-buffer-octets buffer))) (and octets (utf8-string octets))))

(defun %hunk-fits-p (hunk octets)
  (let ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk)))
    (and octets (<= 0 start end (length octets))
         (utf8-boundary-p octets start) (utf8-boundary-p octets end))))

(defun %hunk-region (hunk octets starts)
  "The whole lines HUNK touches. Values: first line, and the byte range of
those lines with their terminators. Lines inserted between two lines touch none."
  (let* ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk))
         (replacement (side2-hunk-replacement hunk))
         (first (%line-of-byte starts start)))
    (if (and (= start end) (= start (svref starts first))
             (or (= start (length octets))
                 (and (plusp (length replacement))
                      (= 10 (aref replacement (1- (length replacement)))))))
        (values first start start)
        (let ((last (%line-of-byte starts (if (> end start) (1- end) start))))
          (values first (svref starts first)
                  (if (< (1+ last) (length starts)) (svref starts (1+ last)) (length octets)))))))

(defun %region-lines (octets mark-start mark-end)
  "Split OCTETS into lines. Each is (string from to): the character columns of
the bytes [MARK-START, MARK-END) that lie on that line."
  (let ((lines nil) (pos 0) (n (length octets)))
    (loop while (< pos n) do
      (let* ((newline (position 10 octets :start pos))
             (end (or newline n))
             (text-end (if (and (> end pos) (= 13 (aref octets (1- end)))) (1- end) end))
             (from (max pos (min mark-start text-end)))
             (to (max from (min mark-end text-end))))
        (push (list (utf8-string octets pos text-end)
                    (utf8-char-count octets pos from)
                    (utf8-char-count octets pos to))
              lines)
        (setf pos (if newline (1+ newline) n))))
    (nreverse lines)))

(defun side2-hunk-preview (hunk)
  "How HUNK changes its buffer, as whole lines: a plist of :FIRST-LINE (0-based),
:OLD and :NEW. Each line is (string from to), where the characters at columns
[from, to) are the ones the hunk replaces or inserts. NIL while the buffer's
text is not loaded or the hunk no longer fits it."
  (let* ((buffer (side2-hunk-buffer hunk)) (octets (side2-buffer-octets buffer)))
    (when (%hunk-fits-p hunk octets)
      (multiple-value-bind (first region-start region-end)
          (%hunk-region hunk octets (side2-buffer-line-starts buffer))
        (let* ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk))
               (replacement (side2-hunk-replacement hunk))
               (offset (- start region-start)))
          (list :first-line first
                :old (%region-lines (subseq octets region-start region-end)
                                    offset (- end region-start))
                :new (%region-lines (concatenate 'octet-vector
                                                 (subseq octets region-start start)
                                                 replacement
                                                 (subseq octets end region-end))
                                    offset (+ offset (length replacement)))))))))

(defun side2-hunk-patched-string (hunk)
  "The buffer's whole text with HUNK applied, and the character range the
replacement occupies in it. NIL when the hunk does not fit the loaded text."
  (let* ((buffer (side2-hunk-buffer hunk)) (octets (side2-buffer-octets buffer)))
    (when (%hunk-fits-p hunk octets)
      (let* ((start (side2-hunk-start hunk)) (replacement (side2-hunk-replacement hunk))
             (from (utf8-char-count octets 0 start)))
        (values (utf8-string (concatenate 'octet-vector (subseq octets 0 start) replacement
                                          (subseq octets (side2-hunk-end hunk))))
                from
                (+ from (utf8-char-count replacement 0 (length replacement))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Event records
;;; ---------------------------------------------------------------------------

(define-condition side2-decode-error (error)
  ((detail :initarg :detail :reader decode-error-detail))
  (:report (lambda (c s) (format s "Malformed side2 event: ~A" (decode-error-detail c)))))

(defstruct (reader (:constructor make-reader (octets)))
  (octets nil :type (simple-array (unsigned-byte 8) (*)))
  (pos 0 :type fixnum))

(defun rd-bytes (r n)
  (let ((start (reader-pos r)))
    (when (> (+ start n) (length (reader-octets r)))
      (error 'side2-decode-error :detail "truncated record"))
    (setf (reader-pos r) (+ start n))
    start))
(defun rd-u8 (r) (aref (reader-octets r) (rd-bytes r 1)))
(defun rd-flag (r) (/= 0 (rd-u8 r)))
(defun rd-uint (r n)
  (let ((start (rd-bytes r n)) (octets (reader-octets r)) (value 0))
    (dotimes (i n value)
      (setf value (logior value (ash (aref octets (+ start i)) (* 8 i)))))))
(defun rd-u32 (r) (rd-uint r 4))
(defun rd-u64 (r) (rd-uint r 8))
(defun rd-i32 (r) (let ((v (rd-u32 r))) (if (logbitp 31 v) (- v (ash 1 32)) v)))
(defun rd-string (r)
  (let* ((n (rd-u32 r)) (start (rd-bytes r n)))
    (sb-ext:octets-to-string (reader-octets r) :start start :end (+ start n)
                             :external-format '(:utf-8 :replacement #\?))))
(defun rd-octets (r)
  (let* ((n (rd-u32 r)) (start (rd-bytes r n)))
    (subseq (reader-octets r) start (+ start n))))
(defun rd-count (r)
  (let ((n (rd-u32 r)))
    (when (> n (length (reader-octets r))) (error 'side2-decode-error :detail "implausible count"))
    n))
(defun rd-list (r item) (loop repeat (rd-count r) collect (funcall item r)))
(defun rd-labels (r) (rd-list r (lambda (r) (let ((key (rd-string r))) (cons key (rd-string r))))))

(defparameter *event-kinds*
  #(nil :state :terminals :buffers :workspace :agents :prompts :prompt-result
    :terminal-status :buffer :error :ack :synced :reply
    :buffer-text :buffer-delta :highlights :proposals :diagnostics :annotations))
(defparameter *highlight-kinds*
  #(:keyword :type :function :string :comment :number :operator :property :constant))
(defparameter *link-states* #(:disconnected :connecting :connected :version-mismatch :closed))
(defparameter *agent-states* #(:unknown :idle :working :blocked :exited))
(defparameter *pane-kinds* #(:terminal :editor :custom))
(defun %enum (table index) (if (< index (length table)) (aref table index) :unknown))

(defun decode-event (octets)
  "Turn one shim event record into a plist. Pure: it touches no model state."
  (let* ((r (make-reader octets))
         (kind (%enum *event-kinds* (rd-u32 r)))
         (flags (rd-u32 r))
         (request (rd-u64 r)))
    (flet ((agent (r)
             (list :session-id (rd-u64 r) :state (%enum *agent-states* (rd-u32 r))
                   :seq (rd-u64 r) :harness (rd-string r) :detail (rd-string r)
                   :source (rd-string r) :external-session-id (rd-string r)))
           (prompt (r)
             (list :daemon-id (rd-u64 r) :session-id (rd-u64 r) :prompt-id (rd-u64 r)
                   :epoch (rd-u64 r) :question (rd-string r)
                   :options (rd-list r #'rd-string))))
      (list* :kind kind :full (logbitp 0 flags) :request request
             (ecase kind
               (:state (list :state (%enum *link-states* (rd-u32 r)) :attempt (rd-u32 r)
                             :retry-ms (rd-u32 r) :version (rd-u32 r)
                             :daemon-id (rd-u64 r) :message (rd-string r)))
               (:terminals
                (list :items (rd-list r (lambda (r)
                                          (list :id (rd-u64 r) :cols (rd-u32 r) :rows (rd-u32 r)
                                                :alive (rd-flag r) :exit-status (rd-i32 r))))))
               (:buffers
                (list :items (rd-list r (lambda (r)
                                          (list :id (rd-u64 r) :revision (rd-u64 r)
                                                :dirty (rd-flag r) :path (rd-string r))))))
               (:workspace
                (list :revision (rd-u64 r) :active-space-id (rd-u64 r)
                      :spaces
                      (rd-list r (lambda (r)
                                   (list :id (rd-u64 r) :active-tab-id (rd-u64 r)
                                         :name (rd-string r) :cwd (rd-string r)
                                         :tab-order (rd-list r #'rd-u64) :labels (rd-labels r))))
                      :tabs
                      (rd-list r (lambda (r)
                                   (list :id (rd-u64 r) :space-id (rd-u64 r) :title (rd-string r)
                                         :pinned (rd-flag r) :active-leaf (rd-u32 r)
                                         :labels (rd-labels r)
                                         :nodes
                                         (rd-list r (lambda (r)
                                                      (list :split (rd-flag r) :vertical (rd-flag r)
                                                            :ratio (rd-u32 r) :first (rd-u32 r)
                                                            :second (rd-u32 r)
                                                            :pane-kind (%enum *pane-kinds* (rd-u8 r))
                                                            :session-id (rd-u64 r)
                                                            :buffer-id (rd-u64 r)
                                                            :name (rd-string r)
                                                            :harness (rd-string r)
                                                            :external-session-id (rd-string r)
                                                            :cwd (rd-string r)))))))))
               (:agents (list :items (rd-list r #'agent)))
               (:prompts (list :items (rd-list r #'prompt)))
               (:prompt-result (list :prompt-id (rd-u64 r) :epoch (rd-u64 r)
                                     :option (rd-i32 r) :status (rd-string r)))
               (:terminal-status (list :session-id (rd-u64 r) :attention (rd-flag r)
                                       :unread (rd-flag r) :alive (rd-flag r)
                                       :exit-status (rd-i32 r)))
               (:buffer (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r)))
               (:error (list :code (rd-u32 r) :message (rd-string r)))
               ((:ack :synced) nil)
               (:reply (list :opcode (rd-u32 r)))
               (:buffer-text
                (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r) :cursor (rd-u64 r)
                      :path (rd-string r) :text (rd-octets r)
                      :truncated (logbitp 1 flags) :missing (logbitp 2 flags)))
               (:buffer-delta
                (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r)
                      :start (rd-u64 r) :end (rd-u64 r) :replacement (rd-octets r)))
               (:highlights
                (list :id (rd-u64 r) :revision (rd-u64 r)
                      ;; Flat (start end kind) triples: a large file has many.
                      :spans (let* ((n (rd-count r)) (spans (make-array (* 3 n))))
                               (dotimes (i n spans)
                                 (setf (svref spans (* 3 i)) (rd-u32 r)
                                       (svref spans (+ 1 (* 3 i))) (rd-u32 r)
                                       (svref spans (+ 2 (* 3 i)))
                                       (%enum *highlight-kinds* (rd-u8 r)))))))
               (:proposals
                (list :id (rd-u64 r)
                      :items
                      (rd-list r (lambda (r)
                                   (list :proposal-id (rd-u64 r) :label (rd-string r)
                                         :hunks
                                         (rd-list r (lambda (r)
                                                      (list :start (rd-u64 r) :end (rd-u64 r)
                                                            :index (rd-u32 r)
                                                            :replacement (rd-octets r)))))))))
               (:diagnostics
                (list :id (rd-u64 r)
                      :items (rd-list r (lambda (r)
                                          (list :line (rd-u32 r) :column (rd-u32 r)
                                                :end-line (rd-u32 r) :end-column (rd-u32 r)
                                                :severity (rd-u32 r) :message (rd-string r))))))
               (:annotations
                (list :id (rd-u64 r)
                      :items (rd-list r (lambda (r) (list :line (rd-u32 r) :text (rd-string r)))))))))))

(defun %copy-foreign (sap length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length octets) (setf (aref octets i) (sb-sys:sap-ref-8 sap i)))))

(defun side2-wire-fixture (name)
  "Bytes of the named sample message, produced by side2's own encoder, or NIL."
  (when (load-side2-library)
    (let* ((cap 4096) (buffer (sb-alien:make-alien (sb-alien:unsigned 8) cap)))
      (unwind-protect
           (let ((n (%fixture name (sb-alien:alien-sap buffer) cap)))
             (when (plusp n) (%copy-foreign (sb-alien:alien-sap buffer) n)))
        (sb-alien:free-alien buffer)))))

(defun side2-decode-frame (frame)
  "Decode one complete wire frame (length prefix included) with side2's decoder
and return the event plist, :IGNORED for traffic the companion skips, or
:MALFORMED."
  (when (load-side2-library)
    (let* ((cap 65536) (n (length frame))
           (in (sb-alien:make-alien (sb-alien:unsigned 8) (max 1 n)))
           (out (sb-alien:make-alien (sb-alien:unsigned 8) cap)))
      (unwind-protect
           (progn
             (dotimes (i n) (setf (sb-sys:sap-ref-8 (sb-alien:alien-sap in) i) (aref frame i)))
             (let ((got (%frame-to-event (sb-alien:alien-sap in) n (sb-alien:alien-sap out) cap)))
               (cond ((plusp got) (decode-event (%copy-foreign (sb-alien:alien-sap out) got)))
                     ((zerop got) :ignored)
                     (t :malformed))))
        (sb-alien:free-alien in)
        (sb-alien:free-alien out)))))

;;; ---------------------------------------------------------------------------
;;; 4. Applying events (compositor thread)
;;; ---------------------------------------------------------------------------

(defun %fail-continuations (endpoint reason)
  (let ((pending nil))
    (maphash (lambda (id fn) (push (cons id fn) pending)) (endpoint-continuations endpoint))
    (clrhash (endpoint-continuations endpoint))
    (dolist (entry pending)
      (handler-case (funcall (cdr entry) (list :kind :disconnected :message reason))
        (error (c) (format *error-output* "~&[generix.side2] continuation: ~A~%" c))))))

(defun %apply-state (endpoint event)
  (let ((state (getf event :state)) (previous (endpoint-state endpoint)))
    (setf (endpoint-state endpoint) state
          (endpoint-message endpoint) (getf event :message)
          (endpoint-attempt endpoint) (getf event :attempt)
          (endpoint-retry-ms endpoint) (getf event :retry-ms))
    (if (eq state :connected)
        (let* ((id (getf event :daemon-id))
               (daemon (or (gethash id *daemons*)
                           (setf (gethash id *daemons*)
                                 (make-instance 'side2-daemon :id id :endpoint endpoint)))))
          (setf (side2-daemon-endpoint daemon) endpoint
                (side2-daemon-version daemon) (getf event :version)
                (endpoint-daemon endpoint) daemon
                (endpoint-synced-p endpoint) nil))
        (progn
          (setf (endpoint-synced-p endpoint) nil)
          (%fail-continuations endpoint (getf event :message))
          ;; An unanswered request can no longer complete; let the user retry.
          (let ((daemon (endpoint-daemon endpoint)))
            (when daemon
              (dolist (prompt (side2-daemon-prompts daemon))
                (when (eq (side2-prompt-status prompt) :answering)
                  (setf (side2-prompt-status prompt) :open)))
              (dolist (buffer (side2-daemon-buffers daemon))
                (dolist (hunk (side2-buffer-hunks buffer))
                  (when (member (side2-hunk-status hunk) '(:accepting :rejecting))
                    (setf (side2-hunk-status hunk) :open)
                    (%bump buffer))))))))
    (unless (eq state previous) (%signal :link endpoint))))

(defun %apply-terminals (daemon event)
  (setf (side2-daemon-terminals daemon)
        (loop for item in (getf event :items)
              for terminal = (%intern daemon 'side2-terminal (getf item :id))
              do (setf (side2-terminal-cols terminal) (getf item :cols)
                       (side2-terminal-rows terminal) (getf item :rows)
                       (side2-terminal-alive-p terminal) (getf item :alive)
                       (side2-terminal-exit-status terminal) (getf item :exit-status))
              collect terminal))
  (%retain daemon 'side2-terminal (side2-daemon-terminals daemon)))

(defun %bump (buffer)
  (setf (side2-buffer-stamp buffer)
        (logand (1+ (side2-buffer-stamp buffer)) most-positive-fixnum)))

(defun %set-buffer-text (buffer octets)
  (setf (side2-buffer-octets buffer) octets
        (side2-buffer-line-starts buffer) (and octets (utf8-line-starts octets))))

(defun %prune-review (daemon)
  "Forget proposals, hunks, diagnostics and annotations of buffers that are gone."
  (flet ((orphan (reader)
           (lambda (object) (not (member (funcall reader object) (side2-daemon-buffers daemon))))))
    (%retain-where daemon 'side2-proposal (orphan #'side2-proposal-buffer) nil)
    (%retain-where daemon 'side2-hunk (orphan #'side2-hunk-buffer) nil)
    (%retain-where daemon 'side2-diagnostic (orphan #'side2-diagnostic-buffer) nil)
    (%retain-where daemon 'side2-annotation (orphan #'side2-annotation-buffer) nil)))

(defun %apply-buffers (daemon event)
  (setf (side2-daemon-buffers daemon)
        (loop for item in (getf event :items)
              for buffer = (%intern daemon 'side2-buffer (getf item :id))
              do (setf (side2-buffer-path buffer) (getf item :path)
                       (side2-buffer-dirty-p buffer) (getf item :dirty))
                 ;; Loaded text carries its own revision: a listing must not
                 ;; move it past edits that are still on their way.
                 (unless (side2-buffer-octets buffer)
                   (setf (side2-buffer-revision buffer) (getf item :revision)))
              collect buffer))
  (%retain daemon 'side2-buffer (side2-daemon-buffers daemon))
  (%prune-review daemon))

(defun %buffer-for-event (daemon id)
  "The buffer ID names. One side2d has not listed to us yet is interned bare and
a fresh listing is requested to fill it in."
  (multiple-value-bind (buffer new) (%intern daemon 'side2-buffer id)
    (when new
      (setf (side2-daemon-buffers daemon) (append (side2-daemon-buffers daemon) (list buffer)))
      (let* ((endpoint (side2-daemon-endpoint daemon))
             (handle (and endpoint (endpoint-handle endpoint))))
        (when handle (%refresh handle))))
    buffer))

(defun %apply-buffer-text (daemon event)
  (let* ((id (getf event :id))
         (buffer (if (getf event :missing)
                     (%lookup daemon 'side2-buffer id)
                     (%buffer-for-event daemon id))))
    (when buffer
      (cond ((getf event :missing)
             (%set-buffer-text buffer nil)
             (setf (side2-buffer-text-state buffer) :missing
                   (side2-buffer-highlights buffer) nil))
            (t
             (when (plusp (length (getf event :path)))
               (setf (side2-buffer-path buffer) (getf event :path)))
             (setf (side2-buffer-revision buffer) (getf event :revision)
                   (side2-buffer-dirty-p buffer) (getf event :dirty))
             ;; Text is kept only for a watched buffer: nothing would keep an
             ;; unwatched copy current.
             (when (side2-buffer-watched-p buffer)
               (cond ((getf event :truncated)
                      (%set-buffer-text buffer nil)
                      (setf (side2-buffer-text-state buffer) :too-large))
                     (t
                      (%set-buffer-text buffer (getf event :text))
                      (setf (side2-buffer-text-state buffer) :ready)))
               (unless (eql (side2-buffer-highlight-revision buffer)
                            (side2-buffer-revision buffer))
                 (setf (side2-buffer-highlights buffer) nil)))))
      (%bump buffer))))

(defun %shift-hunks (buffer start end inserted)
  "What side2d's store does to pending hunks on an edit: drop the ones the edit
overlaps and move the ones behind it. Doing the same here keeps every hunk
aligned with the text until side2d's own listing arrives."
  (let ((delta (- inserted (- end start))))
    (dolist (proposal (side2-buffer-proposals buffer))
      (setf (side2-proposal-hunks proposal)
            (remove-if (lambda (hunk)
                         (let ((from (side2-hunk-start hunk)) (to (side2-hunk-end hunk)))
                           (cond ((and (= from start) (or (= from to) (= start end))) t)
                                 ((<= to start) nil)
                                 ((< from end) t)
                                 (t (setf (side2-hunk-start hunk) (+ from delta)
                                          (side2-hunk-end hunk) (+ to delta))
                                    nil))))
                       (side2-proposal-hunks proposal))))
    (setf (side2-buffer-proposals buffer)
          (remove-if-not #'side2-proposal-hunks (side2-buffer-proposals buffer)))))

(defun %apply-buffer-delta (endpoint daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id)))
        (handle (endpoint-handle endpoint)))
    (if (null buffer)
        (when handle (%refresh handle))
        (let ((octets (side2-buffer-octets buffer)) (previous (side2-buffer-revision buffer))
              (revision (getf event :revision)) (start (getf event :start))
              (end (getf event :end)) (replacement (getf event :replacement)))
          (cond ((null octets)
                 ;; No text held: only the summary moves.
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)))
                ((<= revision previous))        ; already in our snapshot
                ((and (= revision (1+ previous)) (<= 0 start end (length octets))
                      (utf8-boundary-p octets start) (utf8-boundary-p octets end))
                 (%set-buffer-text buffer (concatenate 'octet-vector (subseq octets 0 start)
                                                       replacement (subseq octets end)))
                 (%shift-hunks buffer start end (length replacement))
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)
                       (side2-buffer-highlights buffer) nil))
                (t
                 ;; An edit went missing. Read the buffer again rather than guess.
                 (%set-buffer-text buffer nil)
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)
                       (side2-buffer-text-state buffer) :loading
                       (side2-buffer-highlights buffer) nil)
                 (when (and handle (side2-reviewer-available-p))
                   (%watch-buffer handle (side2-object-id buffer) 1))))
          (%bump buffer)))))

(defun %apply-highlights (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    ;; Spans for a revision we have moved past would colour the wrong bytes.
    (when (and buffer (side2-buffer-octets buffer)
               (= (getf event :revision) (side2-buffer-revision buffer)))
      (setf (side2-buffer-highlights buffer) (getf event :spans)
            (side2-buffer-highlight-revision buffer) (getf event :revision))
      (%bump buffer))))

(defun %apply-proposals (daemon event)
  (let ((buffer (%buffer-for-event daemon (getf event :id))) (hunks nil))
    (setf (side2-buffer-proposals buffer)
          (loop for item in (getf event :items)
                for proposal = (%intern daemon 'side2-proposal (getf item :proposal-id)
                                        :buffer buffer)
                do (setf (side2-proposal-label proposal) (getf item :label)
                         (side2-proposal-hunks proposal)
                         (loop for entry in (getf item :hunks)
                               for hunk = (%intern daemon 'side2-hunk
                                                   (cons (getf item :proposal-id)
                                                         (getf entry :index))
                                                   :proposal proposal :index (getf entry :index))
                               do (setf (side2-hunk-start hunk) (getf entry :start)
                                        (side2-hunk-end hunk) (getf entry :end)
                                        (side2-hunk-replacement hunk) (getf entry :replacement))
                                  (push hunk hunks)
                               collect hunk))
                collect proposal))
    (%retain-where daemon 'side2-proposal
                   (lambda (proposal) (eq buffer (side2-proposal-buffer proposal)))
                   (side2-buffer-proposals buffer))
    ;; A hunk that left the listing was resolved, by us or by someone else.
    (dolist (hunk (%retain-where daemon 'side2-hunk
                                 (lambda (hunk) (eq buffer (side2-hunk-buffer hunk))) hunks))
      (setf (side2-hunk-status hunk)
            (case (side2-hunk-status hunk)
              (:accepting :accepted) (:rejecting :rejected) (:open :gone)
              (t (side2-hunk-status hunk)))))
    (%bump buffer)))

(defun %apply-diagnostics (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    (when buffer
      (setf (side2-buffer-diagnostics buffer)
            (loop for item in (getf event :items)
                  for diagnostic = (%intern daemon 'side2-diagnostic
                                            (list (getf event :id) (getf item :line)
                                                  (getf item :column) (getf item :end-line)
                                                  (getf item :end-column) (getf item :severity)
                                                  (getf item :message))
                                            :buffer buffer)
                  do (setf (side2-diagnostic-line diagnostic) (getf item :line)
                           (side2-diagnostic-column diagnostic) (getf item :column)
                           (side2-diagnostic-end-line diagnostic) (getf item :end-line)
                           (side2-diagnostic-end-column diagnostic) (getf item :end-column)
                           (side2-diagnostic-severity diagnostic) (getf item :severity)
                           (side2-diagnostic-message diagnostic) (getf item :message))
                  collect diagnostic))
      (%retain-where daemon 'side2-diagnostic
                     (lambda (diagnostic) (eq buffer (side2-diagnostic-buffer diagnostic)))
                     (side2-buffer-diagnostics buffer))
      (%bump buffer))))

(defun %apply-annotations (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    (when buffer
      (setf (side2-buffer-annotations buffer)
            (sort (loop for item in (getf event :items)
                        for annotation = (%intern daemon 'side2-annotation
                                                  (cons (getf event :id) (getf item :line))
                                                  :buffer buffer :line (getf item :line))
                        do (setf (side2-annotation-text annotation) (getf item :text))
                        collect annotation)
                  #'< :key #'side2-annotation-line))
      (%retain-where daemon 'side2-annotation
                     (lambda (annotation) (eq buffer (side2-annotation-buffer annotation)))
                     (side2-buffer-annotations buffer))
      (%bump buffer))))

(defun %ensure-terminal (daemon session-id)
  (multiple-value-bind (terminal new) (%intern daemon 'side2-terminal session-id)
    (when new
      (setf (side2-daemon-terminals daemon)
            (append (side2-daemon-terminals daemon) (list terminal))))
    terminal))

(defun %tab-leaves (nodes)
  "Leaf node indices in visual order. Malformed trees degrade to index order."
  (let ((count (length nodes)) (seen nil) (leaves nil))
    (labels ((walk (index)
               (when (and (< index count) (not (member index seen)))
                 (push index seen)
                 (let ((node (nth index nodes)))
                   (if (getf node :split)
                       (progn (walk (getf node :first)) (walk (getf node :second)))
                       (push index leaves))))))
      (when (plusp count) (walk 0)))
    (nreverse leaves)))

(defun %apply-workspace (daemon event)
  (let ((tabs nil) (panes nil) (spaces nil))
    (dolist (item (getf event :tabs))
      (let ((tab (%intern daemon 'side2-tab (getf item :id))) (nodes (getf item :nodes)))
        (setf (side2-tab-title tab) (getf item :title)
              (side2-tab-pinned-p tab) (getf item :pinned)
              (side2-tab-labels tab) (getf item :labels)
              (side2-tab-space tab) nil
              (side2-tab-panes tab)
              (loop for index in (%tab-leaves nodes)
                    for node = (nth index nodes)
                    for pane = (%intern daemon 'side2-pane (cons (getf item :id) index))
                    do (setf (side2-pane-tab pane) tab
                             (side2-pane-index pane) index
                             (side2-pane-kind pane) (getf node :pane-kind)
                             (side2-pane-name pane) (getf node :name)
                             (side2-pane-harness pane) (getf node :harness)
                             (side2-pane-cwd pane) (getf node :cwd)
                             (side2-pane-active-p pane) (= index (getf item :active-leaf))
                             (side2-pane-terminal pane)
                             (when (and (eq (getf node :pane-kind) :terminal)
                                        (plusp (getf node :session-id)))
                               (%ensure-terminal daemon (getf node :session-id)))
                             (side2-pane-buffer pane)
                             (when (plusp (getf node :buffer-id))
                               (%lookup daemon 'side2-buffer (getf node :buffer-id))))
                       (push pane panes)
                    collect pane))
        (push tab tabs)))
    (dolist (item (getf event :spaces))
      (let ((space (%intern daemon 'side2-space (getf item :id))))
        (setf (side2-space-name space) (getf item :name)
              (side2-space-cwd space) (getf item :cwd)
              (side2-space-active-tab-id space) (getf item :active-tab-id)
              (side2-space-labels space) (getf item :labels)
              (side2-space-tabs space)
              (loop for tab-id in (getf item :tab-order)
                    for tab = (%lookup daemon 'side2-tab tab-id)
                    when (and tab (member tab tabs))
                      do (setf (side2-tab-space tab) space) and collect tab))
        (push space spaces)))
    (setf (side2-daemon-spaces daemon) (nreverse spaces)
          (side2-daemon-workspace-rev daemon) (getf event :revision)
          (side2-daemon-active-space-id daemon) (getf event :active-space-id))
    (%retain daemon 'side2-space (side2-daemon-spaces daemon))
    (%retain daemon 'side2-tab tabs)
    (%retain daemon 'side2-pane panes)))

(defun %apply-agents (daemon event)
  (let ((seen nil))
    (dolist (item (getf event :items))
      (multiple-value-bind (agent new) (%intern daemon 'side2-agent (getf item :session-id))
        (let ((previous (side2-agent-state agent)) (state (getf item :state)))
          (setf (side2-agent-state agent) state
                (side2-agent-harness agent) (getf item :harness)
                (side2-agent-detail agent) (getf item :detail)
                (side2-agent-source agent) (getf item :source)
                (side2-agent-external-session-id agent) (getf item :external-session-id)
                (side2-agent-seq agent) (getf item :seq))
          (when new
            (setf (side2-daemon-agents daemon) (append (side2-daemon-agents daemon) (list agent))))
          (push agent seen)
          (when (and (eq state :blocked) (not (eq previous :blocked)))
            (%signal :agent-blocked agent)))))
    (when (getf event :full)
      (setf (side2-daemon-agents daemon)
            (remove-if-not (lambda (agent) (member agent seen)) (side2-daemon-agents daemon)))
      (%retain daemon 'side2-agent seen))))

(defun %apply-prompts (daemon event)
  (let ((seen nil))
    (dolist (item (getf event :items))
      (let* ((id (getf item :prompt-id)) (epoch (getf item :epoch))
             (prompt (%lookup daemon 'side2-prompt id)))
        (unless (and prompt (= (side2-prompt-epoch prompt) epoch))
          (when prompt
            (setf (side2-daemon-prompts daemon) (remove prompt (side2-daemon-prompts daemon)))
            (remhash (cons 'side2-prompt id) (%daemon-tables daemon)))
          (setf prompt (%intern daemon 'side2-prompt id :epoch epoch)
                (side2-prompt-session-id prompt) (getf item :session-id)
                (side2-prompt-question prompt) (getf item :question)
                (side2-prompt-options prompt) (getf item :options)
                (side2-daemon-prompts daemon) (append (side2-daemon-prompts daemon) (list prompt)))
          (%signal :prompt-opened prompt))
        (push prompt seen)))
    (when (getf event :full)
      ;; A prompt missing from a full listing was resolved while we were away.
      (dolist (prompt (side2-daemon-prompts daemon))
        (unless (member prompt seen)
          (when (side2-prompt-open-p prompt) (setf (side2-prompt-status prompt) "resolved"))))
      (setf (side2-daemon-prompts daemon) (reverse seen))
      (%retain daemon 'side2-prompt seen))))

(defun %apply-prompt-result (daemon event)
  (let ((prompt (%lookup daemon 'side2-prompt (getf event :prompt-id))))
    (when (and prompt (= (side2-prompt-epoch prompt) (getf event :epoch))
               (side2-prompt-open-p prompt))
      (setf (side2-prompt-status prompt) (getf event :status)
            (side2-prompt-choice prompt) (getf event :option)
            (side2-daemon-prompts daemon) (remove prompt (side2-daemon-prompts daemon)))
      (remhash (cons 'side2-prompt (side2-object-id prompt)) (%daemon-tables daemon))
      (%signal :prompt-resolved prompt))))

(defun %apply-event (endpoint event)
  (let ((kind (getf event :kind)) (daemon (endpoint-daemon endpoint)))
    (case kind
      (:state (%apply-state endpoint event))
      (:synced (setf (endpoint-synced-p endpoint) t))
      (t
       (when daemon
         (case kind
           (:terminals (%apply-terminals daemon event))
           (:buffers (%apply-buffers daemon event))
           (:workspace (%apply-workspace daemon event))
           (:agents (%apply-agents daemon event))
           (:prompts (%apply-prompts daemon event))
           (:prompt-result (%apply-prompt-result daemon event))
           (:terminal-status
            (let ((terminal (%ensure-terminal daemon (getf event :session-id))))
              (setf (side2-terminal-attention-p terminal) (getf event :attention)
                    (side2-terminal-unread-p terminal) (getf event :unread)
                    (side2-terminal-alive-p terminal) (getf event :alive)
                    (side2-terminal-exit-status terminal) (getf event :exit-status))))
           (:buffer
            (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
              (if buffer
                  (setf (side2-buffer-revision buffer) (getf event :revision)
                        (side2-buffer-dirty-p buffer) (getf event :dirty))
                  ;; A buffer opened after our snapshot: fetch its path.
                  (when (endpoint-handle endpoint) (%refresh (endpoint-handle endpoint))))))
           (:buffer-text (%apply-buffer-text daemon event))
           (:buffer-delta (%apply-buffer-delta endpoint daemon event))
           (:highlights (%apply-highlights daemon event))
           (:proposals (%apply-proposals daemon event))
           (:diagnostics (%apply-diagnostics daemon event))
           (:annotations (%apply-annotations daemon event))))))
    (let* ((request (getf event :request))
           (continuation (and (plusp request) (gethash request (endpoint-continuations endpoint)))))
      (when continuation
        (remhash request (endpoint-continuations endpoint))
        (funcall continuation event)))
    (%touch)))

(defconstant +drain-limit+ 256 "Events applied per endpoint per compositor step.")

(defun %drain-endpoint (endpoint)
  (let ((handle (endpoint-handle endpoint)) (count 0))
    (when handle
      ;; A hook or continuation may disconnect this endpoint mid-drain.
      (loop while (and (< count +drain-limit+) (eq handle (endpoint-handle endpoint))) do
        (multiple-value-bind (more data length) (%next-event handle)
          (when (zerop more) (return))
          (let ((octets (%copy-foreign data length)))
            (%pop-event handle)
            (incf count)
            (handler-case (%apply-event endpoint (decode-event octets))
              (error (c)
                (incf (endpoint-decode-faults endpoint))
                (format *error-output* "~&[generix.side2] dropped event: ~A~%" c)))))))
    count))

(defun side2-poll ()
  "Compositor thread only. Apply pending daemon events and return true when the
model changed. While nothing is pending this is one memory read: no foreign
call and no allocation."
  (let ((sap *pending-sap*))
    (when (and sap (/= 0 (sb-sys:sap-ref-32 sap 0)))
      (let ((count 0))
        (dolist (endpoint *endpoints*) (incf count (%drain-endpoint endpoint)))
        (plusp count)))))

;;; ---------------------------------------------------------------------------
;;; 5. Connections and requests
;;; ---------------------------------------------------------------------------

(defun side2-connect (&key (socket-path (default-socket-path)) (name "local") endpoint
                        (backoff-min-ms 250) (backoff-max-ms 5000) probe)
  "Start (or return) the connection to the side2d at SOCKET-PATH. The shim
connects, validates the protocol revision, snapshots, and reconnects with
bounded backoff on its own thread; watch ENDPOINT-STATE for progress.
PROBE limits hydration to WorkspaceGet + AgentStatusList."
  (let ((endpoint (or endpoint
                      (find socket-path *endpoints* :key #'endpoint-socket-path :test #'string=)
                      (make-instance 'side2-endpoint :name name :socket-path socket-path))))
    (unless (endpoint-handle endpoint)
      (if (load-side2-library)
          (let ((handle (%open (endpoint-socket-path endpoint) (endpoint-client-name endpoint)
                               backoff-min-ms backoff-max-ms (if probe +open-minimal+ 0))))
            (if (zerop (sb-sys:sap-int handle))
                (setf (endpoint-state endpoint) :unavailable
                      (endpoint-message endpoint) "could not start the side2 client thread")
                (setf (endpoint-handle endpoint) handle
                      (endpoint-state endpoint) :connecting
                      (endpoint-message endpoint) "")))
          (setf (endpoint-state endpoint) :unavailable
                (endpoint-message endpoint) *library-problem*))
      (unless (member endpoint *endpoints*)
        (setf *endpoints* (append *endpoints* (list endpoint))))
      (%touch))
    endpoint))

(defun side2-disconnect (endpoint)
  "Close ENDPOINT's connection and forget it. Its objects stay inspectable."
  (let ((handle (shiftf (endpoint-handle endpoint) nil)))
    (when handle (%close handle)))
  ;; The watches and the terminal grids went with the connection.
  (let ((daemon (endpoint-daemon endpoint)))
    (when daemon
      (mapc #'side2-unwatch-buffer (side2-daemon-buffers daemon))
      (dolist (terminal (side2-daemon-terminals daemon))
        (setf (side2-terminal-attached-p terminal) nil))))
  (%fail-continuations endpoint "closed")
  (setf (endpoint-state endpoint) :closed (endpoint-synced-p endpoint) nil
        *endpoints* (remove endpoint *endpoints*))
  (%touch)
  endpoint)

(defun side2-disconnect-all () (mapc #'side2-disconnect (side2-endpoints)) nil)

(defun endpoint-counters (endpoint)
  "Shim counters: events dropped on overflow, frames ignored, unknown opcodes,
and connection attempts."
  (let ((handle (endpoint-handle endpoint)))
    (if handle
        (list :dropped-events (%counter handle 0) :ignored-frames (%counter handle 1)
              :unknown-frames (%counter handle 2) :connect-attempts (%counter handle 3)
              :wakes (%counter handle 4))
        (list :dropped-events 0 :ignored-frames 0 :unknown-frames 0 :connect-attempts 0
              :wakes 0))))

(defvar *idempotency-counter* 0)

(defun %next-request-id (endpoint continuation)
  (let ((id (incf (endpoint-next-request endpoint))))
    (when continuation (setf (gethash id (endpoint-continuations endpoint)) continuation))
    id))

(defun side2-send-prompt-answer (prompt option-index &optional continuation)
  "Answer PROMPT with OPTION-INDEX (-1 cancels it). CONTINUATION, if given,
receives the reply event plist on the compositor thread. Returns true when the
request was queued."
  (let* ((daemon (side2-object-daemon prompt))
         (endpoint (side2-daemon-endpoint daemon))
         (handle (and endpoint (endpoint-handle endpoint))))
    (cond
      ((not (and handle (side2-daemon-live-p daemon))) (values nil "side2d is not connected"))
      ((not (eq (side2-prompt-status prompt) :open)) (values nil "prompt is no longer open"))
      ((not (and (integerp option-index)
                 (< -2 option-index (length (side2-prompt-options prompt)))))
       (values nil "no such option"))
      (t
       (let* ((request
                (%next-request-id
                 endpoint
                 (lambda (event)
                   ;; The daemon's broadcast PromptResult normally lands first.
                   (when (eq (side2-prompt-status prompt) :answering)
                     (if (eq (getf event :kind) :prompt-result)
                         (setf (side2-prompt-status prompt) (getf event :status)
                               (side2-prompt-choice prompt) (getf event :option))
                         (setf (side2-prompt-status prompt) :open)))
                   (when continuation (funcall continuation event)))))
              (key (format nil "generix-~D-~D" (sb-posix:getpid) (incf *idempotency-counter*)))
              (rc (%answer-prompt handle request (side2-object-id prompt)
                                  (side2-prompt-epoch prompt) key option-index)))
         (cond ((zerop rc)
                (setf (side2-prompt-status prompt) :answering)
                (%touch)
                t)
               (t (remhash request (endpoint-continuations endpoint))
                  (values nil "side2d is not connected"))))))))

;;; Requests made for one user action each.

(defun %live-handle (daemon)
  (let ((endpoint (side2-daemon-endpoint daemon)))
    (and endpoint (side2-daemon-live-p daemon) (endpoint-handle endpoint))))

(defun %send (daemon continuation send)
  "Queue one request to DAEMON. SEND receives the shim handle and a fresh
request id and returns the shim's result code. CONTINUATION, if given, later
receives the reply event on the compositor thread. Returns true when queued,
else NIL and the reason."
  (let ((handle (%live-handle daemon)) (endpoint (side2-daemon-endpoint daemon)))
    (cond ((null handle) (values nil "side2d is not connected"))
          ((not (side2-reviewer-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          (t (let* ((request (%next-request-id endpoint continuation))
                    (rc (funcall send handle request)))
               (cond ((zerop rc) (%touch) t)
                     (t (remhash request (endpoint-continuations endpoint))
                        (values nil (case rc
                                      (-2 "side2d is not connected")
                                      (-3 "the text is empty, too long or not valid UTF-8")
                                      (t "the request was refused"))))))))))

(defun side2-watch-buffer (buffer)
  "Keep BUFFER's text, highlights, diagnostics and annotations current until
SIDE2-UNWATCH-BUFFER. Read-only. Watching a watched buffer reads it again.
Returns true when the watch was placed, else NIL and the reason."
  (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon buffer)))
         (handle (and endpoint (endpoint-handle endpoint))))
    (cond ((not (side2-reviewer-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          ((null handle) (values nil "side2d is not connected"))
          (t (setf (side2-buffer-watched-p buffer) t)
             (unless (side2-buffer-octets buffer)
               (setf (side2-buffer-text-state buffer) :loading))
             (%watch-buffer handle (side2-object-id buffer) 1)
             (%bump buffer)
             (%touch)
             t))))

(defun side2-unwatch-buffer (buffer)
  "Stop following BUFFER and drop what was held for it. Its proposals stay."
  (when (side2-buffer-watched-p buffer)
    (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon buffer)))
           (handle (and endpoint (endpoint-handle endpoint))))
      (when (and handle (side2-reviewer-available-p))
        (%watch-buffer handle (side2-object-id buffer) 0)))
    (%set-buffer-text buffer nil)
    (setf (side2-buffer-watched-p buffer) nil
          (side2-buffer-text-state buffer) nil
          (side2-buffer-highlights buffer) nil
          (side2-buffer-diagnostics buffer) nil
          (side2-buffer-annotations buffer) nil)
    (%bump buffer)
    (%touch))
  buffer)

(defun side2-resolve-hunk (hunk accept &optional continuation)
  "Accept (apply) or reject (discard) HUNK in side2d. Accepting edits the
daemon's buffer and leaves it modified; it does not save the file.
CONTINUATION, if given, receives the reply event. Returns true when the request
was queued, else NIL and the reason."
  (let ((buffer (side2-hunk-buffer hunk)))
    (if (not (side2-hunk-open-p hunk))
        (values nil "that hunk is no longer pending")
        (multiple-value-bind (sent problem)
            (%send (side2-object-daemon hunk)
                   (lambda (event)
                     (when (member (side2-hunk-status hunk) '(:accepting :rejecting))
                       (if (eq (getf event :kind) :ack)
                           (setf (side2-hunk-status hunk) (if accept :accepted :rejected))
                           (setf (side2-hunk-status hunk) :open
                                 (side2-hunk-note hunk)
                                 (or (getf event :message) "side2d did not answer"))))
                     (%bump buffer)
                     (when continuation (funcall continuation event)))
                   (lambda (handle request)
                     (%resolve-hunk handle request (side2-object-id buffer)
                                    (side2-object-id (side2-hunk-proposal hunk))
                                    (side2-hunk-index hunk) (if accept 1 0))))
          (when sent
            (setf (side2-hunk-status hunk) (if accept :accepting :rejecting)
                  (side2-hunk-note hunk) "")
            (%bump buffer))
          (values sent problem)))))

(defun side2-send-to-agent (agent text &optional continuation)
  "Paste TEXT into the input of AGENT's terminal, the way a paste in the side2
window would. It does not press Enter: the agent's user submits it. Returns
true when the request was queued, else NIL and the reason."
  (let* ((text (remove (code-char 0) (if (stringp text) text (princ-to-string text))))
         (terminal (side2-agent-terminal agent)))
    (cond ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
           (values nil "there is nothing to send"))
          ((> (length text) 65536) (values nil "the message is too long"))
          ((or (eq (side2-agent-state agent) :exited)
               (and terminal (not (side2-terminal-alive-p terminal))))
           (values nil "that terminal has exited"))
          (t (%send (side2-object-daemon agent) continuation
                    (lambda (handle request)
                      (%terminal-paste handle request (side2-object-id agent) text)))))))

(defun side2-open-buffer (endpoint path &optional continuation)
  "Ask side2d to open the file at PATH as a buffer, or find the buffer it
already has for it. This can add a buffer to the daemon, so it is for a user
action only; a review of an existing buffer never needs it. CONTINUATION, if
given, receives the SIDE2-BUFFER, or NIL and the reason."
  (let ((daemon (endpoint-daemon endpoint)))
    (cond ((null daemon) (values nil "side2d is not connected"))
          ((not (and (stringp path) (plusp (length path)) (char= #\/ (char path 0))))
           (values nil "an absolute path is required"))
          (t (%send daemon
                    (lambda (event)
                      (when continuation
                        (if (eq (getf event :kind) :buffer-text)
                            (funcall continuation (side2-find-buffer daemon (getf event :id)) nil)
                            (funcall continuation nil
                                     (or (getf event :message) "side2d did not answer")))))
                    (lambda (handle request) (%open-buffer handle request path)))))))

;;; ---------------------------------------------------------------------------
;;; 5b. Terminals
;;; ---------------------------------------------------------------------------
;;;
;;; An attached terminal's cells stay in the shim. Lisp holds the SIDE2-TERMINAL
;;; object, asks the shim to paint, and sends the user's keys. Attaching is
;;; read-only and never resizes: side2's own windows decide a terminal's size
;;; unless the user claims it with SIDE2-CLAIM-TERMINAL-SIZE.

(defun side2-terminals-available-p ()
  "True when the loaded shim has the terminal grid. An image that loaded an
older shim keeps it until Generix restarts."
  (and *library-loaded*
       (or *term-serial-sap*
           (and (sb-sys:find-foreign-symbol-address "generix_side2_paint_terminal")
                (setf *term-serial-sap* (%term-serial-ptr))))
       t))

(declaim (inline side2-terminal-serial))
(defun side2-terminal-serial ()
  "A counter that moves whenever any attached terminal has something new to
paint or report. One memory read: no foreign call and no allocation."
  (let ((sap *term-serial-sap*))
    (if sap (sb-sys:sap-ref-32 sap 0) 0)))

(defun side2-set-wake-callback (function-address user-address &optional endpoint)
  "Have the shim call the C function at FUNCTION-ADDRESS with USER-ADDRESS
each time an I/O thread has queued events or terminal frames, for ENDPOINT or
by default for every endpoint. It runs on that thread, so it must be
async-safe C such as the HAL's wake function, never a Lisp callback. A zero
FUNCTION-ADDRESS clears it. Returns true when the shim took it."
  (when (side2-terminals-available-p)
    (let ((handle (and endpoint (endpoint-handle endpoint))))
      (unless (and endpoint (null handle))
        (%set-wake-callback (or handle (sb-sys:int-sap 0)) (sb-sys:int-sap function-address)
                            (sb-sys:int-sap user-address))
        t))))

(defun %terminal-handle (terminal)
  "The shim handle for an attached TERMINAL, connected or not."
  (and (side2-terminal-attached-p terminal)
       (let ((endpoint (side2-daemon-endpoint (side2-object-daemon terminal))))
         (and endpoint (endpoint-handle endpoint)))))

(defun side2-attach-terminal (terminal)
  "Start receiving TERMINAL's screen as an observer. Read-only: the terminal
keeps its size and nothing is typed. The shim attaches again after every
reconnect. Returns true when attached, else NIL and the reason."
  (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon terminal)))
         (handle (and endpoint (endpoint-handle endpoint))))
    (cond ((not (side2-terminals-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          ((null handle) (values nil "side2d is not connected"))
          ((side2-terminal-attached-p terminal) t)
          ((zerop (%terminal-attach handle (side2-object-id terminal) 1))
           (setf (side2-terminal-attached-p terminal) t)
           (%touch)
           t)
          (t (values nil "the terminal could not be attached")))))

(defun side2-detach-terminal (terminal)
  "Stop receiving TERMINAL's screen and free its grid."
  (let ((handle (%terminal-handle terminal)))
    (when (side2-terminal-attached-p terminal)
      (setf (side2-terminal-attached-p terminal) nil)
      (when handle (%terminal-attach handle (side2-object-id terminal) 0))
      (%touch)
      t)))

(defun %terminal-result (rc)
  (case rc
    (0 t)
    (-2 (values nil "side2d is not connected"))
    (-3 (values nil "side2d would refuse that input"))
    (t (values nil "the terminal is not attached"))))

;;; Keys go to side2d as key events, not bytes: its encoder knows whether the
;;; program in the terminal asked for application cursor keys or the kitty
;;; keyboard protocol. The codes are Ghostty's, pinned by the side2 tree.
(defun ghostty-key (keysym)
  "The Ghostty key code for an XKB KEYSYM, or 0 when it has none."
  (cond ((<= #x61 keysym #x7a) (+ 20 (- keysym #x61)))
        ((<= #x41 keysym #x5a) (+ 20 (- keysym #x41)))
        ((<= #x30 keysym #x39) (+ 6 (- keysym #x30)))
        ((<= #xffbe keysym #xffc9) (+ 121 (- keysym #xffbe)))  ; F1 .. F12
        ((<= #xffb0 keysym #xffb9) (+ 80 (- keysym #xffb0)))   ; keypad digits
        (t (case keysym
             (#x20 63) (#xff0d 58) (#xff8d 97) (#xff08 53) ((#xff09 #xfe20) 64) (#xff1b 120)
             (#xffff 68) (#xff63 72) (#xff50 71) (#xff57 69) (#xff55 74) (#xff56 73)
             (#xff51 76) (#xff52 78) (#xff53 77) (#xff54 75)
             (#x60 1) (#x5c 2) (#x5b 3) (#x5d 4) (#x2c 5) (#x3d 16)
             (#x2d 46) (#x2e 47) (#x27 48) (#x3b 49) (#x2f 50)
             (t 0)))))

(defun keysym-text (keysym)
  "The character KEYSYM types, as a string; empty for a key that types none."
  (cond ((or (<= #x20 keysym #x7e) (<= #xa0 keysym #xff)) (string (code-char keysym)))
        ((and (<= #x01000100 keysym #x0110ffff)
              (not (<= #xd800 (- keysym #x01000000) #xdfff)))
         (string (code-char (- keysym #x01000000))))
        (t "")))

(defun ghostty-mods (mods)
  "Generix modifier bits (1 shift, 4 ctrl, 8 alt, #x40 super) as Ghostty's."
  (logior (if (logbitp 0 mods) 1 0) (if (logbitp 2 mods) 2 0)
          (if (logbitp 3 mods) 4 0) (if (logbitp 6 mods) 8 0)))

(defun side2-send-terminal-key (terminal keysym mods &key repeat)
  "Type one key into TERMINAL: printable text, Enter, Backspace, Tab, Escape,
the arrow and paging keys, function keys, and any of them with Ctrl, Alt or
Shift. KEYSYM and MODS are what a key event carries. A key held down sends
REPEAT. Returns true when the key was queued; NIL for a key that sends
nothing (a bare modifier, say) or with the reason it could not be sent."
  (let* ((handle (%terminal-handle terminal))
         (key (ghostty-key keysym))
         (text (keysym-text keysym)))
    (cond ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((and (zerop key) (zerop (length text))) nil)
          (t (%terminal-result
              (%terminal-key handle (side2-object-id terminal) key (if repeat 2 1)
                             (ghostty-mods mods) text))))))

(defun side2-send-terminal-text (terminal text)
  "Send TEXT to TERMINAL's input as raw bytes, exactly as given: nothing is
added and no key encoding applies. Returns true when it was queued."
  (let ((handle (%terminal-handle terminal))
        (octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (cond ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((zerop (length octets)) (values nil "there is nothing to send"))
          (t (sb-sys:with-pinned-objects (octets)
               (%terminal-result
                (%terminal-input handle (side2-object-id terminal) (sb-sys:vector-sap octets)
                                 (length octets))))))))

(defun side2-paste-to-terminal (terminal text &optional continuation)
  "Paste TEXT into TERMINAL the way the side2 window pastes: bracketed when the
program asked for it, and without pressing Enter."
  (let ((text (remove (code-char 0) text)))
    (cond ((zerop (length text)) (values nil "there is nothing to paste"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          (t (%send (side2-object-daemon terminal) continuation
                    (lambda (handle request)
                      (%terminal-paste handle request (side2-object-id terminal) text)))))))

(defun side2-claim-terminal-size (terminal columns rows &key (cell-width 0) (cell-height 0))
  "Resize TERMINAL to COLUMNS by ROWS. Every side2 window showing it follows,
so this is only for the user's explicit request; attaching never does it.
Returns true when the request was queued, else NIL and the reason."
  (let ((handle (%terminal-handle terminal)))
    (cond ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((not (eq (endpoint-resize-policy (side2-daemon-endpoint (side2-object-daemon terminal)))
                    :observer))
           (values nil "this endpoint does not allow resizing"))
          (t (%terminal-result
              (%terminal-resize handle (side2-object-id terminal) columns rows
                                (min 255 cell-width) (min 255 cell-height)))))))

(defun side2-scroll-terminal (terminal how &optional (amount 1))
  "Move TERMINAL's view through its scrollback. HOW is :LINES or :PAGES
(positive AMOUNT goes back in time), :TAIL to follow live output again, or
:TOP for the oldest line. Returns the view's distance from the tail in lines
as far as the history known so far allows; history the view needs, and a newer
line count, are read from side2d in the background and the view follows."
  (let ((handle (%terminal-handle terminal)))
    (when handle
      (let ((offset (%term-scroll handle (side2-object-id terminal)
                                  (ecase how (:lines 0) (:tail 1) (:pages 2) (:top 3))
                                  amount)))
        (and (>= offset 0) offset)))))

(defvar *terminal-scratch* nil "Foreign scratch for terminal queries. Compositor thread only.")
(defconstant +terminal-scratch-size+ 4096)
(defun %terminal-scratch ()
  (or *terminal-scratch*
      (setf *terminal-scratch*
            (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8)
                                                     +terminal-scratch-size+)))))

(defparameter *terminal-states* #(nil :attaching :live :missing :stale))

(defun side2-terminal-info (terminal)
  "The attached TERMINAL's grid as a plist: :STATE (:ATTACHING, :LIVE, :MISSING
or :STALE after the link dropped), :COLUMNS, :ROWS, the :CURSOR as (column row
visible style), :GENERATION, :HISTORY lines side2d reported, :OFFSET of the
view above the tail, whether the history count is :HISTORY-KNOWN and a read
is :HISTORY-WAITING, and the shim's :FRAMES, :FULL-FRAMES, :ROWS-UPDATED,
:DIRTY-ROWS, :HISTORY-READS and :INPUT-ERRORS counters. NIL when not attached."
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (when (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
      (flet ((u32 (offset) (sb-sys:sap-ref-32 sap offset))
             (u64 (offset) (sb-sys:sap-ref-64 sap offset)))
        (list :state (svref *terminal-states* (min 4 (u32 0)))
              :columns (u32 4) :rows (u32 8)
              :cursor (list (u32 12) (u32 16) (plusp (u32 20)) (u32 24))
              :dirty-rows (u32 32) :history-known (plusp (u32 36))
              :history-waiting (plusp (u32 40))
              :generation (u64 48) :history (u64 56) :offset (u64 64)
              :frames (u64 72) :full-frames (u64 80) :rows-updated (u64 88)
              :input-errors (u64 96) :history-reads (u64 104))))))

(defun side2-terminal-geometry (terminal)
  "The attached TERMINAL's grid as five fixnums: columns, rows, a state code
(0 not attached, 1 attaching, 2 live, 3 missing, 4 stale), the view's offset
above the tail and the history total. Allocates nothing, so a view may call
it for every frame."
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (if (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
        (values (sb-sys:sap-ref-32 sap 4) (sb-sys:sap-ref-32 sap 8) (sb-sys:sap-ref-32 sap 0)
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 64))
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 56)))
        (values 0 0 0 0 0))))

(defun side2-terminal-frames (terminal)
  "How many frames the shim has applied to the attached TERMINAL's grid, as a
fixnum and without allocating."
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (if (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
        (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 72))
        0)))

(defun side2-paint-terminal (terminal pixels width height view full rectangle)
  "Have the shim paint the attached TERMINAL into a premultiplied BGRA canvas.
PIXELS, VIEW and RECTANGLE are addresses as integers: the canvas of WIDTH by
HEIGHT pixels, a filled gx_term_view (see c/side2_shim.cpp) and four int32 that
receive the painted x, y, width and height. With FULL every row is painted,
otherwise only the rows that changed since they were last painted. Returns the
number of rows painted, or -1. Allocates nothing."
  (let ((handle (%terminal-handle terminal)))
    (if handle
        (%paint-terminal handle (side2-object-id terminal) pixels width height view
                         (if full 1 0) rectangle)
        -1)))

(defun %scratch-string (length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))) (sap (%terminal-scratch)))
    (dotimes (i length) (setf (aref octets i) (sb-sys:sap-ref-8 sap i)))
    (utf8-string octets)))

(defun side2-terminal-row-text (terminal row)
  "The text of view row ROW of the attached TERMINAL, without trailing blanks,
or NIL when there is no such row."
  (let ((handle (%terminal-handle terminal)))
    (when handle
      (let ((length (%term-row-text handle (side2-object-id terminal) row (%terminal-scratch)
                                    +terminal-scratch-size+)))
        (and (>= length 0) (%scratch-string length))))))

(defun side2-terminal-cell (terminal row column)
  "One view cell of the attached TERMINAL: its code point, foreground and
background (each (tag . value): :DEFAULT, :PALETTE with an index or :RGB with
#xRRGGBB) and a list of attributes. NIL when there is no such cell."
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (when (and handle (zerop (%term-cell handle (side2-object-id terminal) row column sap)))
      (flet ((color (word)
               (cons (svref #(:default :palette :rgb) (min 2 (ash word -24)))
                     (logand word #xffffff))))
        (let ((flags (sb-sys:sap-ref-32 sap 12)))
          (values (sb-sys:sap-ref-32 sap 0)
                  (color (sb-sys:sap-ref-32 sap 4))
                  (color (sb-sys:sap-ref-32 sap 8))
                  (append (loop for (bit name) in '((0 :bold) (1 :italic) (2 :inverse)
                                                    (3 :strike) (4 :faint))
                                when (logbitp bit flags) collect name)
                          (let ((underline (ldb (byte 3 5) flags)))
                            (and (plusp underline)
                                 (list (svref #(:underline :underline :double-underline
                                                :curly-underline :dotted-underline
                                                :dashed-underline :underline :underline)
                                              underline))))
                          (and (= 1 (ldb (byte 2 8) flags)) '(:wide)))))))))

(defun side2-terminal-error (terminal)
  "Why side2d last refused TERMINAL's attach or input; empty when it has not."
  (let ((handle (%terminal-handle terminal)))
    (if handle
        (let ((length (%term-error handle (side2-object-id terminal) (%terminal-scratch)
                                   +terminal-scratch-size+)))
          (if (plusp length) (%scratch-string length) ""))
        "")))

;;; ---------------------------------------------------------------------------
;;; 6. Presentations, inspection and commands
;;; ---------------------------------------------------------------------------

(define-presentation-type side2-object (presentation-object)
  "Anything owned by a side2d daemon.")
(define-presentation-type side2-endpoint (presentation-object)
  "A configured route to a side2d daemon.")
(define-presentation-type side2-daemon (presentation-object)
  "A running side2d and its workspace.")
(define-presentation-type side2-space (side2-object) "A side2 Space: a named project workspace.")
(define-presentation-type side2-tab (side2-object) "A side2 Tab: one pane layout in a Space.")
(define-presentation-type side2-pane (side2-object) "A terminal or editor pane in a side2 Tab.")
(define-presentation-type side2-terminal (side2-object) "A side2d terminal session.")
(define-presentation-type side2-buffer (side2-object) "A side2d editor buffer.")
(define-presentation-type side2-agent (side2-object) "The agent status of a side2 terminal session.")
(define-presentation-type side2-prompt (side2-object) "A question an agent is asking the user.")
(define-presentation-type side2-proposal (side2-object) "Edits an agent proposes for a side2d buffer.")
(define-presentation-type side2-hunk (side2-object) "One proposed edit, waiting to be accepted or rejected.")
(define-presentation-type side2-diagnostic (side2-object) "A language-server finding in a side2d buffer.")
(define-presentation-type side2-annotation (side2-object) "A note an agent left on a line of a side2d buffer.")

(defun display-text (text &optional (limit 96))
  "TEXT as one printable line. Line breaks and tabs become spaces and control
characters become ?; the canvas fonts draw the rest of Unicode."
  (let* ((string (if (stringp text) text (princ-to-string text)))
         (clean (map 'string (lambda (ch)
                               (cond ((member ch '(#\Newline #\Return #\Tab)) #\Space)
                                     ((or (<= 32 (char-code ch) 126) (>= (char-code ch) 160)) ch)
                                     (t #\?)))
                     string)))
    (if (> (length clean) limit)
        (concatenate 'string (subseq clean 0 (max 0 (- limit 2))) "..")
        clean)))

(defun agent-state-label (state)
  (ecase state
    (:unknown "--") (:idle "IDLE") (:working "WORKING") (:blocked "BLOCKED") (:exited "EXITED")))

(defun side2-agent-name (agent)
  "Short display name: the harness, or shell for a plain terminal."
  (let ((harness (side2-agent-harness agent)))
    (format nil "~A #~D" (if (plusp (length harness)) (display-text harness 16) "shell")
            (side2-object-id agent))))

(defun side2-pane-label (pane)
  (let ((terminal (side2-pane-terminal pane)) (buffer (side2-pane-buffer pane))
        (name (side2-pane-name pane)))
    (display-text
     (cond ((plusp (length name)) name)
           (terminal
            (let ((agent (side2-terminal-agent terminal)))
              (if agent
                  (format nil "~A  ~A" (side2-agent-name agent)
                          (agent-state-label (side2-agent-state agent)))
                  (format nil "terminal #~D" (side2-object-id terminal)))))
           (buffer (format nil "edit ~A" (file-namestring (side2-buffer-path buffer))))
           (t (format nil "~(~A~) pane" (side2-pane-kind pane))))
     48)))

(defun side2-buffer-label (buffer)
  (let ((name (file-namestring (side2-buffer-path buffer))))
    (display-text (if (plusp (length name)) name (format nil "buffer #~D" (side2-object-id buffer)))
                  40)))

(defun side2-hunk-name (hunk)
  "Short display name: the proposal's label and the hunk's number in it."
  (let ((label (side2-proposal-label (side2-hunk-proposal hunk))))
    (format nil "~A #~D" (if (plusp (length label)) (display-text label 20) "proposal")
            (1+ (side2-hunk-index hunk)))))

(defun side2-diagnostic-severity-label (diagnostic)
  (case (side2-diagnostic-severity diagnostic)
    (1 "error") (2 "warning") (3 "info") (4 "hint") (t "note")))

(defmethod print-object ((object side2-object) stream)
  (print-unreadable-object (object stream :type t) (format stream "~A" (side2-object-id object))))
(defmethod print-object ((object side2-daemon) stream)
  (print-unreadable-object (object stream :type t) (format stream "~D" (side2-daemon-id object))))
(defmethod print-object ((object side2-endpoint) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~A ~S" (endpoint-name object) (endpoint-state object))))

(defmethod present-object ((object side2-endpoint))
  (values 'side2-endpoint
          (format nil "#<SIDE2-ENDPOINT ~A ~A>" (display-text (endpoint-label object) 24)
                  (endpoint-state object))))
(defmethod present-object ((object side2-daemon))
  (values 'side2-daemon (format nil "#<SIDE2-DAEMON ~D rev ~D>" (side2-daemon-id object)
                                (side2-daemon-version object))))
(defmethod present-object ((object side2-space))
  (values 'side2-space (format nil "#<SIDE2-SPACE ~A>" (display-text (side2-space-name object) 32))))
(defmethod present-object ((object side2-tab))
  (values 'side2-tab (format nil "#<SIDE2-TAB ~A>" (display-text (side2-tab-title object) 32))))
(defmethod present-object ((object side2-pane))
  (values 'side2-pane (format nil "#<SIDE2-PANE ~A>" (side2-pane-label object))))
(defmethod present-object ((object side2-terminal))
  (values 'side2-terminal
          (format nil "#<SIDE2-TERMINAL ~D ~Dx~D~:[ exited~;~]>" (side2-object-id object)
                  (side2-terminal-cols object) (side2-terminal-rows object)
                  (side2-terminal-alive-p object))))
(defmethod present-object ((object side2-buffer))
  (values 'side2-buffer
          (format nil "#<SIDE2-BUFFER ~A~:[~; *~]>"
                  (display-text (file-namestring (side2-buffer-path object)) 32)
                  (side2-buffer-dirty-p object))))
(defmethod present-object ((object side2-proposal))
  (values 'side2-proposal
          (format nil "#<SIDE2-PROPOSAL ~A, ~D hunk~:P>"
                  (display-text (side2-proposal-label object) 24)
                  (length (side2-proposal-hunks object)))))
(defmethod present-object ((object side2-hunk))
  (values 'side2-hunk
          (format nil "#<SIDE2-HUNK ~A~:[ ~(~A~)~;~*~]>" (side2-hunk-name object)
                  (side2-hunk-open-p object) (side2-hunk-status object))))
(defmethod present-object ((object side2-diagnostic))
  (values 'side2-diagnostic
          (format nil "#<SIDE2-DIAGNOSTIC ~A ~D:~D ~A>" (side2-diagnostic-severity-label object)
                  (side2-diagnostic-line object) (side2-diagnostic-column object)
                  (display-text (side2-diagnostic-message object) 28))))
(defmethod present-object ((object side2-annotation))
  (values 'side2-annotation
          (format nil "#<SIDE2-ANNOTATION line ~D ~A>" (side2-annotation-line object)
                  (display-text (side2-annotation-text object) 28))))
(defmethod present-object ((object side2-agent))
  (values 'side2-agent
          (format nil "#<SIDE2-AGENT ~A ~A>" (side2-agent-name object)
                  (agent-state-label (side2-agent-state object)))))
(defmethod present-object ((object side2-prompt))
  (values 'side2-prompt
          (format nil "#<SIDE2-PROMPT ~D ~A>" (side2-object-id object)
                  (display-text (side2-prompt-question object) 32))))

(defun %line (pane control &rest args)
  (pane-text-line pane (display-text (apply #'format nil control args) 120) :font :mono-small))
(defun %link (pane object)
  (when object
    (multiple-value-bind (ptype label) (present-object object)
      (pane-pill pane label object ptype))))

(defmethod inspect-object ((object side2-endpoint) pane)
  (pane-text-line pane (format nil "SIDE2 ENDPOINT  ~A" (display-text (endpoint-label object) 40))
                  :font :ui-bold)
  (%line pane "SOCKET:  ~A" (endpoint-socket-path object))
  (%line pane "STATE:   ~A~@[  (attempt ~D)~]" (endpoint-state object)
         (and (plusp (endpoint-attempt object)) (endpoint-attempt object)))
  (when (plusp (length (endpoint-message object)))
    (%line pane "DETAIL:  ~A" (endpoint-message object)))
  (%line pane "MODE:    ~A, resize ~A" (endpoint-mode object) (endpoint-resize-policy object))
  (%line pane "SHIM:    ~{~A ~A~^, ~}" (endpoint-counters object))
  (pane-divider pane)
  (%link pane (endpoint-daemon object))
  (pane-pill-row
   pane
   (list (list "[RECONNECT NOW]" object 'presentation-object #x7DCFFFFF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'side2-reconnect object)))
         (list "[RESNAPSHOT]" object 'presentation-object #xBB9AF7FF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'side2-refresh object))))))

(defmethod inspect-object ((object side2-daemon) pane)
  (pane-text-line pane (format nil "SIDE2 DAEMON  ~D" (side2-daemon-id object)) :font :ui-bold)
  (%line pane "PROTOCOL: revision ~D   WORKSPACE: revision ~D" (side2-daemon-version object)
         (side2-daemon-workspace-rev object))
  (%line pane "LIVE:     ~:[no~;yes~]   ~D terminals, ~D buffers, ~D open prompts"
         (side2-daemon-live-p object) (length (side2-daemon-terminals object))
         (length (side2-daemon-buffers object))
         (count-if #'side2-prompt-open-p (side2-daemon-prompts object)))
  (pane-divider pane)
  (%link pane (side2-daemon-endpoint object))
  (dolist (space (side2-daemon-spaces object)) (%link pane space)))

(defmethod inspect-object ((object side2-space) pane)
  (pane-text-line pane (format nil "SIDE2 SPACE  ~A" (display-text (side2-space-name object) 48))
                  :font :ui-bold)
  (%line pane "ID:   ~D~:[~;   (active)~]" (side2-object-id object)
         (= (side2-object-id object)
            (side2-daemon-active-space-id (side2-object-daemon object))))
  (%line pane "CWD:  ~A" (side2-space-cwd object))
  (loop for (key . value) in (side2-space-labels object) do (%line pane "LABEL ~A = ~A" key value))
  (pane-divider pane)
  (dolist (tab (side2-space-tabs object)) (%link pane tab)))

(defmethod inspect-object ((object side2-tab) pane)
  (pane-text-line pane (format nil "SIDE2 TAB  ~A" (display-text (side2-tab-title object) 48))
                  :font :ui-bold)
  (%line pane "ID:   ~D~:[~;   pinned~]" (side2-object-id object) (side2-tab-pinned-p object))
  (pane-divider pane)
  (%link pane (side2-tab-space object))
  (dolist (child (side2-tab-panes object)) (%link pane child)))

(defmethod inspect-object ((object side2-pane) pane)
  (pane-text-line pane (format nil "SIDE2 PANE  ~A" (side2-pane-label object)) :font :ui-bold)
  (%line pane "KIND: ~A~:[~;   (active)~]" (side2-pane-kind object) (side2-pane-active-p object))
  (when (plusp (length (side2-pane-cwd object))) (%line pane "CWD:  ~A" (side2-pane-cwd object)))
  (pane-divider pane)
  (%link pane (side2-pane-tab object))
  (%link pane (side2-pane-terminal object))
  (%link pane (side2-pane-buffer object)))

(defmethod inspect-object ((object side2-terminal) pane)
  (pane-text-line pane (format nil "SIDE2 TERMINAL  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "SIZE:   ~Dx~D   ~:[exited (~D)~;alive~*~]" (side2-terminal-cols object)
         (side2-terminal-rows object) (side2-terminal-alive-p object)
         (side2-terminal-exit-status object))
  (%line pane "FLAGS:  ~:[~;attention ~]~:[~;unread~]" (side2-terminal-attention-p object)
         (side2-terminal-unread-p object))
  (let ((info (side2-terminal-info object)))
    (if info
        (%line pane "ATTACH: observing, ~(~A~)   view ~D line~:P above the tail of ~D"
               (getf info :state) (getf info :offset) (getf info :history))
        (%line pane "ATTACH: not attached (attaching observes; it never resizes the terminal)")))
  (pane-divider pane)
  (%link pane (side2-terminal-agent object))
  (%link pane (side2-terminal-pane object)))

(defmethod inspect-object ((object side2-buffer) pane)
  (pane-text-line pane (format nil "SIDE2 BUFFER  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "PATH:     ~A" (side2-buffer-path object))
  (%line pane "REVISION: ~D   ~:[clean~;modified~]" (side2-buffer-revision object)
         (side2-buffer-dirty-p object))
  (%line pane "TEXT:     ~A"
         (case (side2-buffer-text-state object)
           (:ready (format nil "~D lines, ~D bytes" (side2-buffer-line-count object)
                           (length (side2-buffer-octets object))))
           (:loading "loading")
           (:too-large "too large to review")
           (:missing "side2d has closed this buffer")
           (t "not loaded (open it in the Reviewer)")))
  (%line pane "REVIEW:   ~D pending hunk~:P, ~D diagnostic~:P, ~D annotation~:P"
         (length (side2-buffer-hunks object)) (length (side2-buffer-diagnostics object))
         (length (side2-buffer-annotations object)))
  (pane-divider pane)
  (dolist (proposal (side2-buffer-proposals object)) (%link pane proposal))
  (dolist (diagnostic (side2-buffer-diagnostics object)) (%link pane diagnostic))
  (dolist (annotation (side2-buffer-annotations object)) (%link pane annotation)))

(defmethod inspect-object ((object side2-proposal) pane)
  (pane-text-line pane (format nil "SIDE2 PROPOSAL  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "LABEL:  ~A" (side2-proposal-label object))
  (%line pane "HUNKS:  ~D pending" (length (side2-proposal-hunks object)))
  (pane-divider pane)
  (%link pane (side2-proposal-buffer object))
  (dolist (hunk (side2-proposal-hunks object)) (%link pane hunk)))

(defmethod inspect-object ((object side2-hunk) pane)
  (pane-text-line pane (format nil "SIDE2 HUNK  ~A" (side2-hunk-name object)) :font :ui-bold)
  (%line pane "BYTES:   ~D to ~D, replaced by ~D" (side2-hunk-start object)
         (side2-hunk-end object) (length (side2-hunk-replacement object)))
  (%line pane "STATUS:  ~(~A~)~@[   ~A~]" (side2-hunk-status object)
         (and (plusp (length (side2-hunk-note object))) (side2-hunk-note object)))
  (let ((preview (side2-hunk-preview object)))
    (cond (preview
           (%line pane "LINES:   from ~D" (1+ (getf preview :first-line)))
           (pane-divider pane)
           (loop for (text) in (getf preview :old) repeat 12 do (%line pane "- ~A" text))
           (loop for (text) in (getf preview :new) repeat 12 do (%line pane "+ ~A" text)))
          (t (%line pane "LINES:   open the buffer in the Reviewer to see the change"))))
  (pane-divider pane)
  (%link pane (side2-hunk-proposal object))
  (%link pane (side2-hunk-buffer object))
  (when (side2-hunk-open-p object)
    (pane-pill-row
     pane
     (list (list "[ACCEPT HUNK]" object 'presentation-object #x7EE29FFF
                 (lambda (h e) (declare (ignore h e)) (invoke-command 'accept-hunk object)))
           (list "[REJECT HUNK]" object 'presentation-object #xF7768EFF
                 (lambda (h e) (declare (ignore h e)) (invoke-command 'reject-hunk object)))))))

(defmethod inspect-object ((object side2-diagnostic) pane)
  (pane-text-line pane (format nil "SIDE2 DIAGNOSTIC  ~A"
                               (side2-diagnostic-severity-label object))
                  :font :ui-bold)
  (%line pane "AT:  line ~D column ~D to line ~D column ~D" (side2-diagnostic-line object)
         (side2-diagnostic-column object) (side2-diagnostic-end-line object)
         (side2-diagnostic-end-column object))
  (pane-text-line pane (display-text (side2-diagnostic-message object) 200))
  (pane-divider pane)
  (%link pane (side2-diagnostic-buffer object)))

(defmethod inspect-object ((object side2-annotation) pane)
  (pane-text-line pane (format nil "SIDE2 ANNOTATION  line ~D" (side2-annotation-line object))
                  :font :ui-bold)
  (pane-text-line pane (display-text (side2-annotation-text object) 200))
  (pane-divider pane)
  (%link pane (side2-annotation-buffer object)))

(defmethod inspect-object ((object side2-agent) pane)
  (pane-text-line pane (format nil "SIDE2 AGENT  ~A" (side2-agent-name object)) :font :ui-bold)
  (%line pane "STATE:   ~A" (agent-state-label (side2-agent-state object)))
  (%line pane "DETAIL:  ~A" (side2-agent-detail object))
  (%line pane "SOURCE:  ~A   SEQ: ~D" (side2-agent-source object) (side2-agent-seq object))
  (when (plusp (length (side2-agent-external-session-id object)))
    (%line pane "SESSION: ~A" (side2-agent-external-session-id object)))
  (pane-divider pane)
  (%link pane (side2-agent-terminal object))
  (dolist (prompt (side2-daemon-prompts (side2-object-daemon object)))
    (when (and (side2-prompt-open-p prompt)
               (= (side2-prompt-session-id prompt) (side2-object-id object)))
      (%link pane prompt))))

(defmethod inspect-object ((object side2-prompt) pane)
  (pane-text-line pane (format nil "SIDE2 PROMPT  #~D" (side2-object-id object)) :font :ui-bold)
  (pane-text-line pane (display-text (side2-prompt-question object) 160))
  (%line pane "STATUS: ~A~@[   chose ~A~]" (side2-prompt-status object)
         (let ((choice (side2-prompt-choice object)))
           (and choice (<= 0 choice) (nth choice (side2-prompt-options object)))))
  (pane-divider pane)
  (when (eq (side2-prompt-status object) :open)
    (loop for option in (side2-prompt-options object) for index from 0 do
      (let ((choice index))
        (pane-pill pane (format nil "[~D] ~A" (1+ index) (display-text option 60))
                   object 'presentation-object
                   :action-fn (lambda (h e) (declare (ignore h e))
                                (invoke-command 'side2-answer-prompt object choice))))))
  (%link pane (side2-prompt-agent object)))

(define-command side2-answer-prompt ((prompt side2-prompt) (option presentation-object)) ()
  "Answer an agent's question with the option at index OPTION."
  (side2-send-prompt-answer prompt option))

(define-command side2-cancel-prompt ((prompt side2-prompt)) ()
  "Dismiss an agent's question without choosing an option."
  (side2-send-prompt-answer prompt -1))

(define-command side2-reconnect ((endpoint side2-endpoint)) ()
  "Skip the reconnect backoff and try the side2d socket again now."
  (let ((handle (endpoint-handle endpoint)))
    (if handle
        (zerop (%reconnect-now handle))
        (and (side2-connect :endpoint endpoint) t))))

(define-command side2-refresh ((endpoint side2-endpoint)) ()
  "Ask side2d for a fresh read-only snapshot of its workspace and agents."
  (let ((handle (endpoint-handle endpoint)))
    (and handle (zerop (%refresh handle)))))

(define-command accept-hunk ((hunk side2-hunk)) ()
  "Apply a proposed hunk to its side2d buffer. The buffer is left modified, not saved."
  (side2-resolve-hunk hunk t))

(define-command reject-hunk ((hunk side2-hunk)) ()
  "Discard a proposed hunk without changing the buffer."
  (side2-resolve-hunk hunk nil))

(define-command send-to-side2-agent ((agent side2-agent) (text presentation-object)) ()
  "Paste TEXT into the agent's terminal input. The agent's user presses Enter."
  (side2-send-to-agent agent text))

(define-command open-side2-buffer ((endpoint side2-endpoint) (path presentation-object)) ()
  "Ask side2d to open the file at PATH as a buffer."
  (side2-open-buffer endpoint path))

(define-command attach-side2-terminal ((terminal side2-terminal)) ()
  "Watch a side2d terminal's screen as an observer. It keeps its size."
  (side2-attach-terminal terminal))

(define-command detach-side2-terminal ((terminal side2-terminal)) ()
  "Stop watching a side2d terminal's screen."
  (side2-detach-terminal terminal))
