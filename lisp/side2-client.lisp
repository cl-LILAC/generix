(in-package #:generix.side2)

;;; Passive side2d companion client.
;;;
;;; build/libgenerix_side2.so owns the socket on a plain pthread and publishes
;;; decoded control-plane events into an off-heap ring. Nothing here runs off
;;; the compositor thread: SIDE2-POLL reads one process-wide pending counter
;;; (no foreign call, no allocation while it is zero) and drains events into
;;; interned CLOS objects.
;;;
;;; The companion never attaches or resizes a terminal and never publishes
;;; EditorContext. Its only mutating request is the user's own PromptAnswer.

;;; ---------------------------------------------------------------------------
;;; 1. Foreign interface
;;; ---------------------------------------------------------------------------

(defconstant +abi-version+ 1)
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
(sb-alien:define-alien-routine ("gx_side2_counter" %counter) (sb-alien:unsigned 64)
  (handle sb-sys:system-area-pointer) (which sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_fixture" %fixture) sb-alien:int
  (name sb-alien:c-string) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_frame_to_event" %frame-to-event) sb-alien:int
  (frame sb-sys:system-area-pointer) (len sb-alien:unsigned-int)
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))

(declaim (type (or null sb-sys:system-area-pointer) *pending-sap*))
(defvar *pending-sap* nil
  "Address of the shim's atomic count of unread events, or NIL without the shim.")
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
                    (unless (= (%abi-version) +abi-version+)
                      (error "shim ABI ~D, expected ~D; rebuild with make side2"
                             (%abi-version) +abi-version+))
                    (setf *pending-sap* (%pending-ptr) *library-loaded* t))
                (error (c)
                  (setf *library-problem* (format nil "~A" c))
                  nil))))))))

(defun side2-available-p () (and *library-loaded* t))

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
   (unread :initform nil :accessor side2-terminal-unread-p)))

(defclass side2-buffer (side2-object)
  ((path :initform "" :accessor side2-buffer-path)
   (revision :initform 0 :accessor side2-buffer-revision)
   (dirty :initform nil :accessor side2-buffer-dirty-p)))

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
(defun rd-count (r)
  (let ((n (rd-u32 r)))
    (when (> n (length (reader-octets r))) (error 'side2-decode-error :detail "implausible count"))
    n))
(defun rd-list (r item) (loop repeat (rd-count r) collect (funcall item r)))
(defun rd-labels (r) (rd-list r (lambda (r) (let ((key (rd-string r))) (cons key (rd-string r))))))

(defparameter *event-kinds*
  #(nil :state :terminals :buffers :workspace :agents :prompts :prompt-result
    :terminal-status :buffer :error :ack :synced :reply))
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
               (:reply (list :opcode (rd-u32 r))))))))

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
                  (setf (side2-prompt-status prompt) :open)))))))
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

(defun %apply-buffers (daemon event)
  (setf (side2-daemon-buffers daemon)
        (loop for item in (getf event :items)
              for buffer = (%intern daemon 'side2-buffer (getf item :id))
              do (setf (side2-buffer-path buffer) (getf item :path)
                       (side2-buffer-revision buffer) (getf item :revision)
                       (side2-buffer-dirty-p buffer) (getf item :dirty))
              collect buffer))
  (%retain daemon 'side2-buffer (side2-daemon-buffers daemon)))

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
                  (when (endpoint-handle endpoint) (%refresh (endpoint-handle endpoint))))))))))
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
              :unknown-frames (%counter handle 2) :connect-attempts (%counter handle 3))
        (list :dropped-events 0 :ignored-frames 0 :unknown-frames 0 :connect-attempts 0))))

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

(defun display-text (text &optional (limit 96))
  "TEXT as one printable ASCII line, for the ASCII canvas fonts."
  (let* ((string (if (stringp text) text (princ-to-string text)))
         (clean (map 'string (lambda (ch)
                               (cond ((member ch '(#\Newline #\Return #\Tab)) #\Space)
                                     ((<= 32 (char-code ch) 126) ch)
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
  (%line pane "ATTACH: not attached (companion observes; it never resizes a PTY)")
  (pane-divider pane)
  (%link pane (side2-terminal-agent object))
  (%link pane (side2-terminal-pane object)))

(defmethod inspect-object ((object side2-buffer) pane)
  (pane-text-line pane (format nil "SIDE2 BUFFER  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "PATH:     ~A" (side2-buffer-path object))
  (%line pane "REVISION: ~D   ~:[clean~;modified~]" (side2-buffer-revision object)
         (side2-buffer-dirty-p object)))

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
