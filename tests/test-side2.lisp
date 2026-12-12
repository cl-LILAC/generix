;;;; Run via make test-side2. The screenshot runs in a separate wlroots process.
;;;;
;;;; Every connection here goes to a mock side2d on a private temporary socket.
;;;; Nothing in this file may reach the user's running side2d. The buffers under
;;;; review live in the mock's memory: no file named here is written.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.side2-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications)
  (:local-nicknames (#:mc #:generix.side2-ui) (#:fp #:generix.front-panel)
                    (#:apps #:generix.apps)))
(in-package #:generix.side2-tests)

(defvar *passed* 0)
(defmacro check (description &body expressions)
  `(progn (assert (progn ,@expressions) () "Failed: ~A" ,description)
          (incf *passed*)
          (format t "~&[PASS] ~A~%" ,description)))

;;; The default socket must never resolve to a live daemon from this process.
(defvar *directory*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-test-~D" (string-right-trim "/" base) (sb-posix:getpid))))
    (sb-posix:mkdir dir #o700)
    dir))
(defun socket-path (name) (format nil "~A/~A.sock" *directory* name))
(sb-posix:setenv "SIDE2_SOCKET" (socket-path "nothing-listens-here") 1)
(setf mc:*side2-auto-connect* nil)

;;; ---------------------------------------------------------------------------
;;; Mock side2d (build/libgenerix_side2_mock.so)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("gx_mock_start" mock-start) sb-sys:system-area-pointer
  (path sb-alien:c-string) (welcome-version sb-alien:unsigned-int)
  (daemon-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_stop" mock-stop) sb-alien:void
  (mock sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_mock_drop_clients" mock-drop-clients) sb-alien:int
  (mock sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_mock_counter" mock-counter) (sb-alien:unsigned 64)
  (mock sb-sys:system-area-pointer) (which sb-alien:int))
(sb-alien:define-alien-routine ("gx_mock_live_clients" mock-live-clients) sb-alien:int
  (mock sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_mock_client_name" %mock-client-name) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_set_agent" mock-set-agent) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64)) (state sb-alien:int)
  (harness sb-alien:c-string) (detail sb-alien:c-string) (source sb-alien:c-string))
(sb-alien:define-alien-routine ("gx_mock_open_prompt" mock-open-prompt) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64))
  (question sb-alien:c-string) (options sb-alien:c-string))
(sb-alien:define-alien-routine ("gx_mock_terminal_status" mock-terminal-status) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64)) (attention sb-alien:int)
  (unread sb-alien:int) (alive sb-alien:int) (exit-status sb-alien:int))
(sb-alien:define-alien-routine ("gx_mock_rename_tab" mock-rename-tab) sb-alien:int
  (mock sb-sys:system-area-pointer) (tab (sb-alien:unsigned 64)) (title sb-alien:c-string))
(sb-alien:define-alien-routine ("gx_mock_push_noise" mock-push-noise) sb-alien:int
  (mock sb-sys:system-area-pointer) (repeats sb-alien:int))
(sb-alien:define-alien-routine ("gx_mock_edit_buffer" mock-edit-buffer) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64)) (dirty sb-alien:int))

(sb-alien:define-alien-routine ("gx_mock_add_buffer" mock-add-buffer) sb-alien:int
  (mock sb-sys:system-area-pointer) (path (sb-alien:c-string :external-format :utf-8))
  (text (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_close_buffer" mock-close-buffer) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_propose" mock-propose) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64))
  (proposal (sb-alien:unsigned 64)) (label (sb-alien:c-string :external-format :utf-8))
  (start (sb-alien:unsigned 64)) (end (sb-alien:unsigned 64))
  (replacement (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_edit_text" mock-edit-text) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64))
  (start (sb-alien:unsigned 64)) (end (sb-alien:unsigned 64))
  (replacement (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_diagnose" mock-diagnose) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64))
  (line sb-alien:unsigned-int) (column sb-alien:unsigned-int)
  (end-line sb-alien:unsigned-int) (end-column sb-alien:unsigned-int)
  (severity sb-alien:unsigned-int) (message (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_annotate" mock-annotate) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64))
  (line sb-alien:unsigned-int) (text (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_buffer_text" %mock-buffer-text) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64))
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_buffer_rev" mock-buffer-rev) sb-alien:int
  (mock sb-sys:system-area-pointer) (buffer (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_last_paste" %mock-last-paste) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer)
  (cap sb-alien:unsigned-int))

(defconstant +hellos+ 0)
(defconstant +workspace-gets+ 2)
(defconstant +agent-lists+ 3)
(defconstant +prompt-reads+ 4)
(defconstant +prompt-answers+ 5)
(defconstant +unexpected+ 6)
(defconstant +last-answer-option+ 8)
(defconstant +terminal-lists+ 9)
(defconstant +hello-version+ 11)
(defconstant +buffer-gets+ 12)
(defconstant +highlight-reads+ 13)
(defconstant +proposal-lists+ 14)
(defconstant +diagnostic-reads+ 15)
(defconstant +annotation-reads+ 16)
(defconstant +resolves+ 17)
(defconstant +accepts+ 18)
(defconstant +rejects+ 19)
(defconstant +pastes+ 20)
(defconstant +last-paste-session+ 21)
(defconstant +buffer-opens+ 22)
(defconstant +idle+ 1)
(defconstant +working+ 2)
(defconstant +blocked+ 3)

(defun mock-string (fetch)
  "The UTF-8 string a mock accessor copies out, or NIL."
  (let* ((cap 524288) (buffer (sb-alien:make-alien (sb-alien:unsigned 8) cap)))
    (unwind-protect
         (let ((n (funcall fetch (sb-alien:alien-sap buffer) cap)))
           (when (>= n 0)
             (let ((octets (make-array n :element-type '(unsigned-byte 8))))
               (dotimes (i n) (setf (aref octets i) (sb-alien:deref buffer i)))
               (sb-ext:octets-to-string octets :external-format :utf-8))))
      (sb-alien:free-alien buffer))))
(defun mock-text (buffer-id)
  (mock-string (lambda (out cap) (%mock-buffer-text *mock* buffer-id out cap))))
(defun mock-last-paste () (mock-string (lambda (out cap) (%mock-last-paste *mock* out cap))))

(defun mock-client-name (mock)
  (let ((buffer (sb-alien:make-alien sb-alien:char 256)))
    (unwind-protect
         (when (>= (%mock-client-name mock (sb-alien:alien-sap buffer) 256) 0)
           (sb-alien:cast buffer sb-alien:c-string))
      (sb-alien:free-alien buffer))))

;;; ---------------------------------------------------------------------------
;;; Harness
;;; ---------------------------------------------------------------------------

(defvar *session*)
(defvar *real-output* nil)
(defvar *revision* 0)
(defvar *mock* nil)
(defvar *endpoint* nil)
(defvar *win* nil)
(defvar *app* nil)
(defvar *link-log* nil "Endpoint link states seen by the event hook, newest first.")

(defun logging-hook (kind object)
  (when (eq kind :link) (push (endpoint-state object) *link-log*))
  (mc::note-side2-event kind object))

(defun pump (&optional (n 1))
  (dotimes (i n) (session-step *session* :timeout-ms (if *real-output* 16 0))))
(defun wait-until (what thunk &optional (seconds 10))
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop (pump)
          (when (funcall thunk) (return t))
          (when (> (get-internal-real-time) deadline) (error "Timed out waiting for ~A" what))
          (sleep 0.005))))
(defun seconds-since (start)
  (/ (- (get-internal-real-time) start) (float internal-time-units-per-second)))

(defun connected-and-synced-p (&optional (endpoint *endpoint*))
  (and (eq (endpoint-state endpoint) :connected) (endpoint-synced-p endpoint)))
(defun daemon () (endpoint-daemon *endpoint*))
(defun agent (session-id) (side2-find-agent (daemon) session-id))
(defun toast (summary)
  (find summary (list-notifications) :key #'notification-summary :test #'string=))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))
(defun row-labels (id) (mapcar #'ui-label-text (ui-children (find-id id))))
(defun row-for (id object) (find object (ui-children (find-id id)) :key #'ui-object))
(defun row-cells (id object) (generix.ui::row-cells (row-for id object)))
(defun card-texts () (mapcar #'ui-label-text (ui-children (find-id :card))))

(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))
(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))
(defun drop-stale-toast-boxes ()
  "Works around a Generix bug in code this suite does not own: when the last
toast goes, %sync-notifications hides the toast layer but leaves
*toast-hit-boxes* behind, so clicks where a toast used to be never reach the
window under it. Mission Control's fourth tab sits in that corner."
  (unless (list-notifications) (setf generix.notifications::*toast-hit-boxes* nil)))
(defun click (node &optional (button 272))
  (drop-stale-toast-boxes)
  (pump 2)
  (at (+ (ui-x node) 5) (+ (ui-y node) 6))
  (press button 1) (press button 0))

(defun hex-octets (hex)
  (let ((octets (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets) octets)
      (setf (aref octets i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun idle-allocation-test (name)
  (dismiss-notification :all)
  (pump 80)
  (let* ((root (ui-app-root *app*)) (paints (ui-paint-count root))
         (generation (side2-model-generation)))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump 4096)
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "~A: ~D B across 4096 idle session-step calls" name bytes)
          (and (zerop bytes) (= paints (ui-paint-count root))
               (= generation (side2-model-generation))
               (connected-and-synced-p) (= 1 (mock-live-clients *mock*))
               (native-window-live-p *win*)))))))

;;; ---------------------------------------------------------------------------
;;; Phase 0: wire format and version pinning
;;; ---------------------------------------------------------------------------

(defun absence-tests ()
  (check "A missing shim is a clean NIL, and polling without it does nothing"
    (and (null (load-side2-library "build/no-such-side2-shim.so"))
         (not (side2-available-p))
         (null (side2-poll))
         (eq :none (nth-value 4 (side2-agent-summary)))
         (null (side2-endpoints)))))

(defparameter *pinned-frames*
  ;; Byte-exact frames from side2 protocol revision 4. A failure here means the
  ;; side2 tree changed its wire format: review the client before re-pinning.
  '(("hello" "000000170000000000000000000100040000000767656E65726978")
    ("workspace-get" "0000000A004B0000000000000002")
    ("agent-status-list" "0000000A005F0000000000000003")
    ("prompts-read" "0000000A00460000000000000004")
    ("prompt-answer" "0000002B004800000000000000150000000000000005000000000000000B0000000967656E657269782D3100000001")
    ("agent-status-update" "00000047005E000000000000000000000000000000070300000004686F6F6B0000000D417070726F766520656469743F00000006636C61756465000000056578742D37000000000000002A")
    ("prompt-opened" "0000004700450000000000000000000000000000000900000000000000070000000000000005000000000000000B00000008536869702069743F0000000200000003596573000000024E6F")
    ("prompt-result" "0000002A004900000000000000150000000000000005000000000000000B00000008616E73776572656400000001")
    ("terminal-status-update" "00000019005700000000000000000000000000000007010001FFFFFFFF")
    ;; The reviewer's reads, its pushes and its three user-driven requests.
    ("buffer-get" "000000120014000000000000001F0000000000000004")
    ("buffer-open" "00000019001100000000000000200000000B2F7372632F612E6C697370")
    ("buffer-snapshot" "0000003D0015000000000000001F00000000000000040000000B2F7372632F612E6C6973700000000728CEBB2078290A0000000000000006010000000000000003")
    ("buffer-updated" "0000003A001A0000000000000000000000000000000400000000000000070100000000000000040000000000000001000000000000000300000003E28692")
    ("buffer-highlights-read" "0000001A00290000000000000021000000000000000400000000FFFFFFFF")
    ("buffer-highlights" "00000030002A00000000000000210000000000000004000000000000000600000002000000010000000300000000040000000508")
    ("buffer-list-proposals" "00000012003000000000000000220000000000000004")
    ("proposals-updated" "0000006000330000000000000000000000000000000400000001000000000000000C0000000672656E616D6500000002000000000000000A000000000000000E00000002CEBB00000000000000000000001E000000000000001E00000002780A00000001")
    ("buffer-resolve-hunk" "0000001F003200000000000000230000000000000004000000000000000C0000000101")
    ("diagnostics-read" "00000012003600000000000000240000000000000004")
    ("buffer-diagnostics" "0000003500350000000000000000000000000000000400000001000000030000000500000003000000090000000100000007756E626F756E64")
    ("annotations-read" "00000012004400000000000000250000000000000004")
    ("annotations-updated" "00000023004300000000000000000000000000000004000000010000000200000005636865636B")
    ("terminal-paste" "0000001C005C000000000000002600000000000000070000000666697820CEBB")
    ("ack" "0000000A001F0000000000000023")))

(defun wire-tests ()
  (let ((info (side2-protocol-info)))
    (setf *revision* (getf info :revision))
    (check (format nil "Shim loaded: ABI ~D, side2 protocol revision ~D, ~D opcodes"
                   (getf info :abi) *revision* (getf info :opcode-count))
      (and (getf info :available) (side2-available-p) (plusp *revision*))))
  (check "The shim is pinned to the protocol revision these fixtures were recorded at"
    (= 4 *revision*))
  (dolist (entry *pinned-frames*)
    (check (format nil "side2's encoder still produces the pinned ~A frame" (first entry))
      (equalp (hex-octets (second entry)) (side2-wire-fixture (first entry)))))
  (check "Pinned AgentStatusUpdate bytes decode to a blocked claude agent"
    (equal (side2-decode-frame (hex-octets (second (assoc "agent-status-update" *pinned-frames*
                                                         :test #'string=))))
           '(:kind :agents :full nil :request 0 :items
             ((:session-id 7 :state :blocked :seq 42 :harness "claude" :detail "Approve edit?"
               :source "hook" :external-session-id "ext-7")))))
  (check "Pinned PromptOpened and PromptResult bytes decode with ids, epoch and options"
    (and (equal (side2-decode-frame (hex-octets (second (assoc "prompt-opened" *pinned-frames*
                                                              :test #'string=))))
                '(:kind :prompts :full nil :request 0 :items
                  ((:daemon-id 9 :session-id 7 :prompt-id 5 :epoch 11 :question "Ship it?"
                    :options ("Yes" "No")))))
         (equal (side2-decode-frame (side2-wire-fixture "prompt-result"))
                '(:kind :prompt-result :full nil :request 21 :prompt-id 5 :epoch 11
                  :option 1 :status "answered"))))
  (let ((workspace (side2-decode-frame (side2-wire-fixture "workspace-state-updated"))))
    (check "WorkspaceStateUpdated decodes Spaces, Tabs and the split tree"
      (and (eq :workspace (getf workspace :kind)) (getf workspace :full)
           (equal "generix" (getf (first (getf workspace :spaces)) :name))
           (equal '(2) (getf (first (getf workspace :spaces)) :tab-order))
           (equal '(1 2) (generix.side2::%tab-leaves
                          (getf (first (getf workspace :tabs)) :nodes))))))
  (check "ErrorResponse and TerminalStatusUpdate decode; requests we never read are skipped"
    (and (equal (side2-decode-frame (side2-wire-fixture "error-version"))
                '(:kind :error :full nil :request 1 :code 1
                  :message "unsupported protocol version"))
         (getf (side2-decode-frame (side2-wire-fixture "terminal-status-update")) :attention)
         (eq :reply (getf (side2-decode-frame (side2-wire-fixture "workspace-get")) :kind))))
  (flet ((pinned (name)
           (side2-decode-frame (hex-octets (second (assoc name *pinned-frames*
                                                          :test #'string=))))))
    (check "Pinned BufferSnapshot and BufferUpdated bytes decode to UTF-8 octets and byte ranges"
      (and (equalp (pinned "buffer-snapshot")
                   (list :kind :buffer-text :full nil :request 31 :id 4 :revision 6 :dirty t
                         :cursor 3 :path "/src/a.lisp"
                         :text (sb-ext:string-to-octets
                                (format nil "(~C x)~%" (code-char #x3BB)) :external-format :utf-8)
                         :truncated nil :missing nil))
           (equalp (pinned "buffer-updated")
                   (list :kind :buffer-delta :full nil :request 0 :id 4 :revision 7 :dirty t
                         :start 1 :end 3
                         :replacement (sb-ext:string-to-octets (string (code-char #x2192))
                                                               :external-format :utf-8)))))
    (check "Pinned BufferHighlights and ProposalsUpdated bytes decode to spans and hunks"
      (and (equalp (pinned "buffer-highlights")
                   '(:kind :highlights :full t :request 33 :id 4 :revision 6
                     :spans #(1 3 :keyword 4 5 :constant)))
           (equalp (pinned "proposals-updated")
                   '(:kind :proposals :full t :request 0 :id 4 :items
                     ((:proposal-id 12 :label "rename" :hunks
                       ((:start 10 :end 14 :index 0 :replacement #(206 187))
                        (:start 30 :end 30 :index 1 :replacement #(120 10)))))))
           (equalp (pinned "proposals-updated")
                   (list* :kind :proposals :full t :request 0
                          (nthcdr 6 (side2-decode-frame (side2-wire-fixture "proposal-listing")))))))
    (check "Pinned BufferDiagnostics, AnnotationsUpdated and Ack bytes decode"
      (and (equal (pinned "buffer-diagnostics")
                  '(:kind :diagnostics :full t :request 0 :id 4 :items
                    ((:line 3 :column 5 :end-line 3 :end-column 9 :severity 1
                      :message "unbound"))))
           (equal (pinned "annotations-updated")
                  '(:kind :annotations :full t :request 0 :id 4 :items ((:line 2 :text "check"))))
           (equal (pinned "ack") '(:kind :ack :full nil :request 35))))
    (check "Hunk resolve, paste and buffer open are requests: the client never reads them back"
      (every (lambda (name) (eq :reply (getf (pinned name) :kind)))
             '("buffer-resolve-hunk" "terminal-paste" "buffer-open" "buffer-get"))))
  (check "Malformed frames, unknown opcodes and truncated records fail cleanly"
    (and (eq :malformed (side2-decode-frame (hex-octets "0000000AFFFE0000000000000000")))
         (eq :malformed (side2-decode-frame (hex-octets "000000FF004B0000000000000002")))
         (eq :malformed (side2-decode-frame (hex-octets "0000")))
         (handler-case (progn (decode-event (hex-octets "0500000000000000")) nil)
           (side2-decode-error () t)))))

;;; ---------------------------------------------------------------------------
;;; Phase 1: mock daemon scenarios
;;; ---------------------------------------------------------------------------

(defun connect-tests ()
  (setf *mock* (mock-start (socket-path "side2d") *revision* 9001))
  (assert (not (zerop (sb-sys:sap-int *mock*))))
  (setf *side2-event-hook* 'logging-hook
        *endpoint* (side2-connect :socket-path (socket-path "side2d")
                                  :backoff-min-ms 20 :backoff-max-ms 200))
  (check "side2-connect returns at once; the handshake runs off the compositor thread"
    (and (typep *endpoint* 'side2-endpoint) (eq *endpoint* (first (side2-endpoints)))
         (member (endpoint-state *endpoint*) '(:connecting :connected))))
  (wait-until "the first snapshot" #'connected-and-synced-p)
  (check "Handshake pinned to the shim revision, then one read-only snapshot"
    (and (= *revision* (mock-counter *mock* +hello-version+))
         (= *revision* (side2-daemon-version (daemon)))
         (= 9001 (side2-daemon-id (daemon)))
         (equal "generix" (mock-client-name *mock*))
         (= 1 (mock-counter *mock* +hellos+))
         (= 1 (mock-counter *mock* +workspace-gets+))
         (= 1 (mock-counter *mock* +agent-lists+))
         (= 1 (mock-counter *mock* +prompt-reads+))
         (zerop (mock-counter *mock* +unexpected+))))
  (let* ((spaces (side2-daemon-spaces (daemon))) (generix (first spaces))
         (tabs (side2-space-tabs generix)) (panes (side2-tab-panes (first tabs))))
    (check "Snapshot builds Daemon -> Spaces -> Tabs -> Panes"
      (and (equal '("generix" "side2") (mapcar #'side2-space-name spaces))
           (equal '("agents" "session.lisp") (mapcar #'side2-tab-title tabs))
           (eq generix (side2-tab-space (first tabs)))
           (= 2 (length panes))
           (side2-pane-active-p (first panes))
           (equal '(:terminal :terminal) (mapcar #'side2-pane-kind panes))
           (eq (side2-find-terminal (daemon) 1) (side2-pane-terminal (first panes)))
           (equal "/home/dev/generix/lisp/session.lisp"
                  (side2-buffer-path
                   (side2-pane-buffer (first (side2-tab-panes (second tabs))))))))
    (check "Agents, terminals and buffers are interned objects with stable identity"
      (and (equal '(:working :idle :unknown)
                  (mapcar #'side2-agent-state (side2-daemon-agents (daemon))))
           (equal '("claude #1" "codex #2" "shell #3")
                  (mapcar #'side2-agent-name (side2-daemon-agents (daemon))))
           (eq (agent 1) (side2-terminal-agent (side2-pane-terminal (first panes))))
           (eq (first panes) (side2-terminal-pane (side2-agent-terminal (agent 1))))
           (= 3 (length (side2-daemon-terminals (daemon))))
           (= 120 (side2-terminal-cols (side2-find-terminal (daemon) 1))))))
  (check "The companion endpoint observes: no EditorContext, no PTY resize"
    (and (eq :companion (endpoint-mode *endpoint*))
         (not (endpoint-may-publish-editor-context-p *endpoint*))
         (eq :observer (endpoint-resize-policy *endpoint*))))
  (check "Typed commands and presentation types are registered"
    (and (find 'side2-answer-prompt (find-commands-for-type 'side2-prompt) :key #'command-name)
         (find 'side2-reconnect (find-commands-for-type 'side2-endpoint) :key #'command-name)
         (presentation-subtypep 'side2-agent 'presentation-object)
         (eq 'side2-agent (present-object (agent 1)))
         (search "claude #1 WORKING" (nth-value 1 (present-object (agent 1)))))))

(defun front-panel-canvas-pixel (box dx dy)
  "Pixel of the Front Panel canvas at an offset inside instrument BOX."
  (let* ((canvas (generix.session::%session-front-panel-canvas *session*))
         (rect (engine-front-panel-rect (session-engine *session*)))
         (x (+ dx (- (presentation-box-x box) (round (aref rect 0)))))
         (y (+ dy (- (presentation-box-y box) (round (aref rect 1))))))
    (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y (canvas-width canvas)))))))
(defun instrument-box ()
  (find "[INSTRUMENT:SIDE2-AGENTS]" (fp:front-panel-hit-boxes (session-front-panel *session*))
        :key #'presentation-box-label :test #'string=))
(defun painted (rgba)
  (let ((canvas (make-rgba-canvas 1 1)))
    (unwind-protect (progn (canvas-fill-rect canvas 0 0 1 1 rgba)
                           (sb-sys:sap-ref-32 (canvas-sap canvas) 0))
      (destroy-rgba-canvas canvas))))
(defun blocked-led () (front-panel-canvas-pixel (instrument-box) 11 27))
(defun working-led () (front-panel-canvas-pixel (instrument-box) (+ 11 66) 27))

(defun front-panel-tests ()
  (pump 4)
  (check ":side2-agents instrument sits in the third Front Panel bay"
    (and (fp:find-panel-instrument :side2-agents)
         (eq :side2-agents (third (mapcar #'fp:instrument-name (fp:list-panel-instruments))))
         (instrument-box)))
  (check "Instrument LEDs: one working agent lit amber, nobody blocked"
    (and (= (working-led) (painted #xF5B942FF))
         (= (blocked-led) (painted #x4E5A66FF))
         (equal '(0 1 1 0 :connected) (multiple-value-list (side2-agent-summary)))))
  (let ((box (instrument-box)))
    (hal-inject-pointer-motion (session-backend *session*)
                               (float (+ (presentation-box-x box) 20) 1f0)
                               (float (+ (presentation-box-y box) 10) 1f0))
    (pump)
    (press 272 1) (press 272 0) (pump 4))
  (setf *win* (session-side2-win *session*)
        *app* (and *win* (native-window-app *win*)))
  (check "Clicking the instrument opens Side2 Mission Control"
    (and (native-window-live-p *win*) (typep *app* 'mc:mission-control-app))))

(defun mission-control-tests ()
  (hal-inject-key (session-backend *session*) 0 #x61 #x40 1)
  (hal-inject-key (session-backend *session*) 0 #x61 #x40 0)
  (pump 2)
  (check "Super+a and the command focus the same singleton window"
    (and (eq *win* (session-side2-win *session*))
         (eq *win* (invoke-command 'open-side2-mission-control nil))
         (= 1 (count-if (lambda (w) (typep (native-window-app w) 'mc:mission-control-app))
                        (session-native-windows *session*)))
         (= 1 (mock-counter *mock* +hellos+))))
  (check "Mission Control is built from generix.ui split, tab, tree and table widgets"
    (and (typep (find-id :outer) 'ui-split-pane) (typep (find-id :right) 'ui-split-pane)
         (typep (find-id :tabs) 'ui-tab-view) (typep (find-id :tree) 'ui-tree)
         (every (lambda (id) (typep (find-id id) 'ui-table))
                '(:agents :terminals :buffers :prompts))))
  (check "Tree shows the daemon, 2 Spaces, 3 Tabs and 4 Panes"
    (let ((labels (row-labels :tree)))
      (and (= 10 (length labels))
           (search "CONNECTED rev 4" (first labels))
           (equal (rest labels)
                  '("generix  (active)" "agents" "claude #1  WORKING" "codex #2  IDLE"
                    "session.lisp" "edit session.lisp" "side2" "shell" "shell #3  --")))))
  (check "Agents table lists every session, busiest first"
    (and (equal '("claude #1" "codex #2" "shell #3") (row-labels :agents))
         (equal '("claude #1" "WORKING" "Editing lisp/session.lisp") (row-cells :agents (agent 1)))))
  (check "Status tables list terminals and buffers; the idle card is calm"
    (and (equal '("terminal #1" "120x40" "alive")
                (row-cells :terminals (side2-find-terminal (daemon) 1)))
         (equal '("session.lisp" "rev 7" "clean")
                (row-cells :buffers (first (side2-daemon-buffers (daemon)))))
         (null (ui-children (find-id :prompts)))
         (equal "No agent is waiting on you." (first (card-texts)))))
  (check "Live chips present the daemon and the working agent"
    (equal (list (daemon) (agent 1)) (mapcar #'ui-object (ui-children (find-id :chips))))))

(defun agent-update-tests ()
  (dismiss-notification :all)
  (mock-set-agent *mock* 2 +blocked+ "codex" "Needs approval to run tests" "hook")
  (wait-until "AgentStatusUpdate" (lambda () (eq :blocked (side2-agent-state (agent 2)))))
  (pump 2)
  (check "AgentStatusUpdate moves the blocked agent to the top of the table"
    (and (equal '("codex #2" "claude #1" "shell #3") (row-labels :agents))
         (equal '("codex #2" "BLOCKED" "Needs approval to run tests")
                (row-cells :agents (agent 2)))
         (find "codex #2  BLOCKED" (row-labels :tree) :test #'string=)
         (equal (list (daemon) (agent 2) (agent 1))
                (mapcar #'ui-object (ui-children (find-id :chips))))))
  (check "A blocked agent raises one desktop toast"
    (let ((note (toast "codex #2 is blocked")))
      (and note (equal "Needs approval to run tests" (notification-body note))
           (equal "side2" (notification-app-name note))
           (= 1 (length (list-notifications))))))
  (check "The Front Panel blocked LED turns red"
    (and (= (blocked-led) (painted #xF25567FF))
         (equal '(1 1 0 0 :connected) (multiple-value-list (side2-agent-summary))))))

(defun open-prompt (session question options)
  (let ((id (mock-open-prompt *mock* session question (format nil "~{~A~^~%~}" options))))
    (wait-until "PromptOpened"
                (lambda () (find id (side2-open-prompts) :key #'side2-object-id)))
    (pump 2)
    (find id (side2-open-prompts) :key #'side2-object-id)))

(defun prompt-tests ()
  (dismiss-notification :all)
  (let ((prompt (open-prompt 1 "Apply the migration to lisp/session.lisp?"
                             '("Apply" "Show diff first" "Skip"))))
    (mock-set-agent *mock* 1 +blocked+ "claude" "Waiting for an answer" "prompt")
    (wait-until "the asking agent to block" (lambda () (eq :blocked (side2-agent-state (agent 1)))))
    (pump 2)
    (check "PromptOpened raises the question card with one button per option"
      (and (equal "claude #1 asks:" (second (card-texts)))
           (equal "Apply the migration to lisp/session.lisp?" (third (card-texts)))
           (equal '("1   Apply" "2   Show diff first" "3   Skip")
                  (loop for i below 3 collect (ui-label-text (find-id (list :option i)))))
           (find-id :dismiss)
           (equal (list prompt) (mapcar #'ui-object (ui-children (find-id :prompts))))
           (eq (agent 1) (side2-prompt-agent prompt))))
    (check "The prompt gets one toast; its blocked agent does not get a second"
      (and (toast "claude #1 asks") (not (toast "claude #1 is blocked"))
           (eq :critical (notification-urgency (toast "claude #1 asks")))
           (= 1 (length (list-notifications)))))
    (check "The card and chip strip carry live presentations of the prompt"
      (and (member prompt (mapcar #'ui-object (ui-children (find-id :chips))))
           (equal (list prompt (agent 1))
                  (mapcar #'ui-object (ui-children (first (ui-children (find-id :card))))))
           (equal '(2 0 0 1 :connected) (multiple-value-list (side2-agent-summary)))))
    (click (find-id '(:option 1)))
    (wait-until "PromptResult" (lambda () (null (side2-open-prompts))))
    (pump 2)
    (check "Clicking an option sends one PromptAnswer and the PromptResult clears the card"
      (and (= 1 (mock-counter *mock* +prompt-answers+))
           (= 1 (mock-counter *mock* +last-answer-option+))
           (equal "answered" (side2-prompt-status prompt))
           (eql 1 (side2-prompt-choice prompt))
           (null (find-id '(:option 0)))
           (equal "No agent is waiting on you." (first (card-texts)))
           (null (ui-children (find-id :prompts)))
           (zerop (mock-counter *mock* +unexpected+)))))
  (let* ((prompt (open-prompt 2 "Run the full test suite?" '("Run" "Not now")))
         (reply nil))
    (check "An out-of-range option is refused before anything is sent"
      (and (null (side2-send-prompt-answer prompt 7))
           (= 1 (mock-counter *mock* +prompt-answers+))))
    (check "side2-send-prompt-answer queues the request without blocking"
      (and (side2-send-prompt-answer prompt 0 (lambda (event) (setf reply event)))
           (eq :answering (side2-prompt-status prompt))
           (null (side2-send-prompt-answer prompt 0))))
    (wait-until "the answer continuation" (lambda () reply))
    (check "The request-id continuation receives the daemon's PromptResult"
      (and (eq :prompt-result (getf reply :kind)) (plusp (getf reply :request))
           (equal "answered" (getf reply :status)) (eql 0 (getf reply :option))
           (equal "answered" (side2-prompt-status prompt))
           (zerop (hash-table-count (generix.side2::endpoint-continuations *endpoint*))))))
  (let ((prompt (open-prompt 1 "Delete the stale worktree?" '("Delete" "Keep"))))
    (click (find-id :dismiss))
    (wait-until "the dismissal" (lambda () (null (side2-open-prompts))))
    (check "Dismiss question cancels the prompt (option -1)"
      (and (equal "cancelled" (side2-prompt-status prompt))
           (= 3 (mock-counter *mock* +prompt-answers+))
           (= (ldb (byte 64 0) -1) (mock-counter *mock* +last-answer-option+))))))

(defun presentation-tests ()
  (let ((eng (session-engine *session*)))
    (click (row-for :agents (agent 2)) 273)
    (pump 4)
    (let ((inspector (session-inspector-win *session*)))
      (check "Right-click on an agent row opens it in the Object Inspector"
        (and (native-window-live-p inspector)
             (eq (agent 2) (apps:inspector-app-target (native-window-app inspector)))
             (eq 'side2-agent (apps:inspector-app-target-type (native-window-app inspector)))))
      (dolist (object (list *endpoint* (daemon) (first (side2-daemon-spaces (daemon)))
                            (first (side2-space-tabs (first (side2-daemon-spaces (daemon)))))
                            (side2-terminal-pane (side2-find-terminal (daemon) 1))
                            (side2-find-terminal (daemon) 1)
                            (first (side2-daemon-buffers (daemon))) (agent 1)
                            (open-prompt 2 "Inspect me?" '("Yes" "No"))))
        (invoke-command 'inspect-anything object)
        (pump 3))
      (check "inspect-object renders every side2 object class without a compositor fault"
        (and (typep (apps:inspector-app-target (native-window-app inspector)) 'side2-prompt)
             (zerop (session-fault-count *session*))))
      (let ((prompt (first (side2-open-prompts))))
        (invoke-command 'side2-cancel-prompt prompt)
        (wait-until "the inspected prompt to close" (lambda () (null (side2-open-prompts)))))
      (window-close-request inspector eng))
    (pump 4)
    (click (first (ui-children (find-id :chips))) 274)
    (pump 4)
    (let* ((listener (session-listener-win *session*))
           (app (and listener (native-window-app listener))))
      (check "Middle-click on a live chip splices the daemon object into the Listener"
        (and (native-window-live-p listener)
             (search "(%obj 1)" (apps:listener-app-input-buffer app))
             (eq (daemon) (gethash 1 (apps:listener-app-splice-table app)))))
      (window-close-request listener eng))
    (pump 4)
    (invoke-command 'open-side2-mission-control nil)
    (pump 4)))

(defun noise-tests ()
  (let ((generation (side2-model-generation))
        (counters (endpoint-counters *endpoint*)))
    (mock-push-noise *mock* 50)
    (mock-rename-tab *mock* 3 "zsh")
    (wait-until "WorkspaceStateUpdated after the noise"
                (lambda () (find "zsh" (row-labels :tree) :test #'string=)))
    (let ((after (endpoint-counters *endpoint*)))
      (check "150 terminal/editor frames and 50 unknown opcodes never reach the Lisp heap"
        (and (= 150 (- (getf after :ignored-frames) (getf counters :ignored-frames)))
             (= 50 (- (getf after :unknown-frames) (getf counters :unknown-frames)))
             (zerop (getf after :dropped-events))
             (= (1+ generation) (side2-model-generation))
             (connected-and-synced-p)))))
  (mock-edit-buffer *mock* 1 1)
  (mock-terminal-status *mock* 3 1 1 1 -1)
  (wait-until "buffer and terminal status pushes"
              (lambda () (and (side2-buffer-dirty-p (first (side2-daemon-buffers (daemon))))
                              (side2-terminal-unread-p (side2-find-terminal (daemon) 3)))))
  (pump 2)
  (check "BufferUpdated dirty flips and TerminalStatusUpdate reach the Status tables"
    (and (equal "modified" (third (row-cells :buffers (first (side2-daemon-buffers (daemon))))))
         (equal "alive attention unread"
                (third (row-cells :terminals (side2-find-terminal (daemon) 3)))))))

(defun overflow-tests ()
  (let ((lists (mock-counter *mock* +terminal-lists+)))
    (dotimes (i 3000)
      (mock-set-agent *mock* 3 (if (evenp i) +working+ +idle+) "" (format nil "burst ~D" i) "test"))
    (mock-set-agent *mock* 3 +working+ "aider" "final burst state" "test")
    ;; The compositor is stalled here: nothing polls the ring.
    (sleep 0.4)
    (check "A stalled compositor never stalls side2d: the shim keeps reading and drops events"
      (and (plusp (getf (endpoint-counters *endpoint*) :dropped-events))
           (= 1 (mock-live-clients *mock*))
           (zerop lists)))
    (wait-until "the resnapshot that follows an overflow"
                (lambda () (equal "final burst state" (side2-agent-detail (agent 3)))))
    (pump 2)
    (check "After the overflow one fresh snapshot restores the exact daemon state"
      (and (= 1 (mock-counter *mock* +terminal-lists+))
           (eq :working (side2-agent-state (agent 3)))
           (equal "aider #3" (side2-agent-name (agent 3)))
           (equal '("aider #3" "WORKING" "final burst state") (row-cells :agents (agent 3)))
           (connected-and-synced-p)
           (= 1 (mock-counter *mock* +hellos+))))))

(defun reconnect-tests ()
  (dismiss-notification :all)
  (let ((daemon (daemon)) (claude (agent 1)) (space (first (side2-daemon-spaces (daemon))))
        (gets (mock-counter *mock* +workspace-gets+)))
    (setf *link-log* nil)
    (mock-drop-clients *mock*)
    (wait-until "the reconnect after side2d dropped us"
                (lambda () (and (member :disconnected *link-log*) (connected-and-synced-p))))
    (pump 2)
    (check "Dropped by the daemon: reconnect, Hello and a full resnapshot happen on their own"
      (and (= 2 (mock-counter *mock* +hellos+))
           (= (1+ gets) (mock-counter *mock* +workspace-gets+))
           (equal '(:connected :disconnected) *link-log*)))
    (check "Objects keep their identity across the reconnect; no toast is repeated"
      (and (eq daemon (daemon)) (eq claude (agent 1))
           (eq space (first (side2-daemon-spaces (daemon))))
           (= 10 (length (row-labels :tree)))
           (null (list-notifications)))))
  ;; Daemon restart with state that must not survive it.
  (let* ((daemon (daemon)) (prompt (open-prompt 2 "Unanswered when the daemon dies?" '("Yes" "No")))
         (attempts (getf (endpoint-counters *endpoint*) :connect-attempts))
         (start (get-internal-real-time)))
    (dismiss-notification :all)
    (setf *link-log* nil)
    (mock-stop *mock*)
    (setf *mock* nil)
    (wait-until "the disconnect" (lambda () (eq :disconnected (endpoint-state *endpoint*))))
    (pump 2)
    (check "Daemon gone: the link reports OFFLINE and live tables empty, the tree keeps its shape"
      (and (search "OFFLINE" (ui-label-text (find-id :link)))
           (search "OFFLINE" (first (row-labels :tree)))
           (= 10 (length (row-labels :tree)))
           (null (ui-children (find-id :agents)))
           (null (side2-all-agents))
           (not (side2-daemon-live-p daemon))
           (plusp (length (endpoint-message *endpoint*)))
           (eq :disconnected (nth-value 4 (side2-agent-summary)))))
    (check "Answering while offline is refused locally"
      (and (null (side2-send-prompt-answer prompt 0))
           (eq :open (side2-prompt-status prompt))))
    (wait-until "nine reconnect attempts"
                (lambda () (>= (getf (endpoint-counters *endpoint*) :connect-attempts)
                               (+ attempts 9)))
                2.4)
    (check (format nil "Reconnect backoff is exponential and capped: 9 attempts took ~,2Fs"
                   (seconds-since start))
      (and (>= (seconds-since start) 1.0) (<= (endpoint-retry-ms *endpoint*) 200)))
    (setf *mock* (mock-start (socket-path "side2d") *revision* 9001))
    (wait-until "recovery after the daemon restart"
                (lambda () (and (member :disconnected *link-log*) (connected-and-synced-p))))
    (pump 2)
    (check "Daemon restart: Hello, Welcome and a full resnapshot replace the stale state"
      (and (= 1 (mock-counter *mock* +hellos+))
           (= 1 (mock-counter *mock* +workspace-gets+))
           (eq daemon (daemon))
           (null (side2-open-prompts))
           (equal "resolved" (side2-prompt-status prompt))
           (eq :idle (side2-agent-state (agent 2)))
           (eq :working (side2-agent-state (agent 1)))
           (equal '("claude #1" "codex #2" "shell #3") (row-labels :agents))
           (equal "No agent is waiting on you." (first (card-texts)))
           (search "CONNECTED" (ui-label-text (find-id :link)))
           (null (list-notifications))))
    (mock-set-agent *mock* 1 +blocked+ "claude" "Waiting on review" "hook")
    (wait-until "a live push from the restarted daemon"
                (lambda () (eq :blocked (side2-agent-state (agent 1)))))
    (pump 2)
    (check "Pushes flow again after recovery, with their toast"
      (and (toast "claude #1 is blocked")
           (equal '("claude #1" "BLOCKED" "Waiting on review") (row-cells :agents (agent 1)))))
    (mock-set-agent *mock* 1 +working+ "claude" "Editing lisp/session.lisp" "hook")
    (wait-until "the agent to resume" (lambda () (eq :working (side2-agent-state (agent 1)))))))

(defun version-tests ()
  (dismiss-notification :all)
  ;; side2d answers Hello with its own revision. Wire v5 welcomes a revision 4
  ;; client with 5, so a newer daemon has to work; only an older one is refused.
  (let* ((path (socket-path "newer"))
         (mock (mock-start path (1+ *revision*) 78))
         (endpoint (side2-connect :socket-path path :name "newer"
                                  :backoff-min-ms 20 :backoff-max-ms 200)))
    (wait-until "a newer side2d to sync"
                (lambda () (and (eq :connected (endpoint-state endpoint))
                                (endpoint-synced-p endpoint))))
    (pump 2)
    (check "A newer side2d is served: Hello keeps our revision, the daemon reports its own"
      (and (= *revision* (mock-counter mock +hello-version+))
           (= (1+ *revision*) (side2-daemon-version (endpoint-daemon endpoint)))
           (= 3 (length (side2-daemon-agents (endpoint-daemon endpoint))))
           (zerop (mock-counter mock +unexpected+))
           (null (list-notifications))))
    (side2-disconnect endpoint)
    (mock-stop mock))
  (let* ((path (socket-path "older"))
         (mock (mock-start path (1- *revision*) 77))
         (endpoint (side2-connect :socket-path path :name "older"
                                  :backoff-min-ms 20 :backoff-max-ms 200)))
    (wait-until "the version check" (lambda () (eq :version-mismatch (endpoint-state endpoint))))
    (sleep 0.5)
    (pump 2)
    (check "An older side2d that rejects our Hello is a mismatch, with nothing requested from it"
      (and (search "rejected protocol revision" (endpoint-message endpoint))
           (null (endpoint-daemon endpoint))
           (plusp (mock-counter mock +hellos+))
           (zerop (mock-counter mock +workspace-gets+))
           (zerop (mock-counter mock +agent-lists+))
           (zerop (mock-counter mock +prompt-reads+))
           (zerop (mock-counter mock +unexpected+))))
    (check "The mismatch surfaces as exactly one critical toast"
      (let ((notes (remove "side2d protocol mismatch" (list-notifications)
                           :key #'notification-summary :test-not #'string=)))
        (and (= 1 (length notes)) (eq :critical (notification-urgency (first notes))))))
    (side2-disconnect endpoint)
    (mock-stop mock))
  (check "The original endpoint is untouched by the failed ones"
    (and (equal (list *endpoint*) (side2-endpoints)) (connected-and-synced-p)))
  ;; The endpoint class is the seam for remote daemons.
  (let* ((path (socket-path "forwarded"))
         (mock (mock-start path *revision* 4242))
         (endpoint (side2-connect
                    :endpoint (make-instance 'side2-forwarded-endpoint
                                             :name "devbox" :remote-host "devbox"
                                             :remote-socket "/run/user/1000/side2/side2d.sock"
                                             :socket-path path))))
    (wait-until "the forwarded endpoint" (lambda () (connected-and-synced-p endpoint)))
    (pump 2)
    (check "A forwarded-socket endpoint is just another side2-endpoint with its own daemon"
      (and (equal "devbox (ssh devbox)" (endpoint-label endpoint))
           (= 4242 (side2-daemon-id (endpoint-daemon endpoint)))
           (not (eq (daemon) (endpoint-daemon endpoint)))
           (= 2 (length (side2-daemons)))
           (= 6 (length (side2-all-agents)))
           (= 20 (length (row-labels :tree)))))
    (side2-disconnect endpoint)
    (mock-stop mock)
    (pump 2)
    (check "Disconnecting it leaves one daemon on screen"
      (and (= 10 (length (row-labels :tree))) (= 3 (length (row-labels :agents)))))))

;;; ---------------------------------------------------------------------------
;;; Phase 2: the Reviewer
;;; ---------------------------------------------------------------------------

(defun text-lines (&rest lines) (format nil "~{~A~%~}" lines))
(defparameter *rocket* (code-char #x1F680))
(defparameter *geometry*
  ;; Line 1 holds 2-, 3- and 4-byte characters; lines 3 and 10 hold 2- and
  ;; 3-byte ones ahead of the code a hunk replaces.
  (text-lines (format nil ";; ~C-calculus helpers ~C na~Cve ~C demo"
                 (code-char #x3BB) (code-char #x2192) (code-char #xEF) *rocket*)
         "(defun area (w h)"
         (format nil "  \"Area of a w~Ch rectangle.\"" (code-char #xD7))
         "  (* w h))"
         ""
         "(defun perimeter (w h)"
         "  (* 2 (+ w h)))"
         ""
         "(defun describe-rect (w h)"
         (format nil "  (format nil \"~~D~C~~D ~C area ~~D\" w h (area w h)))"
                 (code-char #xD7) (code-char #x2192))))
(defvar *geo* nil "Buffer id of the geometry buffer in the mock.")

(defun utf8-length (string) (length (sb-ext:string-to-octets string :external-format :utf-8)))
(defun byte-of (text needle) (utf8-length (subseq text 0 (search needle text))))
(defun buf (id) (side2-find-buffer (daemon) id))
(defun propose (id proposal label old new)
  "Have the mock propose replacing OLD with NEW. Returns the proposal id."
  (let ((start (byte-of (mock-text id) old)))
    (mock-propose *mock* id proposal label start (+ start (utf8-length old)) new)))
(defun hunk-with (id replacement)
  (find replacement (side2-buffer-hunks (buf id))
        :key (lambda (hunk) (utf8-string (side2-hunk-replacement hunk))) :test #'string=))
(defun wait-hunks (id count)
  (wait-until (format nil "~D pending hunks" count)
              (lambda () (and (buf id) (= count (length (side2-buffer-hunks (buf id)))))))
  (pump 2))
(defun in-sync-p (id)
  (and (eq :ready (side2-buffer-text-state (buf id)))
       (equal (mock-text id) (side2-buffer-string (buf id)))
       (= (mock-buffer-rev *mock* id) (side2-buffer-revision (buf id)))))

(defun review-node () (find-id :review-view))
(defun view-rows () (coerce (mc::view-rows (review-node)) 'list))
(defun view-row (kind key)
  "The drawn row of KIND for 0-based line KEY, or for hunk KEY."
  (find-if (lambda (row)
             (and (eq kind (mc::vrow-kind row))
                  (if (integerp key) (eql key (mc::vrow-line row)) (eq key (mc::vrow-hunk row)))))
           (view-rows)))
(defun row-paint-of (row) (mc::row-paint (review-node) row))
(defun run-text (row kind) (second (find kind (getf (row-paint-of row) :runs) :key #'third)))
(defun mono-x (text end) (measure-text (subseq text 0 end) :font :mono))
(defun hunk-cells (hunk) (row-cells :review-hunks hunk))
(defun enabled-flags (&rest ids) (mapcar (lambda (id) (and (ui-enabled-p (find-id id)) t)) ids))
(defun chip-objects () (mapcar #'ui-object (ui-children (find-id :review-chips))))
(defun status-text () (ui-label-text (find-id :review-status)))

(defun click-tab (index)
  ;; A toast in the corner of the screen would rightly take the click.
  (dismiss-notification :all)
  (drop-stale-toast-boxes)
  (let ((tabs (find-id :tabs)))
    (pump 2)
    (at (+ (ui-x tabs) (* index (generix.ui::tab-width tabs)) 8) (+ (ui-y tabs) 8))
    (press 272 1) (press 272 0) (pump 3)))
(defun click-view-row (row &optional (button 272))
  (let ((scroll (find-id :review-scroll)))
    (drop-stale-toast-boxes)
    (pump 2)
    (at (+ (ui-x scroll) mc::*review-gutter* 40)
        (+ (ui-y (review-node)) 3 (* (position row (mc::view-rows (review-node))) mc::*review-row-height*) 8))
    (press button 1) (press button 0) (pump 2)))
(defun select-hunk (hunk)
  (click (row-for :review-hunks hunk))
  (pump 2)
  (assert (eq hunk (mc::review-hunk *app*))))
(defun run-sandbox-check (hunk)
  "Click TEST IN SANDBOX on HUNK. Values: its check and how many compositor
steps ran while the worker was busy."
  (select-hunk hunk)
  (click (find-id :test-hunk))
  (let ((check (gethash hunk (mc::checks *app*))) (steps 0)
        (deadline (+ (get-internal-real-time) (* 240 internal-time-units-per-second))))
    (assert (and check (mc::active-job *app*) (eq :running (mc::check-state check))) ()
            "The sandbox check did not start: ~A" (status-text))
    (loop while (mc::active-job *app*)
          do (pump) (incf steps) (sleep 0.005)
             (when (> (get-internal-real-time) deadline) (error "The sandbox never answered")))
    (pump 2)
    (values check steps)))

(defun reviewer-open-tests ()
  (check "The snapshot listed every buffer's proposals and read no buffer text"
    (and (= (length (side2-daemon-buffers (daemon))) (mock-counter *mock* +proposal-lists+))
         (zerop (mock-counter *mock* +buffer-gets+))
         (zerop (mock-counter *mock* +highlight-reads+))
         (zerop (mock-counter *mock* +buffer-opens+))
         (notany #'side2-buffer-octets (side2-daemon-buffers (daemon)))
         (notany #'side2-buffer-hunks (side2-daemon-buffers (daemon)))))
  (setf *geo* (mock-add-buffer *mock* "/home/dev/notes/geometry.lisp" *geometry*))
  (let ((proposal (propose *geo* 0 "tidy geometry" "(* 2 (+ w h))" "(+ w w h h)")))
    (propose *geo* proposal "tidy geometry" "(area w h)" "(area w)")
    (wait-until "the proposal and the buffer's path"
                (lambda () (and (buf *geo*) (= 2 (length (side2-buffer-hunks (buf *geo*))))
                                (plusp (length (side2-buffer-path (buf *geo*)))))))
    (let* ((buffer (buf *geo*)) (object (first (side2-buffer-proposals buffer)))
           (hunks (side2-proposal-hunks object)))
      (check "A ProposalsUpdated push for a buffer opened after the snapshot interns buffer, proposal and hunks"
        (and (equal "/home/dev/notes/geometry.lisp" (side2-buffer-path buffer))
             (typep object 'side2-proposal) (= proposal (side2-object-id object))
             (equal "tidy geometry" (side2-proposal-label object))
             (eq buffer (side2-proposal-buffer object))
             (every (lambda (hunk) (typep hunk 'side2-hunk)) hunks)
             (equal '(0 1) (mapcar #'side2-hunk-index hunks))
             (equal (list (cons proposal 0) (cons proposal 1)) (mapcar #'side2-object-id hunks))
             (every #'side2-hunk-open-p hunks)
             (eq buffer (side2-hunk-buffer (second hunks)))))
      (check "Until a buffer is reviewed its text stays in side2d: hunks are byte ranges only"
        (and (null (side2-buffer-text-state buffer)) (null (side2-buffer-octets buffer))
             (null (side2-hunk-preview (first hunks)))
             (zerop (mock-counter *mock* +buffer-gets+))))))
  (pump 2)
  (check "A Mission Control showing another tab watches nothing"
    (and (/= mc::*reviewer-tab* (ui-selected-index (find-id :tabs)))
         (null (mc::watched-buffers *app*))
         (not (generix.ui::split-collapsed-p (find-id :right)))))
  (click-tab 3)
  (wait-until "the buffer text and its highlights"
              (lambda () (and (in-sync-p *geo*) (side2-buffer-highlights (buf *geo*)))))
  (pump 3)
  (check "Mission Control has a Reviewer tab built from split, scroll, table, button and chip widgets"
    (and (= 3 (ui-selected-index (find-id :tabs)))
         (equal '("Agents" "Status" "Prompts" "Reviewer") (generix.ui::tab-titles (find-id :tabs)))
         (typep (find-id :reviewer) 'ui-split-pane)
         (typep (find-id :review-scroll) 'ui-scroll-view)
         (every (lambda (id) (typep (find-id id) 'ui-table))
                '(:review-buffers :review-hunks :review-notes))
         (equal '("ACCEPT HUNK" "REJECT HUNK" "TEST IN SANDBOX" "ACCEPT & RELOAD" "SEND TO AGENT")
                (mapcar (lambda (id) (ui-label-text (find-id id)))
                        '(:accept-hunk :reject-hunk :test-hunk :accept-reload :send-hunk)))
         (every (lambda (id) (typep (find-id id) 'ui-button))
                '(:accept-hunk :reject-hunk :test-hunk :accept-reload :send-hunk :send-target))
         (every (lambda (chip) (typep chip 'ui-presentation-chip))
                (ui-children (find-id :review-chips)))))
  (check "Opening the Reviewer reads the one selected buffer: text, highlights, diagnostics, annotations"
    (and (eq (buf *geo*) (mc::review-buffer *app*))
         (equal (list (buf *geo*)) (mc::watched-buffers *app*))
         (side2-buffer-watched-p (buf *geo*))
         (= 1 (mock-counter *mock* +buffer-gets+))
         (= 1 (mock-counter *mock* +highlight-reads+))
         (= 1 (mock-counter *mock* +diagnostic-reads+))
         (= 1 (mock-counter *mock* +annotation-reads+))
         (zerop (mock-counter *mock* +buffer-opens+))
         (equal *geometry* (side2-buffer-string (buf *geo*)))
         (= 10 (side2-buffer-line-count (buf *geo*)))
         (zerop (mock-counter *mock* +unexpected+))))
  (check "With no question open, the prompt card yields its room to the review"
    (and (null (side2-open-prompts)) (generix.ui::split-collapsed-p (find-id :right)))))

(defun utf8-tests ()
  (propose *geo* 0 "plain header" (string *rocket*) "(rocket)")
  (wait-hunks *geo* 3)
  (let* ((buffer (buf *geo*)) (octets (side2-buffer-octets buffer))
         (hunk (hunk-with *geo* "(area w)")) (line (side2-buffer-line-string buffer 9))
         (column (search "(area w h)" line)) (preview (side2-hunk-preview hunk)))
    (check "UTF-8: a hunk's byte offset maps to its line and character column"
      (multiple-value-bind (at-line at-column)
          (side2-buffer-byte-position buffer (side2-hunk-start hunk))
        (and (= 9 at-line) (= column at-column)
             ;; A 2-byte and a 3-byte character precede it on the line.
             (= (+ column 3) (- (side2-hunk-start hunk) (side2-buffer-line-bounds buffer 9)))
             (= (side2-hunk-start hunk) (side2-buffer-position-byte buffer 9 column))
             (= (side2-hunk-end hunk) (side2-buffer-position-byte buffer 9 (+ column 10)))
             (= 9 (side2-buffer-byte-line buffer (side2-hunk-end hunk))))))
    (check "UTF-8: a hunk preview marks exactly the characters it replaces and inserts"
      (destructuring-bind ((old from to)) (getf preview :old)
        (destructuring-bind ((new new-from new-to)) (getf preview :new)
          (and (= 9 (getf preview :first-line))
               (string= old line) (= from column)
               (string= "(area w h)" (subseq old from to))
               (string= "(area w)" (subseq new new-from new-to))
               (string= new (concatenate 'string (subseq line 0 column) "(area w)"
                                         (subseq line (+ column 10))))))))
    (let* ((rocket (hunk-with *geo* "(rocket)")) (start (side2-hunk-start rocket)))
      (check "UTF-8: a 4-byte character is one column, and offsets inside it are not boundaries"
        (multiple-value-bind (at-line at-column) (side2-buffer-byte-position buffer start)
          (and (= 4 (- (side2-hunk-end rocket) start))
               (zerop at-line)
               (= at-column (position *rocket* (side2-buffer-line-string buffer 0)))
               ;; lambda, arrow and i-diaeresis precede it: 1 + 2 + 1 extra bytes.
               (= start (+ at-column 4))
               (utf8-boundary-p octets start)
               (notany (lambda (inside) (utf8-boundary-p octets (+ start inside))) '(1 2 3))
               (= start (utf8-floor octets (+ start 3)))
               (= 1 (utf8-char-count octets start (side2-hunk-end rocket)))
               (destructuring-bind ((text from to)) (getf (side2-hunk-preview rocket) :old)
                 (and (= (1+ from) to) (char= *rocket* (char text from))))))))
    (check "UTF-8: the patched text a hunk would produce is exact"
      (multiple-value-bind (patched from to) (side2-hunk-patched-string hunk)
        (and (string= "(area w)" (subseq patched from to))
             (= (length patched) (- (length *geometry*) 2))
             (string= (subseq patched 0 from) (subseq *geometry* 0 from)))))
    (check "The buffer view shows each hunk of the selected proposal as old lines, then new lines"
      (and (eq (hunk-with *geo* "(+ w w h h)") (mc::review-hunk *app*))
           (equal '(:context :context :context :context :context :context :old :new
                    :context :context :old :new)
                  (mapcar #'mc::vrow-kind (view-rows)))
           (equal '(1 2 3 4 5 6 7 7 8 9 10 10) (mapcar #'mc::vrow-number (view-rows)))
           (eq hunk (mc::vrow-hunk (view-row :old 9)))
           (string= "  (+ w w h h))" (mc::vrow-text (view-row :new (mc::review-hunk *app*))))))
    (let ((old (view-row :old 9)) (new (view-row :new hunk)))
      (check "Diff marks sit under the replaced characters, measured through the multi-byte prefix"
        (and (equal (getf (row-paint-of old) :mark)
                    (cons (mono-x line column) (mono-x line (+ column 10))))
             (equal (getf (row-paint-of new) :mark)
                    (cons (mono-x line column) (mono-x (mc::vrow-text new) (+ column 8))))
             (< (mono-x line column) (* (utf8-length (subseq line 0 column)) (mono-x "M" 1)))))
      (check "Daemon highlight spans (byte ranges) colour the right characters"
        (and (string= (side2-buffer-line-string buffer 0) (run-text (view-row :context 0) :comment))
             (string= "defun" (run-text (view-row :context 1) :keyword))
             (string= "area" (run-text (view-row :context 1) :function))
             (string= (format nil "\"Area of a w~Ch rectangle.\"" (code-char #xD7))
                      (run-text (view-row :context 2) :string))
             (string= (format nil "\"~~D~C~~D ~C area ~~D\"" (code-char #xD7) (code-char #x2192))
                      (run-text old :string))
             (string= "2" (run-text (view-row :old 6) :number)))))
    (check "Buffer and hunk selectors list what is pending"
      (and (equal '("geometry.lisp   3 hunks") (row-cells :review-buffers buffer))
           (let ((cells (row-cells :review-buffers (first (side2-daemon-buffers (daemon))))))
             (and (eql 0 (search "session.lisp" (first cells)))
                  (null (search "hunk" (first cells)))))
           (equal '("7  tidy geometry #1") (hunk-cells (hunk-with *geo* "(+ w w h h)")))
           (equal '("10  tidy geometry #2") (hunk-cells hunk))
           (equal '("1  plain header #1") (hunk-cells (hunk-with *geo* "(rocket)")))
           (equal (list (hunk-with *geo* "(+ w w h h)") buffer) (chip-objects))
           (equal '(t t t nil) (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload))))
    (click-view-row (view-row :old 9))
    (check "Clicking a hunk's lines in the buffer view selects it"
      (and (eq hunk (mc::review-hunk *app*)) (eq hunk (ui-value (find-id :review-hunks)))
           (eq hunk (first (chip-objects)))))))

(defun annotation-tests ()
  (let* ((buffer (buf *geo*)) (hunk (hunk-with *geo* "(area w)"))
         (line (side2-buffer-line-string buffer 9)) (column (search "(area w h)" line)))
    ;; side2d reports 1-based lines and character columns.
    (mock-diagnose *mock* *geo* 10 (+ column 1) 10 (+ column 11) 1 "AREA wants two arguments")
    (mock-diagnose *mock* *geo* 4 3 4 10 2 "result may overflow a fixnum")
    (mock-annotate *mock* *geo* 6 "layout depends on this staying exact")
    (wait-until "diagnostics and the annotation"
                (lambda () (and (= 2 (length (side2-buffer-diagnostics buffer)))
                                (= 1 (length (side2-buffer-annotations buffer))))))
    (pump 2)
    (let ((problem (first (side2-buffer-diagnostics buffer)))
          (warning (second (side2-buffer-diagnostics buffer)))
          (note (first (side2-buffer-annotations buffer))))
      (check "BufferDiagnostics and AnnotationsUpdated pushes become interned objects"
        (and (typep problem 'side2-diagnostic) (typep note 'side2-annotation)
             (eq buffer (side2-diagnostic-buffer problem)) (eq buffer (side2-annotation-buffer note))
             (equal (list 10 (+ column 1) 10 (+ column 11) 1 "error" "AREA wants two arguments")
                    (list (side2-diagnostic-line problem) (side2-diagnostic-column problem)
                          (side2-diagnostic-end-line problem) (side2-diagnostic-end-column problem)
                          (side2-diagnostic-severity problem)
                          (side2-diagnostic-severity-label problem)
                          (side2-diagnostic-message problem)))
             (equal "warning" (side2-diagnostic-severity-label warning))
             (equal '(6 "layout depends on this staying exact")
                    (list (side2-annotation-line note) (side2-annotation-text note)))
             (equal (cons *geo* 6) (side2-object-id note))))
      (check "The Reviewer lists diagnostics and annotations beside the buffer"
        (and (equal (list (format nil "10:~D  error  AREA wants two arguments" (+ column 1)))
                    (row-cells :review-notes problem))
             (equal '("4:3  warning  result may overflow a fixnum")
                    (row-cells :review-notes warning))
             (equal '("6  note  layout depends on this staying exact")
                    (row-cells :review-notes note))))
      (check "Their lines carry a gutter marker, an underline at the reported columns and the message"
        (let ((error-row (row-paint-of (view-row :old 9))) (warning-row (row-paint-of (view-row :context 3)))
              (note-row (row-paint-of (view-row :context 5))))
          (and (eq :error (getf error-row :marker))
               (equal (list (list (mono-x line column) (mono-x line (+ column 10)) :error))
                      (getf error-row :underlines))
               (equal '((:error . "AREA wants two arguments")) (getf error-row :notes))
               (eq :warning (getf warning-row :marker))
               (equal (list (list (mono-x "  (* w h))" 2) (mono-x "  (* w h))" 9) :warning))
                      (getf warning-row :underlines))
               (eq :note (getf note-row :marker))
               (equal '((:note . "layout depends on this staying exact")) (getf note-row :notes))
               (null (getf (row-paint-of (view-row :context 4)) :marker)))))
      (mock-annotate *mock* *geo* 2 "area is hot: keep it inlineable")
      (wait-until "a second annotation"
                  (lambda () (= 2 (length (side2-buffer-annotations buffer)))))
      (check "Later pushes keep the identity of what did not change"
        (and (eq note (second (side2-buffer-annotations buffer)))
             (eq problem (first (side2-buffer-diagnostics buffer)))
             (equal '(2 6) (mapcar #'side2-annotation-line (side2-buffer-annotations buffer)))))
      (check "Typed commands and presentations exist for every review object"
        (and (find 'accept-hunk (find-commands-for-type 'side2-hunk) :key #'command-name)
             (find 'reject-hunk (find-commands-for-type 'side2-hunk) :key #'command-name)
             (find 'send-to-side2-agent (find-commands-for-type 'side2-agent) :key #'command-name)
             (every (lambda (type) (presentation-subtypep type 'presentation-object))
                    '(side2-proposal side2-hunk side2-diagnostic side2-annotation
                      mc::sandbox-check))
             (eq 'side2-hunk (present-object hunk))
             (search "tidy geometry #2" (nth-value 1 (present-object hunk)))
             (search "error 10:" (nth-value 1 (present-object problem)))
             (search "line 6" (nth-value 1 (present-object note)))))
      (click-view-row (view-row :context 3) 273)
      (pump 4)
      (let ((inspector (session-inspector-win *session*)))
        (check "Right-click on a marked line opens its diagnostic in the Object Inspector"
          (and (native-window-live-p inspector)
               (eq warning (apps:inspector-app-target (native-window-app inspector)))))
        (dolist (object (list buffer (side2-hunk-proposal hunk) hunk problem note))
          (invoke-command 'inspect-anything object)
          (pump 3))
        (check "inspect-object renders buffers under review, proposals, hunks, diagnostics and annotations"
          (and (eq note (apps:inspector-app-target (native-window-app inspector)))
               (zerop (session-fault-count *session*))))
        (window-close-request inspector (session-engine *session*)))
      (pump 4)
      (invoke-command 'open-side2-mission-control nil)
      (pump 4))))

(defun resolve-tests ()
  (let* ((buffer (buf *geo*)) (rocket (hunk-with *geo* "(rocket)"))
         (tidy (hunk-with *geo* "(+ w w h h)")) (broken (hunk-with *geo* "(area w)"))
         (broken-start (side2-hunk-start broken)) (gets (mock-counter *mock* +buffer-gets+)))
    (select-hunk rocket)
    (check "Selecting another proposal's hunk redraws the buffer with that proposal"
      (and (eq rocket (mc::vrow-hunk (view-row :old 0)))
           (string= ";; " (subseq (mc::vrow-text (view-row :new rocket)) 0 3))
           (search "(rocket) demo" (mc::vrow-text (view-row :new rocket)))
           (= 11 (length (view-rows)))))
    (click (find-id :reject-hunk))
    (wait-until "the rejection" (lambda () (eq :rejected (side2-hunk-status rocket))))
    (pump 2)
    (check "REJECT HUNK round trip: side2d drops the hunk and the buffer is untouched"
      (and (= 1 (mock-counter *mock* +resolves+)) (= 1 (mock-counter *mock* +rejects+))
           (zerop (mock-counter *mock* +accepts+))
           (equal *geometry* (mock-text *geo*)) (= 1 (mock-buffer-rev *mock* *geo*))
           (in-sync-p *geo*) (not (side2-buffer-dirty-p buffer))
           (equal (list tidy broken) (side2-buffer-hunks buffer))
           (= 1 (length (side2-buffer-proposals buffer)))
           (null (row-for :review-hunks rocket))
           (eq tidy (mc::review-hunk *app*))))
    (check "A resolved hunk cannot be resolved again"
      (multiple-value-bind (sent problem) (invoke-command 'accept-hunk rocket)
        (and (null sent) (search "no longer pending" problem)
             (= 1 (mock-counter *mock* +resolves+)))))
    (click (find-id :accept-hunk))
    (wait-until "the acceptance" (lambda () (eq :accepted (side2-hunk-status tidy))))
    (pump 2)
    (let ((accepted (mock-text *geo*)))
      (check "ACCEPT HUNK round trip: side2d applies the edit and leaves the buffer modified"
        (and (= 2 (mock-counter *mock* +resolves+)) (= 1 (mock-counter *mock* +accepts+))
             (search "  (+ w w h h))" accepted) (null (search "(* 2 (+ w h))" accepted))
             (= 2 (mock-buffer-rev *mock* *geo*))
             (side2-buffer-dirty-p buffer)
             (equal '("geometry.lisp *   1 hunk") (row-cells :review-buffers buffer))))
      (check "The BufferUpdated delta is applied in place: no second read of the buffer"
        (and (in-sync-p *geo*) (= gets (mock-counter *mock* +buffer-gets+))
             (string= "  (+ w w h h))" (side2-buffer-line-string buffer 6))))
      (check "The hunk behind the edit moves with it and stays aligned"
        (and (equal (list broken) (side2-buffer-hunks buffer))
             (= (- broken-start 2) (side2-hunk-start broken))
             (destructuring-bind ((old from to)) (getf (side2-hunk-preview broken) :old)
               (string= "(area w h)" (subseq old from to)))
             (eq broken (mc::review-hunk *app*))
             (equal '(:context :context :context :context :context :context :context
                      :context :context :old :new)
                    (mapcar #'mc::vrow-kind (view-rows))))))
    (wait-until "highlights for the new revision"
                (lambda () (and (>= (mock-counter *mock* +highlight-reads+) 2)
                                (side2-buffer-highlights buffer))))
    (check "Highlights are read again once the edit settles, for the new revision"
      (and (= 2 (generix.side2::side2-buffer-highlight-revision buffer))
           (null (run-text (view-row :context 6) :number))
           (string= "  (+ w w h h))" (run-text (view-row :context 6) nil))
           (string= "perimeter" (run-text (view-row :context 5) :function))))
    ;; Someone edits the buffer in the side2 window while the review is open.
    (mock-edit-text *mock* *geo* 0 0 (format nil ";; reviewed~%"))
    (wait-until "the outside edit" (lambda () (= 3 (side2-buffer-revision buffer))))
    (pump 2)
    (check "An edit made in side2 while reviewing shifts text, line numbers and hunks together"
      (and (in-sync-p *geo*) (= gets (mock-counter *mock* +buffer-gets+))
           (= 11 (side2-buffer-line-count buffer))
           (= 10 (getf (side2-hunk-preview broken) :first-line))
           (equal '("11  tidy geometry #2") (hunk-cells broken))
           (string= ";; reviewed" (side2-buffer-line-string buffer 0))))))

(defun paste-tests ()
  (let* ((hunk (hunk-with *geo* "(area w)")) (first-target (mc::review-target *app*)))
    (click (find-id :send-target))
    (pump 2)
    (let ((target (mc::review-target *app*)))
      (check "The send target cycles through the agents that can take a note"
        (and (typep first-target 'side2-agent) (typep target 'side2-agent)
             (not (eq target first-target))
             (member target (mc::review-agents))
             (string= (format nil "TO: ~A" (side2-agent-name target))
                      (ui-label-text (find-id :send-target)))))
      (setf (ui-value (find-id :review-comment)) "AREA takes two arguments")
      (select-hunk hunk)
      (click (find-id :send-hunk))
      (wait-until "the paste" (lambda () (= 1 (mock-counter *mock* +pastes+))))
      (pump 2)
      (let ((paste (mock-last-paste))
            (old (format nil "- ~A" (side2-buffer-line-string (side2-hunk-buffer hunk) 10))))
        (check "SEND TO AGENT pastes the hunk, with context, into the chosen agent's terminal"
          (and (= (side2-object-id target) (mock-counter *mock* +last-paste-session+))
               (search "/home/dev/notes/geometry.lisp" paste)
               (search "tidy geometry #2" paste)
               (search "Reviewer: AREA takes two arguments" paste)
               (search "At line 11:" paste)
               ;; The multi-byte line arrives intact.
               (search old paste)
               (search "(area w)))" paste)
               (string= "" (ui-value (find-id :review-comment)))
               (search "not submitted" (status-text))))
        (check "The paste is one TerminalPaste: nothing was resolved, attached or resized"
          (and (= 2 (mock-counter *mock* +resolves+))
               (zerop (mock-counter *mock* +unexpected+)))))
      (check "Empty notes and exited terminals are refused before anything is sent"
        (and (null (invoke-command 'send-to-side2-agent target "   "))
             (progn (mock-terminal-status *mock* (side2-object-id target) 0 0 0 1)
                    (wait-until "the terminal to exit"
                                (lambda () (not (side2-terminal-alive-p
                                                 (side2-agent-terminal target)))))
                    (null (invoke-command 'send-to-side2-agent target "still there?")))
             (progn (mock-terminal-status *mock* (side2-object-id target) 0 0 1 -1)
                    (wait-until "the terminal to return"
                                (lambda () (side2-terminal-alive-p (side2-agent-terminal target))))
                    t)
             (= 1 (mock-counter *mock* +pastes+)))))))

(defun live-symbol-p (name)
  (let ((symbol (find-symbol name "COMMON-LISP-USER"))) (and symbol (fboundp symbol) t)))

(defun sandbox-tests ()
  (let* ((buffer (buf *geo*)) (broken (hunk-with *geo* "(area w)"))
         (before (mock-text *geo*)) (revision (mock-buffer-rev *mock* *geo*))
         (resolves (mock-counter *mock* +resolves+)))
    (multiple-value-bind (check steps) (run-sandbox-check broken)
      (check (format nil "TEST IN SANDBOX is nonblocking: the compositor stepped ~D times while the worker compiled" steps)
        (plusp steps))
      (check "A broken .lisp hunk FAILS in the sandbox, with the compiler's reason"
        (and (eq :fail (mc::check-state check)) (eq :bare (mc::check-mode check))
             (search "AREA is called with one argument" (mc::check-summary check))
             (equal '("11  FAIL  tidy geometry #2") (hunk-cells broken))
             (equal (list check broken buffer) (chip-objects))
             (search "FAIL" (nth-value 1 (present-object check)))
             (search "FAIL" (status-text))
             (equal '(t t t nil) (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload)))))
    (propose *geo* 0 "document units" "rectangle.\"" (format nil "rectangle, in cells~C.\"" (code-char #xB2)))
    (wait-hunks *geo* 2)
    (let ((documented (hunk-with *geo* (format nil "rectangle, in cells~C.\"" (code-char #xB2)))))
      (multiple-value-bind (check steps) (run-sandbox-check documented)
        (declare (ignore steps))
        (check "A valid .lisp hunk PASSES in the sandbox"
          (and (eq :pass (mc::check-state check))
               (search "3 forms compiled and loaded" (mc::check-summary check))
               (equal '("4  PASS  document units #1") (hunk-cells documented))
               (equal '("11  FAIL  tidy geometry #2") (hunk-cells broken))
               (eq check (first (chip-objects)))
               (search "PASS" (nth-value 1 (present-object check)))))
        (check "A file outside the running Generix can be verified but not reloaded here"
          (equal '(t t t nil) (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload)))
        (invoke-command 'inspect-anything check)
        (pump 3)
        (check "A sandbox check is a presentation: it inspects without a fault"
          (and (eq check (apps:inspector-app-target
                          (native-window-app (session-inspector-win *session*))))
               (zerop (session-fault-count *session*))))
        (window-close-request (session-inspector-win *session*) (session-engine *session*))
        (pump 4)
        (invoke-command 'open-side2-mission-control nil)
        (pump 4))
      (check "Sandbox checks touched neither side2d's buffer, nor the disk, nor this image"
        (and (equal before (mock-text *geo*)) (= revision (mock-buffer-rev *mock* *geo*))
             (= resolves (mock-counter *mock* +resolves+))
             (in-sync-p *geo*)
             (not (probe-file "/home/dev/notes/geometry.lisp"))
             (notany #'live-symbol-p '("AREA" "PERIMETER" "DESCRIBE-RECT"))
             (null (mc::active-job *app*))))
      (propose *geo* 0 "trim" "(* w h))" "(* w h)")
      (wait-hunks *geo* 3)
      (let ((check (run-sandbox-check (hunk-with *geo* "(* w h)"))))
        (check "A hunk that unbalances the file FAILS at the form it breaks"
          (and (eq :fail (mc::check-state check))
               (search "never closed" (mc::check-summary check))
               (search "line 3" (mc::check-summary check)))))
      ;; The buffer moves on: a verdict describes one revision only.
      (mock-edit-text *mock* *geo* 0 0 (format nil ";; again~%"))
      (wait-until "the edit" (lambda () (= (1+ revision) (side2-buffer-revision buffer))))
      (pump 2)
      (check "A verdict expires when the buffer changes under it"
        (and (null (mc::current-check *app* documented))
             (equal '("5  document units #1") (hunk-cells documented))
             (equal '("12  tidy geometry #2") (hunk-cells broken))))
      ;; Leave one verified hunk on screen for the idle gate and the reload.
      (select-hunk (hunk-with *geo* "(* w h)"))
      (click (find-id :reject-hunk))
      (wait-hunks *geo* 2)
      (let ((check (run-sandbox-check documented)))
        (check "Re-running the check verifies the new revision"
          (and (eq :pass (mc::check-state check)) (eq check (mc::current-check *app* documented))
               (equal '("5  PASS  document units #1") (hunk-cells documented))))))))

;;; ACCEPT & RELOAD on Generix's own source. The buffer holds this checkout's
;;; lisp/side2-ui.lisp, in the mock's memory; the file itself is only read.
(defvar *ui-source-path* (namestring (truename "apps/side2/side2-ui.lisp")))
(defvar *ui* nil "Buffer id of the side2-ui.lisp buffer in the mock.")
(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))
(defun connecting-label ()
  (let ((endpoint (make-instance 'side2-endpoint :name "probe" :socket-path "/nonexistent")))
    (setf (endpoint-state endpoint) :connecting)
    (mc::link-text endpoint)))

(defun accept-reload-tests ()
  (let* ((disk (file-octets *ui-source-path*))
         (source (sb-ext:octets-to-string disk :external-format :utf-8)))
    (setf *ui* (mock-add-buffer *mock* *ui-source-path* source))
    (propose *ui* 0 "clearer link label" "(:connecting \"CONNECTING\")"
             "(:connecting \"DIALING SIDE2D\")")
    (wait-hunks *ui* 1)
    (click (row-for :review-buffers (buf *ui*)))
    (wait-until "Generix's own source in the Reviewer" (lambda () (in-sync-p *ui*)))
    (pump 3)
    (let* ((buffer (buf *ui*)) (hunk (first (side2-buffer-hunks buffer)))
           (line (getf (side2-hunk-preview hunk) :first-line)))
      (check "Choosing another buffer moves the watch: the previous buffer's text is dropped"
        (and (eq buffer (mc::review-buffer *app*))
             (equal (list buffer) (mc::watched-buffers *app*))
             (not (side2-buffer-watched-p (buf *geo*)))
             (null (side2-buffer-octets (buf *geo*)))
             (= 2 (length (side2-buffer-hunks (buf *geo*))))
             (equal source (side2-buffer-string buffer))))
      (check "The view scrolled to the hunk in a file of over a thousand lines"
        (and (> (side2-buffer-line-count buffer) 1000)
             (string= "      (:connecting \"CONNECTING\")" (side2-buffer-line-string buffer line))
             (< 0 (ui-scroll-y (find-id :review-scroll))
                (* (1+ line) mc::*review-row-height*))))
      (check "ACCEPT & RELOAD is offered only after a sandbox PASS"
        (equal '(t t t nil) (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload)))
      (multiple-value-bind (check steps) (run-sandbox-check hunk)
        (check (format nil "A hunk to Generix's own source PASSES in a second Generix image (~D compositor steps meanwhile)" steps)
          (and (eq :pass (mc::check-state check)) (eq :generix (mc::check-mode check))
               (search "forms compiled and loaded" (mc::check-summary check))
               (equal '(t t t t) (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload))))
        (check "Verification changed nothing: same file bytes, same live definition, same buffer"
          (and (equalp disk (file-octets *ui-source-path*))
               (string= "CONNECTING" (connecting-label))
               (equal source (mock-text *ui*))
               (zerop (mock-counter *mock* +buffer-opens+))))
        (let ((accepts (mock-counter *mock* +accepts+)))
          (click (find-id :accept-reload))
          (wait-until "the accepted hunk to load"
                      (lambda () (member (mc::check-reload check) '(:done :failed :skipped)))
                      60)
          (pump 3)
          (check "ACCEPT & RELOAD accepts the hunk in side2d and loads the changed form here"
            (and (eq :done (mc::check-reload check))
                 (= (1+ accepts) (mock-counter *mock* +accepts+))
                 (string= "DIALING SIDE2D" (connecting-label))
                 (search "(:connecting \"DIALING SIDE2D\")" (mock-text *ui*))
                 (equal (mc::check-patched check) (mock-text *ui*))
                 (in-sync-p *ui*) (side2-buffer-dirty-p buffer)
                 (null (side2-buffer-hunks buffer))
                 (equal (list check buffer) (chip-objects))
                 (search "RELOADED" (nth-value 1 (present-object check)))
                 (search "1 form loaded" (status-text))))
          (check "Nothing was written: the file on disk still has the old text"
            (equalp disk (file-octets *ui-source-path*))))))
    ;; Back to the geometry buffer for the idle gate.
    (click (row-for :review-buffers (buf *geo*)))
    (wait-until "the geometry buffer again"
                (lambda () (and (in-sync-p *geo*) (side2-buffer-highlights (buf *geo*)))))
    (let ((check (run-sandbox-check
                  (hunk-with *geo* (format nil "rectangle, in cells~C.\"" (code-char #xB2))))))
      (assert (eq :pass (mc::check-state check))))
    (wait-until "the pipeline to settle" (lambda () (null (mc::active-job *app*))))
    (sleep 0.4)
    (pump 16)))

(defun open-buffer-tests ()
  (let ((opened :pending) (buffers (length (side2-daemon-buffers (daemon)))))
    (check "Opening a file in side2d is a typed command of its own, and needs an absolute path"
      (and (find 'open-side2-buffer (find-commands-for-type 'side2-endpoint) :key #'command-name)
           (null (invoke-command 'open-side2-buffer *endpoint* "notes/relative.lisp"))
           (zerop (mock-counter *mock* +buffer-opens+))))
    (side2-open-buffer *endpoint* "/home/dev/notes/scratch.lisp"
                       (lambda (buffer problem) (setf opened (list buffer problem))))
    (wait-until "the BufferOpen reply" (lambda () (listp opened)))
    (wait-until "the new buffer in the listing"
                (lambda () (= (1+ buffers) (length (side2-daemon-buffers (daemon))))))
    (pump 2)
    (destructuring-bind (buffer problem) opened
      (check "BufferOpen's snapshot reply interns the buffer; its text is not held until reviewed"
        (and (typep buffer 'side2-buffer) (null problem)
             (equal "/home/dev/notes/scratch.lisp" (side2-buffer-path buffer))
             (= 1 (mock-counter *mock* +buffer-opens+))
             (null (side2-buffer-octets buffer)) (not (side2-buffer-watched-p buffer))
             (member buffer (side2-daemon-buffers (daemon)))
             (equal '("scratch.lisp") (row-cells :review-buffers buffer))
             (not (probe-file "/home/dev/notes/scratch.lisp")))))
    (sleep 0.4)
    (pump 16)))

(defun reviewer-reload-tests (buffer hunk check)
  (check "After the reload the Reviewer shows the same buffer, hunk and verdict"
    (and (= 3 (ui-selected-index (find-id :tabs)))
         (eq buffer (mc::review-buffer *app*)) (eq buffer (buf *geo*))
         (eq hunk (mc::review-hunk *app*))
         (eq check (mc::current-check *app* hunk)) (eq :pass (mc::check-state check))
         (in-sync-p *geo*) (side2-buffer-watched-p buffer)
         (equal '("5  PASS  document units #1") (hunk-cells hunk))))
  (check "Reloading the source restored the definition ACCEPT & RELOAD had replaced"
    (string= "CONNECTING" (connecting-label)))
  (mock-edit-text *mock* *geo* 0 0 (format nil ";; after reload~%"))
  (wait-until "an edit after reload"
              (lambda () (string= ";; after reload" (side2-buffer-line-string buffer 0))))
  (pump 2)
  (check "The watch survived: edits still reach the reloaded view, and the old verdict expired"
    (and (in-sync-p *geo*) (null (mc::current-check *app* hunk))
         (equal '("6  document units #1") (hunk-cells hunk))
         (= (1+ (side2-buffer-line-count buffer)) (length (view-rows)))))
  ;; A Mission Control built before the Reviewer existed gains the tab on refresh.
  (let ((old (find-id :reviewer)))
    (ui-detach old)
    (remhash :reviewer (mc::widgets *app*))
    (setf (ui-selected-index (find-id :tabs)) 0)
    (pump 2)
    (check "An older Mission Control instance gains the Reviewer tab after a hot reload"
      (and (not (eq old (find-id :reviewer))) (typep (find-id :reviewer) 'ui-split-pane)
           (= 4 (length (ui-children (find-id :tabs))))))
    (click-tab 3)
    (wait-until "the rebuilt Reviewer" (lambda () (in-sync-p *geo*)))
    (pump 3)
    (check "The rebuilt tab reviews the same buffer"
      (and (eq buffer (mc::review-buffer *app*))
           (= (1+ (side2-buffer-line-count buffer)) (length (view-rows)))))
    (let ((check (run-sandbox-check hunk)))
      (check "The sandbox still answers after the reload"
        (eq :pass (mc::check-state check)))))
  (sleep 0.4)
  (pump 16))

(defun reload-tests ()
  (let* ((handle (generix.side2::endpoint-handle *endpoint*))
         (hellos (mock-counter *mock* +hellos+)) (daemon (daemon)) (claude (agent 1))
         (sash (ui-sash-position (find-id :outer)))
         (buffer (buf *geo*)) (hunk (mc::review-hunk *app*))
         (verdict (mc::current-check *app* hunk)))
    (check "reload-generix succeeds with a live side2d link and Mission Control open"
      ;; reload-generix re-applies ~/.config/generix/config.lisp. HOME points at
      ;; this suite's empty directory meanwhile, so the layout and fonts of
      ;; whoever runs the suite neither reach it nor decide its result.
      (let ((home (sb-posix:getenv "HOME")))
        (sb-posix:setenv "HOME" *directory* 1)
        (unwind-protect (invoke-command 'reload-generix nil)
          (if home (sb-posix:setenv "HOME" home 1) (sb-posix:unsetenv "HOME")))))
    ;; Re-evaluate both side2 files in place, as an edited hot reload would.
    (let ((*error-output* (make-broadcast-stream)))
      (load "apps/side2/side2-client.lisp")
      (load "apps/side2/side2-ui.lisp"))
    ;; Collect the compiler's garbage now. The first full GC after compiling
    ;; leaves one deferred allocation (it appears with no stepping at all),
    ;; which must not be charged to the idle gate that follows.
    (sb-ext:gc :full t)
    (pump 64)
    (check "Reload keeps the endpoint, its shim connection, interned objects and the window"
      (and (equal (list *endpoint*) (side2-endpoints))
           (sb-sys:sap= handle (generix.side2::endpoint-handle *endpoint*))
           (eq daemon (daemon)) (eq claude (agent 1))
           (connected-and-synced-p)
           (= hellos (mock-counter *mock* +hellos+))
           (= 1 (mock-live-clients *mock*))
           (eq *win* (session-side2-win *session*)) (native-window-live-p *win*)
           (eql sash (ui-sash-position (find-id :outer)))))
    (mock-set-agent *mock* 2 +working+ "codex" "Running tests after reload" "hook")
    (wait-until "a push after reload" (lambda () (eq :working (side2-agent-state (agent 2)))))
    (pump 2)
    (check "Events still reach the reloaded model and the retained widgets"
      (equal '("codex #2" "WORKING" "Running tests after reload") (row-cells :agents (agent 2))))
    (let ((prompt (open-prompt 2 "Still answering after reload?" '("Yes" "No"))))
      (click (find-id '(:option 0)))
      (wait-until "an answer after reload" (lambda () (null (side2-open-prompts))))
      (check "The reloaded prompt card still answers"
        (and (equal "answered" (side2-prompt-status prompt)) (toast "codex #2 asks"))))
    (pump 4)
    (reviewer-reload-tests buffer hunk verdict)))

(defun close-tests ()
  (let ((app *app*) (buffer (buf *geo*)))
    (window-close-request *win* (session-engine *session*))
    (pump 4)
    (check "Closing Mission Control clears the session singleton and keeps the link"
      (and (null (session-side2-win *session*)) (connected-and-synced-p)
           (= 1 (mock-live-clients *mock*))))
    (check "Closing it also ends the review: no watch, no held text, no sandbox worker"
      (and (not (side2-buffer-watched-p buffer)) (null (side2-buffer-octets buffer))
           (null (mc::watched-buffers app)) (null (mc::evaluators app))
           (null (mc::active-job app))
           ;; Pending hunks are still known, as byte ranges.
           (= 2 (length (side2-buffer-hunks buffer))))))
  (dismiss-notification :all)
  (mock-set-agent *mock* 3 +blocked+ "aider" "Merge conflict" "hook")
  (wait-until "an update with the window closed"
              (lambda () (eq :blocked (side2-agent-state (agent 3)))))
  (pump 2)
  (check "With the window closed the instrument and toasts still follow the agents"
    (and (toast "aider #3 is blocked") (= (blocked-led) (painted #xF25567FF))))
  (setf *win* (invoke-command 'open-side2-mission-control nil)
        *app* (native-window-app *win*))
  (pump 4)
  (check "A reopened Mission Control shows the current model"
    (equal '("aider #3" "BLOCKED" "Merge conflict") (row-cells :agents (agent 3))))
  (check "Across every scenario side2d saw only reads, prompt answers, hunk resolves, one paste and one open"
    (and (zerop (mock-counter *mock* +unexpected+))
         (= 1 (mock-counter *mock* +buffer-opens+))
         (= 1 (mock-counter *mock* +pastes+))
         (= (mock-counter *mock* +resolves+)
            (+ (mock-counter *mock* +accepts+) (mock-counter *mock* +rejects+)))))
  (side2-disconnect-all)
  (wait-until "the mock to see us leave" (lambda () (zerop (mock-live-clients *mock*))))
  (pump 2)
  (check "side2-disconnect-all closes the link; the UI and instrument fall back cleanly"
    (and (null (side2-endpoints)) (null (side2-poll))
         (equal "No side2d endpoint" (ui-label-text (find-id :link)))
         (null (ui-children (find-id :tree)))
         (eq :none (nth-value 4 (side2-agent-summary))))))

;;; ---------------------------------------------------------------------------
;;; Screenshot (headless wlroots)
;;; ---------------------------------------------------------------------------

(defun save-capture (png)
  "Write what the headless output shows to PNG."
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend *session*) (engine-output-id (session-engine *session*)))
    (assert (and rgba (= (* 4 w h) (length rgba))))
    (let ((raw (format nil "~A.rgba" png)))
      (unwind-protect
           (progn
             (with-open-file (out raw :direction :output :if-exists :supersede
                                      :element-type '(unsigned-byte 8))
               (write-sequence rgba out))
             (uiop:run-program
              (list "python3" "-c"
                    "import pathlib, struct, sys, zlib
w, h = map(int, sys.argv[1:3])
raw = pathlib.Path(sys.argv[3]).read_bytes()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data))
rows = b''.join(bytes(1) + raw[i:i+w*4] for i in range(0, len(raw), w*4))
png = bytes.fromhex('89504e470d0a1a0a') + chunk(b'IHDR', struct.pack('>IIBBBBB', w,h,8,6,0,0,0)) + chunk(b'IDAT', zlib.compress(rows)) + chunk(b'IEND', b'')
pathlib.Path(sys.argv[4]).write_bytes(png)"
                    (princ-to-string w) (princ-to-string h) raw png)))
        (delete-file raw)))))

(defun capture-demo ()
  (setf *mock* (mock-start (socket-path "side2d") (getf (side2-protocol-info) :revision) 9001)
        *endpoint* (side2-connect :socket-path (socket-path "side2d")
                                  :backoff-min-ms 20 :backoff-max-ms 200))
  (wait-until "the first snapshot" #'connected-and-synced-p)
  (setf *win* (invoke-command 'open-side2-mission-control nil)
        *app* (native-window-app *win*))
  (pump 4)
  (mock-set-agent *mock* 2 +blocked+ "codex" "Needs approval to run make test-all" "hook")
  (mock-edit-buffer *mock* 1 1)
  (wait-until "the blocked agent" (lambda () (eq :blocked (side2-agent-state (agent 2)))))
  (open-prompt 1 "Apply the session.lisp migration and re-run the 0 B idle gate?"
               '("Apply and run the gate" "Show me the diff first" "Skip for now"))
  (mock-set-agent *mock* 1 +blocked+ "claude" "Waiting for your answer" "prompt")
  (wait-until "the asking agent" (lambda () (eq :blocked (side2-agent-state (agent 1)))))
  (loop repeat 8 do (pump) (sleep .02))
  (save-capture "build/side2-mission-control.png")
  (check "Captured headless wlroots Mission Control to build/side2-mission-control.png"
    (with-open-file (in "build/side2-mission-control.png" :element-type '(unsigned-byte 8))
      (> (file-length in) 4096)))
  (capture-reviewer-demo)
  (side2-disconnect-all))

(defun capture-reviewer-demo ()
  "The Reviewer on this checkout's own lisp/side2-ui.lisp, held in the mock: two
hunks, one that a second Generix image accepts and one it refuses."
  (let ((prompt (first (side2-open-prompts))))
    (when prompt
      (invoke-command 'side2-cancel-prompt prompt)
      (wait-until "the demo prompt to close" (lambda () (null (side2-open-prompts))))))
  (setf *ui* (mock-add-buffer *mock* *ui-source-path*
                              (sb-ext:octets-to-string (file-octets *ui-source-path*)
                                                       :external-format :utf-8)))
  (let ((proposal (propose *ui* 0 "clearer link labels" "(:connecting \"CONNECTING\")"
                           "(:connecting \"DIALING SIDE2D\")")))
    (propose *ui* proposal "clearer link labels" "(:disconnected \"OFFLINE, reconnecting\")"
             "(:disconnected (offline-label endpoint))"))
  (wait-hunks *ui* 2)
  (setf (ui-selected-index (find-id :tabs)) mc::*reviewer-tab*)
  (wait-until "Generix's own source in the Reviewer"
              (lambda () (and (in-sync-p *ui*) (side2-buffer-highlights (buf *ui*)))))
  (let* ((buffer (buf *ui*))
         (good (hunk-with *ui* "(:connecting \"DIALING SIDE2D\")"))
         (bad (hunk-with *ui* "(:disconnected (offline-label endpoint))"))
         (line (1+ (getf (side2-hunk-preview good) :first-line))))
    (mock-diagnose *mock* *ui* (- line 4) 6 (- line 4) 11 2
                   "ECASE signals an error for any state not listed here")
    (mock-diagnose *mock* *ui* (+ line 3) 21 (+ line 3) 34 3
                   "shown in the Mission Control toolbar")
    (mock-annotate *mock* *ui* (- line 5) "claude: only the two reconnect labels change")
    (wait-until "diagnostics and the annotation"
                (lambda () (and (= 2 (length (side2-buffer-diagnostics buffer)))
                                (= 1 (length (side2-buffer-annotations buffer))))))
    (flet ((verdict (hunk)
             (mc::select-review-hunk *app* hunk t)
             (mc::review-act *app* :test)
             (wait-until "the sandbox verdict" (lambda () (null (mc::active-job *app*))) 240)
             (pump 2)
             (mc::current-check *app* hunk)))
      (let ((refused (verdict bad)) (accepted (verdict good)))
        (check "For the screenshot a second Generix image refuses one hunk and accepts the other"
          (and (eq :fail (mc::check-state refused)) (eq :generix (mc::check-mode refused))
               (search "OFFLINE-LABEL" (mc::check-summary refused))
               (eq :pass (mc::check-state accepted))
               (equal '(t t t t)
                      (enabled-flags :accept-hunk :reject-hunk :test-hunk :accept-reload))
               (search "FAIL" (first (hunk-cells bad))) (search "PASS" (first (hunk-cells good)))))))
    (setf (ui-value (find-id :review-comment)) "offline-label is not defined anywhere"))
  (dismiss-notification :all)
  (loop repeat 12 do (pump) (sleep .02))
  (save-capture "build/side2-reviewer.png")
  (check "Captured the Reviewer with hunks, diagnostics and sandbox verdicts to build/side2-reviewer.png"
    (with-open-file (in "build/side2-reviewer.png" :element-type '(unsigned-byte 8))
      (> (file-length in) 4096))))

;;; ---------------------------------------------------------------------------

(defun cleanup ()
  (ignore-errors (side2-disconnect-all))
  (when *mock* (ignore-errors (mock-stop *mock*)) (setf *mock* nil))
  (dolist (file (directory (format nil "~A/*.*" *directory*))) (ignore-errors (delete-file file)))
  (ignore-errors (sb-posix:rmdir *directory*)))

(cond
  ((not (and (probe-file "build/libgenerix_side2.so") (probe-file "build/libgenerix_side2_mock.so")))
   ;; Hosts without a side2 checkout build no shim. Generix must still run.
   (unwind-protect
        (let ((endpoint (side2-connect :socket-path (socket-path "absent"))))
          (check "Without the shim, connecting reports :unavailable and polling stays inert"
            (and (eq :unavailable (endpoint-state endpoint))
                 (plusp (length (endpoint-message endpoint)))
                 (null (side2-poll))))
          (side2-disconnect endpoint))
     (cleanup))
   (format t "~&[SKIP] side2 shim not built on this host; mock-daemon tests skipped~%"))
  (t
   (unwind-protect
        (let ((capture (uiop:getenvp "GENERIX_SIDE2_CAPTURE")))
          (unless capture (absence-tests))
          (sb-alien:load-shared-object (namestring (truename "build/libgenerix_side2_mock.so"))
                                       :dont-save t)
          (unless capture (wire-tests))
          (let* ((*real-output* capture)
                 (*session* (make-workspace-session
                             :library (if capture "build/libhal_wlroots.so" "build/libhal_mock.so")
                             :headless-p t :nested-p nil :width 1280 :height 800
                             :launch-listener-p nil :launch-inspector-p nil)))
            (unwind-protect
                 (progn
                   (pump 4)
                   (if capture
                       (capture-demo)
                       (progn
                         (connect-tests) (front-panel-tests) (mission-control-tests)
                         (agent-update-tests) (prompt-tests) (presentation-tests)
                         (noise-tests)
                         (idle-allocation-test "Quiet connected side2d with Mission Control open")
                         (overflow-tests) (reconnect-tests) (version-tests)
                         (reviewer-open-tests) (utf8-tests) (annotation-tests)
                         (resolve-tests) (paste-tests) (sandbox-tests)
                         (accept-reload-tests) (open-buffer-tests)
                         (idle-allocation-test
                          "Reviewer open on a hunk with diagnostics and a sandbox verdict")
                         (reload-tests)
                         (idle-allocation-test
                          "After reload-generix, still connected, Reviewer still open")
                         (close-tests))))
              (destroy-desktop-session *session*))))
     (cleanup))))
(format t "~&Side2 client: ~D passed, 0 failed~%" *passed*)
