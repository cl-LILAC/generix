;;;; Run via make test-side2. The screenshot runs in a separate wlroots process.
;;;;
;;;; Every connection here goes to a mock side2d on a private temporary socket.
;;;; Nothing in this file may reach the user's running side2d.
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

(defconstant +hellos+ 0)
(defconstant +workspace-gets+ 2)
(defconstant +agent-lists+ 3)
(defconstant +prompt-reads+ 4)
(defconstant +prompt-answers+ 5)
(defconstant +unexpected+ 6)
(defconstant +last-answer-option+ 8)
(defconstant +terminal-lists+ 9)
(defconstant +hello-version+ 11)
(defconstant +idle+ 1)
(defconstant +working+ 2)
(defconstant +blocked+ 3)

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
(defun click (node &optional (button 272))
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
    ("terminal-status-update" "00000019005700000000000000000000000000000007010001FFFFFFFF")))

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
  (flet ((refused (name welcome-version)
           (let* ((path (socket-path name))
                  (mock (mock-start path welcome-version 77))
                  (endpoint (side2-connect :socket-path path :name name
                                           :backoff-min-ms 20 :backoff-max-ms 200)))
             (wait-until "the version check"
                         (lambda () (eq :version-mismatch (endpoint-state endpoint))))
             (sleep 0.5)
             (pump 2)
             (multiple-value-prog1
                 (values (endpoint-message endpoint)
                         (and (null (endpoint-daemon endpoint))
                              (plusp (mock-counter mock +hellos+))
                              (zerop (mock-counter mock +workspace-gets+))
                              (zerop (mock-counter mock +agent-lists+))
                              (zerop (mock-counter mock +prompt-reads+))
                              (zerop (mock-counter mock +unexpected+))))
               (side2-disconnect endpoint)
               (mock-stop mock)))))
    (multiple-value-bind (message silent) (refused "newer" (1+ *revision*))
      (check "A newer side2d is refused at Welcome, with nothing requested from it"
        (and silent (search (format nil "revision ~D" (1+ *revision*)) message)
             (search "rebuild libgenerix_side2.so" message))))
    (check "The mismatch surfaces as exactly one critical toast"
      (let ((notes (remove "side2d protocol mismatch" (list-notifications)
                           :key #'notification-summary :test-not #'string=)))
        (and (= 1 (length notes)) (eq :critical (notification-urgency (first notes))))))
    (multiple-value-bind (message silent) (refused "older" (1- *revision*))
      (check "An older side2d that rejects our Hello is reported the same way"
        (and silent (search "rejected protocol revision" message)))))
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

(defun reload-tests ()
  (let ((handle (generix.side2::endpoint-handle *endpoint*))
        (hellos (mock-counter *mock* +hellos+)) (daemon (daemon)) (claude (agent 1))
        (sash (ui-sash-position (find-id :outer))))
    (check "reload-generix succeeds with a live side2d link and Mission Control open"
      (invoke-command 'reload-generix nil))
    ;; Re-evaluate both side2 files in place, as an edited hot reload would.
    (let ((*error-output* (make-broadcast-stream)))
      (load "lisp/side2-client.lisp")
      (load "lisp/side2-ui.lisp"))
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
        (and (equal "answered" (side2-prompt-status prompt)) (toast "codex #2 asks"))))))

(defun close-tests ()
  (window-close-request *win* (session-engine *session*))
  (pump 4)
  (check "Closing Mission Control clears the session singleton and keeps the link"
    (and (null (session-side2-win *session*)) (connected-and-synced-p)
         (= 1 (mock-live-clients *mock*))))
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
  (check "Across every scenario the companion sent side2d only read requests and prompt answers"
    (zerop (mock-counter *mock* +unexpected+)))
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
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend *session*) (engine-output-id (session-engine *session*)))
    (assert (and rgba (= (* 4 w h) (length rgba))))
    (let ((raw "build/side2-mission-control.rgba"))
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
                    (princ-to-string w) (princ-to-string h) raw "build/side2-mission-control.png")))
        (delete-file raw))))
  (check "Captured headless wlroots Mission Control to build/side2-mission-control.png"
    (with-open-file (in "build/side2-mission-control.png" :element-type '(unsigned-byte 8))
      (> (file-length in) 4096)))
  (side2-disconnect-all))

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
                         (reload-tests)
                         (idle-allocation-test "After reload-generix, still connected")
                         (close-tests))))
              (destroy-desktop-session *session*))))
     (cleanup))))
(format t "~&Side2 client: ~D passed, 0 failed~%" *passed*)
